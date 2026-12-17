/****************************************************************
 *								*
 * Copyright (c) 2019-2026 YottaDB LLC and/or its subsidiaries.	*
 * All rights reserved.						*
 *								*
 *	This source code contains the intellectual property	*
 *	of its copyright holder(s), and is made available	*
 *	under a license.  If you do not know the terms of	*
 *	the license, please stop and do not read further.	*
 *								*
 ****************************************************************/

#include <ctype.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <unistd.h>
#include <getopt.h>
#include <assert.h>
#include <string.h>
#include <stdbool.h>

#include <libyottadb.h>

#include "mmrhash.h"

#include "octo.h"
#include "octo_types.h"
#include "physical_plan.h"
#include "parser.h"
#include "lexer.h"
#include "helpers.h"
#include "gtmxc_types_wrapper.h"

#define CLEANUP_AND_RETURN_COMMON(MEMORY_CHUNKS, BUFFER, TABLE_BUFFER, QUERY_LOCK, CURSOR_YDB_BUFF)                 \
	{                                                                                                           \
		if (NULL != BUFFER) {                                                                               \
			free(BUFFER);                                                                               \
		}                                                                                                   \
		if (NULL != TABLE_BUFFER) {                                                                         \
			free(TABLE_BUFFER);                                                                         \
		}                                                                                                   \
		DELETE_QUERY_PARAMETER_CURSOR_LVN(CURSOR_YDB_BUFF);                                                 \
		if (NULL != QUERY_LOCK) {                                                                           \
			int lclStatus;                                                                              \
                                                                                                                    \
			lclStatus = ydb_lock_decr_s((ydb_buffer_t *)QUERY_LOCK, 1, (ydb_buffer_t *)QUERY_LOCK + 1); \
			YDB_ERROR_CHECK(lclStatus);                                                                 \
		}                                                                                                   \
		OCTO_CFREE(MEMORY_CHUNKS);                                                                          \
	}

#define CLEANUP_AND_RETURN_WITH_SUCCESS(MEMORY_CHUNKS, BUFFER, TABLE_BUFFER, QUERY_LOCK, CURSOR_YDB_BUFF)   \
	{                                                                                                   \
		CLEANUP_AND_RETURN_COMMON(MEMORY_CHUNKS, BUFFER, TABLE_BUFFER, QUERY_LOCK, CURSOR_YDB_BUFF) \
		return 0;                                                                                   \
	}

#define CLEANUP_AND_RETURN_WITH_ERROR(MEMORY_CHUNKS, BUFFER, TABLE_BUFFER, QUERY_LOCK, CURSOR_YDB_BUFF)     \
	{                                                                                                   \
		CLEANUP_AND_RETURN_COMMON(MEMORY_CHUNKS, BUFFER, TABLE_BUFFER, QUERY_LOCK, CURSOR_YDB_BUFF) \
		return 1;                                                                                   \
	}

#define CLEANUP_AND_RETURN_IF_NOT_YDB_OK(STATUS, MEMORY_CHUNKS, BUFFER, TABLE_BUFFER, QUERY_LOCK, CURSOR_YDB_BUFF)       \
	{                                                                                                                \
		YDB_ERROR_CHECK(STATUS);                                                                                 \
		if (YDB_OK != STATUS) {                                                                                  \
			CLEANUP_AND_RETURN_WITH_ERROR(MEMORY_CHUNKS, BUFFER, TABLE_BUFFER, QUERY_LOCK, CURSOR_YDB_BUFF); \
		}                                                                                                        \
	}

#define CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS_SKIP_PARAMETER_LVN(QUERY_LOCK, MEMORY_CHUNKS) \
	{                                                                                  \
		int lclStatus;                                                             \
                                                                                           \
		lclStatus = ydb_lock_decr_s(&QUERY_LOCK[0], 2, &QUERY_LOCK[1]);            \
		YDB_ERROR_CHECK(lclStatus);                                                \
		OCTO_CFREE(MEMORY_CHUNKS);                                                 \
	}

#define CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(QUERY_LOCK, MEMORY_CHUNKS, CURSOR_YDB_BUFF)            \
	{                                                                                           \
		DELETE_QUERY_PARAMETER_CURSOR_LVN(CURSOR_YDB_BUFF);                                 \
		CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS_SKIP_PARAMETER_LVN(QUERY_LOCK, MEMORY_CHUNKS); \
	}

/* Drop an index, and the cross references that no other index names
 *
 * Deletes the record of index "index_name", including its pg_class and pg_index rows and the functions it uses.
 * In the same transaction, tears down each AIM cross reference it named, unless another CREATE INDEX object still names it.
 * Wraps dropIndex^%ydboctoIndex, which does the work. See M code in "_ydboctoIndex.m".
 *
 * Multiple independent CREATE INDEX objects can reference the same column's single underlying AIM cross
 * reference (matching PostgreSQL, which allows more than one index on the same column); the physical AIM data is
 * shared and only removed once the last such index referencing it is dropped. Used by both DROP INDEX
 * and DROP TABLE's index cascade.
 *
 * On success (YDB_OK), sets "*discarded" to TRUE if any cross reference was actually torn down
 * or FALSE if other CREATE INDEX objects still share them all -- callers use this
 * to decide whether the table's cached SELECT plans actually need discarding.
 *
 * "count_is_built" is TRUE if the caller counted the users of each AIM global beforehand, as DISCARD XREFS and
 * DISCARD ALL do for all the indexes they drop (see "discard_indexes_and_xrefs()"). Otherwise the M code counts them.
 *
 * Returns the YDB status of the underlying ydb_ci() call. No error message is issued.
 */
static int drop_index_and_xrefs(const char *index_name, boolean_t count_is_built, boolean_t *discarded) {
	ydb_string_t ci_index;
	ydb_int_t    released;
	int	     status;

	*discarded = FALSE;
	ci_index.address = (char *)index_name;
	ci_index.length = strlen(index_name);
	status = ydb_ci("_ydboctoDropIndex", &released, &ci_index, (ydb_int_t)count_is_built);
	if (status == YDB_OK)
		*discarded = released != 0;
	return status;
}

/* Report a cancel that arrived while the plan of a cross reference was generated.
 *
 * "emit_and_reserve_xref_plan()" stops when "ctrlc_pressed" is set after its "_ydboctoxrefMetadata" call-in, that is when a
 * CancelRequest (rocto) or a Ctrl-C (octo) arrived for the query or the CREATE INDEX that needs the cross reference. This sets
 * "%ydboctoCancel" (as "run^%ydboctoCleanup" does for a canceled query) so that "is_query_canceled()" reports the cancel and
 * removes that variable. Returns TRUE if the cancel was reported, in which case the caller returns QUERY_CANCELED.
 */
static boolean_t report_cancel_during_xref_plan(callback_fnptr_t callback) {
	ydb_buffer_t ydbocto_cancel, cancel_value;
	int	     status;

	YDB_LITERAL_TO_BUFFER(OCTOLIT_YDBOCTOCANCEL, &ydbocto_cancel);
	YDB_LITERAL_TO_BUFFER("1", &cancel_value);
	/* M: SET %ydboctoCancel=1 */
	status = ydb_set_s(&ydbocto_cancel, 0, NULL, &cancel_value);
	YDB_ERROR_CHECK(status);

	return ((YDB_OK == status) && is_query_canceled(callback));
}

/* Read the name of the table of an index
 *
 * Reads the name of the table that is indexed by "index_name", or "" if no such index exists.
 * Gets it from ^%ydboctoschema(index_name,"table") into "table_name" (OCTO_MAX_IDENT + 1 bytes).
 * Returns YDB_OK, or a YDB_ERR_* status (already reported).
 */
static int get_index_table_name(char *index_name, char *table_name) {
	ydb_buffer_t schema_global, subs[2], value_buff;
	int	     status;

	YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);
	YDB_STRING_TO_BUFFER(index_name, &subs[0]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEX_TABLE_NAME, &subs[1]);
	value_buff.buf_addr = table_name;
	value_buff.len_alloc = OCTO_MAX_IDENT; /* reserve 1 byte for null terminator */
	/* M: SET tableName=$GET(^%ydboctoschema(indexName,"table")) */
	status = ydb_get_s(&schema_global, 2, &subs[0], &value_buff);
	if (status == YDB_ERR_GVUNDEF) {
		table_name[0] = '\0';
		return YDB_OK;
	}
	YDB_ERROR_CHECK(status);
	if (status == YDB_OK)
		table_name[value_buff.len_used] = '\0';
	return status;
}

/* Return the name under which a table is stored
 *
 * Returns the name under which the table "name" is stored. That drops a schema prefix, e.g. "names" for "public.names"
 * (see "find_view_or_table()"). Returns "name" itself if it names no table, so that errors show the name as typed.
 * A build lock names the table as stored, so DDL must lock that name, whichever form the statement used.
 * Returns a copy in the query's memory, not a pointer into the cached table definition. That cache is freed when DROP
 * TABLE drops the table from it, or when the table changes while the caller waits for the DDL lock.
 */
static char *stored_table_name(char *name) {
	SqlStatement *table_stmt;
	SqlTable     *table;
	SqlValue     *value;
	char	     *copy;

	table_stmt = find_view_or_table(name);
	if (table_stmt == NULL || table_stmt->type != create_table_STATEMENT)
		return name;
	UNPACK_SQL_STATEMENT(table, table_stmt, create_table);
	UNPACK_SQL_STATEMENT(value, table->tableName, value);
	copy = octo_cmalloc(memory_chunks, strlen(value->v.reference) + 1);
	strcpy(copy, value->v.reference);
	return copy;
}

/* Take the exclusive DDL lock for DROP INDEX
 *
 * Takes the exclusive DDL lock for DROP INDEX of "index_name", as "lock_ddl_after_builds_of()" does. First waits for any
 * current build on the index's table, as that build may share the index's cross references. Reads that table first, under
 * the shared lock. Once locked, reads it again. If it changed, the index was dropped and recreated meanwhile, so it retries.
 * If no index has that name, it waits for no build, as DROP INDEX will only report the missing index and change nothing.
 * Returns YDB_OK on success, or 1 on failure (an ERROR will already have been issued).
 */
static int lock_ddl_for_drop_index(char *index_name) {
	ydb_buffer_t octo_global, locksub;
	char	     table_name[OCTO_MAX_IDENT + 1], locked_table_name[OCTO_MAX_IDENT + 1];
	int	     status;

	if (get_index_table_name(index_name, table_name) != YDB_OK)
		return 1;
	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_DDL, &locksub);
	for (;;) {
		if (lock_ddl_after_builds_of(table_name[0] != '\0' ? table_name : NO_TABLES) != YDB_OK)
			return 1;
		if (get_index_table_name(index_name, locked_table_name) != YDB_OK) {
			/* M: LOCK -^%ydboctoocto("ddl") */
			ydb_lock_decr_s(&octo_global, 1, &locksub); /* Report only the first error */
			return 1;
		}
		if (strcmp(table_name, locked_table_name) == 0)
			return YDB_OK;
		/* M: LOCK -^%ydboctoocto("ddl") */
		status = ydb_lock_decr_s(&octo_global, 1, &locksub);
		YDB_ERROR_CHECK(status);
		if (status != YDB_OK)
			return 1;
		strcpy(table_name, locked_table_name);
	}
}

/* Release the build lock that "start_index_build()" took
 *
 * Releases the build lock ^%ydboctoocto("indexbuild",table_name) that "start_index_build()" took.
 * Errors are issued.
 */
static void release_index_build_lock(char *table_name) {
	ydb_buffer_t octo_global, subs[2];
	int	     status;

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEXBUILD, &subs[0]);
	YDB_STRING_TO_BUFFER(table_name, &subs[1]);
	/* M: LOCK -^%ydboctoocto("indexbuild",tableName) */
	status = ydb_lock_decr_s(&octo_global, 2, &subs[0]);
	YDB_ERROR_CHECK(status);
}

/* Room for the description "describeLiveBuild^%ydboctoLock" returns, which names a table and an index */
#define LIVE_BUILD_DESCRIPTION_MAX (2 * OCTO_MAX_IDENT + 128)

/* Issue an error for a CREATE INDEX on "table_name" that could not take the build lock of the table.
 *
 * Issues ERR_INDEX_BUILD_IN_PROGRESS, which names the build that holds the lock, as DDL on the table does (see
 * "lock_ddl_after_builds_of()"). If no live build holds it, issues the generic lock timeout error.
 */
static void issue_index_build_lock_error(char *table_name) {
	ydb_string_t ci_table, ci_result;
	char	     result[LIVE_BUILD_DESCRIPTION_MAX + 1];
	int	     status;

	ci_table.address = table_name;
	ci_table.length = strlen(table_name);
	ci_result.address = result;
	ci_result.length = LIVE_BUILD_DESCRIPTION_MAX;
	status = ydb_ci("_ydboctoDescribeLiveBuild", &ci_result, &ci_table);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		/* The call-in failed, and YDB_ERROR_CHECK reported it */
		return;
	}

	result[ci_result.length] = '\0';
	if (0 == strcmp(result, "0")) {
		YDB_ERROR_CHECK(YDB_LOCK_TIMEOUT); /* No live build holds it, so issue the generic lock timeout error */
	} else {
		ERROR(ERR_INDEX_BUILD_IN_PROGRESS, result);
	}
}

/* Take the build lock of a table for a CREATE INDEX
 *
 * Takes the build lock ^%ydboctoocto("indexbuild",table_name) for a CREATE INDEX of "index_name", and sets its marker
 * "index <pid> <index_name>" (see "_ydboctoLock.m"). The marker names the build in the errors of DDL that waits for it,
 * and reserves the index name until its record is stored.
 * The caller holds the exclusive DDL lock, which keeps a new CREATE INDEX or startup repair from starting. But an
 * automatic build takes only the build lock (see "autoBuild^%ydboctoLock"). So a query that waited for an earlier
 * build of the table can take it as soon as "ddlLock^%ydboctoLock" releases it. A process whose DDL timed out also
 * holds it for a moment, to see whether a build is live (see "buildLockFree^%ydboctoLock").
 * So this waits up to one second: long enough for that check, but short, as no query can start meanwhile. If another
 * build still holds the lock, issues ERR_INDEX_BUILD_IN_PROGRESS, as DDL on the table does.
 * Returns YDB_OK, or another status (already reported). On an error, holds no build lock.
 */
static int start_index_build(char *table_name, char *index_name) {
	ydb_buffer_t octo_global, subs[2], marker;
	char	     marker_buff[OCTO_MAX_IDENT + INT64_TO_STRING_MAX + 16];
	char	     reached_file[OCTO_PATH_MAX];
	char	    *wait_file;
	FILE	    *reached;
	int	     status;

	/* For tests only (TCI206): another process takes the build lock in the moment after "ddlLock^%ydboctoLock" released
	 * it, too short for a test to time. So if the env var "octo_dbg_wait_before_index_build_lock" names a file, create
	 * that file with ".reached" appended, and wait until the named file exists. The test takes the lock meanwhile.
	 */
	wait_file = getenv("octo_dbg_wait_before_index_build_lock");
	if (NULL != wait_file) {
		snprintf(reached_file, sizeof(reached_file), "%s.reached", wait_file);
		reached = fopen(reached_file, "w");
		if (NULL != reached)
			fclose(reached);
		while (0 != access(wait_file, F_OK))
			usleep(50000); /* 50 ms */
	}

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEXBUILD, &subs[0]);
	YDB_STRING_TO_BUFFER(table_name, &subs[1]);
	/* M: LOCK +^%ydboctoocto("indexbuild",tableName):1 */
	status = ydb_lock_incr_s(TIMEOUT_1_SEC, &octo_global, 2, &subs[0]);
	if (YDB_LOCK_TIMEOUT == status) {
		/* Another build holds the lock. Name it in the error. */
		issue_index_build_lock_error(table_name);
		return status;
	}

	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return status;
	marker.buf_addr = marker_buff;
	marker.len_alloc = sizeof(marker_buff);
	marker.len_used = snprintf(marker_buff, sizeof(marker_buff), "index %lld %s", (long long)config->process_id, index_name);
	assert(marker.len_used < marker.len_alloc);
	/* M: SET ^%ydboctoocto("indexbuild",tableName)="index "_$JOB_" "_indexName */
	status = ydb_set_s(&octo_global, 2, &subs[0], &marker);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		release_index_build_lock(table_name);
	return status;
}

/* Undo what a failed or canceled CREATE INDEX set up
 *
 * Undoes what a failed or canceled CREATE INDEX set up for each of its "num_columns" columns whose cross reference it
 * was supposed to build ("needs_build[]"), and clears the state that the failed build left in this process.
 * Leaves a cross reference that existed before the statement, as an index or a query may be using it.
 * Without this, the half-built cross reference's trigger fails every write of a value its expression rejects.
 * Then kills the build marker, and releases the build lock that "start_index_build()" took.
 * Needs no DDL lock: the build lock keeps DDL off the table, and "undoFailedIndex^%ydboctoDiscard" runs in a transaction.
 * If another process held an AIM global's lock too long, issues ERR_INDEX_UNDO_INCOMPLETE naming the cross reference
 * left behind. Other errors are issued too.
 */
static void discard_failed_index_columns(char *table_name, char **cache_keys, boolean_t *needs_build, int num_columns) {
	ydb_buffer_t failed_keys, key_buff;
	ydb_string_t ci_table, ci_result;
	char	     leftover[OCTO_MAX_IDENT + 1];
	int	     col_i, status;

	/* Fill %ydboctoFailedKeys(key) with the cross references to undo, which "undoFailedIndex" then kills */
	YDB_LITERAL_TO_BUFFER("%ydboctoFailedKeys", &failed_keys);
	/* M: KILL %ydboctoFailedKeys */
	status = ydb_delete_s(&failed_keys, 0, NULL, YDB_DEL_TREE);
	YDB_ERROR_CHECK(status);
	for (col_i = 0; col_i < num_columns; col_i++) {
		if (!needs_build[col_i])
			continue;
		YDB_STRING_TO_BUFFER(cache_keys[col_i], &key_buff);
		/* M: SET %ydboctoFailedKeys(cacheKey)="" */
		status = ydb_set_s(&failed_keys, 1, &key_buff, NULL);
		YDB_ERROR_CHECK(status);
	}
	ci_table.address = table_name;
	ci_table.length = strlen(table_name);
	ci_result.address = leftover;
	ci_result.length = sizeof(leftover) - 1;
	/* Ignore a second cancel meanwhile. It would unwind the undo midway: its transaction rolled back, and the half-built
	 * cross reference, its trigger and the build marker left, with no ERR_INDEX_UNDO_INCOMPLETE. The undo is short,
	 * unless it waits for an AIM global's lock, and then for at most TIMEOUT_DDL_EXCLUSIVELOCK.
	 */
	ignore_query_cancel(TRUE);
	status = ydb_ci("_ydboctoUndoFailedIndex", &ci_result, &ci_table, (ydb_int_t)(TIMEOUT_DDL_EXCLUSIVELOCK / TIMEOUT_1_SEC));
	ignore_query_cancel(FALSE);
	YDB_ERROR_CHECK(status);
	if (status == YDB_OK && ci_result.length != 0) {
		leftover[ci_result.length] = '\0';
		ERROR(ERR_INDEX_UNDO_INCOMPLETE, leftover, table_name);
	}
	release_index_build_lock(table_name);
}

/* Delete the counts of what was discarded.
 *
 * This is the local variable "%ydboctoDiscarded" that "report_discard_counts()" describes.
 * Returns the YDB status of the delete. No error message is issued.
 */
static int delete_discard_counts(void) {
	ydb_buffer_t discarded;

	YDB_LITERAL_TO_BUFFER(OCTOLIT_YDBOCTODISCARDED, &discarded);

	/* M: KILL %ydboctoDiscarded */
	return ydb_delete_s(&discarded, 0, NULL, YDB_DEL_TREE);
}

/* Read one count of what was discarded.
 *
 * "count_name" is the subscript of the count in the local variable "%ydboctoDiscarded" that "report_discard_counts()"
 * describes. Returns the count, which is 0 if nothing of that kind was discarded, as the M code then never set the node.
 */
static int get_discard_count(char *count_name) {
	ydb_buffer_t discarded, subscript, count;
	char	     count_buff[INT32_TO_STRING_MAX + 1];
	unsigned int count_exists;
	int	     status;

	YDB_LITERAL_TO_BUFFER(OCTOLIT_YDBOCTODISCARDED, &discarded);
	YDB_STRING_TO_BUFFER(count_name, &subscript);
	count.buf_addr = count_buff;
	count.len_alloc = sizeof(count_buff) - 1; /* reserve 1 byte for null terminator */

	/* Test if the count exists before reading it. Before YottaDB r2.04, a "ydb_get_s()" of a node that does not exist
	 * sets $ZSTATUS to its LVUNDEF error. A count that the M code never set is not an error, so do not leave one there for
	 * whatever reads $ZSTATUS next. "ydb_data_s()" leaves $ZSTATUS alone ("ydb_error_check()" does the same).
	 */
	/* M: SET countExists=$DATA(%ydboctoDiscarded(countName)) */
	status = ydb_data_s(&discarded, 1, &subscript, &count_exists);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status)
		return 0; /* The count cannot be tested. The error was issued just above. */
	if (0 == count_exists)
		return 0; /* Nothing of this kind was discarded */

	/* M: SET count=%ydboctoDiscarded(countName) */
	status = ydb_get_s(&discarded, 1, &subscript, &count);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status)
		return 0; /* The count cannot be read. The error was issued just above. */
	count.buf_addr[count.len_used] = '\0';

	return atoi(count.buf_addr);
}

/* Issue the INFO_DISCARD_COUNTS message of a DISCARD XREFS or a DISCARD ALL.
 *
 * The M code in "_ydboctoDiscard.m" counts what it discards in the local variable "%ydboctoDiscarded":
 *   %ydboctoDiscarded("routines")    number of generated M routines it discarded
 *   %ydboctoDiscarded("xrefs")       number of cross references it discarded
 *   %ydboctoDiscarded("aimglobals")  number of AIM globals it removed, with their triggers
 * That M code runs for other commands too (e.g. DROP TABLE), which do not read the variable. So the DISCARD commands
 * delete it before they start ("delete_discard_counts()"), and again here.
 * Errors are issued, but nothing is returned: what was discarded is gone by now, whatever happens here.
 */
static void report_discard_counts(void) {
	int status, num_routines, num_xrefs, num_aim_globals;

	num_routines = get_discard_count("routines");
	num_xrefs = get_discard_count("xrefs");
	num_aim_globals = get_discard_count("aimglobals");
	INFO(INFO_DISCARD_COUNTS, num_routines, num_xrefs, num_aim_globals);

	status = delete_discard_counts();
	YDB_ERROR_CHECK(status);
}

/* Discard every cross reference of one table, and name each one in an INFO message before it goes.
 *
 * DISCARD XREFS and DISCARD ALL call this for each table. It drops each index that CREATE INDEX made, as DROP INDEX does
 * (INFO_DISCARDING_INDEX), and then discards each cross reference that is left, which is an automatic one
 * (INFO_DISCARDING_AUTOINDEX). Neither is a warning: the command does what it was asked to do. The message comes
 * first, as removing a large cross reference can take a while.
 * The caller counted the users of each AIM global beforehand (see "discard_indexes_and_xrefs()").
 *
 * If "discard_plans" is TRUE and something was discarded, this also discards the cached plans of the table. A plan
 * would otherwise build a discarded cross reference again, even with "autoindex" off. That is done after a failure
 * too, for the cross references that were discarded before it.
 *
 * Returns YDB_OK, or the status of the first YottaDB call that failed. The error message of each failure is issued here.
 */
static int discard_table_indexes_and_xrefs(char *table_name, boolean_t discard_plans) {
	ydb_buffer_t octo_global, schema_global, aim_cache_global, dependency_subs[3], cache_subs[3], index_type;
	ydb_string_t ci_table, ci_column;
	char	     index_name_buff[OCTO_MAX_IDENT + 1], column_buff[OCTO_MAX_IDENT + 1], index_type_buff[OCTO_MAX_IDENT + 1];
	boolean_t    any_discarded, unused_discarded;
	unsigned int location_exists;
	int	     status, plans_status;

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_AIM_OCTO_CACHE, &aim_cache_global);
	ci_table.address = table_name;
	ci_table.length = strlen(table_name);
	any_discarded = FALSE;

	/* Drop each index that CREATE INDEX made: ^%ydboctoocto("tableindexdependency",table_name,index_name) */
	YDB_LITERAL_TO_BUFFER(OCTOLIT_TABLEINDEXDEPENDENCY, &dependency_subs[0]);
	YDB_STRING_TO_BUFFER(table_name, &dependency_subs[1]);
	dependency_subs[2].buf_addr = index_name_buff;
	dependency_subs[2].len_alloc = sizeof(index_name_buff) - 1; /* reserve 1 byte for null terminator */
	dependency_subs[2].len_used = 0;
	index_type.buf_addr = index_type_buff;
	index_type.len_alloc = sizeof(index_type_buff) - 1; /* reserve 1 byte for null terminator */
	for (;;) {
		/* M: SET indexName=$ORDER(^%ydboctoocto("tableindexdependency",tableName,indexName)) */
		status = ydb_subscript_next_s(&octo_global, 3, &dependency_subs[0], &dependency_subs[2]);
		if (YDB_ERR_NODEEND == status) {
			status = YDB_OK; /* No more indexes on this table */
			break;
		}
		if (YDB_OK != status)
			break; /* A failure. It is handled after the loops. */
		dependency_subs[2].buf_addr[dependency_subs[2].len_used] = '\0';

		/* M: SET indexType=$GET(^%ydboctoschema(indexName)) */
		status = ydb_get_s(&schema_global, 1, &dependency_subs[2], &index_type);
		if (YDB_ERR_GVUNDEF == status)
			continue; /* No record of that name, so there is no index to drop */
		if (YDB_OK != status)
			break; /* A failure. It is handled after the loops. */
		index_type.buf_addr[index_type.len_used] = '\0';
		if (0 != strcmp(index_type.buf_addr, OCTOLIT_INDEX))
			continue; /* The record of an automatic index. It goes with its cross reference, in the loop below. */

		INFO(INFO_DISCARDING_INDEX, dependency_subs[2].buf_addr, table_name);
		status = drop_index_and_xrefs(dependency_subs[2].buf_addr, TRUE, &unused_discarded);
		if (YDB_OK != status)
			break; /* A failure. It is handled after the loops. */
		any_discarded = TRUE;
	}

	/* Discard each cross reference that is left: ^%ydbAIMOctoCache(table_name,column). Not after a failure above. */
	YDB_STRING_TO_BUFFER(table_name, &cache_subs[0]);
	cache_subs[1].buf_addr = column_buff;
	cache_subs[1].len_alloc = sizeof(column_buff) - 1; /* reserve 1 byte for null terminator */
	cache_subs[1].len_used = 0;
	YDB_LITERAL_TO_BUFFER(OCTOLIT_AIM_SUB_LOCATION, &cache_subs[2]);
	while (YDB_OK == status) {
		/* M: SET column=$ORDER(^%ydbAIMOctoCache(tableName,column)) */
		status = ydb_subscript_next_s(&aim_cache_global, 2, &cache_subs[0], &cache_subs[1]);
		if (YDB_ERR_NODEEND == status) {
			status = YDB_OK; /* No more cross references on this table */
			break;
		}
		if (YDB_OK != status)
			break; /* A failure. It is handled just below. */
		cache_subs[1].buf_addr[cache_subs[1].len_used] = '\0';

		/* An entry with no "location" node has no cross reference: a build that stopped before AIM named its global
		 * left it. So there is no index to name in a message, and INFO_DISCARD_COUNTS does not count one. The call
		 * below still removes the entry.
		 */
		/* M: SET locationExists=$DATA(^%ydbAIMOctoCache(tableName,column,"location")) */
		status = ydb_data_s(&aim_cache_global, 3, &cache_subs[0], &location_exists);
		if (YDB_OK != status)
			break; /* A failure. It is handled just below. */
		if (0 != location_exists)
			INFO(INFO_DISCARDING_AUTOINDEX, cache_subs[1].buf_addr, table_name);

		ci_column.address = cache_subs[1].buf_addr;
		ci_column.length = cache_subs[1].len_used;
		status = ydb_ci("_ydboctoDiscardXREFColumn", &ci_table, &ci_column);
		if (YDB_OK != status)
			break; /* A failure. It is handled just below. */
		any_discarded = TRUE;
	}

	/* Issue the error of a failure now. The call below could replace its message in $ZSTATUS. */
	YDB_ERROR_CHECK(status);

	/* Discard the plans of the table after a failure too. The cross references that were discarded before the failure are
	 * gone, and a plan that is left would build them again. The call that failed may have discarded part of one as well.
	 */
	if (discard_plans && (any_discarded || (YDB_OK != status))) {
		plans_status = ydb_ci("_ydboctoDiscardTablePlans", &ci_table);
		YDB_ERROR_CHECK(plans_status);
		if (YDB_OK == status)
			status = plans_status; /* Otherwise, the first failure is the one to return */
	}

	return status;
}

/* Discard every cross reference of one table, or of every table, for DISCARD XREFS and DISCARD ALL.
 *
 * "table_name" is the one table, or NULL for every table. See "discard_table_indexes_and_xrefs()" for what is done for
 * each table, and for "discard_plans".
 *
 * Whether an AIM global and its triggers can be removed depends on how many cross references use it. Counting that takes
 * one read of the whole AIM cache. So this counts once, into the M local variable "aimGblRefs", which every call to M
 * from "discard_table_indexes_and_xrefs()" then uses and updates (see "buildAimGblRefs^%ydboctoDiscard"). Without this,
 * each of those calls would count again, and the time taken would grow with the square of the number of cross references.
 * The variable is deleted before this returns, as M code that finds it trusts it.
 *
 * Returns YDB_OK, or the status of the first YottaDB call that failed. The error message of each failure is issued here.
 */
static int discard_indexes_and_xrefs(char *table_name, boolean_t discard_plans) {
	ydb_buffer_t aim_global_users, schema_global, name;
	char	     name_buff[OCTO_MAX_IDENT + 1];
	int	     status, delete_status;

	YDB_LITERAL_TO_BUFFER(OCTOLIT_AIMGBLREFS, &aim_global_users);
	/* M: KILL aimGblRefs */
	status = ydb_delete_s(&aim_global_users, 0, NULL, YDB_DEL_TREE);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status)
		return status; /* M code would trust a count that is left from before. Nothing was discarded yet. */

	status = ydb_ci("_ydboctoBuildAimGblRefs");
	YDB_ERROR_CHECK(status);

	if ((YDB_OK == status) && (NULL != table_name)) {
		status = discard_table_indexes_and_xrefs(table_name, discard_plans);
	} else if (YDB_OK == status) {
		/* Every name in ^%ydboctoschema(name). One that is not a table has no index and no cross reference. */
		YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);
		name.buf_addr = name_buff;
		name.len_alloc = sizeof(name_buff) - 1; /* reserve 1 byte for null terminator */
		name.len_used = 0;
		for (;;) {
			/* M: SET name=$ORDER(^%ydboctoschema(name)) */
			status = ydb_subscript_next_s(&schema_global, 1, &name, &name);
			if (YDB_ERR_NODEEND == status) {
				status = YDB_OK; /* Every table is done */
				break;
			}
			YDB_ERROR_CHECK(status);
			if (YDB_OK != status)
				break; /* The tables that are left keep their cross references and their plans */
			name.buf_addr[name.len_used] = '\0';

			status = discard_table_indexes_and_xrefs(name.buf_addr, discard_plans);
			if (YDB_OK != status)
				break; /* That call issued the error. The tables that are left are not touched either. */
		}
	}

	/* Delete the count even after a failure. The first failure is the one to return. */
	/* M: KILL aimGblRefs */
	delete_status = ydb_delete_s(&aim_global_users, 0, NULL, YDB_DEL_TREE);
	YDB_ERROR_CHECK(delete_status);

	return ((YDB_OK != status) ? status : delete_status);
}

/* End an automatic index build that an M error cut off
 *
 * Kills the marker and releases the build lock of an automatic index build that an M error in the plan cut off. Else rocto
 * would hold that build lock until the connection ends, and DDL on the table would fail meanwhile. See
 * "autoBuildEnd^%ydboctoLock". Errors are issued.
 */
void end_auto_build(void) {
	int status;

	status = ydb_ci("_ydboctoAutoBuildEnd");
	YDB_ERROR_CHECK(status);
}

/* Runs a query that has already been read and parsed. Creates a logical and physical plan if necessary. And executes it.
 * Returns
 *	 0 for normal
 *	 1 for error
 *	-1 if query has been canceled.
 */
int run_query(callback_fnptr_t callback, void *parms, PSQL_MessageTypeT msg_type, ParseContext *parse_context) {
	FILE	     *memstream;
	SqlStatement *result;
	SqlValue     *value;
	boolean_t     free_memory_chunks;
	// + 1 for NULL terminator
	char	       *buffer, filename[OCTO_PATH_MAX + 1], routine_name[MAX_ROUTINE_LEN + 1], function_hash[MAX_ROUTINE_LEN + 1];
	ydb_long_t	cursorId;
	hash128_state_t state;
	int		status;
	size_t		buffer_size = 0;
	ydb_buffer_t	query_lock[3], *null_query_lock;
	ydb_string_t	ci_param1, ci_param2;
	ydb_buffer_t		  cursor_ydb_buff, plan_index_gen;
	ydb_buffer_t	schema_global;
	ydb_buffer_t	octo_global;
	boolean_t	canceled = FALSE, cursor_used;
	int		length;
	unsigned int	ret_value;
	SqlTable       *table;
	SqlDropTableStatement	 *drop_table;
	char			 *tablename;
	char			 *spcfc_buffer; /* specific buffer (i.e. function-specific or table-specific etc.) */
	ydb_buffer_t		  table_name_buffers[3];
	ydb_buffer_t		 *table_name_buffer;
	SqlFunction		 *function;
	SqlDropFunctionStatement *drop_function;
	char			 *function_name;
	ydb_buffer_t		  function_name_buffers[5];
	ydb_buffer_t		 *function_name_buffer, *function_hash_buffer;
	char			  cursor_buffer[INT64_TO_STRING_MAX];
	char		    pid_buffer[INT64_TO_STRING_MAX]; /* assume max pid is 64 bits even though it is a 4-byte quantity */
	boolean_t	    release_query_lock;
	SqlStatement	    stmt;
	boolean_t	    ok_to_drop, wrapInTp, fall_through;
	SqlStatementType    result_type;
	SqlDisplayRelation *display_relation;
	SqlStatement	   *table_stmt;

#ifndef NDEBUG
	if (config->is_rocto && (NULL != getenv("octo_dbg_cancel_before_query_parse"))) {
		/* Test hook (used by the TCR05 test) that sends this rocto server the signal of a CancelRequest before the query
		 * is parsed. A real CancelRequest lands in that window only if parsing and plan generation are slow.
		 */
		kill(getpid(), QUERY_CANCEL_SIGNAL);
	}
#endif
	// Assign cursor prior to parsing to allow tracking and storage of literal parameters under the cursor local variable
	YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);
	cursor_ydb_buff.buf_addr = cursor_buffer;
	cursor_ydb_buff.len_alloc = sizeof(cursor_buffer);
	cursorId = create_cursor(&schema_global, &cursor_ydb_buff);
	if (0 > cursorId) {
		return 1;
	}
	parse_context->cursorId = cursorId;
	parse_context->cursorIdString = cursor_ydb_buff.buf_addr;
	STRCPY_LIT(parse_context->routine, OCTOLIT_NONE, MAX_ROUTINE_LEN);

	/* Hold a shared lock before parsing ANY query.
	 *
	 * 1) Read-only queries (i.e. SELECT *) hold on to this shared lock during the parse phase and execution phase.
	 * 2) DDL changing queries (i.e. CREATE TABLE, DROP TABLE) hold on to this shared lock during the parse phase
	 *    but move on to an exclusive lock during the execution phase (when they make changes to the underlying M globals).
	 *
	 * This is to ensure DDL changes do not happen while we are reading M globals as part of parsing the query.
	 *
	 * 1) is implemented by each read-only query getting a lock on ^%ydboctoocto(OCTOLIT_DDL,<pid>) before parsing the query
	 *    and releasing it after parsing and execution of the query (at the end of "run_query.c"). rocto releases it
	 *    earlier, once the query ran and before it sends its replies to the client (see "release_shared_ddl_lock()").
	 * 2) is implemented by getting a lock on ^%ydboctoocto(OCTOLIT_DDL,<pid>) before parsing the query. Once the parse is done
	 *    and the query is going to be executed, we release this lock and instead get a lock on ^%ydboctoocto(OCTOLIT_DDL)
	 *    which will be obtainable only if all other shared queries are done releasing ^%ydboctoocto(OCTOLIT_DDL,<pid>)
	 *   (i.e. no other read-only query is in the parsing or execution phase).
	 */
	YDB_STRING_TO_BUFFER(config->global_names.octo, &query_lock[0]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_DDL, &query_lock[1]);
	/* We have allocated INT64_TO_STRING_MAX bytes which can store at most an 8-byte quantity hence the 8 in assert below */
	assert((INT64_TO_STRING_MAX == sizeof(pid_buffer)) && (8 >= sizeof(pid_t)));
	query_lock[2].buf_addr = pid_buffer;
	query_lock[2].len_alloc = sizeof(pid_buffer);
	query_lock[2].len_used = snprintf(query_lock[2].buf_addr, query_lock[2].len_alloc, "%lld", (long long)config->process_id);
	assert(query_lock[2].len_used < query_lock[2].len_alloc);
	/* Wait 10 seconds for the shared query lock */
	status = ydb_lock_incr_s(TIMEOUT_DDL_EXCLUSIVELOCK, &query_lock[0], 2, &query_lock[1]);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		return 1;
	}
	/* To print only the current query store the index for the last one
	 * then print the difference between the cur_input_index - old_input_index
	 */
	old_input_index = cur_input_index;
	old_input_line_num = cur_input_line_num;
	old_input_line_begin = &input_buffer_combined[cur_input_index];
	memory_chunks = alloc_chunk(MEMORY_CHUNK_SIZE); /* needed by "parse_line()" call below */

	// Kill view's cache created for previous query
	INIT_VIEW_CACHE_FOR_CURRENT_QUERY(config->global_names.loadedschemas, status);
	if (YDB_OK != status) {
		YDB_ERROR_CHECK(status);
	}

	result = parse_line(parse_context);
	/* Now that "parse_line()" has been invoked, from this point on, any return path should invoke
	 * DELETE_QUERY_PARAMETER_CURSOR_LVN to cleanup/delete any query parameter related lvn nodes
	 * and avoid lvn buildup across multiple such invocations of "run_query()". This is incorporated in
	 * other macros that are invoked return code paths (e.g. CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS).
	 */
	INFO(INFO_PARSING_DONE, cur_input_index - old_input_index, input_buffer_combined + old_input_index);
	if (config->octo_print_query) {
		/* It is possible error output of this query goes to stderr. In that case, it is possible for the two
		 * output streams to get mixed up giving confusing results. Therefore, flush stdout right away.
		 */
		SAFE_PRINTF(fprintf, stdout, FALSE, TRUE, "OCTO> %.*s\n", cur_input_index - old_input_index,
			    input_buffer_combined + old_input_index);
	}
	if (NULL == result) {
		INFO(INFO_RETURNING_FAILURE, "run_query");
		CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
		return 1;
	}
	result_type = result->type;
	if (config->dry_run || (no_data_STATEMENT == result_type)) {
		CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
		return (YDB_OK != status);
	}
	status = ensure_seed_objects_are_not_dropped(result);
	if (0 != status) {
		CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
		return 1;
	}
	INFO(INFO_CURSOR, cursor_ydb_buff.buf_addr);
	free_memory_chunks = TRUE; // By default run "octo_cfree(memory_chunks)" at the end

	cursor_used = TRUE; /* By default, assume a cursor was used to execute the query */
	release_query_lock = TRUE;
	fall_through = FALSE;

	switch (result_type) {
	case display_relation_STATEMENT:
		UNPACK_SQL_STATEMENT(display_relation, result, display_relation);
		switch (display_relation->type) {
		case DISPLAY_TABLE_RELATION:
			/* "\d tablename" : Describe/Display a specific table */
			status = describe_table_or_view_name(display_relation->table_name);
			if (0 != status) {
				CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
				return status;
			}
			break;
		case DISPLAY_ALL_RELATION:
			/* "\d" : Describe/Display all relations/tables/views */
		case DISPLAY_ALL_VIEW_RELATION:
			/* "\dv": Describe/Display all views */
			result = get_display_relation_query_stmt(display_relation->type, parse_context);
			assert(table_alias_STATEMENT == result->type);
			result_type = table_alias_STATEMENT;
			/* `result` retrieved from the above call will be a table_alias_STATEMENT.
			 * Execute the code in table_alias_STATEMENT switch case below by falling through.
			 */
			break;
		default:
			assert(FALSE);
			CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
			return -1;
			break;
		}
		if (DISPLAY_TABLE_RELATION == display_relation->type) {
			/* The switch block above for DISPLAY_TABLE_RELATION has executed successfully.
			 * There is nothing else to do for this case. Issue a `break` so that query completion
			 * related logging can happen at the end of this function.
			 */
			break;
		}
		fall_through = TRUE;
		/* fall through */
	case insert_STATEMENT:
	case delete_from_STATEMENT:
	case update_STATEMENT:
		if (!fall_through && in_sql_transaction) {
			ERROR(ERR_TRANSACTION_NO_UPDATES, "");
			CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
			return 1;
		}
		/* fall through */
	case table_alias_STATEMENT:
		// This effectively means select_STATEMENT, but we have to assign ID's inside this function
		// and so need to propagate them out
	case set_operation_STATEMENT:
		/* Must run before the query plan hash, which includes its result */
		if (match_index_expressions(result)) {
			CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
			return 1;
		}
		/* The hash below sets %ydboctoPlanIndexGen for each table that the query reads. Remove any left by a query that
		 * failed before its plan was generated, so the plan stores only the tables of this one (see
		 * OCTOLIT_YDBOCTOPLANINDEXGEN in octo.h).
		 *	KILL %ydboctoPlanIndexGen
		 */
		YDB_LITERAL_TO_BUFFER(OCTOLIT_YDBOCTOPLANINDEXGEN, &plan_index_gen);
		status = ydb_delete_s(&plan_index_gen, 0, NULL, YDB_DEL_TREE);
		YDB_ERROR_CHECK(status);
		if (YDB_OK != status) {
			/* The error was issued above */
			CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
			return 1;
		}
		TRACE(INFO_ENTERING_FUNCTION, "hash_canonical_query");
		INVOKE_HASH_CANONICAL_QUERY(state, result, status); /* "state" holds final hash */
		if (0 != status) {
			CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
			return 1;
		}
		generate_name_type(OutputPlan, &state, 0, routine_name, sizeof(routine_name));
		/* The below call updates "filename" to be the full path including "routine_name" at the end */
		// - 1 don't include null terminator in size
		status = get_full_path_of_generated_m_file(filename, sizeof(filename) - 1, &routine_name[1]);
		if (status) {
			ERROR(ERR_PLAN_HASH_FAILED, "");
			CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
			return 1;
		}
		status = emit_physical_or_xref_plan(filename, result, NULL, NULL, NULL);
		/* The plan stored %ydboctoPlanIndexGen if it was generated just now. Remove it, so it does not stay in the
		 * process until the next query.
		 */
		if (0 == status) {
			status = ydb_delete_s(&plan_index_gen, 0, NULL, YDB_DEL_TREE);
			YDB_ERROR_CHECK(status);
			if (YDB_OK != status) {
				/* The error was issued above */
				CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
				return 1;
			}
		}
		if (status) {
			/* A CancelRequest (rocto) or a Ctrl-C (octo) arrived while the plan was generated, and
			 * "emit_physical_plan()" stopped generating the plan because of that (see the "ctrlc_pressed"
			 * check in "emit_and_reserve_xref_plan()").
			 */
			if (ctrlc_pressed && report_cancel_during_xref_plan(callback)) {
				CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
				return QUERY_CANCELED;
			}
			/* Error would have already been issued in "emit_physical_or_xref_plan()" */
			CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
			return 1;
		}
		if (parse_context->is_extended_query) {
			// - 1 don't include null terminator in size
			memcpy(parse_context->routine, routine_name, sizeof(routine_name) - 1);
			/* Note: We do not want to do parameter lvn related cleanup as the query is still not completely done
			 * hence using the below macro instead of the usual CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS macro.
			 */
			CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS_SKIP_PARAMETER_LVN(query_lock, memory_chunks);
			return 0;
		}
		cursorId = atol(cursor_ydb_buff.buf_addr);
		ci_param1.address = routine_name;
		ci_param1.length = sizeof(routine_name) - 1; // don't include null terminator
		ci_param2.address = filename;
		ci_param2.length = strlen(filename);
		/* Currently read-only queries are not wrapped in TP and read-write queries are wrapped in TP. */
		switch (result_type) {
		case table_alias_STATEMENT:
		case set_operation_STATEMENT:
			/* Read-only query */
			wrapInTp = FALSE;
			break;
		default:
			/* Read-write query */
			assert((insert_STATEMENT == result_type) || (delete_from_STATEMENT == result_type)
			       || (update_STATEMENT == result_type));
			wrapInTp = TRUE;
			break;
		}
		/* Call the select routine.
		 * "query_running_in_m" tells the octo Ctrl-C handler ("ctrlc_handler()" in "octo.c") that a SIGUSR2 sent now
		 * would cancel this query. A Ctrl-C can come at any time (mostly at the "OCTO>" prompt), and a SIGUSR2 sent
		 * while no M code runs stays pending until M code next runs, where it would cancel the NEXT query or a DDL
		 * command. rocto does not use "query_running_in_m": it sends the SIGUSR2 only for a CancelRequest, and
		 * "rocto_main_loop()" discards one that arrives between requests.
		 * A Ctrl-C that came before "query_running_in_m" is set (for example while the query was parsed or its plan
		 * was generated, which can take seconds) sent no SIGUSR2 and only set "ctrlc_pressed". A CancelRequest that
		 * came then did send a SIGUSR2, but YottaDB discarded it in a SimpleAPI call, so it too is known only from
		 * "ctrlc_pressed" (see "cancel_signal_handler()" in "rocto.c"). In either case do not run the M code at all,
		 * and set "%ydboctoCancel" (as "run^%ydboctoCleanup" does for a canceled query) so that
		 * "is_query_canceled()" reports the query as canceled. "query_running_in_m" is set before "ctrlc_pressed" is
		 * checked, so a Ctrl-C that comes between the two sends a SIGUSR2 and is also seen by the check. No M code runs
		 * then, and YottaDB discards that SIGUSR2 in the "ydb_set_s()" call (it ignores a pending job interrupt in a
		 * SimpleAPI call).
		 */
#ifndef NDEBUG
		if (config->is_tty && (NULL != getenv("octo_dbg_ctrlc_before_query_m_code"))) {
			/* Test hook (used by the TR28 test) that sends a Ctrl-C after the query is parsed and its plan generated,
			 * but before its M code runs. A real Ctrl-C lands in that window only if parsing and plan generation are
			 * slow.
			 */
			kill(getpid(), SIGINT);
		}
#endif
		query_running_in_m = TRUE;
		if (ctrlc_pressed) {
			ydb_buffer_t ydbocto_cancel, cancel_value;

			YDB_LITERAL_TO_BUFFER(OCTOLIT_YDBOCTOCANCEL, &ydbocto_cancel);
			YDB_LITERAL_TO_BUFFER("1", &cancel_value);
			/* M: SET %ydboctoCancel=1 */
			status = ydb_set_s(&ydbocto_cancel, 0, NULL, &cancel_value);
		} else {
			/* This process holds the shared DDL lock. An automatic index build in the plan releases it while it builds,
			 * then retakes it with this timeout, in seconds (see "autoBuild^%ydboctoLock").
			 */
			status = ydb_ci("_ydboctoselect", cursorId, &ci_param1, (ydb_int_t)wrapInTp,
					(ydb_int_t)(TIMEOUT_DDL_EXCLUSIVELOCK / TIMEOUT_1_SEC), &ci_param2);
		}
		query_running_in_m = FALSE;
#ifndef NDEBUG
		if (config->is_tty && (NULL != getenv("octo_dbg_ctrlc_after_query_m_code"))) {
			/* Test hook (used by the TR27 test) that sends a Ctrl-C right after the M code of the query is done and
			 * before its rows are printed. A real Ctrl-C lands in that window only by chance.
			 */
			kill(getpid(), SIGINT);
		}
#endif
		YDB_ERROR_CHECK(status);
		if (YDB_OK != status) {
			/* An M error may have cut off an automatic index build. Release its build lock, which octo would else
			 * hold through the queries that follow, and rocto until the connection ends.
			 */
			end_auto_build();
			CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
			return 1;
		}
		/* Check if a CancelRequest (rocto) or a Ctrl-C (octo) canceled the query. Note that this also discards
		 * a cancel interrupt that arrived after the M code of the query ran its last M line, since YottaDB
		 * ignores a pending job interrupt in a SimpleAPI call such as the one "is_query_canceled()" makes.
		 * Such an interrupt would otherwise cancel whatever M code runs next.
		 */
		canceled = is_query_canceled(callback);
		if (canceled) {
			CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
			/* Use QUERY_CANCELED (and not a literal -1) so that this remains distinguishable from
			 * SOCK_OP_FAIL, which the callback status forwarded below can also evaluate to.
			 */
			return QUERY_CANCELED;
		}
		assert(!config->is_rocto || (NULL != parms));
		/* Note: The "callback" function only relies on "stmt.type" so it is okay for other fields to be uninitialized */
		stmt.type = parse_context->command_tag;
		status = (*callback)(&stmt, cursorId, parms, filename, msg_type);
		if (0 != status) {
			CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
			/* Return the callback status as is (instead of a flattened 1) so that a rocto client
			 * disconnect detected while sending result rows (SOCK_OP_SHUTDOWN) is propagated to
			 * "rocto_main_loop()" instead of being reported as a generic error. Note that the non-rocto
			 * callback ("print_temporary_table()") only ever returns 0 or 1 for this statement type, so
			 * this does not alter the exit status of the "octo" command line utility.
			 */
			return status;
		}
		// Deciding to free the select_STATEMENT etc. must be done by the caller, as they may want to rerun it or send
		// row descriptions hence the decision to not free the memory_chunk below.
		free_memory_chunks = FALSE;
		break;
	case discard_xrefs_STATEMENT: /* DISCARD XREFS */
	case discard_all_STATEMENT:   /* DISCARD ALL */
		if (in_sql_transaction) {
			ERROR(ERR_TRANSACTION_NO_UPDATES, "");
			CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
			return 1;
		}
		/* Initialize a few variables to NULL at the start. They are used in the CLEANUP_AND_RETURN_WITH_ERROR and
		 * CLEANUP_AND_RETURN_IF_NOT_YDB_OK macro as parameters (we cannot use NULL literal there due to compile errors).
		 */
		buffer = NULL;
		spcfc_buffer = NULL;
		null_query_lock = NULL;
		/* Now release the shared query lock and get an exclusive query lock to do changes to plans/xrefs/triggers.
		 * DISCARD XREFS of one table waits for that table's index build. Other forms cover every table, so wait for all.
		 */
		tablename = (char *)ALL_TABLES; /* Replaced by the table name for DISCARD XREFS of one table */
		if (result_type == discard_xrefs_STATEMENT) {
			SqlDiscardXrefs *discard_xrefs;

			UNPACK_SQL_STATEMENT(discard_xrefs, result, discard_xrefs);
			if (discard_xrefs->type == DISCARD_XREFS_TABLE)
				tablename = discard_xrefs->table_name->v.value->v.string_literal;
		}
		status = lock_ddl_after_builds_of(tablename);
		if (status != YDB_OK)
			CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, null_query_lock, &cursor_ydb_buff);
		/* Start from empty counts of what was discarded (see "report_discard_counts()") */
		status = delete_discard_counts();
		CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
		if (result_type == discard_all_STATEMENT) {
			int plans_status;

			/* DISCARD ALL is DISCARD XREFS, and then the discard of every plan.
			 *
			 * First discard every cross reference, with an INFO message that names each one. That drops every index,
			 * automatic or made by CREATE INDEX. FALSE: the last call below discards every plan anyway.
			 */
			status = discard_indexes_and_xrefs(NULL, FALSE);
			/* Then, as DISCARD XREFS does, let the M routine do what is left for each table */
			if (status == YDB_OK) {
				status = ydb_ci("_ydboctoDiscardXREFS");
				YDB_ERROR_CHECK(status);
			}
			/* Then discard the plans of all tables and views. This call-in keeps every index, as it is also
			 * what a plan-format upgrade calls ("auto_upgrade_plan_definition_if_needed()"). Here none is left.
			 * This is done after a failure above too: a plan that is left would build again a cross reference
			 * that was discarded before the failure.
			 */
			plans_status = ydb_ci("_ydboctoDiscardAllPlans");
			YDB_ERROR_CHECK(plans_status);
			if (status == YDB_OK)
				status = plans_status; /* Otherwise, the first failure is the one to report */
		} else if (tablename[0] == '\0') {
			/* DISCARD XREFS of all tables.
			 * First discard every cross reference, with an INFO message that names each one, and the plans of
			 * each table that had one. The M routine then does what is left for each table.
			 */
			status = discard_indexes_and_xrefs(NULL, TRUE);
			if (status == YDB_OK) {
				status = ydb_ci("_ydboctoDiscardXREFS");
				YDB_ERROR_CHECK(status);
			}
		} else {
			/* DISCARD XREFS of one table */
			/* Determine if a node with the given name exists in ^%ydboctoschema.
			 * If it does check if its a table by looking at the value stored.
			 * A table will have ^%ydboctoschema(table_name)=OCTOLIT_TABLE.
			 * A view or index has OCTOLIT_VIEW or OCTOLIT_INDEX there instead.
			 */
			ydb_buffer_t schema_global;
			YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);

			ydb_buffer_t sub;
			YDB_STRING_TO_BUFFER(tablename, &sub);

			ydb_buffer_t node_value;
			char	     node_value_buff[OCTO_MAX_IDENT + 1];
			node_value.buf_addr = node_value_buff;
			node_value.len_alloc = sizeof(node_value_buff) - 1; /* reserve 1 byte for null terminator */
			/* M: SET nodeValue=$GET(^%ydboctoschema(tableName)) */
			status = ydb_get_s(&schema_global, 1, &sub, &node_value);

			boolean_t node_found = TRUE, is_table = FALSE;
			switch (status) {
			case YDB_OK:
				// A node of the given name exists in ^%ydboctoschema.
				// Note whether its stored value marks a table; views and both kinds of index are rejected below.
				assert(node_value.len_alloc > node_value.len_used); /* Ensure space for null terminator */
				node_value.buf_addr[node_value.len_used] = '\0';    /* Null terminate string */
				is_table = strcmp(node_value.buf_addr, OCTOLIT_TABLE) == 0;
				// Any value other than table, view, index or automatic index means the schema is corrupt.
				assert(is_table || strcmp(node_value.buf_addr, OCTOLIT_VIEW) == 0
				       || strcmp(node_value.buf_addr, OCTOLIT_INDEX) == 0
				       || strcmp(node_value.buf_addr, OCTOLIT_AUTOINDEX) == 0);
				break;
			case YDB_ERR_GVUNDEF:
				// No nodes of the given name exist
				node_found = FALSE;
				break;
			default:
				YDB_ERROR_CHECK(status);
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
				break;
			}
			if (!node_found) {
				/* No type node, so no such name */
				issue_unknown_relation_error(tablename, NULL, TRUE);
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}
			if (!is_table) {
				/* The name is a view, an index or an automatic index instead */
				ERROR(ERR_WRONG_TYPE, tablename, OCTOLIT_A_TABLE);
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}
			ydb_buffer_t dxref_table_name_buffer;
			YDB_STRING_TO_BUFFER(tablename, &dxref_table_name_buffer);
			ci_param1.address = dxref_table_name_buffer.buf_addr;
			ci_param1.length = dxref_table_name_buffer.len_used;
			/* As for every table above, but for this one table */
			status = discard_indexes_and_xrefs(tablename, TRUE);
			if (status == YDB_OK) {
				status = ydb_ci("_ydboctoDiscardXREFTable", &ci_param1);
				YDB_ERROR_CHECK(status);
			}
		}
		/* Count what was discarded. This comes before the check of "status", so that it is also done after a failure.
		 * The error message of a failure was issued where it happened, above or in "discard_indexes_and_xrefs()".
		 */
		report_discard_counts();
		if (status != YDB_OK)
			CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
		status = ydb_lock_decr_s(&query_lock[0], 1, &query_lock[1]); /* Release exclusive query lock */
		if (YDB_OK != status) {
			/* Signal an error using the standard macro but reset a few variables to NULL as those
			 * parts of the cleanup should not be done in this part of the code.
			 */
			assert(NULL == buffer);
			assert(NULL == spcfc_buffer);
			assert(NULL == null_query_lock);
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, null_query_lock,
							 &cursor_ydb_buff);
		}
		release_query_lock = FALSE; /* Set variable to FALSE so we do not try releasing same lock later */
		PRINT_COMMAND_TAG((discard_all_STATEMENT == result_type) ? DISCARD_ALL_COMMAND_TAG : DISCARD_XREFS_COMMAND_TAG);
		break;
	case truncate_table_STATEMENT: /* TRUNCATE TABLE */
		if (in_sql_transaction) {
			ERROR(ERR_TRANSACTION_NO_UPDATES, "");
			CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
			return 1;
		}
		/* TRUNCATE removes the row data by KILLing each table's data global through a top-level M
		 * call-in (see "truncate_tables"), like DROP TABLE. Running the KILL through M lets name
		 * indirection resolve an extended-reference GLOBAL.
		 */
		status = truncate_tables(result);
		if (YDB_OK == status) {
			PRINT_COMMAND_TAG(TRUNCATE_TABLE_COMMAND_TAG);
		} else {
			CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
			return 1;
		}
		break;
	case drop_table_STATEMENT:   /* DROP TABLE */
	case create_table_STATEMENT: /* CREATE TABLE */
		if (in_sql_transaction) {
			ERROR(ERR_TRANSACTION_NO_UPDATES, "");
			CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
			return 1;
		}
		/* Note that DROP TABLE is very similar to DROP FUNCTION, and changes to either may need to be
		 * reflected in the other.
		 */
		/* Note that CREATE TABLE is very similar to CREATE FUNCTION, and changes to either may need to be
		 * reflected in the other.
		 */
		table_name_buffer = &table_name_buffers[0];
		/* Initialize a few variables to NULL at the start. They are really used much later but any calls to
		 * CLEANUP_AND_RETURN_WITH_ERROR and CLEANUP_AND_RETURN_IF_NOT_YDB_OK before then need this so they skip freeing
		 * this.
		 */
		buffer = NULL;
		spcfc_buffer = NULL;
		null_query_lock = NULL;
		/* Now release the shared query lock and get an exclusive query lock to do DDL changes.
		 * DROP TABLE first waits for its table's index build (if running).
		 * CREATE TABLE waits for none: its table is new, so has no build.
		 * Only octo-seed load replaces a table (DROP TABLE + CREATE TABLE); its caller already waited for every build.
		 * DROP TABLE uses the stored table name from here on, e.g. "names" for "public.names". So it waits for the
		 * build lock of that name, and drops the table's definition, which it otherwise left in place.
		 */
		if (result_type == drop_table_STATEMENT) {
			UNPACK_SQL_STATEMENT(drop_table, result, drop_table);
			UNPACK_SQL_STATEMENT(value, drop_table->table_name, value);
			/* Two callers give a name that is already the stored name, and must not have it looked up:
			 *   1) The octo-seed load, which never reads the table.
			 *   2) The upgrade of a database from before YDBOcto#929, which stored unquoted table names in upper
			 *      case. It runs DROP TABLE IF EXISTS "NAMES" KEEPDATA and then CREATE TABLE names. By then
			 *      "auto_upgrade_binary_table_or_view_definition_helper()" has stored a new binary definition
			 *      under the old name "NAMES", and the table name inside that definition is the new one, "names".
			 *      A lookup would turn "NAMES" into "names", a name that has no record yet. So the DROP TABLE
			 *      would drop nothing, and the CREATE TABLE would fail with ERR_DUPLICATE_PRIMARY_KEY_CONSTRAINT.
			 */
			if (!config->in_auto_load_octo_seed && !config->is_auto_upgrade_octo929)
				value->v.reference = stored_table_name(value->v.reference);

			status = lock_ddl_after_builds_of(value->v.reference);
		} else
			status = lock_ddl_after_builds_of(NO_TABLES);
		if (status != YDB_OK)
			CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, null_query_lock, &cursor_ydb_buff);
		/* Note: "null_query_lock" used above as we do not have any query lock to release
		 * at this point since query lock grab failed.
		 */
		if ((drop_table_STATEMENT == result_type) && !config->in_auto_load_octo_seed) {
			UNPACK_SQL_STATEMENT(drop_table, result, drop_table);
			UNPACK_SQL_STATEMENT(value, drop_table->table_name, value);
			tablename = value->v.reference;
			table_stmt = find_view_or_table(tablename);
			if (NULL == table_stmt) {
				/* Table to be dropped does not exist. */
				if (is_index_name(tablename)) {
					/* The name is an index. PostgreSQL issues this error even with IF EXISTS. */
					ERROR(ERR_WRONG_TYPE, tablename, OCTOLIT_A_TABLE);
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				}
				if (FALSE == drop_table->if_exists_specified) {
					/* The DROP TABLE statement does not specify IF EXISTS. Issue error. */
					ERROR(ERR_CANNOT_DROP_TABLE, tablename);
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				} else {
					/* The DROP TABLE statement specifies IF EXISTS. Issue info message. */
					INFO(INFO_TABLE_DOES_NOT_EXIST, tablename);
					PRINT_COMMAND_TAG(DROP_TABLE_COMMAND_TAG);
					CLEANUP_AND_RETURN_WITH_SUCCESS(memory_chunks, buffer, spcfc_buffer, query_lock,
									&cursor_ydb_buff);
				}
			} else if (!config->is_auto_upgrade_octo929) {
				/* Check if a View relies on this table. If so, disallow the DROP TABLE.
				 * We don't want to issue this error in case of the YDBOcto#929 auto upgrade (where it is
				 * possible for such scenarios to arise but it is okay because we are going to recreate all
				 * tables/functions/views and so all dependencies are going to be recomputed. Hence the
				 * "else if (!config->is_auto_upgrade_octo929)" check above.
				 */
				if (create_table_STATEMENT != table_stmt->type) {
					// issue an error and clean up
					ERROR(ERR_WRONG_TYPE, tablename, OCTOLIT_A_TABLE);
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				}
				/* If a View relies on this table, we would see gvn nodes of the following form
				 * exist in the database.
				 *	^ydboctoocto("tableviewdependency","NAMES","V1")=""
				 * where
				 *	"NAMES" = table name
				 *	"V1" = view name
				 * Therefore check if ^%ydboctoocto("tableviewdependency","NAMES",*)
				 * nodes exist and if so issue an error.
				 */
				// gvn_subs[0] -> ^%ydboctoocto
				// gvn_subs[1] -> "tableviewdependency"
				// gvn_subs[2] -> table_name
				ydb_buffer_t gvn_subs[4];
				YDB_STRING_TO_BUFFER(config->global_names.octo, &gvn_subs[0]);
				YDB_LITERAL_TO_BUFFER(OCTOLIT_TABLEVIEWDEPENDENCY, &gvn_subs[1]);
				YDB_STRING_TO_BUFFER(tablename, &gvn_subs[2]);

				char view_name_buffer[OCTO_MAX_IDENT + 1];
				gvn_subs[3].buf_addr = view_name_buffer;
				gvn_subs[3].len_alloc = sizeof(view_name_buffer) - 1; /* reserve 1 byte for null terminator */
				gvn_subs[3].len_used = 0;
				status = ydb_subscript_next_s(&gvn_subs[0], 3, &gvn_subs[1], &gvn_subs[3]);
				if (YDB_ERR_NODEEND != status) {
					/* There is atleast one view which relies on this table. Issue error */
					YDB_ERROR_CHECK(status);
					if (YDB_OK != status) {
						CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
									      &cursor_ydb_buff);
					}
					gvn_subs[3].buf_addr[gvn_subs[3].len_used] = '\0'; /* null terminate view name */
					ERROR(ERR_DROP_TABLE_DEPENDS_ON_VIEW, tablename, gvn_subs[3].buf_addr);
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				}
			}
			UNPACK_SQL_STATEMENT(table, table_stmt, create_table);
			ok_to_drop = TRUE;
		} else {
			if (drop_table_STATEMENT == result_type) {
				UNPACK_SQL_STATEMENT(drop_table, result, drop_table);
				UNPACK_SQL_STATEMENT(value, drop_table->table_name, value);
				assert(OPTIONAL_KEEPDATA == drop_table->drop_data_retention);
				table = NULL; /* To avoid false [-Wmaybe-uninitialized] warning */
			} else {
				UNPACK_SQL_STATEMENT(table, result, create_table);
				UNPACK_SQL_STATEMENT(value, table->tableName, value);
				drop_table = NULL; /* To avoid false [-Wmaybe-uninitialized] warning */
			}
			tablename = value->v.reference;
			/* If auto load of octo-seed.sql is in progress, a CREATE TABLE must do a DROP TABLE. */
			ok_to_drop = config->in_auto_load_octo_seed;
		}
		/* First get a ydb_buffer_t of the table name into "table_name_buffer" */
		YDB_STRING_TO_BUFFER(tablename, table_name_buffer);
		if (config->is_auto_upgrade_octo929) {
			/* Note down that a CREATE TABLE or DROP TABLE with this table name happened.
			 * Later used to avoid duplicate CREATE TABLE/DROP TABLE calls during the auto upgrade process.
			 */
			ydb_buffer_t ydbocto929, table_subs[2];
			char	     subs0_buff[INT32_TO_STRING_MAX];

			YDB_LITERAL_TO_BUFFER(OCTOLIT_YDBOCTO929, &ydbocto929);
			table_subs[0].buf_addr = subs0_buff;
			table_subs[0].len_alloc = sizeof(subs0_buff);
			table_subs[0].len_used = snprintf(table_subs[0].buf_addr, table_subs[0].len_alloc, "%d", result_type);
			table_subs[1] = *table_name_buffer;
			status = ydb_set_s(&ydbocto929, 2, &table_subs[0], NULL);
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
		}
		if (ok_to_drop) {
			/* DROP TABLE */
			/* If we are doing auto load of octo-seed.sql and encountering DROP TABLE commands etc., we should not
			 * be deleting any globals corresponding to the UNIQUE constraints as they hold constraint enforcement
			 * information.
			 */
			assert(config->in_auto_load_octo_seed || config->is_auto_upgrade_octo929 || (NULL != table));
			/* The "(NULL != table)" check below is not needed (due to the assert above) but is needed to
			 * avoid false [clang-analyzer-core.NullDereference] warnings from clang-tidy.
			 */
			if (!config->in_auto_load_octo_seed && !config->is_auto_upgrade_octo929 && (NULL != table)) {
				/* Delete globals that maintained UNIQUE constraints (if any) for this table */
				SqlColumn *start_column, *cur_column;
				UNPACK_SQL_STATEMENT(start_column, table->columns, column);
				cur_column = start_column;
				do {
					SqlOptionalKeyword *start_keyword, *cur_keyword;
					UNPACK_SQL_STATEMENT(start_keyword, cur_column->keywords, keyword);
					cur_keyword = start_keyword;
					do {
						switch (cur_keyword->keyword) {
						case UNIQUE_CONSTRAINT:;
							SqlConstraint *constraint;
							UNPACK_SQL_STATEMENT(constraint, cur_keyword->v, constraint);
							UNPACK_SQL_STATEMENT(value, constraint->v.uniq_gblname, value);

							ydb_buffer_t uniq_gblname;
							YDB_STRING_TO_BUFFER(value->v.string_literal, &uniq_gblname);
							status = ydb_delete_s(&uniq_gblname, 0, NULL, YDB_DEL_TREE);
							CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer,
											 spcfc_buffer, query_lock,
											 &cursor_ydb_buff);
							break;
						default:
							break;
						}
						cur_keyword = cur_keyword->next;
					} while (cur_keyword != start_keyword);
					cur_column = cur_column->next;
				} while (cur_column != start_column);
			}
			/* Check if OIDs were created for this table.
			 * If so, delete those nodes from the catalog now that this table is going away.
			 */
			status = delete_table_or_view_from_pg_class(table_name_buffer);
			if (0 != status) {
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}

			/* DROP TABLE cascades to its indexes: silently drop each dependent index (with an INFO message)
			 * rather than blocking as is done for views -- an index has no independent meaning once its
			 * table is gone. Do this before the table's own catalog entry is KILLed below.
			 */
			{
				ydb_buffer_t idx_octo_global, idx_dep_subs[3];
				char	     dep_index_name_buff[OCTO_MAX_IDENT + 1];

				YDB_STRING_TO_BUFFER(config->global_names.octo, &idx_octo_global);
				YDB_LITERAL_TO_BUFFER(OCTOLIT_TABLEINDEXDEPENDENCY, &idx_dep_subs[0]);
				idx_dep_subs[1] = *table_name_buffer;
				idx_dep_subs[2].buf_addr = dep_index_name_buff;
				idx_dep_subs[2].len_alloc
				    = sizeof(dep_index_name_buff) - 1; /* reserve 1 byte for null terminator */
				idx_dep_subs[2].len_used = 0;
				IndexDefinition dep_index_defn;
				for (;;) {
					boolean_t found, is_auto;

					/* M: SET indexName=$ORDER(^%ydboctoocto("tableindexdependency",tableName,indexName)) */
					status = ydb_subscript_next_s(&idx_octo_global, 3, &idx_dep_subs[0], &idx_dep_subs[2]);
					if (status == YDB_ERR_NODEEND)
						break;
					CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock,
									 &cursor_ydb_buff);
					idx_dep_subs[2].buf_addr[idx_dep_subs[2].len_used] = '\0';

					found = find_index_or_autoindex(idx_dep_subs[2].buf_addr, &dep_index_defn, &is_auto);
					assert(found);
					if (!found)
						continue; /* Should not happen; skip defensively */
					/* Delete the index's record, and its xrefs unless another index's record names them */
					boolean_t unused_discarded;
					status = drop_index_and_xrefs(idx_dep_subs[2].buf_addr, FALSE, &unused_discarded);
					CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock,
									 &cursor_ydb_buff);
					/* Say so for every index, automatic or made by CREATE INDEX: "\d" lists both kinds */
					INFO(INFO_INDEX_DROPPED_WITH_TABLE, idx_dep_subs[2].buf_addr, tablename);
				}
				/* Now that all dependent indexes are gone, remove the (now-empty) dependency subtree itself. */
				/* M: KILL ^%ydboctoocto("tableindexdependency",tableName) */
				status = ydb_delete_s(&idx_octo_global, 2, &idx_dep_subs[0], YDB_DEL_TREE);
				CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock,
								 &cursor_ydb_buff);
			}

			ydb_buffer_t	     gvname_buff;
			enum OptionalKeyword retention = NO_KEYWORD;
			if (drop_table_STATEMENT == result_type) {
				retention = drop_table->drop_data_retention;
				assert((OPTIONAL_KEEPDATA == retention) || (NULL != table));
			}
			/* The "(NULL != table)" check below is not needed (due to the assert above) but is needed to
			 * avoid false [clang-analyzer-core.NullDereference] warnings from clang-tidy.
			 */
			if ((OPTIONAL_KEEPDATA != retention) && (NULL != table) && table->readwrite) {
				/* If we are doing auto-load of octo-seed.sql, we have not yet upgraded the binary table
				 * definitions. Therefore, we should never come here as the below macro call tries to use
				 * the "table->keyword" structure and it won't be valid until the binary definition is upgraded.
				 * This is taken care of by ensuring all "DROP TABLE" commands in "octo-seed.sql" have KEEPDATA
				 * in them. Hence the below assert.
				 */
				assert(!config->in_auto_load_octo_seed);
				POPULATE_GVN_BUFFER_FROM_TABLE(gvname_buff, table);
			} else {
				YDB_STRING_TO_BUFFER("", &gvname_buff);
			}
			/* Call an M routine to discard all plans, xrefs and triggers associated with the table being
			 * created/dropped. Cannot use SimpleAPI for at least one step (deleting the triggers). Hence using M for
			 * all the steps.
			 */
			ci_param1.address = table_name_buffer->buf_addr;
			ci_param1.length = table_name_buffer->len_used;
			ci_param2.address = gvname_buff.buf_addr;
			ci_param2.length = gvname_buff.len_used;
			status = ydb_ci("_ydboctoDiscardTable", &ci_param1, &ci_param2);
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			/* Now that OIDs and plan nodes have been cleaned up, dropping the table is a simple
			 *	KILL ^%ydboctoschema(TABLENAME)
			 */
			status = ydb_delete_s(&schema_global, 1, table_name_buffer, YDB_DEL_TREE);
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			if (!config->in_auto_load_octo_seed && !config->is_auto_upgrade_octo929) {
				/* Drop the table from the local cache */
				status = drop_schema_from_local_cache(table_name_buffer, TableSchema, NULL);
				if (YDB_OK != status) {
					/* YDB_ERROR_CHECK would already have been done inside "drop_schema_from_local_cache()" */
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				}
			}
		}
		if (create_table_STATEMENT == result_type) {
			/* CREATE TABLE case. More processing needed. */
			int text_table_defn_length;

			if (!ok_to_drop) {
				boolean_t in_use;

				/* Check if a table, view or index of that name already exists */
				status = check_relation_name_in_use(tablename, &in_use);
				CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock,
								 &cursor_ydb_buff);
				if (in_use) {
					/* Table already exists. */
					if (FALSE == table->if_not_exists_specified) {
						/* The CREATE TABLE statement does not specify IF NOT EXISTS. Issue error. */
						ERROR(ERR_CANNOT_CREATE_TABLE, tablename);
						CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
									      &cursor_ydb_buff);
					} else {
						/* The CREATE TABLE statement specifies IF NOT EXISTS. Issue info message. */
						INFO(INFO_TABLE_ALREADY_EXISTS, tablename);
						PRINT_COMMAND_TAG(CREATE_TABLE_COMMAND_TAG);
						CLEANUP_AND_RETURN_WITH_SUCCESS(memory_chunks, buffer, spcfc_buffer, query_lock,
										&cursor_ydb_buff);
					}
				}
			}
			/* OCTO1122: Validate that the table's GLOBAL can be accessed before storing the table
			 * definition. A GLOBAL can be an extended reference (e.g. ^[""x.gld""]glvn) whose global
			 * directory the user typed incorrectly (a ".dat" database file instead of a ".gld" global
			 * directory file) or that does not exist. Such a table cannot be queried and, if READWRITE,
			 * cannot even be dropped later, because DROP TABLE does a "KILL @global" that forces YottaDB to
			 * resolve the extended reference and fails. So reject the bad GLOBAL here at CREATE TABLE time
			 * instead. The check is a simple $DATA(@global) done through the "_ydboctoValidateGlobal" M
			 * call-in (the SimpleAPI cannot be used here as it rejects extended references). If the global
			 * cannot be accessed, "ydb_ci()" returns a YDB error (e.g. %YDB-E-ZGBLDIRACC naming the
			 * offending global directory file); report it and abort the CREATE TABLE.
			 * This is skipped during auto-load of octo-seed and the YDBOcto#929 auto-upgrade: those paths
			 * recreate tables whose GLOBALs were already validated at their original CREATE.
			 */
			if (!config->in_auto_load_octo_seed && !config->is_auto_upgrade_octo929) {
				ydb_buffer_t global_buff;

				POPULATE_GVN_BUFFER_FROM_TABLE(global_buff, table);
				ci_param1.address = global_buff.buf_addr;
				ci_param1.length = global_buff.len_used;
				status = ydb_ci("_ydboctoValidateGlobal", &ci_param1);
				CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock,
								 &cursor_ydb_buff);
			}
			memstream = open_memstream(&buffer, &buffer_size);
			if (NULL == memstream) {
				ERROR(ERR_SYSCALL_WITH_ARG, "open_memstream()", errno, strerror(errno), "memstream");
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}
			text_table_defn_length = emit_create_table(memstream, result);
			fclose(memstream); // at this point "buffer" and "buffer_size" are usable
			if (0 > text_table_defn_length) {
				// Error messages for the negative status would already have been issued in
				// "emit_create_table"
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}
			INFO(INFO_TEXT_REPRESENTATION,
			     buffer); /* print the converted text representation of the CREATE TABLE command */

			/* Store the text representation of the CREATE TABLE statement:
			 *	^%ydboctoschema(table_name,OCTOLIT_TEXT)
			 */
			status = store_table_definition(table_name_buffers, buffer, text_table_defn_length, TRUE);
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			free(buffer);
			buffer = NULL; /* So CLEANUP_AND_RETURN_WITH_ERROR* macro calls below do not try "free(buffer)" */
			/* First store table name in catalog. As we need that OID to store in the binary table definition.
			 * The below call also sets table->oid which is needed before the call to "compress_statement" as
			 * that way the oid also gets stored in the binary table definition.
			 */
			status = store_table_or_view_in_pg_class(result, table_name_buffer);
			/* Cannot use CLEANUP_AND_RETURN_IF_NOT_YDB_OK macro here because the above function could set
			 * status to 1 to indicate an error (not necessarily a valid YDB_ERR_* code). In case it is a
			 * YDB error code, the YDB_ERROR_CHECK call would have already been done inside "store_table_in_pg_class"
			 * so all we need to do here is check if status is not 0 (aka YDB_OK) and if so invoke
			 * CLEANUP_AND_RETURN_WITH_ERROR.
			 */
			if (YDB_OK != status) {
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}
			compress_statement(result, &spcfc_buffer, &length, FALSE); /* Sets "spcfc_buffer" to "malloc"ed storage */
			assert(NULL != spcfc_buffer);
			status = store_table_definition(table_name_buffers, spcfc_buffer, length, FALSE);
			free(spcfc_buffer);  /* free buffer that was "malloc"ed in "compress_statement" */
			spcfc_buffer = NULL; /* Now that we did a "free", reset it to NULL */
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
		}
		status = ydb_lock_decr_s(&query_lock[0], 1, &query_lock[1]); /* Release exclusive query lock */
		if (YDB_OK != status) {
			/* Signal an error using the standard macro but reset few variables to NULL as those parts of the
			 * cleanup should not be done in this part of the code.
			 */
			assert(NULL == buffer);
			spcfc_buffer = NULL;
			assert(NULL == null_query_lock);
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, null_query_lock,
							 &cursor_ydb_buff);
		}
		if (drop_table_STATEMENT == result_type) {
			PRINT_COMMAND_TAG(DROP_TABLE_COMMAND_TAG);
		} else {
			PRINT_COMMAND_TAG(CREATE_TABLE_COMMAND_TAG);
		}
		release_query_lock = FALSE; /* Set variable to FALSE so we do not try releasing same lock later */
		break;			    /* OCTO_CFREE(memory_chunks) will be done after the "break" */
	case drop_view_STATEMENT:;	    /* DROP VIEW */
	case create_view_STATEMENT:	    /* CREATE VIEW */
		if (in_sql_transaction) {
			ERROR(ERR_TRANSACTION_NO_UPDATES, "");
			CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
			return 1;
		}
		/* Complete view definition in case this is a create_view_STATEMENT.
		 * This helps to avoid asterisk related parsing issues. Refer to the following comment for more details
		 * https://gitlab.com/YottaDB/DBMS/YDBOcto/-/merge_requests/1378#note_1380319421
		 * Similar code exists in src/auto_upgrade_binary_table_or_view_definition_helper.c any change here needs to be
		 * done there as well
		 */
		if (create_view_STATEMENT == result_type) {
			result = view_definition(result, parse_context);
			if (NULL == result) {
				CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
				return 1;
			}
		}
		/* Following code is similar to CREATE TABLE and DROP TABLE code block.
		 * Any changes to either code block may need to be reflected in the other.
		 */
		ydb_buffer_t  view_name_buffers[3];
		ydb_buffer_t *view_name_buffer;
		view_name_buffer = &view_name_buffers[0];
		/* Initialize a few variables to NULL at the start. They are really used much later but any calls to
		 * CLEANUP_AND_RETURN_WITH_ERROR and CLEANUP_AND_RETURN_IF_NOT_YDB_OK before then need this so they skip freeing
		 * this.
		 */
		buffer = NULL;
		spcfc_buffer = NULL;
		null_query_lock = NULL;
		/* Now release the shared query lock and get an exclusive query lock to do DDL changes.
		 * No index build reads a view, so NO_TABLES avoids waiting for index builds of tables.
		 */
		status = lock_ddl_after_builds_of(NO_TABLES);
		if (status != YDB_OK)
			CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, null_query_lock, &cursor_ydb_buff);
		/* Note: "null_query_lock" used above as we do not have any query lock to release as this point
		 * since query lock grab failed.
		 */
		/* First get a ydb_buffer_t of the view name into "view_name_buffer" */
		SqlDropViewStatement *drop_view;
		SqlView		     *view;
		char		     *viewname;
		boolean_t	      is_view = FALSE, node_found = TRUE;
		if (drop_view_STATEMENT == result_type) {
			UNPACK_SQL_STATEMENT(drop_view, result, drop_view);
			UNPACK_SQL_STATEMENT(value, drop_view->view_name, value);
			viewname = value->v.reference;

			/* Determine if a node with the given name exists in ^%ydboctoschema.
			 * If it does check if its a view by looking at the value stored.
			 * If it is a view the node will be of the following form:
			 * A view will have ^%ydboctoschema(view_name)=OCTOLIT_VIEWS
			 */
			ydb_buffer_t schema_global;
			YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);

			ydb_buffer_t sub;
			YDB_STRING_TO_BUFFER(viewname, &sub);

			ydb_buffer_t node_value;
			char	     node_value_buff[OCTO_MAX_IDENT + 1];
			node_value.buf_addr = node_value_buff;
			node_value.len_alloc = sizeof(node_value_buff) - 1; /* reserve 1 byte for null terminator */
			status = ydb_get_s(&schema_global, 1, &sub, &node_value);
			switch (status) {
			case YDB_OK:
				// A node of the given name exists in ^%ydboctoschema
				// Check if the value stored is a view by looking at its value.
				assert(node_value.len_alloc > node_value.len_used); /* Ensure space for null terminator */
				node_value.buf_addr[node_value.len_used] = '\0';    /* Null terminate string */
				is_view = (0 == strcmp(node_value.buf_addr, OCTOLIT_VIEW)) ? TRUE : FALSE;
				break;
			case YDB_ERR_GVUNDEF:
				// No nodes of the given name exist
				node_found = FALSE;
				break;
			default:
				YDB_ERROR_CHECK(status);
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
				break;
			}
			if (!node_found) {
				/* View to be dropped does not exist. Nor does an index of that name: the record of an index is a
				 * node of the same global, which was found missing just above. And DROP VIEW takes no schema before
				 * the name, which "is_index_name()" would skip. The "!is_view" check below is the one that rejects
				 * the name of an index, with or without IF EXISTS, as PostgreSQL does.
				 */
				assert(!is_index_name(viewname));
				if (FALSE == drop_view->if_exists_specified) {
					// ERR_CANNOT_DROP_VIEW if no view exists and IF EXISTS not specified
					ERROR(ERR_CANNOT_DROP_VIEW, viewname);
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				} else {
					// INFO
					INFO(INFO_VIEW_DOES_NOT_EXIST, viewname);
					PRINT_COMMAND_TAG(DROP_VIEW_COMMAND_TAG);
					CLEANUP_AND_RETURN_WITH_SUCCESS(memory_chunks, buffer, spcfc_buffer, query_lock,
									&cursor_ydb_buff);
				}
			} else if (!config->is_auto_upgrade_octo929) {
				/* Check if another view relies on this view. If so, disallow the DROP VIEW.
				 * We don't want to issue this error in case of the YDBOcto#929 auto upgrade (where it is
				 * possible for such scenarios to arise but it is okay because we are going to recreate all
				 * tables/functions/views and so all dependencies are going to be recomputed. Hence the
				 * "else if (!config->is_auto_upgrade_octo929)" check above.
				 */
				if (!is_view) {
					ERROR(ERR_WRONG_TYPE, viewname, OCTOLIT_A_VIEW);
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				}
				/* When a view relies on this view, we should see gvn nodes of the following form
				 * exist in the database.
				 *	^%ydboctoocto("viewdependency","V1","fromview","V2")=""
				 * where
				 *	"V1" = view name being dropped
				 *	"V2" = view name which depends on this view
				 * Therefore check if ^%ydboctoocto("viewdependency","V1","fromview",*)
				 * nodes exist and if so issue an error.
				 */
				// gvn_subs[0] -> ^%ydboctoocto
				// gvn_subs[1] -> "viewdependency"
				// gvn_subs[2] -> view_name
				// gvn_subs[3] -> "fromview"
				ydb_buffer_t gvn_subs[6];
				YDB_STRING_TO_BUFFER(config->global_names.octo, &gvn_subs[0]);
				YDB_LITERAL_TO_BUFFER(OCTOLIT_VIEWDEPENDENCY, &gvn_subs[1]);
				YDB_STRING_TO_BUFFER(viewname, &gvn_subs[2]);
				YDB_LITERAL_TO_BUFFER(OCTOLIT_FROMVIEW, &gvn_subs[3]);
				char view_name_buffer[OCTO_MAX_IDENT + 1];
				gvn_subs[4].buf_addr = view_name_buffer;
				gvn_subs[4].len_alloc = sizeof(view_name_buffer) - 1; /* reserve 1 byte for null terminator */
				gvn_subs[4].len_used = 0;
				status = ydb_subscript_next_s(&gvn_subs[0], 4, &gvn_subs[1], &gvn_subs[4]);
				if (YDB_ERR_NODEEND != status) {
					/* There is atleast one view which relies on this view. Issue error */
					YDB_ERROR_CHECK(status);
					if (YDB_OK != status) {
						CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
									      &cursor_ydb_buff);
					}
					gvn_subs[4].buf_addr[gvn_subs[4].len_used] = '\0'; /* null terminate view name */
					ERROR(ERR_DROP_VIEW_DEPENDS_ON_VIEW, viewname, gvn_subs[4].buf_addr);
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				}
			}
			YDB_STRING_TO_BUFFER(viewname, view_name_buffer);
			/* Check if OIDs were created for this view.
			 * If so, delete those nodes from the catalog now that this view is going away.
			 */
			status = delete_table_or_view_from_pg_class(view_name_buffer);
			if (0 != status) {
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}
			// No viewgvname population required as a view doesn't have a ^view global
			// Empty string is good enough parameter to indicate that this is Drop statement call
			ydb_buffer_t gvname_buff;
			YDB_STRING_TO_BUFFER("", &gvname_buff);

			/* discard all plans and dependency global nodes associated with the view being dropped.
			 */
			ci_param1.address = view_name_buffer->buf_addr;
			ci_param1.length = view_name_buffer->len_used;
			ci_param2.address = gvname_buff.buf_addr;
			ci_param2.length = gvname_buff.len_used;
			status = ydb_ci("_ydboctoDiscardView", &ci_param1, &ci_param2);
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);

			/* Now that OIDs and plan nodes have been clean up, dropping the view is a simple
			 * KILL ^%ydboctoschema(VIEWNAME)
			 */
			status = ydb_delete_s(&schema_global, 1, view_name_buffer, YDB_DEL_TREE);
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);

			/* View is stored in memory chunks which are free'd at the end of query execution,
			 * so no additional memory de-allocation required.
			 */
		} else {
			// CREATE VIEW case. More processing needed.
			assert(create_view_STATEMENT == result_type);

			// Check if a view, table or index of the same name already exists
			UNPACK_SQL_STATEMENT(view, result, create_view);
			UNPACK_SQL_STATEMENT(value, view->viewName, value);
			viewname = value->v.reference;
			boolean_t in_use;

			status = check_relation_name_in_use(viewname, &in_use);
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			if (in_use) {
				// View already exists.
				ERROR(ERR_CANNOT_CREATE_VIEW, viewname);
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}
			memstream = open_memstream(&buffer, &buffer_size);
			if (NULL == memstream) {
				ERROR(ERR_SYSCALL_WITH_ARG, "open_memstream()", errno, strerror(errno), "memstream");
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}

			// Emit text definition
			int text_view_defn_length = 0;
			text_view_defn_length += fprintf(memstream, "%.*s", cur_input_index - old_input_index,
							 input_buffer_combined + old_input_index);
			fclose(memstream); // at this point "buffer" and "buffer_size" are usable
			if (0 > text_view_defn_length) {
				// Cleanup the buffer and exit with error status
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}
			// Print the converted text representation of the CREATE VIEW command
			INFO(INFO_TEXT_REPRESENTATION, buffer);
			/* Store the text representation of the CREATE VIEW statement:
			 *	^%ydboctoschema(view_name,OCTOLIT_TEXT)
			 */
			YDB_STRING_TO_BUFFER(viewname, view_name_buffer);
			status = store_table_definition(view_name_buffer, buffer, text_view_defn_length, TRUE);
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			free(buffer);
			buffer = NULL; /* So CLEANUP_AND_RETURN_WITH_ERROR* macro calls below do not try "free(buffer)" */
			/* First store view name in catalog. As we need that OID to store in the binary view definition */
			status = store_table_or_view_in_pg_class(result, view_name_buffer);
			/* Cannot use CLEANUP_AND_RETURN_IF_NOT_YDB_OK macro here because the above function could set
			 * status to 1 to indicate an error (not necessarily a valid YDB_ERR_* code). In case it is a
			 * YDB error code, the YDB_ERROR_CHECK call would have already been done inside "store_table_in_pg_class"
			 * so all we need to do here is check if status is not 0 (aka YDB_OK) and if so invoke
			 * CLEANUP_AND_RETURN_WITH_ERROR.
			 */
			if (YDB_OK != status) {
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}
			compress_statement(result, &spcfc_buffer, &length, TRUE); /* Sets "spcfc_buffer" to "malloc"ed storage */
			assert(NULL != spcfc_buffer);
			status = store_table_definition(view_name_buffers, spcfc_buffer, length, FALSE);
			free(spcfc_buffer);  /* free buffer that was "malloc"ed in "compress_statement" */
			spcfc_buffer = NULL; /* Now that we did a "free", reset it to NULL */
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
		}

		status = ydb_lock_decr_s(&query_lock[0], 1, &query_lock[1]); /* Release exclusive query lock */
		if (YDB_OK != status) {
			/* Signal an error using the standard macro but reset few variables to NULL as those parts of the
			 * cleanup should not be done in this part of the code.
			 */
			assert(NULL == buffer);
			spcfc_buffer = NULL;
			assert(NULL == null_query_lock);
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, null_query_lock,
							 &cursor_ydb_buff);
		}
		if (drop_view_STATEMENT == result_type) {
			PRINT_COMMAND_TAG(DROP_VIEW_COMMAND_TAG);
		} else {
			PRINT_COMMAND_TAG(CREATE_VIEW_COMMAND_TAG);
		}
		release_query_lock = FALSE; /* Set variable to FALSE so we do not try releasing same lock later */
		break;			    /* OCTO_CFREE(memory_chunks) will be done after the "break" */
	case drop_index_STATEMENT:	    /* DROP INDEX */
	case create_index_STATEMENT:	    /* CREATE INDEX */
		if (in_sql_transaction) {
			ERROR(ERR_TRANSACTION_NO_UPDATES, "");
			CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
			return 1;
		}
		buffer = NULL;
		spcfc_buffer = NULL;
		null_query_lock = NULL;
		/* Now release the shared query lock and get an exclusive query lock to do DDL changes */
		if (result_type == drop_index_STATEMENT) {
			SqlDropIndexStatement *lock_drop_index;

			UNPACK_SQL_STATEMENT(lock_drop_index, result, drop_index);
			UNPACK_SQL_STATEMENT(value, lock_drop_index->indexName, value);
			status = lock_ddl_for_drop_index(value->v.reference);
		} else {
			SqlCreateIndexStatement *lock_create_index;

			/* Use the stored table name from here on, e.g. "names" for "public.names". So the build lock, its marker
			 * and the index's record all name the table as other processes look it up.
			 */
			UNPACK_SQL_STATEMENT(lock_create_index, result, create_index);
			UNPACK_SQL_STATEMENT(value, lock_create_index->tableName, value);
			value->v.reference = stored_table_name(value->v.reference);
			status = lock_ddl_after_builds_of(value->v.reference);
		}
		if (status != YDB_OK)
			CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, null_query_lock, &cursor_ydb_buff);
		if (drop_index_STATEMENT == result_type) {
			SqlDropIndexStatement *drop_index;
			char		      *indexname;
			ydb_buffer_t	       idx_table_buff;

			IndexDefinition index_defn;

			UNPACK_SQL_STATEMENT(drop_index, result, drop_index);
			UNPACK_SQL_STATEMENT(value, drop_index->indexName, value);
			indexname = value->v.reference;
			/* DROP INDEX drops an automatic index too, by the name that "\d" lists for it. A query that needs it
			 * builds it again.
			 */
			boolean_t is_automatic; /* Not used: both kinds of index are dropped the same way */
			if (!find_index_or_autoindex(indexname, &index_defn, &is_automatic)) {
				if (find_view_or_table(indexname) != NULL) {
					/* The name is a table or view. PostgreSQL issues this error even with IF EXISTS. */
					ERROR(ERR_WRONG_TYPE, indexname, OCTOLIT_AN_INDEX);
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				}
				if (!drop_index->if_exists_specified) {
					ERROR(ERR_CANNOT_DROP_INDEX, indexname);
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				} else {
					INFO(INFO_INDEX_DOES_NOT_EXIST, indexname);
					PRINT_COMMAND_TAG(DROP_INDEX_COMMAND_TAG);
					CLEANUP_AND_RETURN_WITH_SUCCESS(memory_chunks, buffer, spcfc_buffer, query_lock,
									&cursor_ydb_buff);
				}
			}
			/* Delete the index's record, and discard each column's xref unless another index's record names it.
			 * Forgetting the functions it uses lets DROP FUNCTION succeed again.
			 */
			YDB_STRING_TO_BUFFER(index_defn.table_name, &idx_table_buff);
			boolean_t any_column_actually_discarded;
			status = drop_index_and_xrefs(indexname, FALSE, &any_column_actually_discarded);
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);

			/* Discard the table's cached M plans if any column's AIM xref was removed.
			 * Without this, the old M plan would keep silently rebuilding its xref.
			 */
			if (any_column_actually_discarded) {
				ydb_string_t discard_plans_ci_table;
				discard_plans_ci_table.address = idx_table_buff.buf_addr;
				discard_plans_ci_table.length = idx_table_buff.len_used;
				status = ydb_ci("_ydboctoDiscardTablePlans", &discard_plans_ci_table);
				CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock,
								 &cursor_ydb_buff);
			}
		} else {
			assert(create_index_STATEMENT == result_type);
			SqlCreateIndexStatement *create_index;
			SqlColumnList		*start_cl, *cur_cl;
			char			*indexname, *idx_tablename;
			SqlStatement		*table_or_view_stmt;
			SqlTable		*idx_table;
			SqlColumn		*columns[OCTO_MAX_INDEX_COLUMNS];
			/* "display_texts[i]" is what "\d tablename"/pg_catalog show for list element i: a plain column's
			 * own name, or an expression element's canonical text, rebuilt from its tree by
			 * "get_index_expression_display_text()". "cache_keys[i]" is the key used to
			 * address Octo's own AIM bookkeeping ("^%ydbAIMOctoCache(table,KEY,...)") for that same element:
			 * identical to "display_texts[i]" for a plain column, or the generated transform routine's name
			 * for an expression element. See comments on "SqlKey.index_column_expression_routine"
			 * (logical_plan.h) for why an expression element needs a cache key distinct from its display
			 * text.
			 */
			char	 *display_texts[OCTO_MAX_INDEX_COLUMNS];
			char	 *cache_keys[OCTO_MAX_INDEX_COLUMNS];
			boolean_t is_expression[OCTO_MAX_INDEX_COLUMNS];
			/* The transform routine of an expression element, generated in memory while validating */
			char	    *routine_texts[OCTO_MAX_INDEX_COLUMNS] = {NULL};
			char	    *body_hashes[OCTO_MAX_INDEX_COLUMNS] = {NULL};
			int	     num_columns, col_i;
			ydb_buffer_t idx_tablename_buff;

			UNPACK_SQL_STATEMENT(create_index, result, create_index);
			UNPACK_SQL_STATEMENT(value, create_index->indexName, value);
			indexname = value->v.reference;

			if (create_index->global_name != NULL) {
				ERROR(ERR_FEATURE_NOT_IMPLEMENTED, "CREATE INDEX ... GLOBAL clause");
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}

			/* Index names share the single flat ^%ydboctoschema(name) namespace with tables/views */
			boolean_t in_use;

			status = check_relation_name_in_use(indexname, &in_use);
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			if (in_use) {
				ERROR(ERR_CANNOT_CREATE_INDEX, indexname);
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}

			UNPACK_SQL_STATEMENT(value, create_index->tableName, value);
			idx_tablename = value->v.reference;
			table_or_view_stmt = find_view_or_table(idx_tablename);
			if (table_or_view_stmt == NULL) {
				issue_unknown_relation_error(idx_tablename, NULL, TRUE);
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}
			if (create_table_STATEMENT != table_or_view_stmt->type) {
				ERROR(ERR_WRONG_TYPE, idx_tablename, OCTOLIT_A_TABLE);
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}
			UNPACK_SQL_STATEMENT(idx_table, table_or_view_stmt, create_table);
			/* An ITERATOR decides which subscripts of the table's global are rows. An index is built from every stored
			 * node without calling the ITERATOR, so no query uses an index of such a table, on any column.
			 */
			if (idx_table->has_iterator) {
				ERROR(ERR_FEATURE_NOT_IMPLEMENTED, "CREATE INDEX on a table with an ITERATOR");
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}

			/* Validate every column in the list up front, in order, before building any AIM cross reference
			 * below -- this checks for errors before any AIM data is built, so a rejected statement never
			 * leaves a partially-built index behind. Each resolved column gets its own, fully independent
			 * AIM cross reference -- there is no single combined multi-column index primitive in AIM.
			 * Clear the lvn in which qualification will record the functions each element uses.
			 */
			status = clear_index_function_dependencies();
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			UNPACK_SQL_STATEMENT(start_cl, create_index->columns, column_list);
			cur_cl = start_cl;
			num_columns = 0;
			do {
				SqlOptionalKeyword *source_keyword;
				boolean_t	    cur_is_expression;

				if (num_columns >= OCTO_MAX_INDEX_COLUMNS) {
					ERROR(ERR_TOO_MANY_INDEX_COLUMNS, OCTO_MAX_INDEX_COLUMNS);
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				}
				/* Validates this list element (plain column or expression) against "idx_table": resolves
				 * every column reference it contains, and rejects an expression that reads zero or
				 * two-or-more distinct columns, an aggregate function, or a subquery.
				 */
				if (qualify_create_index_expression(cur_cl->value, idx_table, &columns[num_columns]))
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				cur_is_expression = (cur_cl->value->type != value_STATEMENT)
						    || (cur_cl->value->v.value->type != COLUMN_REFERENCE);
				is_expression[num_columns] = cur_is_expression;
				/* A duplicate PLAIN column reference (e.g. "ON t(a, a)") is rejected as redundant. Two
				 * different expressions on the same underlying column (e.g. "ON t(a, upper(a))") are not
				 * duplicates -- each is its own independent AIM cross reference -- so the check below only
				 * ever fires between two plain-column elements.
				 */
				if (!cur_is_expression) {
					for (col_i = 0; col_i < num_columns; col_i++) {
						if (!is_expression[col_i] && columns[col_i] == columns[num_columns]) {
							SqlValue *col_name_value;

							UNPACK_SQL_STATEMENT(col_name_value, cur_cl->value, value);
							ERROR(ERR_DUPLICATE_COLUMN, col_name_value->v.string_literal);
							CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer,
										      query_lock, &cursor_ydb_buff);
						}
					}
				}
				/* CREATE INDEX is only supported on GLOBAL-backed tables. Local-variable-backed tables
				 * (e.g. pg_settings) use a structurally different cross-reference mechanism (see
				 * handleSetKill^%ydboctoxrefupdate) that AIM (and so build_index_via_aim()) cannot build
				 * against. Determine GLOBAL-vs-LVN the same way lp_generate_xref_plan() does: a
				 * column-level GLOBAL keyword wins, else fall back to the table's own storage keyword.
				 */
				source_keyword = get_keyword(columns[num_columns], OPTIONAL_GLOBAL);
				if (source_keyword == NULL)
					UNPACK_SQL_STATEMENT(source_keyword, idx_table->source, keyword);
				if (source_keyword->v->v.value->v.string_literal[0] != '^') {
					ERROR(ERR_FEATURE_NOT_IMPLEMENTED, "CREATE INDEX on a local-variable-backed table");
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				}
				/* An EXTRACT column is computed from arbitrary M code, so AIM cannot maintain its index */
				if (get_keyword(columns[num_columns], OPTIONAL_EXTRACT) != NULL) {
					ERROR(ERR_FEATURE_NOT_IMPLEMENTED, "CREATE INDEX on a computed (EXTRACT) column");
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				}
				/* The planner declines the cross reference of a non-key column whose GLOBAL does not list a
				 * leading prefix of the key columns in key order ("get_xref_advance_keys()"). With no key
				 * subscript, AIM cannot build it (%YDBAIM-F-NOSUBS, YDBOcto#1191). With the keys in another order,
				 * no query would read it. So reject both here, rather than build an index that is never used.
				 */
				if (!IS_KEY_COLUMN(columns[num_columns])
				    && get_column_global_key_prefix(columns[num_columns], idx_table) <= 0) {
					ERROR(ERR_FEATURE_NOT_IMPLEMENTED, "CREATE INDEX on a column whose GLOBAL does not start "
									   "with the table's first key columns,"
									   " in key order");
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				}
				if (cur_is_expression) {
					char *routine_name, *routine_text;
					char  body_hash[INDEX_XFORM_BODY_HASH_LEN + 1];

					/* Rebuild the canonical display text from the same tree the routine is built from.
					 * Check the length of that text, not the source text: added parentheses can make it longer.
					 */
					char *display_text = get_index_expression_display_text(cur_cl->value, columns[num_columns]);
					if (display_text == NULL)
						CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
									      &cursor_ydb_buff);
					size_t display_text_len = strlen(display_text);
					if (display_text_len > OCTO_MAX_INDEX_COLUMN_TEXT) {
						ERROR(ERR_INDEX_EXPRESSION_TOO_LONG, (int)display_text_len,
						      OCTO_MAX_INDEX_COLUMN_TEXT);
						CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
									      &cursor_ydb_buff);
					}
					/* Only generate the routine here. A later list element can still be rejected, and that
					 * must not leave a routine file of this element behind. The loop below writes them.
					 */
					if (generate_index_column_expression_routine(idx_table, columns[num_columns], cur_cl->value,
										     &routine_name, &routine_text, body_hash))
						CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
									      &cursor_ydb_buff);
					routine_texts[num_columns] = octo_cmalloc(memory_chunks, strlen(routine_text) + 1);
					strcpy(routine_texts[num_columns], routine_text);
					free(routine_text);
					body_hashes[num_columns] = octo_cmalloc(memory_chunks, sizeof(body_hash));
					strcpy(body_hashes[num_columns], body_hash);
					display_texts[num_columns] = display_text;
					cache_keys[num_columns] = routine_name;
				} else {
					SqlValue *col_name_value;

					UNPACK_SQL_STATEMENT(col_name_value, cur_cl->value, value);
					display_texts[num_columns] = col_name_value->v.string_literal;
					cache_keys[num_columns] = col_name_value->v.string_literal;
				}
				num_columns++;
				cur_cl = cur_cl->next;
			} while (cur_cl != start_cl);

			/* CREATE INDEX holds the exclusive DDL lock only at its start. So queries on any table, and DDL on other
			 * tables, keep running while AIM builds. It runs in these steps:
			 *   1. Under the exclusive DDL lock, validate the statement (done above).
			 *   2. Still under it, take the table's build lock and set its marker (see "_ydboctoLock.m"). Write the
			 *      transform routines, set each column's cross reference metadata, and discard the table's plans if
			 *      any cross reference needs building.
			 *   3. Release the exclusive DDL lock, and build each cross reference. Meanwhile the build lock keeps
			 *      DDL that the build depends on waiting, and the planner off the unfinished cross references.
			 *   4. With no DDL lock, store the index's record, mark its cross references complete, kill the marker,
			 *      and start a new index generation of the table, in one transaction. Nothing the build depends on can
			 *      have changed, as the build lock kept that DDL out. The stored record reserves the index's name.
			 *      Queries then get plans with new names, which use the index. A query that runs an old plan meanwhile
			 *      still works, as its plan file and metadata stay (see "newIndexGen^%ydboctoDiscard"). So this step
			 *      never waits for a query.
			 *      Release the build lock.
			 *   5. On a failure or cancel from step 2 on, undo with no DDL lock (see "discard_failed_index_columns()").
			 *      That releases the build lock only once the undo ends. So no other CREATE INDEX on the table can
			 *      start before then, even after a rocto cancel (see "run^%ydboctoCleanup").
			 * Steps 2 to 4 are not one transaction: that would not stop another process from starting a build, and AIM
			 * builds commit outside a transaction.
			 */
			status = start_index_build(idx_tablename, indexname);
			if (status != YDB_OK)
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);

			/* Note which columns' cross references this statement builds, rather than adopts unchanged because
			 * they already exist. If the statement fails, it must undo only those.
			 * Do this only once the build lock is held. "start_index_build()" may wait for an automatic build of the
			 * table to end, and that build may complete one of the columns. Noted before, that column would count as
			 * built by this statement, and a failure would undo an automatic index that this statement did not build.
			 */
			boolean_t needs_build[OCTO_MAX_INDEX_COLUMNS];
			boolean_t any_column_needs_build = FALSE;
			for (col_i = 0; col_i < num_columns; col_i++) {
				needs_build[col_i] = !aim_xref_already_built(idx_tablename, cache_keys[col_i]);
				if (needs_build[col_i])
					any_column_needs_build = TRUE;
			}

			/* Every element is valid, so it is now safe to write the transform routines */
			for (col_i = 0; col_i < num_columns; col_i++)
				if (is_expression[col_i]
				    && write_index_column_expression_routine(idx_table, cache_keys[col_i], routine_texts[col_i],
									     body_hashes[col_i])) {
					discard_failed_index_columns(idx_tablename, cache_keys, needs_build, num_columns);
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				}

			/* Prepare one independent AIM cross reference per column -- N independent single-column AIM
			 * cross references per index, since AIM has no native multi-column index primitive.
			 * A column whose xref already exists is adopted unchanged rather than rebuilt.
			 * Each one's metadata is set here, under the exclusive DDL lock. Then DDL on another table that maps the
			 * same source global sees its ^%ydbAIMOctoCache entry, and so keeps that AIM global during the build.
			 */
			char *xref_routines[OCTO_MAX_INDEX_COLUMNS];
			for (col_i = 0; col_i < num_columns; col_i++) {
				/* Run the following regardless of "needs_build[]" because it does its own already_built
				 * check and outputs INFO_INDEX_USE message which test TCI004 uses
				 */
				if (prepare_index_xref(idx_table, columns[col_i], is_expression[col_i] ? cache_keys[col_i] : NULL,
						       FALSE, &xref_routines[col_i])) {
					discard_failed_index_columns(idx_tablename, cache_keys, needs_build, num_columns);
					/* A CancelRequest (rocto) or a Ctrl-C (octo) arrived before the build started, and
					 * "prepare_index_xref()" stopped because of that (see the "ctrlc_pressed" check in
					 * "emit_and_reserve_xref_plan()"). Report the CREATE INDEX as canceled, not as failed.
					 */
					if (ctrlc_pressed && report_cancel_during_xref_plan(callback)) {
						CLEANUP_AND_RETURN_COMMON(memory_chunks, buffer, spcfc_buffer, query_lock,
									  &cursor_ydb_buff);
						return QUERY_CANCELED;
					}
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				}
			}

			/* Discard the table's plans if this index has any cross reference that needs building (unbuilt or
			 * unfinished). A cached plan would otherwise build it itself (see "autoBuild^%ydboctoLock"), so wait for
			 * this statement's build lock until the build ends. A new plan scans the table instead (see
			 * "index_build_in_progress()").
			 */
			ydb_string_t discard_plans_ci_table;
			YDB_STRING_TO_BUFFER(idx_tablename, &idx_tablename_buff);
			discard_plans_ci_table.address = idx_tablename_buff.buf_addr;
			discard_plans_ci_table.length = idx_tablename_buff.len_used;
			if (any_column_needs_build) {
				status = ydb_ci("_ydboctoDiscardTablePlans", &discard_plans_ci_table);
				YDB_ERROR_CHECK(status);
				if (status != YDB_OK) {
					discard_failed_index_columns(idx_tablename, cache_keys, needs_build, num_columns);
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				}
			}

			/* Step 3: release the exclusive DDL lock, and build. From here on, return paths pass "null_query_lock", as
			 * there is no DDL lock to release.
			 */
			/* M: LOCK -^%ydboctoocto("ddl") */
			status = ydb_lock_decr_s(&query_lock[0], 1, &query_lock[1]);
			YDB_ERROR_CHECK(status);
			if (status != YDB_OK) {
				discard_failed_index_columns(idx_tablename, cache_keys, needs_build, num_columns);
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}
			/* If a build fails, for example because a row's value makes the expression fail, or is canceled, undo
			 * the columns this statement builds. That includes those built before it, and the routines of later ones.
			 */
			for (col_i = 0; col_i < num_columns; col_i++) {
				boolean_t build_failed;

				/* "query_running_in_m" makes a Ctrl-C in octo send the SIGUSR2 that stops the build, as for the M
				 * code of a query (see comments before the "_ydboctoselect" call-in). It is set before the
				 * "ctrlc_pressed" check, for the same reason as there.
				 * A Ctrl-C (octo) or CancelRequest (rocto) that arrived since the last check sent no SIGUSR2 that
				 * M code would see. So stop before the next build.
				 */
				query_running_in_m = TRUE;
				if (ctrlc_pressed && report_cancel_during_xref_plan(callback)) {
					query_running_in_m = FALSE;
					discard_failed_index_columns(idx_tablename, cache_keys, needs_build, num_columns);
					CLEANUP_AND_RETURN_COMMON(memory_chunks, buffer, spcfc_buffer, null_query_lock,
								  &cursor_ydb_buff);
					return QUERY_CANCELED;
				}

				build_failed = run_index_xref_build(xref_routines[col_i]);
				query_running_in_m = FALSE;
				if (build_failed) {
					discard_failed_index_columns(idx_tablename, cache_keys, needs_build, num_columns);
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, null_query_lock,
								      &cursor_ydb_buff);
				}
				/* A rocto CancelRequest during the build makes "run^%ydboctoCleanup" end it, and the call-in
				 * returns no error. So check for the cancel here. "is_query_canceled()" reports it.
				 */
				if (is_query_canceled(callback)) {
					discard_failed_index_columns(idx_tablename, cache_keys, needs_build, num_columns);
					CLEANUP_AND_RETURN_COMMON(memory_chunks, buffer, spcfc_buffer, null_query_lock,
								  &cursor_ydb_buff);
					return QUERY_CANCELED;
				}
			}

			/* Step 4: store the index's record, including its pg_class and pg_index rows, the functions it uses and
			 * the text of this CREATE INDEX statement. Recording the functions makes DROP FUNCTION fail while the index
			 * exists. The text is stored rather than a compressed statement, since text survives binary-format
			 * changes. It adopts any automatic index on these cross references. There is no combined AIM location
			 * for a multi-column index: each column's own independent AIM location already lives in
			 * ^%ydbAIMOctoCache(table,key,"location").
			 * The same transaction marks each cross reference complete, kills the build marker, and starts a new index
			 * generation of the table. A plan made during the build would otherwise never use the new cross reference.
			 */
			status = store_index_in_pg_catalog(indexname, idx_table, columns, display_texts, cache_keys, is_expression,
							   num_columns, input_buffer_combined + old_input_index,
							   cur_input_index - old_input_index);
			if (status) {
				/* No record names the cross references built above, so nothing would ever discard them */
				discard_failed_index_columns(idx_tablename, cache_keys, needs_build, num_columns);
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, null_query_lock,
							      &cursor_ydb_buff);
			}
			release_index_build_lock(idx_tablename);
		}
		/* CREATE INDEX released the exclusive DDL lock in its step 3 */
		if (result_type == drop_index_STATEMENT) {
			status = ydb_lock_decr_s(&query_lock[0], 1, &query_lock[1]); /* Release exclusive query lock */
			if (status != YDB_OK) {
				assert(buffer == NULL);
				assert(spcfc_buffer == NULL);
				assert(null_query_lock == NULL);
				CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, null_query_lock,
								 &cursor_ydb_buff);
			}
			PRINT_COMMAND_TAG(DROP_INDEX_COMMAND_TAG);
		} else
			PRINT_COMMAND_TAG(CREATE_INDEX_COMMAND_TAG);
		release_query_lock = FALSE; /* Set variable to FALSE so we do not try releasing same lock later */
		break;			    /* OCTO_CFREE(memory_chunks) will be done after the "break" */
	case drop_function_STATEMENT:	    /* DROP FUNCTION */
	case create_function_STATEMENT:	    /* CREATE FUNCTION */
		if (in_sql_transaction) {
			ERROR(ERR_TRANSACTION_NO_UPDATES, "");
			CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
			return 1;
		}
		/* Note that DROP FUNCTION is very similar to DROP TABLE, and changes to either may need to be
		 * reflected in the other.
		 */
		/* Note that CREATE FUNCTION is very similar to CREATE TABLE, and changes to either may need to be
		 * reflected in the other.
		 */
		function_name_buffer = &function_name_buffers[1];
		/* Initialize a few variables to NULL at the start. They are really used much later but any calls to
		 * CLEANUP_AND_RETURN_WITH_ERROR and CLEANUP_AND_RETURN_IF_NOT_YDB_OK before then need this so they skip freeing
		 * this.
		 */
		buffer = NULL;
		spcfc_buffer = NULL;
		null_query_lock = NULL;
		/* Now release the shared query lock and get an exclusive query lock to do DDL changes.
		 * An index build may call the function that DROP FUNCTION drops, so that waits for every build.
		 * CREATE FUNCTION cannot replace a function that a build calls. Only the octo-seed load replaces one, and its
		 * caller already waited for every build.
		 */
		status = lock_ddl_after_builds_of(result_type == drop_function_STATEMENT ? ALL_TABLES : NO_TABLES);
		if (status != YDB_OK)
			CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, null_query_lock, &cursor_ydb_buff);
		/* Note: "null_query_lock" parameter used above as we do not have any query lock to release
		 * at this point since query lock grab failed.
		 */
		/* First, get a ydb_buffer_t of the function name into "function_name_buffer" */
		if (create_function_STATEMENT == result_type) {
			UNPACK_SQL_STATEMENT(function, result, create_function);
			UNPACK_SQL_STATEMENT(value, function->function_name, value);
			drop_function = NULL; // Included to prevent Ninja [-Wmaybe-uninitialized] compiler warning:
		} else {
			UNPACK_SQL_STATEMENT(drop_function, result, drop_function);
			UNPACK_SQL_STATEMENT(value, drop_function->function_name, value);
			function = NULL; /* to avoid false [-Wmaybe-uninitialized] warnings from compiler */
		}
		function_name = value->v.reference;
		// Then hash the function parameters to determine which function definition is to be CREATEd or DROPed
		INVOKE_HASH_CANONICAL_QUERY(state, result, status); /* "state" holds final hash */
		if (0 != status) {
			CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
		}
		generate_name_type(FunctionHash, &state, 0, function_hash, sizeof(function_hash));
		function_hash_buffer = &function_name_buffers[2];
		YDB_STRING_TO_BUFFER(function_hash, function_hash_buffer);
		if (config->is_auto_upgrade_octo929) {
			/* Note down that a CREATE FUNCTION or DROP FUNCTION of this function/parameter-list happened.
			 * Later used to avoid duplicate CREATE FUNCTION/DROP FUNCTION calls during the auto upgrade process.
			 */
			ydb_buffer_t ydbocto929, func_subs[2];
			char	     subs0_buff[INT32_TO_STRING_MAX];

			YDB_LITERAL_TO_BUFFER(OCTOLIT_YDBOCTO929, &ydbocto929);
			func_subs[0].buf_addr = subs0_buff;
			func_subs[0].len_alloc = sizeof(subs0_buff);
			func_subs[0].len_used = snprintf(func_subs[0].buf_addr, func_subs[0].len_alloc, "%d", result_type);
			func_subs[1] = *function_hash_buffer;
			status = ydb_set_s(&ydbocto929, 2, &func_subs[0], NULL);
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
		}
		// Add function hash to parse tree for later addition to logical plan
		if (create_function_STATEMENT == result_type) {
			SQL_STATEMENT(function->function_hash, value_STATEMENT);
			MALLOC_STATEMENT(function->function_hash, value, SqlValue);
			UNPACK_SQL_STATEMENT(value, function->function_hash, value);
			value->v.string_literal = octo_cmalloc(memory_chunks, function_hash_buffer->len_used + 1);
			memcpy(value->v.string_literal, function_hash, function_hash_buffer->len_used);
			value->v.string_literal[function_hash_buffer->len_used] = '\0'; /* null terminate */
			value->type = FUNCTION_HASH;
		}
		YDB_STRING_TO_BUFFER(function_name, function_name_buffer);

		// Initialize buffers for accessing relevant function GVNs
		YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
		YDB_STRING_TO_BUFFER(OCTOLIT_FUNCTIONS, &function_name_buffers[0]);
		function_name_buffers[4].buf_addr = filename;
		function_name_buffers[4].len_used = 0;
		// - 1: don't include null terminator in size calculations
		function_name_buffers[4].len_alloc = sizeof(filename) - 1;

		/* Check if function with computed hash exists already or not */
		status = ydb_data_s(&octo_global, 3, &function_name_buffers[0], &ret_value);
		CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
		if (drop_function_STATEMENT == result_type) {
			/* DROP FUNCTION */
			assert(NULL != drop_function);
			if (0 == ret_value) {
				char fn_name[1024];

				/* Function does not already exist. */
				get_function_name_and_parmtypes(fn_name, sizeof(fn_name), function_name,
								drop_function->parameter_type_list);
				if (FALSE == drop_function->if_exists_specified) {
					/* The DROP FUNCTION statement does not specify IF EXISTS. Issue error. */
					ERROR(ERR_CANNOT_DROP_FUNCTION, fn_name);
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				} else {
					/* The DROP FUNCTION statement specifies IF EXISTS. Issue info message. */
					INFO(INFO_FUNCTION_DOES_NOT_EXIST, fn_name);
					PRINT_COMMAND_TAG(DROP_FUNCTION_COMMAND_TAG);
					CLEANUP_AND_RETURN_WITH_SUCCESS(memory_chunks, buffer, spcfc_buffer, query_lock,
									&cursor_ydb_buff);
				}
			} else if (!config->is_auto_upgrade_octo929) {
				/* Check if a table CHECK constraint or EXTRACT column or a VIEW relies on this function.
				 * If so, disallow the DROP FUNCTION. In that case, gvn nodes of the following form would
				 * exist in the database:
				 *	^%ydboctoocto("functions","SAMEVALUE","%ydboctoFN0uUSDY6E7G9VcjaOGNP9G",
				 *						"check_constraint","NAMES","NAME1")=""
				 * OR
				 *	^%ydboctoocto("functions","SAMEVALUE","%ydboctoFN0uUSDY6E7G9VcjaOGNP9G",
				 *						"extract_function","NAMES","NAME1")=""
				 * where
				 *	"SAMEVALUE" = User visible SQL function name
				 *	"%ydboctoFN0uUSDY6E7G9VcjaOGNP9G" = Function hash (includes input/result parameter types)
				 *	"NAMES" = Table Name
				 *	"NAME1" = CHECK Constraint or EXTRACT Column name
				 *
				 * Therefore check if ^%ydboctoocto("functions",function_name,function_hash,"check_constraint",*)
				 * nodes exist and if so issue an error.
				 *
				 * But we don't want to issue this error in case of the YDBOcto#929 auto upgrade (where it is
				 * possible for such scenarios to arise but it is okay because we are going to recreate all
				 * tables/functions/views and so all dependencies are going to be recomputed. Hence the
				 * "else if (!config->is_auto_upgrade_octo929)" check above.
				 */
				ydb_buffer_t gvn_subs[7];
				YDB_STRING_TO_BUFFER(config->global_names.octo, &gvn_subs[0]);
				YDB_LITERAL_TO_BUFFER(OCTOLIT_FUNCTIONS, &gvn_subs[1]);
				gvn_subs[2] = *function_name_buffer;
				gvn_subs[3] = *function_hash_buffer;
				YDB_LITERAL_TO_BUFFER(OCTOLIT_CHECK_CONSTRAINT, &gvn_subs[4]);

				char table_name_buff[OCTO_MAX_IDENT + 1];
				gvn_subs[5].buf_addr = table_name_buff;
				gvn_subs[5].len_alloc = sizeof(table_name_buff) - 1; /* reserve 1 byte for null terminator */

				char constraint_name_buff[OCTO_MAX_IDENT + 1];
				gvn_subs[6].buf_addr = constraint_name_buff;
				gvn_subs[6].len_alloc = sizeof(constraint_name_buff) - 1; /* reserve 1 byte for null terminator */

				// Check for CHECK constraints dependent on this function
				gvn_subs[5].len_used = 0;
				status = ydb_subscript_next_s(&gvn_subs[0], 5, &gvn_subs[1], &gvn_subs[5]);
				if (YDB_ERR_NODEEND != status) {
					/* There is at least one constraint which relies on this function. Issue error. */
					YDB_ERROR_CHECK(status);
					if (YDB_OK != status) {
						CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
									      &cursor_ydb_buff);
					}
					gvn_subs[6].len_used = 0;
					status = ydb_subscript_next_s(&gvn_subs[0], 6, &gvn_subs[1], &gvn_subs[6]);

					char fn_name[1024];
					get_function_name_and_parmtypes(
					    fn_name, sizeof(fn_name), function_name,
					    ((NULL == drop_function) ? NULL : drop_function->parameter_type_list));
					gvn_subs[5].buf_addr[gvn_subs[5].len_used] = '\0'; /* null terminate table name */
					gvn_subs[6].buf_addr[gvn_subs[6].len_used] = '\0'; /* null terminate constraint name */
					ERROR(ERR_DROP_FUNCTION_DEPENDS, fn_name, OCTOLIT_CONSTRAINT, gvn_subs[6].buf_addr,
					      gvn_subs[5].buf_addr);
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				}
				// Check for EXTRACT columns dependent on this function
				YDB_LITERAL_TO_BUFFER(OCTOLIT_EXTRACTFUNCTION, &gvn_subs[4]);
				gvn_subs[5].len_used = 0;
				status = ydb_subscript_next_s(&gvn_subs[0], 5, &gvn_subs[1], &gvn_subs[5]);
				if (YDB_ERR_NODEEND != status) {
					/* There is at least one EXTRACT column which relies on this function. Issue error. */
					YDB_ERROR_CHECK(status);
					if (YDB_OK != status) {
						CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
									      &cursor_ydb_buff);
					}
					gvn_subs[6].len_used = 0;
					status = ydb_subscript_next_s(&gvn_subs[0], 6, &gvn_subs[1], &gvn_subs[6]);

					char fn_name[1024];
					get_function_name_and_parmtypes(
					    fn_name, sizeof(fn_name), function_name,
					    ((NULL == drop_function) ? NULL : drop_function->parameter_type_list));
					gvn_subs[5].buf_addr[gvn_subs[5].len_used] = '\0'; /* null terminate table name */
					gvn_subs[6].buf_addr[gvn_subs[6].len_used] = '\0'; /* null terminate constraint name */
					ERROR(ERR_DROP_FUNCTION_DEPENDS, fn_name, OCTOLIT_COLUMN, gvn_subs[6].buf_addr,
					      gvn_subs[5].buf_addr);
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				}
				/* Check if a View relies on this function. If so, disallow the DROP FUNCTION.
				 * If a View relies on this function, we would see gvn nodes of the following form
				 * exist in the database.
				 *	^%ydboctoocto("functionviewdependency","SAMEVALUE","%ydboctoFN0uUSDY6E7G9VcjaOGNP9G",
				 *						"V1")=""
				 * where
				 *	"SAMEVALUE" = User visible SQL function name
				 *	"%ydboctoFN0uUSDY6E7G9VcjaOGNP9G" = Function hash (includes input/result parameter types)
				 *	"V1" = View Name
				 *
				 * Therefore check if ^%ydboctoocto("functions",function_name,function_hash,"view_dependency",*)
				 * nodes exist and if so issue an error.
				 */
				// gvn_subs[0] -> ^%ydboctoocto
				// gvn_subs[1] -> "functionviewdependency"
				// gvn_subs[2] -> function_name
				// gvn_subs[3] -> function_hash
				YDB_LITERAL_TO_BUFFER(OCTOLIT_FUNCTIONVIEWDEPENDENCY, &gvn_subs[1]);

				char view_name_buffer[OCTO_MAX_IDENT + 1];
				gvn_subs[4].buf_addr = view_name_buffer;
				gvn_subs[4].len_alloc = sizeof(view_name_buffer) - 1; /* reserve 1 byte for null terminator */
				gvn_subs[4].len_used = 0;
				status = ydb_subscript_next_s(&gvn_subs[0], 4, &gvn_subs[1], &gvn_subs[4]);
				if (YDB_ERR_NODEEND != status) {
					/* There is at least one view which relies on this function. Issue error */
					YDB_ERROR_CHECK(status);
					if (YDB_OK != status) {
						CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
									      &cursor_ydb_buff);
					}
					char fn_name[1024];
					get_function_name_and_parmtypes(fn_name, sizeof(fn_name), function_name,
									drop_function->parameter_type_list);
					gvn_subs[4].buf_addr[gvn_subs[4].len_used] = '\0'; /* null terminate view name */
					ERROR(ERR_DROP_FUNCTION_DEPENDS_ON_VIEW, fn_name, gvn_subs[4].buf_addr);
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				}
				/* Check if an index relies on this function. If so, disallow the DROP FUNCTION.
				 * Its routine calls the function, so AIM's trigger would fail on every write to the table.
				 * See "_ydboctoIndex.m" for the gvn node layout:
				 *	^%ydboctoocto("functionindexdependency","ACNPAD","%ydboctoFNxK2...","gsimple_pad")="gsimple"
				 */
				YDB_LITERAL_TO_BUFFER(OCTOLIT_FUNCTIONINDEXDEPENDENCY, &gvn_subs[1]);

				char index_name_buffer[OCTO_MAX_IDENT + 1];
				gvn_subs[4].buf_addr = index_name_buffer;
				gvn_subs[4].len_alloc = sizeof(index_name_buffer) - 1; /* reserve 1 byte for null terminator */
				gvn_subs[4].len_used = 0;
				status = ydb_subscript_next_s(&gvn_subs[0], 4, &gvn_subs[1], &gvn_subs[4]);
				if (status != YDB_ERR_NODEEND) {
					/* There is at least one index which relies on this function. Issue error */
					YDB_ERROR_CHECK(status);
					if (status != YDB_OK)
						CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
									      &cursor_ydb_buff);
					gvn_subs[5].buf_addr = table_name_buff;
					gvn_subs[5].len_alloc
					    = sizeof(table_name_buff) - 1; /* reserve 1 byte for null terminator */
					status = ydb_get_s(&gvn_subs[0], 4, &gvn_subs[1], &gvn_subs[5]);
					CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock,
									 &cursor_ydb_buff);

					char fn_name[1024];
					get_function_name_and_parmtypes(fn_name, sizeof(fn_name), function_name,
									drop_function->parameter_type_list);
					gvn_subs[4].buf_addr[gvn_subs[4].len_used] = '\0'; /* null terminate index name */
					gvn_subs[5].buf_addr[gvn_subs[5].len_used] = '\0'; /* null terminate table name */
					ERROR(ERR_DROP_FUNCTION_DEPENDS, fn_name, OCTOLIT_AN_INDEX_OBJECT, gvn_subs[4].buf_addr,
					      gvn_subs[5].buf_addr);
					CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
								      &cursor_ydb_buff);
				}
			}
			ok_to_drop = TRUE;
		} else {
			/* CREATE FUNCTION */
			/* If auto load of octo-seed.sql is in progress, a CREATE FUNCTION must do a DROP FUNCTION. */
			ok_to_drop = config->in_auto_load_octo_seed;
			if (!ok_to_drop) {
				if (0 != ret_value) {
					char fn_name[1024];

					/* Function already exists. */
					get_function_name_and_parmtypes(fn_name, sizeof(fn_name), function_name,
									function->parameter_type_list);
					if (FALSE == function->if_not_exists_specified) {
						/* The CREATE FUNCTION statement does not specify IF NOT EXISTS. Issue error. */
						ERROR(ERR_CANNOT_CREATE_FUNCTION, fn_name);
						CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock,
									      &cursor_ydb_buff);
					} else {
						/* The CREATE FUNCTION statement specifies IF NOT EXISTS. Issue info message. */
						INFO(INFO_FUNCTION_ALREADY_EXISTS, fn_name);
						PRINT_COMMAND_TAG(CREATE_FUNCTION_COMMAND_TAG);
						CLEANUP_AND_RETURN_WITH_SUCCESS(memory_chunks, buffer, spcfc_buffer, query_lock,
										&cursor_ydb_buff);
					}
				}
			} else {
				/* It is okay for a function that is being created (using "CREATE FUNCTION" in "octo-seed.sql")
				 * to already exist or not. No errors should be issued in either case. Handle it accordingly.
				 */
				ok_to_drop = (0 != ret_value); /* DROP FUNCTION only if it exists */
			}
		}
		if (ok_to_drop) {
			/* DROP FUNCTION explicitly requested or implicitly assumed as part of auto load of "octo-seed.sql" */
			status = delete_function_from_pg_proc(function_name_buffer, function_hash_buffer);
			if (0 != status) {
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}
			/* Call an M routine to discard all plans associated with the function being created/dropped */
			ci_param1.address = function_name_buffer->buf_addr;
			ci_param1.length = function_name_buffer->len_used;
			ci_param2.address = function_hash_buffer->buf_addr;
			ci_param2.length = function_hash_buffer->len_used;

			ydb_int_t auto_load;
			/* The M function we are about to invoke has special code in case "auto_load" parameter is non-zero.
			 * It skips deleting dependencies as it is not sure if CREATE TABLE commands for tables/views that
			 * depend on this function would be rerun. But in case of the YDBOcto#929 auto upgrade, all existing
			 * tables/functions/views are going to be auto upgraded unconditionally. Therefore, it is safe to
			 * pass a zero "auto_load" parameter in that case.
			 */
			auto_load = config->is_auto_upgrade_octo929 ? FALSE : config->in_auto_load_octo_seed;
			status = ydb_ci("_ydboctoDiscardFunction", &ci_param1, &ci_param2, auto_load);
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);

			// Drop the function from the local cache
			status = drop_schema_from_local_cache(function_name_buffer, FunctionSchema, function_hash_buffer);
			if (YDB_OK != status) {
				// YDB_ERROR_CHECK would already have been done inside "drop_schema_from_local_cache()"
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}
		}
		if (create_function_STATEMENT == result_type) {
			int text_function_defn_length;

			/* CREATE FUNCTION */
			memstream = open_memstream(&buffer, &buffer_size);
			if (NULL == memstream) {
				ERROR(ERR_SYSCALL_WITH_ARG, "open_memstream()", errno, strerror(errno), "memstream");
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}
			text_function_defn_length = emit_create_function(memstream, result);
			fclose(memstream); // at this point "buffer" and "buffer_size" are usable
			if (0 > text_function_defn_length) {
				/* Error messages for the non-zero status would already have been issued in
				 * "emit_create_function"
				 */
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}
			/* Print the converted text representation of the CREATE TABLE command */
			INFO(INFO_TEXT_REPRESENTATION, buffer);
			/* Store the text representation of the CREATE FUNCTION statement:
			 *	^%ydboctoocto(OCTOLIT_FUNCTIONS,function_name,function_hash,OCTOLIT_TEXT)
			 */
			status = store_function_definition(function_name_buffers, buffer, text_function_defn_length, TRUE);
			free(buffer);
			buffer = NULL; // So CLEANUP_AND_RETURN_WITH_ERROR* macro calls below do not try "free(buffer)"

			/* First store function name in catalog. As we need that OID to store in the binary function
			 * definition. The below call also sets function->oid which is needed before the call to
			 * "compress_statement" as that way the oid also gets stored in the binary function definition.
			 * It also checks if there are too many parameters and if so issues an error. Therefore it is best
			 * that we do this step first.
			 */
			status = store_function_in_pg_proc(function, function_hash);
			/* Cannot use CLEANUP_AND_RETURN_IF_NOT_YDB_OK macro here because the above function could set
			 * status to 1 to indicate an error (not necessarily a valid YDB_ERR_* code). In case it is a
			 * YDB error code, the YDB_ERROR_CHECK call would have already been done inside "store_function_in_pg_proc"
			 * so all we need to do here is check if status is not 0 (aka YDB_OK) and if so invoke
			 * CLEANUP_AND_RETURN_WITH_ERROR.
			 */
			if (YDB_OK != status) {
				CLEANUP_AND_RETURN_WITH_ERROR(memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
			}

			/* Now that we know there are no too-many-parameter errors in ths function, we can safely go ahead
			 * with setting the function related gvn in the database.
			 */
			compress_statement(result, &spcfc_buffer, &length, FALSE); /* Sets "spcfc_buffer" to "malloc"ed storage */
			assert(NULL != spcfc_buffer);
			status = store_function_definition(function_name_buffers, spcfc_buffer, length, FALSE);
			free(spcfc_buffer);  /* free buffer that was "malloc"ed in "compress_statement" */
			spcfc_buffer = NULL; /* Now that we did a "free", reset it to NULL */
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, query_lock, &cursor_ydb_buff);
		}
		status = ydb_lock_decr_s(&query_lock[0], 1, &query_lock[1]); /* Release exclusive query lock */
		if (YDB_OK != status) {
			/* Signal an error using the standard macro but reset few variables to NULL as those parts of the
			 * cleanup should not be done in this part of the code.
			 */
			assert(NULL == buffer);
			spcfc_buffer = NULL;
			assert(NULL == null_query_lock);
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, memory_chunks, buffer, spcfc_buffer, null_query_lock,
							 &cursor_ydb_buff);
		}
		if (drop_function_STATEMENT == result_type) {
			PRINT_COMMAND_TAG(DROP_FUNCTION_COMMAND_TAG);
		} else {
			PRINT_COMMAND_TAG(CREATE_FUNCTION_COMMAND_TAG);
		}
		release_query_lock = FALSE; /* Set variable to FALSE so we do not try releasing same lock later */
		break;
	case begin_STATEMENT:
		if (in_sql_transaction) {
			WARNING(ERR_TRANSACTION_IN_PROGRESS, "");
		} else {
			in_sql_transaction = TRUE;
		}
		PRINT_COMMAND_TAG(BEGIN_COMMAND_TAG);
		break;
	case commit_STATEMENT:
		if (!in_sql_transaction) {
			WARNING(ERR_NO_TRANSACTION_IN_PROGRESS, "");
		} else {
			in_sql_transaction = FALSE;
		}
		PRINT_COMMAND_TAG(COMMIT_COMMAND_TAG);
		in_sql_transaction = FALSE;
		break;
	case rollback_STATEMENT:
		if (!in_sql_transaction) {
			WARNING(ERR_NO_TRANSACTION_IN_PROGRESS, "");
		} else {
			in_sql_transaction = FALSE;
		}
		PRINT_COMMAND_TAG(ROLLBACK_COMMAND_TAG);
		break;
	case dynamic_sql_STATEMENT:
		/* Do not issue a ERR_FEATURE_NOT_IMPLEMENTED warning. Just silently do nothing. (YDBOcto#958) */
		cursor_used = FALSE; /* Remove this line once this feature gets implemented */
		break;
	case set_STATEMENT:
	case show_STATEMENT:
		cursorId = atol(cursor_ydb_buff.buf_addr);
		status = (*callback)(result, cursorId, parms, NULL, msg_type);
		if (YDB_OK != status) {
			CLEANUP_AND_RETURN_COMMON(memory_chunks, NULL, NULL, query_lock, &cursor_ydb_buff);
			/* In the rocto case, return the callback status as is so that a client disconnect
			 * (SOCK_OP_SHUTDOWN) is propagated to "rocto_main_loop()" instead of being reported as a
			 * generic error. In the non-rocto case, the callback ("print_temporary_table()") can return a
			 * raw YDB error code for this statement type, so keep flattening that to 1. Otherwise it would
			 * become the exit status of the "octo" command line utility, which truncates it modulo 256 and
			 * so could misreport a failure as a success.
			 */
			return (config->is_rocto ? status : 1);
		}
		break;
	case index_STATEMENT:
		if (in_sql_transaction) {
			ERROR(ERR_TRANSACTION_NO_UPDATES, "");
			CLEANUP_QUERY_LOCK_AND_MEMORY_CHUNKS(query_lock, memory_chunks, &cursor_ydb_buff);
			return 1;
		}
		cursor_used = FALSE; /* Remove this line once this feature gets implemented */
		break;
	default:
		ERROR(ERR_FEATURE_NOT_IMPLEMENTED, input_buffer_combined);
		cursor_used = FALSE; /* Remove this line once this feature gets implemented */
		break;
	}
	// Must free the cursor buffer now if it was used for a statement type that required it
	if (cursor_used && !parse_context->skip_cursor_cleanup)
		DELETE_QUERY_PARAMETER_CURSOR_LVN(&cursor_ydb_buff);
	if (release_query_lock) {
		status = ydb_lock_decr_s(&query_lock[0], 2, &query_lock[1]);
		if (YDB_OK != status) {
			YDB_ERROR_CHECK(status);
		}
	}
	if (free_memory_chunks) {
		OCTO_CFREE(memory_chunks);
	}
	/* Log the INFO_EXECUTION_DONE message in case for Octo and for the Simple Query protocol in case of rocto.
	 * In the Extended Query Protocol case of rocto, we are currently handling just the Parse message. We still
	 * need to handle the Bind, Describe and Execute messages. Since the result rows will not be sent until the
	 * Execute message is handled, we need to delay logging the INFO_EXECUTION_DONE message until then. This
	 * will be logged later in "handle_execute.c". Hence the "is_extended_query" check below.
	 */
	if (!parse_context->is_extended_query) {
		INFO(INFO_EXECUTION_DONE, "");
	}
	return 0;
}
