/****************************************************************
 *								*
 * Copyright (c) 2026 YottaDB LLC and/or its subsidiaries.	*
 * All rights reserved.						*
 *								*
 *	This source code contains the intellectual property	*
 *	of its copyright holder(s), and is made available	*
 *	under a license.  If you do not know the terms of	*
 *	the license, please stop and do not read further.	*
 *								*
 ****************************************************************/

#include <assert.h>
#include <string.h>
#include <unistd.h>

#include "octo.h"
#include "octo_types.h"

/* The repairs below hold the exclusive DDL lock only to plan their work, and the routine repairs also to finish it. The
 * repair of cross references finishes with no DDL lock (see "repair_index_xrefs()"). They rebuild AIM data with no DDL lock,
 * so other processes keep running during a long rebuild. Instead, each holds the build lock of every table it repairs
 * (see "lockTableForRepair^%ydboctoLock"), which DDL on that table waits for, and which keeps queries off its unfinished
 * cross references. A table whose build lock is held, e.g. by a CREATE INDEX in progress in another process, is skipped,
 * not waited for. Waiting would hold the exclusive DDL lock, and so stall every query and DDL statement, until that build
 * ends, which can take hours. The skipped table counts as failed, so the next process startup retries it.
 *
 * Each repair also holds the M lock ^%ydboctoocto("rebuilding") throughout. Their completion markers, ^%ydbAIMOctoGen and
 * ^%ydboctoocto(OCTOLIT_INDEXXFORMCHECK), are set or killed only once all is done. So without this lock, a second
 * process startup would see them unchanged, and redo the same repair.
 *
 * "ddl_lock_held" is TRUE while this process holds the exclusive DDL lock for a repair.
 *
 * "index_format_upgrade_warned" is TRUE once this process issued WARN_INDEX_FORMAT_UPGRADE. That warning already says
 * that the indexes are rebuilt, so the rebuild that follows in this process issues no WARN_INDEX_REBUILD.
 */
static boolean_t ddl_lock_held;
static boolean_t index_format_upgrade_warned;

/* Take the exclusive DDL lock for a repair
 *
 * Takes the exclusive DDL lock for a repair. It skips busy tables rather than wait for them, so it waits for no build.
 * Returns TRUE on success, or FALSE on failure (an ERROR will already have been issued).
 */
static boolean_t lock_ddl(void) {
	ddl_lock_held = lock_ddl_after_builds_of(NO_TABLES) == YDB_OK;
	return ddl_lock_held;
}

/* Release the DDL lock that "lock_ddl()" took
 *
 * Releases the exclusive DDL lock that "lock_ddl()" took.
 * Returns TRUE on success, or FALSE on failure (an ERROR will already have been issued).
 */
static boolean_t release_ddl(void) {
	ydb_buffer_t octo_global, locksub;
	int	     status;

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_DDL, &locksub);
	status = ydb_lock_decr_s(&octo_global, 1, &locksub);
	YDB_ERROR_CHECK(status);
	ddl_lock_held = FALSE;
	return status == YDB_OK;
}

/* Sets up "subs" for the M lock ^%ydboctoocto("rebuilding") (see comments on "ddl_lock_held") */
static void init_rebuilding_lock(ydb_buffer_t *octo_global, ydb_buffer_t *locksub) {
	YDB_STRING_TO_BUFFER(config->global_names.octo, octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_REBUILDING, locksub);
}

/* Take the lock that lets one process start do the repair
 *
 * Takes the M lock ^%ydboctoocto("rebuilding") with zero timeout. Sets "*locked" to FALSE if another process holds it.
 * That process then does the repair, so this one skips it, and starts normally. Its queries may then build automatic
 * indexes concurrently, which AIM allows. A dead repairer's lock vanishes, so the next process startup resumes the repair.
 * Returns YDB_OK, or a YDB_ERR_* status (already reported).
 */
static int take_rebuilding_lock(boolean_t *locked) {
	ydb_buffer_t octo_global, locksub;
	int	     status;

	init_rebuilding_lock(&octo_global, &locksub);
	status = ydb_lock_incr_s(0, &octo_global, 1, &locksub);
	*locked = status == YDB_OK;
	if (status == YDB_LOCK_TIMEOUT)
		return YDB_OK;
	YDB_ERROR_CHECK(status);
	return status;
}

/* Release the lock that "take_rebuilding_lock()" took
 *
 * Releases the M lock that "take_rebuilding_lock()" took.
 * Returns YDB_OK, or a YDB_ERR_* status (already reported).
 */
static int release_rebuilding_lock(void) {
	ydb_buffer_t octo_global, locksub;
	int	     status;

	init_rebuilding_lock(&octo_global, &locksub);
	status = ydb_lock_decr_s(&octo_global, 1, &locksub);
	YDB_ERROR_CHECK(status);
	return status;
}

/* Take the build lock of a table for a repair
 *
 * Takes the build lock of "table_name" for a repair, unless this process already holds it (see "lockTableForRepair^%ydboctoLock").
 * Sets "*locked" to FALSE if another process holds it, e.g. a CREATE INDEX or a query's automatic build. The caller then
 * skips the table.
 * Returns YDB_OK, or a YDB_ERR_* status (already reported).
 */
static int lock_table_for_repair(char *table_name, boolean_t *locked) {
	ydb_string_t ci_table;
	ydb_int_t    got_lock;
	int	     status;

	ci_table.address = table_name;
	ci_table.length = strlen(table_name);
	status = ydb_ci("_ydboctoLockTableForRepair", &got_lock, &ci_table);
	YDB_ERROR_CHECK(status);
	*locked = status == YDB_OK && got_lock;
	return status;
}

/* Release the build locks that "lock_table_for_repair()" took
 *
 * Releases the build locks that "lock_table_for_repair()" took, and kills their markers.
 * Returns YDB_OK, or a YDB_ERR_* status (already reported).
 */
static int unlock_tables_for_repair(void) {
	int status;

	status = ydb_ci("_ydboctoUnlockTablesForRepair");
	YDB_ERROR_CHECK(status);
	return status;
}

/* Find the next index of a table that names a cross reference
 *
 * Finds index, automatic or made by CREATE INDEX, by walking ^%ydboctoocto("tableindexdependency",table_name,*) to
 * read each index's "cachekeys".
 * The walk starts after the name that "index_name" holds: an empty string for the first index that uses "cache_key",
 * or the name that the previous call returned for the next one.
 * Sets "*found" to TRUE if a live index on "table_name" uses "cache_key", else FALSE.
 * If found, "index_name" (OCTO_MAX_IDENT + 1 bytes) holds its name and "index_defn" its catalog description.
 * Returns YDB_OK on success, or a YDB_ERR_* status (already reported) on failure.
 */
int find_index_using_cache_key(char *table_name, char *cache_key, char *index_name, IndexDefinition *index_defn, boolean_t *found) {
	ydb_buffer_t octo_global, subs[3];
	boolean_t    is_automatic;
	int	     status;

	*found = FALSE;
	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_TABLEINDEXDEPENDENCY, &subs[0]);
	YDB_STRING_TO_BUFFER(table_name, &subs[1]);
	subs[2].buf_addr = index_name;
	subs[2].len_alloc = OCTO_MAX_IDENT; /* reserve 1 byte for null terminator */
	subs[2].len_used = strlen(index_name);
	for (;;) {
		status = ydb_subscript_next_s(&octo_global, 3, &subs[0], &subs[2]);
		if (status == YDB_ERR_NODEEND)
			return YDB_OK;
		YDB_ERROR_CHECK(status);
		if (status != YDB_OK)
			return status;
		index_name[subs[2].len_used] = '\0';
		if (!find_index_or_autoindex(index_name, index_defn, &is_automatic))
			continue;
		for (int col = 0; col < index_defn->num_columns; col++) {
			if (strcmp(index_defn->cache_keys[col], cache_key) == 0) {
				*found = TRUE;
				return YDB_OK;
			}
		}
	}
}

/* Rewrite the stored display text of an expression element
 *
 * Rewrites the stored display text of each expression element whose routine is "cache_key", in every index on
 * "table_name", when it differs from "display_text". It is ^%ydboctoschema(index,"columns",n), which
 * setColumnText^%ydboctoIndex writes. Native "\d" and pg_get_indexdef() both read it from there.
 * Indexes that share a routine have the same display text, as the name of the routine is a hash of that text (see
 * "generate_index_column_expression_routine()"). They may be typed differently, e.g. "upper(c)" and "UPPER( c )".
 *
 * So a stored text differs from "display_text" only if it was changed outside Octo, and this function puts it right.
 * Queries that use index expressions will find the index by this text, and "\d" shows it.
 * The text names no routine or AIM global, so no AIM rebuild is needed.
 * Returns 0 on success or 1 on failure (an ERROR will already have been issued).
 */
static int refresh_index_display_text(char *table_name, char *cache_key, char *display_text) {
	ydb_buffer_t	octo_global, tid_subs[3];
	ydb_string_t	ci_index, ci_text;
	char		index_name[OCTO_MAX_IDENT + 1];
	IndexDefinition index_defn;
	size_t		display_text_len;
	int		status;

	display_text_len = strlen(display_text);
	ci_text.address = display_text;
	ci_text.length = display_text_len;
	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_TABLEINDEXDEPENDENCY, &tid_subs[0]);
	YDB_STRING_TO_BUFFER(table_name, &tid_subs[1]);
	tid_subs[2].buf_addr = index_name;
	tid_subs[2].len_alloc = OCTO_MAX_IDENT; /* reserve 1 byte for null terminator */
	tid_subs[2].len_used = 0;
	for (;;) {
		status = ydb_subscript_next_s(&octo_global, 3, &tid_subs[0], &tid_subs[2]);
		if (status == YDB_ERR_NODEEND) {
			status = YDB_OK;
			break;
		}
		YDB_ERROR_CHECK(status);
		if (status != YDB_OK)
			break;
		index_name[tid_subs[2].len_used] = '\0';
		if (!find_index(index_name, &index_defn))
			continue;
		ci_index.address = index_name;
		ci_index.length = strlen(index_name);
		for (int col = 0; col < index_defn.num_columns; col++) {
			if (strcmp(index_defn.cache_keys[col], cache_key) != 0)
				continue;
			if (strcmp(index_defn.column_names[col], display_text) == 0)
				continue;
			if (display_text_len > OCTO_MAX_INDEX_COLUMN_TEXT) {
				ERROR(ERR_INDEX_EXPRESSION_TOO_LONG, (int)display_text_len, OCTO_MAX_INDEX_COLUMN_TEXT);
				return 1;
			}
			/* ^%ydboctoschema(index_name,"columns",n)=display_text */
			status = ydb_ci("_ydboctoSetIndexColumnText", &ci_index, (ydb_int_t)(col + 1), &ci_text);
			YDB_ERROR_CHECK(status);
			if (status != YDB_OK)
				break;
			memcpy(index_defn.column_names[col], display_text, display_text_len + 1);
		}
		if (status != YDB_OK)
			break;
	}
	return status != YDB_OK;
}

/* Delete a transform routine, its registration and its triggers
 *
 * Deletes the routine registered under ^%ydboctoocto("indexxformplans",table_name,cache_key): its ".m" file, every ".o"
 * file, its registration and any trigger that still calls it. So call it only if no index uses the routine.
 * Returns 0 on success or 1 on failure (an ERROR will already have been issued).
 */
static int discard_routine(char *table_name, char *cache_key) {
	ydb_string_t ci_table, ci_cache_key;
	int	     status;

	ci_table.address = table_name;
	ci_table.length = strlen(table_name);
	ci_cache_key.address = cache_key;
	ci_cache_key.length = strlen(cache_key);
	status = ydb_ci("_ydboctoDiscardIndexXformPlan", &ci_table, &ci_cache_key);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1;
	return 0;
}

/* Delete the files of a transform routine
 *
 * Deletes the ".m" file and every ".o" file of the routine in "filename", which the caller is about to write again.
 * Keeps its registration, and the triggers that call it, as an index still uses them.
 * Returns 0 on success or 1 on failure (an ERROR will already have been issued).
 */
static int discard_routine_files(char *filename) {
	ydb_string_t ci_filename;
	int	     status;

	ci_filename.address = filename;
	ci_filename.length = strlen(filename);
	status = ydb_ci("_ydboctoDiscardPlan", &ci_filename);
	YDB_ERROR_CHECK(status);
	return status != YDB_OK;
}

/* Re-parses the stored CREATE INDEX text of index "index_name" on table "table_name", without executing it.
 * Sets "*create_index_out" to the parsed statement and "*table_out" to the table's definition.
 * Expects "memory_chunks" to be allocated and "parse_context" to hold a cursor.
 * Returns 0 on success or 1 on failure (an ERROR will already have been issued).
 */
static int reparse_create_index(char *table_name, char *index_name, ParseContext *parse_context,
				SqlCreateIndexStatement **create_index_out, SqlTable **table_out) {
	SqlStatement *result, *table_stmt;
	ydb_buffer_t  index_name_buff;
	int	      status;

	/* Copy the stored CREATE INDEX text to the start of "input_buffer_combined" and parse it */
	YDB_STRING_TO_BUFFER(index_name, &index_name_buff);
	if (get_table_or_view_text_definition(&index_name_buff, NULL))
		return 1;
	old_input_index = 0;
	old_input_line_num = 0;
	old_input_line_begin = input_buffer_combined; /* "yyerror()" reads the text of the statement from here */
	INIT_VIEW_CACHE_FOR_CURRENT_QUERY(config->global_names.loadedschemas, status);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1;
	result = parse_line(parse_context);
	if (result == NULL) {
		INFO(INFO_RETURNING_FAILURE, "parse_line");
		return 1;
	}
	assert(result->type == create_index_STATEMENT);
	UNPACK_SQL_STATEMENT(*create_index_out, result, create_index);
	table_stmt = find_view_or_table(table_name);
	if (table_stmt == NULL) {
		issue_unknown_relation_error(table_name, NULL, TRUE);
		return 1;
	}
	assert(table_stmt->type == create_table_STATEMENT);
	UNPACK_SQL_STATEMENT(*table_out, table_stmt, create_table);
	return 0;
}

/* What "reparse_and_regenerate()" returns when it dropped an index whose rebuild failed */
#define REGENERATE_INDEX_DROPPED 2

/* Drop index "index_name" of "table_name", whose rebuild failed, as a process start drops an index that it cannot rebuild.
 *
 * The caller holds the DDL lock. Issues WARN_INDEX_NOT_REBUILT with the CREATE INDEX statement, or WARN_INDEX_NOT_DROPPED
 * if the drop fails.
 * Returns REGENERATE_INDEX_DROPPED once the index is dropped, or 1 on failure.
 */
static int drop_index_not_rebuilt(char *table_name, char *index_name) {
	ydb_buffer_t index_buff;
	ydb_string_t ci_index;
	char	    *create_index_text;
	int	     status;

	/* Get the statement before the drop deletes it, for the warning. If it cannot be read, an error was issued. */
	YDB_STRING_TO_BUFFER(index_name, &index_buff);
	if (get_table_or_view_text_definition(&index_buff, &create_index_text))
		create_index_text = NULL;

	ci_index.address = index_name;
	ci_index.length = strlen(index_name);
	status = ydb_ci("_ydboctoDropFailedIndexRebuild", &ci_index);
	YDB_ERROR_CHECK(status);

	/* The warning comes after the drop, so that it says what was done */
	if (YDB_OK != status) {
		WARNING(WARN_INDEX_NOT_DROPPED, index_name, table_name);
		free(create_index_text);
		return 1;
	}

	WARNING(WARN_INDEX_NOT_REBUILT, index_name, table_name, (NULL != create_index_text) ? create_index_text : "(unknown)");
	free(create_index_text);
	return REGENERATE_INDEX_DROPPED;
}

/* Regenerates the transform routine registered under ^%ydboctoocto("indexxformplans",table_name,cache_key), if stale.
 *
 * Re-parses the CREATE INDEX text of one live index that uses "cache_key", without executing it.
 * Refreshes the stored display text of that element (see "refresh_index_display_text()").
 * Generates the routine of its matching expression element in memory and compares the body hash with the stored one.
 * Rewrites the routine if the hashes differ or its ".m" file is missing. The missing-file check is separate
 * because equal hashes cannot reveal a file deleted outside Octo, e.g. by clearing the plan directory.
 * If the hashes differ, also rebuilds the AIM data, because the old routine computed its subscripts.
 * If that rebuild fails, drops the index with WARN_INDEX_NOT_REBUILT, as a process start does with an index that it
 * cannot rebuild (see "rebuild_listed_indexes()"). The next start would fail on it the same way.
 * If no index uses the routine and its ".m" file is missing, deletes its registration instead.
 *
 * Expects "memory_chunks" to be allocated and "parse_context" to hold a cursor.
 * Sets "index_name" (OCTO_MAX_IDENT + 1 bytes) to the name of the index that uses the routine, once found.
 * Returns 0 on success, REGENERATE_INDEX_DROPPED if it dropped the index, or 1 on failure. Any ERROR issued here may
 * not name the index, so on a failure the caller should then issue WARN_INDEX_NOT_REGENERATED.
 */
static int reparse_and_regenerate(char *table_name, char *cache_key, char *index_name, IndexDefinition *index_defn,
				  ParseContext *parse_context) {
	SqlCreateIndexStatement *create_index;
	SqlColumnList		*start_cl, *cur_cl;
	SqlTable		*table;
	SqlColumn		*column;
	ydb_buffer_t		 octo_global, subs[4], value_buff;
	char			 filename[OCTO_PATH_MAX];
	char			 body_hash[INDEX_XFORM_BODY_HASH_LEN + 1], stored_hash[INDEX_XFORM_BODY_HASH_LEN + 1];
	char			*routine_name, *routine_text, *display_text;
	boolean_t		 found, hash_changed;
	int			 status;

	/* Read ^%ydboctoocto("indexxformplans",table_name,cache_key)=filename */
	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEXXFORMPLANS, &subs[0]);
	YDB_STRING_TO_BUFFER(table_name, &subs[1]);
	YDB_STRING_TO_BUFFER(cache_key, &subs[2]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_BODYHASH, &subs[3]);
	OCTO_SET_NULL_TERMINATED_BUFFER(value_buff, filename);
	status = ydb_get_s(&octo_global, 3, &subs[0], &value_buff);
	if (status == YDB_ERR_GVUNDEF)
		return 0; /* In case it has been killed outside Octo: Octo never does this */
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1;
	filename[value_buff.len_used] = '\0';

	index_name[0] = '\0'; /* Start the walk at the first index of the table */
	status = find_index_using_cache_key(table_name, cache_key, index_name, index_defn, &found);
	if (status != YDB_OK || !found)
		index_name[0] = '\0'; /* It may hold the name of another index, from the walk */
	if (status != YDB_OK)
		return 1;
	if (!found) {
		/* No index uses the routine, e.g. one left by a CREATE INDEX that stopped before it removed it.
		 * DISCARD ALL or DISCARD XREFS deletes it.
		 * If its file is already gone, delete its registration now. Else every process start finds it missing,
		 * and takes the DDL lock for it again.
		 */
		if (access(filename, F_OK) != 0)
			return discard_routine(table_name, cache_key);
		return 0;
	}

	if (reparse_create_index(table_name, index_name, parse_context, &create_index, &table))
		return 1;

	/* Find the expression element whose routine name is "cache_key". Each name hashes the table, the column
	 * and the expression text, so only one element can match.
	 */
	found = FALSE;
	UNPACK_SQL_STATEMENT(start_cl, create_index->columns, column_list);
	cur_cl = start_cl;
	do {
		if (qualify_create_index_expression(cur_cl->value, table, &column))
			return 1;
		if (cur_cl->value->type != value_STATEMENT || cur_cl->value->v.value->type != COLUMN_REFERENCE) {
			if (generate_index_column_expression_routine(table, column, cur_cl->value, &routine_name, &routine_text,
								     body_hash))
				return 1;
			if (strcmp(routine_name, cache_key) == 0) {
				found = TRUE;
				break;
			}
			free(routine_text);
		}
		cur_cl = cur_cl->next;
	} while (cur_cl != start_cl);
	if (!found)
		return 1; /* Routine naming changed. AIM's trigger still calls the old name, which no element generates. */

	display_text = get_index_expression_display_text(cur_cl->value, column);
	if (display_text == NULL || refresh_index_display_text(table_name, cache_key, display_text)) {
		free(routine_text);
		return 1;
	}

	/* Read the "bodyhash" subnode */
	OCTO_SET_NULL_TERMINATED_BUFFER(value_buff, stored_hash);
	status = ydb_get_s(&octo_global, 4, &subs[0], &value_buff);
	switch (status) {
	case YDB_OK:
		stored_hash[value_buff.len_used] = '\0';
		break;
	case YDB_ERR_GVUNDEF:
	case YDB_ERR_INVSTRLEN:
		stored_hash[0] = '\0'; /* No valid hash is stored, so the routine counts as changed */
		break;
	default:
		YDB_ERROR_CHECK(status);
		free(routine_text);
		return 1;
	}
	hash_changed = strcmp(stored_hash, body_hash) != 0;
	if (!hash_changed && access(filename, F_OK) == 0) {
		free(routine_text);
		return 0;
	}

	/* Delete the old ".m" and every ".o" file of the routine, then write the new one.
	 * If the AIM data needs a rebuild, store an empty hash until that rebuild succeeds. Then a rebuild that is
	 * interrupted, e.g. as the process is killed, still counts as changed, so the next check retries it.
	 */
	if (discard_routine_files(filename)) {
		free(routine_text);
		return 1;
	}
	status = write_index_column_expression_routine(table, routine_name, routine_text, hash_changed ? "" : body_hash);
	free(routine_text);
	if (status)
		return 1;
	if (!hash_changed)
		return 0;
	/* Rebuild with no DDL lock, so other processes keep running. The table's build lock still keeps DDL off it.
	 * First mark the cross reference incomplete, and discard the table's plans, while the DDL lock still keeps queries
	 * out. Queries then plan a table scan instead (see "match_index_expressions()"). Else one that started before the
	 * teardown below would read the cross reference as it is deleted, and miss rows. A plan cached while an earlier
	 * routine of this repair rebuilt with no DDL lock would do so too.
	 * Retake the DDL lock even if the rebuild fails. If that retake fails, "ddl_lock_held" is FALSE, and the caller
	 * must stop its repair.
	 */
	/* Say which index is rebuilt before the build, since it can take a while on a large table. This is the message of
	 * every process start that rebuilds an index (see "rebuild_listed_indexes()").
	 */
	INFO(INFO_INDEX_REBUILDING, index_name, table_name);
	if (mark_index_xref_incomplete(table_name, cache_key) || !release_ddl())
		return 1;
	status = rebuild_index_via_aim(table, column, cache_key);
	if (!lock_ddl())
		return 1;
	if (status)
		return drop_index_not_rebuilt(table_name, index_name);

	YDB_STRING_TO_BUFFER(body_hash, &value_buff);
	status = ydb_set_s(&octo_global, 4, &subs[0], &value_buff);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1;
	return 0;
}

/* A function that re-parses a stored CREATE INDEX, called by "run_with_parse_state()" */
typedef int (*reparse_fn_t)(char *table_name, char *cache_key, char *index_name, IndexDefinition *index_defn,
			    ParseContext *parse_context);

/* Run a function with the parse state that it needs
 *
 * Runs "reparse_fn" with the parse state it needs, then frees that state.
 * Note: Following code is similar to that in "auto_upgrade_binary_table_or_view_definition_helper.c".
 * Returns what "reparse_fn" returns: 0 on success or 1 on failure.
 */
static int run_with_parse_state(reparse_fn_t reparse_fn, char *table_name, char *cache_key, char *index_name) {
	ydb_buffer_t	schema_global, cursor_ydb_buff;
	char		cursor_buffer[INT64_TO_STRING_MAX];
	IndexDefinition index_defn;
	ParseContext	parse_context;
	ydb_long_t	cursorId;
	int		status;

	YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);
	memory_chunks = alloc_chunk(MEMORY_CHUNK_SIZE);
	memset(&parse_context, 0, sizeof(parse_context));
	cursor_ydb_buff.buf_addr = cursor_buffer;
	cursor_ydb_buff.len_alloc = sizeof(cursor_buffer);
	cursorId = create_cursor(&schema_global, &cursor_ydb_buff);
	if (cursorId < 0) {
		status = 1;
	} else {
		parse_context.cursorId = cursorId;
		parse_context.cursorIdString = cursor_ydb_buff.buf_addr;
		status = reparse_fn(table_name, cache_key, index_name, &index_defn, &parse_context);
		DELETE_QUERY_PARAMETER_CURSOR_LVN(&cursor_ydb_buff);
	}
	OCTO_CFREE(memory_chunks);
	ERASE_INPUT_BUFFER; /* Clear the re-parsed CREATE INDEX text so it does not confuse later queries */
	return status;
}

/* Runs "reparse_and_regenerate()" for the routine registered under ^%ydboctoocto("indexxformplans",table_name,cache_key).
 *
 * On failure, issues WARN_INDEX_NOT_REGENERATED. The caller carries on with the other routines,
 * because one index that cannot be regenerated must not stop Octo from starting.
 * If it dropped an index whose rebuild failed, runs it again: another index on the same expression shares the routine
 * and the cross reference, which the drop kept, and which are still not rebuilt.
 * Returns 0 on success or 1 on failure.
 */
static int regenerate_routine(char *table_name, char *cache_key) {
	char index_name[OCTO_MAX_IDENT + 1];
	int  status;

	do {
		index_name[0] = '\0';
		status = run_with_parse_state(reparse_and_regenerate, table_name, cache_key, index_name);
	} while (REGENERATE_INDEX_DROPPED == status);
	if (status)
		WARNING(WARN_INDEX_NOT_REGENERATED, index_name[0] ? index_name : "(unknown)", table_name);
	return status;
}

/* Set up the subscripts that walk the transform routines
 *
 * Sets up "subs" to walk ^%ydboctoocto("indexxformplans",table_name,cache_key) with
 * "next_routine()". "table_name" and "cache_key" must each have OCTO_MAX_IDENT + 1 bytes.
 */
static void init_routine_subs(ydb_buffer_t *subs, char *table_name, char *cache_key) {
	YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEXXFORMPLANS, &subs[0]);
	subs[1].buf_addr = table_name;
	subs[1].len_alloc = OCTO_MAX_IDENT; /* reserve 1 byte for null terminator */
	subs[1].len_used = 0;
	subs[2].buf_addr = cache_key;
	subs[2].len_alloc = OCTO_MAX_IDENT;
	subs[2].len_used = 0;
}

/* Move to the next transform routine
 *
 * Advances "subs" to the next ^%ydboctoocto("indexxformplans",table_name,cache_key) node, in $ORDER sequence.
 * Null-terminates "table_name" and "cache_key".
 * Returns YDB_OK, YDB_ERR_NODEEND after the last node, or another YDB_ERR_* status (already reported).
 */
static int next_routine(ydb_buffer_t *octo_global, ydb_buffer_t *subs) {
	int status;

	for (;;) {
		if (subs[1].len_used != 0) {
			status = ydb_subscript_next_s(octo_global, 3, &subs[0], &subs[2]);
			if (status == YDB_OK) {
				subs[2].buf_addr[subs[2].len_used] = '\0';
				return YDB_OK;
			}
			if (status != YDB_ERR_NODEEND) {
				YDB_ERROR_CHECK(status);
				return status;
			}
		}
		status = ydb_subscript_next_s(octo_global, 2, &subs[0], &subs[1]);
		if (status == YDB_ERR_NODEEND)
			return status;
		YDB_ERROR_CHECK(status);
		if (status != YDB_OK)
			return status;
		subs[1].buf_addr[subs[1].len_used] = '\0';
		subs[2].len_used = 0;
	}
}

/* Test if the file of a transform routine is missing
 *
 * Sets "*missing" to TRUE if the ".m" file named by the "subs" node does not exist, else FALSE.
 * A node deleted meanwhile by a concurrent DROP INDEX counts as not missing, since there is nothing to repair.
 * Returns YDB_OK on success, or a YDB_ERR_* status (already reported) on failure.
 */
static int routine_file_missing(ydb_buffer_t *octo_global, ydb_buffer_t *subs, boolean_t *missing) {
	ydb_buffer_t value_buff;
	char	     filename[OCTO_PATH_MAX];
	int	     status;

	*missing = FALSE;
	OCTO_SET_NULL_TERMINATED_BUFFER(value_buff, filename);
	status = ydb_get_s(octo_global, 3, &subs[0], &value_buff);
	if (status == YDB_ERR_GVUNDEF)
		return YDB_OK;
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return status;
	filename[value_buff.len_used] = '\0';
	*missing = access(filename, F_OK) != 0;
	return YDB_OK;
}

/* Regenerate the stale transform routines after a plan-format upgrade
 *
 * Regenerates the stale transform routines of all expression indexes, after a plan-format upgrade.
 * A newer Octo may generate different code for the same expression, so compare the body hash of every routine
 * to see if it's stale. Regenerates each routine once, even when several indexes share it.
 * The check is necessary because the upgrade keeps these routines (see "discardAllPlans^%ydboctoDiscard"), since AIM's
 * trigger on the table needs them on every write (see comments on OCTOLIT_INDEXXFORMPLANS in octo.h).
 *
 * Kills ^%ydboctoocto(OCTOLIT_INDEXXFORMCHECK) only if every routine was regenerated. Otherwise the next process
 * start checks them all again, and warns again about each routine it cannot regenerate.
 *
 * Must run after "auto_upgrade_binary_definition_if_needed()", since it reads the upgraded table definitions.
 * Returns YDB_OK on success and a non-zero (YDB_ERR_* status code or 1) on errors.
 */
static int regenerate_index_expression_routines(void) {
	ydb_buffer_t octo_global, subs[3], check_subs;
	char	     table_name[OCTO_MAX_IDENT + 1], cache_key[OCTO_MAX_IDENT + 1];
	boolean_t    any_failed, locked;
	int	     status, lock_status;

	/* If another process startup is already doing this check, skip it (see comments on "ddl_lock_held") */
	status = take_rebuilding_lock(&locked);
	if (status != YDB_OK || !locked)
		return status;
	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	if (!lock_ddl()) {
		release_rebuilding_lock();
		return 1; /* An error was already issued */
	}
	any_failed = FALSE;
	init_routine_subs(subs, table_name, cache_key);
	for (;;) {
		status = next_routine(&octo_global, subs);
		if (status != YDB_OK)
			break;
		status = lock_table_for_repair(table_name, &locked);
		if (status != YDB_OK)
			break;
		if (!locked || regenerate_routine(table_name, cache_key))
			any_failed = TRUE;
		if (!ddl_lock_held) {
			status = 1; /* A rebuild could not retake the DDL lock, and issued an error */
			break;
		}
	}
	if (status == YDB_ERR_NODEEND) {
		status = YDB_OK;
		if (!any_failed) {
			YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEXXFORMCHECK, &check_subs);
			status = ydb_delete_s(&octo_global, 1, &check_subs, YDB_DEL_TREE);
			YDB_ERROR_CHECK(status);
		}
	}
	lock_status = unlock_tables_for_repair();
	if (status == YDB_OK)
		status = lock_status;
	if (ddl_lock_held && !release_ddl() && status == YDB_OK)
		status = 1; /* An error was already issued */
	lock_status = release_rebuilding_lock();
	if (status == YDB_OK)
		status = lock_status;
	return status;
}

/* Recreates the transform routine of each expression index whose ".m" file is missing. Runs at every process start.
 *
 * Someone may delete the ".m" files outside Octo, e.g. by clearing the plan directory. Then every write to the
 * table fails with ZLINKFILE, from any process that writes its global, Octo or not.
 * Walks the routines without any lock or parsing, so it costs one "access()" per routine when none is missing.
 * Takes the DDL lock at the first missing file, and re-checks that file under the lock in case a concurrent
 * process already repaired it. Skips the repair if another process startup is already doing it
 * (see comments on "ddl_lock_held").
 *
 * Must run after "auto_upgrade_binary_definition_if_needed()", since it reads the upgraded table definitions.
 * Returns YDB_OK on success and a non-zero (YDB_ERR_* status code or 1) on errors.
 */
static int repair_missing_index_expression_routines(void) {
	ydb_buffer_t octo_global, subs[3];
	char	     table_name[OCTO_MAX_IDENT + 1], cache_key[OCTO_MAX_IDENT + 1];
	boolean_t    locked, table_locked, missing;
	int	     status, lock_status;

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	locked = FALSE;
	init_routine_subs(subs, table_name, cache_key);
	for (;;) {
		status = next_routine(&octo_global, subs);
		if (status != YDB_OK)
			break;
		status = routine_file_missing(&octo_global, subs, &missing);
		if (status != YDB_OK)
			break;
		if (!missing)
			continue;
		if (!locked) {
			/* If another process startup is already repairing, skip the repair (see comments on "ddl_lock_held") */
			status = take_rebuilding_lock(&locked);
			if (status != YDB_OK || !locked)
				break;
			if (!lock_ddl()) {
				status = 1; /* An error was already issued */
				break;
			}
			status = routine_file_missing(&octo_global, subs, &missing);
			if (status != YDB_OK)
				break;
			if (!missing)
				continue;
		}
		/* Skip a table whose build lock another process holds, e.g. a CREATE INDEX or a query's automatic build.
		 * Its file stays missing, so the next process startup retries it.
		 */
		status = lock_table_for_repair(table_name, &table_locked);
		if (status != YDB_OK)
			break;
		/* On failure it warns, and the other routines still get repaired */
		if (table_locked)
			regenerate_routine(table_name, cache_key);
		if (!ddl_lock_held) {
			status = 1; /* A rebuild could not retake the DDL lock, and issued an error */
			break;
		}
	}
	if (status == YDB_ERR_NODEEND)
		status = YDB_OK;
	if (locked) {
		lock_status = unlock_tables_for_repair();
		if (status == YDB_OK)
			status = lock_status;
		if (ddl_lock_held && !release_ddl() && status == YDB_OK)
			status = 1; /* An error was already issued */
		lock_status = release_rebuilding_lock();
		if (status == YDB_OK)
			status = lock_status;
	}
	return status;
}

/* Rebuilds each cross reference of CREATE INDEX index "index_name" on "table_name" that is not complete.
 * Re-parses the stored CREATE INDEX text to resolve the column of each list element, as CREATE INDEX does.
 * "build_index_via_aim()" then sets the element's ^%ydbAIMOctoCache entry afresh, also as CREATE INDEX does.
 * The cross reference of a plain column is keyed by its name, and that of an expression by its transform routine.
 * That routine must exist, so "check_index_definitions()" recreates any missing routine first.
 * "cache_key" is unused: it is there to match "reparse_fn_t".
 * Returns 0 on success or 1 on failure (an ERROR will already have been issued).
 */
static int rebuild_index_columns(char *table_name, char *cache_key, char *index_name, IndexDefinition *index_defn,
				 ParseContext *parse_context) {
	SqlCreateIndexStatement *create_index;
	SqlColumnList		*start_cl, *cur_cl;
	SqlTable		*table;
	SqlColumn		*column;
	boolean_t		 is_expression;
	int			 col;

	UNUSED(cache_key);
	if (!find_index(index_name, index_defn))
		return 0; /* The caller holds the table's build lock, so the index cannot have been dropped meanwhile */
	if (reparse_create_index(table_name, index_name, parse_context, &create_index, &table))
		return 1;
	/* The record was stored from this same text, so its list elements match the record's columns, in order */
	UNPACK_SQL_STATEMENT(start_cl, create_index->columns, column_list);
	cur_cl = start_cl;
	col = 0;
	do {
		assert(col < index_defn->num_columns);
		if (!aim_xref_already_built(table_name, index_defn->cache_keys[col])) {
			if (qualify_create_index_expression(cur_cl->value, table, &column))
				return 1;
			is_expression = cur_cl->value->type != value_STATEMENT || cur_cl->value->v.value->type != COLUMN_REFERENCE;
			if (build_index_via_aim(table, column, is_expression ? index_defn->cache_keys[col] : NULL, TRUE)
			    || mark_index_xref_complete(table_name, index_defn->cache_keys[col]))
				return 1;
		}
		col++;
		cur_cl = cur_cl->next;
	} while (cur_cl != start_cl && col < index_defn->num_columns);
	return 0;
}

/* Test if ^%ydbAIMOctoGen exists
 *
 * Sets "*exists" to TRUE if ^%ydbAIMOctoGen exists, else FALSE. Reading it opens the AIM region.
 * Returns YDB_OK on success, or a YDB_ERR_* status (already reported) on failure, e.g. DBFILERR if "aim.dat" is missing.
 */
static int aim_sentinel_exists(boolean_t *exists) {
	ydb_buffer_t gen_global;
	unsigned int data_ret;
	int	     status;

	YDB_LITERAL_TO_BUFFER(OCTOLIT_AIM_OCTO_GEN, &gen_global);
	status = ydb_data_s(&gen_global, 0, NULL, &data_ret);
	YDB_ERROR_CHECK(status);
	if (status == YDB_OK)
		*exists = data_ret != 0;
	return status;
}

/* Rebuilds the cross reference of the automatic index on column "column_name" of "table_name", as a query would.
 *
 * "build_index_via_aim()" runs the plan that a query runs for a column with no cross reference. The index keeps its
 * record, and so its name: that plan stores no record while "%ydboctoForcedIndexBuild" is set, as it is during this rebuild
 * (see "tmpl_physical_plan.ctemplate"). Nor does it mark the cross reference complete, so this function does that once it
 * is built.
 * "index_name", "index_defn" and "parse_context" are unused: they are there to match "reparse_fn_t".
 * Returns 0 on success or 1 on failure (an ERROR will already have been issued).
 */
static int rebuild_automatic_index(char *table_name, char *column_name, char *index_name, IndexDefinition *index_defn,
				   ParseContext *parse_context) {
	SqlStatement *table_stmt;
	SqlTable     *table;
	SqlColumn    *column;
	int	      status;

	UNUSED(index_name);
	UNUSED(index_defn);
	UNUSED(parse_context);

	INIT_VIEW_CACHE_FOR_CURRENT_QUERY(config->global_names.loadedschemas, status);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1; /* The table cannot be looked up. The error was issued just above. */

	/* The caller holds the table's build lock, which DDL on the table waits for, and DROP TABLE deletes the index records
	 * of its table. So the table of an index record exists, with the column.
	 */
	table_stmt = find_view_or_table(table_name);
	assert((NULL != table_stmt) && (create_table_STATEMENT == table_stmt->type));
	UNPACK_SQL_STATEMENT(table, table_stmt, create_table);
	column = find_column(column_name, table);
	assert(NULL != column);

	if (build_index_via_aim(table, column, NULL, TRUE))
		return 1;
	return mark_index_xref_complete(table_name, column_name);
}

/* Test if every cross reference of the index "index_name" on "table_name" is built
 *
 * Returns TRUE if "index_name" is an index made by CREATE INDEX and each of its cross references is complete, else FALSE.
 */
static boolean_t index_xrefs_all_built(char *table_name, char *index_name) {
	IndexDefinition index_defn;
	boolean_t	all_built;
	int		col;

	all_built = find_index(index_name, &index_defn);
	for (col = 0; all_built && (col < index_defn.num_columns); col++)
		all_built = aim_xref_already_built(table_name, index_defn.cache_keys[col]);

	return all_built;
}

/* Rebuilds each index listed in %ydboctoIndexRebuild(table,name) (see "listRebuilds^%ydboctoIndex").
 *
 * The node of an automatic index holds its column, and that of an index made by CREATE INDEX is empty. The two differ
 * only in how they are built: an automatic index as a query builds it ("rebuild_automatic_index()"), whatever the
 * "autoindex" setting is, and one made by CREATE INDEX from its stored statement ("rebuild_index_columns()").
 * Before the first rebuild, issues WARN_INDEX_REBUILD. That warning shows by default, unlike the INFO line per index,
 * so a user who sees a slow start knows why. If nothing is rebuilt, there is no warning. Nor is there one after an
 * upgrade of the index format in this process: WARN_INDEX_FORMAT_UPGRADE already said that the indexes are rebuilt.
 * The warning does not name one cause, as a start that resumes the rebuild of a stopped process cannot tell whether
 * the AIM region was recreated or an upgrade was stopped.
 * An index that cannot be rebuilt is dropped, and the other indexes are still rebuilt. It is not left for the next
 * process start to try: what made it fail, e.g. a row whose value its expression rejects, would make it fail again, at
 * the cost of a scan of the table at every start. The warning names it, once it is dropped. For an index made by
 * CREATE INDEX it has the statement too, as the drop deletes that statement and the user may not have kept it.
 * If the drop fails too, e.g. the AIM region is full, the index stays as it is, with a cross reference that is not
 * complete, so no plan reads it. WARN_INDEX_NOT_DROPPED says so, the other indexes are still rebuilt, and Octo still
 * starts. "*incomplete" is then set to TRUE, which tells the caller to leave the repair for the next start to do again.
 * The caller holds no DDL lock, only the build lock of each listed table. So the drop retakes the DDL lock, as it
 * changes the catalog, and releases it right after. The drop cannot currently do without it: each column of a
 * multi-column index is marked complete as it rebuilds, so a query may be reading one column when a later column fails.
 * Returns YDB_OK on success, or a non-zero (YDB_ERR_* status code or 1) on failure (already reported).
 */
static int rebuild_listed_indexes(boolean_t *incomplete) {
	ydb_buffer_t rebuild_lvn, subs[2], column_buff;
	ydb_string_t ci_index;
	char	     table_name[OCTO_MAX_IDENT + 1], index_name[OCTO_MAX_IDENT + 1], column_name[OCTO_MAX_IDENT + 1];
	char	    *create_index_text;
	boolean_t    is_automatic, warned;
	int	     status, failed, drop_status;

	YDB_LITERAL_TO_BUFFER(OCTOLIT_YDBOCTOINDEXREBUILD, &rebuild_lvn);
	subs[0].buf_addr = table_name;
	subs[0].len_alloc = OCTO_MAX_IDENT; /* reserve 1 byte for null terminator */
	subs[0].len_used = 0;
	subs[1].buf_addr = index_name;
	subs[1].len_alloc = OCTO_MAX_IDENT; /* reserve 1 byte for null terminator */
	column_buff.buf_addr = column_name;
	column_buff.len_alloc = OCTO_MAX_IDENT; /* reserve 1 byte for null terminator */

	warned = index_format_upgrade_warned;
	for (;;) {
		status = ydb_subscript_next_s(&rebuild_lvn, 1, &subs[0], &subs[0]);
		if (status == YDB_ERR_NODEEND)
			return YDB_OK;
		YDB_ERROR_CHECK(status);
		if (status != YDB_OK)
			return status;
		table_name[subs[0].len_used] = '\0';
		subs[1].len_used = 0;

		for (;;) {
			status = ydb_subscript_next_s(&rebuild_lvn, 2, &subs[0], &subs[1]);
			if (status == YDB_ERR_NODEEND)
				break;
			YDB_ERROR_CHECK(status);
			if (status != YDB_OK)
				return status;
			index_name[subs[1].len_used] = '\0';

			status = ydb_get_s(&rebuild_lvn, 2, &subs[0], &column_buff);
			YDB_ERROR_CHECK(status);
			if (status != YDB_OK)
				return status;
			column_name[column_buff.len_used] = '\0';
			is_automatic = (0 != column_buff.len_used);

			/* No index that was listed before this one has built its cross reference. An automatic index never
			 * shares its column with an index made by CREATE INDEX: "storeAutoIndex^%ydboctoIndex" stores no record
			 * for a column that an index names, and "storeIndex^%ydboctoIndex" deletes the one that it adopts.
			 */
			assert(!is_automatic || !aim_xref_already_built(table_name, column_name));

			/* Two indexes made by CREATE INDEX can share a cross reference, e.g. two on one expression. The rebuild
			 * of the first one builds it, and the second one then has nothing left to rebuild, and gets no message.
			 */
			if (!is_automatic && index_xrefs_all_built(table_name, index_name))
				continue;

			if (!warned) {
				WARNING(WARN_INDEX_REBUILD, "");
				warned = TRUE;
			}
			/* Say so before the build, since it can take a while on a large table */
			INFO(INFO_INDEX_REBUILDING, index_name, table_name);
			if (is_automatic)
				failed = run_with_parse_state(rebuild_automatic_index, table_name, column_name, index_name);
			else
				failed = run_with_parse_state(rebuild_index_columns, table_name, NULL, index_name);
			if (!failed)
				continue; /* The index is rebuilt */

			/* Get the statement of an index made by CREATE INDEX before the drop deletes it, for the warning.
			 * If it cannot be read, an error was issued.
			 */
			create_index_text = NULL;
			if (!is_automatic && get_table_or_view_text_definition(&subs[1], &create_index_text))
				create_index_text = NULL;

			if (!lock_ddl()) {
				free(create_index_text);
				return 1; /* An error was already issued */
			}
			ci_index.address = index_name;
			ci_index.length = subs[1].len_used;
			drop_status = ydb_ci("_ydboctoDropFailedIndexRebuild", &ci_index);
			YDB_ERROR_CHECK(drop_status);
			if (!release_ddl()) {
				free(create_index_text);
				return 1; /* An error was already issued */
			}

			/* Each warning comes after the drop, so that it says what was done */
			if (YDB_OK != drop_status) {
				WARNING(WARN_INDEX_NOT_DROPPED, index_name, table_name);
				*incomplete = TRUE;
			} else if (is_automatic) {
				WARNING(WARN_AUTOINDEX_NOT_REBUILT, index_name, table_name);
			} else {
				WARNING(WARN_INDEX_NOT_REBUILT, index_name, table_name,
					(create_index_text != NULL) ? create_index_text : "(unknown)");
			}
			free(create_index_text);
		}
	}
}

/* Rebuild the cross references of all indexes at process start, if needed
 *
 * Rebuilds the cross references of all indexes after the AIM region was recreated, or after an index-format upgrade
 * discarded them ("upgrade_index_format_if_needed()"). Runs at every process start.
 *
 * Index records live in Octo's regions, but their cross references and ^%ydbAIMOctoCache live in the AIM region.
 * If the AIM region is recreated empty, e.g. on crash recovery if it is not journaled, or on a restore, the records survive.
 * Then "\d" lists indexes that hold no data, and queries never read an expression index again, as only CREATE INDEX
 * builds one. The first index record write sets ^%ydbAIMOctoGen in the AIM region, and so does the end of a full repair
 * (see "storeRecord^%ydboctoIndex" and "finishRebuilds^%ydboctoIndex").
 * So if it is missing while any index record exists, the AIM region was recreated. An index-format upgrade kills it
 * for the same effect, once it has discarded every cross reference. So the two causes need the same repair: build the
 * cross references of every index record again, automatic or made by CREATE INDEX.
 *
 * Costs one global read when no index exists, which does not open the AIM region, and a second one otherwise.
 * If a repair is needed, and no other process startup is doing it, takes the DDL lock (see comments on "ddl_lock_held").
 * "listRebuilds^%ydboctoIndex" then re-checks, in case a concurrent process startup already repaired. Else it lists the
 * indexes to rebuild, and takes the build locks of their tables.
 * This function rebuilds those with no DDL lock, as only C can re-parse a stored CREATE INDEX text (see
 * "rebuild_listed_indexes()"), and drops one that cannot be rebuilt.
 * Then, still with no DDL lock, "finishRebuilds^%ydboctoIndex" starts a new index generation of each table with an index
 * record, so its queries get new plans.
 * So the end of the repair never waits for a query.
 * It sets ^%ydbAIMOctoGen only after the last listed index, and only if no table was skipped. So a repair that a YottaDB
 * error or the end of the process stops partway runs again at the next start, and skips the cross references already
 * complete.
 *
 * Must run after "repair_missing_index_expression_routines()", since an expression's AIM build calls its routine.
 * Returns YDB_OK on success and a non-zero (YDB_ERR_* status code or 1) on errors.
 */
static int repair_index_xrefs(void) {
	ydb_buffer_t octo_global, subs[1];
	unsigned int data_ret;
	ydb_int_t    listed;
	boolean_t    exists, locked, incomplete;
	int	     status, finish_status, lock_status;

	incomplete = FALSE;
	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	/* Its $DATA drops to 0 when the last index record is deleted, as only its leaves hold a value.
	 * No code may set a value on ^%ydboctoocto("tableindexdependency") or ^%ydboctoocto("tableindexdependency",table).
	 * Else every start opens the AIM region, and fails if "aim.dat" is missing, even with no index.
	 */
	YDB_LITERAL_TO_BUFFER(OCTOLIT_TABLEINDEXDEPENDENCY, &subs[0]);
	status = ydb_data_s(&octo_global, 1, &subs[0], &data_ret);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK || data_ret == 0)
		return status;
	/* Do not catch an error such as DBFILERR here: without the AIM region, no index works */
	status = aim_sentinel_exists(&exists);
	if (status != YDB_OK || exists)
		return status;
	/* If another process startup is already repairing, skip the repair (see comments on "ddl_lock_held") */
	status = take_rebuilding_lock(&locked);
	if (status != YDB_OK || !locked)
		return status;
	if (!lock_ddl()) {
		release_rebuilding_lock();
		return 1; /* An error was already issued */
	}
	/* This also takes the build lock of each table it lists, skipping busy ones */
	status = ydb_ci("_ydboctoListIndexRebuilds", &listed);
	YDB_ERROR_CHECK(status);
	if (status == YDB_OK && listed) {
		/* Rebuild with no DDL lock, so other processes keep running. That can take minutes on a large table. */
		if (release_ddl())
			status = rebuild_listed_indexes(&incomplete);
		else
			status = 1; /* An error was already issued */
		/* Start new index generations even after an error, as some cross references may have been rebuilt. That needs
		 * no DDL lock.
		 * After an error, or an index that could be neither rebuilt nor dropped ("incomplete"), this leaves the AIM
		 * region sentinel unset, so the next start reruns the repair. That rerun skips
		 * the cross references already complete. This also releases the tables' build locks.
		 */
		finish_status = ydb_ci("_ydboctoFinishIndexRebuilds", (ydb_int_t)((status != YDB_OK) || incomplete));
		YDB_ERROR_CHECK(finish_status);
		if (status == YDB_OK)
			status = finish_status;
	}
	/* Release any build locks left, e.g. after an error */
	lock_status = unlock_tables_for_repair();
	if (status == YDB_OK)
		status = lock_status;
	if (ddl_lock_held && !release_ddl() && status == YDB_OK)
		status = 1; /* An error was already issued */
	lock_status = release_rebuilding_lock();
	if (status == YDB_OK)
		status = lock_status;
	return status;
}

/* Give one index made by CREATE INDEX the cross reference keys of this Octo, for an index-format upgrade
 *
 * The key of the cross reference of an index expression is the name of the routine that computes the expression, and
 * that name is a hash of the text that Octo prints for the expression (see "generate_index_column_expression_routine()").
 * So an Octo that prints an expression differently has another key for it. A query finds an index by that text, so it
 * would never read an index that keeps the key and the text of the older Octo, though "\d" would list it.
 *
 * This re-parses the stored CREATE INDEX of index "index_name" on "table_name". For each expression whose key is not
 * the stored one, it writes the routine of this Octo, stores the new key and text in the index record (see
 * "rekeyIndexColumn^%ydboctoIndex"), and deletes the routine of the old key unless another index still has that key.
 * The caller already discarded the cross reference of the old key, and "repair_index_xrefs()" builds that of the new one.
 * An index whose keys are those of this Octo is left as it is, so this can run again after a process that stopped midway.
 * "cache_key" is unused: it is there to match "reparse_fn_t".
 *
 * Returns 0 on success or 1 on failure (an ERROR will already have been issued).
 */
static int rekey_index_columns(char *table_name, char *cache_key, char *index_name, IndexDefinition *index_defn,
			       ParseContext *parse_context) {
	SqlCreateIndexStatement *create_index;
	SqlColumnList		*start_cl, *cur_cl;
	SqlTable		*table;
	SqlColumn		*column;
	IndexDefinition		 other_index_defn;
	ydb_string_t		 ci_index, ci_cache_key, ci_text;
	char			 body_hash[INDEX_XFORM_BODY_HASH_LEN + 1], other_index_name[OCTO_MAX_IDENT + 1];
	char			*routine_name, *routine_text, *display_text, *old_cache_key;
	boolean_t		 is_expression, found;
	int			 col, status;

	UNUSED(cache_key);

	if (!find_index(index_name, index_defn))
		return 0; /* An automatic index. Its key is the name of its column, which no Octo upgrade changes. */

	if (reparse_create_index(table_name, index_name, parse_context, &create_index, &table))
		return 1;

	ci_index.address = index_name;
	ci_index.length = strlen(index_name);
	status = 0;

	/* The record was stored from this same text, so its list elements match the record's columns, in order */
	UNPACK_SQL_STATEMENT(start_cl, create_index->columns, column_list);
	cur_cl = start_cl;
	col = 0;
	do {
		assert(col < index_defn->num_columns);
		if (qualify_create_index_expression(cur_cl->value, table, &column)) {
			status = 1;
			break;
		}

		is_expression = ((value_STATEMENT != cur_cl->value->type) || (COLUMN_REFERENCE != cur_cl->value->v.value->type));
		old_cache_key = index_defn->cache_keys[col];
		if (is_expression) {
			if (generate_index_column_expression_routine(table, column, cur_cl->value, &routine_name, &routine_text,
								     body_hash)) {
				status = 1;
				break;
			}
		}

		if (is_expression && (0 != strcmp(routine_name, old_cache_key))) {
			display_text = get_index_expression_display_text(cur_cl->value, column);
			if (NULL == display_text) {
				status = 1; /* The text could not be built. The error is already issued. */
			} else if (OCTO_MAX_INDEX_COLUMN_TEXT < strlen(display_text)) {
				ERROR(ERR_INDEX_EXPRESSION_TOO_LONG, (int)strlen(display_text), OCTO_MAX_INDEX_COLUMN_TEXT);
				status = 1;
			} else {
				/* Write the routine before the record names it, so that the record never names a routine that
				 * does not exist.
				 */
				status = write_index_column_expression_routine(table, routine_name, routine_text, body_hash);
			}

			if (0 == status) {
				ci_cache_key.address = routine_name;
				ci_cache_key.length = strlen(routine_name);
				ci_text.address = display_text;
				ci_text.length = strlen(display_text);
				status
				    = ydb_ci("_ydboctoRekeyIndexColumn", &ci_index, (ydb_int_t)(col + 1), &ci_cache_key, &ci_text);
				YDB_ERROR_CHECK(status);
			}

			if (0 == status) {
				/* Two indexes on one expression share its routine. Delete the routine of the old key only once
				 * no index record has that key any more.
				 */
				other_index_name[0] = '\0'; /* Start the walk at the first index of the table */
				status = find_index_using_cache_key(table_name, old_cache_key, other_index_name, &other_index_defn,
								    &found);
				if ((YDB_OK == status) && !found)
					status = discard_routine(table_name, old_cache_key);
			}
		}
		if (is_expression)
			free(routine_text);
		if (0 != status)
			break;

		col++;
		cur_cl = cur_cl->next;
	} while ((cur_cl != start_cl) && (col < index_defn->num_columns));

	return (0 != status);
}

/* Give every index made by CREATE INDEX the cross reference keys of this Octo, for an index-format upgrade
 *
 * Runs "rekey_index_columns()" for each index record, ^%ydboctoocto("tableindexdependency",table_name,index_name).
 * An index that cannot be given its keys is dropped, with WARN_INDEX_NOT_REBUILT and the statement to create it again,
 * as a process start drops an index that it cannot rebuild. Else the new format would be stored, and the index would
 * keep the keys of the older Octo, which no query of this Octo reads. One bad index must not stop Octo from starting.
 * The caller holds the DDL lock.
 *
 * Returns YDB_OK on success, or the status of the YottaDB call that failed (already reported).
 */
static int rekey_indexes(void) {
	ydb_buffer_t octo_global, subs[3];
	char	     table_name[OCTO_MAX_IDENT + 1], index_name[OCTO_MAX_IDENT + 1];
	int	     status;

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_TABLEINDEXDEPENDENCY, &subs[0]);
	subs[1].buf_addr = table_name;
	subs[1].len_alloc = OCTO_MAX_IDENT; /* reserve 1 byte for null terminator */
	subs[1].len_used = 0;
	subs[2].buf_addr = index_name;
	subs[2].len_alloc = OCTO_MAX_IDENT; /* reserve 1 byte for null terminator */

	for (;;) {
		status = ydb_subscript_next_s(&octo_global, 2, &subs[0], &subs[1]);
		if (YDB_ERR_NODEEND == status)
			return YDB_OK; /* Every table is done */
		YDB_ERROR_CHECK(status);
		if (YDB_OK != status)
			return status;
		table_name[subs[1].len_used] = '\0';
		subs[2].len_used = 0;

		for (;;) {
			status = ydb_subscript_next_s(&octo_global, 3, &subs[0], &subs[2]);
			if (YDB_ERR_NODEEND == status)
				break; /* No more indexes on this table */
			YDB_ERROR_CHECK(status);
			if (YDB_OK != status)
				return status;
			index_name[subs[2].len_used] = '\0';

			if (run_with_parse_state(rekey_index_columns, table_name, NULL, index_name)) {
				/* The index cannot be given its keys, so drop it. A failed drop gets WARN_INDEX_NOT_DROPPED. */
				drop_index_not_rebuilt(table_name, index_name);
			}
		}
	}
}

/* Test if the index format that the database stores is that of this Octo
 *
 * Sets "*is_current" to TRUE if ^%ydboctoocto(OCTOLIT_INDEXFMT) is FMT_INDEX_DEFINITION, else to FALSE. A database with
 * no such node is not current.
 * Returns YDB_OK on success and a YDB_ERR_* status code if the node cannot be read (already reported).
 */
static int index_format_is_current(boolean_t *is_current) {
	ydb_buffer_t octo_global, format_subs, format;
	char	     format_buff[INT32_TO_STRING_MAX];
	int	     status;

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEXFMT, &format_subs);
	format.buf_addr = format_buff;
	format.len_alloc = sizeof(format_buff) - 1; /* reserve 1 byte for null terminator */
	*is_current = FALSE;

	status = ydb_get_s(&octo_global, 1, &format_subs, &format);
	if (YDB_ERR_GVUNDEF == status)
		return YDB_OK; /* No format is stored, which is not a failure: an Octo from before index formats made it */

	YDB_ERROR_CHECK(status);
	if (YDB_OK != status)
		return status; /* The format cannot be read. The error was issued just above. */

	format.buf_addr[format.len_used] = '\0';
	*is_current = (FMT_INDEX_DEFINITION == atoi(format.buf_addr));

	return YDB_OK;
}

/* Discards every cross reference if this Octo builds them differently from the Octo that built those of this database.
 *
 * That is the case if ^%ydboctoocto(OCTOLIT_INDEXFMT) is not FMT_INDEX_DEFINITION (see its comment in "octo.h" for when
 * it is bumped). A database with no such node counts too: it may hold cross references from before the node existed.
 * Almost every process start finds the stored format current, so it is read here with no lock. If it is not current,
 * "upgradeIndexFormat^%ydboctoDiscard" discards them under the DDL lock (see there for what it does, and why). The
 * format is read again under that lock, in case a concurrent process start did the upgrade meanwhile.
 * "rekey_indexes()" then gives each index the cross reference keys of this Octo, and only then is the format stored.
 * So a process that stops before that leaves the upgrade for the next start, which does what is left.
 * WARN_INDEX_FORMAT_UPGRADE comes before the discard if there is a cross reference to discard, as removing the cross
 * references of a large database and rebuilding them can take a while, and other process starts wait for the DDL lock
 * during the discard.
 * "repair_index_xrefs()" then builds the cross references of every index again, in this same process.
 * If the database file of the AIM region cannot be opened, the upgrade is not done, and that is not a failure.
 *
 * Returns YDB_OK on success and a non-zero (YDB_ERR_* status code or 1) on errors (already reported).
 */
static int upgrade_index_format_if_needed(void) {
	ydb_buffer_t octo_global, locksub, aim_gen_global, aim_cache_global, format_subs, format;
	char	     format_buff[INT32_TO_STRING_MAX];
	unsigned int data_ret;
	boolean_t    is_current;
	int	     status, lock_status;

	status = index_format_is_current(&is_current);
	if ((YDB_OK != status) || is_current) {
		/* Either the format cannot be read, and the error was issued, or the cross references of this database
		 * are in the format of this Octo, and there is nothing to do.
		 */
		return status;
	}

	/* The upgrade discards the cross references, which are in the AIM region. So see first if that region can be
	 * opened, by a read of ^%ydbAIMOctoGen. If its database file cannot be opened (DBFILERR), e.g. it is not there,
	 * this process has nothing that it can discard. That is not an error here: a database with no index runs without
	 * the AIM region, and for one with indexes "repair_index_xrefs()" issues the error.
	 * The stored format stays as it is, so the first start that can open the region does the upgrade: a database
	 * file that is put back may hold cross references that the older Octo built.
	 */
	YDB_LITERAL_TO_BUFFER(OCTOLIT_AIM_OCTO_GEN, &aim_gen_global);
	status = ydb_data_s(&aim_gen_global, 0, NULL, &data_ret);
	if (YDB_ERR_DBFILERR == status)
		return YDB_OK; /* The AIM region cannot be opened, so the upgrade is left for a later start (see above) */
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status)
		return status; /* The AIM region cannot be read. The error was issued just above. */

	/* Get exclusive lock (same as the one used in "run_query.c" to modify DDL). Wait for every index build, as the
	 * upgrade discards every cross reference, a cross reference being built too. The error was issued on a failure.
	 */
	if (lock_ddl_after_builds_of(ALL_TABLES) != YDB_OK)
		return 1;

	/* A concurrent process start may have done the upgrade while this one waited for the lock. If not, say why this
	 * start may take a while, but only if there is a cross reference to discard.
	 */
	status = index_format_is_current(&is_current);
	if ((YDB_OK == status) && !is_current) {
		YDB_LITERAL_TO_BUFFER(OCTOLIT_AIM_OCTO_CACHE, &aim_cache_global);
		status = ydb_data_s(&aim_cache_global, 0, NULL, &data_ret);
		YDB_ERROR_CHECK(status);
		if ((YDB_OK == status) && (0 != data_ret)) {
			WARNING(WARN_INDEX_FORMAT_UPGRADE, "");
			index_format_upgrade_warned = TRUE;
		}
		if (YDB_OK == status) {
			status = ydb_ci("_ydboctoUpgradeIndexFormat", (ydb_int_t)FMT_INDEX_DEFINITION);
			YDB_ERROR_CHECK(status);
		}
		if (YDB_OK == status)
			status = rekey_indexes();
	}

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	if ((YDB_OK == status) && !is_current) {
		/* Every cross reference is discarded and every index has its keys, so the upgrade is done: store the format */
		YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEXFMT, &format_subs);
		format.buf_addr = format_buff;
		format.len_alloc = sizeof(format_buff);
		format.len_used = snprintf(format_buff, sizeof(format_buff), "%d", FMT_INDEX_DEFINITION);
		status = ydb_set_s(&octo_global, 1, &format_subs, &format);
		YDB_ERROR_CHECK(status);
	}

	YDB_LITERAL_TO_BUFFER(OCTOLIT_DDL, &locksub);
	lock_status = ydb_lock_decr_s(&octo_global, 1, &locksub);
	YDB_ERROR_CHECK(lock_status);
	if (YDB_OK == status)
		status = lock_status;
	return status;
}

/* Checks the indexes at process start, so queries can read them and writes to their tables keep working.
 *
 * First discards every cross reference if the index format changed (see "upgrade_index_format_if_needed()"). That is
 * done before the routines are checked: a routine that the check regenerates has its cross reference built again,
 * which would then be discarded.
 *
 * Then checks the transform routines of all expression indexes.
 * After a plan-format upgrade (^%ydboctoocto(OCTOLIT_INDEXXFORMCHECK) is set), regenerates every stale routine.
 * It also restores the stored display text of every expression index, in case it was changed outside Octo. A change in
 * how Octo prints an expression needs an FMT_INDEX_DEFINITION bump instead (see "rekey_indexes()").
 * Otherwise only recreates routines whose ".m" file is missing, which is cheap enough for every start.
 * A routine that cannot be regenerated only gets a warning, so one bad index does not stop Octo from starting.
 *
 * Then rebuilds the cross references of all indexes if the AIM region was recreated or the index format changed (see
 * "repair_index_xrefs()"). An index that cannot be rebuilt also only gets a warning.
 *
 * Must run after "auto_upgrade_binary_definition_if_needed()", since it reads the upgraded table definitions.
 * Returns YDB_OK on success and a non-zero (YDB_ERR_* status code or 1) on errors.
 */
int check_index_definitions(void) {
	ydb_buffer_t octo_global, check_subs;
	unsigned int data_ret;
	int	     status;

	status = upgrade_index_format_if_needed();
	if (status != YDB_OK)
		return status;

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEXXFORMCHECK, &check_subs);
	status = ydb_data_s(&octo_global, 1, &check_subs, &data_ret);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return status;
	if (data_ret)
		status = regenerate_index_expression_routines();
	else
		status = repair_missing_index_expression_routines();
	if (status != YDB_OK)
		return status;
	return repair_index_xrefs();
}
