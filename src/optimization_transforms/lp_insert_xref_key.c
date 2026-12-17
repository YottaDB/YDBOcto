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

#include <stdio.h>
#include <stdlib.h>
#include <assert.h>
#include <string.h>
#include <errno.h>
#include <limits.h>
#include <signal.h>

#include "octo.h"
#include "octo_types.h"
#include "logical_plan.h"
#include "template_helpers.h"

/* Returns whether a table has a cross reference (i.e. "^%ydbAIMOctoCache(table_name,column_name,"completed?")" is 1).
 *
 * A CREATE INDEX marks its cross references complete with no DDL lock, so it can do that while a plan is generated. The
 * plan then reads the table some other way, under a name that hashes the index generation from before (see
 * "hash_canonical_query()"). Marking the cross references complete starts a new one, so the next query gets a new plan.
 */
boolean_t aim_xref_already_built(const char *table_name, const char *column_name) {
	ydb_buffer_t aim_cache_global, subs[3], value_buff;
	char	     value_buff_str[1];

	YDB_STRING_TO_BUFFER(OCTOLIT_AIM_OCTO_CACHE, &aim_cache_global);
	YDB_STRING_TO_BUFFER((char *)table_name, &subs[0]);
	YDB_STRING_TO_BUFFER((char *)column_name, &subs[1]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_AIM_SUB_COMPLETED, &subs[2]);
	OCTO_SET_BUFFER(value_buff, value_buff_str);
	int status = ydb_get_s(&aim_cache_global, 3, &subs[0], &value_buff);
	/* GVUNDEF/LVUNDEF means no cross reference -- the expected case for most columns */
	return status == YDB_OK && value_buff.len_used == 1 && value_buff_str[0] == '1';
}

/* Note that a plan scans a table because a cross reference is incomplete
 *
 * Note that a plan is about to scan a table because a cross reference of it is incomplete, and return whether that cross
 * reference is complete by now.
 *
 * The cross reference is being built by another process, or "autoindex" is off in this one. Sets
 * ^%ydboctoocto("indexgen",table_name,"scanned"). An automatic build that completes a cross reference of the table starts
 * a new index generation only if that node exists (see "newIndexGenIfScanned^%ydboctoDiscard"). So the next query gets a
 * new plan, which reads the cross reference. Without the node, the build does not, as no plan gains by it.
 * The node is set before "completed?" is read again. So either the build's transaction sees the node, or this sees the
 * cross reference complete, and the caller uses it.
 */
boolean_t note_scan_of_incomplete_xref(const char *table_name, const char *cache_key) {
	ydb_buffer_t octo_global, subs[3];
	int	     status;

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEXGEN, &subs[0]);
	YDB_STRING_TO_BUFFER((char *)table_name, &subs[1]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_SCANNED, &subs[2]);
	status = ydb_set_s(&octo_global, 3, &subs[0], NULL);
	YDB_ERROR_CHECK(status);
	return aim_xref_already_built(table_name, cache_key);
}

/* Test if another process is building an index of a table
 *
 * Returns TRUE if another process holds the build lock ^%ydboctoocto("indexbuild",table_name), as it builds an index of
 * the table (see "_ydboctoLock.m"). This process's own locks never conflict, so its own build lock counts as free.
 * Probes the lock only if the build's marker exists, and names a live process. A builder that died leaves its marker
 * behind, so a marker whose process is gone counts as none too. That spares the probe in the usual case. And two
 * processes that plan at once rarely probe together, which would make each see the other's probe as a build.
 * This may miss an automatic index build that is just starting. The plan then waits for that build when it runs.
 */
boolean_t index_build_in_progress(const char *table_name) {
	ydb_buffer_t octo_global, subs[2], marker_buff;
	char	     marker[OCTO_MAX_IDENT + INT64_TO_STRING_MAX + 16], *pid_start, *pid_end;
	long	     pid;
	int	     status;

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEXBUILD, &subs[0]);
	YDB_STRING_TO_BUFFER((char *)table_name, &subs[1]);
	/* Read the marker "index <pid> <index name>", "repair <pid>" or "autoindex <pid> <column>" (see "_ydboctoLock.m") */
	OCTO_SET_NULL_TERMINATED_BUFFER(marker_buff, marker);
	status = ydb_get_s(&octo_global, 2, &subs[0], &marker_buff);
	if (status == YDB_ERR_GVUNDEF)
		return FALSE;
	if (status == YDB_OK) {
		marker[marker_buff.len_used] = '\0';
		/* As in markerLive^%ydboctoLock, a marker whose second piece is not a pid counts as none */
		pid_start = strchr(marker, ' ');
		if (pid_start == NULL || pid_start[1] < '0' || pid_start[1] > '9')
			return FALSE;
		errno = 0;
		pid = strtol(pid_start + 1, &pid_end, 10);
		if ((*pid_end != ' ' && *pid_end != '\0') || errno == ERANGE || pid <= 0 || pid > INT_MAX)
			return FALSE;
		if (kill((pid_t)pid, 0) != 0 && errno == ESRCH)
			return FALSE;
	} else if (status != YDB_ERR_INVSTRLEN) {
		YDB_ERROR_CHECK(status);
		return FALSE;
	}
	/* A marker too long to read gives no pid to check, so it is probed like a live one */
	status = ydb_lock_incr_s(0, &octo_global, 2, &subs[0]);
	if (status == YDB_LOCK_TIMEOUT)
		return TRUE;
	YDB_ERROR_CHECK(status);
	if (status == YDB_OK) {
		status = ydb_lock_decr_s(&octo_global, 2, &subs[0]);
		YDB_ERROR_CHECK(status);
	}
	return FALSE;
}

/* Replaces the keys of the table "table_alias" in the LP_KEYS list of "plan" with a cross reference key on the non-key
 * column "column_alias" followed by the table's primary key columns (which are then advanced from the cross reference).
 * For a primary key column (YDBOcto#660) the cross reference key takes that column's place, and the other primary key
 * columns follow it (see "get_key_column_xref_advance_keys()").
 * It also replaces the table in the LP_TABLE_JOIN list with the plan that builds the cross reference
 * (see "lp_generate_xref_keys()").
 *
 * Returns the new cross reference key (of type LP_KEY_ADVANCE), or NULL if the column cannot be cross referenced, in
 * which case "plan" is left untouched. With "autoindex" off, a column is cross referenced only if its AIM cross reference
 * is already built (e.g. by CREATE INDEX). The cross reference's own plan records an automatic index when it builds it
 * (see "tmpl_physical_plan.ctemplate"), so that "\d" and ROcto's pg_catalog list it.
 *
 * Callers are "lp_optimize_where_multi_equals_ands_helper()" (a WHERE/ON condition on the column, which then fixes the
 * returned key) and "lp_optimize_order_by()" (an ORDER BY on the column, which walks the returned key, YDBOcto#1160).
 *
 * If "index_expression_match" is non-NULL, the key is instead on the cross reference of an expression index on the column.
 * "match_index_expressions()" already checked that this cross reference is built, so no check is done here.
 */
SqlKey *lp_insert_xref_key(LogicalPlan *plan, SqlTable *table, SqlColumnAlias *column_alias, SqlTableAlias *table_alias,
			   SqlIndexExpressionMatch *index_expression_match) {
	LogicalPlan *first_key, *before_first_key, *last_key, *before_last_key, *xref_keys, *generated_xref_keys, *t;
	SqlColumn   *column;
	SqlKey	    *key;
	SqlValue    *table_name, *column_name;
	char	    *routine;
	boolean_t    built;

	UNPACK_SQL_STATEMENT(column, column_alias->column, column);
	UNPACK_SQL_STATEMENT(table_name, table->tableName, value);
	UNPACK_SQL_STATEMENT(column_name, column->columnName, value);
	routine = (index_expression_match != NULL) ? index_expression_match->routine : NULL;
	built = aim_xref_already_built(table_name->v.reference, routine != NULL ? routine : column_name->v.reference);
	/* While another process is building an index of the table, use a table scan rather than an unfinished cross reference,
	 * as PostgreSQL does. With "autoindex" on, this plan would otherwise wait for the build lock, as long as the build
	 * runs, then use the cross reference (see "autoBuild^%ydboctoLock"). And a failed build would undo it mid-scan.
	 * A CREATE INDEX build marks no column complete until all are built (see "tmpl_physical_plan.ctemplate").
	 * Plans are cached, so this runs only at plan generation. Once a build completes its cross reference, it starts a new
	 * index generation of the table, so queries get a new plan, which uses it (see "newIndexGen^%ydboctoDiscard"). CREATE
	 * INDEX always does, and an automatic build only if a plan noted that it scans the table.
	 * With "autoindex" off, a plan uses a cross reference only if it is complete, and else scans the table too.
	 */
	if (!built && ((!config->autoindex && routine == NULL) || index_build_in_progress(table_name->v.reference))
	    && !note_scan_of_incomplete_xref(table_name->v.reference, routine != NULL ? routine : column_name->v.reference))
		return NULL;
	generated_xref_keys = lp_generate_xref_keys(plan, table, column_alias, table_alias, routine);
	if (NULL == generated_xref_keys) {
		/* The column cannot be cross referenced (e.g. an EXTRACT column, or a global mapping the cross reference
		 * cannot walk). "lp_generate_xref_keys()" has not touched the plan in that case.
		 */
		return NULL;
	}

	// Remove all keys for the table alias
	before_first_key = lp_get_criteria(plan);
	first_key = lp_get_keys(plan);
	do {
		GET_LP(t, first_key, 0, LP_KEY);
		if (t->v.lp_key.key->unique_id == table_alias->unique_id) {
			break;
		}
		/* Both callers know that the table has keys in LP_KEYS, so the end of LP_KEYS is never reached before them */
		assert(NULL != first_key->v.lp_default.operand[1]);
		before_first_key = first_key;
		GET_LP(first_key, first_key, 1, LP_KEYS);
	} while (TRUE);
	// Find the last key
	last_key = first_key;
	before_last_key = first_key;
	do {
		GET_LP(t, last_key, 0, LP_KEY);
		if (t->v.lp_key.key->unique_id != table_alias->unique_id) {
			break;
		}
		before_last_key = last_key;
		if (NULL == last_key->v.lp_default.operand[1]) {
			break;
		}
		GET_LP(last_key, last_key, 1, LP_KEYS);
	} while (TRUE);
	/* Insert the generated keys in place of the table's keys: the cross reference key of the column first (YDBOcto#660
	 * for a primary key column), then the keys advanced from it.
	 */
	key = generated_xref_keys->v.lp_default.operand[0]->v.lp_key.key;
	assert(key->is_cross_reference_key);
	assert(key->index_column_expression_routine == routine); /* Set by "lp_generate_xref_keys()" */
	if (routine != NULL)
		key->index_column_expression_is_string = index_expression_match->is_string;
	if (LP_CRITERIA == before_first_key->type) {
		before_first_key->v.lp_default.operand[0] = generated_xref_keys;
	} else {
		before_first_key->v.lp_default.operand[1] = generated_xref_keys;
	}
	/* Note: It is possible the primary key for the table comprises of multiple columns in which case
	 * we need to scan down the xref_keys list (through v.operand[1]) until we hit the end, i.e. we
	 * cannot assume there is only one column comprising the primary key. Hence the for loop below.
	 */
	for (xref_keys = generated_xref_keys; NULL != xref_keys->v.lp_default.operand[1];
	     xref_keys = xref_keys->v.lp_default.operand[1])
		;
	if (NULL != before_last_key->v.lp_default.operand[1]) {
		xref_keys->v.lp_default.operand[1] = before_last_key->v.lp_default.operand[1];
	}
	return key;
}
