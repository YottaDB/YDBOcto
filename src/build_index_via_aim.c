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

#include <string.h>
#include <assert.h>

#include "octo.h"
#include "octo_types.h"
#include "physical_plan.h"

/* Builds a persistent AIM cross reference for "indexed_column" of "table", eagerly, for use by CREATE INDEX.
 *
 * This reuses the exact same pipeline Octo's automatic (lazy) cross-reference optimization already uses --
 * "lp_generate_xref_plan()" (the same function "src/optimization_transforms/lp_generate_xref_keys.c" calls when
 * a query's WHERE clause qualifies for a cross reference), followed by the same generate/emit physical plan
 * steps "src/physical/emit_physical_plan.c" already performs for any cross reference. The only difference is
 * that CREATE INDEX forces the AIM build to happen immediately, via the generated routine's
 * "xrefPlan(cursorId)" entrypoint, instead of leaving it to whenever a matching query next executes.
 *
 * "index_column_expression_routine" is NULL for a plain-column CREATE INDEX list element. For an expression
 * element it names the routine "generate_index_column_expression_routine()" already generated for it -- see
 * comments on "SqlKey.index_column_expression_routine" (logical_plan.h) for how this doubles as the AIM
 * bookkeeping key that keeps two different expressions on the same underlying column from colliding.
 *
 * "in_global_reindexing" is TRUE if a process start builds the cross reference of an index record again. The caller
 * then names the index in INFO_INDEX_REBUILDING, and the messages about the cross reference and its routine are not
 * issued (see "PhysicalPlan.in_global_reindexing").
 *
 * CREATE INDEX runs the two halves separately, "prepare_index_xref()" and "run_index_xref_build()". It prepares every
 * column under the exclusive DDL lock, and then builds them all with no DDL lock (see comments in "run_query.c").
 *
 * Neither a CREATE INDEX build nor a rebuild at process start marks its cross reference complete, as
 * "%ydboctoForcedIndexBuild" is set while it runs (see "tmpl_physical_plan.ctemplate").
 * So the planner does not use the cross reference until the caller marks it complete afterwards.
 * CREATE INDEX does that for every column at once, as it stores the index ("storeIndex^%ydboctoIndex").
 * A startup rebuild's index is already stored, so it calls "mark_index_xref_complete()" instead.
 *
 * Returns 0 on success, 1 on failure (an ERROR will already have been issued).
 */
int build_index_via_aim(SqlTable *table, SqlColumn *indexed_column, char *index_column_expression_routine,
			boolean_t in_global_reindexing) {
	char *routine_name;

	if (prepare_index_xref(table, indexed_column, index_column_expression_routine, in_global_reindexing, &routine_name))
		return 1;
	return run_index_xref_build(routine_name);
}

/* First half of "build_index_via_aim()". Generates the cross reference's "_ydboctoX*.m" routine, and sets its AIM
 * metadata, including its ^%ydbAIMOctoCache entry, without building it. Sets "*routine_name" for "run_index_xref_build()".
 * Returns 0 on success, 1 on failure or cancel (an ERROR will already have been issued for a failure).
 */
int prepare_index_xref(SqlTable *table, SqlColumn *indexed_column, char *index_column_expression_routine,
		       boolean_t in_global_reindexing, char **routine_name) {
	int status;

	int	     unique_id = get_new_plan_unique_id();
	LogicalPlan *xref_lp = lp_generate_xref_plan(table, indexed_column, unique_id, index_column_expression_routine);
	if (xref_lp == NULL) {
		ERROR(ERR_PLAN_NOT_GENERATED, "cross reference logical");
		return 1;
	}

	/* For comments on this struct init, see emit_sql_statement.c emit_sql_statement() */
	PhysicalPlanOptions physical_options;
	memset(&physical_options, 0, sizeof(PhysicalPlanOptions));
	LogicalPlan  *_function = NULL, *_table = NULL, *_view = NULL;
	PhysicalPlan *xref_pplan = NULL;
	physical_options.last_plan = &xref_pplan;
	physical_options.function = &_function;
	physical_options.table = &_table;
	physical_options.view = &_view;
	xref_pplan = generate_physical_plan(xref_lp, &physical_options);
	if (xref_pplan == NULL) {
		ERROR(ERR_PLAN_NOT_GENERATED, "cross reference physical");
		return 1;
	}
	assert((xref_pplan->outputKey != NULL) && xref_pplan->outputKey->is_cross_reference_key);

	/* The messages about a cross reference and its routine are issued two calls below this one, in
	 * "emit_and_reserve_xref_plan()" and in "emit_physical_or_xref_plan()". Queries and CREATE INDEX go through
	 * both too, and there the messages are wanted. The plan is all that both functions are passed, so note down
	 * in the plan that they are not to issue them.
	 */
	xref_pplan->in_global_reindexing = in_global_reindexing;

	/* Emit the "_ydboctoX*.m" routine and reserve its AIM global's name (nmonly=1 per AIM docs).
	 * This is identical to what the lazy WHERE-clause-triggered path does in "emit_physical_plan.c".
	 */
	status = emit_and_reserve_xref_plan(xref_pplan, routine_name);
	if (status)
		return 1;
	return 0;
}

/* Build the cross reference of an index column
 *
 * Second half of "build_index_via_aim()". "prepare_index_xref()" generated the routine that builds it.
 * Returns 0 on success, 1 on failure (an ERROR will already have been issued).
 */
int run_index_xref_build(char *routine_name) {
	int status;

	/* M call-in to xrefPlan(cursorId) to do the real AIM build now (nmonly=0) */
	ydb_string_t ci_routine_name;
	ci_routine_name.address = routine_name;
	ci_routine_name.length = strlen(routine_name);
	status = ydb_ci("_ydboctoxrefBuild", &ci_routine_name);
	YDB_ERROR_CHECK(status);
	/* "_ydboctoxrefBuild" set this for "run^%ydboctoCleanup" in case of a cancel. Delete it so cancel of a later query doesn't
	 * see it. */
	ydb_buffer_t forced_index_build;
	YDB_LITERAL_TO_BUFFER("%ydboctoForcedIndexBuild", &forced_index_build);
	ydb_delete_s(&forced_index_build, 0, NULL, YDB_DEL_NODE);
	if (status != YDB_OK)
		return 1;
	return 0;
}

/* Rebuild the AIM data of an expression index from scratch
 *
 * A plan-format upgrade calls this after it regenerated the transform routine "index_column_expression_routine"
 * (see "regenerate_index_expression_routines()"). The old routine computed the old AIM subscripts, so those are stale.
 *
 * Tears down the trigger and AIM data but keeps the routine, then builds them again with "build_index_via_aim()".
 * The caller issues INFO_INDEX_REBUILDING, which names the index, before it calls this.
 * If the build fails, the index's record remains. So the next plan-format upgrade still sees the index as live and
 * keeps its routine.
 *
 * Returns 0 on success, 1 on failure (an ERROR will already have been issued).
 */
int rebuild_index_via_aim(SqlTable *table, SqlColumn *indexed_column, char *index_column_expression_routine) {
	ydb_string_t ci_table, ci_column;
	SqlValue    *value;
	int	     status;

	UNPACK_SQL_STATEMENT(value, table->tableName, value);
	ci_table.address = value->v.reference;
	ci_table.length = strlen(value->v.reference);
	ci_column.address = index_column_expression_routine;
	ci_column.length = strlen(index_column_expression_routine);
	status = ydb_ci("_ydboctoDiscardXREFColumnData", &ci_table, &ci_column);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1;

	/* TRUE: this is a process start that builds the cross reference of an index again. The caller named the index in
	 * INFO_INDEX_REBUILDING, so the messages about the cross reference and its routine are not issued.
	 */
	if (build_index_via_aim(table, indexed_column, index_column_expression_routine, TRUE))
		return 1;
	return mark_index_xref_complete(value->v.reference, index_column_expression_routine);
}

/* Set whether the cross reference of an index column is complete
 *
 * Sets ^%ydbAIMOctoCache(table_name,cache_key,"completed?") to "completed" ("1" or "0").
 * Returns 0 on success, 1 on failure (an ERROR will already have been issued).
 */
static int set_index_xref_completed(char *table_name, char *cache_key, char *completed) {
	ydb_buffer_t aim_cache_global, subs[3], completed_buff;
	int	     status;

	YDB_STRING_TO_BUFFER(OCTOLIT_AIM_OCTO_CACHE, &aim_cache_global);
	YDB_STRING_TO_BUFFER(table_name, &subs[0]);
	YDB_STRING_TO_BUFFER(cache_key, &subs[1]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_AIM_SUB_COMPLETED, &subs[2]);
	YDB_STRING_TO_BUFFER(completed, &completed_buff);
	status = ydb_set_s(&aim_cache_global, 3, &subs[0], &completed_buff);
	YDB_ERROR_CHECK(status);
	return status != YDB_OK;
}

/* Mark the cross reference of an index column complete
 *
 * Sets ^%ydbAIMOctoCache(table_name,cache_key,"completed?")=1, so the planner uses the cross reference.
 * A startup rebuild calls this after "build_index_via_aim()", which leaves that to its caller.
 * Returns 0 on success, 1 on failure (an ERROR will already have been issued).
 */
int mark_index_xref_complete(char *table_name, char *cache_key) { return set_index_xref_completed(table_name, cache_key, "1"); }

/* Mark the cross reference of an index column incomplete, and discard the plans of its table
 *
 * Sets ^%ydbAIMOctoCache(table_name,cache_key,"completed?")=0, so the planner no longer uses the cross reference.
 * The plans are discarded, as a plan made earlier would still read the cross reference.
 * A startup rebuild calls this before it releases the DDL lock and tears the cross reference down. That lock keeps
 * queries out meanwhile, so none still runs a discarded plan.
 * Returns 0 on success, 1 on failure (an ERROR will already have been issued).
 */
int mark_index_xref_incomplete(char *table_name, char *cache_key) {
	if (set_index_xref_completed(table_name, cache_key, "0")) {
		/* The node could not be set. The error is already issued. */
		return 1;
	}
	return discard_table_plans(table_name) != YDB_OK;
}

/* Discard the cached plans of a table
 *
 * Calls "discardTablePlans^%ydboctoDiscard". Index DDL and index repairs call this when the cross references that the
 * plans of the table may read or build change.
 * Returns YDB_OK, or the YDB_ERR_* status of the call (already reported).
 */
int discard_table_plans(char *table_name) {
	ydb_string_t ci_table;
	int	     status;

	ci_table.address = table_name;
	ci_table.length = strlen(table_name);
	status = ydb_ci("_ydboctoDiscardTablePlans", &ci_table);
	YDB_ERROR_CHECK(status);
	return status;
}
