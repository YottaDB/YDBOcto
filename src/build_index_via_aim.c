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
 * Returns 0 on success, 1 on failure (an ERROR will already have been issued).
 */
int build_index_via_aim(SqlTable *table, SqlColumn *indexed_column, char *index_column_expression_routine) {
	char *routine_name;
	int   status;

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

	/* Emit the "_ydboctoX*.m" routine and reserve its AIM global's name (nmonly=1 per AIM docs).
	 * This is identical to what the lazy WHERE-clause-triggered path does in "emit_physical_plan.c".
	 */
	status = emit_and_reserve_xref_plan(xref_pplan, &routine_name);
	if (status)
		return 1;

	/* M call-in to xrefPlan(cursorId) to do the real AIM build now (nmonly=0) */
	ydb_string_t ci_routine_name;
	ci_routine_name.address = routine_name;
	ci_routine_name.length = strlen(routine_name);
	status = ydb_ci("_ydboctoxrefBuild", &ci_routine_name);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1;
	return 0;
}

/* Rebuilds the AIM data of an existing CREATE INDEX expression cross reference from scratch.
 * A plan-format upgrade calls this after it regenerated the transform routine "index_column_expression_routine"
 * (see "regenerate_index_expression_routines()"). The old routine computed the old AIM subscripts, so those are stale.
 *
 * Tears down the trigger and AIM data but keeps the routine, then builds them again with "build_index_via_aim()".
 * The teardown also clears the "index_count" reference count, so this restores it before the build.
 * Then, if the build fails, DISCARD ALL still sees the index as live and keeps its routine.
 *
 * Returns 0 on success, 1 on failure (also issue an ERROR unless "index_count" was missing).
 */
int rebuild_index_via_aim(SqlTable *table, SqlColumn *indexed_column, char *index_column_expression_routine) {
	ydb_buffer_t aim_cache_global, count_subs[3], count_buff;
	char	     count_buff_str[INT32_TO_STRING_MAX + 1];
	ydb_string_t ci_table, ci_column;
	SqlValue    *value;
	int	     status;

	UNPACK_SQL_STATEMENT(value, table->tableName, value);
	YDB_STRING_TO_BUFFER(OCTOLIT_AIM_OCTO_CACHE, &aim_cache_global);
	YDB_STRING_TO_BUFFER(value->v.reference, &count_subs[0]);
	YDB_STRING_TO_BUFFER(index_column_expression_routine, &count_subs[1]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEX_COUNT, &count_subs[2]);
	OCTO_SET_NULL_TERMINATED_BUFFER(count_buff, count_buff_str);
	status = ydb_get_s(&aim_cache_global, 3, &count_subs[0], &count_buff);
	/* A GVUNDEF from "ydb_get_s()" leaves $ZSTATUS unchanged. So YDB_ERROR_CHECK would report a stale, unrelated error.
	 * Skip YDB_ERROR_CHECK and just return failure. The caller issues a warning, naming the index anyway.
	 */
	if (status == YDB_ERR_GVUNDEF)
		return 1;
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1;

	ci_table.address = value->v.reference;
	ci_table.length = strlen(value->v.reference);
	ci_column.address = index_column_expression_routine;
	ci_column.length = strlen(index_column_expression_routine);
	status = ydb_ci("_ydboctoDiscardXREFColumnData", &ci_table, &ci_column);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1;

	status = ydb_set_s(&aim_cache_global, 3, &count_subs[0], &count_buff);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1;

	if (build_index_via_aim(table, indexed_column, index_column_expression_routine))
		return 1;
	return 0;
}
