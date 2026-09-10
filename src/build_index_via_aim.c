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
 * element it names the routine "build_index_column_expression_routine()" already generated for it -- see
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
