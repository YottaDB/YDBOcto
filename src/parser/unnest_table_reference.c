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

#include "octo.h"
#include "octo_types.h"

/* Function invoked by the "UNNEST" alternative of the rule named "table_reference" in src/parser/select.y.
 *
 * Octo does not implement real SQL array types, so it cannot evaluate a genuine "unnest(array)" table
 * function (one output row per array element). Real psql's own "\d tablename" extended-statistics-objects
 * query is the only known caller ("FROM pg_catalog.unnest(stxkeys) s(attnum)"), and it is unconditionally
 * dead code in practice: it appears only inside a scalar subquery ("(SELECT pg_catalog.string_agg(...) FROM
 * pg_catalog.unnest(...) ...)") whose outer query is "FROM pg_catalog.pg_statistic_ext", a table Octo always
 * keeps empty (no CREATE STATISTICS support) -- so this subquery is never actually evaluated against a real
 * row. Rather than implement real per-element expansion, this mirrors this series' other fudges (the
 * array-indexing fudge in "numeric_primary", the "ANY (value)" fudge in "quantified_comparison_predicate"):
 * accept the syntax and fold to a fixed, harmless result: a single-column table holding one NULL row,
 * the same as a literal "(VALUES (NULL)) s(attnum)" would give.
 *
 * Only a single output column is supported (matching every known caller's own single-column alias list,
 * e.g. "s(attnum)"). If "correlation_specification" declares a different number of columns, the existing,
 * generic correlation-specification-count validation (deferred to qualify_query()) reports it as an
 * ordinary error, rather than this function trying to anticipate arbitrary column counts.
 */
SqlStatement *unnest_table_reference(SqlStatement *correlation_specification, int *plan_id) {
	SqlStatement *null_stmt, *row_value_stmt, *table_alias_stmt;
	SqlRowValue  *row_value;

	SQL_VALUE_STATEMENT(null_stmt, NUL_VALUE, "");
	SQL_STATEMENT(row_value_stmt, row_value_STATEMENT);
	MALLOC_STATEMENT(row_value_stmt, row_value, SqlRowValue);
	UNPACK_SQL_STATEMENT(row_value, row_value_stmt, row_value);
	row_value->value_list = create_sql_column_list(null_stmt, NULL, NULL);
	row_value->num_columns = 1;
	dqinit(row_value);
	table_alias_stmt = table_value_constructor(row_value_stmt, plan_id);

	/* The grammar rule for "pg_catalog.unnest()" requires the alias (see "src/parser/select.y"), so it is never NULL */
	assert(NULL != correlation_specification);
	return derived_table(table_alias_stmt, correlation_specification);
}
