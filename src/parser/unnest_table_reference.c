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
 * accept the syntax and fold to a fixed, harmless result -- here, a single-column table holding one NULL
 * row, built the same way a literal "(VALUES (NULL))" would be (see the "table_value_constructor" rule in
 * src/parser.y, which this deliberately mirrors).
 *
 * Only a single output column is supported (matching every known caller's own single-column alias list,
 * e.g. "s(attnum)"). If "correlation_specification" declares a different number of columns, the existing,
 * generic correlation-specification-count validation (deferred to qualify_query()) reports it as an
 * ordinary error, rather than this function trying to anticipate arbitrary column counts.
 */
SqlStatement *unnest_table_reference(SqlStatement *correlation_specification, int *plan_id) {
	SqlStatement  *table_value_stmt, *join_stmt, *table_alias_stmt, *null_stmt, *row_value_stmt, *column_list_stmt;
	SqlJoin	      *join;
	SqlTableAlias *table_alias;
	SqlTableValue *table_value;
	SqlRowValue   *row_value;
	SqlColumnList *column_list;

	SQL_VALUE_STATEMENT(null_stmt, NUL_VALUE, "");
	column_list_stmt = create_sql_column_list(null_stmt, NULL, NULL);

	SQL_STATEMENT(row_value_stmt, row_value_STATEMENT);
	MALLOC_STATEMENT(row_value_stmt, row_value, SqlRowValue);
	UNPACK_SQL_STATEMENT(row_value, row_value_stmt, row_value);
	row_value->value_list = column_list_stmt;
	row_value->num_columns = 1;
	dqinit(row_value);

	SQL_STATEMENT(table_value_stmt, table_value_STATEMENT);
	MALLOC_STATEMENT(table_value_stmt, table_value, SqlTableValue);
	UNPACK_SQL_STATEMENT(table_value, table_value_stmt, table_value);
	table_value->row_value_stmt = row_value_stmt;

	/* Same call "table_value_constructor" (src/parser.y) itself uses to turn a "VALUES (...)" list into a
	 * join_STATEMENT wrapping a table_alias_STATEMENT with auto-generated "column1"-style column names.
	 */
	join_stmt = table_reference(table_value_stmt, NULL, plan_id, TRUE);
	assert(join_stmt != NULL); /* table_reference() only returns NULL if its 2nd parameter is non-NULL; not the case here */
	UNPACK_SQL_STATEMENT(join, join_stmt, join);
	table_alias_stmt = join->value;
	UNPACK_SQL_STATEMENT(table_alias, table_alias_stmt, table_alias);

	/* Override the auto-generated "column1" alias with the real one the query supplied (e.g. "attnum")
	 * -- same as "derived_table()" (src/parser/derived_table.c) does for a parenthesized subquery.
	 * The grammar rule for "pg_catalog.unnest()" requires the alias (see "src/parser/select.y"), so it is never NULL.
	 */
	assert(NULL != correlation_specification);
	UNPACK_SQL_STATEMENT(column_list, correlation_specification, column_list);
	table_alias->alias = column_list->value;
	table_alias->correlation_specification = correlation_specification;

	return join_stmt;
}
