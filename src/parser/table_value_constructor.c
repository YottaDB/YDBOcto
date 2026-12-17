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

/* Return the table_alias_STATEMENT of the table a "VALUES (...)" list defines
 *
 * "row_value_stmt" is the list of rows. The table's columns are named "column1", "column2" etc. by "table_reference()",
 * and its alias is empty. Used by the rule named "table_value_constructor" in src/parser.y, and by
 * "unnest_table_reference()", which builds a one-row VALUES table.
 */
SqlStatement *table_value_constructor(SqlStatement *row_value_stmt, int *plan_id) {
	SqlStatement  *join_stmt, *table_alias_stmt, *table_value_stmt;
	SqlJoin	      *join;
	SqlTableAlias *table_alias;
	SqlTableValue *table_value;

	SQL_STATEMENT(table_value_stmt, table_value_STATEMENT);
	MALLOC_STATEMENT(table_value_stmt, table_value, SqlTableValue);
	UNPACK_SQL_STATEMENT(table_value, table_value_stmt, table_value);
	table_value->row_value_stmt = row_value_stmt;

	/* table_reference() only returns NULL if its 2nd parameter is non-NULL, which it is not here */
	join_stmt = table_reference(table_value_stmt, NULL, plan_id, TRUE);
	assert(NULL != join_stmt);

	/* Reuse the table_alias_STATEMENT that was already allocated in "table_reference" */
	UNPACK_SQL_STATEMENT(join, join_stmt, join);
	table_alias_stmt = join->value;
	UNPACK_SQL_STATEMENT(table_alias, table_alias_stmt, table_alias);
	SQL_VALUE_STATEMENT(table_alias->alias, STRING_LITERAL, "");
	assert(NULL != table_alias->column_list);
	assert(NULL != table_alias->table);
	assert(table_alias->unique_id);
	return table_alias_stmt;
}
