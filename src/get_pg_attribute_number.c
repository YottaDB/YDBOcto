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

/* Return the 1-based column number (attnum) of a column
 *
 * Maps an Octo column pointer "column" to a 1-based column number by scanning "table->columns" for a match.
 * PostgreSQL calls this number "attnum". pg_index.indkey uses it to name an index's columns.
 * It counts every entry of "table->columns", including table-level constraints, so it can differ from
 * "column->column_number". Keep it in step with how "store_table_or_view_in_pg_class()" numbers pg_attribute rows.
 * Returns 0 if "column" is not in "table->columns", rather than looping forever round the circular list.
 */
int get_pg_attribute_number(SqlTable *table, SqlColumn *column) {
	SqlColumn *start_column, *cur_column;
	int	   pg_attribute_number;

	UNPACK_SQL_STATEMENT(start_column, table->columns, column);
	cur_column = start_column;
	pg_attribute_number = 1;
	while (cur_column != column) {
		cur_column = cur_column->next;
		pg_attribute_number++;
		if (cur_column == start_column) {
			assert(FALSE);
			return 0;
		}
	}
	return pg_attribute_number;
}
