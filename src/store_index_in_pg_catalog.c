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

#include "octo.h"
#include "octo_types.h"

#define INDEX_DEF_LVN "%ydboctoIndexDef"

/* Sets %ydboctoIndexDef(SUBSCRIPT,col_i+1)=value */
static int set_index_def_column(const char *subscript, int col_i, char *value) {
	ydb_buffer_t lvn, subs[2], value_buff;
	char	     col_num_str[INT32_TO_STRING_MAX + 1];
	int	     status;

	YDB_LITERAL_TO_BUFFER(INDEX_DEF_LVN, &lvn);
	YDB_STRING_TO_BUFFER((char *)subscript, &subs[0]);
	subs[1].buf_addr = col_num_str;
	subs[1].len_alloc = sizeof(col_num_str);
	subs[1].len_used = snprintf(col_num_str, sizeof(col_num_str), "%d", col_i + 1);
	YDB_STRING_TO_BUFFER(value, &value_buff);
	status = ydb_set_s(&lvn, 2, &subs[0], &value_buff);
	YDB_ERROR_CHECK(status);
	return status;
}

/* Stores the record of a CREATE INDEX object, including its pg_class and pg_index rows.
 * Wraps storeIndex^%ydboctoIndex which does the storing. See M code in "_ydboctoIndex.m".
 * This function supplies what only the C side knows: the "indkey" of pg_index, from each column's position.
 *
 * "columns" holds "num_columns" resolved columns, in index-column order.
 * Each one's "indkey" entry is its pg_attribute row number, from "get_pg_attribute_number()".
 * An expression's entry is 0, PostgreSQL's convention for "this is an expression, not a plain column".
 * "column_display_text" holds the text that "\d" and pg_get_indexdef() show for each column.
 * "cache_keys" holds the key of each column's cross reference in ^%ydbAIMOctoCache.
 * "text" holds the CREATE INDEX statement, "text_length" bytes long, stored in the same transaction as the record.
 *
 * Returns 0 on success, and 1 on failure (an error is already logged).
 */
int store_index_in_pg_catalog(const char *index_name, SqlTable *table, SqlColumn **columns, char **column_display_text,
			      char **cache_keys, boolean_t *is_expression, int num_columns, char *text, int text_length) {
	SqlValue    *table_name;
	ydb_buffer_t lvn;
	ydb_string_t ci_index, ci_table, ci_indkey, ci_text;
	char	     indkey[OCTO_MAX_INDEX_COLUMNS * INT32_TO_STRING_MAX + 1], *indkey_ptr;
	int	     pg_attribute_number, col_i, status;

	/* Clear any columns left behind by an earlier CREATE INDEX that failed before storeIndex^%ydboctoIndex killed them */
	YDB_LITERAL_TO_BUFFER(INDEX_DEF_LVN, &lvn);
	status = ydb_delete_s(&lvn, 0, NULL, YDB_DEL_TREE);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1;
	indkey_ptr = indkey;
	for (col_i = 0; col_i < num_columns; col_i++) {
		/* An expression's entry is 0: PostgreSQL's convention for "this is an expression, not a plain column" */
		pg_attribute_number = is_expression[col_i] ? 0 : get_pg_attribute_number(table, columns[col_i]);
		indkey_ptr += sprintf(indkey_ptr, "%s%d", (col_i == 0) ? "" : " ", pg_attribute_number);
		status = set_index_def_column(OCTOLIT_COLUMNS, col_i, column_display_text[col_i]);
		if (status != YDB_OK)
			return 1;
		status = set_index_def_column(OCTOLIT_INDEX_CACHEKEYS, col_i, cache_keys[col_i]);
		if (status != YDB_OK)
			return 1;
	}

	UNPACK_SQL_STATEMENT(table_name, table->tableName, value);
	ci_index.address = (char *)index_name;
	ci_index.length = strlen(index_name);
	ci_table.address = table_name->v.reference;
	ci_table.length = strlen(table_name->v.reference);
	ci_indkey.address = indkey;
	ci_indkey.length = indkey_ptr - indkey;
	ci_text.address = text;
	ci_text.length = text_length;
	/* Ignore a cancel meanwhile. The build is done, and a cancel would roll back the index record, yet CREATE INDEX would
	 * report success, with no index stored.
	 */
	ignore_query_cancel(TRUE);
	status = ydb_ci("_ydboctoStoreIndex", &ci_index, &ci_table, &ci_indkey, &ci_text);
	ignore_query_cancel(FALSE);
	YDB_ERROR_CHECK(status);
	return status != YDB_OK;
}
