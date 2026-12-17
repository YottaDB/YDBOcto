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
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "octo.h"
#include "octo_types.h"

/* Looks up "index_name" in the catalog `^%ydboctoschema(index_name)` using a series of plain "ydb_get_s()" calls.
 *
 * If "index_defn_out" is NULL, only checks existence.
 * Otherwise also fills it in with the index's table and (one or more) columns: catalog subscript
 * "columns" holds the column count, and "columns",n (for n = 1..num_columns) holds the nth column's
 * name, in CREATE INDEX's original order.
 *
 * Returns TRUE if "index_name" is an index record, FALSE otherwise (including if it does not exist
 * at all, or if it exists but is a table/view instead). Sets "*is_auto" to TRUE if it is an automatic index,
 * which a query made for a cross reference, and FALSE otherwise.
 * If "autoindex_ok" is FALSE, returns FALSE for an automatic index, without reading its definition.
 */
static boolean_t find_index_record(const char *index_name, IndexDefinition *index_defn_out, boolean_t *is_auto,
				   boolean_t autoindex_ok) {
	ydb_buffer_t schema_global, subs[3];
	ydb_buffer_t type_buff;
	char	     type_buff_str[OCTO_MAX_IDENT + 1];
	ydb_buffer_t detail_buff;
	int	     status;

	*is_auto = FALSE;
	YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);
	YDB_STRING_TO_BUFFER((char *)index_name, &subs[0]);
	OCTO_SET_NULL_TERMINATED_BUFFER(type_buff, type_buff_str);
	status = ydb_get_s(&schema_global, 1, &subs[0], &type_buff);
	switch (status) {
	case YDB_OK:
		break;
	case YDB_ERR_GVUNDEF:
	case YDB_ERR_LVUNDEF:
		return FALSE;
	default:
		YDB_ERROR_CHECK(status);
		return FALSE;
	}
	/* Check whether type_buff is "INDEX" or "AUTOINDEX" */
	type_buff.buf_addr[type_buff.len_used] = '\0';
	*is_auto = strcmp(type_buff.buf_addr, OCTOLIT_AUTOINDEX) == 0;
	if (*is_auto) {
		/* Queries comparing an expression walk every index of a table, so skip reading an automatic one */
		if (!autoindex_ok)
			return FALSE;
	} else if (strcmp(type_buff.buf_addr, OCTOLIT_INDEX) != 0)
		/* "index_name" is a table or view, not an index */
		return FALSE;
	if (index_defn_out == NULL)
		return TRUE;

	YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEX_TABLE_NAME, &subs[1]);
	OCTO_SET_NULL_TERMINATED_BUFFER(detail_buff, index_defn_out->table_name);
	status = ydb_get_s(&schema_global, 2, &subs[0], &detail_buff);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return FALSE;
	index_defn_out->table_name[detail_buff.len_used] = '\0';

	/* ^%ydboctoschema(index_name,"columns") = column count */
	ydb_buffer_t count_buff;
	char	     count_buff_str[INT32_TO_STRING_MAX + 1];

	YDB_LITERAL_TO_BUFFER(OCTOLIT_COLUMNS, &subs[1]);
	OCTO_SET_NULL_TERMINATED_BUFFER(count_buff, count_buff_str);
	status = ydb_get_s(&schema_global, 2, &subs[0], &count_buff);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return FALSE;
	count_buff.buf_addr[count_buff.len_used] = '\0';
	index_defn_out->num_columns = (int)strtol(count_buff_str, NULL, 10);
	assert(index_defn_out->num_columns > 0 && index_defn_out->num_columns <= OCTO_MAX_INDEX_COLUMNS);

	/* ^%ydboctoschema(index_name,"columns",n) = column display text, for n = 1..num_columns */
	for (int col = 0; col < index_defn_out->num_columns; col++) {
		ydb_buffer_t col_num_buff;
		char	     col_num_buff_str[INT32_TO_STRING_MAX + 1];

		col_num_buff.buf_addr = col_num_buff_str;
		col_num_buff.len_alloc = sizeof(col_num_buff_str);
		col_num_buff.len_used = snprintf(col_num_buff_str, sizeof(col_num_buff_str), "%d", col + 1);
		subs[2] = col_num_buff;
		detail_buff.buf_addr = index_defn_out->column_names[col];
		detail_buff.len_alloc = sizeof(index_defn_out->column_names[col]) - 1;
		status = ydb_get_s(&schema_global, 3, &subs[0], &detail_buff);
		YDB_ERROR_CHECK(status);
		if (status != YDB_OK)
			return FALSE;
		index_defn_out->column_names[col][detail_buff.len_used] = '\0';
	}

	/* ^%ydboctoschema(index_name,"cachekeys",n) = AIM bookkeeping key, for n = 1..num_columns -- see comments on
	 * "IndexDefinition.cache_keys" (octo.h).
	 */
	YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEX_CACHEKEYS, &subs[1]);
	for (int col = 0; col < index_defn_out->num_columns; col++) {
		ydb_buffer_t col_num_buff;
		char	     col_num_buff_str[INT32_TO_STRING_MAX + 1];

		col_num_buff.buf_addr = col_num_buff_str;
		col_num_buff.len_alloc = sizeof(col_num_buff_str);
		col_num_buff.len_used = snprintf(col_num_buff_str, sizeof(col_num_buff_str), "%d", col + 1);
		subs[2] = col_num_buff;
		OCTO_SET_NULL_TERMINATED_BUFFER(detail_buff, index_defn_out->cache_keys[col]);
		status = ydb_get_s(&schema_global, 3, &subs[0], &detail_buff);
		YDB_ERROR_CHECK(status);
		if (status != YDB_OK)
			return FALSE;
		index_defn_out->cache_keys[col][detail_buff.len_used] = '\0';
	}
	return TRUE;
}

/* Returns TRUE if "index_name" is an index record, of either kind. See "find_index_record()" for the parameters. */
boolean_t find_index_or_autoindex(const char *index_name, IndexDefinition *index_defn_out, boolean_t *is_auto) {
	return find_index_record(index_name, index_defn_out, is_auto, TRUE);
}

/* Test if "index_name" is an index made by CREATE INDEX
 *
 * Returns TRUE if "index_name" was created by CREATE INDEX, FALSE otherwise (including if it does not exist at all, or
 * if it is an automatic index or a table/view instead). See "find_index_record()" for "index_defn_out".
 */
boolean_t find_index(const char *index_name, IndexDefinition *index_defn_out) {
	boolean_t is_auto;

	return find_index_record(index_name, index_defn_out, &is_auto, FALSE);
}
