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

/* Read the kind of the catalog record "name"
 *
 * Sets "*is_index" to TRUE if ^%ydboctoschema(name) is the record of an index, automatic or made by CREATE INDEX, and
 * "*is_auto" to TRUE if it is an automatic one. Both are FALSE if no record has that name, or if it is a table or view.
 * Reads one node, so it is cheap enough for a test of each name in a walk.
 * Returns YDB_OK, or a YDB_ERR_* status. That status is not reported here, as some callers report a failure only once
 * their walk is done.
 */
int get_index_kind(const char *name, boolean_t *is_index, boolean_t *is_auto) {
	ydb_buffer_t schema_global, name_buff, type_buff;
	char	     type_buff_str[OCTO_MAX_IDENT + 1];
	int	     status;

	*is_index = FALSE;
	*is_auto = FALSE;
	YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);
	YDB_STRING_TO_BUFFER((char *)name, &name_buff);
	OCTO_SET_NULL_TERMINATED_BUFFER(type_buff, type_buff_str);
	/* M: SET type=$GET(^%ydboctoschema(name)) */
	status = ydb_get_s(&schema_global, 1, &name_buff, &type_buff);
	if ((YDB_ERR_GVUNDEF == status) || (YDB_ERR_LVUNDEF == status)) {
		/* No record has that name, which is not a failure */
		return YDB_OK;
	}

	if (YDB_OK != status) {
		/* The record cannot be read. The caller reports the error. */
		return status;
	}

	type_buff_str[type_buff.len_used] = '\0';
	*is_auto = (0 == strcmp(type_buff_str, OCTOLIT_AUTOINDEX));
	*is_index = *is_auto || (0 == strcmp(type_buff_str, OCTOLIT_INDEX));
	return YDB_OK;
}

/* Read the name of the table of an index
 *
 * Reads ^%ydboctoschema(index_name,"table") into "table_name" (OCTO_MAX_IDENT + 1 bytes), or "" if no such index exists.
 * Returns YDB_OK, or a YDB_ERR_* status (already reported).
 */
int get_index_table_name(const char *index_name, char *table_name) {
	ydb_buffer_t schema_global, subs[2], value_buff;
	int	     status;

	YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);
	YDB_STRING_TO_BUFFER((char *)index_name, &subs[0]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEX_TABLE_NAME, &subs[1]);
	value_buff.buf_addr = table_name;
	value_buff.len_alloc = OCTO_MAX_IDENT; /* reserve 1 byte for null terminator */
	/* M: SET tableName=$GET(^%ydboctoschema(indexName,"table")) */
	status = ydb_get_s(&schema_global, 2, &subs[0], &value_buff);
	if (YDB_ERR_GVUNDEF == status) {
		/* No index has that name, which is not a failure */
		table_name[0] = '\0';
		return YDB_OK;
	}

	YDB_ERROR_CHECK(status);
	if (YDB_OK == status)
		table_name[value_buff.len_used] = '\0';
	return status;
}

/* Move to the next index of a table
 *
 * Walks ^%ydboctoocto("tableindexdependency",table_name,index_name) in index name order. The indexes may be automatic or
 * made by CREATE INDEX. "index_name" (OCTO_MAX_IDENT + 1 bytes) holds "" to start at the first index, or the name that the
 * previous call returned. It gets the next name.
 * Returns YDB_OK, YDB_ERR_NODEEND after the last index, or another YDB_ERR_* status. That status is not reported here,
 * as some callers report a failure only once their walk is done.
 */
int next_table_index(const char *table_name, char *index_name) {
	ydb_buffer_t octo_global, subs[3];
	int	     status;

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_TABLEINDEXDEPENDENCY, &subs[0]);
	YDB_STRING_TO_BUFFER((char *)table_name, &subs[1]);
	subs[2].buf_addr = index_name;
	subs[2].len_alloc = OCTO_MAX_IDENT; /* reserve 1 byte for null terminator */
	subs[2].len_used = strlen(index_name);
	/* M: SET indexName=$ORDER(^%ydboctoocto("tableindexdependency",tableName,indexName)) */
	status = ydb_subscript_next_s(&octo_global, 3, &subs[0], &subs[2]);
	if (YDB_OK == status)
		index_name[subs[2].len_used] = '\0';
	return status;
}

/* Read one column node of an index record
 *
 * Reads ^%ydboctoschema(index_name,node_name,column_number) into "value", which has room for "value_size" bytes and a
 * null terminator.
 * Returns YDB_OK, or a YDB_ERR_* status (already reported).
 */
static int get_index_column_node(const char *index_name, char *node_name, int column_number, char *value, size_t value_size) {
	ydb_buffer_t schema_global, subs[3], value_buff;
	char	     column_number_str[INT32_TO_STRING_MAX + 1];
	int	     status;

	YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);
	YDB_STRING_TO_BUFFER((char *)index_name, &subs[0]);
	YDB_STRING_TO_BUFFER(node_name, &subs[1]);
	subs[2].buf_addr = column_number_str;
	subs[2].len_alloc = sizeof(column_number_str);
	subs[2].len_used = snprintf(column_number_str, sizeof(column_number_str), "%d", column_number);
	value_buff.buf_addr = value;
	value_buff.len_alloc = value_size;
	value_buff.len_used = 0;
	status = ydb_get_s(&schema_global, 3, &subs[0], &value_buff);
	YDB_ERROR_CHECK(status);
	if (YDB_OK == status)
		value[value_buff.len_used] = '\0';
	return status;
}

/* Look up "index_name" in the catalog ^%ydboctoschema(index_name)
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
	ydb_buffer_t schema_global, subs[2];
	ydb_buffer_t count_buff;
	char	     count_buff_str[INT32_TO_STRING_MAX + 1];
	boolean_t    is_index;
	int	     status;

	status = get_index_kind(index_name, &is_index, is_auto);
	YDB_ERROR_CHECK(status);
	if ((YDB_OK != status) || !is_index) {
		/* The record cannot be read, or it is no index: there is none of that name, or it is a table or view */
		return FALSE;
	}

	if (*is_auto && !autoindex_ok) {
		/* Queries comparing an expression walk every index of a table, so skip reading an automatic one */
		return FALSE;
	}

	if (NULL == index_defn_out)
		return TRUE;

	if ((YDB_OK != get_index_table_name(index_name, index_defn_out->table_name)) || ('\0' == index_defn_out->table_name[0])) {
		/* The record names no table. The error, if any, was issued already. */
		return FALSE;
	}

	/* ^%ydboctoschema(index_name,"columns") = column count */
	YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);
	YDB_STRING_TO_BUFFER((char *)index_name, &subs[0]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_COLUMNS, &subs[1]);
	OCTO_SET_NULL_TERMINATED_BUFFER(count_buff, count_buff_str);
	status = ydb_get_s(&schema_global, 2, &subs[0], &count_buff);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return FALSE;
	count_buff.buf_addr[count_buff.len_used] = '\0';
	index_defn_out->num_columns = (int)strtol(count_buff_str, NULL, 10);
	assert(index_defn_out->num_columns > 0 && index_defn_out->num_columns <= OCTO_MAX_INDEX_COLUMNS);

	/* For n = 1..num_columns, ^%ydboctoschema(index_name,"columns",n) is the display text of the nth column, and
	 * ^%ydboctoschema(index_name,"cachekeys",n) its AIM bookkeeping key (see "IndexDefinition.cache_keys" in octo.h).
	 */
	for (int col = 0; col < index_defn_out->num_columns; col++) {
		status = get_index_column_node(index_name, OCTOLIT_COLUMNS, col + 1, index_defn_out->column_names[col],
					       sizeof(index_defn_out->column_names[col]) - 1);
		if (YDB_OK == status) {
			status
			    = get_index_column_node(index_name, OCTOLIT_INDEX_CACHEKEYS, col + 1, index_defn_out->cache_keys[col],
						    sizeof(index_defn_out->cache_keys[col]) - 1);
		}

		if (YDB_OK != status) {
			/* A column node cannot be read. The error was issued already. */
			return FALSE;
		}
	}
	return TRUE;
}

/* Returns TRUE if "index_name" is an index record, of either kind. See "find_index_record()" for the parameters. */
boolean_t find_index_or_autoindex(const char *index_name, IndexDefinition *index_defn_out, boolean_t *is_auto) {
	return find_index_record(index_name, index_defn_out, is_auto, TRUE);
}

/* Test if "index_name" is an index made by CREATE INDEX
 *
 * Returns FALSE also if it does not exist at all, or if it is an automatic index or a table/view instead.
 * See "find_index_record()" for "index_defn_out".
 */
boolean_t find_index(const char *index_name, IndexDefinition *index_defn_out) {
	boolean_t is_auto;

	return find_index_record(index_name, index_defn_out, &is_auto, FALSE);
}
