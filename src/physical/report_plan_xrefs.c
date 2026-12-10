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
#include <string.h>
#include <assert.h>

#include "octo.h"
#include "octo_types.h"
#include "logical_plan.h"
#include "physical_plan.h"

/* Get the name of the routine that builds the cross reference "cache_key" of table "table_name"
 *
 * "cache_key" is the column name, or the name of the transform routine of a CREATE INDEX expression (see
 * GET_XREF_KEY_AIM_NAME). "routine_name" (MAX_ROUTINE_LEN + 1 bytes) gets the name, e.g. "%ydboctoXOyAkV0dwqVINYJD702SbAA".
 */
void get_xref_routine_name(char *table_name, char *cache_key, char *routine_name) {
	hash128_state_t state;

	HASH128_STATE_INIT(state, 0);
	ydb_mmrhash_128_ingest(&state, (void *)table_name, strlen(table_name));
	ydb_mmrhash_128_ingest(&state, (void *)cache_key, strlen(cache_key));
	generate_name_type(CrossReference, &state, 0, routine_name, MAX_ROUTINE_LEN + 1);
	return;
}

/* Get the text that names the column of a cross reference in a message
 *
 * "column_text" is the column name, or the text of a CREATE INDEX expression. "transform_routine" is NULL for the cross
 * reference of a column, and the result is then "column_text". For that of an expression it is the routine that
 * computes the expression, and the result names it too, e.g. "upper(firstname) (transform routine %ydboctoTzK3...)".
 * "text" (XREF_COLUMN_TEXT_SIZE bytes) gets the result and is returned.
 */
char *get_xref_column_text(char *column_text, char *transform_routine, char *text) {
	if (NULL == transform_routine) {
		snprintf(text, XREF_COLUMN_TEXT_SIZE, "%s", column_text);
	} else {
		snprintf(text, XREF_COLUMN_TEXT_SIZE, XREF_EXPRESSION_COLUMN_FORMAT, column_text, transform_routine);
	}
	return text;
}

/* Get the name of the AIM global that holds the cross reference "cache_key" of table "table_name"
 *
 * "global_name" (OCTO_AIM_LOCATION_MAX_LEN + 1 bytes) gets ^%ydbAIMOctoCache(table_name,cache_key,"location"), which is
 * what "\d" shows for an index, e.g. "^%ydbAIMDXTIlxwLhDMDgDyahUM0VL0(2)". The "xrefMetadata" entry point of the
 * routine that builds the cross reference sets that node when a plan that reads the cross reference is generated.
 * If the node is not set, "global_name" gets XREF_GLOBAL_NOT_SET: e.g. a plan or an index record was kept and the AIM
 * region recreated. That is not a failure. Its callers are the messages of "octo -v" and "\d" ("print_index_entry()").
 *
 * Returns YDB_OK, or the status of the read if it failed in any other way. The error is then issued here, and
 * "global_name" gets XREF_GLOBAL_UNKNOWN.
 */
int get_xref_global_name(char *table_name, char *cache_key, char *global_name) {
	ydb_buffer_t aim_cache_global, subs[3], global_name_buffer;
	int	     status;

	YDB_STRING_TO_BUFFER(OCTOLIT_AIM_OCTO_CACHE, &aim_cache_global);
	YDB_STRING_TO_BUFFER(table_name, &subs[0]);
	YDB_STRING_TO_BUFFER(cache_key, &subs[1]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_AIM_SUB_LOCATION, &subs[2]);
	global_name_buffer.buf_addr = global_name;
	global_name_buffer.len_alloc = OCTO_AIM_LOCATION_MAX_LEN;
	global_name_buffer.len_used = 0;

	status = ydb_get_s(&aim_cache_global, 3, &subs[0], &global_name_buffer);
	if (YDB_ERR_GVUNDEF == status) {
		/* No node: the cross reference has no global yet. Say that in place of a name. */
		strcpy(global_name, XREF_GLOBAL_NOT_SET);
		return YDB_OK;
	}

	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		/* The node could not be read. The error is issued just above, so that this text does not hide it. */
		strcpy(global_name, XREF_GLOBAL_UNKNOWN);
		return status;
	}
	global_name[global_name_buffer.len_used] = '\0';

	return YDB_OK;
}

/* Report one cross reference that a plan reads (see "report_plan_xrefs()" for the messages)
 *
 * The only place that issues INFO_INDEX_USE and INFO_XREF_BUILD. Its two callers:
 *   "report_xref_key()"	a plan is generated, or CREATE INDEX runs (from "emit_and_reserve_xref_plan()")
 *   "report_plan_xrefs()"	a plan is reused (from "emit_physical_or_xref_plan()")
 *
 * "column_name" is the column of table "table_name" that the cross reference is on. "cache_key" is that name too, or
 * the name of the transform routine of a CREATE INDEX expression. "is_built" says if the cross reference exists.
 *
 * Returns 0 on success or 1 on failure (an ERROR will already have been issued).
 */
static int report_plan_xref(char *table_name, char *cache_key, char *column_name, boolean_t is_built) {
	IndexDefinition *index_defn;
	boolean_t	 found, is_expression, names_cut_off;
	char		 index_name[OCTO_MAX_IDENT + 1], index_names[INDEX_NAMES_TEXT_SIZE], text[XREF_COLUMN_TEXT_SIZE];
	char		*transform_routine, routine_name[MAX_ROUTINE_LEN + 1], global_name[OCTO_AIM_LOCATION_MAX_LEN + 1];
	int		 status, column_number, length, name_length;

	if (INFO < config->verbosity_level) {
		/* Nobody sees the messages (no "-v"), so do not read the database for them */
		return 0;
	}

	is_expression = (0 != strcmp(cache_key, column_name));
	transform_routine = (is_expression ? cache_key : NULL);
	if (YDB_OK != get_xref_global_name(table_name, cache_key, global_name)) {
		/* The name of the AIM global could not be read. The error is already issued. */
		return 1;
	}

	if (!is_built) {
		/* The plan builds the cross reference when it runs. An automatic index gets its name only then (see
		 * "storeAutoIndex^%ydboctoIndex"), so this message names the routine that builds it and no index.
		 */
		get_xref_routine_name(table_name, cache_key, routine_name);
		INFO(INFO_XREF_BUILD, table_name, get_xref_column_text(column_name, transform_routine, text), global_name,
		     routine_name);
		return 0;
	}

	/* More than one index can name a cross reference (e.g. two CREATE INDEX statements that list the same column),
	 * so name them all. Each record also has the text that "\d" shows for the cross reference: the column name, or
	 * the expression.
	 */
	index_defn = malloc(sizeof(IndexDefinition));
	index_names[0] = '\0';
	index_name[0] = '\0';
	length = 0;
	names_cut_off = FALSE;
	for (;;) {
		status = find_index_using_cache_key(table_name, cache_key, index_name, index_defn, &found);
		if ((YDB_OK != status) || !found) {
			break;
		}

		for (column_number = 0; column_number < index_defn->num_columns; column_number++) {
			if (0 == strcmp(index_defn->cache_keys[column_number], cache_key)) {
				get_xref_column_text(index_defn->column_names[column_number], transform_routine, text);
				break;
			}
		}
		if (names_cut_off) {
			continue; /* The list is full. The walk goes on, as it ends only at the last index. */
		}

		/* Add the name only if INDEX_NAMES_MORE still fits after it, so that a list that is cut off can say so.
		 * "sizeof(INDEX_NAMES_MORE)" counts the null terminator of the list.
		 */
		name_length = strlen(index_name) + ((0 == length) ? 0 : strlen(", "));
		if ((int)sizeof(index_names) >= (length + name_length + (int)sizeof(INDEX_NAMES_MORE))) {
			length += snprintf(&index_names[length], sizeof(index_names) - length, "%s%s", (0 == length) ? "" : ", ",
					   index_name);
		} else {
			strcpy(&index_names[length], INDEX_NAMES_MORE);
			names_cut_off = TRUE;
		}
	}
	free(index_defn);
	if (YDB_OK != status) {
		return 1;
	}

	if ('\0' == index_names[0]) {
		/* No index record names the cross reference, e.g. one that an Octo from before automatic indexes had
		 * records left. The plan reads it all the same, so say that in place of a name.
		 */
		INFO(INFO_INDEX_USE, "no index record", table_name, get_xref_column_text(column_name, transform_routine, text),
		     global_name);
		return 0;
	}
	INFO(INFO_INDEX_USE, index_names, table_name, text, global_name);
	return 0;
}

/* Test if the cross reference of "key" is an index that a user can list, create or drop
 *
 * FALSE for these two, which have no index record:
 * - The cross reference of a table that lives in local variables (e.g. "pg_settings"). It is not in AIM, and each
 *   process builds its own.
 * - A cross reference on one of Octo's own catalog tables (e.g. "pg_class"), as "\d" is not to list it (see
 *   "tmpl_physical_plan.ctemplate").
 */
boolean_t is_index_xref_key(SqlKey *key) {
	assert(key->is_cross_reference_key);
	return (('^' == key->xref_prefix[0]) && !table_is_octo_catalog_table(key->table, key->column));
}

/* Report the cross reference of "key" when a plan that reads it is generated: INFO_INDEX_USE or INFO_XREF_BUILD
 *
 * The caller has tested "is_index_xref_key()". It calls this after the "xrefMetadata" entry point of the routine that
 * builds the cross reference, which sets the name of the AIM global that both messages have. That entry point also
 * marks the cross reference as not complete until the plan runs, so the caller tests if the cross reference exists
 * before it, and passes the answer in "was_built".
 *
 * Returns 0 on success or 1 on failure (an ERROR will already have been issued).
 */
int report_xref_key(SqlKey *key, boolean_t was_built) {
	SqlValue *value;
	char	 *table_name, *column_name;

	UNPACK_SQL_STATEMENT(value, key->table->tableName, value);
	table_name = value->v.reference;
	UNPACK_SQL_STATEMENT(value, key->column->columnName, value);
	column_name = value->v.reference;

	return report_plan_xref(table_name, GET_XREF_KEY_AIM_NAME(key), column_name, was_built);
}

/* Record that the plan in "plan_filename" reads the cross reference of "key"
 *
 * Sets ^%ydboctoocto("plan_metadata",plan_filename,"xrefs",table,cache_key)=column, which "report_plan_xrefs()" reads
 * each time the plan is reused. "discardPlan^%ydboctoDiscard" deletes it with the plan.
 * "cache_key" is the column name too, unless the cross reference is that of a CREATE INDEX expression.
 *
 * Returns 0 on success or 1 on failure (an ERROR will already have been issued).
 */
int store_plan_xref(char *plan_filename, SqlKey *key) {
	ydb_buffer_t octo_global, subs[5], column_buffer;
	SqlValue    *value;
	int	     status;

	if (!is_index_xref_key(key)) {
		/* Not an index, so "report_plan_xrefs()" has nothing to say about it */
		return 0;
	}

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_PLAN_METADATA, &subs[0]);
	YDB_STRING_TO_BUFFER(plan_filename, &subs[1]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_XREFS, &subs[2]);
	UNPACK_SQL_STATEMENT(value, key->table->tableName, value);
	YDB_STRING_TO_BUFFER(value->v.reference, &subs[3]);
	YDB_STRING_TO_BUFFER(GET_XREF_KEY_AIM_NAME(key), &subs[4]);
	UNPACK_SQL_STATEMENT(value, key->column->columnName, value);
	YDB_STRING_TO_BUFFER(value->v.reference, &column_buffer);

	status = ydb_set_s(&octo_global, 5, &subs[0], &column_buffer);
	YDB_ERROR_CHECK(status);
	return (YDB_OK != status);
}

/* Report the indexes that the reused plan in "plan_filename" reads, as recorded by "store_plan_xref()"
 *
 * Issues one message for each cross reference, as "report_xref_key()" does when a plan is generated:
 *   INFO_INDEX_USE	the cross reference exists; names every index on it
 *   INFO_XREF_BUILD	it does not exist or is not complete, so this run of the plan builds it
 *
 * Returns 0 on success or 1 on failure (an ERROR will already have been issued).
 */
int report_plan_xrefs(char *plan_filename) {
	ydb_buffer_t octo_global, subs[5], column_buffer;
	char	     table_name[OCTO_MAX_IDENT + 1], cache_key[OCTO_MAX_IDENT + 1], column_name[OCTO_MAX_IDENT + 1];
	int	     status;

	if (INFO < config->verbosity_level) {
		/* Nobody sees the messages (no "-v"), so do not read the database for them */
		return 0;
	}

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_PLAN_METADATA, &subs[0]);
	YDB_STRING_TO_BUFFER(plan_filename, &subs[1]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_XREFS, &subs[2]);
	OCTO_SET_NULL_TERMINATED_BUFFER(subs[3], table_name);
	OCTO_SET_NULL_TERMINATED_BUFFER(subs[4], cache_key);
	OCTO_SET_NULL_TERMINATED_BUFFER(column_buffer, column_name);
	for (;;) {
		/* Next table that has a cross reference in the list */
		status = ydb_subscript_next_s(&octo_global, 4, &subs[0], &subs[3]);
		if (YDB_ERR_NODEEND == status) {
			break;
		}
		YDB_ERROR_CHECK(status);
		if (YDB_OK != status) {
			return 1;
		}
		table_name[subs[3].len_used] = '\0';

		subs[4].len_used = 0;
		for (;;) {
			/* Next cross reference of that table */
			status = ydb_subscript_next_s(&octo_global, 5, &subs[0], &subs[4]);
			if (YDB_ERR_NODEEND == status) {
				break;
			}
			YDB_ERROR_CHECK(status);
			if (YDB_OK != status) {
				return 1;
			}
			cache_key[subs[4].len_used] = '\0';

			status = ydb_get_s(&octo_global, 5, &subs[0], &column_buffer);
			YDB_ERROR_CHECK(status);
			if (YDB_OK != status) {
				return 1;
			}
			column_name[column_buffer.len_used] = '\0';

			if (report_plan_xref(table_name, cache_key, column_name, aim_xref_already_built(table_name, cache_key))) {
				return 1;
			}
		}
	}
	return 0;
}
