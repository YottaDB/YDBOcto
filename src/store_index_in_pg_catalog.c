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
#include "helpers.h"

#define CLEANUP_AND_RETURN(RET, PG_CLASS, PG_INDEX, OID_BUFFER, INDKEY_STR, DEFSUFFIX_STR) \
	{                                                                                  \
		YDB_FREE_BUFFER(&PG_CLASS[4]);                                             \
		free(PG_CLASS);                                                            \
		free(PG_INDEX);                                                            \
		free(OID_BUFFER);                                                          \
		free(INDKEY_STR);                                                          \
		free(DEFSUFFIX_STR);                                                       \
		return RET;                                                                \
	}

/* YDB_TP_RESTART is returned unreported, so a ydb_tp_s() callback caller can pass it back to ydb_tp_s() */
#define CLEANUP_AND_RETURN_IF_NOT_YDB_OK(STATUS, PG_CLASS, PG_INDEX, OID_BUFFER, INDKEY_STR, DEFSUFFIX_STR)    \
	{                                                                                                      \
		if (STATUS == YDB_TP_RESTART)                                                                  \
			CLEANUP_AND_RETURN(STATUS, PG_CLASS, PG_INDEX, OID_BUFFER, INDKEY_STR, DEFSUFFIX_STR); \
		YDB_ERROR_CHECK(STATUS);                                                                       \
		if (YDB_OK != STATUS) {                                                                        \
			CLEANUP_AND_RETURN(1, PG_CLASS, PG_INDEX, OID_BUFFER, INDKEY_STR, DEFSUFFIX_STR);      \
		}                                                                                              \
	}

#define BUFFER_SIZE 1024

/* btree access method oid that Octo uses for every index -- see static "pg_am" seed row in "tests/fixtures/octo-seed.zwr". */
#define OCTO_PG_AM_BTREE_OID 403

/* Stores a row in pg_catalog.pg_class and pg_catalog.pg_index for a real index.
 * This covers a CREATE INDEX-created index. It also covers an auto-created (unowned)
 * AIM cross reference, given a synthesized display name. Either way, ROcto's
 * "\d tablename" (real "psql", over the wire) can then show it.
 *
 * 'table' is the index's table. It already has its own pg_class oid from
 * CREATE TABLE time (table->oid).
 * 'columns' holds 'num_columns' resolved SqlColumn pointers, in index-column order.
 * Each one's 1-based ordinal position within table->columns becomes its
 * pg_index.indkey/pg_attribute.attnum entry. That's the same position assigned by
 * store_table_or_view_in_pg_class.c when it stored the table's own pg_attribute rows.
 *
 * "pg_get_indexdef()" (pgGetIndexDef^%ydboctopgfunctions) does not rebuild
 * "USING btree (col1, col2)" from "indkey" on every call. That would mean
 * decoding pg_attribute's pipe-delimited row format back into column names.
 * Instead, this function stashes that rendered tail once too, alongside the
 * pg_index row, at:
 *	^%ydboctoocto("tables","pg_catalog","pg_index",oid,"defsuffix")
 *
 * 'column_display_text[0..num_columns-1]' holds the text to render for each column in the "USING btree (...)"
 * defsuffix tail: a plain column's own name, or (when 'is_expression[col_i]' is TRUE) an expression list
 * element's sliced source text. An expression element's 'pg_index.indkey' entry is 0 (Postgres's convention for
 * "this is an expression, not a plain column"), not a real attnum.
 *
 * Return 0 on success, nonzero on failure (an error is already logged via ERROR()/YDB_ERROR_CHECK before
 * returning). Inside a ydb_tp_s() callback it can also return YDB_TP_RESTART, which is not logged.
 * 'oid_out' (if not NULL) receives the new pg_class/pg_index oid.
 * One oid serves both rows, same as a table/view's own row.
 */
int store_index_in_pg_catalog(const char *index_name, SqlTable *table, boolean_t is_unique, SqlColumn **columns,
			      char **column_display_text, boolean_t *is_expression, int num_columns, long long *oid_out) {
	ydb_buffer_t	 *pg_class, *pg_index, *oid_buffer;
	ydb_buffer_t	  buffer_b;
	char		  buffer[BUFFER_SIZE];
	int		  attnums[MAX_KEY_COUNT] = {0}; /* {0} prevents clang_tidy uninitialized 5th arg warning */
	char		 *indkey_str, *defsuffix_str;
	int		  indkey_str_size, defsuffix_str_size;
	long unsigned int copied;
	int		  status, col_i;

	/* Compute each column's 1-based ordinal position in "table->columns" -- the same walk/attnum assignment
	 * "store_table_or_view_in_pg_class.c" uses for the table's own pg_attribute rows.
	 */
	{
		SqlColumn *start_column, *cur_column;
		int	   attnum;

		UNPACK_SQL_STATEMENT(start_column, table->columns, column);
		cur_column = start_column;
		attnum = 1;
		do {
			for (col_i = 0; col_i < num_columns; col_i++) {
				if (!is_expression[col_i] && (columns[col_i] == cur_column))
					attnums[col_i] = attnum;
			}
			cur_column = cur_column->next;
			attnum++;
		} while (cur_column != start_column);
	}

	/* Allocated up front (rather than at first use) so we can bail out via CLEANUP_AND_RETURN() */
	pg_class = make_buffers(config->global_names.octo, 4, OCTOLIT_TABLES, OCTOLIT_PG_CATALOG, OCTOLIT_PG_CLASS, "");
	pg_index = make_buffers(config->global_names.octo, 4, OCTOLIT_TABLES, OCTOLIT_PG_CATALOG, OCTOLIT_PG_INDEX, "");
	oid_buffer = make_buffers(config->global_names.octo, 1, OCTOLIT_OID);
	OCTO_MALLOC_NULL_TERMINATED_BUFFER(&pg_class[4], INT64_TO_STRING_MAX);

	/* Build the space-separated "indkey" (int2vector external form) and the ", "-joined "USING btree (...)"
	 * defsuffix tail, from each column's name and computed attnum above.
	 */
	indkey_str_size = num_columns * INT32_TO_STRING_MAX + 1;
	indkey_str = (char *)malloc(indkey_str_size);
	defsuffix_str_size = (int)strlen(" USING btree ()") + num_columns * (OCTO_MAX_INDEX_COLUMN_TEXT + 2) + 1;
	defsuffix_str = (char *)malloc(defsuffix_str_size);
	{
		char *indkey_ptr, *defsuffix_ptr;
		int   indkey_remaining, defsuffix_remaining, n;

		indkey_ptr = indkey_str;
		indkey_remaining = indkey_str_size;
		defsuffix_ptr = defsuffix_str;
		defsuffix_remaining = defsuffix_str_size;
		n = snprintf(defsuffix_ptr, defsuffix_remaining, " USING btree (");
		if (n >= defsuffix_remaining)
			goto snprintf_overflow;
		defsuffix_ptr += n;
		defsuffix_remaining -= n;
		for (col_i = 0; col_i < num_columns; col_i++) {
			n = snprintf(indkey_ptr, indkey_remaining, "%s%d", (col_i == 0) ? "" : " ", attnums[col_i]);
			if (n >= indkey_remaining)
				goto snprintf_overflow;
			indkey_ptr += n;
			indkey_remaining -= n;
			n = snprintf(defsuffix_ptr, defsuffix_remaining, "%s%s", (col_i == 0) ? "" : ", ",
				     column_display_text[col_i]);
			if (n >= defsuffix_remaining)
				goto snprintf_overflow;
			defsuffix_ptr += n;
			defsuffix_remaining -= n;
		}
		n = snprintf(defsuffix_ptr, defsuffix_remaining, ")");
		if (n >= defsuffix_remaining)
			goto snprintf_overflow;
	}

	/* Get a unique oid for the new index. i.e. $INCREMENT(^%ydboctoocto(OCTOLIT_OID)) */
	status = ydb_incr_s(&oid_buffer[0], 1, &oid_buffer[1], NULL, &pg_class[4]);
	CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, pg_class, pg_index, oid_buffer, indkey_str, defsuffix_str);
	pg_class[4].buf_addr[pg_class[4].len_used] = '\0';
	pg_index[4] = pg_class[4]; /* Same oid is used for both the pg_class and pg_index row */

	long long new_oid;
	new_oid = strtoll(pg_class[4].buf_addr, NULL, 10);
	if ((new_oid == LLONG_MIN) || (new_oid == LLONG_MAX)) {
		ERROR(ERR_SYSCALL_WITH_ARG, "strtoll()", errno, strerror(errno), pg_class[4].buf_addr);
		CLEANUP_AND_RETURN(1, pg_class, pg_index, oid_buffer, indkey_str, defsuffix_str);
	}

	/* Write the pg_class row. See "octo-seed.sql" for the declared column order of "pg_catalog.pg_class".
	 * Most fields are placeholders made to look like what a psql client would expect, not used by Octo.
	 * Only the %d/%s ones have meaning here. (cf. "store_table_or_view_in_pg_class.c" for a table row).
	 */
	copied = snprintf(buffer, sizeof(buffer),
			  "%s|2200|16388|0|16385|%d|16386|0|0|0|0|16389|1|0|p|i|%d|0|0|1|0|0|0|0|0|1|d|0|571|1|"
			  "|||%s",
			  index_name, OCTO_PG_AM_BTREE_OID, num_columns, pg_class[4].buf_addr);
	assert(sizeof(buffer) > copied);
	UNUSED(copied);
	buffer_b.buf_addr = buffer;
	buffer_b.len_alloc = buffer_b.len_used = copied;
	status = ydb_set_s(&pg_class[0], 4, &pg_class[1], &buffer_b);
	CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, pg_class, pg_index, oid_buffer, indkey_str, defsuffix_str);

	/* Write the pg_index row. See "octo-seed.sql" for the declared column order of "pg_catalog.pg_index". */
	{
		int   pg_index_row_size;
		char *pg_index_row;

		pg_index_row_size = (int)strlen(indkey_str) + BUFFER_SIZE;
		pg_index_row = (char *)malloc(pg_index_row_size);
		copied = snprintf(pg_index_row, pg_index_row_size, "%lld|%lld|%d|%d|%d|0|0|1|0|1|0|1|1|0|%s||||||%lld", new_oid,
				  (long long)table->oid, num_columns, num_columns, (is_unique ? 1 : 0), indkey_str, new_oid);
		assert((unsigned)pg_index_row_size > copied);
		buffer_b.buf_addr = pg_index_row;
		buffer_b.len_alloc = buffer_b.len_used = copied;
		status = ydb_set_s(&pg_index[0], 4, &pg_index[1], &buffer_b);
		free(pg_index_row);
		CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, pg_class, pg_index, oid_buffer, indkey_str, defsuffix_str);
	}

	/* Write the "defsuffix" child node: ^%ydboctoocto("tables","pg_catalog","pg_index",oid,"defsuffix") */
	{
		ydb_buffer_t defsuffix_subs[5], defsuffix_val;

		defsuffix_subs[0] = pg_index[1];
		defsuffix_subs[1] = pg_index[2];
		defsuffix_subs[2] = pg_index[3];
		defsuffix_subs[3] = pg_index[4];
		YDB_LITERAL_TO_BUFFER(OCTOLIT_PG_INDEX_DEFSUFFIX, &defsuffix_subs[4]);
		defsuffix_val.buf_addr = defsuffix_str;
		defsuffix_val.len_alloc = defsuffix_val.len_used = strlen(defsuffix_str);
		status = ydb_set_s(&pg_index[0], 5, &defsuffix_subs[0], &defsuffix_val);
		CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, pg_class, pg_index, oid_buffer, indkey_str, defsuffix_str);
	}

	/* Store cross references of the new oid in ^%ydboctoschema, so "delete_index_from_pg_catalog()" can find it
	 * from the index name without a reverse scan. Mirrors the ^%ydboctoschema(table_name,OCTOLIT_PG_CLASS)=oid
	 * pattern tables/views already use. Note this is deliberately NOT the same as
	 * ^%ydboctoschema(index_name)="INDEX" (the 1-subscript node "find_index()" checks) -- an auto-created xref's
	 * synthesized display name must NOT be findable that way (nothing lets a user DROP INDEX it).
	 */
	{
		ydb_buffer_t schema_global, index_name_buff, schema_subs[2];

		YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);
		YDB_STRING_TO_BUFFER((char *)index_name, &index_name_buff);
		schema_subs[0] = index_name_buff;
		schema_subs[1] = pg_class[3]; /* OCTOLIT_PG_CLASS */
		status = ydb_set_s(&schema_global, 2, &schema_subs[0], &pg_class[4]);
		CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, pg_class, pg_index, oid_buffer, indkey_str, defsuffix_str);

		schema_subs[1] = pg_index[3]; /* OCTOLIT_PG_INDEX */
		status = ydb_set_s(&schema_global, 2, &schema_subs[0], &pg_class[4]);
		CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, pg_class, pg_index, oid_buffer, indkey_str, defsuffix_str);
	}

	if (oid_out != NULL)
		*oid_out = new_oid;
	YDB_FREE_BUFFER(&pg_class[4]);
	free(pg_class);
	free(pg_index);
	free(oid_buffer);
	free(indkey_str);
	free(defsuffix_str);
	return 0;

snprintf_overflow: /* previously only did assert, but that never caught the error in a release build */
	ERROR(ERR_BUFFER_TOO_SMALL, "store_index_in_pg_catalog(): indkey_str/defsuffix_str");
	assert(FALSE);
	CLEANUP_AND_RETURN(1, pg_class, pg_index, oid_buffer, indkey_str, defsuffix_str);
}
