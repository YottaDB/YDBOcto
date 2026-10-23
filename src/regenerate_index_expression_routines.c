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
#include <string.h>
#include <unistd.h>

#include "octo.h"
#include "octo_types.h"

/* Finds index by walking ^%ydboctoocto("tableindexdependency",table_name,*) to read each index's "cachekeys".
 * Sets "*found" to TRUE if a live index on "table_name" uses "cache_key", else FALSE.
 * If found, "index_name" (OCTO_MAX_IDENT + 1 bytes) holds its name and "index_defn" its catalog description.
 * Returns YDB_OK on success, or a YDB_ERR_* status (already reported) on failure.
 */
static int find_index_using_cache_key(char *table_name, char *cache_key, char *index_name, IndexDefinition *index_defn,
				      boolean_t *found) {
	ydb_buffer_t octo_global, subs[3];
	int	     status;

	*found = FALSE;
	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_TABLEINDEXDEPENDENCY, &subs[0]);
	YDB_STRING_TO_BUFFER(table_name, &subs[1]);
	subs[2].buf_addr = index_name;
	subs[2].len_alloc = OCTO_MAX_IDENT; /* reserve 1 byte for null terminator */
	subs[2].len_used = 0;
	for (;;) {
		status = ydb_subscript_next_s(&octo_global, 3, &subs[0], &subs[2]);
		if (status == YDB_ERR_NODEEND)
			return YDB_OK;
		YDB_ERROR_CHECK(status);
		if (status != YDB_OK)
			return status;
		index_name[subs[2].len_used] = '\0';
		if (!find_index(index_name, index_defn))
			continue;
		for (int col = 0; col < index_defn->num_columns; col++) {
			if (strcmp(index_defn->cache_keys[col], cache_key) == 0) {
				*found = TRUE;
				return YDB_OK;
			}
		}
	}
}

/* Rewrites the pg_index "defsuffix" of "index_name" from the column texts in "index_defn".
 * It is ^%ydboctoocto("tables","pg_catalog","pg_index",oid,"defsuffix"), as "store_index_in_pg_catalog()" builds it.
 * Returns YDB_OK on success, or a YDB_ERR_* status (already reported) on failure.
 */
static int rewrite_defsuffix(char *index_name, IndexDefinition *index_defn) {
	ydb_buffer_t schema_global, octo_global, subs[5], value_buff;
	char	     oid_str[INT64_TO_STRING_MAX + 1], *defsuffix, *ptr;
	size_t	     defsuffix_size;
	int	     status;

	/* ^%ydboctoschema(index_name,"pg_index")=oid */
	YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);
	YDB_STRING_TO_BUFFER(index_name, &subs[0]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_PG_INDEX, &subs[1]);
	OCTO_SET_NULL_TERMINATED_BUFFER(value_buff, oid_str);
	status = ydb_get_s(&schema_global, 2, &subs[0], &value_buff);
	if (status == YDB_ERR_GVUNDEF)
		return YDB_OK; /* No pg_catalog row to update */
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return status;

	defsuffix_size = strlen(" USING btree ()") + index_defn->num_columns * (OCTO_MAX_INDEX_COLUMN_TEXT + 2) + 1;
	defsuffix = malloc(defsuffix_size);
	ptr = defsuffix + sprintf(defsuffix, " USING btree (");
	for (int col = 0; col < index_defn->num_columns; col++)
		ptr += sprintf(ptr, "%s%s", (col == 0) ? "" : ", ", index_defn->column_names[col]);
	sprintf(ptr, ")");

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_TABLES, &subs[0]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_PG_CATALOG, &subs[1]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_PG_INDEX, &subs[2]);
	subs[3] = value_buff;
	YDB_LITERAL_TO_BUFFER(OCTOLIT_PG_INDEX_DEFSUFFIX, &subs[4]);
	YDB_STRING_TO_BUFFER(defsuffix, &value_buff);
	status = ydb_set_s(&octo_global, 5, &subs[0], &value_buff);
	YDB_ERROR_CHECK(status);
	free(defsuffix);
	return status;
}

/* Rewrites the stored display text of each expression element whose routine is "cache_key", in every index on
 * "table_name", when it differs from "display_text". It is ^%ydboctoschema(index,"columns",n) plus the pg_index
 * "defsuffix". Indexes that share a routine share its source text, so they share its display text too.
 *
 * A newer Octo may print an expression differently, so this function refreshes the stored text.
 * Avoid such changes: an index whose refresh fails keeps stale text, and queries then stop using it.
 * Queries that use index expressions will find the index by this text, and "\d" shows it.
 * The text names no routine or AIM global, so no AIM rebuild is needed.
 * Returns 0 on success or 1 on failure (an ERROR will already have been issued).
 */
static int refresh_index_display_text(char *table_name, char *cache_key, char *display_text) {
	ydb_buffer_t	 octo_global, schema_global, tid_subs[3], subs[3], value_buff;
	char		 index_name[OCTO_MAX_IDENT + 1], col_num_str[INT32_TO_STRING_MAX + 1];
	IndexDefinition *index_defn;
	boolean_t	 changed;
	size_t		 display_text_len;
	int		 status;

	display_text_len = strlen(display_text);
	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_TABLEINDEXDEPENDENCY, &tid_subs[0]);
	YDB_STRING_TO_BUFFER(table_name, &tid_subs[1]);
	tid_subs[2].buf_addr = index_name;
	tid_subs[2].len_alloc = OCTO_MAX_IDENT; /* reserve 1 byte for null terminator */
	tid_subs[2].len_used = 0;
	/* "IndexDefinition" is large (see comments in "run_query.c"), so allocate it on the heap */
	index_defn = malloc(sizeof(IndexDefinition));
	for (;;) {
		status = ydb_subscript_next_s(&octo_global, 3, &tid_subs[0], &tid_subs[2]);
		if (status == YDB_ERR_NODEEND) {
			status = YDB_OK;
			break;
		}
		YDB_ERROR_CHECK(status);
		if (status != YDB_OK)
			break;
		index_name[tid_subs[2].len_used] = '\0';
		if (!find_index(index_name, index_defn))
			continue;
		changed = FALSE;
		for (int col = 0; col < index_defn->num_columns; col++) {
			if (strcmp(index_defn->cache_keys[col], cache_key) != 0)
				continue;
			if (strcmp(index_defn->column_names[col], display_text) == 0)
				continue;
			if (display_text_len > OCTO_MAX_INDEX_COLUMN_TEXT) {
				ERROR(ERR_INDEX_EXPRESSION_TOO_LONG, (int)display_text_len, OCTO_MAX_INDEX_COLUMN_TEXT);
				free(index_defn);
				return 1;
			}
			/* ^%ydboctoschema(index_name,"columns",n)=display_text */
			YDB_STRING_TO_BUFFER(index_name, &subs[0]);
			YDB_LITERAL_TO_BUFFER(OCTOLIT_COLUMNS, &subs[1]);
			subs[2].buf_addr = col_num_str;
			subs[2].len_alloc = sizeof(col_num_str);
			subs[2].len_used = snprintf(col_num_str, sizeof(col_num_str), "%d", col + 1);
			YDB_STRING_TO_BUFFER(display_text, &value_buff);
			status = ydb_set_s(&schema_global, 3, &subs[0], &value_buff);
			YDB_ERROR_CHECK(status);
			if (status != YDB_OK)
				break;
			memcpy(index_defn->column_names[col], display_text, display_text_len + 1);
			changed = TRUE;
		}
		if (status == YDB_OK && changed)
			status = rewrite_defsuffix(index_name, index_defn);
		if (status != YDB_OK)
			break;
	}
	free(index_defn);
	return status != YDB_OK;
}

/* Deletes the routine registered under ^%ydboctoocto("indexxformplans",table_name,cache_key): its ".m" file, every ".o"
 * file and its registration.
 * Returns 0 on success or 1 on failure (an ERROR will already have been issued).
 */
static int discard_routine(char *table_name, char *cache_key) {
	ydb_string_t ci_table, ci_cache_key;
	int	     status;

	ci_table.address = table_name;
	ci_table.length = strlen(table_name);
	ci_cache_key.address = cache_key;
	ci_cache_key.length = strlen(cache_key);
	status = ydb_ci("_ydboctoDiscardIndexXformPlan", &ci_table, &ci_cache_key);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1;
	return 0;
}

/* Regenerates the transform routine registered under ^%ydboctoocto("indexxformplans",table_name,cache_key), if stale.
 *
 * Re-parses the CREATE INDEX text of one live index that uses "cache_key", without executing it.
 * Refreshes the stored display text of that element (see "refresh_index_display_text()").
 * Generates the routine of its matching expression element in memory and compares the body hash with the stored one.
 * Rewrites the routine if the hashes differ or its ".m" file is missing. The missing-file check is separate
 * because equal hashes cannot reveal a file deleted outside Octo, e.g. by clearing the plan directory.
 * If the hashes differ, also rebuilds the AIM data, because the old routine computed its subscripts.
 * If no index uses the routine and its ".m" file is missing, deletes its registration instead.
 *
 * Expects "memory_chunks" to be allocated and "parse_context" to hold a cursor.
 * Sets "index_name" (OCTO_MAX_IDENT + 1 bytes) to the name of the index that uses the routine, once found.
 * Returns 0 on success or 1 on failure. Any ERROR issued here may not name the index, so the caller
 * should then issue WARN_INDEX_NOT_REGENERATED.
 */
static int reparse_and_regenerate(char *table_name, char *cache_key, char *index_name, IndexDefinition *index_defn,
				  ParseContext *parse_context) {
	SqlCreateIndexStatement *create_index;
	SqlStatement		*result, *table_stmt;
	SqlColumnList		*start_cl, *cur_cl;
	SqlTable		*table;
	SqlColumn		*column;
	ydb_buffer_t		 octo_global, subs[4], value_buff, index_name_buff;
	char			 filename[OCTO_PATH_MAX];
	char			 body_hash[INDEX_XFORM_BODY_HASH_LEN + 1], stored_hash[INDEX_XFORM_BODY_HASH_LEN + 1];
	char			*routine_name, *routine_text, *display_text;
	boolean_t		 found, hash_changed;
	int			 status;

	/* Read ^%ydboctoocto("indexxformplans",table_name,cache_key)=filename */
	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEXXFORMPLANS, &subs[0]);
	YDB_STRING_TO_BUFFER(table_name, &subs[1]);
	YDB_STRING_TO_BUFFER(cache_key, &subs[2]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_BODYHASH, &subs[3]);
	OCTO_SET_NULL_TERMINATED_BUFFER(value_buff, filename);
	status = ydb_get_s(&octo_global, 3, &subs[0], &value_buff);
	if (status == YDB_ERR_GVUNDEF)
		return 0; /* In case it has been killed outside Octo: Octo never does this */
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1;
	filename[value_buff.len_used] = '\0';

	status = find_index_using_cache_key(table_name, cache_key, index_name, index_defn, &found);
	if (status != YDB_OK || !found)
		index_name[0] = '\0'; /* It may hold the name of another index, from the walk */
	if (status != YDB_OK)
		return 1;
	if (!found) {
		/* No index uses the routine, e.g. one left by a failed CREATE INDEX. DISCARD ALL deletes such a routine.
		 * If its file is already gone, delete its registration now. Else every process start finds it missing,
		 * and takes the DDL lock for it again.
		 */
		if (access(filename, F_OK) != 0)
			return discard_routine(table_name, cache_key);
		return 0;
	}

	/* Copy the stored CREATE INDEX text to the start of "input_buffer_combined" and parse it */
	YDB_STRING_TO_BUFFER(index_name, &index_name_buff);
	if (get_table_or_view_text_definition(&index_name_buff, NULL))
		return 1;
	old_input_index = 0;
	old_input_line_num = 0;
	old_input_line_begin = input_buffer_combined; /* "get_source_text_for_loc()" slices source text from here */
	INIT_VIEW_CACHE_FOR_CURRENT_QUERY(config->global_names.loadedschemas, status);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1;
	result = parse_line(parse_context);
	if (result == NULL) {
		INFO(INFO_RETURNING_FAILURE, "parse_line");
		return 1;
	}
	assert(result->type == create_index_STATEMENT);
	UNPACK_SQL_STATEMENT(create_index, result, create_index);
	table_stmt = find_view_or_table(table_name);
	if (table_stmt == NULL) {
		issue_unknown_relation_error(table_name, NULL, TRUE);
		return 1;
	}
	assert(table_stmt->type == create_table_STATEMENT);
	UNPACK_SQL_STATEMENT(table, table_stmt, create_table);

	/* Find the expression element whose routine name is "cache_key". Each name hashes the table, the column
	 * and the expression text, so only one element can match.
	 */
	found = FALSE;
	UNPACK_SQL_STATEMENT(start_cl, create_index->columns, column_list);
	cur_cl = start_cl;
	do {
		if (qualify_create_index_expression(cur_cl->value, table, &column))
			return 1;
		if (cur_cl->value->type != value_STATEMENT || cur_cl->value->v.value->type != COLUMN_REFERENCE) {
			if (generate_index_column_expression_routine(table, column, cur_cl->value, &routine_name, &routine_text,
								     body_hash))
				return 1;
			if (strcmp(routine_name, cache_key) == 0) {
				found = TRUE;
				break;
			}
			free(routine_text);
		}
		cur_cl = cur_cl->next;
	} while (cur_cl != start_cl);
	if (!found)
		return 1; /* Routine naming changed. AIM's trigger still calls the old name, which no element generates. */

	display_text = get_index_expression_display_text(cur_cl->value, column);
	if (display_text == NULL || refresh_index_display_text(table_name, cache_key, display_text)) {
		free(routine_text);
		return 1;
	}

	/* Read the "bodyhash" subnode */
	OCTO_SET_NULL_TERMINATED_BUFFER(value_buff, stored_hash);
	status = ydb_get_s(&octo_global, 4, &subs[0], &value_buff);
	switch (status) {
	case YDB_OK:
		stored_hash[value_buff.len_used] = '\0';
		break;
	case YDB_ERR_GVUNDEF:
	case YDB_ERR_INVSTRLEN:
		stored_hash[0] = '\0'; /* No valid hash is stored, so the routine counts as changed */
		break;
	default:
		YDB_ERROR_CHECK(status);
		free(routine_text);
		return 1;
	}
	hash_changed = strcmp(stored_hash, body_hash) != 0;
	if (!hash_changed && access(filename, F_OK) == 0) {
		free(routine_text);
		return 0;
	}

	/* Delete the old ".m" and every ".o" file of the routine, then write the new one.
	 * If the AIM data needs a rebuild, store an empty hash until that rebuild succeeds. Then a rebuild that fails
	 * or is interrupted still counts as changed, so the next check retries it.
	 */
	if (discard_routine(table_name, cache_key)) {
		free(routine_text);
		return 1;
	}
	status = write_index_column_expression_routine(table, routine_name, routine_text, hash_changed ? "" : body_hash);
	free(routine_text);
	if (status)
		return 1;
	if (!hash_changed)
		return 0;
	if (rebuild_index_via_aim(table, column, cache_key))
		return 1;
	YDB_STRING_TO_BUFFER(body_hash, &value_buff);
	status = ydb_set_s(&octo_global, 4, &subs[0], &value_buff);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1;
	return 0;
}

/* Runs "reparse_and_regenerate()" with the parse state it needs, then frees that state.
 * On failure, issues WARN_INDEX_NOT_REGENERATED. The caller carries on with the other routines,
 * because one index that cannot be regenerated must not stop Octo from starting.
 * Note: Following code is similar to that in "auto_upgrade_binary_table_or_view_definition_helper.c".
 * Returns 0 on success or 1 on failure.
 */
static int regenerate_routine(char *table_name, char *cache_key) {
	ydb_buffer_t	 schema_global, cursor_ydb_buff;
	char		 cursor_buffer[INT64_TO_STRING_MAX], index_name[OCTO_MAX_IDENT + 1];
	IndexDefinition *index_defn;
	ParseContext	 parse_context;
	ydb_long_t	 cursorId;
	int		 status;

	index_name[0] = '\0';
	YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);
	/* "IndexDefinition" is large (see comments in "run_query.c"), so allocate it on the heap */
	index_defn = malloc(sizeof(IndexDefinition));
	memory_chunks = alloc_chunk(MEMORY_CHUNK_SIZE);
	memset(&parse_context, 0, sizeof(parse_context));
	cursor_ydb_buff.buf_addr = cursor_buffer;
	cursor_ydb_buff.len_alloc = sizeof(cursor_buffer);
	cursorId = create_cursor(&schema_global, &cursor_ydb_buff);
	if (cursorId < 0) {
		status = 1;
	} else {
		parse_context.cursorId = cursorId;
		parse_context.cursorIdString = cursor_ydb_buff.buf_addr;
		status = reparse_and_regenerate(table_name, cache_key, index_name, index_defn, &parse_context);
		DELETE_QUERY_PARAMETER_CURSOR_LVN(&cursor_ydb_buff);
	}
	OCTO_CFREE(memory_chunks);
	free(index_defn);
	ERASE_INPUT_BUFFER; /* Clear the re-parsed CREATE INDEX text so it does not confuse later queries */
	if (status)
		WARNING(WARN_INDEX_NOT_REGENERATED, index_name[0] ? index_name : "(unknown)", table_name);
	return status;
}

/* Sets up "subs" to walk ^%ydboctoocto("indexxformplans",table_name,cache_key) with
 * "next_routine()". "table_name" and "cache_key" must each have OCTO_MAX_IDENT + 1 bytes.
 */
static void init_routine_subs(ydb_buffer_t *subs, char *table_name, char *cache_key) {
	YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEXXFORMPLANS, &subs[0]);
	subs[1].buf_addr = table_name;
	subs[1].len_alloc = OCTO_MAX_IDENT; /* reserve 1 byte for null terminator */
	subs[1].len_used = 0;
	subs[2].buf_addr = cache_key;
	subs[2].len_alloc = OCTO_MAX_IDENT;
	subs[2].len_used = 0;
}

/* Advances "subs" to the next ^%ydboctoocto("indexxformplans",table_name,cache_key) node, in $ORDER sequence.
 * Null-terminates "table_name" and "cache_key".
 * Returns YDB_OK, YDB_ERR_NODEEND after the last node, or another YDB_ERR_* status (already reported).
 */
static int next_routine(ydb_buffer_t *octo_global, ydb_buffer_t *subs) {
	int status;

	for (;;) {
		if (subs[1].len_used != 0) {
			status = ydb_subscript_next_s(octo_global, 3, &subs[0], &subs[2]);
			if (status == YDB_OK) {
				subs[2].buf_addr[subs[2].len_used] = '\0';
				return YDB_OK;
			}
			if (status != YDB_ERR_NODEEND) {
				YDB_ERROR_CHECK(status);
				return status;
			}
		}
		status = ydb_subscript_next_s(octo_global, 2, &subs[0], &subs[1]);
		if (status == YDB_ERR_NODEEND)
			return status;
		YDB_ERROR_CHECK(status);
		if (status != YDB_OK)
			return status;
		subs[1].buf_addr[subs[1].len_used] = '\0';
		subs[2].len_used = 0;
	}
}

/* Sets "*missing" to TRUE if the ".m" file named by the "subs" node does not exist, else FALSE.
 * A node deleted meanwhile by a concurrent DROP INDEX counts as not missing, since there is nothing to repair.
 * Returns YDB_OK on success, or a YDB_ERR_* status (already reported) on failure.
 */
static int routine_file_missing(ydb_buffer_t *octo_global, ydb_buffer_t *subs, boolean_t *missing) {
	ydb_buffer_t value_buff;
	char	     filename[OCTO_PATH_MAX];
	int	     status;

	*missing = FALSE;
	OCTO_SET_NULL_TERMINATED_BUFFER(value_buff, filename);
	status = ydb_get_s(octo_global, 3, &subs[0], &value_buff);
	if (status == YDB_ERR_GVUNDEF)
		return YDB_OK;
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return status;
	filename[value_buff.len_used] = '\0';
	*missing = access(filename, F_OK) != 0;
	return YDB_OK;
}

/* Regenerates the stale transform routines of all expression indexes, after a plan-format upgrade.
 * A newer Octo may generate different code for the same expression, so compare the body hash of every routine
 * to see if it's stale. Regenerates each routine once, even when several indexes share it.
 * Stale check is necessary because DISCARD ALL keeps these routines since AIM's trigger on the table
 * needs them on every write (see comments on OCTOLIT_INDEXXFORMPLANS in octo.h).
 *
 * Kills ^%ydboctoocto(OCTOLIT_INDEXXFORMCHECK) only if every routine was regenerated. Otherwise the next process
 * start checks them all again, and warns again about each routine it cannot regenerate.
 *
 * Must run after "auto_upgrade_binary_definition_if_needed()", since it reads the upgraded table definitions.
 * Returns YDB_OK on success and a non-zero (YDB_ERR_* status code or 1) on errors.
 */
static int regenerate_index_expression_routines(void) {
	ydb_buffer_t octo_global, locksub, subs[3], check_subs;
	char	     table_name[OCTO_MAX_IDENT + 1], cache_key[OCTO_MAX_IDENT + 1];
	boolean_t    any_failed;
	int	     status, lock_status;

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	/* Get exclusive lock (same as the one used in "run_query.c" to modify DDL) */
	YDB_LITERAL_TO_BUFFER(OCTOLIT_DDL, &locksub);
	status = ydb_lock_incr_s(TIMEOUT_DDL_EXCLUSIVELOCK, &octo_global, 1, &locksub);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return status;
	any_failed = FALSE;
	init_routine_subs(subs, table_name, cache_key);
	for (;;) {
		status = next_routine(&octo_global, subs);
		if (status != YDB_OK)
			break;
		if (regenerate_routine(table_name, cache_key))
			any_failed = TRUE;
	}
	if (status == YDB_ERR_NODEEND) {
		status = YDB_OK;
		if (!any_failed) {
			YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEXXFORMCHECK, &check_subs);
			status = ydb_delete_s(&octo_global, 1, &check_subs, YDB_DEL_TREE);
			YDB_ERROR_CHECK(status);
		}
	}
	lock_status = ydb_lock_decr_s(&octo_global, 1, &locksub);
	YDB_ERROR_CHECK(lock_status);
	if (status == YDB_OK)
		status = lock_status;
	return status;
}

/* Recreates the transform routine of each expression index whose ".m" file is missing. Runs at every process start.
 *
 * Someone may delete the ".m" files outside Octo, e.g. by clearing the plan directory. Then every write to the
 * table fails with ZLINKFILE, from any process that writes its global, Octo or not.
 * Walks the routines without any lock or parsing, so it costs one "access()" per routine when none is missing.
 * Takes the DDL lock at the first missing file, and re-checks that file under the lock in case a concurrent
 * process already repaired it.
 *
 * Must run after "auto_upgrade_binary_definition_if_needed()", since it reads the upgraded table definitions.
 * Returns YDB_OK on success and a non-zero (YDB_ERR_* status code or 1) on errors.
 */
static int repair_missing_index_expression_routines(void) {
	ydb_buffer_t octo_global, locksub, subs[3];
	char	     table_name[OCTO_MAX_IDENT + 1], cache_key[OCTO_MAX_IDENT + 1];
	boolean_t    locked, missing;
	int	     status, lock_status;

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_DDL, &locksub);
	locked = FALSE;
	init_routine_subs(subs, table_name, cache_key);
	for (;;) {
		status = next_routine(&octo_global, subs);
		if (status != YDB_OK)
			break;
		status = routine_file_missing(&octo_global, subs, &missing);
		if (status != YDB_OK)
			break;
		if (!missing)
			continue;
		if (!locked) {
			/* Get exclusive lock (same as the one used in "run_query.c" to modify DDL) */
			status = ydb_lock_incr_s(TIMEOUT_DDL_EXCLUSIVELOCK, &octo_global, 1, &locksub);
			YDB_ERROR_CHECK(status);
			if (status != YDB_OK)
				break;
			locked = TRUE;
			status = routine_file_missing(&octo_global, subs, &missing);
			if (status != YDB_OK)
				break;
			if (!missing)
				continue;
		}
		regenerate_routine(table_name, cache_key); /* On failure it warns, and the other routines still get repaired */
	}
	if (status == YDB_ERR_NODEEND)
		status = YDB_OK;
	if (locked) {
		lock_status = ydb_lock_decr_s(&octo_global, 1, &locksub);
		YDB_ERROR_CHECK(lock_status);
		if (status == YDB_OK)
			status = lock_status;
	}
	return status;
}

/* Checks the transform routines of all expression indexes at process start, so writes to their tables keep working.
 * After a plan-format upgrade (^%ydboctoocto(OCTOLIT_INDEXXFORMCHECK) is set), regenerates every stale routine.
 * It also refreshes the stored display text of every expression index, in case this Octo prints it differently.
 * Otherwise only recreates routines whose ".m" file is missing, which is cheap enough for every start.
 * A routine that cannot be regenerated only gets a warning, so one bad index does not stop Octo from starting.
 *
 * Must run after "auto_upgrade_binary_definition_if_needed()", since it reads the upgraded table definitions.
 * Returns YDB_OK on success and a non-zero (YDB_ERR_* status code or 1) on errors.
 */
int check_index_expression_routines(void) {
	ydb_buffer_t octo_global, check_subs;
	unsigned int data_ret;
	int	     status;

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEXXFORMCHECK, &check_subs);
	status = ydb_data_s(&octo_global, 1, &check_subs, &data_ret);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return status;
	if (data_ret)
		return regenerate_index_expression_routines();
	return repair_missing_index_expression_routines();
}
