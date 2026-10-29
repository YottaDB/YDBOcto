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
#include <assert.h>
#include <string.h>

#include "octo.h"
#include "octo_types.h"
#include "logical_plan.h"
#include "template_helpers.h"

/* Returns whether a table has a cross reference (i.e. "^%ydbAIMOctoCache(table_name,column_name,"completed?")" is 1). */
boolean_t aim_xref_already_built(const char *table_name, const char *column_name) {
	ydb_buffer_t aim_cache_global, subs[3], value_buff;
	char	     value_buff_str[1];

	YDB_STRING_TO_BUFFER(OCTOLIT_AIM_OCTO_CACHE, &aim_cache_global);
	YDB_STRING_TO_BUFFER((char *)table_name, &subs[0]);
	YDB_STRING_TO_BUFFER((char *)column_name, &subs[1]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_AIM_SUB_COMPLETED, &subs[2]);
	OCTO_SET_BUFFER(value_buff, value_buff_str);
	int status = ydb_get_s(&aim_cache_global, 3, &subs[0], &value_buff);
	if (status != YDB_OK)
		/* GVUNDEF/LVUNDEF means no cross reference -- the expected case for most columns */
		return FALSE;
	return ((value_buff.len_used == 1) && (value_buff_str[0] == '1'));
}

/* Sets "*exists" to TRUE if "^%ydbAIMOctoCache(table_name,column_name,SUBSCRIPT)" exists (has a value and/or a
 * subtree). Returns the ydb_data_s() status. YDB_TP_RESTART is returned unreported, for a ydb_tp_s() callback.
 */
static int check_aim_cache_sub_exists(const char *table_name, const char *column_name, const char *aim_sub, boolean_t *exists) {
	ydb_buffer_t aim_cache_global, subs[3];
	unsigned int data_ret;

	*exists = FALSE;
	YDB_STRING_TO_BUFFER(OCTOLIT_AIM_OCTO_CACHE, &aim_cache_global);
	YDB_STRING_TO_BUFFER((char *)table_name, &subs[0]);
	YDB_STRING_TO_BUFFER((char *)column_name, &subs[1]);
	YDB_STRING_TO_BUFFER((char *)aim_sub, &subs[2]);
	int status = ydb_data_s(&aim_cache_global, 3, &subs[0], &data_ret);
	if (status == YDB_TP_RESTART)
		return status;
	YDB_ERROR_CHECK(status);
	*exists = status == YDB_OK && data_ret != 0;
	return status;
}

/* Returns TRUE if "^%ydbAIMOctoCache(table_name,column_name,SUBSCRIPT)" exists (has a value and/or a subtree). */
static boolean_t aim_cache_sub_exists(const char *table_name, const char *column_name, const char *aim_sub) {
	boolean_t exists;

	check_aim_cache_sub_exists(table_name, column_name, aim_sub, &exists);
	return exists;
}

/* Returns whether "column"'s physical storage global is one of Octo's own catalog/seed tables.
 * That's pg_catalog.*, information_schema.*, and a few other tables that auto_load_octo_seed.c creates.
 */
static boolean_t lp_table_is_octo_catalog_table(SqlTable *table, SqlColumn *column) {
	SqlOptionalKeyword *source_keyword;

	source_keyword = get_keyword(column, OPTIONAL_GLOBAL);
	if (source_keyword == NULL)
		UNPACK_SQL_STATEMENT(source_keyword, table->source, keyword);
	char  *global_name = source_keyword->v->v.value->v.string_literal;
	size_t octo_global_len = strlen(config->global_names.octo);
	/* Uses the same "GLOBAL" resolution lp_generate_xref_plan() and CREATE INDEX use. */
	return (strncmp(global_name, config->global_names.octo, octo_global_len) == 0);
}

/* Builds the auto-index name for "table_name" and "column_name" in "synth_name" (OCTO_MAX_IDENT + 1 bytes).
 * The form is "<table>_<column>_autoindex". Like PostgreSQL's "makeObjectName()", it keeps the label whole.
 * If the name is too long, it trims the longer of the two names, one byte at a time.
 * So each column of a long table still gets a distinct name that shows the column.
 */
static void build_autoindex_name(char *synth_name, const char *table_name, const char *column_name) {
	int avail, table_len, column_len;

	avail = OCTO_MAX_IDENT - (int)strlen("__autoindex"); /* Room left after the two "_" separators and the label */
	table_len = strlen(table_name);
	column_len = strlen(column_name);
	while (table_len + column_len > avail)
		if (table_len > column_len)
			table_len--;
		else
			column_len--;
	/* Back up to the start of a UTF-8 character, so a trim never splits one */
	while (table_len > 0 && (table_name[table_len] & 0xC0) == 0x80)
		table_len--;
	while (column_len > 0 && (column_name[column_len] & 0xC0) == 0x80)
		column_len--;
	snprintf(synth_name, OCTO_MAX_IDENT + 1, "%.*s_%.*s_autoindex", table_len, table_name, column_len, column_name);
}

/* State for "synthesize_autoindex_tp()". It is only read there, so a transaction restart can rerun it safely. */
typedef struct {
	SqlTable  *table;
	SqlColumn *column;
	char	  *table_name, *column_name;
	char	   synth_name[OCTO_MAX_IDENT + 1];
} AutoindexTpParms;

/* Maps a status inside "synthesize_autoindex_tp()" to the value it returns to ydb_tp_s().
 * YDB_OK commits, and YDB_TP_RESTART reruns the transaction. Any other status is an error already reported.
 */
static int autoindex_tp_return(int status) {
	if (status == YDB_OK || status == YDB_TP_RESTART)
		return status;
	return YDB_TP_ROLLBACK;
}

/* The ydb_tp_s() callback of "lp_synthesize_autoindex_catalog_entry()".
 * YottaDB may run it several times, so it checks everything again each time.
 * Every YottaDB call here passes YDB_TP_RESTART back unreported, so YottaDB can rerun it.
 */
static int synthesize_autoindex_tp(void *parm) {
	AutoindexTpParms *p = parm;
	boolean_t	  taken;
	int		  status;

	/* The oid node means another process already gave this column its entry.
	 * An older Octo could leave a saved name with no oid and no catalog entry. Storing an entry here replaces that name.
	 */
	status = check_aim_cache_sub_exists(p->table_name, p->column_name, OCTOLIT_AIM_SUB_XREF_PGCATALOG_OID, &taken);
	if (status != YDB_OK || taken)
		return autoindex_tp_return(status);
	/* If the name is taken, the xref still works, but \d and pg_catalog will not list it */
	status = check_relation_name_in_use(p->synth_name, &taken);
	if (status != YDB_TP_RESTART)
		YDB_ERROR_CHECK(status);
	if (status != YDB_OK || taken)
		return autoindex_tp_return(status);

	long long new_oid;
	char	 *column_display_text = p->column_name;
	boolean_t is_expression = FALSE;

	status = store_index_in_pg_catalog(p->synth_name, p->table, FALSE /* is_unique */, &p->column, &column_display_text,
					   &is_expression, 1, &new_oid);
	if (status != 0)
		return autoindex_tp_return(status);

	ydb_buffer_t aim_cache_global, subs[3], value_buff;
	char	     oid_str[INT64_TO_STRING_MAX];
	int	     oid_len;

	YDB_STRING_TO_BUFFER(OCTOLIT_AIM_OCTO_CACHE, &aim_cache_global);
	YDB_STRING_TO_BUFFER(p->table_name, &subs[0]);
	YDB_STRING_TO_BUFFER(p->column_name, &subs[1]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_AIM_SUB_AUTOINDEX_NAME, &subs[2]);
	YDB_STRING_TO_BUFFER(p->synth_name, &value_buff);
	status = ydb_set_s(&aim_cache_global, 3, &subs[0], &value_buff);
	if (status != YDB_TP_RESTART)
		YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return autoindex_tp_return(status);

	oid_len = snprintf(oid_str, sizeof(oid_str), "%lld", new_oid);
	assert((int)sizeof(oid_str) > oid_len);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_AIM_SUB_XREF_PGCATALOG_OID, &subs[2]);
	value_buff.buf_addr = oid_str;
	value_buff.len_alloc = value_buff.len_used = oid_len;
	status = ydb_set_s(&aim_cache_global, 3, &subs[0], &value_buff);
	if (status != YDB_TP_RESTART)
		YDB_ERROR_CHECK(status);
	return autoindex_tp_return(status);
}

/* Give an AIM xref a synthesized, collision-checked display name and pg_catalog entry.
 * The same name is used for both octo and rocto. The name is stored in:
 *   - "^%ydbAIMOctoCache(table,column,"autoindex_name")" -- native Octo's own "\d tablename" display name for this
 *     xref (see "describe_table_or_view_name.c").
 *   - "^%ydbAIMOctoCache(table,column,"xref_pgcatalog_oid")" -- the pg_class/pg_index oid ROcto's "\d" needs for
 *     the same xref (see "store_index_in_pg_catalog.c").
 * This runs after an AIM xref is freshly built, or after adopting one.
 * Does nothing if its "already done" node exists (cheap).
 */
static void lp_synthesize_autoindex_catalog_entry(SqlTable *table, SqlColumn *column) {
	SqlValue	*table_name_val, *column_name_val;
	AutoindexTpParms parms;
	int		 status;

	UNPACK_SQL_STATEMENT(table_name_val, table->tableName, value);
	UNPACK_SQL_STATEMENT(column_name_val, column->columnName, value);
	parms.table = table;
	parms.column = column;
	parms.table_name = table_name_val->v.reference;
	parms.column_name = column_name_val->v.reference;
	if (aim_cache_sub_exists(parms.table_name, parms.column_name, OCTOLIT_INDEX_COUNT))
		/* Already owned by a CREATE INDEX object so already has a real name and catalog entry */
		return;
	/* The usual case: this column already has its entry. Skip the transaction, which checks again anyway. */
	if (aim_cache_sub_exists(parms.table_name, parms.column_name, OCTOLIT_AIM_SUB_XREF_PGCATALOG_OID))
		return;

	build_autoindex_name(parms.synth_name, parms.table_name, parms.column_name);
	/* Several SELECTs can plan at once, since they hold only the shared DDL lock. So two processes could both find
	 * this column unnamed, or two columns could both find their shared name free. A transaction makes the checks and
	 * stores atomic. The process that commits second restarts, sees the first one's nodes, and stores nothing.
	 * A crash part way through leaves nothing behind either.
	 */
	status = ydb_tp_s(synthesize_autoindex_tp, &parms, NULL, 0, NULL);
	if (status != YDB_TP_ROLLBACK)
		YDB_ERROR_CHECK(status);
}

/* Replaces the keys of the table "table_alias" in the LP_KEYS list of "plan" with a cross reference key on the non-key
 * column "column_alias" followed by the table's primary key columns (which are then advanced from the cross reference).
 * For a primary key column (YDBOcto#660) the cross reference key takes that column's place, and the other primary key
 * columns follow it (see "get_key_column_xref_advance_keys()").
 * It also replaces the table in the LP_TABLE_JOIN list with the plan that builds the cross reference
 * (see "lp_generate_xref_keys()").
 *
 * Returns the new cross reference key (of type LP_KEY_ADVANCE), or NULL if the column cannot be cross referenced, in
 * which case "plan" is left untouched. With "autoindex" off, a column is cross referenced only if its AIM cross reference
 * is already built (e.g. by CREATE INDEX). A new cross reference also gets an auto-index name and pg_catalog entry, so
 * that "\d" and ROcto's pg_catalog list it.
 *
 * Callers are "lp_optimize_where_multi_equals_ands_helper()" (a WHERE/ON condition on the column, which then fixes the
 * returned key) and "lp_optimize_order_by()" (an ORDER BY on the column, which walks the returned key, YDBOcto#1160).
 *
 * If "index_expression_match" is non-NULL, the key is instead on the cross reference of an expression index on the column.
 * "match_index_expressions()" already checked that this cross reference is built and catalogued, so no check is done here.
 */
SqlKey *lp_insert_xref_key(LogicalPlan *plan, SqlTable *table, SqlColumnAlias *column_alias, SqlTableAlias *table_alias,
			   SqlIndexExpressionMatch *index_expression_match) {
	LogicalPlan *first_key, *before_first_key, *last_key, *before_last_key, *xref_keys, *generated_xref_keys, *t;
	SqlColumn   *column;
	SqlKey	    *key;
	char	    *routine;

	UNPACK_SQL_STATEMENT(column, column_alias->column, column);
	routine = (index_expression_match != NULL) ? index_expression_match->routine : NULL;
	if (!config->autoindex && routine == NULL) {
		SqlValue *table_name, *column_name;

		UNPACK_SQL_STATEMENT(table_name, table->tableName, value);
		UNPACK_SQL_STATEMENT(column_name, column->columnName, value);
		if (!aim_xref_already_built(table_name->v.reference, column_name->v.reference))
			return NULL;
	}
	generated_xref_keys = lp_generate_xref_keys(plan, table, column_alias, table_alias, routine);
	if (NULL == generated_xref_keys) {
		/* The column cannot be cross referenced (e.g. an EXTRACT column, or a global mapping the cross reference
		 * cannot walk). "lp_generate_xref_keys()" has not touched the plan in that case.
		 */
		return NULL;
	}

	// Remove all keys for the table alias
	before_first_key = lp_get_criteria(plan);
	first_key = lp_get_keys(plan);
	do {
		GET_LP(t, first_key, 0, LP_KEY);
		if (t->v.lp_key.key->unique_id == table_alias->unique_id) {
			break;
		}
		/* Both callers know that the table has keys in LP_KEYS, so the end of LP_KEYS is never reached before them */
		assert(NULL != first_key->v.lp_default.operand[1]);
		before_first_key = first_key;
		GET_LP(first_key, first_key, 1, LP_KEYS);
	} while (TRUE);
	// Find the last key
	last_key = first_key;
	before_last_key = first_key;
	do {
		GET_LP(t, last_key, 0, LP_KEY);
		if (t->v.lp_key.key->unique_id != table_alias->unique_id) {
			break;
		}
		before_last_key = last_key;
		if (NULL == last_key->v.lp_default.operand[1]) {
			break;
		}
		GET_LP(last_key, last_key, 1, LP_KEYS);
	} while (TRUE);
	/* Insert the generated keys in place of the table's keys: the cross reference key of the column first (YDBOcto#660
	 * for a primary key column), then the keys advanced from it.
	 */
	key = generated_xref_keys->v.lp_default.operand[0]->v.lp_key.key;
	assert(key->is_cross_reference_key);
	if (routine != NULL) {
		key->index_column_expression_routine = routine;
		key->index_column_expression_is_string = index_expression_match->is_string;
	}
	if (LP_CRITERIA == before_first_key->type) {
		before_first_key->v.lp_default.operand[0] = generated_xref_keys;
	} else {
		before_first_key->v.lp_default.operand[1] = generated_xref_keys;
	}
	/* Note: It is possible the primary key for the table comprises of multiple columns in which case
	 * we need to scan down the xref_keys list (through v.operand[1]) until we hit the end, i.e. we
	 * cannot assume there is only one column comprising the primary key. Hence the for loop below.
	 */
	for (xref_keys = generated_xref_keys; NULL != xref_keys->v.lp_default.operand[1];
	     xref_keys = xref_keys->v.lp_default.operand[1])
		;
	if (NULL != before_last_key->v.lp_default.operand[1]) {
		xref_keys->v.lp_default.operand[1] = before_last_key->v.lp_default.operand[1];
	}
	/* Octo's own pg_catalog/information_schema tables are ordinary GLOBAL-backed tables too,
	 * but should not show as indexes in "\d pg_class" or ROcto's pg_catalog. So suppress them.
	 */
	if (routine == NULL && !lp_table_is_octo_catalog_table(table, column))
		lp_synthesize_autoindex_catalog_entry(table, column);
	return key;
}
