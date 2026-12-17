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
#include <stdlib.h>
#include <string.h>

#include "octo.h"
#include "octo_types.h"

/* An expression can call only this many functions and still match an index. Real index expressions call far fewer. */
#define MAX_INDEX_EXPRESSION_FUNCTIONS 32

/* What "is_index_expression_candidate()" found in a candidate expression */
typedef struct CandidateState {
	SqlStatement *column_alias_stmt; /* The one column the expression reads, or NULL if none yet */
	SqlFunction  *functions[MAX_INDEX_EXPRESSION_FUNCTIONS];
	int	      num_functions;
} CandidateState;

/* Test if an expression could be that of an expression index
 *
 * Returns TRUE if "stmt" could be the expression of an expression index. It must read exactly one column of one base
 * table, through one table alias, and hold no subquery, aggregate, "$n" parameter or date/time literal.
 * A date/time literal reads differently under different "datestyle" values, which its display text cannot show.
 * Accepts only node types "walk_index_expression_leaves()" handles, since the display text is built with it.
 * Fills "state" with the column and the resolved functions it calls, in order.
 */
static boolean_t is_index_expression_candidate(SqlStatement *stmt, CandidateState *state) {
	if (stmt == NULL)
		return TRUE;
	switch (stmt->type) {
	case value_STATEMENT:;
		SqlValue *value;

		UNPACK_SQL_STATEMENT(value, stmt, value);
		switch (value->type) {
		case CALCULATED_VALUE:
			return is_index_expression_candidate(value->v.calculated, state);
		case COERCE_TYPE:
			return is_index_expression_candidate(value->v.coerce_target, state);
		case FUNCTION_NAME:
		case BOOLEAN_VALUE:
		case NUMERIC_LITERAL:
		case INTEGER_LITERAL:
		case STRING_LITERAL:
		case NUL_VALUE:
			return TRUE;
		default:
			/* A "$n" parameter, a date/time literal, or anything a qualified query should not hold */
			return FALSE;
		}
	case column_alias_STATEMENT:;
		SqlColumnAlias *column_alias, *first_column_alias;
		SqlTableAlias  *table_alias;

		UNPACK_SQL_STATEMENT(column_alias, stmt, column_alias);
		if (column_alias->column->type != column_STATEMENT)
			return FALSE; /* A column of a subquery, or "table.*" */
		UNPACK_SQL_STATEMENT(table_alias, column_alias->table_alias_stmt, table_alias);
		if (table_alias->table->type != create_table_STATEMENT)
			return FALSE;
		if (state->column_alias_stmt == NULL) {
			state->column_alias_stmt = stmt;
			return TRUE;
		}
		UNPACK_SQL_STATEMENT(first_column_alias, state->column_alias_stmt, column_alias);
		return first_column_alias->column->v.column == column_alias->column->v.column
		       && first_column_alias->table_alias_stmt->v.table_alias == table_alias;
	case binary_STATEMENT:;
		SqlBinaryOperation *binary;

		UNPACK_SQL_STATEMENT(binary, stmt, binary);
		return is_index_expression_candidate(binary->operands[0], state)
		       && is_index_expression_candidate(binary->operands[1], state);
	case unary_STATEMENT:
		return is_index_expression_candidate(stmt->v.unary->operand, state);
	case function_call_STATEMENT:;
		SqlFunctionCall *fc;

		UNPACK_SQL_STATEMENT(fc, stmt, function_call);
		if (state->num_functions == MAX_INDEX_EXPRESSION_FUNCTIONS)
			return FALSE;
		UNPACK_SQL_STATEMENT(state->functions[state->num_functions], fc->function_schema, create_function);
		state->num_functions++;
		return is_index_expression_candidate(fc->parameters, state);
	case coalesce_STATEMENT:
		return is_index_expression_candidate(stmt->v.coalesce->arguments, state);
	case greatest_STATEMENT:
		return is_index_expression_candidate(stmt->v.greatest->arguments, state);
	case least_STATEMENT:
		return is_index_expression_candidate(stmt->v.least->arguments, state);
	case null_if_STATEMENT:
		return is_index_expression_candidate(stmt->v.null_if->left, state)
		       && is_index_expression_candidate(stmt->v.null_if->right, state);
	case cas_STATEMENT:;
		SqlCaseStatement *cas;

		UNPACK_SQL_STATEMENT(cas, stmt, cas);
		return is_index_expression_candidate(cas->value, state) && is_index_expression_candidate(cas->branches, state)
		       && is_index_expression_candidate(cas->optional_else, state);
	case cas_branch_STATEMENT:;
		SqlCaseBranchStatement *cas_branch, *cur_branch;

		UNPACK_SQL_STATEMENT(cas_branch, stmt, cas_branch);
		cur_branch = cas_branch;
		do {
			if (!is_index_expression_candidate(cur_branch->condition, state)
			    || !is_index_expression_candidate(cur_branch->value, state))
				return FALSE;
			cur_branch = cur_branch->next;
		} while (cur_branch != cas_branch);
		return TRUE;
	case column_list_STATEMENT:;
		SqlColumnList *column_list, *cur_column_list;

		UNPACK_SQL_STATEMENT(column_list, stmt, column_list);
		cur_column_list = column_list;
		do {
			if (!is_index_expression_candidate(cur_column_list->value, state))
				return FALSE;
			cur_column_list = cur_column_list->next;
		} while (cur_column_list != column_list);
		return TRUE;
	default:
		/* A subquery, aggregate, array or anything else an index expression cannot hold */
		return FALSE;
	}
}

/* Returns TRUE if "stmt" is a literal or "$n" parameter, which a cross-reference key can be fixed to */
static boolean_t is_key_fixing_value(SqlStatement *stmt) {
	if (stmt->type != value_STATEMENT)
		return FALSE;
	switch (stmt->v.value->type) {
	case STRING_LITERAL:
	case INTEGER_LITERAL:
	case NUMERIC_LITERAL:
	case PARAMETER_VALUE:
		return TRUE;
	default:
		return FALSE;
	}
}

/* Test if "stmt" is a value that the key of an "=" can be fixed to.
 *
 * That is a literal or "$n" parameter, with or without a sign before it. The parser makes "-0.25" a unary minus of the
 * literal 0.25, and "+7" a unary plus of the literal 7. "lp_optimize_where_multi_equals_ands()" takes such a sign before a
 * value as a value for a plain column (YDBOcto#1020), so an expression index does the same. A sign before anything else
 * (e.g. "-n") is not a value. An element of an IN list cannot have a sign, for a plain column either.
 */
static boolean_t is_signed_key_fixing_value(SqlStatement *stmt) {
	SqlUnaryOperation *unary;

	if (unary_STATEMENT != stmt->type)
		return is_key_fixing_value(stmt);

	UNPACK_SQL_STATEMENT(unary, stmt, unary);
	if ((NEGATIVE != unary->operation) && (FORCE_NUM != unary->operation))
		return FALSE; /* e.g. NOT: the plan computes no single value to look up */

	return is_key_fixing_value(unary->operand);
}

/* Test if an index depends on every function of an expression
 *
 * Sets "*uses" to TRUE if index "index_name" depends on every function in "state", else FALSE.
 * This guards against a display text match on functions with the same name but a different definition.
 * E.g. a CREATE FUNCTION may add an overload that a query now picks over the one the index calls.
 * Returns YDB_OK on success, or a YDB_ERR_* status (already reported) on failure.
 */
static int index_uses_functions(char *index_name, CandidateState *state, boolean_t *uses) {
	ydb_buffer_t octo_global, subs[5];
	unsigned int data_ret;
	int	     status;

	*uses = FALSE;
	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEXDEPENDENCY, &subs[0]);
	YDB_STRING_TO_BUFFER(index_name, &subs[1]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_FUNCTIONS, &subs[2]);
	for (int i = 0; i < state->num_functions; i++) {
		/* ^%ydboctoocto("indexdependency",index_name,"functions",function_name,function_hash) */
		YDB_STRING_TO_BUFFER(state->functions[i]->function_name->v.value->v.string_literal, &subs[3]);
		YDB_STRING_TO_BUFFER(state->functions[i]->function_hash->v.value->v.string_literal, &subs[4]);
		status = ydb_data_s(&octo_global, 5, &subs[0], &data_ret);
		YDB_ERROR_CHECK(status);
		if (status != YDB_OK)
			return status;
		if (data_ret == 0)
			return YDB_OK;
	}
	*uses = TRUE;
	return YDB_OK;
}

/* Find the expression index element on a table with a given display text
 *
 * Finds an expression index element on "table_name" whose stored display text is "display_text".
 * Walks ^%ydboctoocto("tableindexdependency",table_name,*) in index name order, so the first match wins.
 * That keeps plans stable when several indexes match, e.g. two spellings of one expression.
 * The element's AIM cross reference must be built. A query never builds an expression index.
 * On a match, sets "*found" to TRUE and copies the element's routine name to "routine" (OCTO_MAX_IDENT + 1 bytes).
 * Returns YDB_OK on success, or a YDB_ERR_* status (already reported) on failure.
 */
static int find_matching_index(char *table_name, char *display_text, CandidateState *state, char *routine, boolean_t *found) {
	ydb_buffer_t octo_global, subs[3];
	char	     index_name[OCTO_MAX_IDENT + 1];
	boolean_t    uses;
	int	     status;

	*found = FALSE;
	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_TABLEINDEXDEPENDENCY, &subs[0]);
	YDB_STRING_TO_BUFFER(table_name, &subs[1]);
	subs[2].buf_addr = index_name;
	subs[2].len_alloc = OCTO_MAX_IDENT; /* reserve 1 byte for null terminator */
	subs[2].len_used = 0;
	IndexDefinition index_defn;
	for (;;) {
		status = ydb_subscript_next_s(&octo_global, 3, &subs[0], &subs[2]);
		if (status == YDB_ERR_NODEEND) {
			status = YDB_OK;
			break;
		}
		YDB_ERROR_CHECK(status);
		if (status != YDB_OK)
			break;
		index_name[subs[2].len_used] = '\0';
		if (!find_index(index_name, &index_defn))
			continue;
		for (int col = 0; col < index_defn.num_columns; col++) {
			/* A plain column element's cache key is its own name. An expression element's is its routine name. */
			if (strcmp(index_defn.cache_keys[col], index_defn.column_names[col]) == 0)
				continue;
			if (strcmp(index_defn.column_names[col], display_text) != 0)
				continue;
			if (!aim_xref_already_built(table_name, index_defn.cache_keys[col]))
				continue;
			status = index_uses_functions(index_name, state, &uses);
			if (status != YDB_OK)
				break;
			if (!uses)
				continue;
			strcpy(routine, index_defn.cache_keys[col]);
			*found = TRUE;
			break;
		}
		if (status != YDB_OK || *found)
			break;
	}
	return status;
}

/* Test if a table has any index
 *
 * Sets "*has_index" to TRUE if ^%ydboctoocto("tableindexdependency",table_name) lists any index, else FALSE.
 * This spares a query on a table with no index the cost of building display text for each comparison.
 * Returns YDB_OK on success, or a YDB_ERR_* status (already reported) on failure.
 */
static int table_has_index(char *table_name, boolean_t *has_index) {
	ydb_buffer_t octo_global, subs[2];
	unsigned int data_ret;
	int	     status;

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_TABLEINDEXDEPENDENCY, &subs[0]);
	YDB_STRING_TO_BUFFER(table_name, &subs[1]);
	status = ydb_data_s(&octo_global, 2, &subs[0], &data_ret);
	YDB_ERROR_CHECK(status);
	*has_index = (status == YDB_OK) && (data_ret != 0);
	return status;
}

/* Test if what a LIKE or ILIKE matches is a column, or an expression of one column
 *
 * "left" is the left operand of the LIKE or ILIKE: in "upper(c) LIKE 'SMI%'", it is "upper(c)". Returns TRUE if it is
 * a column, or an expression that reads exactly one column of one base table. Type check then makes the LIKE a LIKE
 * prefix operation (see "get_like_prefix_operation()"), which may walk a cross reference over the prefix of the pattern.
 * Only an expression index can serve such an expression (see "is_index_expression_candidate()"). Any other left
 * operand, e.g. "v || w", keeps the LIKE and its plan as they are.
 * No index is needed here. Without one, the prefix operation is a cheaper per-row check (YDBOcto#1189).
 * A bound pattern ("upper(c) LIKE $1") is planned again at each Bind, as for a column. So a statement prepared before
 * CREATE INDEX uses the index from its next Bind.
 */
boolean_t is_like_prefix_candidate(SqlStatement *left) {
	CandidateState state;

	if (left->type == column_alias_STATEMENT)
		return TRUE; /* A column, whose own cross reference can serve the LIKE */
	memset(&state, 0, sizeof(state));
	return is_index_expression_candidate(left, &state) && state.column_alias_stmt != NULL;
}

/* Replace a column alias leaf with a column reference
 *
 * "walk_index_expression_leaves()" visitor. Replaces a column alias leaf with a COLUMN_REFERENCE to the column, as in
 * the CREATE INDEX text, so "get_index_expression_result_type()" can type-check the expression against the table.
 */
static void column_alias_to_column_reference(SqlStatement **leaf_ptr, void *column) {
	SqlValue *column_name;

	if ((*leaf_ptr)->type != column_alias_STATEMENT)
		return;
	UNPACK_SQL_STATEMENT(column_name, ((SqlColumn *)column)->columnName, value);
	SQL_VALUE_STATEMENT(*leaf_ptr, COLUMN_REFERENCE, column_name->v.reference);
}

/* Match a comparison with an expression index
 *
 * Tries to match the comparison "binary" ("expr = value", "expr IN (...)", "expr IS NULL" or "expr LIKE 'prefix%'") with an
 * expression index. On a match, sets "binary->index_expression_match". For "=" only, it also swaps "value = expr" to
 * "expr = value". So the expression is always operand[0]. A comparison that does not match stays as it was.
 * A LIKE or ILIKE matches only if type check made it a LIKE prefix operation that walks a cross reference over its prefix
 * (see "get_like_prefix_operation()"), and only on a string expression. It must already have the expression on the
 * left: LIKE is not symmetric, so "'SMI%' LIKE upper(c)" is not swapped, and does not match.
 * A bound pattern ("$1") is still a plain LIKE at Parse, so it first matches when Bind plans the query again.
 *
 * The match key is the canonical display text of "expr" from "get_index_expression_display_text()". CREATE INDEX stores
 * the same text per expression element, and "\d tablename" shows it. So "UPPER( n.firstName )" matches an index on
 * "upper(firstname)". No hash is involved: the text keeps every literal, so "substr(c,1,3)" never matches "substr(c,1,4)".
 * Returns 0 on success (match or not) or 1 on failure (an ERROR will already have been issued).
 */
static int match_comparison(SqlBinaryOperation *binary) {
	SqlStatement   *expr, *expr_copy;
	SqlColumnAlias *column_alias;
	SqlColumn      *column;
	SqlTable       *table;
	SqlValue       *table_name;
	CandidateState	state;
	SqlValueType	result_type;
	char	       *display_text, routine[OCTO_MAX_IDENT + 1];
	boolean_t	found, has_index, swap_operands, is_like_prefix;
	int		status;

	swap_operands = FALSE;
	is_like_prefix = FALSE;
	switch (binary->operation) {
	case BOOLEAN_EQUALS:
		if (!is_signed_key_fixing_value(binary->operands[1])) {
			if (!is_signed_key_fixing_value(binary->operands[0]))
				return 0;
			swap_operands = TRUE;
		}
		break;
	case BOOLEAN_IN:;
		SqlColumnList *start_cl, *cur_cl;

		if (binary->operands[1]->type != column_list_STATEMENT)
			return 0; /* "expr IN (subquery)" */
		UNPACK_SQL_STATEMENT(start_cl, binary->operands[1], column_list);
		cur_cl = start_cl;
		do {
			if (!is_key_fixing_value(cur_cl->value))
				return 0;
			cur_cl = cur_cl->next;
		} while (cur_cl != start_cl);
		break;
	case BOOLEAN_IS:
		if (binary->operands[1]->type != value_STATEMENT || !IS_NUL_VALUE(binary->operands[1]->v.value->type))
			return 0; /* "expr IS TRUE" etc. */
		break;
	case BOOLEAN_REGEX_SENSITIVE_LIKE_PREFIX_ONLY:
	case BOOLEAN_REGEX_SENSITIVE_LIKE_PREFIX:
	case BOOLEAN_REGEX_INSENSITIVE_LIKE_PREFIX:
	case BOOLEAN_REGEX_INSENSITIVE_LIKE_PREFIX_WALK:
		/* Not BOOLEAN_REGEX_INSENSITIVE_LIKE_PREFIX_ONLY (e.g. ILIKE 'pat%'): it has no prefix to walk.
		 * Type check makes a prefix operation only for a string literal or a bound "$n" pattern (see
		 * "get_like_prefix_operation()"), so the pattern can always fix a key.
		 */
		assert(is_key_fixing_value(binary->operands[1]));
		is_like_prefix = TRUE;
		break;
	default:
		return 0;
	}
	expr = binary->operands[swap_operands ? 1 : 0];
	if (expr->type == column_alias_STATEMENT)
		return 0; /* A plain column: "lp_optimize_where_multi_equals_ands()" finds its cross reference itself */
	memset(&state, 0, sizeof(state));
	if (!is_index_expression_candidate(expr, &state) || state.column_alias_stmt == NULL)
		return 0;
	UNPACK_SQL_STATEMENT(column_alias, state.column_alias_stmt, column_alias);
	UNPACK_SQL_STATEMENT(column, column_alias->column, column);
	UNPACK_SQL_STATEMENT(table, column_alias->table_alias_stmt->v.table_alias->table, create_table);
	UNPACK_SQL_STATEMENT(table_name, table->tableName, value);
	status = table_has_index(table_name->v.reference, &has_index);
	if (status != YDB_OK)
		return 1;
	if (!has_index)
		return 0;

	display_text = get_index_expression_display_text(expr, column);
	if (display_text == NULL)
		return 1;
	status = find_matching_index(table_name->v.reference, display_text, &state, routine, &found);
	if (status != YDB_OK)
		return 1;
	if (!found)
		return 0;

	/* Read the AIM subscripts the way the routine stores them, by result type. Type-check a copy, as CREATE INDEX did. */
	expr_copy = copy_sql_statement(expr);
	walk_index_expression_leaves(&expr_copy, column_alias_to_column_reference, column);
	if (get_index_expression_result_type(expr_copy, table, &result_type))
		return 1;
	if (result_type != STRING_LITERAL && result_type != INTEGER_LITERAL && result_type != NUMERIC_LITERAL) {
		assert(FALSE); /* CREATE INDEX rejects other result types */
		return 0;
	}
	/* Only a "#"_value string cross reference keeps the values that share a prefix together. Type check rejects a LIKE on
	 * a numeric expression (ERR_TYPE_NOT_COMPATIBLE), so a LIKE prefix always has a string expression here.
	 */
	assert(!is_like_prefix || result_type == STRING_LITERAL);
	UNUSED(is_like_prefix); /* Avoids [-Wunused-but-set-variable] in a build without asserts */

	SqlIndexExpressionMatch *match;
	size_t			 routine_len;

	OCTO_CMALLOC_STRUCT(match, SqlIndexExpressionMatch);
	routine_len = strlen(routine);
	match->routine = octo_cmalloc(memory_chunks, routine_len + 1);
	memcpy(match->routine, routine, routine_len + 1);
	match->column_alias_stmt = state.column_alias_stmt;
	match->is_string = result_type == STRING_LITERAL;
	if (swap_operands) {
		binary->operands[1] = binary->operands[0];
		binary->operands[0] = expr;
	}
	binary->index_expression_match = match;
	return 0;
}

static int match_in_statement(SqlStatement *stmt, boolean_t and_chained);

/* Calls "match_in_statement()" on each table and ON condition of the join list "join_stmt" */
static int match_in_join_list(SqlStatement *join_stmt) {
	SqlJoin *start_join, *cur_join;

	if (join_stmt == NULL)
		return 0;
	UNPACK_SQL_STATEMENT(start_join, join_stmt, join);
	cur_join = start_join;
	do {
		if (match_in_statement(cur_join->value, FALSE) || match_in_statement(cur_join->condition, TRUE))
			return 1;
		cur_join = cur_join->next;
	} while (cur_join != start_join);
	return 0;
}

/* Calls "match_in_statement()" on each column of the SqlColumnListAlias list "cla_stmt", e.g. a SELECT column list */
static int match_in_column_list_alias(SqlStatement *cla_stmt) {
	SqlColumnListAlias *start_cla, *cur_cla;

	if (cla_stmt == NULL)
		return 0;
	UNPACK_SQL_STATEMENT(start_cla, cla_stmt, column_list_alias);
	cur_cla = start_cla;
	do {
		if (match_in_statement(cur_cla->column_list, FALSE))
			return 1;
		cur_cla = cur_cla->next;
	} while (cur_cla != start_cla);
	return 0;
}

/* Match the comparisons of a statement with expression indexes
 *
 * Walks "stmt" for comparisons to match with an expression index (see "match_comparison()"), and for subqueries.
 * "and_chained" is TRUE while "stmt" is a WHERE or ON condition, or one of the terms it ANDs together. Only a comparison
 * there can fix a key, since no OR or NOT above it lets other rows through. So only those are matched.
 * A view's own query is never walked: its tree is shared and cached.
 * Returns 0 on success or 1 on failure (an ERROR will already have been issued).
 */
static int match_in_statement(SqlStatement *stmt, boolean_t and_chained) {
	if (stmt == NULL)
		return 0;
	switch (stmt->type) {
	case table_alias_STATEMENT:;
		SqlTableAlias *table_alias;

		UNPACK_SQL_STATEMENT(table_alias, stmt, table_alias);
		switch (table_alias->table->type) {
		case select_STATEMENT:;
			SqlSelectStatement *select;

			UNPACK_SQL_STATEMENT(select, table_alias->table, select);
			if (match_in_join_list(select->table_list) || match_in_statement(select->where_expression, TRUE)
			    || match_in_column_list_alias(select->select_list)
			    || match_in_statement(select->having_expression, FALSE)
			    || match_in_column_list_alias(select->order_by_expression))
				return 1;
			break;
		case table_value_STATEMENT:;
			SqlRowValue *start_row_value, *row_value;

			UNPACK_SQL_STATEMENT(start_row_value, table_alias->table->v.table_value->row_value_stmt, row_value);
			row_value = start_row_value;
			do {
				if (match_in_statement(row_value->value_list, FALSE))
					return 1;
				row_value = row_value->next;
			} while (row_value != start_row_value);
			break;
		default:
			/* A table or view */
			break;
		}
		break;
	case set_operation_STATEMENT:
		if (match_in_statement(stmt->v.set_operation->operand[0], FALSE)
		    || match_in_statement(stmt->v.set_operation->operand[1], FALSE))
			return 1;
		break;
	case insert_STATEMENT:
		return match_in_statement(stmt->v.insert->src_table_alias_stmt, FALSE);
	case delete_from_STATEMENT:
		return match_in_join_list(stmt->v.delete_from->src_join)
		       || match_in_statement(stmt->v.delete_from->where_clause, TRUE);
	case update_STATEMENT:;
		SqlUpdateStatement   *update;
		SqlUpdateColumnValue *start_ucv, *ucv;

		UNPACK_SQL_STATEMENT(update, stmt, update);
		if (match_in_join_list(update->src_join) || match_in_statement(update->where_clause, TRUE))
			return 1;
		start_ucv = update->col_value_list;
		ucv = start_ucv;
		do {
			if (match_in_statement(ucv->col_value, FALSE))
				return 1;
			ucv = ucv->next;
		} while (ucv != start_ucv);
		break;
	case binary_STATEMENT:;
		SqlBinaryOperation *binary;

		UNPACK_SQL_STATEMENT(binary, stmt, binary);
		if (and_chained && binary->operation == BOOLEAN_AND)
			return match_in_statement(binary->operands[0], TRUE) || match_in_statement(binary->operands[1], TRUE);
		binary->index_expression_match = NULL;
		if (and_chained && match_comparison(binary))
			return 1;
		return match_in_statement(binary->operands[0], FALSE) || match_in_statement(binary->operands[1], FALSE);
	case value_STATEMENT:;
		SqlValue *value;

		UNPACK_SQL_STATEMENT(value, stmt, value);
		if (value->type == CALCULATED_VALUE)
			return match_in_statement(value->v.calculated, FALSE);
		if (value->type == COERCE_TYPE)
			return match_in_statement(value->v.coerce_target, FALSE);
		break;
	case unary_STATEMENT:
		return match_in_statement(stmt->v.unary->operand, FALSE);
	case array_STATEMENT:
		return match_in_statement(stmt->v.array->argument, FALSE);
	case aggregate_function_STATEMENT:
		return match_in_statement(stmt->v.aggregate_function->parameter, FALSE);
	case function_call_STATEMENT:
		return match_in_statement(stmt->v.function_call->parameters, FALSE);
	case coalesce_STATEMENT:
		return match_in_statement(stmt->v.coalesce->arguments, FALSE);
	case greatest_STATEMENT:
		return match_in_statement(stmt->v.greatest->arguments, FALSE);
	case least_STATEMENT:
		return match_in_statement(stmt->v.least->arguments, FALSE);
	case null_if_STATEMENT:
		return match_in_statement(stmt->v.null_if->left, FALSE) || match_in_statement(stmt->v.null_if->right, FALSE);
	case cas_STATEMENT:;
		SqlCaseStatement *cas;

		UNPACK_SQL_STATEMENT(cas, stmt, cas);
		return match_in_statement(cas->value, FALSE) || match_in_statement(cas->branches, FALSE)
		       || match_in_statement(cas->optional_else, FALSE);
	case cas_branch_STATEMENT:;
		SqlCaseBranchStatement *cas_branch, *cur_branch;

		UNPACK_SQL_STATEMENT(cas_branch, stmt, cas_branch);
		cur_branch = cas_branch;
		do {
			if (match_in_statement(cur_branch->condition, FALSE) || match_in_statement(cur_branch->value, FALSE))
				return 1;
			cur_branch = cur_branch->next;
		} while (cur_branch != cas_branch);
		break;
	case column_list_STATEMENT:;
		SqlColumnList *column_list, *cur_column_list;

		UNPACK_SQL_STATEMENT(column_list, stmt, column_list);
		cur_column_list = column_list;
		do {
			if (match_in_statement(cur_column_list->value, FALSE))
				return 1;
			cur_column_list = cur_column_list->next;
		} while (cur_column_list != column_list);
		break;
	default:
		/* A column reference or other leaf. A column alias is not followed, since it can point back up the tree. */
		break;
	}
	return 0;
}

/* Finds each comparison in the query "stmt" that can read an expression index, and records that index in the
 * comparison's "index_expression_match". See "match_comparison()".
 * Must run after qualification, and before the query plan hash, which includes each match.
 * Then a query that reads an index can't share a cached plan with one that doesn't, even if they differ only in
 * literals, e.g. "substr(c,1,3) = 'ZER'" and "substr(c,1,4) = 'ZERO'".
 * "lp_generate_where()" and "lp_optimize_where_multi_equals_ands()" then fix a key of the index's cross reference.
 * Returns 0 on success or 1 on failure (an ERROR will already have been issued).
 */
int match_index_expressions(SqlStatement *stmt) { return match_in_statement(stmt, FALSE); }
