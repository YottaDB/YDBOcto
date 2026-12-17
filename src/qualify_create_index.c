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
#include "octo_type_check.h"

/* Tracks, across the whole expression subtree of one CREATE INDEX list element, the single distinct
 * column referenced so far. AIM's transform-function mechanism can only ever watch one column, so an
 * expression that reads a second distinct column (or none at all) is out of scope -- see
 * "qualify_create_index_expression()" below.
 */
typedef struct QualifyCreateIndexState {
	SqlColumn *column;	  /* The one distinct column found so far in this expression, or NULL if none yet */
	boolean_t  multiple_seen; /* TRUE once a second distinct column has been seen */
} QualifyCreateIndexState;

/* Walk a CREATE INDEX expression, and reject what an index expression cannot hold */
static int qualify_create_index_expression_helper(SqlStatement *stmt, SqlTable *table, QualifyCreateIndexState *state) {
	int result;

	result = 0;
	if (stmt == NULL)
		return result;
	switch (stmt->type) {
	case aggregate_function_STATEMENT:;
		/* Aggregate functions are not allowed in an index expression. Issue error. */
		SqlAggregateFunction *af;

		ERROR(ERR_EXPRESSION_NO_AGGREGATE, NULL);
		UNPACK_SQL_STATEMENT(af, stmt, aggregate_function);
		yyerror(&af->parameter->loc, NULL, NULL, NULL, NULL, NULL);
		result = 1;
		break;
	case table_alias_STATEMENT:
	case set_operation_STATEMENT:
		/* Subqueries are not allowed in an index expression. Issue error. */
		ERROR(ERR_EXPRESSION_NO_SUBQUERY, NULL);
		yyerror(&stmt->loc, NULL, NULL, NULL, NULL, NULL);
		result = 1;
		break;
	case value_STATEMENT:;
		SqlValue *value;

		UNPACK_SQL_STATEMENT(value, stmt, value);
		switch (value->type) {
		case CALCULATED_VALUE:
			/* This is a function call */
			result = qualify_create_index_expression_helper(value->v.calculated, table, state);
			break;
		case COERCE_TYPE:
			result = qualify_create_index_expression_helper(value->v.coerce_target, table, state);
			break;
		case COLUMN_REFERENCE:;
			/* The below code is similar to the COLUMN_REFERENCE case in "qualify_check_constraint.c" but is
			 * simpler as there is only ever one candidate table (the CREATE INDEX target table).
			 */
			char *c, *first_delim, *column_name;

			/* Find the first period; if missing, match against the target table's columns directly */
			for (c = value->v.string_literal; *c && *c != '.'; c++)
				;
			if (*c == '.') {
				first_delim = c;
				for (c++; *c && *c != '.'; c++)
					;

				int   table_name_len;
				char *table_name = value->v.reference;
				if (*c == '.') {
					table_name_len = c - table_name;
					column_name = c + 1;
				} else {
					table_name_len = first_delim - table_name;
					column_name = first_delim + 1;
				}

				SqlValue *tblName;
				int	  tblNameLen;

				UNPACK_SQL_STATEMENT(tblName, table->tableName, value);
				tblNameLen = strlen(tblName->v.reference);
				if (table_name_len != tblNameLen || memcmp(tblName->v.reference, table_name, table_name_len)) {
					/* Only the CREATE INDEX target table's name is a valid qualifier here. */
					ERROR(ERR_TABLE_UNKNOWN_COLUMN_NAME, column_name, tblName->v.reference);
					yyerror(&stmt->loc, NULL, NULL, NULL, NULL, NULL);
					result = 1;
					break;
				}
			} else
				column_name = value->v.reference;

			SqlColumn *match_column = find_column(column_name, table);
			if (match_column == NULL) {
				SqlValue *tblName;

				UNPACK_SQL_STATEMENT(tblName, table->tableName, value);
				ERROR(ERR_TABLE_UNKNOWN_COLUMN_NAME, column_name, tblName->v.reference);
				yyerror(&stmt->loc, NULL, NULL, NULL, NULL, NULL);
				result = 1;
				break;
			}
			if (state->column && state->column != match_column)
				state->multiple_seen = TRUE;
			state->column = match_column;
			break;
		case FUNCTION_NAME:
		case BOOLEAN_VALUE:
		case NUMERIC_LITERAL:
		case INTEGER_LITERAL:
		case STRING_LITERAL:
		case NUL_VALUE:
		case DATE_LITERAL:
		case TIME_LITERAL:
		case TIME_WITH_TIME_ZONE_LITERAL:
		case TIMESTAMP_LITERAL:
		case TIMESTAMP_WITH_TIME_ZONE_LITERAL:
		case BOOLEAN_OR_STRING_LITERAL:
			/* A literal or function name reads no column. Nothing to track. */
			break;
		case TABLE_ASTERISK:
		case PARAMETER_VALUE:
		case FUNCTION_HASH:
		case DELIM_VALUE:
		case IS_NULL_LITERAL:
		case SELECT_ASTERISK:
		case INVALID_SqlValueType:
		case UNKNOWN_SqlValueType:
			/* Not reachable from the CREATE INDEX grammar. */
			assert(FALSE);
			ERROR(ERR_UNKNOWN_KEYWORD_STATE, "");
			result = 1;
			break;
			/* Do not add "default" case because listing each case will prevent subtle bugs. */
		}
		break;
	case binary_STATEMENT:;
		SqlBinaryOperation *binary;

		UNPACK_SQL_STATEMENT(binary, stmt, binary);
		switch (binary->operation) {
		case BOOLEAN_REGEX_SENSITIVE:
		case BOOLEAN_REGEX_INSENSITIVE:
		case BOOLEAN_REGEX_SENSITIVE_LIKE:
		case BOOLEAN_REGEX_INSENSITIVE_LIKE:
		case BOOLEAN_REGEX_SENSITIVE_SIMILARTO:
		case BOOLEAN_REGEX_SENSITIVE_LIKE_PREFIX_ONLY:
		case BOOLEAN_REGEX_SENSITIVE_LIKE_PREFIX:
		case BOOLEAN_REGEX_INSENSITIVE_LIKE_PREFIX:
		case BOOLEAN_REGEX_INSENSITIVE_LIKE_PREFIX_ONLY:
		case BOOLEAN_REGEX_INSENSITIVE_LIKE_PREFIX_WALK:
			/* A pattern match (LIKE, ILIKE, SIMILAR TO, ~, ~*) is not allowed in an index expression. Issue error.
			 * Its M code calls the regular expression routines of YDBPosix, which are external calls. YDBAIM
			 * computes an index expression inside a transaction, and YottaDB fails an external call there with
			 * TPNOTACID once the transaction has restarted too often. A query also frees the regular expressions
			 * that it compiled when it ends (YDBOcto#873), and the routine of an index expression has no such end.
			 */
			ERROR(ERR_EXPRESSION_NO_PATTERN_MATCH, NULL);
			yyerror(&binary->operands[1]->loc, NULL, NULL, NULL, NULL, NULL);
			return 1;
		default:
			break;
		}
		result = qualify_create_index_expression_helper(binary->operands[0], table, state);
		if (!result)
			result = qualify_create_index_expression_helper(binary->operands[1], table, state);
		break;
	case unary_STATEMENT:;
		SqlUnaryOperation *unary;

		UNPACK_SQL_STATEMENT(unary, stmt, unary);
		result = qualify_create_index_expression_helper(unary->operand, table, state);
		break;
	case array_STATEMENT:;
		SqlArray *array;

		UNPACK_SQL_STATEMENT(array, stmt, array);
		result = qualify_create_index_expression_helper(array->argument, table, state);
		break;
	case function_call_STATEMENT:;
		SqlFunctionCall *fc;
		SqlValueType	 fc_type;

		UNPACK_SQL_STATEMENT(fc, stmt, function_call);
		result = qualify_create_index_expression_helper(fc->parameters, table, state);
		if (result)
			break;
		/* Resolves "fc->function_schema" to the actual matching SQL function definition and type-checks its
		 * parameters -- mirrors "qualify_check_constraint.c"'s own "function_call_STATEMENT" case. Needed
		 * because "lp_generate_where()" (called later, once this expression is qualified) dereferences
		 * "fc->function_schema" for every function call it walks; without this it is left NULL (never resolved
		 * by "qualify_create_index_expression_helper()"'s own column-counting walk above, which does not do
		 * function resolution) and would crash.
		 */
		result = function_call_data_type_check(stmt, &fc_type, NULL, table);
		if (result)
			break;
		/* Note down the function name and hash, so a later DROP FUNCTION can issue an error while this index exists.
		 * Lvn - %ydboctoIndexDependency("ACNPAD","%ydboctoFNxK2...")=""
		 * CREATE INDEX moves it to gvns in storeIndex^%ydboctoIndex (see "_ydboctoIndex.m").
		 * Other callers leave it set, but CREATE INDEX clears it before use.
		 */
		SqlFunction *function;
		ydb_buffer_t ydboctoIndexDependency, subs[2];
		int	     status;

		UNPACK_SQL_STATEMENT(function, fc->function_schema, create_function);
		YDB_LITERAL_TO_BUFFER(OCTOLIT_YDBOCTOINDEXDEPENDENCY, &ydboctoIndexDependency);
		YDB_STRING_TO_BUFFER(function->function_name->v.value->v.string_literal, &subs[0]);
		YDB_STRING_TO_BUFFER(function->function_hash->v.value->v.string_literal, &subs[1]);
		status = ydb_set_s(&ydboctoIndexDependency, 2, &subs[0], NULL);
		YDB_ERROR_CHECK(status);
		if (status != YDB_OK)
			result = 1;
		break;
	case coalesce_STATEMENT:;
		SqlCoalesceCall *coalesce_call;

		UNPACK_SQL_STATEMENT(coalesce_call, stmt, coalesce);
		result = qualify_create_index_expression_helper(coalesce_call->arguments, table, state);
		break;
	case greatest_STATEMENT:;
		SqlGreatest *greatest_call;

		UNPACK_SQL_STATEMENT(greatest_call, stmt, greatest);
		result = qualify_create_index_expression_helper(greatest_call->arguments, table, state);
		break;
	case least_STATEMENT:;
		SqlLeast *least_call;

		UNPACK_SQL_STATEMENT(least_call, stmt, least);
		result = qualify_create_index_expression_helper(least_call->arguments, table, state);
		break;
	case null_if_STATEMENT:;
		SqlNullIf *null_if;

		UNPACK_SQL_STATEMENT(null_if, stmt, null_if);
		result = qualify_create_index_expression_helper(null_if->left, table, state);
		if (!result)
			result = qualify_create_index_expression_helper(null_if->right, table, state);
		break;
	case cas_STATEMENT:;
		SqlCaseStatement *cas;

		UNPACK_SQL_STATEMENT(cas, stmt, cas);
		result = qualify_create_index_expression_helper(cas->value, table, state);
		if (!result)
			result = qualify_create_index_expression_helper(cas->branches, table, state);
		if (!result)
			result = qualify_create_index_expression_helper(cas->optional_else, table, state);
		break;
	case cas_branch_STATEMENT:;
		SqlCaseBranchStatement *cas_branch, *cur_branch;

		UNPACK_SQL_STATEMENT(cas_branch, stmt, cas_branch);
		cur_branch = cas_branch;
		do {
			result = qualify_create_index_expression_helper(cur_branch->value, table, state);
			if (!result)
				result = qualify_create_index_expression_helper(cur_branch->condition, table, state);
			if (result)
				break;
			cur_branch = cur_branch->next;
		} while (cur_branch != cas_branch);
		break;
	case column_list_STATEMENT:;
		SqlColumnList *column_list, *cur_column_list;

		UNPACK_SQL_STATEMENT(column_list, stmt, column_list);
		cur_column_list = column_list;
		do {
			result = qualify_create_index_expression_helper(cur_column_list->value, table, state);
			if (result)
				break;
			cur_column_list = cur_column_list->next;
		} while (cur_column_list != column_list);
		break;
	case column_alias_STATEMENT:
	case column_list_alias_STATEMENT:
	case create_table_STATEMENT:
	case create_view_STATEMENT:
	case select_STATEMENT:
	case table_value_STATEMENT:
	case insert_STATEMENT:
	case delete_from_STATEMENT:
	case update_STATEMENT:
	case join_STATEMENT:
	case create_function_STATEMENT:
	case create_index_STATEMENT:
	case drop_table_STATEMENT:
	case drop_view_STATEMENT:
	case drop_index_STATEMENT:
	case drop_function_STATEMENT:
	case truncate_table_STATEMENT:
	case column_STATEMENT:
	case parameter_type_list_STATEMENT:
	case constraint_STATEMENT:
	case keyword_STATEMENT:
	case begin_STATEMENT:
	case commit_STATEMENT:
	case rollback_STATEMENT:
	case dynamic_sql_STATEMENT:
	case set_STATEMENT:
	case show_STATEMENT:
	case no_data_STATEMENT:
	case value_list_STATEMENT:
	case delim_char_list_STATEMENT:
	case index_STATEMENT:
	case data_type_struct_STATEMENT:
	case join_type_STATEMENT:
	case discard_all_STATEMENT:
	case discard_xrefs_STATEMENT:
	case row_value_STATEMENT:
	case history_STATEMENT:
	case display_relation_STATEMENT:
	case invalid_STATEMENT:
		/* Do not add "default:" case because listing each case will prevent subtle bugs */
		assert(FALSE);
		ERROR(ERR_UNKNOWN_KEYWORD_STATE, "");
		result = 1;
		break;
	}
	return result;
}

/* Start recording the functions that a CREATE INDEX expression uses
 *
 * "qualify_check_constraint()" records each function it resolves under %ydboctoTblConstraint("functions",key,hash).
 * CREATE TABLE later stores those as dependencies. The "key" is read from %ydboctoTblConstraint("functions"),
 * and the call fails if that node is missing. CREATE INDEX does not read these: it records its functions in
 * %ydboctoIndexDependency instead (see the function_call_STATEMENT case of "qualify_create_index_expression_helper()").
 * So set the node to any key here, and delete the whole lvn afterwards with "end_index_function_tracking()".
 * CREATE TABLE deletes this lvn at its start anyway, so no CREATE TABLE can be using it now.
 * Returns 0 on success or 1 on failure (an ERROR will already have been issued).
 */
static int begin_index_function_tracking(SqlStatement *stmt) {
	ydb_buffer_t ydboctoTblConstraint, subs[2];
	int	     status;

	YDB_LITERAL_TO_BUFFER(OCTOLIT_YDBOCTOTBLCONSTRAINT, &ydboctoTblConstraint);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_FUNCTIONS, &subs[0]);
	subs[1].buf_addr = (char *)&stmt;
	subs[1].len_used = subs[1].len_alloc = sizeof(void *);
	status = ydb_set_s(&ydboctoTblConstraint, 1, &subs[0], &subs[1]);
	YDB_ERROR_CHECK(status);
	return status != YDB_OK;
}

/* Deletes the lvn set up by "begin_index_function_tracking()", and the nodes "qualify_check_constraint()" added */
static void end_index_function_tracking(void) {
	ydb_buffer_t ydboctoTblConstraint;
	int	     status;

	YDB_LITERAL_TO_BUFFER(OCTOLIT_YDBOCTOTBLCONSTRAINT, &ydboctoTblConstraint);
	status = ydb_delete_s(&ydboctoTblConstraint, 0, NULL, YDB_DEL_TREE);
	YDB_ERROR_CHECK(status);
}

/* Return the result type of a CREATE INDEX expression
 *
 * Type-checks a CREATE INDEX expression "stmt" already accepted by "qualify_create_index_expression()".
 * Sets "*type" to its result type, which is never BOOLEAN_OR_STRING_LITERAL (see the assert below).
 * Modifies "stmt" (e.g. resets each literal's parameter index to 0), so callers pass a private copy.
 * Returns 0 on success or 1 on failure (an ERROR will already have been issued).
 */
int get_index_expression_result_type(SqlStatement *stmt, SqlTable *table, SqlValueType *type) {
	int result;

	if (begin_index_function_tracking(stmt))
		return 1;
	result = qualify_check_constraint(stmt, table, type, NULL);

	/* Only a literal like 't', or a COALESCE, GREATEST or LEAST of such literals, has a type that is not yet known to
	 * be a boolean or a string. Neither reads a column, and both callers pass an expression that reads one. Whatever
	 * takes such a literal with a column (e.g. a comparison, a CASE or a function call) fixes its type.
	 */
	assert(result || (BOOLEAN_OR_STRING_LITERAL != *type));

	end_index_function_tracking();
	return result;
}

/* Validate one CREATE INDEX column element against its table
 *
 * Validates one CREATE INDEX column element (a plain column reference or an expression) against the target
 * "table", resolving every column reference it contains. Reject anything AIM's cannot support: an expression
 * that reads other than one column, a function that aggregates multiple rows, or a subquery.
 *
 * On success "*out_column" is set to the single column the expression reads.
 *
 * Returns:
 *	0 on success ("*out_column" set).
 *	1 if the expression had errors (already issued via ERROR()); "*out_column" is left NULL.
 */
int qualify_create_index_expression(SqlStatement *stmt, SqlTable *table, SqlColumn **out_column) {
	QualifyCreateIndexState state;

	state.column = NULL;
	state.multiple_seen = FALSE;
	*out_column = NULL;
	/* "function_call_data_type_check()" in the helper reaches "qualify_check_constraint()" for a nested function call */
	if (begin_index_function_tracking(stmt))
		return 1;
	int result = qualify_create_index_expression_helper(stmt, table, &state);
	end_index_function_tracking();
	if (result)
		return result;
	if (state.multiple_seen) {
		ERROR(ERR_EXPRESSION_ONE_COLUMN_ONLY, NULL);
		yyerror(&stmt->loc, NULL, NULL, NULL, NULL, NULL);
		return 1;
	}
	if (state.column == NULL) {
		ERROR(ERR_EXPRESSION_ONE_COLUMN_ONLY, NULL);
		yyerror(&stmt->loc, NULL, NULL, NULL, NULL, NULL);
		return 1;
	}
	*out_column = state.column;
	return 0;
}
