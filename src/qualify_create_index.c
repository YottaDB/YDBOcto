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

/* Type-check an index expression with "qualify_check_constraint()"
 *
 * That function resolves each column and function of "stmt" as it does for a CHECK constraint. It notes each column it
 * resolves in %ydboctoTblConstraint("columns",column_name), and each function in
 * %ydboctoTblConstraint("functions",key,function_hash), where "key" is the value of %ydboctoTblConstraint("functions").
 * It fails if that node is missing, so set it to any key here. CREATE TABLE stores those as the dependencies of its CHECK
 * constraints, and deletes the lvn at its start. So no CREATE TABLE can be using it now, and it is deleted again at the end.
 * If "column" is not NULL, sets "*column" to the one column that "stmt" reads, from the "columns" nodes. An expression
 * that reads no column, or more than one, gets ERR_EXPRESSION_ONE_COLUMN_ONLY: AIM computes an index expression from one
 * column.
 * Sets "*type" to the type of "stmt". Modifies "stmt" (e.g. resets each literal's parameter index to 0), so callers pass a
 * private copy.
 * Returns 0 on success or 1 on failure (an ERROR will already have been issued).
 */
static int type_check_index_expression(SqlStatement *stmt, SqlTable *table, SqlValueType *type, SqlColumn **column) {
	ydb_buffer_t ydboctoTblConstraint, subs[2];
	char	     column_name[OCTO_MAX_IDENT + 1];
	int	     result, status;

	YDB_LITERAL_TO_BUFFER(OCTOLIT_YDBOCTOTBLCONSTRAINT, &ydboctoTblConstraint);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_FUNCTIONS, &subs[0]);
	subs[1].buf_addr = (char *)&stmt;
	subs[1].len_used = subs[1].len_alloc = sizeof(void *);
	status = ydb_set_s(&ydboctoTblConstraint, 1, &subs[0], &subs[1]);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		/* The key could not be set. The error is already issued. */
		return 1;
	}

	/* Make a column error say that the indexed table has no such column (ERR_TABLE_UNKNOWN_COLUMN_NAME) */
	in_index_expression = TRUE;
	result = qualify_check_constraint(stmt, table, type, NULL);
	in_index_expression = FALSE;
	if ((0 == result) && (NULL != column)) {
		/* Read the first and the second column name */
		YDB_LITERAL_TO_BUFFER(OCTOLIT_COLUMNS, &subs[0]);
		subs[1].buf_addr = column_name;
		subs[1].len_alloc = OCTO_MAX_IDENT; /* reserve 1 byte for null terminator */
		subs[1].len_used = 0;
		status = ydb_subscript_next_s(&ydboctoTblConstraint, 2, &subs[0], &subs[1]);
		if (YDB_OK == status) {
			column_name[subs[1].len_used] = '\0';
			*column = find_column(column_name, table);
			assert(NULL != *column); /* "qualify_check_constraint()" found it */
			status = ydb_subscript_next_s(&ydboctoTblConstraint, 2, &subs[0], &subs[1]);
			if (YDB_ERR_NODEEND == status) {
				status = YDB_OK; /* The expression reads one column */
			} else if (YDB_OK == status) {
				status = YDB_ERR_NODEEND; /* It reads more than one column */
			}
		}
		if (YDB_ERR_NODEEND == status) {
			ERROR(ERR_EXPRESSION_ONE_COLUMN_ONLY, NULL);
			yyerror(&stmt->loc, NULL, NULL, NULL, NULL, NULL);
			result = 1;
		} else {
			YDB_ERROR_CHECK(status);
			result = (YDB_OK != status);
		}
	}

	status = ydb_delete_s(&ydboctoTblConstraint, 0, NULL, YDB_DEL_TREE);
	YDB_ERROR_CHECK(status);
	return result || (YDB_OK != status);
}

/* Note down a function that a CREATE INDEX expression calls
 *
 * "walk_index_expression()" visitor, on an expression that "type_check_index_expression()" type-checked.
 * Sets %ydboctoIndexDependency(function_name,function_hash), so a later DROP FUNCTION can issue an error while this
 * index exists. CREATE INDEX moves it to gvns in storeIndex^%ydboctoIndex (see "_ydboctoIndex.m"), and clears it before
 * use. Other callers leave it set.
 * Returns FALSE to stop the walk if YottaDB failed (an ERROR will already have been issued).
 */
static boolean_t note_index_function(SqlStatement **node_ptr, void *ctx) {
	SqlFunctionCall *fc;
	SqlFunction	*function;
	ydb_buffer_t	 ydboctoIndexDependency, subs[2];
	int		 status;

	UNUSED(ctx);
	if (function_call_STATEMENT != (*node_ptr)->type) {
		/* A leaf or a cast, which calls no function */
		return TRUE;
	}
	UNPACK_SQL_STATEMENT(fc, *node_ptr, function_call);
	UNPACK_SQL_STATEMENT(function, fc->function_schema, create_function);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_YDBOCTOINDEXDEPENDENCY, &ydboctoIndexDependency);
	YDB_STRING_TO_BUFFER(function->function_name->v.value->v.string_literal, &subs[0]);
	YDB_STRING_TO_BUFFER(function->function_hash->v.value->v.string_literal, &subs[1]);
	status = ydb_set_s(&ydboctoIndexDependency, 2, &subs[0], NULL);
	YDB_ERROR_CHECK(status);
	return YDB_OK == status;
}

/* Replace a column alias leaf with a column reference
 *
 * "walk_index_expression()" visitor. The column reference is as in the CREATE INDEX text, so
 * "type_check_index_expression()" can type-check the expression of a query against the table.
 */
static boolean_t column_alias_to_column_reference(SqlStatement **node_ptr, void *column) {
	SqlValue *column_name;

	if (column_alias_STATEMENT != (*node_ptr)->type) {
		/* Not a column of a query */
		return TRUE;
	}
	UNPACK_SQL_STATEMENT(column_name, ((SqlColumn *)column)->columnName, value);
	SQL_VALUE_STATEMENT(*node_ptr, COLUMN_REFERENCE, column_name->v.reference);
	return TRUE;
}

/* Return the result type of an index expression, and a type-checked copy of it
 *
 * "expr" is a CREATE INDEX expression element on "column" of "table", or a query expression that reads only "column".
 * Type-checks a private copy, so the caller's "expr" and its display text do not change. The copy has each literal's
 * parameter index reset to 0, so "tmpl_print_expression()" prints literals inline.
 * An index expression must return a string, an integer or a numeric value. Its transform routine encodes those the
 * way AIM encodes a plain column of the same type (see "generate_index_column_expression_routine()"). A query would not
 * use a date/time or boolean one, so others get ERR_FEATURE_NOT_IMPLEMENTED. CREATE INDEX issues it first, so a query
 * that matched an index never does.
 * Sets "*type", and "*typed_expr" to the copy if "typed_expr" is not NULL.
 * Returns 0 on success or 1 on failure (an ERROR will already have been issued).
 */
int get_index_expression_result_type(SqlStatement *expr, SqlTable *table, SqlColumn *column, SqlStatement **typed_expr,
				     SqlValueType *type) {
	SqlStatement *expr_copy;
	boolean_t     walked;

	expr_copy = copy_sql_statement(expr);
	walked = walk_index_expression(&expr_copy, column_alias_to_column_reference, column, FALSE);
	assert(walked); /* The caller checked the expression with "walk_index_expression()" */
	UNUSED(walked);
	if (type_check_index_expression(expr_copy, table, type, NULL)) {
		/* A type error. It is already issued. */
		return 1;
	}

	/* Only a literal like 't', or a COALESCE, GREATEST or LEAST of such literals, has a type that is not yet known to
	 * be a boolean or a string. Neither reads a column. Whatever takes such a literal with a column (e.g. a
	 * comparison, a CASE or a function call) fixes its type.
	 */
	assert(BOOLEAN_OR_STRING_LITERAL != *type);
	switch (*type) {
	case STRING_LITERAL:
	case INTEGER_LITERAL:
	case NUMERIC_LITERAL:
		break;
	default:;
		char feature[128];

		snprintf(feature, sizeof(feature), "CREATE INDEX on an expression of type %s", get_user_visible_type_string(*type));
		ERROR(ERR_FEATURE_NOT_IMPLEMENTED, feature);
		yyerror(&expr->loc, NULL, NULL, NULL, NULL, NULL);
		return 1;
	}
	if (NULL != typed_expr)
		*typed_expr = expr_copy;
	return 0;
}

/* Validate one CREATE INDEX column element against its table
 *
 * The element is a plain column reference or an expression. "walk_index_expression()" rejects what an index expression
 * cannot hold. "type_check_index_expression()" then resolves its columns and functions, as for a CHECK constraint, and
 * rejects one that reads other than one column. Each function it calls is noted in %ydboctoIndexDependency.
 *
 * Returns:
 *	0 on success, with "*out_column" set to the one column that the element reads.
 *	1 if the element had errors (already issued via ERROR()); "*out_column" is left NULL.
 */
int qualify_create_index_expression(SqlStatement *stmt, SqlTable *table, SqlColumn **out_column) {
	SqlStatement *expr_copy;
	SqlValueType  type;

	*out_column = NULL;
	if (!walk_index_expression(&stmt, NULL, NULL, TRUE)) {
		/* A node that an index expression cannot hold. The error is already issued. */
		return 1;
	}

	/* Type-check a copy, as "get_index_expression_result_type()" does. That keeps the element's display text. */
	expr_copy = copy_sql_statement(stmt);
	if (type_check_index_expression(expr_copy, table, &type, out_column)) {
		/* An unknown column or function, a type error, or not one column. The error is already issued. */
		*out_column = NULL;
		return 1;
	}

	if (!walk_index_expression(&expr_copy, note_index_function, NULL, FALSE)) {
		/* YottaDB failed. The error is already issued. */
		*out_column = NULL;
		return 1;
	}
	return 0;
}
