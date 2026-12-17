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
#include <unistd.h>
#include <errno.h>

#include "octo.h"
#include "octo_types.h"
#include "logical_plan.h"
#include "physical_plan.h"
#include "template_helpers.h"

#include "mmrhash.h"

/* Fixed M entrypoint tag for the generated routine, matching what "tmpl_xref_type_transform.ctemplate"'s
 * expression branch calls ("$$XFORM^<routine_name>(...)"). A fixed tag (rather than the routine name itself,
 * which "get_full_path_of_generated_m_file()" already needs for the file's own top label) keeps the two files
 * this feature emits/refers to unambiguous: the top-of-file label matches the file name (M convention, and what
 * the M compiler expects to find first), "XFORM" is the callable entrypoint beneath it.
 */
#define INDEX_COL_EXPR_ENTRY_LABEL "XFORM"

/* Walk an index expression, and test if each of its nodes may be in one
 *
 * This is the one rule of what an index expression may hold. CREATE INDEX checks each expression with it
 * ("qualify_create_index_expression()"), and a query each expression that might match an index ("match_index_expressions.c").
 * So a query can match every expression that CREATE INDEX accepts. It may not hold:
 *   - an aggregate function or a subquery, including the subquery of ARRAY(), as AIM computes the expression of one row.
 *   - a pattern match (LIKE, ILIKE, SIMILAR TO, ~, ~*). Its M code calls the regular expression routines of YDBPosix,
 *     which are external calls. YDBAIM computes an index expression inside a transaction, and YottaDB fails an external
 *     call there with TPNOTACID once the transaction has restarted too often. A query also frees the regular expressions
 *     that it compiled when it ends (YDBOcto#873), and the routine of an index expression has no such end.
 *   - a date/time literal. It reads differently under different "datestyle" values, which its display text cannot show.
 *   - a "$n" parameter, "table.*", or any node that is not part of a value expression.
 * Returns FALSE at the first such node. If "issue_errors" is TRUE, it then issues an error for it first.
 *
 * Calls "visit(node_ptr, ctx)", unless "visit" is NULL, on each leaf, each COERCE_TYPE value and each function call, in
 * the order they appear, a cast or a call before its operands. A leaf is a column reference, a "column_alias_STATEMENT"
 * in a qualified query, a literal or a function name. "visit" may modify the node or replace a leaf outright, and
 * returns FALSE to stop the walk, which then returns FALSE.
 * Callers that modify the expression operate on a private copy, not the AST as persisted to the catalog, which stays in
 * its portable form, as it was before any rewrite.
 */
boolean_t walk_index_expression(SqlStatement **stmt_ptr, boolean_t (*visit)(SqlStatement **node_ptr, void *ctx), void *ctx,
				boolean_t issue_errors) {
	SqlStatement *stmt;

	stmt = *stmt_ptr;
	if (NULL == stmt) {
		/* An optional part that is absent, e.g. the ELSE of a CASE */
		return TRUE;
	}
	switch (stmt->type) {
	case value_STATEMENT:;
		SqlValue *value;

		UNPACK_SQL_STATEMENT(value, stmt, value);
		switch (value->type) {
		case CALCULATED_VALUE:
			return walk_index_expression(&value->v.calculated, visit, ctx, issue_errors);
		case COERCE_TYPE:
			if ((NULL != visit) && !visit(stmt_ptr, ctx)) {
				/* The visitor stopped the walk */
				return FALSE;
			}
			return walk_index_expression(&value->v.coerce_target, visit, ctx, issue_errors);
		case COLUMN_REFERENCE:
		case FUNCTION_NAME:
		case BOOLEAN_VALUE:
		case NUMERIC_LITERAL:
		case INTEGER_LITERAL:
		case STRING_LITERAL:
		case NUL_VALUE:
		case BOOLEAN_OR_STRING_LITERAL:
			return (NULL == visit) || visit(stmt_ptr, ctx);
		case DATE_LITERAL:
		case TIME_LITERAL:
		case TIME_WITH_TIME_ZONE_LITERAL:
		case TIMESTAMP_LITERAL:
		case TIMESTAMP_WITH_TIME_ZONE_LITERAL:
			if (issue_errors) {
				ERROR(ERR_FEATURE_NOT_IMPLEMENTED, "CREATE INDEX on an expression with a date/time literal");
				yyerror(&stmt->loc, NULL, NULL, NULL, NULL, NULL);
			}
			return FALSE;
		default:
			/* A "$n" parameter or "table.*" of a query. The CREATE INDEX grammar builds neither. */
			assert(!issue_errors);
			if (issue_errors)
				ERROR(ERR_UNKNOWN_KEYWORD_STATE, "");
			return FALSE;
		}
	case column_alias_STATEMENT:
		/* A column reference of a query, already qualified */
		return (NULL == visit) || visit(stmt_ptr, ctx);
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
			if (issue_errors) {
				ERROR(ERR_EXPRESSION_NO_PATTERN_MATCH, NULL);
				yyerror(&binary->operands[1]->loc, NULL, NULL, NULL, NULL, NULL);
			}
			return FALSE;
		default:
			return walk_index_expression(&binary->operands[0], visit, ctx, issue_errors)
			       && walk_index_expression(&binary->operands[1], visit, ctx, issue_errors);
		}
	case unary_STATEMENT:;
		SqlUnaryOperation *unary;

		UNPACK_SQL_STATEMENT(unary, stmt, unary);
		return walk_index_expression(&unary->operand, visit, ctx, issue_errors);
	case function_call_STATEMENT:;
		SqlFunctionCall *fc;

		UNPACK_SQL_STATEMENT(fc, stmt, function_call);
		if ((NULL != visit) && !visit(stmt_ptr, ctx)) {
			/* The visitor stopped the walk */
			return FALSE;
		}
		return walk_index_expression(&fc->function_name, visit, ctx, issue_errors)
		       && walk_index_expression(&fc->parameters, visit, ctx, issue_errors);
	case coalesce_STATEMENT:;
		SqlCoalesceCall *coalesce_call;

		UNPACK_SQL_STATEMENT(coalesce_call, stmt, coalesce);
		return walk_index_expression(&coalesce_call->arguments, visit, ctx, issue_errors);
	case greatest_STATEMENT:;
		SqlGreatest *greatest_call;

		UNPACK_SQL_STATEMENT(greatest_call, stmt, greatest);
		return walk_index_expression(&greatest_call->arguments, visit, ctx, issue_errors);
	case least_STATEMENT:;
		SqlLeast *least_call;

		UNPACK_SQL_STATEMENT(least_call, stmt, least);
		return walk_index_expression(&least_call->arguments, visit, ctx, issue_errors);
	case null_if_STATEMENT:;
		SqlNullIf *null_if;

		UNPACK_SQL_STATEMENT(null_if, stmt, null_if);
		return walk_index_expression(&null_if->left, visit, ctx, issue_errors)
		       && walk_index_expression(&null_if->right, visit, ctx, issue_errors);
	case cas_STATEMENT:;
		SqlCaseStatement *cas;

		UNPACK_SQL_STATEMENT(cas, stmt, cas);
		return walk_index_expression(&cas->value, visit, ctx, issue_errors)
		       && walk_index_expression(&cas->branches, visit, ctx, issue_errors)
		       && walk_index_expression(&cas->optional_else, visit, ctx, issue_errors);
	case cas_branch_STATEMENT:;
		SqlCaseBranchStatement *cas_branch, *cur_branch;

		UNPACK_SQL_STATEMENT(cas_branch, stmt, cas_branch);
		cur_branch = cas_branch;
		do {
			if (!walk_index_expression(&cur_branch->value, visit, ctx, issue_errors)
			    || !walk_index_expression(&cur_branch->condition, visit, ctx, issue_errors)) {
				/* A node that an index expression cannot hold, or the visitor stopped the walk */
				return FALSE;
			}
			cur_branch = cur_branch->next;
		} while (cur_branch != cas_branch);
		return TRUE;
	case column_list_STATEMENT:;
		SqlColumnList *column_list, *cur_column_list;

		UNPACK_SQL_STATEMENT(column_list, stmt, column_list);
		cur_column_list = column_list;
		do {
			if (!walk_index_expression(&cur_column_list->value, visit, ctx, issue_errors)) {
				/* A node that an index expression cannot hold, or the visitor stopped the walk */
				return FALSE;
			}
			cur_column_list = cur_column_list->next;
		} while (cur_column_list != column_list);
		return TRUE;
	case aggregate_function_STATEMENT:;
		SqlAggregateFunction *af;

		if (issue_errors) {
			UNPACK_SQL_STATEMENT(af, stmt, aggregate_function);
			ERROR(ERR_EXPRESSION_NO_AGGREGATE, NULL);
			yyerror(&af->parameter->loc, NULL, NULL, NULL, NULL, NULL);
		}
		return FALSE;
	case array_STATEMENT:
		/* The grammar builds an array only for "ARRAY (subquery)" */
		if (issue_errors) {
			ERROR(ERR_EXPRESSION_NO_SUBQUERY, NULL);
			yyerror(&stmt->v.array->argument->loc, NULL, NULL, NULL, NULL, NULL);
		}
		return FALSE;
	case table_alias_STATEMENT:
	case set_operation_STATEMENT:
		if (issue_errors) {
			ERROR(ERR_EXPRESSION_NO_SUBQUERY, NULL);
			yyerror(&stmt->loc, NULL, NULL, NULL, NULL, NULL);
		}
		return FALSE;
	default:
		/* Not a node of a value expression. The CREATE INDEX grammar builds none. */
		assert(!issue_errors);
		if (issue_errors)
			ERROR(ERR_UNKNOWN_KEYWORD_STATE, "");
		return FALSE;
	}
}

/* Prepare a node of an index expression to print in its transform routine
 *
 * "walk_index_expression()" visitor:
 *   Replaces the single COLUMN_REFERENCE leaf with "column_alias_stmt".
 *   Resets each cast's size and scale parameter index to 0, so "tmpl_print_expression()" prints their values inline,
 *   not as cursor parameters this routine has no cursor for.
 */
static boolean_t prepare_routine_node(SqlStatement **node_ptr, void *column_alias_stmt) {
	SqlValue *value;

	if (function_call_STATEMENT == (*node_ptr)->type) {
		/* A function call needs no change. Its name and arguments are visited next. */
		return TRUE;
	}
	/* The only other node that is not a value is the qualified column of a query (column_alias_STATEMENT). This
	 * expression is that of a CREATE INDEX statement, whose column is still a COLUMN_REFERENCE value.
	 */
	assert(value_STATEMENT == (*node_ptr)->type);
	UNPACK_SQL_STATEMENT(value, *node_ptr, value);
	if (value->type == COLUMN_REFERENCE) {
		*node_ptr = (SqlStatement *)column_alias_stmt;
	} else if (value->type == COERCE_TYPE) {
		value->u.coerce_type.coerced_type.size_or_precision_parameter_index = 0;
		value->u.coerce_type.coerced_type.scale_parameter_index = 0;
	}
	return TRUE;
}

/* Generates "*routine_name_out" (a generated, persistent M routine) that computes an expression column's indexed
 * value from the underlying column's one raw piece/node value -- see comments on
 * "SqlKey.index_column_expression_routine" (logical_plan.h) and "tmpl_xref_type_transform.ctemplate"'s
 * expression branch for how it gets called from AIM's XREFDATA "transform" argument.
 *
 * "table"/"column" is the single real column "qualify_create_index_expression()" resolved for "expr". "expr" is
 * that same list element's original, unqualified expression (still holding a plain COLUMN_REFERENCE, not
 * yet rewritten) -- typically "cur_cl->value" straight out of the parser. This function works on a private copy
 * of "expr" (see "copy_sql_statement()" below), so the caller's own "expr" is left untouched and can still be
 * persisted in its portable, original form.
 *
 * A piece-of-piece (chained DELIMS/PIECES, YDBOcto#1108) or SUBSTR (YDBOcto#763/#764) "column" needs one more step.
 * AIM extracts only what its own delimiter and piece arguments describe: the inner (first) piece, or the whole node
 * for a SUBSTR column without a PIECE. So the routine starts by extracting the rest from that raw value, e.g.
 *	SET %ydboctoRawValue=$EXTRACT($PIECE(%ydboctoRawValue,"!",7),1,2)
 * for "DELIMS ("^","!") PIECES (5,7) SUBSTR 1-2". The templates that print a query's reference to such a column
 * print this line too, so an index entry and a full scan extract the same value.
 * The NULL check and the date/boolean conversion come after it. A node whose inner piece has data but whose
 * extracted value is empty is a NULL column value.
 *
 * The routine encodes its result the way AIM encodes a plain column of the same type, so reads need one convention.
 * That depends on the expression's result type, not the column's type:
 *   string:  "#"_value, as "strcolval2aimsubs^%ydboctoplanhelpers" does for a string column. NULL is "#".
 *   integer or numeric: the canonical number of the value (e.g. 1.5 for 1.50, 10 for 010, -.25 for -0.25), as
 *            "numcolval2aimsubs^%ydboctoplanhelpers" does for a numeric column of a READONLY table (YDBOcto#1168).
 *            NULL is empty string. A query applies "+" to the value it looks up, so it finds only a canonical number.
 *            The value is not canonical as computed if a READONLY table holds it that way, or if a function returns
 *            it that way (e.g. "round(n, 2)" returns 1.50).
 * Other result types (date/time, boolean) are rejected (see "get_index_expression_result_type()").
 *
 * NULL handling: AIM passes empty string for a NULL column, so the routine first turns empty string into $ZYSQLNULL,
 * as query plans do. Then "coalesce(c, 'x')" indexes 'x' for a NULL "c", the value a query computes.
 *
 * Note: Octo treats an empty string as NULL. The literal '' and an empty column value are both NULL.
 * But an empty string returned by a function, e.g. "concat('','')", is issue #1174: Octo does not treat it as NULL.
 * The routine stores it as "#", the same as NULL, since AIM has only one string NULL.
 * So an IS NULL lookup via the index finds such rows, but a full table scan does not.
 *
 * This function only generates the routine in memory; "write_index_column_expression_routine()" writes it out.
 * A plan-format upgrade also calls it alone, to compare a fresh body with the stored one (see
 * "regenerate_index_expression_routines()").
 *
 * On success, returns 0 and sets:
 *   "*routine_name_out" to the routine name, owned by "memory_chunks".
 *   "*display_text_out" to the display text of "expr" (see "get_index_expression_display_text()"), owned by
 *   "memory_chunks". The routine name is a hash of it. ERR_INDEX_EXPRESSION_TOO_LONG rejects a text longer than
 *   OCTO_MAX_INDEX_COLUMN_TEXT, which is what the index record holds.
 *   "*routine_text_out" to the routine's full M source, "malloc"ed; the caller must "free()" it.
 *   "body_hash_out" (INDEX_XFORM_BODY_HASH_LEN + 1 bytes) to the hex hash of the routine body.
 *   The body is every line after the leading ";;" comment header.
 *   The header is not hashed, so that a change to its wording does not rebuild the AIM data.
 * Returns 1 on failure (an ERROR will already have been issued).
 */
int generate_index_column_expression_routine(SqlTable *table, SqlColumn *column, SqlStatement *expr, char **routine_name_out,
					     char **routine_text_out, char *body_hash_out, char **display_text_out) {
	SqlStatement	   *expr_copy, *table_alias_stmt, *column_alias_stmt, *root_stmt;
	SqlTableAlias	   *table_alias;
	SqlColumnAlias	   *column_alias;
	LogicalPlan	   *expr_lp;
	PhysicalPlan	    dummy_pplan;
	char		   *buffer, *routine_name, *display_text;
	FILE		   *memstream;
	char		   *outbuf;
	size_t		    outsize, body_offset;
	uint64_t	    buffer_len, buffer_index;
	hash128_state_t	    state;
	ydb_uint16	    body_hash;
	boolean_t	    is_date_col, is_bool_col, is_string_result;
	SqlValueType	    result_type;
	SqlOptionalKeyword *piece_keyword, *substr_keyword;
	char		   *substr_spec;
	boolean_t	    is_multi_level_piece, walked;
	size_t		    display_text_len;

	/* Every plain column -- not just one with an explicit PIECE/DELIMS clause -- carries an OPTIONAL_PIECE
	 * keyword: "add_optional_piece_keyword_to_sql_column()" gives every CREATE TABLE column a default one
	 * (its ordinal position) unless the column overrides it. AIM extracts that single piece natively via
	 * XREFDATA's own delim/piece arguments -- completely independent of any transform function -- so an
	 * ordinary single-piece column needs no special handling here at all; "%ydboctoRawValue" below already holds
	 * exactly that extracted piece. Only a chained/multi-level PIECE (YDBOcto#1108, a "value_list_STATEMENT"
	 * keyword value instead of a plain one) has OUTER levels, and only a SUBSTR column (YDBOcto#763/#764) has
	 * a character range, that the routine must apply itself. Note both down here for the routine's first line.
	 */
	piece_keyword = get_keyword(column, OPTIONAL_PIECE);
	is_multi_level_piece = ((piece_keyword != NULL) && (piece_keyword->v->type == value_list_STATEMENT));
	assert(!is_multi_level_piece || ((column->delim != NULL) && (column->delim->type == value_list_STATEMENT)));

	substr_keyword = get_keyword(column, OPTIONAL_SUBSTR);
	if (substr_keyword != NULL) {
		SqlValue *substr_value;

		UNPACK_SQL_STATEMENT(substr_value, substr_keyword->v, value);
		substr_spec = substr_value->v.string_literal;
	} else {
		substr_spec = NULL;
	}

	is_date_col = (!table->readwrite && IS_DATE_TIME_DATA_TYPE(column->data_type_struct.data_type));
	is_bool_col = (!table->readwrite && column->data_type_struct.data_type == BOOLEAN_TYPE);

	/* The expression is hashed as its canonical display text, which is what "\d" shows and what a query is matched
	 * by, and not as the text that was typed. Check the length of that text, not the source text: added parentheses
	 * can make it longer.
	 */
	display_text = get_index_expression_display_text(expr, column);
	if (NULL == display_text) {
		/* The text could not be built. The error is already issued. */
		return 1;
	}
	display_text_len = strlen(display_text);
	if (OCTO_MAX_INDEX_COLUMN_TEXT < display_text_len) {
		/* The index record could not hold the text */
		ERROR(ERR_INDEX_EXPRESSION_TOO_LONG, (int)display_text_len, OCTO_MAX_INDEX_COLUMN_TEXT);
		return 1;
	}

	/* Type-check a private copy to get the result type, which must be one an index can hold. The copy has each
	 * literal's parameter index reset to 0, so "tmpl_print_expression()" prints literals inline, not as cursor parameters
	 * this routine has no cursor for.
	 */
	if (get_index_expression_result_type(expr, table, column, &expr_copy, &result_type)) {
		/* A type error, or a result type an index cannot hold. The error is already issued. */
		return 1;
	}
	is_string_result = (STRING_LITERAL == result_type);

	/* Build a throwaway "column_alias_STATEMENT" for "column", as "lp_generate_xref_plan()" does, and put it in place
	 * of each reference to the column in the expression. Under a CREATE INDEX root, "lp_generate_where()" makes it an
	 * LP_INDEX_EXPRESSION_COL node, which "tmpl_print_expression()" prints as the parameter of the routine,
	 * PP_INDEX_RAW_VALUE. The root has no other use, so it is an empty statement of that type.
	 */
	SQL_STATEMENT(table_alias_stmt, table_alias_STATEMENT);
	MALLOC_STATEMENT(table_alias_stmt, table_alias, SqlTableAlias);
	UNPACK_SQL_STATEMENT(table_alias, table_alias_stmt, table_alias);
	PACK_SQL_STATEMENT(table_alias->table, table, create_table);
	table_alias->unique_id = get_new_plan_unique_id();
	table_alias->alias = table->tableName;

	SQL_STATEMENT(column_alias_stmt, column_alias_STATEMENT);
	MALLOC_STATEMENT(column_alias_stmt, column_alias, SqlColumnAlias);
	UNPACK_SQL_STATEMENT(column_alias, column_alias_stmt, column_alias);
	PACK_SQL_STATEMENT(column_alias->column, column, column);
	column_alias->table_alias_stmt = table_alias_stmt;

	SQL_STATEMENT(root_stmt, create_index_STATEMENT);
	walked = walk_index_expression(&expr_copy, prepare_routine_node, column_alias_stmt, FALSE);
	assert(walked); /* "qualify_create_index_expression()" checked the expression */
	UNUSED(walked);
	expr_lp = lp_generate_where(expr_copy, root_stmt);

	memset(&dummy_pplan, 0, sizeof(PhysicalPlan));
	buffer_len = INIT_M_ROUTINE_LENGTH;
	buffer = calloc(buffer_len, sizeof(char));
	buffer_index = 0;

	/* Compute a routine name unique per (table, real column, expression): the same expression on two different
	 * tables/columns must not collide, and -- per comments on "SqlKey.index_column_expression_routine" -- two
	 * different expressions on the SAME column must not collide either.
	 *
	 * The expression is hashed as its display text (see above). So "upper(firstname)" and "UPPER( names.firstName )"
	 * get the same routine name. That name is also the key of the AIM cross reference, so two indexes that spell one
	 * expression differently share one cross reference, as two indexes on one column do. The header of the routine has
	 * the same text, so the routine does not depend on which of the indexes was created last.
	 */
	char *table_name_str, *column_name_str;
	{
		SqlValue *value;

		UNPACK_SQL_STATEMENT(value, table->tableName, value);
		table_name_str = value->v.reference;
		UNPACK_SQL_STATEMENT(value, column->columnName, value);
		column_name_str = value->v.reference;

		HASH128_STATE_INIT(state, 0);
		ydb_mmrhash_128_ingest(&state, (void *)table_name_str, strlen(table_name_str));
		ydb_mmrhash_128_ingest(&state, (void *)column_name_str, strlen(column_name_str));
		ydb_mmrhash_128_ingest(&state, (void *)display_text, strlen(display_text));
	}
	routine_name = octo_cmalloc(memory_chunks, MAX_ROUTINE_LEN + 1);
	generate_name_type(IndexTransform, &state, 0, routine_name, MAX_ROUTINE_LEN + 1);

	memstream = open_memstream(&outbuf, &outsize);
	if (memstream == NULL) {
		ERROR(ERR_SYSCALL_WITH_ARG, "open_memstream()", errno, strerror(errno), "memstream");
		free(buffer);
		return 1;
	}
	fprintf(memstream,
		";; This is a generated file; do not modify.\n"
		";; %s\n;; Generated M code computes the CREATE INDEX expression on [%s] column in [%s] table: [%s]\n;; %s\n",
		HYPHEN_LINE, column_name_str, table_name_str, display_text, HYPHEN_LINE);
	fflush(memstream); /* updates "outsize" to the header length */
	body_offset = outsize;
	fprintf(memstream, "%s(%s)\n", INDEX_COL_EXPR_ENTRY_LABEL, PP_INDEX_RAW_VALUE);
	/* Extract the column's value from what AIM passed, for a piece-of-piece or SUBSTR column (see function comment).
	 * This comes before the NULL check below, as an empty extracted value is a NULL column value.
	 * The order is that of "tmpl_column_reference": "$EXTRACT(" outside, the "$PIECE(" levels inside.
	 */
	if (is_multi_level_piece || (substr_spec != NULL)) {
		fprintf(memstream, " SET %s=%s", PP_INDEX_RAW_VALUE, ((substr_spec != NULL) ? "$EXTRACT(" : ""));
		if (is_multi_level_piece) {
			buffer_index = 0;
			tmpl_piece_of_piece_open(&buffer, &buffer_len, &buffer_index, piece_keyword->v, TRUE);
			fprintf(memstream, "%s", buffer);
		}
		fprintf(memstream, "%s", PP_INDEX_RAW_VALUE);
		if (is_multi_level_piece) {
			buffer_index = 0;
			tmpl_piece_of_piece_close(&buffer, &buffer_len, &buffer_index, column->delim, piece_keyword->v, TRUE);
			fprintf(memstream, "%s", buffer);
		}
		if (substr_spec != NULL) {
			buffer_index = 0;
			tmpl_substr_close(&buffer, &buffer_len, &buffer_index, substr_spec);
			fprintf(memstream, "%s", buffer);
		}
		fprintf(memstream, "\n");
	}
	/* Turn AIM's "" (NULL column) input into $ZYSQLNULL, as query plans do */
	fprintf(memstream, " SET:%s=\"\" %s=$ZYSQLNULL\n", PP_INDEX_RAW_VALUE, PP_INDEX_RAW_VALUE);
	if (is_date_col) {
		fprintf(memstream, " SET %s=$$Transform2UnixTime^%%ydboctoplanhelpers(%s", PP_INDEX_RAW_VALUE, PP_INDEX_RAW_VALUE);
		buffer_index = 0;
		tmpl_print_date_time_to_unix_time_args(&buffer, &buffer_len, &buffer_index,
						       get_sqlvaluetype_from_sqldatatype(column->data_type_struct.data_type, FALSE),
						       column->data_type_struct.format, FALSE, FALSE);
		fprintf(memstream, "%s)\n", buffer);
	} else if (is_bool_col) {
		fprintf(memstream, " SET %s=$$ForceBoolean^%%ydboctoplanhelpers(%s)\n", PP_INDEX_RAW_VALUE, PP_INDEX_RAW_VALUE);
	} /* else: no conversion needed -- the raw value is already in its usable form */
	buffer_index = 0;
	tmpl_print_expression(&buffer, &buffer_len, &buffer_index, expr_lp, &dummy_pplan, 0, 0);
	/* A date/time value converted to text (e.g. by CAST or ||) is printed in the output format of the session,
	 * which is the local variable %ydboctodatetimeoutputformat that only an octo or rocto process sets. The routine
	 * also runs in the processes that AIM starts to build the cross reference, and in the AIM trigger of any process
	 * that writes the global, e.g. an M application, where that variable does not exist (LVUNDEF). Where it exists,
	 * the text would follow the setting of the writer. So reject such an expression, as with pattern matches.
	 * Every conversion of a date/time value to text prints that variable name, so look for it in the M code.
	 */
	if (NULL != strstr(buffer, OCTOLIT_YDBOCTODATETIMEOUTPUTFORMAT)) {
		ERROR(ERR_FEATURE_NOT_IMPLEMENTED, "CREATE INDEX on an expression that converts a date/time value to text");
		yyerror(&expr->loc, NULL, NULL, NULL, NULL, NULL);
		free(buffer);
		fclose(memstream);
		free(outbuf);
		return 1;
	}

	fprintf(memstream, " SET %s=%s\n", PP_INDEX_RAW_VALUE, buffer);
	/* Add the "#" of "strcolval2aimsubs^%ydboctoplanhelpers" inline, so a change to it changes the body hash.
	 * "#"_$ZYSQLNULL is $ZYSQLNULL, so map NULL to "" before adding the "#".
	 */
	if (is_string_result) {
		fprintf(memstream, " QUIT \"#\"_$SELECT($ZYISSQLNULL(%s):\"\",1:%s)\n", PP_INDEX_RAW_VALUE, PP_INDEX_RAW_VALUE);
	} else {
		/* Add the "+" of "numcolval2aimsubs^%ydboctoplanhelpers" inline, for the same reason as the "#" above.
		 * An empty string stays an empty string, as there: +"" is 0.
		 */
		fprintf(memstream, " QUIT $SELECT($ZYISSQLNULL(%s):\"\",\"\"=%s:\"\",1:+%s)\n", PP_INDEX_RAW_VALUE,
			PP_INDEX_RAW_VALUE, PP_INDEX_RAW_VALUE);
	}
	free(buffer);
	fclose(memstream);

	ydb_mmrhash_128(outbuf + body_offset, outsize - body_offset, 0, &body_hash);
	ydb_mmrhash_128_hex(&body_hash, (unsigned char *)body_hash_out);
	body_hash_out[INDEX_XFORM_BODY_HASH_LEN] = '\0';
	*routine_name_out = routine_name;
	*routine_text_out = outbuf;
	*display_text_out = display_text;
	return 0;
}

/* Write the transform routine of an index expression, and register it
 *
 * "routine_text" comes from "generate_index_column_expression_routine()", and goes to the "routine_name" M file.
 * The file is registered under OCTOLIT_PLANDIRS, and under OCTOLIT_INDEXXFORMPLANS with its "body_hash".
 * OCTOLIT_PLANDIRS comes first. So a process that stops in between leaves a registered routine that has its "plandirs"
 * node, which "discardPlan()" needs to find its ".o" files and to count it. Or it leaves just the "plandirs" node,
 * which DISCARD ALL discards.
 *
 * Not "tableplans": CREATE INDEX/DROP INDEX sweep that list with "_ydboctoDiscardTablePlans".
 * Not "tablexrefplans": a plan-format upgrade sweeps that list (see "discardAllPlans^%ydboctoDiscard"), while it keeps
 * every index and its trigger.
 * AIM's trigger calls "$$XFORM^<this routine>" for as long as the cross reference exists.
 * Deleting the file under a live trigger would fail every INSERT/UPDATE/DELETE on the table with ZLINKFILE.
 * See comments on OCTOLIT_INDEXXFORMPLANS in octo.h for who does delete it.
 *
 * Returns 0 on success or 1 on failure (an ERROR will already have been issued).
 */
int write_index_column_expression_routine(SqlTable *table, char *routine_name, char *routine_text, char *body_hash) {
	ydb_buffer_t subs[5], value_buff;
	SqlValue    *value;
	FILE	    *output_file;
	char	     filename[OCTO_PATH_MAX];
	int	     status;

	status = get_full_path_of_generated_m_file(filename, sizeof(filename), &routine_name[1]);
	if (status)
		return 1;
	output_file = fopen(filename, "w");
	if (output_file == NULL) {
		ERROR(ERR_SYSCALL_WITH_ARG, "fopen()", errno, strerror(errno), filename);
		return 1;
	}
	SAFE_PRINTF(fprintf, output_file, NULL, NULL, "%s", routine_text);
	fsync(fileno(output_file));
	fclose(output_file);

	/* Keep the "plandirs" entry too: "discardPlan()" needs it to find every ".o" file of this routine */
	status = store_plandirs_gvn(filename);
	if (status)
		return 1;
	/* ^%ydboctoocto("indexxformplans",tableName,routine_name)=filename */
	YDB_STRING_TO_BUFFER(config->global_names.octo, &subs[0]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEXXFORMPLANS, &subs[1]);
	UNPACK_SQL_STATEMENT(value, table->tableName, value);
	YDB_STRING_TO_BUFFER(value->v.reference, &subs[2]);
	YDB_STRING_TO_BUFFER(routine_name, &subs[3]);
	YDB_STRING_TO_BUFFER(filename, &value_buff);
	status = ydb_set_s(&subs[0], 3, &subs[1], &value_buff);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1;
	/* ^%ydboctoocto("indexxformplans",tableName,routine_name,"bodyhash")=body_hash */
	YDB_LITERAL_TO_BUFFER(OCTOLIT_BODYHASH, &subs[4]);
	YDB_STRING_TO_BUFFER(body_hash, &value_buff);
	status = ydb_set_s(&subs[0], 4, &subs[1], &value_buff);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1;
	return 0;
}
