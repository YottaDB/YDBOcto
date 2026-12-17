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

/* Call "visit()" on each leaf of an index expression
 *
 * Recursively calls "visit(leaf_ptr, ctx)" on each leaf inside "*stmt_ptr": every column reference, literal and
 * function name. "visit" may modify the leaf in place or replace "*leaf_ptr" outright.
 * A leaf is a "value_STATEMENT", or a "column_alias_STATEMENT" in a qualified query's WHERE clause.
 * "visit" also gets each COERCE_TYPE value, which holds a cast's size and scale. It may modify that but not replace it.
 * Walks the expression as "qualify_create_index_expression_helper()" (src/qualify_create_index.c) does. Before this
 * is ever called, that function (for a CREATE INDEX expression) or "is_index_expression_candidate()" (for a query
 * expression) has confirmed that the expression contains exactly one distinct column reference and none of the node
 * types that would make this unreachable (aggregates, subqueries). Callers
 * operate on a private copy of the expression, not the AST as persisted to the catalog, which stays in its
 * portable form, as it was before any rewrite.
 */
void walk_index_expression_leaves(SqlStatement **stmt_ptr, void (*visit)(SqlStatement **leaf_ptr, void *ctx), void *ctx) {
	SqlStatement *stmt;

	stmt = *stmt_ptr;
	if (stmt == NULL)
		return;
	switch (stmt->type) {
	case value_STATEMENT:;
		SqlValue *value;

		UNPACK_SQL_STATEMENT(value, stmt, value);
		switch (value->type) {
		case CALCULATED_VALUE:
			walk_index_expression_leaves(&value->v.calculated, visit, ctx);
			break;
		case COERCE_TYPE:
			visit(stmt_ptr, ctx);
			walk_index_expression_leaves(&value->v.coerce_target, visit, ctx);
			break;
		default:
			/* A column reference, literal or function name */
			visit(stmt_ptr, ctx);
			break;
		}
		break;
	case column_alias_STATEMENT:
		/* A column reference of a query, already qualified */
		visit(stmt_ptr, ctx);
		break;
	case binary_STATEMENT:;
		SqlBinaryOperation *binary;

		UNPACK_SQL_STATEMENT(binary, stmt, binary);
		walk_index_expression_leaves(&binary->operands[0], visit, ctx);
		walk_index_expression_leaves(&binary->operands[1], visit, ctx);
		break;
	case unary_STATEMENT:;
		SqlUnaryOperation *unary;

		UNPACK_SQL_STATEMENT(unary, stmt, unary);
		walk_index_expression_leaves(&unary->operand, visit, ctx);
		break;
	case function_call_STATEMENT:;
		SqlFunctionCall *fc;

		UNPACK_SQL_STATEMENT(fc, stmt, function_call);
		walk_index_expression_leaves(&fc->function_name, visit, ctx);
		walk_index_expression_leaves(&fc->parameters, visit, ctx);
		break;
	case coalesce_STATEMENT:;
		SqlCoalesceCall *coalesce_call;

		UNPACK_SQL_STATEMENT(coalesce_call, stmt, coalesce);
		walk_index_expression_leaves(&coalesce_call->arguments, visit, ctx);
		break;
	case greatest_STATEMENT:;
		SqlGreatest *greatest_call;

		UNPACK_SQL_STATEMENT(greatest_call, stmt, greatest);
		walk_index_expression_leaves(&greatest_call->arguments, visit, ctx);
		break;
	case least_STATEMENT:;
		SqlLeast *least_call;

		UNPACK_SQL_STATEMENT(least_call, stmt, least);
		walk_index_expression_leaves(&least_call->arguments, visit, ctx);
		break;
	case null_if_STATEMENT:;
		SqlNullIf *null_if;

		UNPACK_SQL_STATEMENT(null_if, stmt, null_if);
		walk_index_expression_leaves(&null_if->left, visit, ctx);
		walk_index_expression_leaves(&null_if->right, visit, ctx);
		break;
	case cas_STATEMENT:;
		SqlCaseStatement *cas;

		UNPACK_SQL_STATEMENT(cas, stmt, cas);
		walk_index_expression_leaves(&cas->value, visit, ctx);
		walk_index_expression_leaves(&cas->branches, visit, ctx);
		walk_index_expression_leaves(&cas->optional_else, visit, ctx);
		break;
	case cas_branch_STATEMENT:;
		SqlCaseBranchStatement *cas_branch, *cur_branch;

		UNPACK_SQL_STATEMENT(cas_branch, stmt, cas_branch);
		cur_branch = cas_branch;
		do {
			walk_index_expression_leaves(&cur_branch->value, visit, ctx);
			walk_index_expression_leaves(&cur_branch->condition, visit, ctx);
			cur_branch = cur_branch->next;
		} while (cur_branch != cas_branch);
		break;
	case column_list_STATEMENT:;
		SqlColumnList *column_list, *cur_column_list;

		UNPACK_SQL_STATEMENT(column_list, stmt, column_list);
		cur_column_list = column_list;
		do {
			walk_index_expression_leaves(&cur_column_list->value, visit, ctx);
			cur_column_list = cur_column_list->next;
		} while (cur_column_list != column_list);
		break;
	default:
		/* Unreachable: "qualify_create_index_expression()" already rejected every other node type
		 * (aggregates, subqueries) that could appear in an "index_elem_list" expression. That includes an
		 * array, as the argument of ARRAY() is a subquery. And "is_index_expression_candidate()" lets none of
		 * them through in the expression of a query.
		 */
		assert(FALSE);
		break;
	}
}

/* Prepare a leaf of an index expression to print in its transform routine
 *
 * "walk_index_expression_leaves()" visitor. Prepares the expression to print as the body of the transform routine:
 *   Replaces the single COLUMN_REFERENCE leaf with "column_alias_stmt".
 *   Resets each cast's size and scale parameter index to 0, so "tmpl_print_expression()" prints their values inline,
 *   not as cursor parameters this routine has no cursor for.
 */
static void prepare_routine_leaf(SqlStatement **leaf_ptr, void *column_alias_stmt) {
	SqlValue *value;

	/* The only leaf that is not a value is the qualified column of a query (column_alias_STATEMENT). This expression
	 * is that of a CREATE INDEX statement, whose column is still a COLUMN_REFERENCE value.
	 */
	assert(value_STATEMENT == (*leaf_ptr)->type);
	UNPACK_SQL_STATEMENT(value, *leaf_ptr, value);
	if (value->type == COLUMN_REFERENCE) {
		*leaf_ptr = (SqlStatement *)column_alias_stmt;
	} else if (value->type == COERCE_TYPE) {
		value->u.coerce_type.coerced_type.size_or_precision_parameter_index = 0;
		value->u.coerce_type.coerced_type.scale_parameter_index = 0;
	}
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
 * Other result types (date/time, boolean) are rejected with ERR_FEATURE_NOT_IMPLEMENTED. Queries would not use them.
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
 *   "*routine_text_out" to the routine's full M source, "malloc"ed; the caller must "free()" it.
 *   "body_hash_out" (INDEX_XFORM_BODY_HASH_LEN + 1 bytes) to the hex hash of the routine body.
 *   The body is every line after the leading ";;" comment header.
 *   The header is not hashed, so that a change to its wording does not rebuild the AIM data.
 * Returns 1 on failure (an ERROR will already have been issued).
 */
int generate_index_column_expression_routine(SqlTable *table, SqlColumn *column, SqlStatement *expr, char **routine_name_out,
					     char **routine_text_out, char *body_hash_out) {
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
	boolean_t	    is_multi_level_piece;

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

	/* Type-check a private copy to get the result type. This also resets each literal's parameter index to 0,
	 * so "tmpl_print_expression()" prints literals inline, not as cursor parameters this routine has no cursor for.
	 * The caller's "expr" stays untouched, so its display text does not change.
	 */
	expr_copy = copy_sql_statement(expr);
	if (get_index_expression_result_type(expr_copy, table, &result_type))
		return 1;
	switch (result_type) {
	case STRING_LITERAL:
		is_string_result = TRUE;
		break;
	case INTEGER_LITERAL:
	case NUMERIC_LITERAL:
		is_string_result = FALSE;
		break;
	default:;
		char feature[128];

		snprintf(feature, sizeof(feature), "CREATE INDEX on an expression of type %s",
			 get_user_visible_type_string(result_type));
		ERROR(ERR_FEATURE_NOT_IMPLEMENTED, feature);
		yyerror(&expr->loc, NULL, NULL, NULL, NULL, NULL);
		return 1;
	}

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
	walk_index_expression_leaves(&expr_copy, prepare_routine_leaf, column_alias_stmt);
	expr_lp = lp_generate_where(expr_copy, root_stmt);

	memset(&dummy_pplan, 0, sizeof(PhysicalPlan));
	buffer_len = INIT_M_ROUTINE_LENGTH;
	buffer = calloc(buffer_len, sizeof(char));
	buffer_index = 0;

	/* Compute a routine name unique per (table, real column, expression): the same expression on two different
	 * tables/columns must not collide, and -- per comments on "SqlKey.index_column_expression_routine" -- two
	 * different expressions on the SAME column must not collide either.
	 *
	 * The expression is hashed as its canonical display text, which is what "\d" shows and what a query is matched
	 * by, and not as the text that was typed. So "upper(firstname)" and "UPPER( names.firstName )" get the same
	 * routine name. That name is also the key of the AIM cross reference, so two indexes that spell one expression
	 * differently share one cross reference, as two indexes on one column do. The header of the routine has the
	 * same text, so the routine does not depend on which of the indexes was created last.
	 */
	display_text = get_index_expression_display_text(expr, column);
	if (NULL == display_text) {
		/* The text could not be built. The error is already issued. */
		free(buffer);
		return 1;
	}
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
	return 0;
}

/* Write the transform routine of an index expression, and register it
 *
 * Writes "routine_text" (from "generate_index_column_expression_routine()") to the "routine_name" M file.
 * Then registers the file under OCTOLIT_PLANDIRS, and under OCTOLIT_INDEXXFORMPLANS with its "body_hash".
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
