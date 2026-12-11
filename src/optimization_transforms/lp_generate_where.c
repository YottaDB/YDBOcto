/****************************************************************
 *								*
 * Copyright (c) 2019-2026 YottaDB LLC and/or its subsidiaries.	*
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

#include "octo.h"
#include "octo_types.h"
#include "logical_plan.h"

/* Returns a logical plan structure corresponding to the parse-tree structure "stmt".
 * 1) "root_stmt" is the top level parent of "stmt" in the parse tree. It is mostly NULL. Currently non-NULL only in case of
 *    CHECK constraints, and of the expression of an index made by CREATE INDEX, to indicate special processing. This
 *    parameter stays the same across recursive invocations.
 */
LogicalPlan *lp_generate_where(SqlStatement *stmt, SqlStatement *root_stmt) {
	LogicalPlan	       *ret = NULL, *cur_lp;
	LPActionType		type;
	SqlArray	       *array;
	SqlValue	       *value;
	SqlUnaryOperation      *unary;
	SqlBinaryOperation     *binary;
	SqlCoalesceCall	       *coalesce_call;
	SqlGreatest	       *greatest_call;
	SqlLeast	       *least_call;
	SqlNullIf	       *null_if;
	SqlFunctionCall	       *function_call;
	SqlAggregateFunction   *aggregate_function;
	SqlColumnAlias	       *column_alias;
	SqlColumn	       *column;
	SqlColumnList	       *cur_cl, *start_cl;
	SqlCaseStatement       *cas;
	SqlCaseBranchStatement *cas_branch, *cur_branch;
	SqlStatement	       *ret_type, *sql_function_name, *sql_function_hash;
	boolean_t		error_encountered = FALSE;
	SqlDataType		data_type;
	SqlOptionalKeyword     *keyword;

	assert(NULL != stmt);
	assert((NULL == root_stmt) || (insert_STATEMENT == root_stmt->type) || (update_STATEMENT == root_stmt->type)
	       || (create_index_STATEMENT == root_stmt->type));
	switch (stmt->type) {
	case value_STATEMENT:
		UNPACK_SQL_STATEMENT(value, stmt, value);
		switch (value->type) {
		case CALCULATED_VALUE:
			LP_GENERATE_WHERE(value->v.calculated, root_stmt, ret, error_encountered);
			if (NULL != ret) {
				ret->v.lp_default.group_by_column_num = value->group_by_fields.group_by_column_num;
			} else {
				assert((NULL == value->v.calculated) || (error_encountered));
			}
			break;
		case COERCE_TYPE:
			MALLOC_LP_2ARGS(ret, LP_COERCE_TYPE);
			ret->extra_detail.lp_coerce_type.coerce_type = value->u.coerce_type.coerced_type;
			ret->extra_detail.lp_coerce_type.pre_coerce_type = value->u.coerce_type.pre_coerced_type;
			LP_GENERATE_WHERE(value->v.coerce_target, root_stmt, ret->v.lp_default.operand[0], error_encountered);
			ret->v.lp_default.group_by_column_num = value->group_by_fields.group_by_column_num;
			break;
		case COLUMN_REFERENCE:
			/* If "root_stmt" is NULL, the caller is "lp_generate_constraint()" where a INSERT INTO or UPDATE
			 * is generating a logical plan for the UNIQUE constraint column list. In that case, we should not
			 * treat that as a column reference, but instead treat it as a string literal and so we generate
			 * a LP_VALUE plan by falling through to the "default:" case block below.
			 */
			if (NULL != root_stmt) {
				switch (root_stmt->type) {
				case insert_STATEMENT:
				case update_STATEMENT:;
					SqlInsertStatement *insert;
					SqlUpdateStatement *update;
					SqlJoin		   *join;
					SqlTableAlias	   *table_alias;

					if (insert_STATEMENT == root_stmt->type) {
						UNPACK_SQL_STATEMENT(insert, root_stmt, insert);
						UNPACK_SQL_STATEMENT(table_alias, insert->dst_table_alias_stmt, table_alias);
					} else {
						UNPACK_SQL_STATEMENT(update, root_stmt, update);
						UNPACK_SQL_STATEMENT(join, update->src_join, join);
						UNPACK_SQL_STATEMENT(table_alias, join->value, table_alias);
					}

					SqlColumnAlias *column_alias;
					column_alias = get_column_alias_from_column_name(value->v.string_literal, table_alias);
					if (insert_STATEMENT == root_stmt->type) {
						MALLOC_LP_2ARGS(ret, LP_INSERT_INTO_COL);
						ret->v.lp_insert_into_col.column_alias = column_alias;
					} else {
						MALLOC_LP_2ARGS(ret, LP_UPDATE_COL);
						ret->v.lp_update_col.column_alias = column_alias;
					}
					break;
				case delete_from_STATEMENT:
				default:
					assert(table_alias_STATEMENT == root_stmt->type);
					assert(FALSE); /* We should only pass column_alias_STATEMENT to this function in
							* the table_alias_STATEMENT case. Not a COLUMN_REFERENCE. Assert that.
							*/
					break;
				}
				break;
			}
			/* Note: Below comment is needed to avoid gcc [-Wimplicit-fallthrough=] warning */
			/* fall through */
		default:
			MALLOC_LP_2ARGS(ret, LP_VALUE);
			ret->v.lp_value.value = value;
			switch (value->type) {
			case BOOLEAN_VALUE:
			case INTEGER_LITERAL:
			case NUMERIC_LITERAL:
			case STRING_LITERAL:
			case NUL_VALUE:
			case FUNCTION_HASH:
			case FUNCTION_NAME:
			case COLUMN_REFERENCE:
			case PARAMETER_VALUE:
			case DATE_LITERAL:
			case TIME_LITERAL:
			case TIME_WITH_TIME_ZONE_LITERAL:
			case TIMESTAMP_LITERAL:
			case TIMESTAMP_WITH_TIME_ZONE_LITERAL:
				break;
			default:
				assert(FALSE);
				break;
			}
			break;
		}
		break;
	case binary_STATEMENT:
		UNPACK_SQL_STATEMENT(binary, stmt, binary);
		/// WARNING: We simply add the enum offset to find the type
		type = binary->operation + LP_ADDITION;
		/* Special case: Check for IN usage against a list of values */
		if (((LP_BOOLEAN_IN == type) || (LP_BOOLEAN_NOT_IN == type))
		    && (column_list_STATEMENT == binary->operands[1]->type)) {
			LogicalPlan *t;

			/* Walk through the column list, converting each right side value as appropriate. */
			UNPACK_SQL_STATEMENT(start_cl, binary->operands[1], column_list);
			LP_GENERATE_WHERE(binary->operands[0], root_stmt, t, error_encountered);
			MALLOC_LP_2ARGS(ret, type);
			ret->v.lp_default.operand[0] = t;
			error_encountered |= lp_generate_column_list(&ret->v.lp_default.operand[1], root_stmt, start_cl);
		} else {
			MALLOC_LP_2ARGS(ret, type);
			LP_GENERATE_WHERE(binary->operands[0], root_stmt, ret->v.lp_default.operand[0], error_encountered);
			LP_GENERATE_WHERE(binary->operands[1], root_stmt, ret->v.lp_default.operand[1], error_encountered);
		}
		ret->v.lp_default.group_by_column_num = binary->group_by_fields.group_by_column_num;
		ret->extra_detail.lp_date_time_operation.return_type = binary->date_time_return_type;
		if (binary->index_expression_match != NULL && ret->v.lp_default.operand[0] != NULL) {
			/* "match_index_expressions()" found an expression index on operand[0]. Wrap it for
			 * "lp_optimize_where_multi_equals_ands()". See comments on LpExtraIndexExpression.
			 */
			LogicalPlan *lp_index_expression, *lp_column_alias;

			MALLOC_LP_2ARGS(lp_index_expression, LP_INDEX_EXPRESSION);
			lp_index_expression->v.lp_default.operand[0] = ret->v.lp_default.operand[0];
			lp_index_expression->extra_detail.lp_index_expression.match = binary->index_expression_match;
			MALLOC_LP_2ARGS(lp_column_alias, LP_COLUMN_ALIAS);
			UNPACK_SQL_STATEMENT(lp_column_alias->v.lp_column_alias.column_alias,
					     binary->index_expression_match->column_alias_stmt, column_alias);
			lp_index_expression->extra_detail.lp_index_expression.lp_column_alias = lp_column_alias;
			ret->v.lp_default.operand[0] = lp_index_expression;
		}
		break;
	case unary_STATEMENT:
		UNPACK_SQL_STATEMENT(unary, stmt, unary);
		// WARNING: We simply add the enum offset to find the type
		type = unary->operation + LP_FORCE_NUM;
		MALLOC_LP_2ARGS(ret, type);
		LP_GENERATE_WHERE(unary->operand, root_stmt, ret->v.lp_default.operand[0], error_encountered);
		ret->v.lp_default.group_by_column_num = unary->group_by_fields.group_by_column_num;
		break;
	case array_STATEMENT:
		UNPACK_SQL_STATEMENT(array, stmt, array);
		MALLOC_LP_2ARGS(ret, LP_ARRAY);
		assert(NULL != array->argument);
		LP_GENERATE_WHERE(array->argument, root_stmt, ret->v.lp_default.operand[0], error_encountered);
		/* Note: the if check is needed in case of an error code path (e.g. ERR_SUBQUERY_ONE_COLUMN) */
		if (NULL != ret->v.lp_default.operand[0]) {
			/* ARRAY() syntax is used to convert single column'd return rows from a subquery to a SQL array.
			 * Accordingly, child plans of an array_STATEMENT/LP_ARRAY should always be one of the following choices.
			 * Note that this LP_SELECT_QUERY/LP_SET_OPERATION/LP_TABLE_VALUE needs to be converted to a SQL array.
			 */
			switch (ret->v.lp_default.operand[0]->type) {
			case LP_SELECT_QUERY:
			case LP_TABLE_VALUE:
				ret->v.lp_default.operand[0]->extra_detail.lp_select_query.to_array = TRUE;
				break;
			case LP_SET_OPERATION:
				ret->v.lp_default.operand[0]->extra_detail.lp_set_operation.to_array = TRUE;
				break;
			default:
				assert(FALSE);
				break;
			}
		}
		break;
	case coalesce_STATEMENT:
		UNPACK_SQL_STATEMENT(coalesce_call, stmt, coalesce);
		UNPACK_SQL_STATEMENT(start_cl, coalesce_call->arguments, column_list);
		MALLOC_LP_2ARGS(ret, LP_COALESCE_CALL);
		/* Walk through the column list, converting each right side value as appropriate. */
		error_encountered |= lp_generate_column_list(&ret->v.lp_default.operand[0], root_stmt, start_cl);
		break;
	case greatest_STATEMENT:
		UNPACK_SQL_STATEMENT(greatest_call, stmt, greatest);
		UNPACK_SQL_STATEMENT(start_cl, greatest_call->arguments, column_list);
		MALLOC_LP_2ARGS(ret, LP_GREATEST);
		/* Walk through the column list, converting each right side value as appropriate. */
		error_encountered |= lp_generate_column_list(&ret->v.lp_default.operand[0], root_stmt, start_cl);
		break;
	case least_STATEMENT:
		UNPACK_SQL_STATEMENT(least_call, stmt, least);
		UNPACK_SQL_STATEMENT(start_cl, least_call->arguments, column_list);
		MALLOC_LP_2ARGS(ret, LP_LEAST);
		/* Walk through the column list, converting each right side value as appropriate. */
		error_encountered |= lp_generate_column_list(&ret->v.lp_default.operand[0], root_stmt, start_cl);
		break;
	case null_if_STATEMENT:
		UNPACK_SQL_STATEMENT(null_if, stmt, null_if);
		MALLOC_LP_2ARGS(ret, LP_NULL_IF);
		LP_GENERATE_WHERE(null_if->left, root_stmt, ret->v.lp_default.operand[0], error_encountered);
		LP_GENERATE_WHERE(null_if->right, root_stmt, ret->v.lp_default.operand[1], error_encountered);
		break;
	case function_call_STATEMENT:
		UNPACK_SQL_STATEMENT(function_call, stmt, function_call);
		type = LP_FUNCTION_CALL;
		MALLOC_LP_2ARGS(ret, type);
		/* Add the parameter type list so that later stages can make use of information about date/time format type. */
		if (NULL != function_call->function_schema->v.create_function->parameter_type_list) {
			UNPACK_SQL_STATEMENT(ret->extra_detail.lp_function_call.schema_parameter_type_list,
					     function_call->function_schema->v.create_function->parameter_type_list,
					     parameter_type_list);
		}
		/* Place the SQL function name first for readability in DEBUG plan output. Note that this means we must skip over it
		 * in tmpl_print_expression.ctemplate to get to the relevant node containing the extrinsic function call.
		 */
		SQL_STATEMENT(sql_function_name, value_STATEMENT);
		MALLOC_STATEMENT(sql_function_name, value, SqlValue);
		sql_function_name->v.value->type = STRING_LITERAL;
		sql_function_name->v.value->v.string_literal
		    = function_call->function_schema->v.create_function->function_name->v.value->v.string_literal;
		LP_GENERATE_WHERE(sql_function_name, root_stmt, ret->v.lp_default.operand[0], error_encountered);

		/* Use an LP_COLUMN_LIST to store the LP_VALUEs used for the function's return type, extrinsic function name, and
		 * identifying hash.
		 */
		MALLOC_LP_2ARGS(ret->v.lp_default.operand[1], LP_COLUMN_LIST);
		GET_LP(cur_lp, ret, 1, LP_COLUMN_LIST);
		SQL_STATEMENT(sql_function_hash, value_STATEMENT);
		MALLOC_STATEMENT(sql_function_hash, value, SqlValue);
		sql_function_hash->v.value->type = STRING_LITERAL;
		sql_function_hash->v.value->v.string_literal
		    = function_call->function_schema->v.create_function->function_hash->v.value->v.string_literal;
		// Add the function's hash identified to the plan
		LP_GENERATE_WHERE(function_call->function_schema->v.create_function->function_hash, root_stmt,
				  cur_lp->v.lp_default.operand[0], error_encountered);
		MALLOC_LP_2ARGS(cur_lp->v.lp_default.operand[1], LP_COLUMN_LIST);
		GET_LP(cur_lp, cur_lp, 1, LP_COLUMN_LIST);
		// Add the function's extrinsic function name to the plan
		LP_GENERATE_WHERE(function_call->function_schema->v.create_function->extrinsic_function, root_stmt,
				  cur_lp->v.lp_default.operand[0], error_encountered);
		// Add the function's return type to the plan
		MALLOC_LP_2ARGS(cur_lp->v.lp_default.operand[1], LP_COLUMN_LIST);
		GET_LP(cur_lp, cur_lp, 1, LP_COLUMN_LIST);
		SQL_STATEMENT(ret_type, value_STATEMENT);
		MALLOC_STATEMENT(ret_type, value, SqlValue);
		data_type = function_call->function_schema->v.create_function->return_type->v.data_type_struct.data_type;
		ret_type->v.value->type = get_sqlvaluetype_from_sqldatatype(data_type, FALSE);
		ret_type->v.value->v.string_literal = get_user_visible_type_string(ret_type->v.value->type);
		if (IS_DATE_TIME_DATA_TYPE(data_type)) {
			ret_type->v.value->date_time_format_type
			    = function_call->function_schema->v.create_function->return_type->v.data_type_struct.format;
		}
		LP_GENERATE_WHERE(ret_type, root_stmt, cur_lp->v.lp_default.operand[0], error_encountered);

		UNPACK_SQL_STATEMENT(start_cl, function_call->parameters, column_list);
		// if there are no parameters, no need to walk the list
		if (NULL != start_cl->value) {
			error_encountered |= lp_generate_column_list(&cur_lp->v.lp_default.operand[1], root_stmt, start_cl);
		}
		break;
	case aggregate_function_STATEMENT:
		UNPACK_SQL_STATEMENT(aggregate_function, stmt, aggregate_function);
		assert((AGGREGATE_COUNT - AGGREGATE_COUNT_ASTERISK)
		       == (LP_AGGREGATE_FUNCTION_COUNT - LP_AGGREGATE_FUNCTION_COUNT_ASTERISK));
		assert((AGGREGATE_SUM - AGGREGATE_COUNT_ASTERISK)
		       == (LP_AGGREGATE_FUNCTION_SUM - LP_AGGREGATE_FUNCTION_COUNT_ASTERISK));
		assert((AGGREGATE_AVG - AGGREGATE_COUNT_ASTERISK)
		       == (LP_AGGREGATE_FUNCTION_AVG - LP_AGGREGATE_FUNCTION_COUNT_ASTERISK));
		assert((AGGREGATE_MIN - AGGREGATE_COUNT_ASTERISK)
		       == (LP_AGGREGATE_FUNCTION_MIN - LP_AGGREGATE_FUNCTION_COUNT_ASTERISK));
		assert((AGGREGATE_MAX - AGGREGATE_COUNT_ASTERISK)
		       == (LP_AGGREGATE_FUNCTION_MAX - LP_AGGREGATE_FUNCTION_COUNT_ASTERISK));
		assert((AGGREGATE_COUNT_DISTINCT - AGGREGATE_COUNT_ASTERISK)
		       == (LP_AGGREGATE_FUNCTION_COUNT_DISTINCT - LP_AGGREGATE_FUNCTION_COUNT_ASTERISK));
		assert((AGGREGATE_SUM_DISTINCT - AGGREGATE_COUNT_ASTERISK)
		       == (LP_AGGREGATE_FUNCTION_SUM_DISTINCT - LP_AGGREGATE_FUNCTION_COUNT_ASTERISK));
		assert((AGGREGATE_AVG_DISTINCT - AGGREGATE_COUNT_ASTERISK)
		       == (LP_AGGREGATE_FUNCTION_AVG_DISTINCT - LP_AGGREGATE_FUNCTION_COUNT_ASTERISK));
		assert((AGGREGATE_COUNT_DISTINCT_TABLE_ASTERISK - AGGREGATE_COUNT_ASTERISK)
		       == (LP_AGGREGATE_FUNCTION_COUNT_DISTINCT_TABLE_ASTERISK - LP_AGGREGATE_FUNCTION_COUNT_ASTERISK));
		assert((AGGREGATE_COUNT_TABLE_ASTERISK - AGGREGATE_COUNT_ASTERISK)
		       == (LP_AGGREGATE_FUNCTION_COUNT_TABLE_ASTERISK - LP_AGGREGATE_FUNCTION_COUNT_ASTERISK));
		assert((AGGREGATE_LAST - AGGREGATE_COUNT_ASTERISK) == (LP_AGGREGATE_LAST - LP_AGGREGATE_FUNCTION_COUNT_ASTERISK));
		assert(AGGREGATE_COUNT_ASTERISK <= aggregate_function->type);
		assert(AGGREGATE_LAST > aggregate_function->type);
		type = LP_AGGREGATE_FUNCTION_COUNT_ASTERISK + (aggregate_function->type - AGGREGATE_COUNT_ASTERISK);
		assert(IS_TYPE_LP_AGGREGATE(type));
		MALLOC_LP_2ARGS(ret, type);
		ret->extra_detail.lp_aggregate_function.param_type = aggregate_function->param_type;
		UNPACK_SQL_STATEMENT(cur_cl, aggregate_function->parameter, column_list);
		assert((NULL != cur_cl->value) || (LP_AGGREGATE_FUNCTION_COUNT_ASTERISK == type));
		assert((NULL == cur_cl->value) || (LP_AGGREGATE_FUNCTION_COUNT_ASTERISK != type));
		if (NULL != cur_cl->value) {
			error_encountered |= lp_generate_column_list(&ret->v.lp_default.operand[0], root_stmt, cur_cl);
		}
		// Set `lp_aggregate_function.unique_id` so that the aggregate can be attached later on to the correct physical plan
		if (NULL != aggregate_function->table_alias_stmt) {
			// The aggregate is associated to aggregate_function->table_alias_stmt, store its unique_id
			SqlTableAlias *aggr_table_alias;
			UNPACK_SQL_STATEMENT(aggr_table_alias, aggregate_function->table_alias_stmt, table_alias);
			ret->extra_detail.lp_aggregate_function.unique_id = aggr_table_alias->unique_id;
		} else {
			ret->extra_detail.lp_aggregate_function.unique_id = 0;
		}
		break;
	case column_STATEMENT:
		MALLOC_LP_2ARGS(ret, LP_COLUMN);
		UNPACK_SQL_STATEMENT(ret->v.lp_column.column, stmt, column);
		break;
	case column_alias_STATEMENT:
		UNPACK_SQL_STATEMENT(column_alias, stmt, column_alias);
		if ((NULL != root_stmt) && (create_index_STATEMENT == root_stmt->type)) {
			/* The column of an index expression, in the routine that computes the expression from the column's value
			 * (see "generate_index_column_expression_routine()"). It cannot be an EXTRACT column.
			 */
			MALLOC_LP_2ARGS(ret, LP_INDEX_EXPRESSION_COL);
			ret->v.lp_index_expr_col.column_alias = column_alias;
			break;
		}
		// Check whether the given column is a calculated (`EXTRACT`) column referencing a SQL function
		if ((column_STATEMENT == column_alias->column->type) && (NULL != column_alias->column->v.column->keywords)) {
			UNPACK_SQL_STATEMENT(column, column_alias->column, column);
			keyword = get_keyword(column, OPTIONAL_EXTRACT);
			if ((NULL != keyword) && (CALCULATED_VALUE == keyword->v->v.value->type)) {
				/* This column is an `EXTRACT` column referencing a SQL function. In that case, we need to generate
				 * a logical plan for the SQL function call (`SqlFunctionCall`) that can later be passed to
				 * `tmpl_print_expression()` during physical plan generation.
				 *
				 * So, do that here and store the pointer to this logical plan in the column alias for later
				 * reference. Otherwise, this pointer will be NULL to signal to `tmpl_column_reference()` that there
				 * is no SQL function call to emit.
				 *
				 * In that case, assuming there is an `EXTRACT` keyword at all, `tmpl_emit_source()` will be called
				 * with a simple string containing M code, instead of calling `tmpl_print_expression()`) with a
				 * logical plan.
				 */
				SqlValueType   type;
				SqlStatement  *extract_stmt;
				SqlColumnList *dependencies;

				extract_stmt = copy_sql_statement(keyword->v);
				dependencies = NULL;
				qualify_extract_function(
				    extract_stmt, column_alias->table_alias_stmt->v.table_alias->table->v.create_table, &type,
				    FALSE, column_alias->table_alias_stmt->v.table_alias, NULL, &dependencies);
				column_alias->extract_lp = lp_generate_where(extract_stmt, NULL);
				assert(LP_FUNCTION_CALL == column_alias->extract_lp->type);
				column_alias->extract_lp->extra_detail.lp_function_call.is_extract_column_value = TRUE;
			}
		} else {
			column_alias->extract_lp = NULL;
		}
		MALLOC_LP_2ARGS(ret, LP_COLUMN_ALIAS);
		UNPACK_SQL_STATEMENT(ret->v.lp_column_alias.column_alias, stmt, column_alias);
		break;
	case cas_STATEMENT:
		MALLOC_LP_2ARGS(ret, LP_CASE);
		UNPACK_SQL_STATEMENT(cas, stmt, cas);
		// First put in the default branch, if needed, and value
		MALLOC_LP(cur_lp, ret->v.lp_default.operand[0], LP_CASE_STATEMENT);
		LP_GENERATE_WHERE(cas->value, root_stmt, cur_lp->v.lp_default.operand[0], error_encountered);
		if (NULL != cas->optional_else) {
			LP_GENERATE_WHERE(cas->optional_else, root_stmt, cur_lp->v.lp_default.operand[1], error_encountered);
		}
		UNPACK_SQL_STATEMENT(cas_branch, cas->branches, cas_branch);
		cur_branch = cas_branch;
		MALLOC_LP(cur_lp, ret->v.lp_default.operand[1], LP_CASE_BRANCH);
		do {
			LogicalPlan *t;

			MALLOC_LP(t, cur_lp->v.lp_default.operand[0], LP_CASE_BRANCH_STATEMENT);
			LP_GENERATE_WHERE(cur_branch->condition, root_stmt, t->v.lp_default.operand[0], error_encountered);
			LP_GENERATE_WHERE(cur_branch->value, root_stmt, t->v.lp_default.operand[1], error_encountered);
			cur_branch = cur_branch->next;
			if (cur_branch != cas_branch) {
				MALLOC_LP_2ARGS(cur_lp->v.lp_default.operand[1], LP_CASE_BRANCH);
				GET_LP(cur_lp, cur_lp, 1, LP_CASE_BRANCH);
			}
		} while (cur_branch != cas_branch);
		ret->v.lp_default.group_by_column_num = cas->group_by_fields.group_by_column_num;
		break;
	case keyword_STATEMENT:
		assert(OPTIONAL_DEFAULT == stmt->v.keyword->keyword);
		MALLOC_LP_2ARGS(ret, LP_KEYWORDS);
		ret->v.lp_keywords.keywords = stmt->v.keyword;
		break;
	case set_operation_STATEMENT:
	case table_alias_STATEMENT:
		ret = generate_logical_plan(stmt);
		OPTIMIZE_LOGICAL_PLAN_OUTERMOST_CALL(ret, FALSE);
		break;
	case select_STATEMENT:
		// This should never happen, as all select statements are now wrapped in a table_alias
	case create_table_STATEMENT:
	case table_value_STATEMENT:
		// In most other cases, we expect that this can be, but not here because a table can't exist
		// in a WHERE/HAVING/ON clause. Only a column reference that links to a table can exist.
	default:
		ERROR(ERR_UNKNOWN_KEYWORD_STATE, "");
		assert(FALSE);
		ret = NULL;
		break;
	}
	/* Examine "error_encountered" variable to see if any errors were encountered inside LP_GENERATE_WHERE.
	 * If so, propagate this error back to caller so it can stop logical plan stage (i.e. not proceed to physical plan).
	 */
	return (error_encountered ? NULL : ret);
}
