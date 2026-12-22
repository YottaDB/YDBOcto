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

#ifndef TEMPLATE_HELPERS_H
#define TEMPLATE_HELPERS_H

#include "logical_plan.h"
#include "physical_plan.h"

// Macros to make life easier
/// WARNING: this macro assumes the presence of global_buffer, buffer_len, buffer_index
#define TMPL(fn, ...) fn(global_buffer, buffer_len, buffer_index, ##__VA_ARGS__);

// This does not put a trailing semicolon
#define TEMPLATE(name, ...) void name(char **global_buffer, uint64_t *buffer_len, uint64_t *buffer_index, ##__VA_ARGS__)

/// WARNING: this macro assumes the presence of global_buffer, buffer_len, buffer_index
#define TEMPLATE_SNPRINTF(...)                                                                                  \
	do {                                                                                                    \
		boolean_t retry;                                                                                \
		uint64_t  written;                                                                              \
                                                                                                                \
		retry = FALSE;                                                                                  \
		written = snprintf(*global_buffer + *buffer_index, *buffer_len - *buffer_index, ##__VA_ARGS__); \
		if (written >= *buffer_len - *buffer_index) {                                                   \
			retry = TRUE;                                                                           \
			resize_tmpl_buffer(global_buffer, buffer_len, buffer_index);                            \
			continue;                                                                               \
		}                                                                                               \
		*buffer_index += written;                                                                       \
		if (!retry)                                                                                     \
			break;                                                                                  \
	} while (TRUE);

/* Define PP_* (stands for Physical Plan) macros which correspond to literals (numerics/strings) that are used in
 * various parts of the "*.ctemplate" files in Octo code (all deal with physical plans).
 * Using the macros avoids duplication of the literal.
 */

/* Note: The below PP_* macros contain double-quotes within the string literal (hence the use of \") as they are used
 *       inside the tmpl_*.ctemplate functions. Not having that will cause generated M code to contain just OrderBy
 *       instead of "OrderBy" as the subscript in an lvn.
 */
#define PP_ORDER_BY	  "\"OrderBy\""
#define PP_GROUP_BY	  "\"GroupBy\""
#define PP_ROW_COUNT	  "\"RowCount\""    /* Note: This has to be maintained in sync with OCTOLIT_ROW_COUNT */
#define PP_KEYS		  "\"keys\""	    /* Note: This has to be maintained in sync with OCTOLIT_KEYS */
#define PP_PARAMETERS	  "\"parameters\""  /* Note: This has to be maintained in sync with OCTOLIT_PARAMETERS */
#define PP_XREF_STATUS	  "\"xref_status\"" /* Note: This has to be maintained in sync with OCTOLIT_XREF_STATUS */
#define PP_OCTO_LEFT_JOIN "octoLeftJoin"    /* Note: This has to be maintained in sync with OCTO_LEFT_JOIN_LIT */
#define PP_OCTO_EXTRACT	  "octoExtract"	    /* Note: This has to be maintained in sync with OCTO_EXTRACT_LIT */
#define PP_OCTO_ITERATOR  "octoIterator"    /* Note: This has to be maintained in sync with OCTO_ITERATOR_LIT */
// Set prefixes for YDB global and local variables nodes, i.e. "^" and "", respectively
#define PP_GLOBAL_PREFIX "^"
#define PP_LOCAL_PREFIX	 ""

/* Note: The below PP_* macros do not contain double-quotes within the string literal */
#define PP_COL		 "col"
#define PP_COL_META_DATA "colMetaData"
#define PP_KEY_COLUMN	 "keyCol"

/* The parameter of the routine that computes the expression of an index: the raw value that AIM passes to it.
 *
 * The routine runs in the AIM trigger of the process that updates the table, which may be any M application, and may
 * call a function made with CREATE FUNCTION. That function sees the local variables of its caller. So the name has the
 * "%ydbocto" prefix, as other local variables that Octo's generated code shares with user M code do.
 */
#define PP_INDEX_RAW_VALUE "%ydboctoRawValue"

#define PP_VAL                                                                                \
	"val" /* Note: This variable is easy to read in generated M code but should be used   \
	       * only when we are guaranteed that we won't be invoking user M code. In that   \
	       * case we cannot use such simple variable names as it can cause namespace      \
	       * collisions with user created local variable names. In that case use the      \
	       * PP_YDB_OCTO_* variables as they will have a `%ydbocto` prefix in the name.   \
	       * Makes it harder to read the M code but need it for correctness just in case. \
	       */
#define PP_XREF_COLUMN		"xrefCol"
#define PP_YDB_OCTO_CTX		"%ydboctoctx" /* YDBOcto#1146: holds the table/column of the column being computed/iterated */
#define PP_YDB_OCTO_EXPR	"%ydboctoexpr"
/* Inline form of "SET %ydboctoexpr=$$str2mval^%ydboctoplanhelpers(%ydboctoexpr)" for the common case of a string
 * shorter than 127 bytes (1-byte length header); other lengths still call the helper. Saves an extrinsic call per
 * column per row. Must stay in sync with str2mval^%ydboctoplanhelpers.
 *
 * Similarly, the templates emit $$ForceNumeric^%ydboctoplanhelpers(E) as +(E) and $$strcolval2aimsubs^%ydboctoplanhelpers(E)
 * as ("#"_(E)). The parentheses are needed as M evaluates operators strictly left to right.
 */
#define STR2MVAL_INLINE_RHS                                                                   \
	"$SELECT($ZYISSQLNULL(" PP_YDB_OCTO_EXPR "):$ZCHAR(0),127>$ZLENGTH(" PP_YDB_OCTO_EXPR \
	"):$ZCHAR(1+$ZLENGTH(" PP_YDB_OCTO_EXPR "))_" PP_YDB_OCTO_EXPR ",1:$$str2mval^%ydboctoplanhelpers(" PP_YDB_OCTO_EXPR "))"
#define PP_YDB_OCTO_G		"%ydboctog"
#define PP_YDB_OCTO_I		"%ydboctoi"
#define PP_YDB_OCTO_IN		"%ydboctoin"
#define PP_YDB_OCTO_P		"%ydboctop"
#define PP_YDB_OCTO_UPD		"%ydboctoUPD" /* see comment in tmpl_update_table.ctemplate for its purpose */
#define PP_YDB_OCTO_Z		"%ydboctoz"
#define PP_YDB_OCTO_ZDISTINCT	"%ydboctozdistinct"
#define PP_YDB_OCTO_ZDUPLICATE	"%ydboctozduplicate"
#define PP_YDB_OCTO_ZLIMIT	"%ydboctozlimit"
#define PP_YDB_OCTO_ZKEYFIX	"%ydboctozkeyfix"
#define PP_YDB_OCTO_ZLIKEPREFIX "%ydboctozlikeprefix" /* see "tmpl_like_prefix_init.ctemplate" (YDBOcto#1189) */
#define PP_YDB_OCTO_NULLFLAG	"%ydboctonullflag"
#define PP_CONVERT_TO_UNIX_TIME "$$Transform2UnixTime^%ydboctoplanhelpers("

#define PLAN_LINE_START "    " /* 4 spaces start an M line in the generated plan */

/* YDBOcto#1146 : Moves the column-attached keyword expression that was just emitted -- the bytes of the emit buffer
 * from SAVE_INDEX up to the current position -- under an "octoExtractNN" (TYPE == CtxLabelType_Extract) or
 * "octoIteratorNN" (TYPE == CtxLabelType_Iterator) label, and emits a call to that label in its place. The label
 * NEWs and SETs "%ydboctoctx" so that "$$tableName^%ydboctoplanhelpers()" and "$$columnName^%ydboctoplanhelpers()"
 * report TABLE_NAME and COLUMN_NAME while the expression is being evaluated, and so that any enclosing column's
 * context is restored when the extrinsic returns. An expression that does not directly call an M function is left where it is (see
 * "ctx_label_needed()"): nothing in it could read the context, so the label would only add cost.
 *
 * WARNING: this macro assumes the presence of global_buffer, buffer_len, buffer_index.
 */
#define EMIT_CTX_LABEL_CALL(TYPE, TABLE_NAME, COLUMN_NAME, SAVE_INDEX)                                                          \
	{                                                                                                                       \
		uint64_t ctx_body_len;                                                                                          \
		int	 ctx_label_num;                                                                                         \
                                                                                                                                \
		assert(SAVE_INDEX <= *buffer_index);                                                                            \
		ctx_body_len = *buffer_index - (SAVE_INDEX);                                                                    \
		if (ctx_label_needed(*global_buffer + (SAVE_INDEX), ctx_body_len)) {                                            \
			ctx_label_num                                                                                           \
			    = ctx_label_stash(TYPE, TABLE_NAME, COLUMN_NAME, *global_buffer + (SAVE_INDEX), ctx_body_len);      \
			/* Rewind past the expression we just emitted; it now lives in the label body instead. */               \
			*buffer_index = (SAVE_INDEX);                                                                           \
			TEMPLATE_SNPRINTF("$$%s%d()", ((CtxLabelType_Iterator == (TYPE)) ? PP_OCTO_ITERATOR : PP_OCTO_EXTRACT), \
					  ctx_label_num);                                                                       \
		}                                                                                                               \
	}

/* Sets output parameters "DELIM" and "IS_DOLLAR_CHAR" based on input parameters "TABLE" "COLUMN" and "IS_TRIGGER".
 *
 * YDBOcto#1108: A piece-of-piece (chained "DELIMS (..) PIECES (..)") column carries its per-level delimiters as a
 * "value_list_STATEMENT" (not a single "value_STATEMENT"). Those per-level delimiters are walked together with the
 * PIECE list when emitting the nested "$PIECE(...)" calls, so the single-valued "DELIM"/"IS_DOLLAR_CHAR" do not apply.
 * The macro handles that case itself (yielding DELIM=NULL) so callers need no special-case code around it.
 */
#define SET_DELIM_AND_IS_DOLLAR_CHAR(TABLE, COLUMN, IS_TRIGGER, DELIM, IS_DOLLAR_CHAR)              \
	{                                                                                           \
		SqlValue *value;                                                                    \
                                                                                                    \
		if (COLUMN->delim) {                                                                \
			if (value_list_STATEMENT == COLUMN->delim->type) {                          \
				/* Piece-of-piece column: per-level delimiters live in the value    \
				 * list, handled by the nested "$PIECE(...)" emission logic. */     \
				DELIM = NULL;                                                       \
				IS_DOLLAR_CHAR = FALSE;                                             \
			} else {                                                                    \
				UNPACK_SQL_STATEMENT(value, COLUMN->delim, value);                  \
				DELIM = value->v.string_literal;                                    \
				IS_DOLLAR_CHAR = (DELIM_IS_DOLLAR_CHAR == DELIM[0] ? TRUE : FALSE); \
				DELIM = &value->v.string_literal[1];                                \
			}                                                                           \
		} else if (TABLE->delim) {                                                          \
			UNPACK_SQL_STATEMENT(keyword, TABLE->delim, keyword);                       \
			UNPACK_SQL_STATEMENT(value, keyword->v, value);                             \
			DELIM = value->v.string_literal;                                            \
			IS_DOLLAR_CHAR = (DELIM_IS_DOLLAR_CHAR == DELIM[0] ? TRUE : FALSE);         \
			DELIM = &value->v.string_literal[1];                                        \
		} else {                                                                            \
			IS_DOLLAR_CHAR = FALSE;                                                     \
			DELIM = (IS_TRIGGER ? NULL : COLUMN_DELIMITER);                             \
		}                                                                                   \
	}

/* Macro to set a lvn to track which column numbers have had their "PP_COL(i)" fields initialized in generated M code.
 * Sets the "lvName(colNum)" lvn to "" based on input parameters "lvName" and "colNum".
 * Currently used by UPDATE command template M code generation logic.
 */
#define SET_TBL_CONSTRAINT_LVN(lvName, colNum)                                                          \
	{                                                                                               \
		ydb_buffer_t sub;                                                                       \
		char	     numbuf[INT32_TO_STRING_MAX + 1];                                           \
                                                                                                        \
		sub.buf_addr = numbuf;                                                                  \
		sub.len_alloc = sizeof(numbuf);                                                         \
		sub.len_used = snprintf(sub.buf_addr, sub.len_alloc, "%d", colNum);                     \
                                                                                                        \
		int status;                                                                             \
		status = ydb_set_s(lvName, 1, &sub, NULL);                                              \
		assert(YDB_OK == status);                                                               \
		UNUSED(status); /* needed to avoid [-Wunused-but-set-variable] warning from compiler */ \
	}

/* Given a "lvName" and "colNum", this macro sets "isLvnSet" to a non-zero value if "lvName(colNum)" is a defined lvn
 * (by a prior call to SET_TBL_CONSTRAINT_LVN) and 0 otherwise. Currently used by UPDATE command template M code generation logic.
 */
#define IS_TBL_CONSTRAINT_LVN_SET(lvName, colNum, isLvnSet)                                             \
	{                                                                                               \
		ydb_buffer_t sub;                                                                       \
		char	     numbuf[INT32_TO_STRING_MAX + 1];                                           \
                                                                                                        \
		sub.buf_addr = numbuf;                                                                  \
		sub.len_alloc = sizeof(numbuf);                                                         \
		sub.len_used = snprintf(sub.buf_addr, sub.len_alloc, "%d", colNum);                     \
                                                                                                        \
		int status;                                                                             \
		status = ydb_data_s(lvName, 1, &sub, &isLvnSet);                                        \
		assert(YDB_OK == status);                                                               \
		UNUSED(status); /* needed to avoid [-Wunused-but-set-variable] warning from compiler */ \
	}

#define IS_COMPARE_OP(type)                                                                                        \
	((LP_BOOLEAN_EQUALS == type) || (LP_BOOLEAN_LESS_THAN == type) || (LP_BOOLEAN_LESS_THAN_OR_EQUALS == type) \
	 || (LP_BOOLEAN_GREATER_THAN == type) || (LP_BOOLEAN_GREATER_THAN_OR_EQUALS == type) || (LP_BOOLEAN_NOT_EQUALS == type))

enum EmitSourceForm {
	EmitSourceForm_Value,
	EmitSourceForm_Trigger,
	EmitSourceForm_Insert,
	EmitSourceForm_NoKeyCol,
	EmitSourceForm_UpdateKeyCol,
	EmitSourceForm_AIM,
	EmitSourceForm_KeyFix,
	EmitSourceForm_Octo617,
	EmitSourceForm_Octo617Min,
	EmitSourceForm_Octo617Max,
	EmitSourceForm_KeyFixEnd,
};

typedef enum {
	InvokeDeferredPlan_ANY_ALL,
	InvokeDeferredPlan_EXISTS,
	InvokeDeferredPlan_IN,
	InvokeDeferredPlan_SELECT_SET_VALUES,
	InvokeDeferredPlan_TABLEJOIN,
} InvokeDeferredPlanType;

typedef enum {
	ConstraintColIList,
	ConstraintColNameList,
	ConstraintColNullList,
	ConstraintColValList,
	ConstraintSetColIList,
	ConstraintColChangedList,
} ConstraintColListType;

typedef enum {
	UniqueConstraintLoopNotUpdate,
	UniqueConstraintLoopUpdate,
	UniqueConstraintLoopMax,
} UniqueConstraintLoopType;

void resize_tmpl_buffer(char **global_buffer, uint64_t *buffer_len, uint64_t *buffer_index);

TEMPLATE(tmpl_print_dots, int dots);
TEMPLATE(tmpl_physical_plan, PhysicalPlan *pplan);
TEMPLATE(tmpl_insert_into, PhysicalPlan *pplan);
TEMPLATE(tmpl_delete_from, PhysicalPlan *pplan);
TEMPLATE(tmpl_delete_record_from_table, PhysicalPlan *pplan, int dot_count);
TEMPLATE(tmpl_update_key_source, PhysicalPlan *pplan, boolean_t pre_update);
TEMPLATE(tmpl_update_record_in_table, PhysicalPlan *pplan, int dot_count);
TEMPLATE(tmpl_update_table, PhysicalPlan *pplan);
TEMPLATE(tmpl_tablejoin, PhysicalPlan *pplan, LogicalPlan *tablejoin, unsigned int cur_key, boolean_t right_join_second_half,
	 int dot_count, char *tableName, char *columnName);
TEMPLATE(tmpl_rightjoin_key, PhysicalPlan *pplan, unsigned int key_start, unsigned int key_end);
TEMPLATE(tmpl_tablejoin_body, PhysicalPlan *pplan, int dot_count, char *tableName, char *columnName);
TEMPLATE(tmpl_tablejoin_body_group_by, PhysicalPlan *pplan, int dot_count);
TEMPLATE(tmpl_tablejoin_on_condition, LogicalPlan *tablejoin, PhysicalPlan *pplan, int *dot_count);
TEMPLATE(tmpl_tablejoin_octo617_optimize, PhysicalPlan *pplan, int dot_count);

/* The START keyword of a key column if it is exclusive (no STARTINCLUDE), NULL otherwise */
#define GET_EXCLUSIVE_START_KEYWORD(KEY_COLUMN) \
	((NULL == get_keyword((KEY_COLUMN), OPTIONAL_STARTINCLUDE)) ? get_keyword((KEY_COLUMN), OPTIONAL_START) : NULL)

/* Test if a START or ENDPOINT literal is the empty string
 *
 * TRUE if LITERAL, a START or ENDPOINT keyword as written in the CREATE TABLE, is "". "tmpl_emit_source" leaves such a
 * bound out of the range it hands AIM (EmitSourceForm_AIM), so the templates that rely on that range must agree on it.
 */
#define IS_EMPTY_STRING_LITERAL(LITERAL) ((2 == strlen(LITERAL)) && (0 == strncmp("\"\"", (LITERAL), 2)))

/* The ENDPOINT keyword that ends the walk of a range, NULL if none
 *
 * A range (<, >, <=, >=) on a key column walks the table's global with $ORDER. If the walk is ascending, it ends at the
 * first value past the key column's ENDPOINT, as "]]" (sorts after) is true of every value after that one: the loop body
 * then has no ENDPOINT to test (YDBOcto#1183). A descending walk moves towards START instead, and the walk of a cross
 * reference is left alone.
 */
#define GET_WALK_ENDPOINT_KEYWORD(KEY) \
	((!(KEY)->emit_desc_order && !(KEY)->is_cross_reference_key) ? get_keyword((KEY)->column, OPTIONAL_ENDPOINT) : NULL)

/* Test if a key walks the AIM cross reference of a string column over its subscripts as stored
 *
 * TRUE for the cross reference key of a string column or string expression that a range or a LIKE prefix walks. AIM
 * stores a string value under the subscript "#"_value. The walk keeps that subscript, as $ORDER returns it, in
 * PP_YDB_OCTO_ZKEYFIX: its bounds and its LIKE prefix are converted to that form once, before the walk, so that nothing is
 * done to the result of each $ORDER. The loop body sets the key to the value ($ZEXTRACT of the subscript from its second
 * byte), and the loops of the keys under that value use the subscript itself (YDBOcto#1183). An ORDER BY walk keeps the
 * subscript as is too (YDBOcto#1160), but has no bound and is told apart by "is_order_by_xref_walk".
 */
#define IS_AIM_STRING_XREF_WALK(KEY)                                                                     \
	((KEY)->is_cross_reference_key && (NULL != (KEY)->xref_prefix) && ('^' == (KEY)->xref_prefix[0]) \
	 && IS_XREF_KEY_STRING_TYPE(KEY) && (NULL != (KEY)->fixed_to_value)                             \
	 && (IS_KEY_FIX_RANGE_TYPE((KEY)->fixed_to_value_type) || IS_KEY_FIX_LIKE_PREFIX_TYPE((KEY)->fixed_to_value_type)))

/* What the templates of one MIN or MAX need to know to read it from an AIM cross reference (YDBOcto#617)
 *
 * How the YDBOcto#617 optimization reads the MIN or MAX of a column from the column's AIM cross reference.
 * "tmpl_octo617_xref" fills it in, and "tmpl_octo617_xref_walk" and its helpers read it.
 */
typedef struct Octo617Xref {
	PhysicalPlan *pplan;
	SqlColumn    *aggr_column; /* The column inside MIN() or MAX() */
	char	     *tableName;   /* The names of its table and of the column, which name the cross reference */
	char	     *columnName;
	char	     *direction; /* The $ORDER direction over the values of the cross reference: "1" for MIN, "-1" for MAX */
	/* "aggr_column", if it is a key column whose own subscript the cross reference leaves out of its key subscripts,
	 * because the value is that subscript. NULL otherwise.
	 */
	SqlColumn *own_column;
	/* TRUE if "own_column" has a START or SKIP and no SKIPCONDITION or END: they are then tested on the value itself,
	 * before its key subscripts are walked.
	 */
	boolean_t is_own_first;
	/* The index in "pplan->iterKeys" of the last key column whose START, SKIP, SKIPCONDITION or END is applied while
	 * the key subscripts under a value are walked. -1 if there is none.
	 */
	int last_filter_key;
} Octo617Xref;

TEMPLATE(tmpl_octo617_key_global, PhysicalPlan *pplan, LPActionType af_type, boolean_t try_bound_first, int dot_count);
TEMPLATE(tmpl_octo617_xref, PhysicalPlan *pplan, SqlColumn *aggr_column, LPActionType af_type, int dot_count);
TEMPLATE(tmpl_octo617_xref_walk, Octo617Xref *xref, int dot_count);
TEMPLATE(tmpl_octo617_xref_walk_level, Octo617Xref *xref, SqlKey *level_key, SqlKey *walk_key, SqlKey **levels_above,
	 int num_levels_above, int dot_count);
TEMPLATE(tmpl_octo617_xref_walk_test, Octo617Xref *xref, SqlKey *lvn_key, SqlOptionalKeyword *start_keyword,
	 SqlOptionalKeyword *skip_keyword, SqlOptionalKeyword *skipcondition_keyword, SqlOptionalKeyword *end_keyword);
TEMPLATE(tmpl_group_by, PhysicalPlan *pplan, int dot_count);
TEMPLATE(tmpl_key_start, SqlKey *key);
TEMPLATE(tmpl_key_finish, SqlKey *key, int dot_count);
TEMPLATE(tmpl_key_range_past_end, SqlKey *key, int cur_key, LPActionType type, boolean_t negate);
TEMPLATE(tmpl_key_walk_source, PhysicalPlan *pplan, SqlKey *key, int cur_key, boolean_t is_end);
TEMPLATE(tmpl_key_walk_start, PhysicalPlan *pplan, SqlKey *key, int cur_key, char *start, boolean_t start_is_included,
	 LPActionType lower_type);
TEMPLATE(tmpl_like_prefix_init, PhysicalPlan *pplan);
TEMPLATE(tmpl_key_end, SqlKey *key);
TEMPLATE(tmpl_key_skip, SqlKey *key, SqlKey *xref_key, int dot_count);
TEMPLATE(tmpl_skip_test, SqlOptionalKeyword *skip_keyword, SqlKey *key);
TEMPLATE(tmpl_key_start_endpoint, SqlKey *key, int dot_count, boolean_t use_zkeyfix, int cur_key);
TEMPLATE(tmpl_row_exists, SqlKey *key);
TEMPLATE(tmpl_key_dollardata_check, PhysicalPlan *pplan, SqlKey *key, boolean_t is_derived_column);
// Outputs: '%ydboctocursor(cursorId,PP_KEYS,key->unique_id,tableName,columnName)'
TEMPLATE(tmpl_key, SqlKey *key);
TEMPLATE(tmpl_key_advance, PhysicalPlan *pplan, SqlKey *key);
TEMPLATE(tmpl_key_source, PhysicalPlan *pplan, SqlKey *key, enum EmitSourceForm form);
TEMPLATE(tmpl_key_source_aim, char *tableName, char *columnName);
TEMPLATE(tmpl_print_expression, LogicalPlan *plan, PhysicalPlan *pplan, int dot_count, int depth);
TEMPLATE(tmpl_print_expression_assignment, LogicalPlan *plan, PhysicalPlan *pplan, int dot_count, int depth, SqlKey *key);
TEMPLATE(tmpl_print_date_time_addition, LogicalPlan *firstOperand, LogicalPlan *secondOperand, PhysicalPlan *pplan, int dot_count,
	 int depth, boolean_t *done);
TEMPLATE(tmpl_print_date_time_subtraction, LogicalPlan *firstOperand, LogicalPlan *secondOperand, PhysicalPlan *pplan,
	 int dot_count, int depth, boolean_t *done);
TEMPLATE(tmpl_print_date_time_to_unix_time_args, SqlValueType date_time_value_type, OptionalKeyword date_time_format,
	 boolean_t is_insert_query_call, boolean_t is_string);
TEMPLATE(tmpl_column_reference, PhysicalPlan *pplan, SqlColumnAlias *column_alias, boolean_t is_trigger, int dot_count, int depth);
TEMPLATE(tmpl_column_reference_common, PhysicalPlan *pplan, SqlColumnAlias *column_alias, boolean_t is_trigger, int dot_count,
	 int depth, int unique_id, boolean_t *done);
TEMPLATE(tmpl_print_expression_group_by_computation, int group_by_column_num, int dot_count);
TEMPLATE(tmpl_column_list_combine, LogicalPlan *plan, PhysicalPlan *pplan, char *delim, boolean_t str2mval, int dot_count,
	 boolean_t is_asterisk, boolean_t needs_formatting);
TEMPLATE(tmpl_invoke_deferred_plan, InvokeDeferredPlanType invocation_type, LogicalPlan *plan, int dot_count);
TEMPLATE(tmpl_invoke_deferred_plan_setoper, InvokeDeferredPlanType invocation_type, LogicalPlan *plan, int dot_count);
TEMPLATE(tmpl_emit_source, SqlTable *table, char *source, char *parm1, int unique_id, void *parm2, int keys_to_match,
	 enum EmitSourceForm form);
TEMPLATE(tmpl_piece_of_piece_open, SqlStatement *piece_list, boolean_t skip_inner_level);
TEMPLATE(tmpl_piece_of_piece_close, SqlStatement *delim_list, SqlStatement *piece_list, boolean_t skip_inner_level);
TEMPLATE(tmpl_substr_close, char *substr_spec);
TEMPLATE(tmpl_xref_type_transform, SqlTable *table, SqlColumn *column, boolean_t needs_anchor, boolean_t is_multi_level_piece,
	 char *outer_spec, char *substr_spec, char *index_column_expression_routine);
TEMPLATE(tmpl_duplication_check, PhysicalPlan *pplan);
TEMPLATE(tmpl_set_duplication_check, PhysicalPlan *pplan, int dot_count);
TEMPLATE(tmpl_order_by_key, int num_cols);
TEMPLATE(tmpl_order_by_sort, PhysicalPlan *pplan, boolean_t is_desc, int num_cols, SqlOptionalKeyword *limit_keyword);
TEMPLATE(tmpl_populate_output_key, PhysicalPlan *pplan, int dot_count);
TEMPLATE(tmpl_limit_check, SqlOptionalKeyword *limit_keyword, char *prefix, char *suffix, int suffix_unique_id);
TEMPLATE(tmpl_where_or_having_or_on, LogicalPlan *plan, PhysicalPlan *pplan, int dot_count);
TEMPLATE(tmpl_print_group_by_column_reference, PhysicalPlan *pplan, SqlColumnAlias *column_alias, boolean_t in_where_clause,
	 int unique_id, int dot_count, boolean_t *done);
TEMPLATE(tmpl_constraint, PhysicalPlan *pplan, LogicalPlan *lp_constraint, SqlTable *table, int dot_count);
TEMPLATE(tmpl_constraint_col_list, PhysicalPlan *pplan, SqlConstraint *constraint, SqlTable *table, ConstraintColListType list_type,
	 int dot_count, UniqueConstraintLoopType loop_type);
TEMPLATE(tmpl_update_column_reference, PhysicalPlan *pplan, SqlColumn *cur_column, int dot_count);
TEMPLATE(tmpl_identity_column, SqlColumn *column);
#endif
