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

#ifndef LOGICAL_PLAN
#define LOGICAL_PLAN

#include <stdio.h>
#include <stdlib.h>
#include <assert.h>
#include <string.h>

#include "octo.h"
#include "octo_types.h"
#include "memory_chunk.h"

#define MALLOC_LP(RET, DEST, DEST_TYPE)                \
	{                                              \
		OCTO_CMALLOC_STRUCT(RET, LogicalPlan); \
		(RET)->type = DEST_TYPE;               \
		DEST = RET;                            \
	}

#define MALLOC_LP_2ARGS(DEST, DEST_TYPE)               \
	{                                              \
		LogicalPlan *dummyPlan;                \
		MALLOC_LP(dummyPlan, DEST, DEST_TYPE); \
	}

#define GET_LP(DEST, SOURCE, SIDE, DEST_TYPE)                                      \
	{                                                                          \
		assert((SIDE) < 2);                                                \
		assert((SOURCE)->v.lp_default.operand[(SIDE)]->type == DEST_TYPE); \
		(DEST) = (SOURCE)->v.lp_default.operand[(SIDE)];                   \
	}

#define GET_LP_ALLOW_NULL(DEST, SOURCE, SIDE, DEST_TYPE)                                \
	{                                                                               \
		assert((SIDE) < 2);                                                     \
		assert((NULL == (SOURCE)->v.lp_default.operand[(SIDE)])                 \
		       || ((SOURCE)->v.lp_default.operand[(SIDE)]->type == DEST_TYPE)); \
		(DEST) = (SOURCE)->v.lp_default.operand[(SIDE)];                        \
	}

#define GET_LP_INSERT_INTO_SELECT_QUERY(LP_INSERT, LP_SELECT_QUERY)                                          \
	{                                                                                                    \
		LogicalPlan *lp_insert_into_options, *lp_insert_into_more_options;                           \
                                                                                                             \
		GET_LP(lp_insert_into_options, LP_INSERT, 1, LP_INSERT_INTO_OPTIONS);                        \
		GET_LP(lp_insert_into_more_options, lp_insert_into_options, 1, LP_INSERT_INTO_MORE_OPTIONS); \
		LP_SELECT_QUERY = lp_insert_into_more_options->v.lp_default.operand[0];                      \
	}

/* The ERROR_ENCOUNTERED parameter is set to TRUE in case we notice errors inside "lp_generate_where()" (it could recurse
 * and go deep). This is so outermost caller knows to issue an error at logical plan stage and not proceed with physical plan
 * even if one error is seen anywhere in a recursive function call.
 */
#define LP_GENERATE_WHERE(STMT, ROOT_STMT, RET, ERROR_ENCOUNTERED) \
	{                                                          \
		if (NULL != STMT) {                                \
			RET = lp_generate_where(STMT, ROOT_STMT);  \
			if (NULL == RET)                           \
				ERROR_ENCOUNTERED = TRUE;          \
		} else {                                           \
			RET = NULL;                                \
		}                                                  \
	}

// Forward declarations
struct LogicalPlan;
struct SqlKey;

#define LP_ACTION_TYPE(name) name,
typedef enum {
#include "lp_action_type.hd"
} LPActionType;
#undef LP_ACTION_TYPE

#define IS_TYPE_LP_AGGREGATE(TYPE)		      ((LP_AGGREGATE_FUNCTION_COUNT_ASTERISK <= TYPE) && (TYPE < LP_AGGREGATE_LAST))
#define IS_LP_COLUMN_ALIAS_OR_LP_DERIVED_COLUMN(PLAN) ((LP_COLUMN_ALIAS == PLAN->type) || (LP_DERIVED_COLUMN == PLAN->type))

/* Test if the AIM cross reference of a column holds converted values (currently boolean and date/time columns)
 *
 * TRUE if the AIM cross reference of COLUMN (of TABLE) holds the column's values converted by a transformation function
 * (see "tmpl_xref_type_transform"): a date/time or boolean column of a READONLY table. Its subscripts are then not the
 * values that the table's global stores.
 */
#define IS_XREF_VALUE_TRANSFORMED(TABLE, COLUMN)                          \
	(!(TABLE)->readwrite                                              \
	 && (IS_DATE_TIME_DATA_TYPE((COLUMN)->data_type_struct.data_type) \
	     || (BOOLEAN_TYPE == (COLUMN)->data_type_struct.data_type)))

/* Test if a key walks the cross reference of a key column, and holds that column's values (YDBOcto#660)
 *
 * Not TRUE if the cross reference holds converted values (IS_XREF_VALUE_TRANSFORMED) or an expression's values,
 * e.g. "upper(k)" (vs WALKS_TRANSFORMED_PK_INDEX() below).
 */
#define WALKS_PK_INDEX(KEY)                                                                                                 \
	((KEY)->is_cross_reference_key && (NULL != (KEY)->column) && IS_KEY_COLUMN((KEY)->column) && (NULL != (KEY)->table) \
	 && !(IS_XREF_VALUE_TRANSFORMED((KEY)->table, (KEY)->column) || (KEY)->index_column_expression_routine != NULL))

/* Test if a key holds the value of a key column of the row
 *
 * TRUE for a key that holds the value of one of the row's primary key columns: a key of the table itself, or the cross
 * reference key of a primary key column (WALKS_PK_INDEX). FALSE for the cross reference key of a non-key column, and
 * for that of a key column whose cross reference holds converted values or an expression's values. The code that builds
 * a row's primary key from the plan's keys (e.g. the node that DELETE kills, the row that UPDATE notes) uses the keys
 * for which this is TRUE.
 */
#define IS_ROW_KEY(KEY) (!(KEY)->is_cross_reference_key || WALKS_PK_INDEX(KEY))

/* TRUE if the loop variable KEY walks the cross reference of a key column, and that cross
 * reference holds converted values or an expression's values (vs WALKS_PK_INDEX above)
 */
#define WALKS_TRANSFORMED_PK_INDEX(KEY)                                                                                     \
	((KEY)->is_cross_reference_key && (NULL != (KEY)->column) && IS_KEY_COLUMN((KEY)->column) && (NULL != (KEY)->table) \
	 && (IS_XREF_VALUE_TRANSFORMED((KEY)->table, (KEY)->column) || (KEY)->index_column_expression_routine != NULL))

/* Test if a key fixing comparison is a range: "<", "<=", ">" or ">=" */
#define IS_KEY_FIX_RANGE_TYPE(TYPE)                                                                                            \
	((LP_BOOLEAN_LESS_THAN == (TYPE)) || (LP_BOOLEAN_LESS_THAN_OR_EQUALS == (TYPE)) || (LP_BOOLEAN_GREATER_THAN == (TYPE)) \
	 || (LP_BOOLEAN_GREATER_THAN_OR_EQUALS == (TYPE)))

/* Test if a key fixing comparison is a LIKE or ILIKE prefix, which a cross reference walk ends at (YDBOcto#1158) */
#define IS_KEY_FIX_LIKE_PREFIX_TYPE(TYPE)                                                                              \
	((LP_BOOLEAN_REGEX_SENSITIVE_LIKE_PREFIX_ONLY == (TYPE)) || (LP_BOOLEAN_REGEX_SENSITIVE_LIKE_PREFIX == (TYPE)) \
	 || (LP_BOOLEAN_REGEX_INSENSITIVE_LIKE_PREFIX == (TYPE)) || (LP_BOOLEAN_REGEX_INSENSITIVE_LIKE_PREFIX_WALK == (TYPE)))

/* Test if a range comparison is a lower bound: ">" or ">=" (an upper bound is "<" or "<=") */
#define IS_KEY_FIX_LOWER_BOUND(TYPE) ((LP_BOOLEAN_GREATER_THAN == (TYPE)) || (LP_BOOLEAN_GREATER_THAN_OR_EQUALS == (TYPE)))

/* Test if a key column has a keyword that excludes entries of an AIM cross reference from the table
 *
 * TRUE if the key column KEY_COLUMN excludes from the table subscripts that an AIM cross reference indexes: START without
 * STARTINCLUDE (AIM builds the cross reference over the range "START:ENDPOINT", inclusive at both ends), SKIP,
 * SKIPCONDITION or END (conditions, not ranges). MIN/MAX use it to decide whether the cross reference can be read
 * ("is_octo617_optimization_possible()") and how to walk it ("tmpl_octo617_xref_walk").
 */
#define IS_XREF_KEY_COLUMN_FILTERED(KEY_COLUMN)                                                                               \
	(((NULL != get_keyword((KEY_COLUMN), OPTIONAL_START)) && (NULL == get_keyword((KEY_COLUMN), OPTIONAL_STARTINCLUDE)))  \
	 || (NULL != get_keyword((KEY_COLUMN), OPTIONAL_SKIP)) || (NULL != get_keyword((KEY_COLUMN), OPTIONAL_SKIPCONDITION)) \
	 || (NULL != get_keyword((KEY_COLUMN), OPTIONAL_END)))

#define GET_COLUMN_ALIAS_FROM_LP_COLUMN_ALIAS_OR_LP_DERIVED_COLUMN(PLAN, COLUMN_ALIAS)                                         \
	{                                                                                                                      \
		assert(IS_LP_COLUMN_ALIAS_OR_LP_DERIVED_COLUMN(PLAN));                                                         \
		COLUMN_ALIAS = ((LP_COLUMN_ALIAS == PLAN->type) ? PLAN->v.lp_column_alias.column_alias                         \
								: PLAN->extra_detail.lp_derived_column.subquery_column_alias); \
	}

extern const char *lp_action_type_str[];

/* Fields needed by various LP_* types */
typedef struct LpColumn {
	SqlColumn *column;
} LpColumn;

typedef struct LpColumnAlias {
	SqlColumnAlias *column_alias;
	boolean_t	in_where_clause; /* This information is used by tmp_column_reference_common.ctemplate to know
					  * whether the current column_alias is in a WHERE clause or not. If it is in
					  * a WHERE clause the column data is directly fetched from its table otherwise
					  * grouped data is used. Also, the field is set in generate_physical_plan()
					  * itself before the emission of physical plan because this information is
					  * lost at the time of physical plan emission.
					  */
} LpColumnAlias;

typedef struct LpColumnListAlias {
	SqlColumnListAlias *column_list_alias;
} LpColumnListAlias;

typedef struct LpValue {
	SqlValue *value;
} LpValue;

typedef struct LpTable {
	SqlTableAlias *table_alias;
} LpTable;

typedef struct LpKey {
	struct SqlKey *key;
} LpKey;

typedef struct LpKeywords {
	SqlOptionalKeyword *keywords;
} LpKeywords;

typedef struct LpPieceNumber {
	int piece_number;
} LpPieceNumber;

typedef struct LpInsertIntoCol {
	SqlColumnAlias *column_alias;
} LpInsertIntoCol;

typedef struct LpUpdateCol {
	SqlColumnAlias *column_alias;
} LpUpdateCol;

/* The one column that the expression of an index made by CREATE INDEX reads, in the M routine that computes the expression.
 *
 * The routine gets the value of the column as its parameter, PP_INDEX_RAW_VALUE, and has no cursor to read the column
 * from the table. "column_alias" gives the column, so that its type is known.
 */
typedef struct LpIndexExprCol {
	SqlColumnAlias *column_alias;
} LpIndexExprCol;

typedef struct LpDefault {
	struct LogicalPlan *operand[2];
	/* Following field is set by lp_generate_where using group_by_fields_t data gathered from qualify_statement() calls. */
	int group_by_column_num; /* Used to indicate that a GROUP BY computation for this node exists fetch results
				  * from it using this value as index.
				  */
} LpDefault;

/* Extra fields needed by LP_TABLE_JOIN */
typedef struct LpExtraTableJoin {
	enum SqlJoinType    cur_join_type;
	struct LogicalPlan *join_on_condition;
	char		   *left_join_buffer; /* If non-NULL, points to M code under `octoLeftJoinNN` label corresponding
					       * to this LEFT JOIN.
					       */
	uint64_t left_join_save_buffer_index;
	/* This is a multi-purpose variable. While emitting M code for a LEFT JOIN, it is used to note down
	 * the value of "*buffer_index" BEFORE we start emitting M code for the LEFT JOIN body.
	 * Once LEFT JOIN body is emitted, this variable stores the length of the M code that corresponds to
	 * the LEFT JOIN body (used later when we emit this body of code undef the "octoLeftJoinNN" label).
	 */

} LpExtraTableJoin;

/* Extra fields needed by LP_ORDER_BY */
typedef struct LpExtraOrderBy {
	enum OptionalKeyword direction;		  /* OPTIONAL_ASC or OPTIONAL_DESC */
	int		     order_by_column_num; /* If non-zero, this is an ORDER BY COLUMN NUM usage and the value
						   *   points to the column number in the SELECT column list that this
						   *   ORDER BY corresponds to.
						   * If not an ORDER BY COLUMN NUM usage, it is 0.
						   */
} LpExtraOrderBy;

/* Extra fields needed by LP_ORDER_BY */
typedef struct LpExtraWhere {
	int num_outer_joins;
} LpExtraWhere;

/* Extra fields needed by LP_SELECT_QUERY or LP_TABLE_VALUE or LP_UPDATE or LP_INSERT_INTO or LP_DELETE_FROM */
typedef struct LpExtraInsert {
	SqlTableAlias *root_table_alias;      /* If LP_SELECT_QUERY, this field points to the outer most SqlTableAlias structure
					       *   corresponding to this logical plan. Needed to forward this to the
					       *   PhysicalPlan structure.
					       * If LP_TABLE_VALUE, this field points to the SqlTableAlias structure
					       *   at this level (not outer level) corresponding to this logical plan.
					       * If LP_UPDATE, this field points to the SqlTableAlias structure
					       *   corresponding to source table of the UPDATE.
					       * If LP_DELETE_FROM, this field points to the SqlTableAlias structure
					       *   corresponding to source table of the DELETE FROM.
					       * If LP_INSERT_INTO, this is currently NULL
					       */
	struct LogicalPlan  *first_aggregate; /* Used only in case of LP_SELECT_QUERY. Not used otherwise */
	struct PhysicalPlan *physical_plan;   /* Pointer to corresponding physical plan. Note that there is only ONE physical
					       * plan corresponding to this logical plan i.e. there is a 1 to 1 mapping.
					       */
	boolean_t to_array;		      // Indicates the result of this LP_SELECT_QUERY should be converted to a SQL array
	boolean_t override_user_value;	      /* Indicates whether the INSERT query has OVERRIDING USER VALUE keyword.
					       * Also, there is no information stored for OVERRIDING SYSTEM VALUE keyword as all
					       * error cases are handled by the parser and the valid cases simply use the user
					       * value (if specified) or the auto-increment value. There will be no check required
					       * to be done in this case.
					       */
} LpExtraInsert;

/* Extra fields needed by LP_COLUMN_ALIAS */
typedef struct LpExtraColumnAlias {
	struct LogicalPlan *derived_column; /* The LP_DERIVED_COLUMN plan corresponding to this LP_COLUMN_ALIAS
					     * if one exists. Otherwise this is NULL.
					     */
} LpExtraColumnAlias;

/* Extra fields needed by LP_DERIVED_COLUMN */
typedef struct LpExtraDerivedColumn {
	SqlColumnAlias *subquery_column_alias; /* The original SqlColumnAlias structure (in the LP_COLUMN_ALIAS plan)
						* that was later replaced by a LP_DERIVED_COLUMN. Needed to know
						* the type of the original (and in turn the LP_DERIVED_COLUMN) column.
						* Also needed to determine the GROUP BY column number.
						*/
	boolean_t in_where_clause;	       /* Refer to comments on similar field of LpColumnAlias structure */
} LpExtraDerivedColumn;

typedef struct LpExtraAggregateFunction {
	struct LogicalPlan *next_aggregate;
	int		    aggregate_cnt;
	SqlValueType	    param_type; /* Data type (STRING_LITERAL, NUMERIC_LITERAL etc.) of function parameter.
					 * Initialized/Needed only for LP_AGGREGATE_FUNCTION_MIN/LP_AGGREGATE_FUNCTION_MAX
					 * Inherited from corresponding `SqlAggregateFunction->type`.
					 */
	int unique_id;			/* This field is set by lp_generate_where() to convey to lp_verify_structure() invocation
					 * from generate_physical_plan() that the aggregate belongs to the table with this `id`.
					 */
	struct LogicalPlan *octo617_xref_plan; /* Non-NULL in case an xref plan was generated for the <column> referenced in
						* this aggregate function (as part of YDBOcto#617 optimization).
						*/
} LpExtraAggregateFunction;

typedef struct LpExtraCoerceType {
	SqlDataTypeStruct coerce_type;	   /* The resulting type of the typecast/coercion operator */
	SqlValueType	  pre_coerce_type; /* The type of the operand before the typecast/coercion operator */
} LpExtraCoerceType;

/* When adding a LP_FUNCTION_CALL we need to know if a LP_FUNCTION_CALL plan is already part of the linked list.
 * Since we maintain a singly linked list of these plans, an easy way to know this is if a plan has a non-NULL "next_function" link.
 * But if a plan is the last member of the linked list, it would have a "next_function" link of NULL but is still part
 * of the linked list so we need a special value (that is not NULL and is also not a valid pointer) to denote the end of the
 * linked list. The same issue exists with the LP_TABLE linked list too. Hence the special choice of -1 in the below macro.
 */
#define LP_LIST_END ((LogicalPlan *)-1)

typedef struct LpExtraFunctionCall {
	struct LogicalPlan *next_function; /* maintains linked list of LP_FUNCTION_CALL plans in entire query */
	SqlParameterTypeList
	    *schema_parameter_type_list;   /* Only used for date/time type processing. It helps tmpl_print_expression.ctemplate
					    * to add format conversion routines by looking at the function's parameter definition.
					    */
	boolean_t is_extract_column_value; /* TRUE if this is the call of an EXTRACT column (the call itself, not one of its
					    * arguments). "tmpl_column_reference" converts the empty string it may return:
					    * to NULL, or not at all in a cross reference plan, where NULL is stored as the
					    * empty string. So "tmpl_print_expression" leaves its result alone (YDBOcto#1174).
					    */
} LpExtraFunctionCall;

typedef struct LpExtraTable {
	struct LogicalPlan *next_table; /* maintains linked list of LP_TABLE plans in entire query */
} LpExtraTable;

typedef struct LpExtraView {
	SqlTableAlias *table_alias; /* Used in emit_sql_statement.c to access the view's name
				     * to store view and plan relation gvn of the type:
				     * `^%ydboctoocto("viewplans","view_name","path/r/_ydboctoP6SMPLe3ZMQquRLJujRVjKL.m")=""`
				     * This field's usage is similar to `LpTable->table_alias` usage.
				     */
#ifndef NDEBUG
	struct PhysicalPlan *physical_plan;
#endif
	struct LogicalPlan *next_view; /* maintains linked list of LP_VIEW plans in entire query */
} LpExtraView;

typedef struct LpExtraSetOperation {
	boolean_t is_deferred_plan;	    /* TRUE if at least one of the SET operation operands point to deferred plans.
					     * A LP_SET_OPERATION plan can have its 2 operands as LP_SET_OPERATION or
					     * LP_SELECT_QUERY or LP_TABLE_VALUE etc. Except for LP_SET_OPERATION type,
					     * all other types of logical plans correspond to an actual physical plan.
					     * In that case we check the "is_deferred_plan" field in that physical plan.
					     * For the LP_SET_OPERATION type operand, we check the "is_deferred_plan" field
					     * in that logical plan's LpExtraSetOperation type member.
					     */
	boolean_t is_deferred_plan_valid;   /* TRUE if "is_deferred_plan" field has been already initialized.
					     * Need a separate field than "is_deferred_plan" to track this as the
					     * latter can take on FALSE (0) and TRUE (1) as valid values.
					     */
	struct SetOperType *set_oper;	    /* Back pointer to "SetOperType" structure whose "lp_set_operation" field points
					     * to this LP_SET_OPERATION plan.
					     */
	struct PhysicalPlan *physical_plan; /* The physical plan whose "set_oper_list" contains the above "set_oper" field */
	boolean_t	     to_array;	    /* Indicates the result of this LP_SET_OPERATION should be converted to a SQL array */
} LpExtraSetOperation;

typedef struct LpExtraConstraint {
	SqlConstraint *constraint;  /* the underlying parser-level constraint structure */
	boolean_t      emit_m_code; /* TRUE if M code needs to be emitted for this constraint. FALSE otherwise.
				     * Used in "tmpl_constraint.ctemplate".
				     */
} LpExtraConstraint;

typedef struct LpExtraDateTimeOperation {
	SqlValueType return_type;
} LpExtraDateTimeOperation;

/* Extra fields needed by LP_INDEX_EXPRESSION. "lp_generate_where()" wraps operand[0] of a comparison in this plan when
 * "match_index_expressions()" found an expression index on it. "lp_optimize_where_multi_equals_ands()" then treats it
 * like the column "lp_column_alias", but fixes a key of the AIM cross reference named "match->routine".
 */
typedef struct LpExtraIndexExpression {
	SqlIndexExpressionMatch *match;
	struct LogicalPlan	*lp_column_alias; /* LP_COLUMN_ALIAS plan of "match->column_alias_stmt" */
} LpExtraIndexExpression;
/* We use yet another triple type here so we can easily traverse the tree to replace tables and WHEREs.
 * Specifically, the WHERE can have complete trees under it, and it would be awkward to overload void pointers.
 */
typedef struct LogicalPlan {
	LPActionType type;
	union {
		/* If any changes to the below union layout happen (new members are added etc.), then code in
		 * `lp_is_bool_operand_type_string.c` will need to be adjusted (search for LOGICAL_PLAN_KEEP_IN_SYNC).
		 */
		LpColumn	  lp_column;		// To be used if type == LP_COLUMN
		LpColumnAlias	  lp_column_alias;	// To be used if type == LP_COLUMN_ALIAS
		LpColumnListAlias lp_column_list_alias; // To be used if type == LP_COLUMN_LIST_ALIAS
		LpValue		  lp_value;		// To be used if type == LP_VALUE
		LpTable		  lp_table;		// To be used if type == LP_TABLE
		LpKey		  lp_key;		// To be used if type == LP_KEY
		LpKeywords	  lp_keywords;		// To be used if type == LP_KEYWORDS
		LpPieceNumber	  lp_piece_number;	// To be used if type == LP_PIECE_NUMBER
		LpInsertIntoCol	  lp_insert_into_col;	// To be used if type == LP_INSERT_INTO_COL
		LpUpdateCol	  lp_update_col;	// To be used if type == LP_UPDATE_COL
		LpIndexExprCol	  lp_index_expr_col;	// To be used if type == LP_INDEX_EXPRESSION_COL
		LpDefault	  lp_default;		// To be used for all other LP_* types
	} v;
	union {
		LpExtraTableJoin lp_table_join;			// To be used if type == LP_TABLE_JOIN
		LpExtraOrderBy	 lp_order_by;			// To be used if type == LP_ORDER_BY
		LpExtraWhere	 lp_where;			// To be used if type == LP_WHERE
		LpExtraInsert	 lp_select_query;		// To be used if type == LP_SELECT_QUERY or LP_TABLE_VALUE
								//	or LP_INSERT_INTO or LP_DELETE_FROM or LP_UPDATE
		LpExtraColumnAlias	 lp_column_alias;	// To be used if type == LP_COLUMN_ALIAS
		LpExtraDerivedColumn	 lp_derived_column;	// To be used if type == LP_DERIVED_COLUMN
		LpExtraAggregateFunction lp_aggregate_function; // To be used if type == LP_AGGREGATE_*
		LpExtraCoerceType	 lp_coerce_type;	// To be used if type == LP_COERCE_TYPE
		LpExtraFunctionCall	 lp_function_call;	// To be used if type == LP_FUNCTION_CALL
		LpExtraTable		 lp_table;		// To be used if type == LP_TABLE
		LpExtraSetOperation	 lp_set_operation;	// To be used if type == LP_SET_OPERATION
		LpExtraView		 lp_view;		// To be used if type == LP_VIEW
		LpExtraConstraint	 lp_constraint;		// To be used if type == LP_CHECK_CONSTRAINT
								//	or LP_UNIQUE_CONSTRAINT
		LpExtraDateTimeOperation lp_date_time_operation;
		LpExtraIndexExpression	 lp_index_expression; // To be used if type == LP_INDEX_EXPRESSION
	} extra_detail;
} LogicalPlan;

typedef struct SqlKey {
	SqlTable  *table;
	SqlColumn *column;
	int	   unique_id;
	// If this key is fixed, this is the value
	LogicalPlan *fixed_to_value;
	// The only relevant types are KEY_FIXED, KEY_ADVANCE
	LPActionType type;
	// If true, this is an output key for a cross reference
	int is_cross_reference_key;
	/* Indicates whether the table is stored in a YDB global variable (set to "^"). Otherwise, the variable is stored in a YDB
	 * local variable (set to ""). In either case, the node used to store the cross-reference should reflect the type of node
	 * used to store the underlying table. In other words, tables stored in LVNs should have xrefs stored in LVNs as well, to
	 * prevent cross-process data leaks (and incorrect/inconsistent results) that would arise from using GVNs to store such
	 * xrefs.
	 *
	 * Note that this is only relevant when is_cross_reference_key is TRUE, and should be ignored otherwise.
	 */
	char *xref_prefix;
	// If this is a cross reference key which is not an output key, this will point to the
	// output key, which we can snag the column name from
	struct SqlKey *cross_reference_output_key;
	/* When this field is set it indicates that this key belongs to a view.
	 * It represents the output key of the view's definition.
	 * It is set in lp_generate_view() using lp_alloc_key(). Used by tmpl_key and tmpl_key_advance.
	 */
	LogicalPlan *view_definition_output_key;
	boolean_t    emit_desc_order;	  /* TRUE if FOR loop emitted for this key needs to be a descending loop
					   * (instead of default ascending loop).
					   */
	boolean_t    is_order_by_xref_walk; /* TRUE if this is a cross reference key that is not fixed to any value and
					     * instead walks ALL values of the cross reference in ORDER BY order
					     * (ascending or descending based on "emit_desc_order"), NULL values last
					     * in ascending order and first in descending order. Set by
					     * "lp_optimize_order_by()" (YDBOcto#1160).
					     */
	LPActionType fixed_to_value_type;   /* Initialized to one of the following if "fixed_to_value" is non-NULL.
					     *	LP_BOOLEAN_EQUALS
					     *	LP_BOOLEAN_IS
					     *	LP_BOOLEAN_IN
					     *	LP_BOOLEAN_LESS_THAN
					     *	LP_BOOLEAN_GREATER_THAN
					     *	LP_BOOLEAN_LESS_THAN_OR_EQUALS
					     *	LP_BOOLEAN_GREATER_THAN_OR_EQUALS
					     *	LP_BOOLEAN_REGEX_SENSITIVE_LIKE_PREFIX_ONLY
					     *	LP_BOOLEAN_REGEX_SENSITIVE_LIKE_PREFIX
					     *	LP_BOOLEAN_REGEX_INSENSITIVE_LIKE_PREFIX
					     *	LP_BOOLEAN_REGEX_INSENSITIVE_LIKE_PREFIX_WALK
					     * Uninitialized if "fixed_to_value" is NULL.
					     */
	LogicalPlan *fixed_to_value2;	    /* The other bound of a range (YDBOcto#1020). Non-NULL only if "fixed_to_value_type" is
					     * one of LP_BOOLEAN_LESS_THAN etc. above, and another condition of the WHERE or ON
					     * bounds the key from the other side. E.g. "id BETWEEN 3 AND 5", which is "id >= 3
					     * AND id <= 5": "fixed_to_value" is 3 (LP_BOOLEAN_GREATER_THAN_OR_EQUALS) and
					     * "fixed_to_value2" is 5 (LP_BOOLEAN_LESS_THAN_OR_EQUALS). The walk of the key then
					     * starts at one bound and ends at the other.
					     */
	LPActionType fixed_to_value2_type;  /* The comparison of "fixed_to_value2", the opposite direction to that of
					     * "fixed_to_value_type" (LP_BOOLEAN_LESS_THAN or LP_BOOLEAN_LESS_THAN_OR_EQUALS for
					     * LP_BOOLEAN_GREATER_THAN, and so on). Uninitialized if "fixed_to_value2" is NULL.
					     */
	/* Non-NULL only for a cross-reference output key built for a CREATE INDEX expression column (an "index_elem_list"
	 * element that is not a plain column reference). Names the generated, persistent M routine
	 * ("generate_index_column_expression_routine()") that computes the indexed value from the raw column value.
	 * "column" above still names the underlying column AIM watches/reads -- this field only supplies the transform.
	 * It also stands in for "column"'s name wherever Octo's own AIM bookkeeping ("^%ydbAIMOctoCache(table,KEY,...)",
	 * and the cross-reference routine's own generated name) needs a key that uniquely identifies this particular expression,
	 * since two different expressions can target the same real column. NULL for a plain non-expression column index.
	 * A query sets it on its cross-reference key too, when it reads an expression index (see LP_INDEX_EXPRESSION).
	 * Such a key must never stand in for the value of "column", since it holds the expression's value instead.
	 */
	char *index_column_expression_routine;
	/* Used only if "index_column_expression_routine" is non-NULL. TRUE if the expression returns a string, so its
	 * AIM subscripts have a "#" prefix. Its "column" may have another type, e.g. "length(c)" on a string column "c".
	 */
	boolean_t index_column_expression_is_string;
} SqlKey;

/* The "^%ydbAIMOctoCache(table,KEY,...)" subscript of cross-reference key "KEY": the expression routine or column name */
#define GET_XREF_KEY_AIM_NAME(KEY)                                                                 \
	(((KEY)->index_column_expression_routine != NULL) ? (KEY)->index_column_expression_routine \
							  : (KEY)->column->columnName->v.value->v.reference)

/* TRUE if the AIM subscripts of cross-reference key "KEY" are strings with a "#" prefix */
#define IS_XREF_KEY_STRING_TYPE(KEY)                                                                 \
	(((KEY)->index_column_expression_routine != NULL) ? (KEY)->index_column_expression_is_string \
							  : IS_COLUMN_STRING_TYPE((KEY)->column))

/* Like PhysicalPlanOptions, the below struct provides a convenient way to pass options to subplans
 * which need to be aware of a request from a higher level call of "optimize_logical_plan()".
 */
typedef struct LogicalPlanOptions {
	boolean_t disable_lp_optimize_order_by;
} LogicalPlanOptions;

#define OPTIMIZE_LOGICAL_PLAN_OUTERMOST_CALL(PLAN, DISABLE_LP_OPTIMIZE_ORDER_BY)             \
	{                                                                                    \
		LogicalPlanOptions logical_options;                                          \
                                                                                             \
		memset(&logical_options, 0, sizeof(LogicalPlanOptions));                     \
		logical_options.disable_lp_optimize_order_by = DISABLE_LP_OPTIMIZE_ORDER_BY; \
		PLAN = optimize_logical_plan(PLAN, &logical_options);                        \
	}

// Helper functions

// Generates a base plan given a SELECT statement
LogicalPlan *generate_logical_plan(SqlStatement *stmt);
LogicalPlan *optimize_logical_plan(LogicalPlan *plan, LogicalPlanOptions *options);

// Generate a logical plan for a SET operation
LogicalPlan *lp_generate_set_logical_plan(SqlStatement *stmt);

// Provides a copy of the plan
LogicalPlan *lp_copy_plan(LogicalPlan *plan);

// Returns the projection triple
LogicalPlan *lp_get_project(LogicalPlan *plan);
// Returns the select triple
LogicalPlan *lp_get_select(LogicalPlan *plan);
// Returns the key for the given LP
LogicalPlan *lp_get_select_key(LogicalPlan *plan, SqlKey *key);
// Returns the TABLE_JOIN statement for the given LP
LogicalPlan *lp_get_table_join(LogicalPlan *plan);

/* Returns the unique_id corresponding to the LP_TABLE/LP_TABLE_VALUE/LP_SELECT_QUERY/LP_SET_OPERATION plan inside a LP_TABLE_JOIN
 */
int lp_get_tablejoin_unique_id(LogicalPlan *plan);

// Returns the WHERE statement for the given LP
LogicalPlan *lp_get_select_where(LogicalPlan *plan);
// Returns the LP_KEYWORDS for the given LP
LogicalPlan *lp_get_select_keywords(LogicalPlan *plan);
// Returns the selected columns for this plan
LogicalPlan *lp_get_projection_columns(LogicalPlan *plan);
// Returns the LP_KEYS from the select criteria
LogicalPlan *lp_get_keys(LogicalPlan *plan);
// Returns the LP_CRITERIA
LogicalPlan *lp_get_criteria(LogicalPlan *plan);
// Returns the key corresponding to a column, or to an expression index on it if "index_expression_match" is non-NULL, or NULL
SqlKey *lp_get_key(LogicalPlan *plan, LogicalPlan *column_alias, SqlIndexExpressionMatch *index_expression_match);
// Returns the LP_OUTPUT plan
LogicalPlan *lp_get_output(LogicalPlan *plan);
// Returns the output key (LP_KEY plan under the LP_OUTPUT plan)
LogicalPlan *lp_get_output_key(LogicalPlan *plan);
// Returns the number of columns in the SELECT column list for a given plan
int lp_get_num_cols_in_select_column_list(LogicalPlan *plan);
// Returns the 'n'th LP_COLUMN_LIST in the SELECT column list for a given plan
LogicalPlan *lp_get_col_num_n_in_select_column_list(LogicalPlan *column_list, int n);
// Returns the M function name in _ydboctoplanhelpers.m corresponding to the aggregate function type (input parameter `type`)
char *lp_get_aggregate_plan_helper_func_name(LPActionType type);

// Returns type of the logical plan
SqlValueType lp_get_plan_value_type(LogicalPlan *plan);

// Returns "unique_id" given a LP_COLUMN_ALIAS or LP_DERIVED_COLUMN logical plan
int lp_get_unique_id_from_lp_column_alias_or_lp_derived_column(LogicalPlan *plan);

// Returns the LP_COLUMN_LIST inside a LP_UPDATE plan
LogicalPlan *lp_get_update_column_list(LogicalPlan *lp_update);

// Inserts a key at the end of the plans keys
void lp_insert_key(LogicalPlan *plan, LogicalPlan *key);

// Returns if either operand of a boolean operation logical plan (e.g. LP_BOOLEAN_LESS_THAN) is of type STRING
boolean_t lp_is_operand_type_string(LogicalPlan *plan, boolean_t *is_null);

/* Given a LP_UPDATE logical plan and a search column, this function checks if the column is found in the
 * SET clause of the UPDATE command. Returns TRUE if yes, and FALSE otherwise.
 */
boolean_t lp_is_col_in_update_column_list(LogicalPlan *lp_update, SqlColumn *srch_column);

// Returns the KEY NUM of the primary key column "column"
int lp_get_key_num(SqlColumn *column);

/* Returns TRUE if one of the AND-ed comparisons of "cond" (a WHERE or ON condition) compares a primary key column of the
 * table "unique_id" whose KEY NUM is at most "max_key_num" (see lp_optimize_where_multi_equals_ands.c)
 */
boolean_t lp_is_key_column_compared(LogicalPlan *cond, int unique_id, int max_key_num, int *key_unique_id_array);

// Returns LP_WHERE with an AND of the two wheres
LogicalPlan *lp_join_where(LogicalPlan *where1, LogicalPlan *where2);
// Returns a new logical plan representing the boolean structure from stmt
LogicalPlan *lp_generate_where(SqlStatement *stmt, SqlStatement *root_stmt);
// Given a column and a table, generates a cross reference plan and returns it
LogicalPlan *lp_generate_xref_plan(SqlTable *table, SqlColumn *column, int unique_id, char *index_column_expression_routine);
/**
 * Returns the keys corresponding to the cross reference for column in table (the cross reference key first), and updates
 * the LP_TABLE_JOIN of plan to include the plan which needs to be execute to generate the cross
 * reference
 */
LogicalPlan *lp_generate_xref_keys(LogicalPlan *plan, SqlTable *table, SqlColumnAlias *column_alias, SqlTableAlias *table_alias,
				   char *index_column_expression_routine);
SqlKey	    *lp_insert_xref_key(LogicalPlan *plan, SqlTable *table, SqlColumnAlias *column_alias, SqlTableAlias *table_alias,
				SqlIndexExpressionMatch *index_expression_match);
// Returns a logical plan representing the provided ColumnListAlias
LogicalPlan *lp_column_list_to_lp(SqlColumnListAlias *list, boolean_t *caller_error_encountered);
LogicalPlan *lp_replace_derived_table_references(LogicalPlan *root, SqlTableAlias *table_alias, SqlKey *key);
// Given a SET operation, drills down until it encounters the first LP_SELECT_QUERY statement
LogicalPlan *lp_drill_to_insert(LogicalPlan *plan);

// Given a plan, attempts to calculate a "cost" estimate of that plan
int lp_calculate_plan_cost(LogicalPlan *plan);

// Fills buffer with a representation of the plan and emits it to stderr; Is a no-op if octo/rocto not started with -vv at least
void lp_emit_plan(LogicalPlan *plan, char *stage);

// Attempts to replace as many statements in the WHERE as possible
//  with table KEYS
int lp_optimize_where(LogicalPlan *plan);
// Attempts to move keys from WHERE to SELECT_KEYS
int lp_remove_keys(LogicalPlan *plan);
// Reorders keys where possible using statistics
int lp_optimize_keys(LogicalPlan *plan);
// Replaces JOINs with WHERE criteria and a new table
int lp_replace_joins(LogicalPlan *plan);
// Converts the provided boolean expression to normal disjunctive form
LogicalPlan *lp_make_normal_disjunctive_form(LogicalPlan *root);

// Inserts a new key into the plan for the given column alias (column, table, unique_id
// This key *must* be fixed to a value later, is it may not be resolvable before then
// Returned value will be a LP_KEY
LogicalPlan *lp_make_key(SqlColumnAlias *column_alias);

/* Allocate a LP_KEY and associated SqlKey structure. */
LogicalPlan *lp_alloc_key(SqlTable *table, SqlColumn *column, int unique_id, LPActionType type, SqlKey *cross_reference_output_key,
			  boolean_t is_cross_reference_key, LogicalPlan *view_definition_output_key);

// Specific optimizations we can perform
//  These return 1 if the optimization succeeded, 0 otherwise
/// Attempts to replace this EQUALS statement with a xref IN
int lp_optimize_where_replace_non_key_equal(LogicalPlan *plan, LogicalPlan *where);

/* Attempts to optimize any CROSS JOINs in the query */
void lp_optimize_cross_join(LogicalPlan *plan, LogicalPlan *table_join, LogicalPlan *where);

/* Reorders the tables of a query that has an INNER JOIN, together with its conditions (YDBOcto#317) */
void lp_optimize_inner_join(LogicalPlan *plan, LogicalPlan *table_join, LogicalPlan *where);

/* Returns the first LP_ORDER_BY of "plan" if the query has both an ORDER BY and a LIMIT, and NULL otherwise */
LogicalPlan *lp_get_order_by_of_query_with_limit(LogicalPlan *plan);

/* Attempts to optimize any ORDER BY in the query (YDBOcto#959) */
void lp_optimize_order_by(LogicalPlan *plan);

/* Returns TRUE if the query has a LIMIT and the FOR loops of the key columns of "table_alias" already give the rows in
 * ORDER BY order, starting with a key column before the one at "key_num" (YDBOcto#660)
 */
boolean_t lp_is_order_by_with_limit_given_by_key_loops(LogicalPlan *plan, SqlTableAlias *table_alias, int key_num);

/* With a LIMIT, lets the ORDER BY choose a cross reference walk before the WHERE and ON conditions fix any key (YDBOcto#660) */
void lp_optimize_order_by_with_limit(LogicalPlan *plan);

/**
 * Attempts to optimize there WHERE statement which contains nothing but items like
 *   "X = Y AND Y = Z AND Z = A"
 */
void lp_optimize_where_multi_equals_ands(LogicalPlan *plan, LogicalPlan *where, SqlTableAlias *right_table_alias,
					 boolean_t num_outer_joins);

boolean_t    lp_is_value_operand(LogicalPlan *operand);
LogicalPlan *lp_optimize_where_multi_equals_ands_helper(LogicalPlan *plan, LogicalPlan *where, int *key_unique_id_array, void *ptr,
							boolean_t num_outer_joins);

/**
 * Walk through the column list, converting each right side value as appropriate.
 * "ret" is an output parameter. This function sets `*ret` to the first (in linked list) LP_COLUMN_LIST on return.
 * "root_stmt" points to the outermost parent (root) SqlStatement structure
 * "start_columns" points to the start of the column list.
 * Returns whether an error was encountered. 0 if no error was encountered. 1 if an error was encountered.
 * This function can only be used for column lists with at least one column.
 */
boolean_t lp_generate_column_list(LogicalPlan **ret, SqlStatement *root_stmt, SqlColumnList *start_columns);

/* Generates a LP_CHECK_CONSTRAINT/LP_UNIQUE_CONSTRAINT etc. logical plan list */
boolean_t lp_generate_constraint(LogicalPlan **lp_constraint_ptr, SqlStatement *stmt, SqlTableAlias *table_alias);

/* Generates a LP_TABLE_VALUE table plan corresponding to a VALUES() clause specification and returns it */
LogicalPlan *lp_generate_table_value(SqlStatement *stmt, boolean_t *caller_error_encountered);

/* Generates a LP_VIEW plan correponding to a VIEW and returns it */
LogicalPlan *lp_generate_view(SqlStatement *stmt, boolean_t *caller_error_encountered);

// Creates and returns a new/unique plan id
int get_new_plan_unique_id(void);

boolean_t is_keycol_type_string(SqlKey *key);

#endif
