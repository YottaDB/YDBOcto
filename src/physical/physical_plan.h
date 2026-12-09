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

#ifndef PHYSICAL_PLAN
#define PHYSICAL_PLAN

#include <stdio.h>
#include <stdlib.h>
#include <assert.h>

#include "octo.h"
#include "octo_types.h"

#include "logical_plan.h"

typedef enum PPActionType { PP_PROJECT, PP_DELETE, PP_ADVANCE } PPActionType;

// Some SET operations require special post-condition stuff;
//  this allows us to track what set operation we are doing in
//  in the physical plan
typedef enum PPSetOperation { PP_NOT_SET, PP_UNION_SET, PP_EXCEPT_SET, PP_INTERSECT_SET } PPSetOperation;

typedef struct SetOperType {
	LPActionType	    set_oper_type;
	LogicalPlan	   *lp_set_operation; /* used for deferred plan determination and corresponding M code generation */
	int		    input_id1;
	int		    input_id2;
	int		    output_id;
	struct SetOperType *prev;
	struct SetOperType *next;
} SetOperType;

/* YDBOcto#1146 : The keyword whose M expression a context label wraps. Determines the label name prefix
 * ("octoExtractNN" vs "octoIteratorNN") and the comment emitted alongside the label.
 */
typedef enum {
	CtxLabelType_Extract, /* EXTRACT column expression */
	CtxLabelType_Iterator /* ITERATOR key column expression */
} CtxLabelType;

typedef struct PhysicalPlan {
	char		    *plan_name, *filename;
	struct PhysicalPlan *prev, *next;
	SqlKey		    *iterKeys[MAX_KEY_COUNT]; /* These represent the keys we used to do the iteration */
	SqlKey		    *outputKey;
	LogicalPlan	    *where;		/* WHERE clause */
	LogicalPlan	    *tablejoin;		/* FROM clause */
	LogicalPlan	    *aggregate_options; /* GROUP BY and HAVING */
	SqlOptionalKeyword  *keywords;		/* DISTINCT etc. */
	LogicalPlan	    *order_by;		/* ORDER BY clause */
	LogicalPlan	    *projection;
	unsigned int	     total_iter_keys;
	boolean_t	     stash_columns_in_keys; /* If set to 1, this plan should emit the columns
						     * as subscripts of the key, rather than using a row id
						     */
	boolean_t is_cross_reference_key;	/* If true, this plan outputs a cross reference key, and should be treated thusly */
	boolean_t maintain_columnwise_index;	/* If true, maintain a column-wise index of known types */
	boolean_t distinct_values;		/* If true, only add the value to the output key if it doesn't already exist in
						 *  the columnwise index; requires the columnwise index.
						 */
	struct PhysicalPlan *parent_plan;	/* Points to the parent plan of this plan; we need this so we can resolve
						 * references to parent queries and mark intermediate plans as deferred.
						 */
	boolean_t is_deferred_plan;		/* TRUE if this physical plan is a deferred plan */
	boolean_t emit_duplication_check;	/* If true, we should emit code to ensure only one value gets inserted to
						 * the output key for a given set of keys.
						 */
	boolean_t *treat_key_as_null;		/* Set to TRUE for a short period when generating M code for
						 * the case where a left table row did not match any right
						 * table row in an OUTER JOIN (LEFT/RIGHT/FULL). If TRUE, any
						 * references to columns from this table are automatically
						 * treated as NULL (replaced with "") in the generated M code.
						 */
	boolean_t tablejoin_body_group_by_done; /* FALSE initially. Set to TRUE in "tmpl_physical_plan"
						 * once "tmpl_tablejoin_body_group_by" call is done
						 * but "tmpl_group_by" call has not happened.
						 */
	int		     aggregate_function_or_group_by_or_having_specified; /* copy of same field from table_alias */
	SetOperType	    *set_oper_list; /* Linked list of SET OPERATIONS to do on this plan at the end */
	unsigned int	     view_total_iter_keys;
	SqlKey		    *viewKeys[MAX_KEY_COUNT]; /* These represent the keys that map to this pplan */
	struct PhysicalPlan *dnf_prev, *dnf_next;     /* Linked list of plans that are at the same LP_SET_DNF level */
	LogicalPlan	    *lp_select_query;	      /* The owning LP_SELECT_QUERY or LP_TABLE_VALUE or LP_INSERT_INTO
						       * or LP_DELETE_FROM or LP_UPDATE logical plan corresponding to this
						       * physical plan.
						       */
	struct PhysicalPlan *dependent_plans_end;     /* Points to the last physical plan that was added to the linked list of
						       * physical plans as part of the "generate_physical_plan()" that first
						       * generated this "PhysicalPlan" structure. The linked list starting from
						       * the current "PhysicalPlan" structure going back the "prev" links until
						       * "dependent_plans_end" form a list of physical plans that need to be moved
						       * ahead in case we encounter the need for this physical plan again during
						       * "generate_physical_plan()". Moving these plans avoids the need for us to
						       * generate multiple physical plans for the same logical plan i.e. allowing us
						       * to have a 1-1 mapping between physical and logical plans.
						       */
	boolean_t in_where_clause;		      /* Used by generate_physical_plan() to convey to
						       * sub_query_check_and_generate_physical_plan() that this particular
						       * physical plan is currently processing a WHERE clause. Its set in
						       * generate_physical_plan() before processing WHERE clause and
						       * reset after processing it. We cannot use PhysicalPlanOptions to convey
						       * this information because we need to specifically identify if a
						       * particular physical plan is executing a WHERE clause or not.
						       */
	boolean_t key_lvn_can_be_zysqlnull; /* TRUE in case the query contains at least 1 LEFT JOIN and no RIGHT/FULL JOIN.
					     * In this case, we can emit much better M code (YDBOcto#1006). See commit
					     * message for more details on this field.
					     */
	int dnf_num;			    /* If this plan is part of a set of DNF sibling plans, this field indicates the
					     * dnf sibling number. Is unique for each sibling plan. Currently helps generate
					     * unique labels in the M code while emitting LEFT JOIN related code. This is
					     * because each DNF plan could contain DIFFERENT M code depending on how each
					     * of the DNF plans get optimized differently and therefore we cannot use one
					     * common M code for all DNF plans. Could be used in other scenarios in the future.
					     */
	boolean_t is_octo617_optimized;	    /* TRUE if YDBOcto#617 optimization (e.g. SELECT MAX(id) from names;) was done. */
	/* TRUE if this is the plan of a cross reference that a process start builds again (see "rebuild_listed_indexes()").
	 * INFO_INDEX_REBUILDING then names the index. So the messages about each cross reference of the index and its
	 * routine (INFO_GENERATING_XREF, INFO_XREF_BUILD, INFO_INDEX_USE) are not issued: a database can have thousands
	 * of indexes to build again.
	 */
	boolean_t in_global_reindexing;
#ifndef NDEBUG
	boolean_t emitting_octoLeftJoin_label; /* TRUE if we are emitting M code under the `octoLeftJoinNN` label. Used only by
						* an assert currently. Hence kept under a `NDEBUG` flag.
						*/
#endif
	boolean_t regexmatch_invoked; /* TRUE if this plan went through LP_BOOLEAN_REGEX_* code paths in tmpl_print_expression.
				       * If so, we need to emit M code at the end of the query to free up the compiled
				       * regex expression (YDBOcto#873).
				       */
	/* The LIKEs of this plan that are checked on each row by comparing the value with the prefix of their pattern
	 * (YDBOcto#1189). NULL if none.
	 */
	struct LikePrefixOnly *like_prefix_only;
} PhysicalPlan;

/* Below macro returns TRUE if GROUP BY or HAVING have been specified and/or Aggregate functions have been used in plan */
#define IS_GROUP_BY_PLAN(PLAN) (PLAN->aggregate_function_or_group_by_or_having_specified)

#define IS_INSERT_INTO_PHYSICAL_PLAN(PPLAN) ((NULL != PPLAN->lp_select_query) && (LP_INSERT_INTO == PPLAN->lp_select_query->type))
#define IS_DELETE_FROM_PHYSICAL_PLAN(PPLAN) ((NULL != PPLAN->lp_select_query) && (LP_DELETE_FROM == PPLAN->lp_select_query->type))
#define IS_UPDATE_PHYSICAL_PLAN(PPLAN)	    ((NULL != PPLAN->lp_select_query) && (LP_UPDATE == PPLAN->lp_select_query->type))
#define HYPHEN_LINE			    "---------------------------------------------------------"

/* A LIKE whose pattern is a literal prefix followed by only '%' (LP_BOOLEAN_REGEX_SENSITIVE_LIKE_PREFIX_ONLY, e.g. 'PAT%'),
 * that a plan checks on each row (e.g. a NOT LIKE, which cannot walk a cross reference). A value matches such a pattern
 * exactly when it starts with the prefix. So the plan works out the prefix of each such LIKE once, before its FOR loops,
 * and compares the start of each row's value with it, instead of matching a regex on each row (YDBOcto#1189).
 * The prefix is kept in PP_YDB_OCTO_ZLIKEPREFIX(<n>), where <n> is the position of the LIKE in this list, starting at 1
 * (see "tmpl_like_prefix_init.ctemplate").
 * The list also holds each ILIKE whose pattern starts with a character that has case and is a literal followed by only '%'
 * (LP_BOOLEAN_REGEX_INSENSITIVE_LIKE_PREFIX_ONLY, e.g. 'pat%'). It is checked the same way, with the value and the prefix
 * both in lower case.
 */
typedef struct LikePrefixOnly {
	LogicalPlan	      *like_plan; /* The LP_BOOLEAN_REGEX_SENSITIVE_LIKE_PREFIX_ONLY or ..._INSENSITIVE_... plan */
	struct LikePrefixOnly *next;
} LikePrefixOnly;

// This provides a convenient way to pass options to subplans
// which need to be aware of a request from a higher level
typedef struct PhysicalPlanOptions {
	// Parent will always represnt the parent of a plan
	struct PhysicalPlan *parent;
	// last_plan will always represent the end of linked list of plans
	struct PhysicalPlan **last_plan;
	struct PhysicalPlan  *dnf_plan_next;
	boolean_t	      stash_columns_in_keys;
	LogicalPlan	    **aggregate; /* Helps maintain a linked list of LP_AGGREGATE_FUNC* plans in each query.
					  * Subqueries inside the query maintain their own linked list.
					  */
	LogicalPlan **function;		 /* Helps maintain a linked list of LP_FUNCTION_CALL plans across entire query */
	LogicalPlan **table;		 /* Helps maintain a linked list of LP_TABLE plans across entire query */
	LogicalPlan **view;		 /* Helps maintain a linked list of LP_VIEW plans across entire query */
	LogicalPlan  *lp_select_query;	 /* Used by lp_verify_structure() call from generate_physical_plan() to know the
					  * LogicalPlan of the select query which invoked the function. The intention here
					  * is to access the address of pplan associated with this logical plan such that
					  * after generate_physical_plan() the pplan is initialized and it can be used by
					  * tmpl_print_expression.ctemplate to directly use it to fetch data associated with
					  * its unique_id.
					  */
	boolean_t regexmatch_invoked;	 /* TRUE if this logical plan has LP_BOOLEAN_REGEX_* as a child logical plan.
					  * Used later to propagate this value to the physical plan (YDBOcto#873).
					  */
	/* The LP_BOOLEAN_REGEX_SENSITIVE_LIKE_PREFIX_ONLY and LP_BOOLEAN_REGEX_INSENSITIVE_LIKE_PREFIX_ONLY plans in this logical
	 * plan. Used later to propagate this list to the physical plan (YDBOcto#1189).
	 */
	LikePrefixOnly *like_prefix_only;

} PhysicalPlanOptions;

PhysicalPlan *generate_physical_plan(LogicalPlan *plan, PhysicalPlanOptions *options);

/* Allocate and initialize (a few fields) a physical plan. Returns the allocated physical plan. */
PhysicalPlan *allocate_physical_plan(LogicalPlan *plan, PhysicalPlanOptions *plan_options, PhysicalPlanOptions *orig_plan_options);

// Outputs physical plans to temporary files located in config.plan_src_dir
//  Names are like ppplanXXXX, where XXXX is a unique number
// Returns TRUE on success
// Sets "*xref_plans" to the first of the cross reference plans of the query (NULL if it has none). They are a list of
// their own, linked through "next", that the caller can go through after this call.
int emit_physical_plan(PhysicalPlan *pplan, char *plan_filename, PhysicalPlan **xref_plans);

// Emits and reserves (nmonly=1) a single cross-reference physical plan; see definition for details.
// Reused by "build_index_via_aim.c" (CREATE INDEX) to build a cross reference eagerly.
int emit_and_reserve_xref_plan(PhysicalPlan *cur_plan, char **routine_name_out);

// Returns true if the key is a version of this column
int key_equals_column(SqlKey *key, SqlColumn *column);

// Returns true if the unique_id is found in pplan
boolean_t is_unique_id_a_key_of_pplan(PhysicalPlan *pplan, int unique_id);

int	      is_update_keycol_or_xref(PhysicalPlan *pplan);
int	      get_num_key_cols_in_set_clause(PhysicalPlan *pplan);
char	     *get_setoper_mlabref(SetOperType *set_oper, PhysicalPlan *pplan);
PhysicalPlan *get_physical_plan_from_unique_id(PhysicalPlan *pplan, int unique_id);
PhysicalPlan *get_physical_plan_and_key_for_unique_id(PhysicalPlan *pplan, int unique_id, SqlKey **matching_key);
PhysicalPlan *emit_sql_statement(SqlStatement *stmt, char *plan_filename);
int emit_physical_or_xref_plan(char *plan_filename, SqlStatement *stmt, char *tableName, char *columnName, PhysicalPlan *xref_plan);
int	  get_plan_output_key_id(PhysicalPlan *pplan);
int emit_xref_plan(char *plan_filename, char *tableName, char *columnName, PhysicalPlan *xref_plan);
void	  get_xref_routine_name(char *table_name, char *cache_key, char *routine_name);
char	 *get_xref_column_text(char *column_text, char *transform_routine, char *text);
void	  get_xref_global_name(char *table_name, char *cache_key, char *global_name);
int	  store_plan_xref(char *plan_filename, SqlKey *key);
int	  report_xref_key(SqlKey *key, boolean_t was_built);
boolean_t is_index_xref_key(SqlKey *key);
int	  report_plan_xrefs(char *plan_filename);
boolean_t table_is_octo_catalog_table(SqlTable *table, SqlColumn *column);
boolean_t is_octo617_optimization_possible(PhysicalPlan *pplan);

/* YDBOcto#1146 : Context label registry. The list itself is private to "src/physical/ctx_label.c";
 * it is per-M-routine state, so it is reset at the start of each routine and emptied by the emit.
 */
boolean_t ctx_label_needed(char *body, uint64_t body_len);
int	  ctx_label_stash(CtxLabelType type, char *table_name, char *column_name, char *body, uint64_t body_len);
void	  ctx_label_reset(void);
void	  ctx_label_emit(FILE *memstream);
DEBUG_ONLY(boolean_t ctx_label_list_is_empty(void);)

/* YDBAIM#96. Decides whether "tmpl_tablejoin" emits a row-existence guard on this key. Must be
 * called before the temporary clearing of "cross_reference_output_key" that is done for the
 * second half of a right join, with "xref_output_key_ignored" saying whether that clearing is
 * about to happen; see the comment on the function itself.
 */
boolean_t key_needs_row_existence_guard(PhysicalPlan *pplan, SqlKey *key, unsigned int cur_key, unsigned int total_keys,
					boolean_t xref_output_key_ignored);

#endif
