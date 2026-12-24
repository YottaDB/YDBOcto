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

#include <stdlib.h>
#include <assert.h>

#include "octo.h"
#include "octo_types.h"
#include "logical_plan.h"

/* This file chooses the order in which a query with an INNER JOIN reads its tables, and rewrites the logical plan to it.
 *
 * lp_optimize_inner_join()
 *    |
 *    |-- 1. Is there anything to do?          joinreorder = false, ORDER BY with a LIMIT,
 *    |                                        an OUTER JOIN, or no INNER JOIN ------------> return
 *    |
 *    |-- 2. Take the query apart: a list of tables, and a list of terms
 *    |       add_terms()                      splits the ON and WHERE conditions at each AND
 *    |         note_references()              notes which tables each term names
 *    |
 *    |-- 3. Choose the order
 *    |       choose_order()                   picks one table after another -- none better --> return
 *    |         has_lookup()                   can any term find the rows of this table?
 *    |           is_lookup_of_table()         can this term? It is "column = constant" or "column = column read before"
 *    |             is_column_lookup_possible()    is there a key or a cross reference for the column?
 *    |
 *    `-- 4. Put the query together again
 *            apply_order()                    moves the tables, and each term to the first table where it can be checked
 *
 * Steps 1 to 3 change nothing in the logical plan. Only "apply_order()" does.
 */

#define NO_TABLE -1 /* A value, or a column of a parent query: known before any table of this query is read */

/* One of the AND-ed terms of the WHERE and ON conditions of a query */
typedef struct {
	LogicalPlan *condition;
	boolean_t    stays_in_where; /* TRUE if the tables that the term names are not all known (e.g. it has a sub-query) */
	boolean_t    is_moved;	     /* TRUE once "apply_order()" has put the term in its place */
} JoinTerm;

/* The FROM/JOIN list of a query, with its conditions split into AND-ed terms.
 * A table is identified by its index in the list as written.
 */
typedef struct {
	int	      num_tables;
	int	      num_terms;
	LogicalPlan **table_joins; /* the LP_TABLE_JOIN of each table */
	int	     *unique_ids;  /* the unique_id of each table */
	JoinTerm     *terms;	   /* the terms, those of the ON conditions first, in the order in which they are written */
	boolean_t    *references;  /* "references[(term * num_tables) + table]" is TRUE if "term" names a column of "table" */
} JoinList;

/* Return the table of the FROM/JOIN list that has the given unique_id, or NO_TABLE if it is of a parent query */
static int find_table(JoinList *list, int unique_id) {
	int table;

	for (table = 0; table < list->num_tables; table++) {
		if (list->unique_ids[table] == unique_id) {
			return table;
		}
	}
	return NO_TABLE;
}

/* Count the AND-ed terms of a condition */
static int count_terms(LogicalPlan *condition) {
	if (NULL == condition) {
		return 0;
	}
	if (LP_BOOLEAN_AND == condition->type) {
		return count_terms(condition->v.lp_default.operand[0]) + count_terms(condition->v.lp_default.operand[1]);
	}
	return 1;
}

/* Note the tables of the FROM/JOIN list whose columns an expression names
 *
 * Sets "references[table]" for each. Returns FALSE if they cannot all be told: the expression has a sub-query, a column of
 * a parent query, or a plan type that this function does not know. Its term then goes to the WHERE clause, which is
 * checked once every table is read, so it is right there whatever it names.
 */
static boolean_t note_references(JoinList *list, LogicalPlan *expression, boolean_t *references) {
	LPActionType type;
	int	     table;

	if (NULL == expression) {
		return TRUE;
	}
	type = expression->type;
	switch (type) {
	case LP_VALUE:
		return TRUE;
	case LP_COLUMN_ALIAS:
	case LP_DERIVED_COLUMN:
		table = find_table(list, lp_get_unique_id_from_lp_column_alias_or_lp_derived_column(expression));
		if (NO_TABLE == table) {
			return FALSE; /* A column of a parent query */
		}
		references[table] = TRUE;
		return TRUE;
	case LP_COLUMN_LIST: /* The values of an IN, or the arguments of a function */
	case LP_WHERE:	     /* One of those arguments */
	case LP_FUNCTION_CALL:
	case LP_GREATEST:
	case LP_LEAST:
	case LP_NULL_IF:
	case LP_COALESCE_CALL:
	case LP_CASE:
	case LP_CASE_STATEMENT:
	case LP_CASE_BRANCH:
	case LP_CASE_BRANCH_STATEMENT:
		break; /* Its operands tell */
	default:
		if ((LP_ADDITION <= type) && (LP_UNARY_LAST > type) && (LP_BOOLEAN_EXISTS != type)
		    && (LP_BOOLEAN_NOT_EXISTS != type)) {
			break; /* An operator: its operands tell */
		}
		return FALSE;
	}
	return note_references(list, expression->v.lp_default.operand[0], references)
	       && note_references(list, expression->v.lp_default.operand[1], references);
}

/* Add the AND-ed terms of a condition to the list of terms */
static void add_terms(JoinList *list, LogicalPlan *condition) {
	JoinTerm *term;

	if (NULL == condition) {
		return;
	}
	if (LP_BOOLEAN_AND == condition->type) {
		add_terms(list, condition->v.lp_default.operand[0]);
		add_terms(list, condition->v.lp_default.operand[1]);
		return;
	}
	term = &list->terms[list->num_terms];
	term->condition = condition;
	term->stays_in_where = !note_references(list, condition, &list->references[list->num_terms * list->num_tables]);
	list->num_terms++;
}

/* Test if the rows of a table that have a given value in a column can be found without reading the whole table
 *
 * That is so for the first key column, whose values are the first subscripts of the table's global, and for a column with
 * a cross reference that is built, or that this query may build. The rules are those by which
 * "lp_optimize_where_multi_equals_ands_helper()" fixes a key, which runs after the order of the tables is chosen.
 */
static boolean_t is_column_lookup_possible(SqlColumnAlias *column_alias) {
	SqlTableAlias *table_alias;
	SqlTable      *table;
	SqlColumn     *column;
	SqlValue      *table_name, *column_name;

	if (column_STATEMENT != column_alias->column->type) {
		return FALSE; /* "table.*" is not one column */
	}
	UNPACK_SQL_STATEMENT(table_alias, column_alias->table_alias_stmt, table_alias);
	if (create_table_STATEMENT != table_alias->table->type) {
		return FALSE; /* A VALUES clause has no key column and no cross reference */
	}
	UNPACK_SQL_STATEMENT(table, table_alias->table, create_table);
	UNPACK_SQL_STATEMENT(column, column_alias->column, column);
	if (IS_KEY_COLUMN(column) && (0 == lp_get_key_num(column)) && !IS_XREF_VALUE_TRANSFORMED(table, column)) {
		return TRUE; /* The table's global serves the first key column */
	}
	if (table->has_iterator || (NULL != get_keyword(column, OPTIONAL_EXTRACT))
	    || ('^' != get_column_source(column, table)[0])) {
		/* An ITERATOR or EXTRACT column has no cross reference. That of a table in a local variable is built by each
		 * query, which reads the whole table.
		 */
		return FALSE;
	}
	if (!IS_KEY_COLUMN(column) && (0 >= get_column_global_key_prefix(column, table))) {
		return FALSE; /* The GLOBAL of the column has a layout that a cross reference cannot walk */
	}
	UNPACK_SQL_STATEMENT(table_name, table->tableName, value);
	UNPACK_SQL_STATEMENT(column_name, column->columnName, value);
	if (aim_xref_already_built(table_name->v.reference, column_name->v.reference)) {
		return TRUE;
	}
	if (config->autoindex && !index_build_in_progress(table_name->v.reference)) {
		return TRUE; /* This query builds the cross reference */
	}
	/* The order chosen without the cross reference is cached with the plan, so ask for a new plan once it is built */
	return note_scan_of_incomplete_xref(table_name->v.reference, column_name->v.reference);
}

/* Test if a term finds the rows of a table by the value of a column
 *
 * The term compares a column of "table", by which its rows can be looked up, with one of:
 *   - "is_placed" is NULL: a constant, i.e. "column = value", "column IN (values)" or "column IS NULL". A column of a parent
 *     query is a constant too.
 *   - "is_placed" is not NULL: "column = column" of a table that "is_placed" marks, i.e. one that is read before "table".
 */
static boolean_t is_lookup_of_table(JoinList *list, JoinTerm *term, int table, boolean_t *is_placed) {
	LogicalPlan *condition, *column, *other;
	LPActionType type;
	int	     side, num_sides, other_table;

	condition = term->condition;
	type = condition->type;
	switch (type) {
	case LP_BOOLEAN_EQUALS:
		num_sides = 2;
		break;
	case LP_BOOLEAN_IN:
	case LP_BOOLEAN_IS:
		num_sides = 1; /* The column can only be on the left */
		break;
	default:
		return FALSE;
	}
	for (side = 0; side < num_sides; side++) {
		boolean_t is_index_expression;

		column = condition->v.lp_default.operand[side];
		other = condition->v.lp_default.operand[1 - side];
		other_table = NO_TABLE;
		is_index_expression = (LP_INDEX_EXPRESSION == column->type);
		if (is_index_expression) {
			column = column->extra_detail.lp_index_expression.lp_column_alias;
		}
		if ((LP_COLUMN_ALIAS != column->type)
		    || (find_table(list, lp_get_unique_id_from_lp_column_alias_or_lp_derived_column(column)) != table)) {
			continue;
		}
		/* See what the column is compared with */
		if (LP_BOOLEAN_IS == type) {
			assert(LP_VALUE == other->type);
			if (!IS_NUL_VALUE(other->v.lp_value.value->type)) {
				continue; /* IS TRUE and IS FALSE do not fix a key */
			}
		} else if (LP_COLUMN_LIST == other->type) {
			LogicalPlan *cur;

			for (cur = other; NULL != cur; cur = cur->v.lp_default.operand[1]) {
				if (LP_VALUE != cur->v.lp_default.operand[0]->type) {
					break;
				}
			}
			if (NULL != cur) {
				continue; /* An IN list with an expression does not fix a key */
			}
		} else if (LP_COLUMN_ALIAS == other->type) {
			other_table = find_table(list, lp_get_unique_id_from_lp_column_alias_or_lp_derived_column(other));
		} else if (!lp_is_value_operand(other)) {
			continue; /* An expression does not fix a key. A value with a sign or a cast does, e.g. "'1'::integer". */
		}
		if (NULL == is_placed) {
			if (NO_TABLE != other_table) {
				continue; /* A column of a table of this query is no constant */
			}
		} else if ((NO_TABLE == other_table) || !is_placed[other_table]) {
			continue; /* A constant, or a column of a table (or of this one) that is not read before this one */
		}
		/* An expression index matches only if it is built (see "match_index_expressions()") */
		if (is_index_expression || is_column_lookup_possible(column->v.lp_column_alias.column_alias)) {
			return TRUE;
		}
	}
	return FALSE;
}

/* Test if any term finds the rows of a table by the value of a column (see "is_lookup_of_table()") */
static boolean_t has_lookup(JoinList *list, int table, boolean_t *is_placed) {
	int term;

	for (term = 0; term < list->num_terms; term++) {
		if (is_lookup_of_table(list, &list->terms[term], table, is_placed)) {
			return TRUE;
		}
	}
	return FALSE;
}

/* Choose the order in which to read the tables
 *
 * The first table is the first one, as written, that has a constant condition which finds its rows. Then comes, each time,
 * the first table whose rows are found by a column of a table that is already placed. If there is none, the first one with
 * a constant condition comes next, or else the first one that is left.
 * Fills "order" with the tables in that order. Returns FALSE if the order as written is to be kept.
 */
static boolean_t choose_order(JoinList *list, int *order, boolean_t *is_placed, boolean_t *has_constant) {
	int	  position, table, other;
	boolean_t is_changed;

	is_changed = FALSE;
	for (table = 0; table < list->num_tables; table++) {
		has_constant[table] = has_lookup(list, table, NULL);
	}
	for (position = 0; position < list->num_tables; position++) {
		int next_table;

		next_table = NO_TABLE;
		for (table = 0; (0 < position) && (table < list->num_tables); table++) {
			if (!is_placed[table] && has_lookup(list, table, is_placed)) {
				next_table = table;
				break;
			}
		}
		for (table = 0; (NO_TABLE == next_table) && (table < list->num_tables); table++) {
			if (!is_placed[table] && has_constant[table]) {
				next_table = table;
			}
		}
		if (NO_TABLE == next_table) {
			if (0 == position) {
				return FALSE; /* No constant condition: nothing tells which table is best read first */
			}
			for (table = 0; is_placed[table]; table++)
				;
			next_table = table;
		}
		/* A table that is written before one already placed is now read once for each row of that one. That is no gain
		 * if each time the whole table is read.
		 */
		for (other = next_table + 1; other < list->num_tables; other++) {
			if (is_placed[other]) {
				if (!has_constant[next_table] && !has_lookup(list, next_table, is_placed)) {
					return FALSE;
				}
				break;
			}
		}
		if (next_table != position) {
			is_changed = TRUE;
		}
		order[position] = next_table;
		is_placed[next_table] = TRUE;
	}
	return is_changed;
}

/* Add a term to a condition (an LP_WHERE), after the terms it has */
static void append_term(LogicalPlan *where, LogicalPlan *term) {
	LogicalPlan *and_plan;

	if (NULL == where->v.lp_default.operand[0]) {
		where->v.lp_default.operand[0] = term;
		return;
	}
	MALLOC_LP_2ARGS(and_plan, LP_BOOLEAN_AND);
	and_plan->v.lp_default.operand[0] = where->v.lp_default.operand[0];
	and_plan->v.lp_default.operand[1] = term;
	where->v.lp_default.operand[0] = and_plan;
}

/* Add a term to the ON condition of the table at a position of the new order */
static void append_term_to_on(JoinList *list, int position, JoinTerm *term) {
	LogicalPlan *table_join, *on_condition;

	table_join = list->table_joins[position];
	on_condition = table_join->extra_detail.lp_table_join.join_on_condition;
	if (NULL == on_condition) {
		MALLOC_LP_2ARGS(on_condition, LP_WHERE);
		table_join->extra_detail.lp_table_join.join_on_condition = on_condition;
	}
	append_term(on_condition, term->condition);
	term->is_moved = TRUE;
}

/* Put the tables in the given order, and each term where all the tables it names have been read
 *
 * The LP_TABLE_JOIN plans keep their place and join type, and only the tables under them move. A term goes to the ON
 * condition of the last of its tables, as early as it can be checked. One that names no table goes to the first table.
 *
 * In each ON condition, the terms that find the rows of the table by a table read before it come first, as the key fixing
 * uses the first term it can. E.g. for "p.id > 5 AND p.id = o.patient", it would otherwise read every patient above 5 again
 * for each order, and not only the patient of the order.
 */
static void apply_order(JoinList *list, int *order, LogicalPlan *where) {
	LogicalPlan **tables;
	boolean_t    *is_placed;
	int	      position, term;

	tables = octo_cmalloc(memory_chunks, sizeof(LogicalPlan *) * list->num_tables);
	for (position = 0; position < list->num_tables; position++) {
		tables[position] = list->table_joins[order[position]]->v.lp_default.operand[0];
	}
	for (position = 0; position < list->num_tables; position++) {
		list->table_joins[position]->v.lp_default.operand[0] = tables[position];
		list->table_joins[position]->extra_detail.lp_table_join.join_on_condition = NULL;
	}
	where->v.lp_default.operand[0] = NULL;

	is_placed = octo_cmalloc(memory_chunks, sizeof(boolean_t) * list->num_tables);
	for (position = 0; position < list->num_tables; position++) {
		for (term = 0; term < list->num_terms; term++) {
			if (!list->terms[term].stays_in_where
			    && is_lookup_of_table(list, &list->terms[term], order[position], is_placed)) {
				append_term_to_on(list, position, &list->terms[term]);
			}
		}
		is_placed[order[position]] = TRUE;
	}

	for (term = 0; term < list->num_terms; term++) {
		if (list->terms[term].is_moved) {
			continue;
		}
		if (list->terms[term].stays_in_where) {
			append_term(where, list->terms[term].condition);
			continue;
		}
		for (position = list->num_tables - 1; 0 < position; position--) {
			if (list->references[(term * list->num_tables) + order[position]]) {
				break;
			}
		}
		append_term_to_on(list, position, &list->terms[term]);
	}
}

/* Reorder the tables of a query that has an INNER JOIN, so that it starts with the rows that a constant selects
 *
 * E.g. "FROM patient p INNER JOIN order1 o ON p.id = o.patient WHERE o.status = 0" reads the orders with that status, and
 * the patient of each, instead of every patient and the orders of each (YDBOcto#317).
 *
 * The conditions move with the tables, as an ON condition can only be checked once all its tables are read. For INNER,
 * CROSS and NATURAL JOINs, a term selects the same rows in any ON condition or in the WHERE clause. For an OUTER JOIN it
 * does not, so a query with one is left as is. So is a query with no INNER JOIN: "lp_optimize_cross_join()" handles it.
 * If the order does not change, the plan is not touched.
 *
 * "table_join" is the start of the list of tables/joins in this query, and "where" its WHERE clause.
 */
void lp_optimize_inner_join(LogicalPlan *plan, LogicalPlan *table_join, LogicalPlan *where) {
	JoinList     list;
	LogicalPlan *cur, *on_condition;
	int	     table, max_terms;
	int	    *order;
	boolean_t    is_inner_join_seen;

	if (!config->joinreorder) {
		return; /* The user asked to keep the order as written */
	}
	if (NULL != lp_get_order_by_of_query_with_limit(plan)) {
		SqlOptionalKeyword *limit;

		limit = get_keyword_from_keywords(lp_get_select_keywords(plan)->v.lp_keywords.keywords, OPTIONAL_LIMIT);
		if (!limit->is_added_by_parser) {
			return; /* The order as written may give the ORDER BY order with no sort, and stop at the LIMIT */
		}
	}

	is_inner_join_seen = FALSE;
	list.num_tables = 0;
	max_terms = count_terms(where->v.lp_default.operand[0]);
	for (cur = table_join; NULL != cur; cur = cur->v.lp_default.operand[1]) {
		enum SqlJoinType join_type;

		join_type = cur->extra_detail.lp_table_join.cur_join_type;
		if (IS_OUTER_JOIN(join_type)) {
			return; /* A term is not free to move across an OUTER JOIN */
		}
		if (INNER_JOIN == join_type) {
			is_inner_join_seen = TRUE;
		}
		on_condition = cur->extra_detail.lp_table_join.join_on_condition;
		if (NULL != on_condition) {
			max_terms += count_terms(on_condition->v.lp_default.operand[0]);
		}
		list.num_tables++;
	}
	if (!is_inner_join_seen) {
		return; /* "lp_optimize_cross_join()" handles this query */
	}

	/* "octo_cmalloc()" returns zeroed memory, which is freed with the query */
	list.table_joins = octo_cmalloc(memory_chunks, sizeof(LogicalPlan *) * list.num_tables);
	list.unique_ids = octo_cmalloc(memory_chunks, sizeof(int) * list.num_tables);
	list.terms = octo_cmalloc(memory_chunks, sizeof(JoinTerm) * (max_terms + 1)); /* + 1 as there may be no term */
	list.references = octo_cmalloc(memory_chunks, sizeof(boolean_t) * (max_terms + 1) * list.num_tables);
	list.num_terms = 0;
	for (cur = table_join, table = 0; NULL != cur; cur = cur->v.lp_default.operand[1], table++) {
		list.table_joins[table] = cur;
		list.unique_ids[table] = lp_get_tablejoin_unique_id(cur);
	}
	for (table = 0; table < list.num_tables; table++) {
		on_condition = list.table_joins[table]->extra_detail.lp_table_join.join_on_condition;
		if (NULL != on_condition) {
			add_terms(&list, on_condition->v.lp_default.operand[0]);
		}
	}
	add_terms(&list, where->v.lp_default.operand[0]);
	assert(max_terms == list.num_terms);

	order = octo_cmalloc(memory_chunks, sizeof(int) * list.num_tables);
	if (choose_order(&list, order, octo_cmalloc(memory_chunks, sizeof(boolean_t) * list.num_tables),
			 octo_cmalloc(memory_chunks, sizeof(boolean_t) * list.num_tables))) {
		apply_order(&list, order, where);
		lp_emit_plan(plan, "AFTER lp_optimize_inner_join()");
	}
}
