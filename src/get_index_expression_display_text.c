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

/* Test if an identifier needs double quotes, as quote_ident() decides
 *
 * That is, if "name" would not read back as the same identifier without them.
 * A plain identifier is a lowercase letter or "_", then lowercase letters, digits or "_".
 * Unlike "quote_ident()", reserved words are not quoted: the result is only ever displayed, never re-parsed.
 */
static boolean_t identifier_needs_quotes(char *name) {
	char *c;

	if (!((*name >= 'a' && *name <= 'z') || *name == '_'))
		return TRUE;
	for (c = name + 1; *c; c++)
		if (!((*c >= 'a' && *c <= 'z') || (*c >= '0' && *c <= '9') || *c == '_'))
			return TRUE;
	return FALSE;
}

/* Spell a leaf of an index expression in its canonical form
 *
 * "walk_index_expression()" visitor. Spells every column reference as the indexed column's own name,
 * dropping any table qualifier, and quotes a column or function name only when it needs quotes.
 * So "names.firstName", "firstname" and "\"firstname\"" all print as "firstname".
 * In a query, qualification turns each column reference into a "column_alias_STATEMENT" pointing at its column.
 * Such a leaf becomes a new COLUMN_REFERENCE, so "n.firstName" in "FROM names n" also prints as "firstname".
 */
static boolean_t canonicalize_node(SqlStatement **node_ptr, void *column) {
	SqlValue *value, *column_name;

	if ((*node_ptr)->type == function_call_STATEMENT) {
		/* Its name is a leaf of its own, visited next */
		return TRUE;
	}
	if ((*node_ptr)->type == column_alias_STATEMENT) {
		SqlColumnAlias *column_alias;

		/* The caller passes an expression that reads only "column" */
		UNPACK_SQL_STATEMENT(column_alias, *node_ptr, column_alias);
		assert(column_alias->column->type == column_STATEMENT);
		assert(column_alias->column->v.column == (SqlColumn *)column);
		UNUSED(column_alias);
		SQL_VALUE_STATEMENT(*node_ptr, COLUMN_REFERENCE, NULL);
	}
	UNPACK_SQL_STATEMENT(value, *node_ptr, value);
	switch (value->type) {
	case COLUMN_REFERENCE:
		UNPACK_SQL_STATEMENT(column_name, ((SqlColumn *)column)->columnName, value);
		value->v.reference = column_name->v.reference;
		/* fall through */
	case FUNCTION_NAME:
		value->is_double_quoted = identifier_needs_quotes(value->v.reference);
		break;
	default:
		break;
	}
	return TRUE;
}

/* Return the canonical display text of an index expression
 *
 * The expression is one CREATE INDEX expression element on "column". "\d tablename" and "pg_get_indexdef()" show this
 * text. For example, "UPPER( names.firstName )" becomes "upper(firstname)".
 *
 * The text is rebuilt from a normalized copy of the expression tree by "emit_check_constraint()", so the user's
 * whitespace, keyword case, table qualifiers and unneeded quotes are dropped, and each binary operation gets
 * wrapped in parentheses. "expr" itself is left untouched.
 * That function covers every node type that "walk_index_expression()" accepts.
 *
 * The text is stored per index element, and queries find an expression index by comparing it with their own.
 * The name of the routine of the expression, which is also the key of its AIM cross reference, is a hash of this text
 * (see "generate_index_column_expression_routine()"). So a change to the output of this function or
 * "emit_check_constraint()" needs an FMT_INDEX_DEFINITION bump. The index-format upgrade then gives each index the key
 * and the text of this Octo (see "rekey_index_columns()"), and builds its cross reference again. Without the bump, an
 * index keeps the key and the text of the older Octo, and no query reads it. The TCI168 subtest fails if the key of an
 * expression changes, as a reminder of the bump. Avoid such changes.
 *
 * Returns a NUL-terminated string owned by "memory_chunks", or NULL on error (an ERROR will already have been issued).
 */
char *get_index_expression_display_text(SqlStatement *expr, SqlColumn *column) {
	SqlStatement *expr_copy;
	char	     *buffer, *buff_ptr, *out;
	int	      buffer_size, status;
	size_t	      len;
	boolean_t     walked;

	expr_copy = copy_sql_statement(expr);
	walked = walk_index_expression(&expr_copy, canonicalize_node, column, FALSE);
	assert(walked); /* The caller checked the expression with "walk_index_expression()" */
	UNUSED(walked);
	buffer_size = OCTO_INIT_BUFFER_LEN;
	buffer = (char *)malloc(sizeof(char) * buffer_size);
	buffer[0] = '\0';
	buff_ptr = buffer;
	status = emit_check_constraint(&buffer, &buffer_size, &buff_ptr, expr_copy);
	if (status < 0) {
		assert(FALSE);
		free(buffer);
		ERROR(ERR_UNKNOWN_KEYWORD_STATE, "");
		return NULL;
	}
	len = strlen(buffer);
	out = octo_cmalloc(memory_chunks, len + 1);
	memcpy(out, buffer, len + 1);
	free(buffer);
	return out;
}
