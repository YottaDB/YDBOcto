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
#include <string.h>

#include "octo.h"

/* Returns whether pg_catalog schema is valid
 * Only "pg_catalog" is currently accepted and is implemented only for psql "\d tablename" support.
 * Stock Postgres keeps its built-in operators and pseudo-types only in "pg_catalog".
 * Returns -1 if "schema_name" is not "pg_catalog"; 0 on success. Leaves error raising to the caller
 */
int is_valid_pg_catalog_schema(char *schema_name) { return strcasecmp(schema_name, "pg_catalog") ? -1 : 0; }

/* Validate the schema qualifier of "OPERATOR(schema.op)"
 *
 * Validates the schema qualifier in "OPERATOR(schema.op)" syntax, e.g. "pg_catalog" in
 * "OPERATOR(pg_catalog.~)". Shared by "qualified_comp_op" and the qualified regex predicate
 * operators in "parser.y", since both accept the same set of schemas.
 *
 * Returns -1 if validation failed (first an error is issued); 0 on success.
 */
int validate_operator_schema(SqlStatement *schema_value_stmt) {
	SqlValue *schema_value;
	char	 *schema_name;

	UNPACK_SQL_STATEMENT(schema_value, schema_value_stmt, value);
	schema_name = schema_value->v.string_literal;
	if (is_valid_pg_catalog_schema(schema_name) != 0) {
		ERROR(ERR_OPERATOR_SCHEMA_UNKNOWN, schema_name);
		return -1;
	}
	return 0;
}
