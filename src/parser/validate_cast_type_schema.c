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

/* Validate the schema qualifier of a "::schema.typename" cast
 *
 * Validates the schema qualifier in "::schema.typename" cast syntax, e.g. "pg_catalog" in
 * "::pg_catalog.regtype". Shared by "cast_specification"'s "qualified_cast_type_prefix" and its
 * schema-qualified-but-unknown-type-name fallback in "parser.y". Also validates the schema of
 * "schema.unnest(...)" in "table_reference" in "select.y". See
 * "is_valid_pg_catalog_schema()" for why only "pg_catalog" is accepted.
 *
 * Returns -1 if validation failed (first an error is issued); 0 on success.
 */
int validate_cast_type_schema(SqlStatement *schema_value_stmt) {
	SqlValue *schema_value;
	char	 *schema_name;

	UNPACK_SQL_STATEMENT(schema_value, schema_value_stmt, value);
	schema_name = schema_value->v.string_literal;
	if (is_valid_pg_catalog_schema(schema_name) != 0) {
		ERROR(ERR_TYPE_SCHEMA_UNKNOWN, schema_name);
		return -1;
	}
	return 0;
}
