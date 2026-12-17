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

/* Validate a "schema." qualifier that only accepts "pg_catalog"
 *
 * E.g. "pg_catalog" in "OPERATOR(pg_catalog.~)", "::pg_catalog.regtype" or "pg_catalog.unnest(...)".
 * Only "pg_catalog" is accepted, and only for psql "\d tablename" support:
 * stock Postgres keeps its built-in operators, pseudo-types and table functions in "pg_catalog".
 * "error" is the error to issue for any other schema; it names the construct being qualified.
 *
 * Returns -1 if validation failed (first an error is issued); 0 on success.
 */
int validate_pg_catalog_schema(SqlStatement *schema_value_stmt, enum ERROR error) {
	SqlValue *schema_value;
	char	 *schema_name;

	UNPACK_SQL_STATEMENT(schema_value, schema_value_stmt, value);
	schema_name = schema_value->v.string_literal;
	if (0 != strcasecmp(schema_name, "pg_catalog")) {
		/* Any other schema is not supported */
		ERROR(error, schema_name);
		return -1;
	}
	return 0;
}
