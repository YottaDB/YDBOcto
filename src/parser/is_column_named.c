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

#include <string.h>

#include "octo.h"
#include "octo_types.h"

/* Test if a statement is a reference to a column named "name"
 *
 * Returns TRUE if "stmt" is a reference to a column named "name", with or without a qualifier such as "pol.".
 * The parser uses this to accept a few forms that psql's "\d tablename" queries send, but Octo cannot implement.
 * It runs before columns are matched to tables, so it cannot tell which table the column belongs to.
 */
boolean_t is_column_named(SqlStatement *stmt, const char *name) {
	char *column_name, *dot;

	if (stmt->type != value_STATEMENT || stmt->v.value->type != COLUMN_REFERENCE)
		return FALSE;
	column_name = stmt->v.value->v.reference;
	dot = strrchr(column_name, '.');
	if (dot != NULL)
		column_name = dot + 1;
	return strcmp(column_name, name) == 0;
}
