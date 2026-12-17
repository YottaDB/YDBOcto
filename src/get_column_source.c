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

#include "octo.h"

/* Return the variable that holds the value of a column
 *
 * That is the GLOBAL keyword of "column", if it has one, else the GLOBAL of its table "table". It is a global (e.g.
 * "^names(keys(""id""))") or, for a few catalog tables such as pg_settings, a local variable. The cross reference of
 * the column is then a global or a local variable too.
 */
char *get_column_source(SqlColumn *column, SqlTable *table) {
	SqlOptionalKeyword *source_keyword;

	source_keyword = get_keyword(column, OPTIONAL_GLOBAL);
	if (NULL == source_keyword) {
		UNPACK_SQL_STATEMENT(source_keyword, table->source, keyword);
	}
	return source_keyword->v->v.value->v.string_literal;
}
