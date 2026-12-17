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

/* Test if "name" is an index
 *
 * Returns TRUE if "name" is an index or auto-index rather than a table or view.
 * Callers use it when a table or view lookup fails, to issue ERR_WRONG_TYPE.
 * Otherwise an existing index would be reported as an unknown table.
 */
boolean_t is_index_name(const char *name) {
	boolean_t is_auto;
	char	 *dot;

	if (find_index_or_autoindex(name, NULL, &is_auto))
		return TRUE;
	/* Like "find_view_or_table()", treat "schema.name" as "name" until Octo supports schemas (YDBOcto#99) */
	dot = strchr(name, '.');
	return dot != NULL && is_index_name(dot + 1);
}
