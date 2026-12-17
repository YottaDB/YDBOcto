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
 * An automatic index counts too.
 * Callers use it when a table or view lookup fails, to issue ERR_WRONG_TYPE.
 * Otherwise an existing index would be reported as an unknown table.
 */
boolean_t is_index_name(const char *name) {
	const char *unqualified_name;
	boolean_t   is_auto;

	if (find_index_or_autoindex(name, NULL, &is_auto))
		return TRUE;
	/* Try the name without its schema (see "name_without_schema()") */
	unqualified_name = name_without_schema(name);
	return (NULL != unqualified_name) && is_index_name(unqualified_name);
}
