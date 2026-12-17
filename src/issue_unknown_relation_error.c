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

#include "octo.h"
#include "octo_types.h"

/* Issue the error for a table or view name that was not found
 *
 * Issues the error for a table or view name that the caller's lookup did not find.
 * If "name" is an index or auto-index, issues ERR_WRONG_TYPE instead, since the name does exist.
 * Every statement that needs a table or view calls this, so they all treat index names alike.
 *
 * "alt_name", if not NULL, is another spelling of "name" that the caller's lookup also tried.
 * The error message still shows "name", as the user typed it.
 * "only_table" is TRUE if only a table is allowed here, and FALSE if a view is allowed too.
 */
void issue_unknown_relation_error(const char *name, const char *alt_name, boolean_t only_table) {
	if (is_index_name(name) || (alt_name != NULL && is_index_name(alt_name))) {
		ERROR(ERR_WRONG_TYPE, name, only_table ? OCTOLIT_A_TABLE : OCTOLIT_A_TABLE_OR_VIEW);
		return;
	}
	if (only_table) {
		ERROR(ERR_UNKNOWN_TABLE, name);
		return;
	}
	ERROR(ERR_UNKNOWN_TABLE_OR_VIEW, name);
}
