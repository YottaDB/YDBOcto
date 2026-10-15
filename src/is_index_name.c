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

/* Returns TRUE if "name" is an index or auto-index rather than a table or view.
 * Callers use it when a table or view lookup fails, to issue ERR_WRONG_TYPE.
 * Otherwise an existing index would be reported as an unknown table.
 */
boolean_t is_index_name(const char *name) {
	ydb_buffer_t schema_global, subs[2];
	unsigned int data_ret;
	char	    *dot;
	int	     status;

	if (find_index(name, NULL))
		return TRUE;
	/* An auto-index has no ^%ydboctoschema(name) type node, only its pg_catalog oid nodes.
	 * Check its OCTOLIT_PG_INDEX node, which only indexes and auto-indexes have.
	 * See "lp_synthesize_autoindex_catalog_entry()" and "store_index_in_pg_catalog()".
	 */
	YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);
	YDB_STRING_TO_BUFFER((char *)name, &subs[0]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_PG_INDEX, &subs[1]);
	status = ydb_data_s(&schema_global, 2, &subs[0], &data_ret);
	YDB_ERROR_CHECK(status);
	if (status == YDB_OK && data_ret != 0)
		return TRUE;
	/* Like "find_view_or_table()", treat "schema.name" as "name" until Octo supports schemas (YDBOcto#99) */
	dot = strchr(name, '.');
	return dot != NULL && is_index_name(dot + 1);
}
