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

/* Sets "*in_use" to TRUE if "name" is already taken by a table, view, index or auto-index.
 * Tables, views and indexes share one namespace, as relations do in PostgreSQL.
 * CREATE TABLE, CREATE VIEW and CREATE INDEX call this to reject a duplicate name.
 * Otherwise the new object would overwrite the existing one's ^%ydboctoschema(name) nodes.
 * Auto-index naming calls it too, so a synthesized name never takes a name in use.
 *
 * All four kinds keep their nodes under ^%ydboctoschema(name), so one $DATA call covers them.
 * That avoids loading and caching a whole table definition just to test a name.
 *
 * Returns the ydb_data_s() status, and reports no error: the caller does that.
 * So a CREATE statement issues only the YottaDB error, and not also "already exists".
 * A ydb_tp_s() callback can also pass YDB_TP_RESTART back to ydb_tp_s() unreported.
 * On an error "*in_use" is TRUE, rather than risk overwriting something.
 */
int check_relation_name_in_use(const char *name, boolean_t *in_use) {
	ydb_buffer_t schema_global, name_buff;
	unsigned int data_ret;
	char	    *dot;
	int	     status;

	*in_use = TRUE;
	YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);
	YDB_STRING_TO_BUFFER((char *)name, &name_buff);
	status = ydb_data_s(&schema_global, 1, &name_buff, &data_ret);
	if (status != YDB_OK || data_ret != 0)
		return status;
	/* Like "find_view_or_table()", treat "schema.name" as "name" until Octo supports schemas (YDBOcto#99) */
	dot = strchr(name, '.');
	if (dot != NULL)
		return check_relation_name_in_use(dot + 1, in_use);
	*in_use = FALSE;
	return YDB_OK;
}
