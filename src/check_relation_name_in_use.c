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

/* Test if a table, view or index has the name "name"
 *
 * Checks whether "name" is already taken by a table, view, index or auto-index (returned in '*in_use').
 * Tables, views and indexes share one namespace, as relations do in PostgreSQL.
 * CREATE TABLE, CREATE VIEW and CREATE INDEX call this to reject a duplicate name.
 * Otherwise the new object would overwrite the existing one's ^%ydboctoschema(name) nodes.
 * An automatic index makes the same $DATA check in M instead, and takes the next free name if its own is in use
 * (see freeAutoIndexName^%ydboctoIndex).
 *
 * All four kinds keep their nodes under ^%ydboctoschema(name), so one $DATA call covers them.
 * That avoids loading and caching a whole table definition just to test a name.
 *
 * An index that CREATE INDEX still builds has no nodes there yet, so its build marker is checked too
 * (see "buildingIndex^%ydboctoLock").
 *
 * Returns the YDB status of the ydb_data_s() or ydb_ci() call, and reports no error: the caller does that.
 * So a CREATE statement issues only the YottaDB error, and not also "already exists".
 * On an error "*in_use" is TRUE, rather than risk overwriting something.
 */
int check_relation_name_in_use(const char *name, boolean_t *in_use) {
	ydb_buffer_t schema_global, name_buff;
	ydb_string_t ci_name;
	ydb_int_t    building;
	unsigned int data_ret;
	char	    *dot;
	int	     status;

	*in_use = TRUE;
	YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);
	YDB_STRING_TO_BUFFER((char *)name, &name_buff);
	status = ydb_data_s(&schema_global, 1, &name_buff, &data_ret);
	if (status != YDB_OK || data_ret != 0)
		return status;
	/* A CREATE INDEX that is still building stores its record only at the end. Its build marker reserves the name. */
	ci_name.address = (char *)name;
	ci_name.length = strlen(name);
	status = ydb_ci("_ydboctoBuildingIndex", &building, &ci_name);
	if (status != YDB_OK || building)
		return status;
	/* Like "find_view_or_table()", treat "schema.name" as "name" until Octo supports schemas (YDBOcto#99) */
	dot = strchr(name, '.');
	if (dot != NULL)
		return check_relation_name_in_use(dot + 1, in_use);
	*in_use = FALSE;
	return YDB_OK;
}
