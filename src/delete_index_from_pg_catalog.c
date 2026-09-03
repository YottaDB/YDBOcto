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
#include "helpers.h"

#define CLEANUP(PG_CLASS, PG_INDEX, OID_BUFFER) \
	{                                       \
		free(PG_CLASS);                 \
		free(PG_INDEX);                 \
		YDB_FREE_BUFFER(&OID_BUFFER);   \
	}

#define CLEANUP_AND_RETURN(PG_CLASS, PG_INDEX, OID_BUFFER) \
	{                                                  \
		CLEANUP(PG_CLASS, PG_INDEX, OID_BUFFER);   \
		return 1;                                  \
	}

#define CLEANUP_AND_RETURN_IF_NOT_YDB_OK(STATUS, PG_CLASS, PG_INDEX, OID_BUFFER) \
	{                                                                        \
		YDB_ERROR_CHECK(STATUS);                                         \
		if (YDB_OK != STATUS) {                                          \
			CLEANUP_AND_RETURN(PG_CLASS, PG_INDEX, OID_BUFFER);      \
		}                                                                \
	}

/* Deletes an index's pg_catalog.pg_class/pg_catalog.pg_index rows.
 * This includes the "defsuffix" child node of the pg_index row.
 * Also deletes the ^%ydboctoschema(index_name,...) cross references written by store_index_in_pg_catalog().
 * Undoes what that function did.
 *
 * A no-op (returns 0) if "index_name" has no such catalog rows to begin with.
 * That happens, e.g., if it was never displayed by ROcto's "\d" -- the auto-created-xref case.
 *
 * Returns 0 for normal; 1 for error
 */
int delete_index_from_pg_catalog(const char *index_name) {
	int	      status;
	ydb_buffer_t *pg_class;
	ydb_buffer_t *pg_index;
	ydb_buffer_t  schema_subs[2];
	ydb_buffer_t  schema_global;
	ydb_buffer_t  oid_buffer;
	ydb_buffer_t  index_name_buff;

	pg_class = make_buffers(config->global_names.octo, 4, OCTOLIT_TABLES, OCTOLIT_PG_CATALOG, OCTOLIT_PG_CLASS, "");
	pg_index = make_buffers(config->global_names.octo, 4, OCTOLIT_TABLES, OCTOLIT_PG_CATALOG, OCTOLIT_PG_INDEX, "");
	OCTO_MALLOC_NULL_TERMINATED_BUFFER(&oid_buffer, INT64_TO_STRING_MAX);
	YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);
	YDB_STRING_TO_BUFFER((char *)index_name, &index_name_buff);
	schema_subs[0] = index_name_buff;

	/* ^%ydboctoschema(index_name,OCTOLIT_PG_CLASS) = oid */
	schema_subs[1] = pg_class[3];
	status = ydb_get_s(&schema_global, 2, &schema_subs[0], &oid_buffer);
	if (status != YDB_ERR_GVUNDEF) {
		CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, pg_class, pg_index, oid_buffer);
		pg_class[4] = oid_buffer;
		/* KILL ^%ydboctoocto(OCTOLIT_TABLES,OCTOLIT_PG_CATALOG,OCTOLIT_PG_CLASS,oid) */
		status = ydb_delete_s(&pg_class[0], 4, &pg_class[1], YDB_DEL_NODE);
		CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, pg_class, pg_index, oid_buffer);
		/* KILL ^%ydboctoschema(index_name,OCTOLIT_PG_CLASS) */
		status = ydb_delete_s(&schema_global, 2, &schema_subs[0], YDB_DEL_NODE);
		CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, pg_class, pg_index, oid_buffer);
	}

	/* ^%ydboctoschema(index_name,OCTOLIT_PG_INDEX) = oid */
	schema_subs[1] = pg_index[3];
	status = ydb_get_s(&schema_global, 2, &schema_subs[0], &oid_buffer);
	if (status != YDB_ERR_GVUNDEF) {
		CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, pg_class, pg_index, oid_buffer);
		pg_index[4] = oid_buffer;
		/* KILL ^%ydboctoocto(OCTOLIT_TABLES,OCTOLIT_PG_CATALOG,OCTOLIT_PG_INDEX,oid) -- YDB_DEL_TREE, not
		 * YDB_DEL_NODE, since this also removes the "defsuffix" child node beneath it.
		 */
		status = ydb_delete_s(&pg_index[0], 4, &pg_index[1], YDB_DEL_TREE);
		CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, pg_class, pg_index, oid_buffer);
		/* KILL ^%ydboctoschema(index_name,OCTOLIT_PG_INDEX) */
		status = ydb_delete_s(&schema_global, 2, &schema_subs[0], YDB_DEL_NODE);
		CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, pg_class, pg_index, oid_buffer);
	}

	CLEANUP(pg_class, pg_index, oid_buffer);
	return 0;
}
