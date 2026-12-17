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

/* Clear the functions recorded for the index being qualified
 *
 * Deletes the lvn in which "qualify_create_index_expression()" records the functions an index uses.
 * CREATE INDEX calls this before qualifying its first element, so the lvn holds only that index's functions.
 * Returns YDB_OK on success, or a YDB_ERR_* status (already reported) on failure.
 */
int clear_index_function_dependencies(void) {
	ydb_buffer_t ydboctoIndexDependency;
	int	     status;

	YDB_LITERAL_TO_BUFFER(OCTOLIT_YDBOCTOINDEXDEPENDENCY, &ydboctoIndexDependency);
	status = ydb_delete_s(&ydboctoIndexDependency, 0, NULL, YDB_DEL_TREE);
	YDB_ERROR_CHECK(status);
	return status;
}
