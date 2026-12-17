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

#include <stdio.h>
#include <string.h>

#include "octo.h"
#include "octo_types.h"

/* Room for the longest build description "ddlLock^%ydboctoLock" returns, which names a table and an index */
#define DDL_LOCK_RESULT_MAX (2 * OCTO_MAX_IDENT + 128)

/* Take the exclusive DDL lock once the builds of a table are done
 *
 * Takes the exclusive DDL lock ^%ydboctoocto("ddl") for a DDL statement or a startup upgrade.
 * First releases the shared DDL lock ^%ydboctoocto("ddl",<pid>) that "run_query()" holds while it parses.
 * Some callers don't hold that lock, but releasing it is harmless.
 *
 * "table" says which index builds must have ended before the exclusive lock is granted (see ddlLock^%ydboctoLock):
 *   ALL_TABLES: every build. The safe default for new DDL. A wrong choice then only waits needlessly.
 *   NO_TABLES: none. Only for DDL that no build depends on, e.g. CREATE TABLE.
 *   A table name: the build of that table, e.g. for DROP TABLE.
 * Waits up to TIMEOUT_DDL_EXCLUSIVELOCK for all those locks at once, holding none of them meanwhile. So a builder that
 * retakes the exclusive DDL lock to finish never deadlocks with a waiting DDL statement.
 *
 * Then releases the build locks it took, and holds only the exclusive DDL lock. That stops a new CREATE INDEX or
 * startup repair from starting, as each starts under it. An automatic build takes only the build lock (see
 * "autoBuild^%ydboctoLock"), so one may start meanwhile. If DDL discards its plan, its query then fails with
 * ERR_AUTOINDEX_PLAN_DISCARDED. The caller only needs to release the exclusive DDL lock.
 * CREATE INDEX re-takes the table-specific build lock once it has validated the index (see "start_index_build()").
 *
 * On a timeout, issues ERR_INDEX_BUILD_IN_PROGRESS if a live build held a lock it waited for.
 * Otherwise issues the generic lock timeout error, which blames a long-running query.
 * Returns YDB_OK on success, or 1 on failure (an ERROR will already have been issued).
 */
int lock_ddl_after_builds_of(const char *table) {
	ydb_buffer_t octo_global, shared_subs[2];
	ydb_string_t ci_table, ci_result;
	char	     pid_buffer[INT64_TO_STRING_MAX], result[DDL_LOCK_RESULT_MAX + 1];
	int	     status;

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_DDL, &shared_subs[0]);
	shared_subs[1].buf_addr = pid_buffer;
	shared_subs[1].len_alloc = sizeof(pid_buffer);
	shared_subs[1].len_used = snprintf(pid_buffer, sizeof(pid_buffer), "%lld", (long long)config->process_id);
	status = ydb_lock_decr_s(&octo_global, 2, &shared_subs[0]);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1;

	if (table == NO_TABLES) {
		/* No build to wait for, so take only the exclusive DDL lock. A timeout issues the generic error. */
		status = ydb_lock_incr_s(TIMEOUT_DDL_EXCLUSIVELOCK, &octo_global, 1, &shared_subs[0]);
		YDB_ERROR_CHECK(status);
		return status == YDB_OK ? YDB_OK : 1;
	}
	ci_table.address = (char *)table;
	ci_table.length = strlen(table);
	ci_result.address = result;
	ci_result.length = DDL_LOCK_RESULT_MAX;
	status = ydb_ci("_ydboctoDDLLock", &ci_result, &ci_table, (ydb_int_t)(TIMEOUT_DDL_EXCLUSIVELOCK / TIMEOUT_1_SEC));
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1;
	if (ci_result.length == 0)
		return YDB_OK;
	result[ci_result.length] = '\0';
	if (strcmp(result, "0") == 0)
		YDB_ERROR_CHECK(YDB_LOCK_TIMEOUT); /* No live build blocked it, so issue the generic lock timeout error */
	else
		ERROR(ERR_INDEX_BUILD_IN_PROGRESS, result);
	return 1;
}
