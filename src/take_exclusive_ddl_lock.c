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
#include <assert.h>

#include "octo.h"
#include "octo_types.h"

/* Set up the buffers of the shared DDL lock ^%ydboctoocto("ddl",<pid>)
 *
 * "lock" gets the global name and the two subscripts, so "ydb_lock_incr_s(timeout, &lock[0], 2, &lock[1])" takes the
 * lock, and "ydb_lock_decr_s(&lock[0], 2, &lock[1])" releases it. "lock[1]" alone is the exclusive DDL lock
 * ^%ydboctoocto("ddl"). "pid_buffer" (INT64_TO_STRING_MAX bytes) gets the process id as text.
 * Each query holds the shared lock while it parses and runs, so that DDL, which takes the exclusive lock, waits for it.
 */
void init_shared_ddl_lock(ydb_buffer_t *lock, char *pid_buffer) {
	YDB_STRING_TO_BUFFER(config->global_names.octo, &lock[0]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_DDL, &lock[1]);
	/* INT64_TO_STRING_MAX bytes can store at most an 8-byte quantity, hence the 8 in the assert below */
	assert(8 >= sizeof(pid_t));
	lock[2].buf_addr = pid_buffer;
	lock[2].len_alloc = INT64_TO_STRING_MAX;
	lock[2].len_used = snprintf(pid_buffer, INT64_TO_STRING_MAX, "%lld", (long long)config->process_id);
	assert(lock[2].len_used < lock[2].len_alloc);
}

/* Release the exclusive DDL lock ^%ydboctoocto("ddl")
 *
 * "take_exclusive_ddl_lock()" took it.
 * Returns YDB_OK, or the YDB_ERR_* status of the release (already reported).
 */
int release_exclusive_ddl_lock(void) {
	ydb_buffer_t octo_global, ddl_sub;
	int	     status;

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_DDL, &ddl_sub);
	/* M: LOCK -^%ydboctoocto("ddl") */
	status = ydb_lock_decr_s(&octo_global, 1, &ddl_sub);
	YDB_ERROR_CHECK(status);
	return status;
}

/* Issue the error for DDL or a CREATE INDEX that the build lock of a table kept out
 *
 * "description" is what "describeLiveBuild^%ydboctoLock" returned, directly or through "ddlLock^%ydboctoLock". Its buffer
 * has LIVE_BUILD_DESCRIPTION_MAX + 1 bytes. It names the live build that holds the lock, or is "0" if none does.
 * Issues ERR_INDEX_BUILD_IN_PROGRESS for a live build, else the generic lock timeout error, which blames a long-running
 * query.
 */
void issue_build_blocked_error(ydb_string_t *description) {
	assert(LIVE_BUILD_DESCRIPTION_MAX >= description->length);
	description->address[description->length] = '\0';
	if (0 == strcmp(description->address, "0")) {
		YDB_ERROR_CHECK(YDB_LOCK_TIMEOUT); /* No live build holds it, so issue the generic lock timeout error */
	} else {
		ERROR(ERR_INDEX_BUILD_IN_PROGRESS, description->address);
	}
}

/* Take the exclusive DDL lock, after the index builds that the DDL must wait for
 *
 * The lock is ^%ydboctoocto("ddl"). The caller is a DDL statement or a startup upgrade.
 * First releases the shared DDL lock ^%ydboctoocto("ddl",<pid>) that "run_query()" holds while it parses.
 * Some callers don't hold that lock, but releasing it is harmless.
 *
 * "table" says which index builds must have ended before the exclusive lock is granted (see ddlLock^%ydboctoLock):
 *   WAIT_FOR_ALL_BUILDS: every build. The safe default for new DDL. A wrong choice then only waits needlessly.
 *   WAIT_FOR_NO_BUILD: none. Only for DDL that no build depends on, e.g. CREATE TABLE.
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
 * On a timeout, issues the error of "issue_build_blocked_error()".
 * Returns YDB_OK on success, or 1 on failure (an ERROR will already have been issued).
 */
int take_exclusive_ddl_lock(const char *table) {
	ydb_buffer_t ddl_lock[3];
	ydb_string_t ci_table, ci_result;
	char	     pid_buffer[INT64_TO_STRING_MAX], result[LIVE_BUILD_DESCRIPTION_MAX + 1];
	int	     status;

	init_shared_ddl_lock(ddl_lock, pid_buffer);
	status = ydb_lock_decr_s(&ddl_lock[0], 2, &ddl_lock[1]);
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1;

	if (table == WAIT_FOR_NO_BUILD) {
		/* No build to wait for, so take only the exclusive DDL lock. A timeout issues the generic error. */
		status = ydb_lock_incr_s(TIMEOUT_DDL_EXCLUSIVELOCK, &ddl_lock[0], 1, &ddl_lock[1]);
		YDB_ERROR_CHECK(status);
		return status == YDB_OK ? YDB_OK : 1;
	}
	ci_table.address = (char *)table;
	ci_table.length = strlen(table);
	ci_result.address = result;
	ci_result.length = LIVE_BUILD_DESCRIPTION_MAX;
	status = ydb_ci("_ydboctoDDLLock", &ci_result, &ci_table, (ydb_int_t)(TIMEOUT_DDL_EXCLUSIVELOCK / TIMEOUT_1_SEC));
	YDB_ERROR_CHECK(status);
	if (status != YDB_OK)
		return 1;
	if (ci_result.length == 0)
		return YDB_OK;
	issue_build_blocked_error(&ci_result);
	return 1;
}
