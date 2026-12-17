/****************************************************************
 *								*
 * Copyright (c) 2020-2026 YottaDB LLC and/or its subsidiaries.	*
 * All rights reserved.						*
 *								*
 *	This source code contains the intellectual property	*
 *	of its copyright holder(s), and is made available	*
 *	under a license.  If you do not know the terms of	*
 *	the license, please stop and do not read further.	*
 *								*
 ****************************************************************/

#include <stdlib.h>
#include <assert.h>

#include "octo.h"

#define CLEANUP_AND_RETURN(STATUS, RELEASE_DDL_LOCK, OCTO_GLOBAL, LOCKSUB)      \
	{                                                                       \
		if (RELEASE_DDL_LOCK) {                                         \
			int lclStatus;                                          \
                                                                                \
			lclStatus = ydb_lock_decr_s(&OCTO_GLOBAL, 1, &LOCKSUB); \
			YDB_ERROR_CHECK(lclStatus);                             \
		}                                                               \
		return STATUS;                                                  \
	}

#define CLEANUP_AND_RETURN_IF_NOT_YDB_OK(STATUS, RELEASE_DDL_LOCK, OCTO_GLOBAL, LOCKSUB)    \
	{                                                                                   \
		if (YDB_OK != STATUS) {                                                     \
			YDB_ERROR_CHECK(STATUS);                                            \
			CLEANUP_AND_RETURN(STATUS, RELEASE_DDL_LOCK, OCTO_GLOBAL, LOCKSUB); \
		}                                                                           \
	}

/* Checks if the plan definitions need to be auto upgraded. If so, discard them as these are easily regenerated when needed.
 * If it did this upgrade (i.e. discard), it also sets ^%ydboctoocto("indexxformcheck"). Once the table definitions
 * are upgraded too, "check_index_definitions()" then checks every expression index routine for staleness.
 * Returns YDB_OK on success and a non-zero (YDB_ERR_* status code or 1) on errors.
 * Note: This code is similar to "src/auto_upgrade_binary_definition_if_needed.c".
 */
int auto_upgrade_plan_definition_if_needed(void) {
	ydb_buffer_t octo_global, subs, fmt, check_subs, one_buff;
	char	     fmt_buff[INT32_TO_STRING_MAX];
	int	     plan_definition_fmt, status;
	boolean_t    auto_upgrade_needed, release_ddl_lock;
	ydb_buffer_t locksub;

	/* Check if plan definitions need to be auto upgraded (aka discarded). They need to be if
	 * ^%ydboctoocto(OCTOLIT_PLANFMT) is different from FMT_PLAN_DEFINITION.
	 */
	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_STRING_TO_BUFFER(OCTOLIT_PLANFMT, &subs);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_DDL, &locksub);
	fmt.buf_addr = &fmt_buff[0];
	fmt.len_alloc = sizeof(fmt_buff);
	for (release_ddl_lock = FALSE;; release_ddl_lock = TRUE) {
		status = ydb_get_s(&octo_global, 1, &subs, &fmt);
		switch (status) {
		case YDB_ERR_GVUNDEF:
			auto_upgrade_needed = TRUE;
			break;
		case YDB_OK:
			assert(fmt.len_used < sizeof(fmt_buff));
			fmt.buf_addr[fmt.len_used] = '\0';
			plan_definition_fmt = atoi(fmt.buf_addr);
			auto_upgrade_needed = (FMT_PLAN_DEFINITION != plan_definition_fmt);
			break;
		default:
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, release_ddl_lock, octo_global, locksub);
			break;
		}
		if (!auto_upgrade_needed) {
			/* No auto upgrade needed. Return after releasing ddl exclusive lock (if applicable). */
			CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, release_ddl_lock, octo_global, locksub);
			return YDB_OK;
		}
		if (!release_ddl_lock) {
			/* Get exclusive lock (same as the one used in "run_query.c" to modify DDL).
			 * Every query depends on this upgrade, so it cannot skip a table being built: wait for every build.
			 */
			status = take_exclusive_ddl_lock(WAIT_FOR_ALL_BUILDS);
			if (status != YDB_OK)
				CLEANUP_AND_RETURN(status, release_ddl_lock, octo_global, locksub); /* Error already issued */
			/* Now that we have the exclusive lock, check again if the plan table definition is still different
			 * (could have been concurrently fixed). Hence we go one more iteration in this for loop.
			 */
		} else {
			break;
		}
	}
	/* Call an M routine to discard the plans of all tables and views in Octo.
	 * It keeps every index, automatic or made by CREATE INDEX, with its cross references, their triggers and its
	 * expression index routines: an Octo upgrade does not drop an index, whoever made it.
	 * DISCARD ALL (run_query.c) calls the same M routine, but only after it dropped every index.
	 */
	status = ydb_ci("_ydboctoDiscardAllPlans");
	CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, release_ddl_lock, octo_global, locksub);

	/* The call above kept the expression index routines, which this Octo may generate differently. Request a staleness
	 * check before marking the upgrade done below. Then a process that dies before the check still leaves it pending.
	 */
	YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEXXFORMCHECK, &check_subs);
	YDB_LITERAL_TO_BUFFER("1", &one_buff);
	status = ydb_set_s(&octo_global, 1, &check_subs, &one_buff);
	CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, release_ddl_lock, octo_global, locksub);

	/* Now that auto upgrade is complete, indicate that (so other processes do not attempt the auto upgrade)
	 * by setting ^%ydboctoocto(OCTOLIT_PLANFMT) to FMT_PLAN_DEFINITION.
	 */
	fmt.len_used = snprintf(fmt.buf_addr, fmt.len_alloc, "%d", FMT_PLAN_DEFINITION);
	status = ydb_set_s(&octo_global, 1, &subs, &fmt);
	CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, release_ddl_lock, octo_global, locksub);

	/* Now that auto upgrade is complete, release exclusive lock */
	status = ydb_lock_decr_s(&octo_global, 1, &locksub);
	release_ddl_lock = FALSE; /* needed so the below macro invocation does not try to release the lock again */
	CLEANUP_AND_RETURN_IF_NOT_YDB_OK(status, release_ddl_lock, octo_global, locksub);

	return YDB_OK;
}
