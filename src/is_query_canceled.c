/****************************************************************
 *								*
 * Copyright (c) 2019-2026 YottaDB LLC and/or its subsidiaries.	*
 * All rights reserved.						*
 *								*
 *	This source code contains the intellectual property	*
 *	of its copyright holder(s), and is made available	*
 *	under a license.  If you do not know the terms of	*
 *	the license, please stop and do not read further.	*
 *								*
 ****************************************************************/

#include <assert.h>

#include <libyottadb.h>

#include "octo.h"

boolean_t is_query_canceled(callback_fnptr_t callback) {
	ydb_buffer_t ydboctoCancel;
	unsigned int cancel_result = 0;
	int	     status = 0;

	// Check if execution was interrupted by a CancelRequest (rocto) or a Ctrl-C (octo) by checking local variable
	YDB_LITERAL_TO_BUFFER(OCTOLIT_YDBOCTOCANCEL, &ydboctoCancel);
	status = ydb_data_s(&ydboctoCancel, 0, NULL, &cancel_result);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		/* Out of design situation */
		assert(FALSE);
		FATAL(ERR_UNKNOWN_KEYWORD_STATE, "");
		return TRUE;
	}
	/* Only %ydboctoCancel with a value = cancel. Subscripts to aid cleanup may be left by a build fail that wasn't canceled */
	if (cancel_result & 1) {
		if (config->is_rocto) {
			// Omit results after handling CancelRequest
			/* Note: All parameters to "*callback()" (which is basically the "handle_query_response()" function
			 * that is hidden inside a function pointer due to static linking issues in the "octo" executable
			 * against a function defined in "librocto.so") except for the 1st are unused so pass dummy values.
			 */
			status = (*callback)(NULL, 0, NULL, NULL, FALSE);
			if (0 != status) {
				// This should never happen
				assert(FALSE);
				FATAL(ERR_UNKNOWN_KEYWORD_STATE, "");
				return TRUE;
			}
		} else {
			/* A Ctrl-C at the "OCTO>" prompt canceled the query ("callback" is "print_temporary_table()",
			 * which has no case for a canceled query).
			 */
			REPORT_QUERY_CTRLC_CANCELED;
		}
		/* Now that the CancelRequest has been handled, delete related local variable so next
		 * query can proceed fine without being treated as a canceled query.
		 */
		status = ydb_delete_s(&ydboctoCancel, 0, NULL, YDB_DEL_TREE);
		assert(YDB_OK == status);
		YDB_ERROR_CHECK(status);
		return TRUE;
	}
	return FALSE;
}

/* Make the next M code ignore a cancel (a rocto CancelRequest or a Ctrl-C), or stop ignoring it
 *
 * Sets or kills "%ydboctoIgnoreCancel", which "zintr^%ydboctoZinterrupt" tests on a SIGUSR2. For M code that must run to its
 * end once it starts, e.g. the undo of a canceled CREATE INDEX: a cancel would unwind it through "run^%ydboctoCleanup" midway.
 * Set from C, before the call-in, as a cancel that came before then is still pending, and runs at the first line of M code.
 * Errors are issued.
 */
void ignore_query_cancel(boolean_t ignore) {
	ydb_buffer_t ignore_cancel;
	int	     status;

	YDB_LITERAL_TO_BUFFER(OCTOLIT_YDBOCTOIGNORECANCEL, &ignore_cancel);
	if (ignore) {
		/* M: SET %ydboctoIgnoreCancel=1 */
		status = ydb_set_s(&ignore_cancel, 0, NULL, NULL);
	} else {
		/* M: KILL %ydboctoIgnoreCancel */
		status = ydb_delete_s(&ignore_cancel, 0, NULL, YDB_DEL_TREE);
	}
	YDB_ERROR_CHECK(status);
}
