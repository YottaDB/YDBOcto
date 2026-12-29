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
#include <stdlib.h>

#include <libyottadb.h>

#include "octo.h"
#include "rocto.h"
#include "message_formats.h"

/* Forget a prepared statement or a portal, and tell the client so with a CloseComplete message
 *
 * As in PostgreSQL, it is no error if the statement or portal does not exist. A portal stays valid after its prepared
 * statement is closed, as "handle_bind()" copied all it needs.
 *
 * Returns GENERIC_ERROR, or a "send_message()" status.
 */
int handle_close(Close *close_request, RoctoSession *session) {
	CloseComplete *response;
	ydb_buffer_t   close_subs[4];
	int	       status, result;

	if ('P' == close_request->item) {
		/* M: KILL %ydboctocursor(%ydboctosession(id,"bound",<portal>,"cursor")),%ydboctosession(id,"bound",<portal>) */
		if (0 != drop_portal(session, close_request->data))
			return GENERIC_ERROR; // The error was issued in the above call
	} else {
		assert('S' == close_request->item); // "read_close()" has checked this
		YDB_STRING_TO_BUFFER(config->global_names.session, &close_subs[0]);
		YDB_STRING_TO_BUFFER(session->session_id->buf_addr, &close_subs[1]);
		YDB_STRING_TO_BUFFER(OCTOLIT_PREPARED, &close_subs[2]);
		YDB_STRING_TO_BUFFER(close_request->data, &close_subs[3]);
		/* M: KILL %ydboctosession(id,"prepared",<statement>) */
		status = ydb_delete_s(&close_subs[0], 3, &close_subs[1], YDB_DEL_TREE); // Does nothing if it does not exist
		YDB_ERROR_CHECK(status);
		if (YDB_OK != status)
			return GENERIC_ERROR; // The error was issued in the above call
	}

	response = make_close_complete();
	result = send_message(session, (BaseMessage *)(&response->type));
	free(response);
	return result;
}
