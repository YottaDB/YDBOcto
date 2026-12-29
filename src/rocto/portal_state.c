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

#include <stdlib.h>
#include <string.h>

#include <libyottadb.h>

#include "octo.h"
#include "rocto.h"
#include "message_formats.h"

/* The state of a portal between its Execute messages is in these nodes, which only exist if they are needed:
 *	%ydboctosession(id,"bound",<portal>,"rows_sent")=<number of rows that the client already got>
 *	%ydboctosession(id,"bound",<portal>,"cursor")=<id of the cursor with all rows of the portal>
 *	%ydboctosession(id,"bound",<portal>,"complete")=1 if the client got all rows
 * See "handle_execute()".
 */

/* Point "portal_subs", which needs room for 5 buffers, to the node "node" of the portal "portal" */
static void set_portal_subs(RoctoSession *session, char *portal, char *node, ydb_buffer_t *portal_subs) {
	YDB_STRING_TO_BUFFER(config->global_names.session, &portal_subs[0]);
	YDB_STRING_TO_BUFFER(session->session_id->buf_addr, &portal_subs[1]);
	YDB_STRING_TO_BUFFER(OCTOLIT_BOUND, &portal_subs[2]);
	YDB_STRING_TO_BUFFER(portal, &portal_subs[3]);
	YDB_STRING_TO_BUFFER(node, &portal_subs[4]);
}

/* Get the number in a node of a portal
 *
 * Sets "value" to -1 if the node does not exist. Returns 0, or GENERIC_ERROR after issuing an error.
 */
int get_portal_value(RoctoSession *session, char *portal, char *node, int64_t *value) {
	ydb_buffer_t portal_subs[5], value_buffer;
	char	     value_str[INT64_TO_STRING_MAX];
	int	     status;

	set_portal_subs(session, portal, node, portal_subs);
	OCTO_SET_NULL_TERMINATED_BUFFER(value_buffer, value_str);
	/* M: $GET(%ydboctosession(id,"bound",<portal>,<node>),-1), read into the C variable "value" */
	status = ydb_get_s(&portal_subs[0], 4, &portal_subs[1], &value_buffer);
	if (YDB_ERR_LVUNDEF == status) {
		*value = -1;
		return 0;
	}
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status)
		return GENERIC_ERROR; // The error was issued in the above call
	value_buffer.buf_addr[value_buffer.len_used] = '\0';
	*value = strtol(value_buffer.buf_addr, NULL, 10); // "set_portal_value()" or "handle_parse()" stored a valid number
	return 0;
}

/* Store a number in a node of a portal
 *
 * Returns 0, or GENERIC_ERROR after issuing an error.
 */
int set_portal_value(RoctoSession *session, char *portal, char *node, int64_t value) {
	ydb_buffer_t portal_subs[5], value_buffer;
	char	     value_str[INT64_TO_STRING_MAX];
	int	     status;

	set_portal_subs(session, portal, node, portal_subs);
	value_buffer.buf_addr = value_str;
	value_buffer.len_alloc = sizeof(value_str);
	value_buffer.len_used = snprintf(value_str, sizeof(value_str), "%ld", value);
	/* M: SET %ydboctosession(id,"bound",<portal>,<node>)=value */
	status = ydb_set_s(&portal_subs[0], 4, &portal_subs[1], &value_buffer);
	YDB_ERROR_CHECK(status);
	return (YDB_OK == status) ? 0 : GENERIC_ERROR;
}

/* Delete the cursor of a portal, with its rows. Does nothing if the portal has none.
 *
 * If the portal is executed again, its query runs again.
 * Returns 0, or GENERIC_ERROR after issuing an error.
 */
int drop_portal_cursor(RoctoSession *session, char *portal) {
	ydb_buffer_t portal_subs[5], cursor_subs[2];
	char	     cursor_str[INT64_TO_STRING_MAX];
	int64_t	     cursor_id;
	int	     status;

	if (0 != get_portal_value(session, portal, OCTOLIT_CURSOR, &cursor_id))
		return GENERIC_ERROR; // The error was issued in the above call
	if (0 > cursor_id)
		return 0; // The portal has no cursor

	snprintf(cursor_str, sizeof(cursor_str), "%ld", cursor_id);
	YDB_STRING_TO_BUFFER(config->global_names.cursor, &cursor_subs[0]);
	YDB_STRING_TO_BUFFER(cursor_str, &cursor_subs[1]);
	/* M: KILL %ydboctocursor(cursor_id) */
	status = ydb_delete_s(&cursor_subs[0], 1, &cursor_subs[1], YDB_DEL_TREE);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status)
		return GENERIC_ERROR;

	set_portal_subs(session, portal, OCTOLIT_CURSOR, portal_subs);
	/* M: ZKILL %ydboctosession(id,"bound",<portal>,"cursor") */
	status = ydb_delete_s(&portal_subs[0], 4, &portal_subs[1], YDB_DEL_NODE);
	YDB_ERROR_CHECK(status);
	return (YDB_OK == status) ? 0 : GENERIC_ERROR;
}

/* Delete a portal, with its cursor. Does nothing if there is no such portal.
 *
 * Returns 0, or GENERIC_ERROR after issuing an error.
 */
int drop_portal(RoctoSession *session, char *portal) {
	ydb_buffer_t portal_subs[5];
	int	     status;

	if (0 != drop_portal_cursor(session, portal))
		return GENERIC_ERROR; // The error was issued in the above call

	set_portal_subs(session, portal, "", portal_subs);
	/* M: KILL %ydboctosession(id,"bound",<portal>) */
	status = ydb_delete_s(&portal_subs[0], 3, &portal_subs[1], YDB_DEL_TREE);
	YDB_ERROR_CHECK(status);
	return (YDB_OK == status) ? 0 : GENERIC_ERROR;
}

/* Delete all portals, with their cursors, at the end of a transaction
 *
 * PostgreSQL does so too. A client need not close its portals, so their rows would else use memory until it disconnects.
 * And if a client could execute a portal after that, it would get rows of different states of the database.
 * Returns 0, or GENERIC_ERROR after issuing an error.
 */
int drop_all_portals(RoctoSession *session) {
	ydb_buffer_t portal_subs[5], next_portal;
	int	     status, result = 0;

	set_portal_subs(session, "", OCTOLIT_CURSOR, portal_subs);
	OCTO_MALLOC_NULL_TERMINATED_BUFFER(&next_portal, OCTO_INIT_BUFFER_LEN);
	/* The unnamed portal has the empty string as its name, which the loop below cannot return */
	result = drop_portal_cursor(session, "");
	/* M: SET portal=""
	 *    FOR  SET portal=$ORDER(%ydboctosession(id,"bound",portal)) QUIT:portal=""  DO dropPortalCursor(portal)
	 */
	while (0 == result) {
		status = ydb_subscript_next_s(&portal_subs[0], 3, &portal_subs[1], &next_portal);
		if (YDB_ERR_INVSTRLEN == status) {
			/* "portal_subs[3]" may point to the buffer that is replaced here, so free that only after the call */
			ydb_buffer_t larger;

			OCTO_MALLOC_NULL_TERMINATED_BUFFER(&larger, next_portal.len_used);
			status = ydb_subscript_next_s(&portal_subs[0], 3, &portal_subs[1], &larger);
			YDB_FREE_BUFFER(&next_portal);
			next_portal = larger;
		}
		if (YDB_ERR_NODEEND == status)
			break; // That was the last portal
		YDB_ERROR_CHECK(status);
		if (YDB_OK != status) {
			result = GENERIC_ERROR;
			break;
		}
		next_portal.buf_addr[next_portal.len_used] = '\0';
		portal_subs[3] = next_portal;
		result = drop_portal_cursor(session, next_portal.buf_addr);
	}
	YDB_FREE_BUFFER(&next_portal);
	if (0 != result)
		return result; // The error was issued above

	/* M: KILL %ydboctosession(id,"bound") */
	status = ydb_delete_s(&portal_subs[0], 2, &portal_subs[1], YDB_DEL_TREE);
	YDB_ERROR_CHECK(status);
	return (YDB_OK == status) ? 0 : GENERIC_ERROR;
}
