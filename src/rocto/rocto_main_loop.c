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

#include <stdarg.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>
#include <errno.h>
#include <sys/types.h>
#include <unistd.h>

// Used to convert between network and host endian
#include <arpa/inet.h>

#include "rocto.h"
#include "message_formats.h"

int rocto_main_loop(RoctoSession *session) {
	BaseMessage   *message = NULL;
	Bind	      *bind;
	Close	      *close_request;
	Describe      *describe;
	Execute	      *execute;
	Parse	      *parse;
	Query	      *query;
	ReadyForQuery *ready_for_query;
	char	      *buffer;
	int32_t	       result;
	int32_t	       buffer_size = OCTO_INIT_BUFFER_LEN; // Null terminator
	ydb_long_t     cursorId = -1;			   // Initialize cursorId to -1 to signal there is no cursor in reuse
	boolean_t      extended_query_error = FALSE;
	boolean_t      terminated = FALSE;
	/* TRUE if the next message starts a new request (a Query, or the first message of an extended query exchange). The loop
	 * below then first sends a ReadyForQuery.
	 *
	 * "cancel_signal_handler()" in "rocto.c" sets "ctrlc_pressed" whenever a CancelRequest arrives, and nothing else
	 * clears it. So it must be cleared before each request, or a CancelRequest that arrived after the previous query was
	 * done, or while this server waited for the next request, would cancel the next query. It cannot be cleared at every
	 * message, because an extended query exchange spans several messages (Parse, Bind, Execute, ..., Sync), and a
	 * CancelRequest that arrives while, say, the Parse message is handled must still cancel the query run by the later
	 * Execute message. This variable lets the loop below clear "ctrlc_pressed" only at the first message of a request.
	 */
	boolean_t request_done = TRUE;

	TRACE(INFO_ENTERING_FUNCTION, "rocto_main_loop");
	buffer = (char *)malloc(sizeof(char) * buffer_size);
	/* Only now, as the login may switch to TLS. What the client sent before that must not be taken for a later message. */
	session->buffer_input = TRUE;
	while (!terminated) {
		if (request_done) {
			/* The client counts these messages to know which of its requests are done. So send exactly one after each
			 * request, even if the next request has already arrived (YDBOcto#1227), and one before the first.
			 */
			ready_for_query = make_ready_for_query(in_sql_transaction ? PSQL_TransactionStatus_TRANSACTION
										  : PSQL_TransactionStatus_IDLE);
			result = send_message(session, (BaseMessage *)(&ready_for_query->type));
			free(ready_for_query);
			if (SOCK_OP_OK == result) {
				result = send_buffered_messages(session); // All replies to the request, as the client now waits
			}
		} else {
			/* The request is not done, so keep the replies, unless there is an error. The client gets the others
			 * after its next Sync or Flush.
			 */
			result = send_buffered_errors(session);
		}
		if ((SOCK_OP_SHUTDOWN == result) || (GENERIC_ERROR == result)) {
			break;
		} // Ignore SOCK_OP_FAIL (transient network failures)
		int32_t rocto_err = 0;
		// Note that read_message will automatically resize the buffer as needed and update buffer_size accordingly
		message = read_message(session, &buffer, &buffer_size, &rocto_err);
		if (NULL == message) {
			break;
		}
		TRACE(INFO_READ_MESSAGE, message->type, ntohl(message->length));
		if (request_done) {
			/* This message starts a new request. Discard a CancelRequest that arrived before it (see
			 * "cancel_signal_handler()" in "rocto.c"), while this server was done with the previous request, so it
			 * does not cancel this one. PostgreSQL ignores such a CancelRequest too.
			 */
			ctrlc_pressed = FALSE;
			request_done = FALSE;
		}
		// Discard any messages received after an error in an extended query exchange until hitting a Sync message
		if (extended_query_error && (PSQL_Sync != message->type))
			continue;
		switch (message->type) {
		case PSQL_Query:
			request_done = TRUE; // Even if the message is malformed, the client waits for a ReadyForQuery
			query = read_query(message);
			if (NULL == query)
				break;
			session->query_text = query->query;
			result = handle_query(query, session);
			session->query_text = NULL;
			free(query);
			if (SOCK_OP_SHUTDOWN == result) {
				terminated = TRUE;
				break;
			} // Ignore SOCK_OP_FAIL (transient network failures)
			break;
		// Begin Extended Query message types
		case PSQL_Parse:
			parse = read_parse(message);
			if (NULL == parse) {
				extended_query_error = TRUE;
				break;
			}
			session->query_text = parse->query;
			result = handle_parse(parse, session);
			session->query_text = NULL;
			if (NULL != parse->parm_data_types) {
				free(parse->parm_data_types);
			}
			free(parse);
			if (GENERIC_ERROR == result) {
				extended_query_error = TRUE;
				break;
			} else if (SOCK_OP_SHUTDOWN == result) {
				terminated = TRUE;
				break;
			} // Ignore SOCK_OP_FAIL (transient network failures)
			break;
		case PSQL_Bind:
			bind = read_bind(message);
			if (NULL == bind) {
				extended_query_error = TRUE;
				break;
			}
			result = handle_bind(bind, session);
			free(bind->parms);
			free(bind);
			if (GENERIC_ERROR == result) {
				extended_query_error = TRUE;
				break;
			} else if (SOCK_OP_SHUTDOWN == result) {
				terminated = TRUE;
				break;
			} // Ignore SOCK_OP_FAIL (transient network failures)
			break;
		case PSQL_Describe:
			describe = read_describe(message);
			if (NULL == describe) {
				extended_query_error = TRUE;
				break;
			}
			result = handle_describe(describe, session);
			free(describe);
			if (GENERIC_ERROR == result) {
				extended_query_error = TRUE;
				break;
			} else if (SOCK_OP_SHUTDOWN == result) {
				terminated = TRUE;
				break;
			} // Ignore SOCK_OP_FAIL (transient network failures)
			break;
		case PSQL_Execute:
			execute = read_execute(message);
			if (NULL == execute) {
				extended_query_error = TRUE;
				break;
			}
			// Pass cursorId as a pointer so we can reuse the same cursor for
			// subsequent Execute requests in the PortalSuspended case, when
			// result rows remain to be sent.
			result = handle_execute(execute, session, &cursorId);
			free(execute);
			if (GENERIC_ERROR == result) {
				extended_query_error = TRUE;
				break;
			} else if (SOCK_OP_SHUTDOWN == result) {
				terminated = TRUE;
				break;
			} // Ignore SOCK_OP_FAIL (transient network failures)
			break;
		case PSQL_Close:
			close_request = read_close(message);
			if (NULL == close_request) {
				extended_query_error = TRUE;
				break;
			}
			result = handle_close(close_request, session);
			free(close_request);
			if (GENERIC_ERROR == result) {
				extended_query_error = TRUE;
				break;
			} else if (SOCK_OP_SHUTDOWN == result) {
				terminated = TRUE;
				break;
			} // Ignore SOCK_OP_FAIL (transient network failures)
			break;
		case PSQL_Sync:
			// After a Sync we can send ReadyForQuery again, as the extended query exchange is complete
			// No read is necessary, as Sync messages only contain a type field, which has already been read
			// The cursor should also be reset now, as Sync concludes an Extended Query sequence.
			// Any unsent rows on the cursor are thus discarded.
			cursorId = -1;
			extended_query_error = FALSE;
			request_done = TRUE;
			break;
		// End Extended Query message types
		case PSQL_Flush:
			// The client wants the replies so far, without ending its extended query exchange (YDBOcto#375).
			// No read is necessary, as Flush messages only contain a type field, which has already been read.
			result = send_buffered_messages(session);
			if (SOCK_OP_SHUTDOWN == result) {
				terminated = TRUE;
			} // Ignore SOCK_OP_FAIL (transient network failures)
			break;
		case PSQL_FunctionCall:
			// Rocto does not support this request. But the client still waits for the ReadyForQuery that ends it.
			ERROR(ERR_FEATURE_NOT_IMPLEMENTED, "FunctionCall message");
			request_done = TRUE;
			break;
		case PSQL_Terminate:
			LOG_LOCAL_ONLY(INFO, INFO_ROCTO_CLEAN_DISCONNECT, "");
			terminated = TRUE;
			break;
		case PSQL_CopyData:
		case PSQL_CopyDone:
		case PSQL_CopyFail:
			// Ignore these, as the protocol requires if there is no COPY. Rocto does not support COPY.
			break;
		default:
			// The next message may start at a wrong place. So end the connection, as PostgreSQL does.
			ERROR(ERR_UNKNOWN_MESSAGE_TYPE, message->type);
			terminated = TRUE;
			break;
		};
	}
	// Gracefully terminate the connection, after sending what is left, e.g. an error of "read_message()"
	send_buffered_messages(session);
	if (session->ssl_active) {
#if YDB_TLS_AVAILABLE
		gtm_tls_session_close(&session->tls_socket);
#else
		assert(FALSE);
#endif
	} else {
		shutdown(session->connection_fd, SHUT_RDWR);
		close(session->connection_fd);
	}
	// Disable sending of messages while we shutdown
	rocto_session.sending_message = TRUE;
	cleanup_tables();
	free(buffer);
	return 0;
}
