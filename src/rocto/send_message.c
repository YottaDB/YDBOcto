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
#include <errno.h>
#include <assert.h>
#include <poll.h>

#include <openssl/ssl.h>
#include <openssl/err.h>

// Used to convert between network and host endian
#include <arpa/inet.h>

#include "rocto.h"
#include "message_formats.h"

/* Send the buffered messages once they reach this size, as PostgreSQL does (PQ_SEND_BUFFER_SIZE) */
#define SEND_BUFFER_LENGTH 8192

/* The most bytes to send after one "poll()" while sending must not block. If "poll()" says that the socket takes data,
 * Linux has at least a third of its send buffer free. So sending this few bytes does not block.
 */
#define HELD_CHUNK_LENGTH 1024

/* The messages that the client has yet to be sent, one after the other. The first "sent_length" bytes are sent already. */
static char  *send_buffer = NULL;
static size_t sent_length = 0, buffered_length = 0, buffer_alloc = 0;

static boolean_t holding_messages = FALSE; // TRUE while "hold_messages()" is in effect
static boolean_t error_is_buffered = FALSE;
static boolean_t last_can_get_position = FALSE; // TRUE if the last buffered message is an ErrorResponse without a position
static size_t	 last_message_start = 0;	// Where the last buffered message starts in "send_buffer"

/* Send "length" bytes to the client
 *
 * Can block, unless the caller has checked that the socket takes that many bytes.
 *
 * If sending fails, this ends the connection. A part of the messages may be sent already, and the caller discards the rest,
 * so the client could no longer tell where the next message starts, or would wait forever for a lost ReadyForQuery.
 *
 * Returns SOCK_OP_OK, or SOCK_OP_SHUTDOWN if the connection has ended.
 */
static int send_now(RoctoSession *session, char *messages, size_t length) {
	int32_t save_sending_message;
	int	result;

	/* If sending fails, the client cannot get the error either, so it must only go to the log */
	save_sending_message = rocto_session.sending_message;
	rocto_session.sending_message = TRUE;
	result = send_bytes(session, messages, length);
	// If SOCK_OP_SHUTDOWN was returned, then the disconnect will have already been reported by send_bytes()
	if (SOCK_OP_FAIL == result) {
		ERROR(ERR_ROCTO_SEND_FAILED, messages[0]);
		/* Some callers ignore the status, e.g. "octo_log()". This makes sure that nothing more is sent after them. */
		shutdown(session->connection_fd, SHUT_RDWR);
		result = SOCK_OP_SHUTDOWN;
	}
	rocto_session.sending_message = save_sending_message;
	return result;
}

/* Forget the buffered messages, because they are sent, or cannot be sent
 *
 * If the buffer had to grow, give its memory back. Else each connection would keep that until it ends.
 */
static void empty_buffer(void) {
	if (buffer_alloc > SEND_BUFFER_LENGTH) {
		free(send_buffer);
		send_buffer = NULL;
		buffer_alloc = 0;
	}
	sent_length = buffered_length = 0;
	error_is_buffered = FALSE;
	last_can_get_position = FALSE;
}

/* Send as much of the buffered messages as the client takes now, without blocking
 *
 * The rest stays in the buffer. Returns a "send_now()" status. If that is an error, discards the messages.
 */
static int send_without_blocking(RoctoSession *session) {
	struct pollfd poll_fd;
	size_t	      length;
	int	      result;

	poll_fd.fd = session->connection_fd;
	poll_fd.events = POLLOUT;
	while (sent_length < buffered_length) {
		if (poll(&poll_fd, 1, 0) <= 0)
			return SOCK_OP_OK; // The client reads slowly. A later call sends the rest.

		length = buffered_length - sent_length;
		if (length > HELD_CHUNK_LENGTH)
			length = HELD_CHUNK_LENGTH;
		result = send_now(session, send_buffer + sent_length, length);
		if (SOCK_OP_OK != result) {
			empty_buffer();
			return result; // The client cannot get the rest either
		}
		sent_length += length;
	}
	empty_buffer();
	return SOCK_OP_OK;
}

/* Send all buffered messages to the client, in order
 *
 * This can block, if the client reads slowly. So it does nothing while "hold_messages()" is in effect.
 *
 * Call this when the client may wait for the messages before it sends more: after a ReadyForQuery, for a Flush message,
 * and at some points of the login. Also call it before closing the connection.
 *
 * Returns a "send_now()" status. If that is an error, discards the messages, as the client cannot get them.
 */
int send_buffered_messages(RoctoSession *session) {
	int result;

	if (holding_messages || (0 == buffered_length))
		return SOCK_OP_OK; // Sending must not block now, or there is nothing to send

	result = send_now(session, send_buffer + sent_length, buffered_length - sent_length);
	empty_buffer();
	return result;
}

/* Send all buffered messages if one of them is an ErrorResponse
 *
 * A client that sends an extended query without a Sync or Flush so far, then sees at once that it failed.
 *
 * Returns a "send_now()" status.
 */
int send_buffered_errors(RoctoSession *session) { return error_is_buffered ? send_buffered_messages(session) : SOCK_OP_OK; }

/* Do not let a client that is slow to read its messages block this process
 *
 * From now on, "send_message()" never blocks, and "send_buffered_messages()" does nothing, until "stop_holding_messages()"
 * is called. The buffer grows as needed. A client that does read still gets notices at once.
 *
 * Call this before taking a DDL lock because otherwise sending can block with no timeout if the client reads slowly.
 * If this process held the lock during that time, DDL in other processes would time out, and so would their queries
 * if the lock is the exclusive one.
 * Errors and notices can be issued anywhere, so they could otherwise be sent under the lock.
 */
void hold_messages(void) { holding_messages = TRUE; }

/* Let messages be sent again, after "hold_messages()"
 *
 * This sends nothing itself. The messages stay in the buffer, so that they are sent together with later ones.
 * Does nothing if "hold_messages()" is not in effect.
 *
 * Call this once this process has released its DDL locks.
 */
void stop_holding_messages(void) { holding_messages = FALSE; }

/* Make the buffer large enough for "length" more bytes */
static void reserve_buffer(size_t length) {
	size_t needed;

	needed = buffered_length + length;
	if (needed <= buffer_alloc)
		return; // Already large enough

	/* Only messages that are held, or a large error, can need more than SEND_BUFFER_LENGTH */
	buffer_alloc = (needed > SEND_BUFFER_LENGTH) ? 2 * needed : SEND_BUFFER_LENGTH;
	send_buffer = (char *)realloc(send_buffer, buffer_alloc);
}

/* Add the position of the error in the query to the last ErrorResponse, if that is still in the buffer
 *
 * "position" starts at 1. The error is only known to have a position after it was issued (see "yyerror()"). If several
 * positions are given for one error, the first one counts.
 */
void add_position_to_last_error(size_t position) {
	char	 field[INT64_TO_STRING_MAX + 1]; // +1 for the type of the field
	size_t	 field_length;
	uint32_t message_length;

	if (!last_can_get_position)
		return; // The error is sent already, or has a position

	field_length = snprintf(field, sizeof(field), "%c%zu", PSQL_Error_Position, position) + 1; // +1 for null terminator
	assert(field_length <= sizeof(field));
	reserve_buffer(field_length);

	/* The last byte of an ErrorResponse is a null that ends its fields. Put the new field before that. */
	memcpy(send_buffer + buffered_length - 1, field, field_length);
	buffered_length += field_length;
	send_buffer[buffered_length - 1] = '\0';

	/* The length field follows the message type */
	memcpy(&message_length, send_buffer + last_message_start + 1, sizeof(message_length));
	message_length = htonl(ntohl(message_length) + field_length);
	memcpy(send_buffer + last_message_start + 1, &message_length, sizeof(message_length));
	last_can_get_position = FALSE;
}

/* Add a message to those that the client is to be sent
 *
 * The message is copied to a buffer, so that many messages need only one network packet. If the buffer is full, this first
 * sends it, which can block. Call "send_buffered_messages()" once the client needs the messages.
 *
 * A notice is sent at once, with the messages before it, as PostgreSQL does. It can tell the user about a query that still
 * runs for a long time, e.g. that it builds a cross reference.
 *
 * An error always stays in the buffer, however large it is, so that "add_position_to_last_error()" can still add to it.
 *
 * Returns a "send_now()" status. SOCK_OP_OK does not mean that the message was sent, as it may only be in the buffer.
 */
int send_message(RoctoSession *session, BaseMessage *message) {
	int32_t result;
	size_t	length;

	TRACE(INFO_ENTERING_FUNCTION, "send_message");
	TRACE(INFO_SEND_MESSAGE, message->type, ntohl(message->length));

	length = (size_t)ntohl(message->length) + 1; // +1 for message type indicator
	if (!holding_messages && (buffered_length + length > SEND_BUFFER_LENGTH)) {
		result = send_buffered_messages(session);
		if (SOCK_OP_OK != result)
			return result; // The earlier messages could not be sent, so this one cannot be either
		if ((length > SEND_BUFFER_LENGTH) && (PSQL_ErrorResponse != message->type))
			return send_now(session, (char *)message, length); // Does not fit in the buffer, so do not copy it
	}

	reserve_buffer(length);
	memcpy(send_buffer + buffered_length, message, length);
	last_message_start = buffered_length;
	buffered_length += length;
	last_can_get_position = (PSQL_ErrorResponse == message->type);
	if (last_can_get_position)
		error_is_buffered = TRUE;
	if (PSQL_NoticeResponse == message->type)
		return holding_messages ? send_without_blocking(session) : send_buffered_messages(session);
	return SOCK_OP_OK;
}
