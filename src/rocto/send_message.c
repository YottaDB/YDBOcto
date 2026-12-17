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

/* The most bytes to send after one "poll()". If "poll()" says that the socket takes data, Linux has at least a third of its
 * send buffer free. So sending this few bytes does not block.
 */
#define HELD_CHUNK_LENGTH 1024

/* While "hold_messages()" is in effect, the messages that the client has yet to be sent, one after the other. The first
 * "held_sent" bytes of "held_messages" are sent already.
 */
static boolean_t holding_messages = FALSE;
static char	*held_messages = NULL;
static size_t	 held_sent = 0, held_length = 0, held_alloc = 0;

/* Send the held messages, in order
 *
 * If "may_block" is FALSE, stop once sending more could block.
 * Returns a "send_bytes()" status. If that is an error, discards the held messages, as the client cannot get them.
 */
static int send_held_bytes(boolean_t may_block) {
	struct pollfd poll_fd;
	size_t	      length;
	int32_t	      save_sending_message;
	int	      result = SOCK_OP_OK;

	/* An error of "send_bytes()" must only go to the log, not to the client. Else it would add to the held messages here. */
	save_sending_message = rocto_session.sending_message;
	rocto_session.sending_message = TRUE;
	while (held_sent < held_length) {
		length = held_length - held_sent;
		if (!may_block) {
			poll_fd.fd = rocto_session.connection_fd;
			poll_fd.events = POLLOUT;
			if (poll(&poll_fd, 1, 0) <= 0)
				break;
			if (length > HELD_CHUNK_LENGTH)
				length = HELD_CHUNK_LENGTH;
		}
		result = send_bytes(&rocto_session, held_messages + held_sent, length);
		if (result != SOCK_OP_OK) {
			held_sent = held_length;
			break;
		}
		held_sent += length;
	}
	if (held_sent == held_length)
		held_sent = held_length = 0;
	rocto_session.sending_message = save_sending_message;
	return result;
}

/* Do not let a client that is slow to read its messages block this process
 *
 * From now on, "send_message()" never blocks. If the client does not read its messages, they are kept in memory, until a
 * later "send_message()" can send them, or "send_held_messages()" does. A client that does read gets them at once.
 *
 * Call this before taking a DDL lock because otherwise sending can block with no timeout if the client reads slowly.
 * If this process held the lock during that time, DDL in other processes would time out, and so would their queries
 * if the lock is the exclusive one.
 * Errors and notices can be issued anywhere, so they could otherwise be sent under the lock.
 */
void hold_messages(void) { holding_messages = TRUE; }

/* Stop holding messages, and send those still held
 *
 * Ends what "hold_messages()" started. Sends the messages in order, and can block.
 * Does nothing if "hold_messages()" is not in effect.
 *
 * Call this once this process has released its DDL locks. This returns no status, as "octo_log()" ignores it for the
 * errors and notices that it sends. If the client disconnected, sending the next message reports that.
 */
void send_held_messages(void) {
	holding_messages = FALSE;
	send_held_bytes(TRUE);
	free(held_messages);
	held_messages = NULL;
	held_alloc = 0;
}

int send_message(RoctoSession *session, BaseMessage *message) {
	int32_t result;
	size_t	length;

	TRACE(INFO_ENTERING_FUNCTION, "send_message");
	TRACE(INFO_SEND_MESSAGE, message->type, ntohl(message->length));

	length = (size_t)ntohl(message->length) + 1; // +1 for message type indicator
	if (holding_messages) {
		if (held_length + length > held_alloc) {
			held_alloc = 2 * (held_length + length);
			held_messages = (char *)realloc(held_messages, held_alloc);
		}
		memcpy(held_messages + held_length, message, length);
		held_length += length;
		return send_held_bytes(FALSE);
	}
	result = send_bytes(session, (char *)message, length);
	// Only report an error if the client is still connected. If SOCK_OP_SHUTDOWN was returned,
	// then the disconnect will have already been reported locally by send_bytes().
	if (SOCK_OP_FAIL == result)
		ERROR(ERR_ROCTO_SEND_FAILED, message->type);
	return result;
}
