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

// Used to convert between network and host endian
#include <arpa/inet.h>

#include "rocto.h"
#include "message_formats.h"

/* Read the next message from the client into "*buffer"
 *
 * If the message does not fit, this replaces "*buffer" with a larger one, and updates "*buffer_size".
 * "max_length" is the highest length that the message may have. Without a limit, a client could make this process allocate a
 * lot of memory, even before it logs in.
 *
 * Returns the message, which is in "*buffer". Returns NULL after an error, with its status in "*rocto_err". The connection
 * must then end, as it is not known where the next message starts.
 */
BaseMessage *read_message(RoctoSession *session, char **buffer, int32_t *buffer_size, uint32_t max_length, int32_t *rocto_err) {
	BaseMessage *message;
	char	    *tmp;
	int32_t	     bytes_to_read, tmp_len;
	uint32_t     length;

	// Read BaseMessage fields (type, length)
	message = (void *)*buffer;
	*rocto_err = read_bytes(session, (char **)&message, buffer_size, sizeof(char) + sizeof(uint32_t));
	if (0 != *rocto_err)
		return NULL;

	/* The length comes from the client, so check it before using it. It includes the length field itself.
	 * As in PostgreSQL, the error only goes to the log, and the connection ends.
	 */
	length = ntohl(message->length);
	if ((sizeof(uint32_t) > length) || (max_length < length)) {
		LOG_LOCAL_ONLY(ERROR, ERR_ROCTO_INVALID_MESSAGE_LENGTH, "Message", length, (uint32_t)sizeof(uint32_t), max_length);
		*rocto_err = GENERIC_ERROR;
		return NULL;
	}

	// Ensure there is enough space to read the rest of the message by resizing the buffer if necessary
	bytes_to_read = length - sizeof(uint32_t);
	/* Include sizeof(char) for the type, since this is read in the above read_bytes call even though it doesn't count toward
	 * the message length.
	 */
	if (bytes_to_read > (*buffer_size - (int32_t)(sizeof(char) + sizeof(uint32_t)))) { // Cast to avoid signedness warning
		tmp_len = length + sizeof(char) + 1;					   // Message type char and null terminator
		tmp = malloc(tmp_len);
		if (NULL == tmp) {
			ERROR(ERR_SYSCALL, "malloc()", errno, strerror(errno));
			*rocto_err = GENERIC_ERROR;
			return NULL; // Not enough memory for the message. The caller still has the old buffer.
		}
		*buffer_size = tmp_len;
		memcpy(tmp, *buffer, sizeof(char) + sizeof(uint32_t)); // Copy portion of message read above
		free(*buffer);
		*buffer = tmp;
		message = (void *)*buffer;
	}
	/* Create temporary pointer and length variable to satisfy read_bytes interface
	 * This is necessary to allow the passing of a pointer into the middle of the BaseMessage struct rather than its beginning
	 */
	tmp_len = *buffer_size - (sizeof(char) + sizeof(uint32_t));
	tmp = (char *)(&message->data);
	assert(tmp_len >= bytes_to_read);
	// Read the rest of the message
	*rocto_err = read_bytes(session, &tmp, &tmp_len, bytes_to_read);
	if (0 != *rocto_err)
		return NULL;

	return message;
}
