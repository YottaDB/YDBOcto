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

#include <stdio.h>
#include <unistd.h>
#include <stdio.h>
#include <sys/socket.h>
#include <stdlib.h>
#include <netinet/in.h>
#include <string.h>
#include <errno.h>
#include <assert.h>

// Used to convert between network and host endian
#include <arpa/inet.h>

#include "rocto.h"
#include "message_formats.h"

/* As in PostgreSQL (PQ_RECV_BUFFER_SIZE) */
#define INPUT_BUFFER_LENGTH 8192

/* What was received from the client, but not yet read: the bytes from "input_start" up to "input_end" */
static char    input_buffer[INPUT_BUFFER_LENGTH];
static int32_t input_start = 0, input_end = 0;

/* Receive at least 1 and at most "length" bytes from the client into "target"
 *
 * Waits until some bytes arrive, but not until all "length" bytes do. Stores their number in "received".
 * Returns SOCK_OP_OK, SOCK_OP_SHUTDOWN if the client disconnected, or SOCK_OP_FAIL for another error (already issued).
 */
static int receive(RoctoSession *session, char *target, int32_t length, int32_t *received) {
	int32_t result;

	// YDB_TLS_AVAILABLE and ssl_active must both have the same boolean value. If not, an error will be issued at build time.
	if (session->ssl_active) {
#if YDB_TLS_AVAILABLE
		int32_t	    tls_errno;
		const char *err_str;

		do {
			result = gtm_tls_recv(session->tls_socket, target, length);
			if ((0 == result) || (GTMTLS_WANT_READ == result))
				continue; // Nothing arrived yet
			if (0 > result) {
				tls_errno = gtm_tls_errno();
				err_str = GTM_TLS_GET_ERROR(session->tls_socket);
				if (EINTR == tls_errno) {
					ydb_eintr_handler(); /* Needed to invoke YDB signal handler (for signal that caused
							      * EINTR) in a deferred but timely fashion.
							      */
				} else if ((ECONNRESET == tls_errno) || (EPIPE == tls_errno)) {
					errno = tls_errno;
					// Do not try to send an error to a non-existent client
					LOG_LOCAL_ONLY(ERROR, ERR_ROCTO_UNEXPECTED_CLIENT_DISCONNECT, "");
					return SOCK_OP_SHUTDOWN;
				} else {
					ERROR(ERR_ROCTO_TLS_READ_FAILED, err_str);
					return SOCK_OP_FAIL;
				}
			}
		} while (0 >= result);
		*received = result;
#endif
		return SOCK_OP_OK;
	}

	do {
		result = recv(session->connection_fd, target, length, 0);
		if (0 > result) {
			if ((ECONNRESET == errno) || (EPIPE == errno)) {
				LOG_LOCAL_ONLY(ERROR, ERR_ROCTO_UNEXPECTED_CLIENT_DISCONNECT, "");
				return SOCK_OP_SHUTDOWN;
			} else if (EINTR == errno) {
				ydb_eintr_handler(); /* Needed to invoke YDB signal handler (for signal that caused
						      * EINTR) in a deferred but timely fashion.
						      */
			} else {
				ERROR(ERR_SYSCALL, "read", errno, strerror(errno));
				return SOCK_OP_FAIL;
			}
		} else if (0 == result) {
			// This means the socket was cleanly closed. Do not try to send a notification to a
			// non-existent client, as that would just trigger another failed send attempt.
			LOG_LOCAL_ONLY(INFO, INFO_ROCTO_CLEAN_DISCONNECT, "");
			return SOCK_OP_SHUTDOWN;
		}
	} while (0 > result);
	*received = result;
	return SOCK_OP_OK;
}

/* Read exactly "bytes_to_read" bytes from the client into "*buffer"
 *
 * If "session->buffer_input" is TRUE, this receives as much as the client has sent, up to INPUT_BUFFER_LENGTH bytes, and
 * keeps the rest for the next calls. So many small messages need only one system call.
 *
 * Returns:
 *	0 for success, -1 for errors other than ECONNRESET, -2 for ECONNRESET
 */
int read_bytes(RoctoSession *session, char **buffer, int32_t *buffer_size, int32_t bytes_to_read) {
	int32_t read_so_far = 0, read_now, result;

	if (0 > bytes_to_read) {
		ERROR(ERR_INVALID_READ_SIZE, bytes_to_read);
		return GENERIC_ERROR;
	}
	assert(bytes_to_read <= *buffer_size); // The caller must pass a buffer that is large enough
	UNUSED(buffer_size);		       // Not used in a Release build

	while (read_so_far < bytes_to_read) {
		read_now = bytes_to_read - read_so_far;
		if (input_start < input_end) {
			/* First use what was received earlier */
			if (read_now > input_end - input_start)
				read_now = input_end - input_start;
			memcpy(&((*buffer)[read_so_far]), &input_buffer[input_start], read_now);
			input_start += read_now;
		} else if (session->buffer_input && (INPUT_BUFFER_LENGTH > read_now)) {
			input_start = input_end = 0;
			result = receive(session, input_buffer, INPUT_BUFFER_LENGTH, &input_end);
			if (SOCK_OP_OK != result)
				return result; // The client disconnected, or there was an error (already issued)
			continue;
		} else {
			/* Nothing may be kept, or the buffer would be too small anyway. So avoid the copy. */
			result = receive(session, &((*buffer)[read_so_far]), read_now, &read_now);
			if (SOCK_OP_OK != result)
				return result; // As above
		}
		read_so_far += read_now;
	}

	return SOCK_OP_OK;
}
