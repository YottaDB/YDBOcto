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

// Used to convert between network and host endian
#include <arpa/inet.h>

#include "rocto.h"
#include "message_formats.h"

int send_bytes(RoctoSession *session, char *message, size_t length) {
#if YDB_TLS_AVAILABLE
	int32_t	    result = 0, tls_errno = 0;
	const char *err_str = NULL;
#endif
	int32_t written_so_far = 0, written_now = 0, to_write = length;

	if (session->ssl_active) {
#if YDB_TLS_AVAILABLE
		do {
			result = gtm_tls_send(session->tls_socket, message, length);
			if (-1 == result)
				tls_errno = gtm_tls_errno();
			if ((GTMTLS_WANT_WRITE != result) && (GTMTLS_WANT_READ != result)
			    && ((-1 != result) || (EINTR != tls_errno)))
				break; // The message is sent, or there is an error

			/* A signal interrupted the call, e.g. that of a CancelRequest while the client reads slowly. OpenSSL can
			 * have sent a part of the message already, and needs the same message again to send the rest.
			 */
			ydb_eintr_handler(); /* Needed to invoke YDB signal handler (for signal that caused
					      * EINTR) in a deferred but timely fashion.
					      */
		} while (TRUE);
		if (result <= 0) {
			if (-1 == result) {
				if (-1 == tls_errno) {
					// A -1 value signals that SSL_ERROR_SSL occurred. According to the OpenSSL docs
					// at https://docs.openssl.org/3.0/man3/SSL_get_error/#return-values:
					//	A non-recoverable, fatal error in the SSL library occurred, usually a protocol error.
					//	The OpenSSL error queue contains more information on the error. If this error occurs
					//	then no further I/O operations should be performed on the connection and
					//	SSL_shutdown() must not be called.
					// So, treat that case as a client disconnect so that the server exits and no more messages
					// are sent to the client.
					err_str = GTM_TLS_GET_ERROR(session->tls_socket);
					LOG_LOCAL_ONLY(ERROR, ERR_ROCTO_TLS_WRITE_FAILED, err_str);
					return SOCK_OP_SHUTDOWN;
				} else if (ECONNRESET == tls_errno || EPIPE == tls_errno) {
					LOG_LOCAL_ONLY(ERROR, ERR_ROCTO_UNEXPECTED_CLIENT_DISCONNECT, "");
					return SOCK_OP_SHUTDOWN;
				} else {
					ERROR(ERR_SYSCALL, "ydb_tls_send()", tls_errno, strerror(tls_errno));
				}
			}
			return SOCK_OP_FAIL;
		}
#endif
	} else {
		while (written_so_far < to_write) {
			written_now
			    = send(session->connection_fd, &((char *)message)[written_so_far], to_write - written_so_far, 0);
			if (written_now < 0) {
				if (EINTR == errno) {
					ydb_eintr_handler(); /* Needed to invoke YDB signal handler (for signal that caused
							      * EINTR) in a deferred but timely fashion.
							      */
					continue;
				}
				if (ECONNRESET == errno || EPIPE == errno) {
					LOG_LOCAL_ONLY(ERROR, ERR_ROCTO_UNEXPECTED_CLIENT_DISCONNECT, "");
					return SOCK_OP_SHUTDOWN;
				}
				ERROR(ERR_SYSCALL, "send", errno, strerror(errno));
				return SOCK_OP_FAIL;
			}
			written_so_far += written_now;
		}
	}
	return SOCK_OP_OK;
}
