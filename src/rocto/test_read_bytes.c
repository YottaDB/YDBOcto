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
#include <stdarg.h>
#include <stddef.h>
#include <setjmp.h>
#include <cmocka.h>
#include <stdlib.h>
#include <assert.h>
#include <string.h>
#include <errno.h>

// Used to convert between network and host endian
#include <arpa/inet.h>

#include "rocto.h"
#include "message_formats.h"

static unsigned char recv_next_byte;	  // "__wrap_recv()" returns a stream of bytes that count up
static int32_t	     expected_max_length; // The "len" that "__wrap_recv()" must get, or 0 for any

int __wrap_recv(int *socfd, void *buf, size_t len, int32_t flags) {
	int32_t expected_return = mock_type(int);
	int32_t i;

	if (0 != expected_max_length)
		assert_int_equal(len, expected_max_length);
	for (i = 0; i < expected_return; i++)
		((unsigned char *)buf)[i] = recv_next_byte++;
	errno = mock_type(int);
	return expected_return;
}

void __wrap_octo_log(int line, char *file, enum VERBOSITY_LEVEL level, enum SEVERITY_LEVEL severity, enum ERROR error, ...) {
	char   *error_string = NULL;
	va_list args;
	va_start(args, error);
	int32_t expected_level = mock_type(int);
	int32_t expected_error = mock_type(int);
	char   *expected_error_string = mock_type(char *);

	assert_int_equal(severity, expected_level);
	assert_int_equal(error, expected_error);
	if (NULL != expected_error_string) {
		error_string = va_arg(args, char *);
		assert_string_equal(error_string, expected_error_string);
	}
	va_end(args);
}

static void test_valid_input_no_SSL(void **state) {
	char	    *buffer;
	int32_t	     buffer_size = 10, bytes_to_read = 10;
	int32_t	     rt = 1;
	RoctoSession session;
	session.ssl_active = FALSE;
	session.buffer_input = FALSE;

	// Initialize relevant variables
	buffer = malloc(sizeof(char) * buffer_size);
	memset(buffer, 'X', buffer_size);
	session.connection_fd = 0;

	will_return(__wrap_recv, 10); // All bytes read
	will_return(__wrap_recv, 0);  // No error

	rt = read_bytes(&session, &buffer, &buffer_size, bytes_to_read);

	assert_int_equal(rt, SOCK_OP_OK);

	free(buffer);
}

static void test_invalid_read_size(void **state) {
	int32_t	     buffer_size = 10, bytes_to_read = -1;
	int32_t	     rt = 1;
	RoctoSession session;
	session.ssl_active = FALSE;
	session.buffer_input = FALSE;

	will_return(__wrap_octo_log, ERROR_Severity);	      // Expected error severity
	will_return(__wrap_octo_log, ERR_INVALID_READ_SIZE); // Expected error code
	will_return(__wrap_octo_log, NULL);		      // Not expecting a string, so indicate with NULL

	rt = read_bytes(&session, NULL, &buffer_size, bytes_to_read);

	assert_int_equal(rt, GENERIC_ERROR);
}

static void test_recv_interrupted(void **state) {
	char	    *buffer;
	int32_t	     buffer_size = 10, bytes_to_read = 10;
	int32_t	     rt = 1;
	RoctoSession session;
	session.ssl_active = FALSE;
	session.buffer_input = FALSE;

	// Initialize relevant variables
	buffer = malloc(sizeof(char) * buffer_size);
	memset(buffer, 0, buffer_size);
	session.connection_fd = 0;

	will_return(__wrap_recv, -1);	 // recv failed
	will_return(__wrap_recv, EINTR); // received interrupt

	will_return(__wrap_recv, 10); // continued to read all bytes
	will_return(__wrap_recv, 0);  // no error

	rt = read_bytes(&session, &buffer, &buffer_size, bytes_to_read);

	assert_int_equal(rt, SOCK_OP_OK);

	free(buffer);
}

static void test_recv_connection_reset(void **state) {
	char	    *buffer;
	int32_t	     buffer_size = 10, bytes_to_read = 10;
	int32_t	     rt = 1;
	RoctoSession session;
	session.ssl_active = FALSE;
	session.buffer_input = FALSE;

	// Initialize relevant variables
	buffer = malloc(sizeof(char) * buffer_size);
	memset(buffer, 0, buffer_size);
	session.connection_fd = 0;

	will_return(__wrap_recv, -1);	      // recv failed
	will_return(__wrap_recv, ECONNRESET); // connection lost

	will_return(__wrap_octo_log, ERROR_Severity);			  // Expected error severity
	will_return(__wrap_octo_log, ERR_ROCTO_UNEXPECTED_CLIENT_DISCONNECT); // Expected error code
	will_return(__wrap_octo_log, "");					  // Dummy error message

	rt = read_bytes(&session, &buffer, &buffer_size, bytes_to_read);

	assert_int_equal(rt, SOCK_OP_SHUTDOWN);

	free(buffer);
}

static void test_recv_broken_pipe(void **state) {
	char	    *buffer;
	int32_t	     buffer_size = 10, bytes_to_read = 10;
	int32_t	     rt = 1;
	RoctoSession session;
	session.ssl_active = FALSE;
	session.buffer_input = FALSE;

	// Initialize relevant variables
	buffer = malloc(sizeof(char) * buffer_size);
	memset(buffer, 0, buffer_size);
	session.connection_fd = 0;

	will_return(__wrap_recv, -1);	 // recv failed
	will_return(__wrap_recv, EPIPE); // pipe receiver lost

	will_return(__wrap_octo_log, ERROR_Severity);			  // Expected error severity
	will_return(__wrap_octo_log, ERR_ROCTO_UNEXPECTED_CLIENT_DISCONNECT); // Expected error code
	will_return(__wrap_octo_log, "");					  // Dummy error message

	rt = read_bytes(&session, &buffer, &buffer_size, bytes_to_read);

	assert_int_equal(rt, SOCK_OP_SHUTDOWN);

	free(buffer);
}

static void test_recv_timed_out(void **state) {
	char	    *buffer;
	int32_t	     buffer_size = 10, bytes_to_read = 10;
	int32_t	     rt = 1;
	RoctoSession session;
	session.ssl_active = FALSE;
	session.buffer_input = FALSE;

	// Initialize relevant variables
	buffer = malloc(sizeof(char) * buffer_size);
	memset(buffer, 0, buffer_size);
	session.connection_fd = 0;

	will_return(__wrap_recv, -1);	     // recv failed
	will_return(__wrap_recv, ETIMEDOUT); // connection timed out

	will_return(__wrap_octo_log, ERROR_Severity); // Expected error severity
	will_return(__wrap_octo_log, ERR_SYSCALL);    // Expected error code
	will_return(__wrap_octo_log, "read");	       // Expected first va_arg

	rt = read_bytes(&session, &buffer, &buffer_size, bytes_to_read);

	assert_int_equal(rt, -1);

	free(buffer);
}

static void test_socket_closed(void **state) {
	char	    *buffer;
	int32_t	     buffer_size = 10, bytes_to_read = 10;
	int32_t	     rt = 1;
	RoctoSession session;
	session.ssl_active = FALSE;
	session.buffer_input = FALSE;

	// Initialize relevant variables
	buffer = malloc(sizeof(char) * buffer_size);
	memset(buffer, 0, buffer_size);
	session.connection_fd = 0;

	will_return(__wrap_recv, 0); // No bytes read
	will_return(__wrap_recv, 0); // No error - socket cleanly closed

	rt = read_bytes(&session, &buffer, &buffer_size, bytes_to_read);

	assert_int_equal(rt, SOCK_OP_SHUTDOWN);
	assert_int_equal(errno, 0);

	free(buffer);
}

#if YDB_TLS_AVAILABLE
// read_bytes() delegates the TLS path entirely to the YDBTLS plugin (gtm_tls_recv/gtm_tls_errno/gtm_tls_get_error),
// so those are the functions that need to be wrapped here rather than the underlying OpenSSL calls.
int __wrap_gtm_tls_recv(gtm_tls_socket_t *tls_socket, char *buf, int recv_len) {
	int32_t expected_return = mock_type(int);
	return expected_return;
}

int __wrap_gtm_tls_errno(void) {
	int32_t expected_return = mock_type(int);
	return expected_return;
}

const char *__wrap_gtm_tls_get_error(gtm_tls_socket_t *tls_socket) {
	char *expected_return = mock_type(char *);
	return expected_return;
}

static void test_valid_input_with_SSL(void **state) {
	char	    *buffer;
	int32_t	     buffer_size = 10, bytes_to_read = 10;
	int32_t	     rt = 1;
	RoctoSession session;
	session.ssl_active = TRUE;
	session.buffer_input = FALSE;

	// Initialize relevant variables
	buffer = malloc(sizeof(char) * buffer_size);
	memset(buffer, 'X', buffer_size);
	session.connection_fd = 0;

	will_return(__wrap_gtm_tls_recv, 10); // Successful result

	rt = read_bytes(&session, &buffer, &buffer_size, bytes_to_read);

	assert_int_equal(rt, SOCK_OP_OK);

	free(buffer);
}

static void test_SSL_want_read_retry(void **state) {
	char	    *buffer;
	int32_t	     buffer_size = 10, bytes_to_read = 10;
	int32_t	     rt = 1;
	RoctoSession session;
	session.ssl_active = TRUE;
	session.buffer_input = FALSE;

	// Initialize relevant variables
	buffer = malloc(sizeof(char) * buffer_size);
	memset(buffer, 0, buffer_size);
	session.connection_fd = 0;

	will_return(__wrap_gtm_tls_recv, GTMTLS_WANT_READ); // Underlying TCP/IP pipe not yet ready

	will_return(__wrap_gtm_tls_recv, 10); // continued to read all bytes

	rt = read_bytes(&session, &buffer, &buffer_size, bytes_to_read);

	assert_int_equal(rt, SOCK_OP_OK);

	free(buffer);
}

static void test_SSL_read_interrupted(void **state) {
	char	    *buffer;
	int32_t	     buffer_size = 10, bytes_to_read = 10;
	int32_t	     rt = 1;
	RoctoSession session;
	session.ssl_active = TRUE;
	session.buffer_input = FALSE;

	// Initialize relevant variables
	buffer = malloc(sizeof(char) * buffer_size);
	memset(buffer, 0, buffer_size);
	session.connection_fd = 0;

	will_return(__wrap_gtm_tls_recv, -1);	 // gtm_tls_recv failed
	will_return(__wrap_gtm_tls_errno, EINTR); // received interrupt

	will_return(__wrap_gtm_tls_get_error, "EINTR"); // Queried unconditionally, but unused on this path

	will_return(__wrap_gtm_tls_recv, 10); // continued to read all bytes

	rt = read_bytes(&session, &buffer, &buffer_size, bytes_to_read);

	assert_int_equal(rt, SOCK_OP_OK);

	free(buffer);
}

static void test_SSL_connection_reset(void **state) {
	char	    *buffer;
	int32_t	     buffer_size = 10, bytes_to_read = 10;
	int32_t	     rt = 1;
	RoctoSession session;
	session.ssl_active = TRUE;
	session.buffer_input = FALSE;

	// Initialize relevant variables
	buffer = malloc(sizeof(char) * buffer_size);
	memset(buffer, 0, buffer_size);
	session.connection_fd = 0;

	will_return(__wrap_gtm_tls_recv, -1);		// gtm_tls_recv failed
	will_return(__wrap_gtm_tls_errno, ECONNRESET); // connection lost

	will_return(__wrap_gtm_tls_get_error, "ECONNRESET"); // Queried unconditionally, but unused on this path

	will_return(__wrap_octo_log, ERROR_Severity);			  // Expected error severity
	will_return(__wrap_octo_log, ERR_ROCTO_UNEXPECTED_CLIENT_DISCONNECT); // Expected error code
	will_return(__wrap_octo_log, "");					  // Dummy error message

	rt = read_bytes(&session, &buffer, &buffer_size, bytes_to_read);

	assert_int_equal(rt, SOCK_OP_SHUTDOWN);

	free(buffer);
}

static void test_SSL_broken_pipe(void **state) {
	char	    *buffer;
	int32_t	     buffer_size = 10, bytes_to_read = 10;
	int32_t	     rt = 1;
	RoctoSession session;
	session.ssl_active = TRUE;
	session.buffer_input = FALSE;

	// Initialize relevant variables
	buffer = malloc(sizeof(char) * buffer_size);
	memset(buffer, 0, buffer_size);
	session.connection_fd = 0;

	will_return(__wrap_gtm_tls_recv, -1);	  // gtm_tls_recv failed
	will_return(__wrap_gtm_tls_errno, EPIPE); // pipe receiver lost

	will_return(__wrap_gtm_tls_get_error, "EPIPE"); // Queried unconditionally, but unused on this path

	will_return(__wrap_octo_log, ERROR_Severity);			  // Expected error severity
	will_return(__wrap_octo_log, ERR_ROCTO_UNEXPECTED_CLIENT_DISCONNECT); // Expected error code
	will_return(__wrap_octo_log, "");					  // Dummy error message

	rt = read_bytes(&session, &buffer, &buffer_size, bytes_to_read);

	assert_int_equal(rt, SOCK_OP_SHUTDOWN);

	free(buffer);
}

static void test_SSL_read_failed(void **state) {
	char	    *buffer;
	int32_t	     buffer_size = 10, bytes_to_read = 10;
	int32_t	     rt = 1;
	RoctoSession session;
	session.ssl_active = TRUE;
	session.buffer_input = FALSE;

	// Initialize relevant variables
	buffer = malloc(sizeof(char) * buffer_size);
	memset(buffer, 0, buffer_size);
	session.connection_fd = 0;

	will_return(__wrap_gtm_tls_recv, -1);	// gtm_tls_recv failed
	will_return(__wrap_gtm_tls_errno, EIO); // Arbitrary syscall error not otherwise handled

	will_return(__wrap_gtm_tls_get_error, "unknown (TLS)");

	will_return(__wrap_octo_log, ERROR_Severity);	     // Expected error severity
	will_return(__wrap_octo_log, ERR_ROCTO_TLS_READ_FAILED); // Expected error code
	will_return(__wrap_octo_log, "unknown (TLS)");	     // Dummy error message

	rt = read_bytes(&session, &buffer, &buffer_size, bytes_to_read);

	assert_int_equal(rt, SOCK_OP_FAIL);

	free(buffer);
}
#endif

/* Read "length" bytes with "read_bytes()", and check that they are the next ones of the stream that "__wrap_recv()" makes */
static void read_and_check(RoctoSession *session, int32_t length) {
	static unsigned char next_byte = 0;
	char		    *buffer;
	int32_t		     i, buffer_size = length;

	buffer = malloc(length);
	assert_int_equal(read_bytes(session, &buffer, &buffer_size, length), SOCK_OP_OK);
	for (i = 0; i < length; i++)
		assert_int_equal((unsigned char)buffer[i], next_byte++);
	free(buffer);
}

/* Make the next "recv()" return "received" bytes, and check that it is asked for at most "max_length" */
static void expect_recv(int32_t max_length, int32_t received) {
	expected_max_length = max_length;
	will_return(__wrap_recv, received);
	will_return(__wrap_recv, 0); // No error
}

/* Test that "read_bytes()" receives many small messages at once, and still returns each byte once and in order */
static void test_buffered_input(void **state) {
	RoctoSession session;

	session.ssl_active = FALSE;
	session.connection_fd = 0;
	session.buffer_input = TRUE;
	recv_next_byte = 0;

	// Three messages that arrive together need one "recv()"
	expect_recv(8192, 30);
	read_and_check(&session, 5);
	read_and_check(&session, 15);
	read_and_check(&session, 10);

	// A message of which the end arrives later
	expect_recv(8192, 7);
	read_and_check(&session, 5);
	expect_recv(8192, 8);
	read_and_check(&session, 10);

	// A large message uses what is in the buffer, and then gets the rest directly
	expect_recv(8192, 100);
	read_and_check(&session, 5);
	expect_recv(20000 - 95, 20000 - 95);
	read_and_check(&session, 20000);

	// Without buffering, never ask for more than needed, as during the login
	session.buffer_input = FALSE;
	expect_recv(8, 8);
	read_and_check(&session, 8);
}

int main(void) {
	octo_init(0, NULL);
	const struct CMUnitTest tests[]
	    = { cmocka_unit_test(test_valid_input_no_SSL),
		cmocka_unit_test(test_invalid_read_size),
		cmocka_unit_test(test_recv_interrupted),
		cmocka_unit_test(test_recv_connection_reset),
		cmocka_unit_test(test_recv_broken_pipe),
		cmocka_unit_test(test_recv_timed_out),
		cmocka_unit_test(test_socket_closed),
		cmocka_unit_test(test_buffered_input),
#if YDB_TLS_AVAILABLE
		cmocka_unit_test(test_valid_input_with_SSL),
		cmocka_unit_test(test_SSL_want_read_retry),
		cmocka_unit_test(test_SSL_read_interrupted),
		cmocka_unit_test(test_SSL_connection_reset),
		cmocka_unit_test(test_SSL_broken_pipe),
		cmocka_unit_test(test_SSL_read_failed),
#endif
	      };
	return cmocka_run_group_tests(tests, NULL, NULL);
}
