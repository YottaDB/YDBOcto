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
#include <poll.h>
#include <sys/socket.h>

// Used to convert between network and host endian
#include <arpa/inet.h>

#include <openssl/ssl.h>

#include "rocto.h"
#include "message_formats.h"

#define MAX_SENT 100000

/* What "send_message.c" passed to "send_bytes()" since the last "start_test()" */
static int    num_sends;
static char   sent[MAX_SENT];
static size_t sent_length;
static int    send_bytes_result; // What the below returns

static boolean_t client_reads; // Whether the below says that the socket takes data

int __wrap_poll(struct pollfd *fds, nfds_t nfds, int timeout) {
	UNUSED(fds);
	UNUSED(nfds);
	assert_int_equal(timeout, 0); // Must not wait
	return client_reads ? 1 : 0;
}

int __wrap_send_bytes(RoctoSession *session, char *message, size_t length) {
	UNUSED(session);
	num_sends++;
	assert_true(sent_length + length <= MAX_SENT);
	memcpy(sent + sent_length, message, length);
	sent_length += length;
	return send_bytes_result;
}

static void start_test(void) {
	num_sends = 0;
	sent_length = 0;
	send_bytes_result = SOCK_OP_OK;
	client_reads = TRUE;
}

/* Call "send_message()" for a message of "length" bytes, including the type and the length field */
static int send_test_message(char type, int32_t length) {
	BaseMessage *message;
	int	     result;

	message = (BaseMessage *)calloc(1, length);
	message->type = type;
	message->length = htonl(length - 1); // Does not include the type
	result = send_message(&rocto_session, message);
	free(message);
	return result;
}

static void test_messages_are_sent_together(void **state) {
	UNUSED(state);
	start_test();
	assert_int_equal(send_test_message(PSQL_DataRow, 20), SOCK_OP_OK);
	assert_int_equal(send_test_message(PSQL_CommandComplete, 10), SOCK_OP_OK);
	assert_int_equal(send_test_message(PSQL_ReadyForQuery, 6), SOCK_OP_OK);
	assert_int_equal(num_sends, 0);

	assert_int_equal(send_buffered_messages(&rocto_session), SOCK_OP_OK);
	assert_int_equal(num_sends, 1);
	assert_int_equal(sent_length, 36);
	assert_int_equal(sent[0], PSQL_DataRow);
	assert_int_equal(sent[20], PSQL_CommandComplete);
	assert_int_equal(sent[30], PSQL_ReadyForQuery);

	// The buffer is now empty
	assert_int_equal(send_buffered_messages(&rocto_session), SOCK_OP_OK);
	assert_int_equal(num_sends, 1);
}

static void test_full_buffer_is_sent(void **state) {
	UNUSED(state);
	start_test();
	assert_int_equal(send_test_message(PSQL_DataRow, 8000), SOCK_OP_OK);
	assert_int_equal(send_test_message(PSQL_DataRow, 192), SOCK_OP_OK); // Exactly fills the 8192 bytes
	assert_int_equal(num_sends, 0);
	assert_int_equal(send_test_message(PSQL_CommandComplete, 10), SOCK_OP_OK); // Does not fit any more
	assert_int_equal(num_sends, 1);
	assert_int_equal(sent_length, 8192);
	assert_int_equal(send_buffered_messages(&rocto_session), SOCK_OP_OK);
	assert_int_equal(num_sends, 2);
	assert_int_equal(sent[8192], PSQL_CommandComplete);
}

static void test_large_message_is_sent_after_earlier_ones(void **state) {
	UNUSED(state);
	start_test();
	assert_int_equal(send_test_message(PSQL_RowDescription, 30), SOCK_OP_OK);
	assert_int_equal(send_test_message(PSQL_DataRow, 50000), SOCK_OP_OK);
	assert_int_equal(num_sends, 2);
	assert_int_equal(sent_length, 50030);
	assert_int_equal(sent[0], PSQL_RowDescription);
	assert_int_equal(sent[30], PSQL_DataRow);
}

static void test_notice_is_sent_at_once(void **state) {
	UNUSED(state);
	start_test();
	assert_int_equal(send_test_message(PSQL_ParseComplete, 5), SOCK_OP_OK);
	assert_int_equal(num_sends, 0);
	assert_int_equal(send_test_message(PSQL_NoticeResponse, 40), SOCK_OP_OK);
	assert_int_equal(num_sends, 1);
	assert_int_equal(sent_length, 45);

	// Also while messages are held, if the client reads. It then sends at most 1024 bytes at a time.
	hold_messages();
	assert_int_equal(send_test_message(PSQL_NoticeResponse, 2000), SOCK_OP_OK);
	assert_int_equal(num_sends, 3);
	assert_int_equal(sent_length, 2045);
	stop_holding_messages();
}

static void test_held_messages_do_not_block(void **state) {
	UNUSED(state);
	start_test();
	client_reads = FALSE;
	hold_messages();
	assert_int_equal(send_test_message(PSQL_ErrorResponse, 5000), SOCK_OP_OK);
	assert_int_equal(send_test_message(PSQL_NoticeResponse, 50000), SOCK_OP_OK);
	assert_int_equal(send_buffered_messages(&rocto_session), SOCK_OP_OK);
	assert_int_equal(send_buffered_errors(&rocto_session), SOCK_OP_OK);
	assert_int_equal(num_sends, 0);

	stop_holding_messages();
	assert_int_equal(num_sends, 0);
	assert_int_equal(send_buffered_messages(&rocto_session), SOCK_OP_OK);
	assert_int_equal(num_sends, 1);
	assert_int_equal(sent_length, 55000);
	assert_int_equal(sent[5000], PSQL_NoticeResponse);
}

static void test_only_errors_are_sent_early(void **state) {
	UNUSED(state);
	start_test();
	assert_int_equal(send_test_message(PSQL_ParseComplete, 5), SOCK_OP_OK);
	assert_int_equal(send_buffered_errors(&rocto_session), SOCK_OP_OK);
	assert_int_equal(num_sends, 0);
	assert_int_equal(send_test_message(PSQL_ErrorResponse, 40), SOCK_OP_OK);
	assert_int_equal(send_buffered_errors(&rocto_session), SOCK_OP_OK);
	assert_int_equal(num_sends, 1);
	assert_int_equal(sent_length, 45);

	// The error is sent, so the next message waits again
	assert_int_equal(send_test_message(PSQL_ParseComplete, 5), SOCK_OP_OK);
	assert_int_equal(send_buffered_errors(&rocto_session), SOCK_OP_OK);
	assert_int_equal(num_sends, 1);
	assert_int_equal(send_buffered_messages(&rocto_session), SOCK_OP_OK);
}

/* Return the length field of the message at "message" */
static uint32_t length_of(char *message) {
	uint32_t length;

	memcpy(&length, message + 1, sizeof(length));
	return ntohl(length);
}

static void test_position_is_added_to_the_last_error(void **state) {
	UNUSED(state);
	start_test();
	assert_int_equal(send_test_message(PSQL_ParseComplete, 5), SOCK_OP_OK);
	add_position_to_last_error(7); // Not an error, so this must do nothing
	assert_int_equal(send_test_message(PSQL_ErrorResponse, 20), SOCK_OP_OK);
	add_position_to_last_error(1234);
	add_position_to_last_error(5); // The error already has a position
	assert_int_equal(send_buffered_messages(&rocto_session), SOCK_OP_OK);
	assert_int_equal(sent_length, 5 + 20 + sizeof("P1234"));
	assert_int_equal(length_of(sent), 4);
	assert_int_equal(length_of(sent + 5), 19 + sizeof("P1234"));
	assert_memory_equal(sent + 5 + 19, "P1234\0", sizeof("P1234") + 1); // The added null ends the fields

	// The error is sent already, so this must do nothing
	add_position_to_last_error(8);
	assert_int_equal(send_buffered_messages(&rocto_session), SOCK_OP_OK);
	assert_int_equal(num_sends, 1);

	// A large error must also wait for its position
	start_test();
	assert_int_equal(send_test_message(PSQL_ErrorResponse, 20000), SOCK_OP_OK);
	assert_int_equal(num_sends, 0);
	add_position_to_last_error(9);
	assert_int_equal(send_buffered_messages(&rocto_session), SOCK_OP_OK);
	assert_int_equal(sent_length, 20000 + sizeof("P9"));
}

static void test_failure_discards_messages(void **state) {
	UNUSED(state);
	start_test();
	assert_int_equal(send_test_message(PSQL_DataRow, 8000), SOCK_OP_OK);
	send_bytes_result = SOCK_OP_SHUTDOWN;
	assert_int_equal(send_test_message(PSQL_DataRow, 8000), SOCK_OP_SHUTDOWN);
	assert_int_equal(num_sends, 1);
	assert_int_equal(send_buffered_messages(&rocto_session), SOCK_OP_OK); // Nothing is left to send
	assert_int_equal(num_sends, 1);

	// Also while messages are held, where a notice is sent in parts. The first part fails, so there must be no second.
	start_test();
	hold_messages();
	send_bytes_result = SOCK_OP_SHUTDOWN;
	assert_int_equal(send_test_message(PSQL_NoticeResponse, 2000), SOCK_OP_SHUTDOWN);
	assert_int_equal(num_sends, 1);
	stop_holding_messages();
	assert_int_equal(send_buffered_messages(&rocto_session), SOCK_OP_OK); // Nothing is left to send
	assert_int_equal(num_sends, 1);
}

static void test_failure_ends_the_connection(void **state) {
	int  sockets[2];
	char byte;

	UNUSED(state);
	start_test();
	assert_int_equal(socketpair(AF_UNIX, SOCK_STREAM, 0, sockets), 0);
	rocto_session.connection_fd = sockets[0];
	assert_int_equal(send_test_message(PSQL_ReadyForQuery, 6), SOCK_OP_OK);
	assert_int_equal(recv(sockets[1], &byte, 1, MSG_DONTWAIT), -1); // The connection is still open
	assert_int_equal(errno, EAGAIN);

	send_bytes_result = SOCK_OP_FAIL;
	assert_int_equal(send_buffered_messages(&rocto_session), SOCK_OP_SHUTDOWN);
	assert_int_equal(recv(sockets[1], &byte, 1, MSG_DONTWAIT), 0); // The client sees the end of the connection
	assert_int_equal(recv(sockets[0], &byte, 1, MSG_DONTWAIT), 0); // So does rocto, if a caller ignores the status

	close(sockets[0]);
	close(sockets[1]);
}

int main(void) {
	octo_init(0, NULL);
	const struct CMUnitTest tests[] = {
	    cmocka_unit_test(test_messages_are_sent_together),
	    cmocka_unit_test(test_full_buffer_is_sent),
	    cmocka_unit_test(test_large_message_is_sent_after_earlier_ones),
	    cmocka_unit_test(test_notice_is_sent_at_once),
	    cmocka_unit_test(test_held_messages_do_not_block),
	    cmocka_unit_test(test_only_errors_are_sent_early),
	    cmocka_unit_test(test_position_is_added_to_the_last_error),
	    cmocka_unit_test(test_failure_discards_messages),
	    cmocka_unit_test(test_failure_ends_the_connection),
	};
	return cmocka_run_group_tests(tests, NULL, NULL);
}
