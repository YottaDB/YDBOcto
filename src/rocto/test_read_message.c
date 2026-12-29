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

int __wrap_read_bytes(RoctoSession *session, char *message, int32_t buffer_size, int32_t bytes_to_read) {
	int32_t expected_return = mock_type(int);
	return expected_return;
}

static void test_valid_input(void **state) {
	BaseMessage *result;
	BaseMessage *buffer = malloc(sizeof(BaseMessage));
	int32_t	     buffer_size = sizeof(BaseMessage);

	memset(buffer, 'X', sizeof(BaseMessage));
	buffer->length = htonl(100);

	will_return(__wrap_read_bytes, 0);
	will_return(__wrap_read_bytes, 0);

	int32_t rocto_err = 0;
	result = read_message(NULL, (char **)&buffer, &buffer_size, MAX_MESSAGE_LENGTH, &rocto_err);

	assert_non_null(result);
	assert_int_equal(rocto_err, 0);

	free(buffer);
}

static void test_failed_first_read(void **state) {
	BaseMessage *result;
	BaseMessage *buffer = malloc(sizeof(BaseMessage));
	int32_t	     buffer_size = sizeof(BaseMessage);

	memset(buffer, 'X', sizeof(BaseMessage));
	buffer->length = htonl(100);

	// Test first read fails
	will_return(__wrap_read_bytes, -1);

	int32_t rocto_err = 0;
	result = read_message(NULL, (char **)&buffer, &buffer_size, MAX_MESSAGE_LENGTH, &rocto_err);

	assert_null(result);
	assert_int_equal(rocto_err, -1);

	free(buffer);
}

static void test_failed_second_read(void **state) {
	BaseMessage *result;
	BaseMessage *buffer = malloc(sizeof(BaseMessage));
	int32_t	     buffer_size = sizeof(BaseMessage);

	memset(buffer, 'X', sizeof(BaseMessage));
	buffer->length = htonl(100);

	// Test second read fails
	will_return(__wrap_read_bytes, 0);
	will_return(__wrap_read_bytes, -1);

	int32_t rocto_err = 0;
	result = read_message(NULL, (char **)&buffer, &buffer_size, MAX_MESSAGE_LENGTH, &rocto_err);

	assert_null(result);
	assert_int_equal(rocto_err, -1);

	free(buffer);
}

static void test_connection_reset_first_read(void **state) {
	BaseMessage *result;
	BaseMessage *buffer = malloc(sizeof(BaseMessage));
	int32_t	     buffer_size = sizeof(BaseMessage);

	memset(buffer, 'X', sizeof(BaseMessage));
	buffer->length = htonl(100);

	// Test second read fails
	will_return(__wrap_read_bytes, -2);

	int32_t rocto_err = 0;
	result = read_message(NULL, (char **)&buffer, &buffer_size, MAX_MESSAGE_LENGTH, &rocto_err);

	assert_null(result);
	assert_int_equal(rocto_err, -2);

	free(buffer);
}

static void test_connection_reset_second_read(void **state) {
	BaseMessage *result;
	BaseMessage *buffer = malloc(sizeof(BaseMessage));
	int32_t	     buffer_size = sizeof(BaseMessage);

	memset(buffer, 'X', sizeof(BaseMessage));
	buffer->length = htonl(100);

	// Test second read fails
	will_return(__wrap_read_bytes, 0);
	will_return(__wrap_read_bytes, -2);

	int32_t rocto_err = 0;
	result = read_message(NULL, (char **)&buffer, &buffer_size, MAX_MESSAGE_LENGTH, &rocto_err);

	assert_null(result);
	assert_int_equal(rocto_err, -2);

	free(buffer);
}

/* Check that "read_message()" rejects a message with the length "length" before it reads or allocates any more */
static void check_invalid_length(uint32_t length, uint32_t max_length) {
	BaseMessage *buffer = malloc(sizeof(BaseMessage));
	BaseMessage *old_buffer = buffer;
	int32_t	     buffer_size = sizeof(BaseMessage), rocto_err = 0;

	buffer->type = PSQL_Query;
	buffer->length = htonl(length);
	will_return(__wrap_read_bytes, 0); // Only for the type and the length. A second read would fail the test.
	assert_null(read_message(NULL, (char **)&buffer, &buffer_size, max_length, &rocto_err));
	assert_int_equal(rocto_err, GENERIC_ERROR);
	assert_ptr_equal(buffer, old_buffer);
	assert_int_equal(buffer_size, sizeof(BaseMessage));
	free(buffer);
}

static void test_invalid_length(void **state) {
	UNUSED(state);
	check_invalid_length(0, MAX_MESSAGE_LENGTH);
	check_invalid_length(3, MAX_MESSAGE_LENGTH); // The length includes its own 4 bytes
	check_invalid_length(MAX_MESSAGE_LENGTH + 1, MAX_MESSAGE_LENGTH);
	check_invalid_length(0x7fffffff, MAX_MESSAGE_LENGTH);
	check_invalid_length(0xffffffff, MAX_MESSAGE_LENGTH);
	check_invalid_length(MAX_LOGIN_MESSAGE_LENGTH + 1, MAX_LOGIN_MESSAGE_LENGTH);
}

static void test_highest_length(void **state) {
	BaseMessage *buffer = malloc(sizeof(BaseMessage));
	int32_t	     buffer_size = sizeof(BaseMessage), rocto_err = 0;

	UNUSED(state);
	buffer->type = PSQL_PasswordMessage;
	buffer->length = htonl(MAX_LOGIN_MESSAGE_LENGTH);
	will_return(__wrap_read_bytes, 0);
	will_return(__wrap_read_bytes, 0);
	assert_non_null(read_message(NULL, (char **)&buffer, &buffer_size, MAX_LOGIN_MESSAGE_LENGTH, &rocto_err));
	assert_int_equal(rocto_err, 0);
	assert_true(buffer_size > MAX_LOGIN_MESSAGE_LENGTH);
	free(buffer);
}

int main(void) {
	octo_init(0, NULL);
	const struct CMUnitTest tests[] = {
	    cmocka_unit_test(test_valid_input),
	    cmocka_unit_test(test_failed_first_read),
	    cmocka_unit_test(test_failed_second_read),
	    cmocka_unit_test(test_connection_reset_second_read),
	    cmocka_unit_test(test_connection_reset_first_read),
	    cmocka_unit_test(test_invalid_length),
	    cmocka_unit_test(test_highest_length),
	};
	return cmocka_run_group_tests(tests, NULL, NULL);
}
