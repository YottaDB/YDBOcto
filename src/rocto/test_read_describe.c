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

// Used to convert between network and host endian
#include <arpa/inet.h>

#include "rocto.h"
#include "message_formats.h"

static void test_valid_input(void **state) {
	// Test a single startup message
	uint32_t message_length = 0;
	message_length += sizeof(uint32_t); // count length
	message_length += 1;		    // count item
	char *message = "SELECT * FROM names;";
	message_length += strlen(message) + 1; // count null
	char *c = NULL;

	// Populate base message
	BaseMessage *test_data = (BaseMessage *)malloc(message_length + sizeof(BaseMessage) - sizeof(uint32_t));
	test_data->type = PSQL_Describe;
	test_data->length = htonl(message_length);
	// Set item field
	c = test_data->data;
	*c++ = 'S';
	// Set name field (exclude length and item)
	strncpy(c, message, message_length - sizeof(uint32_t) - 1);

	// The actual test
	Describe *describe = read_describe(test_data);

	// Standard checks
	assert_non_null(describe);
	assert_string_equal(message, describe->name);

	free(describe);
	free(test_data);
}

static void test_non_terminated_input(void **state) {
	// Test a single startup message
	uint32_t message_length = 0;
	message_length += sizeof(uint32_t); // count length
	message_length += 1;		    // count item
	char *message = "SELECT * FROM names;";
	message_length += strlen(message); // exclude null
	char *c = NULL;

	// Populate base message
	BaseMessage *test_data = (BaseMessage *)malloc(message_length + sizeof(BaseMessage) - sizeof(uint32_t));
	test_data->type = PSQL_Describe;
	test_data->length = htonl(message_length - 2);
	// Set item field
	c = test_data->data;
	*c++ = 'S';
	// Set name field (exclude length, item, and null)
	strncpy(c, message, message_length - sizeof(uint32_t) - 1 - 1);

	// The actual test
	Describe *describe = read_describe(test_data);

	// Standard checks
	assert_null(describe);

	free(describe);
	free(test_data);
}

static void test_invalid_type(void **state) {
	// Test a single startup message
	uint32_t message_length = 0;
	message_length += sizeof(uint32_t); // count length
	message_length += 1;		    // count item
	char *message = "SELECT * FROM names;";
	message_length += strlen(message) + 1; // count null
	char *c = NULL;

	// Populate base message
	BaseMessage *test_data = (BaseMessage *)malloc(message_length + sizeof(BaseMessage) - sizeof(uint32_t));
	test_data->type = 'X';
	test_data->length = htonl(message_length);
	// Set bad item field
	c = test_data->data;
	*c++ = 'S';
	// Set name field (exclude length and item)
	strncpy(c, message, message_length - sizeof(uint32_t) - 1);

	// The actual test
	Describe *describe = read_describe(test_data);

	// Standard checks
	assert_null(describe);

	free(describe);
	free(test_data);
}

static void test_invalid_item(void **state) {
	// Test a single startup message
	uint32_t message_length = 0;
	message_length += sizeof(uint32_t); // count length
	message_length += 1;		    // count item
	char *message = "SELECT * FROM names;";
	message_length += strlen(message) + 1; // count null
	char *c = NULL;

	// Populate base message
	BaseMessage *test_data = (BaseMessage *)malloc(message_length + sizeof(BaseMessage) - sizeof(uint32_t));
	test_data->type = PSQL_Describe;
	test_data->length = htonl(message_length);
	// Set bad item field
	c = test_data->data;
	*c++ = 'X';
	// Set name field (exclude length and item)
	strncpy(c, message, message_length - sizeof(uint32_t) - 1);

	// The actual test
	Describe *describe = read_describe(test_data);

	// Standard checks
	assert_null(describe);

	free(describe);
	free(test_data);
}

static void test_unexpectedly_terminated_input(void **state) {
	// Test a single startup message
	uint32_t message_length = 0;
	message_length += sizeof(uint32_t); // count length
	message_length += 1;		    // count item
	char *message = "SELECT * FROM names\0;";
	message_length += strlen(message) + 2; // expecting extra character after null
	char *c = NULL;

	// Populate base message
	BaseMessage *test_data = (BaseMessage *)malloc(message_length + sizeof(BaseMessage) - sizeof(uint32_t));
	test_data->type = PSQL_Describe;
	test_data->length = htonl(message_length);
	// Set item field
	c = test_data->data;
	*c++ = 'S';
	// Set name field (exclude length and item)
	strncpy(c, message, message_length - sizeof(uint32_t) - 1);

	// The actual test
	Describe *describe = read_describe(test_data);

	// Standard checks
	assert_null(describe);

	free(describe);
	free(test_data);
}

static void test_missing_item(void **state) {
	BaseMessage *test_data;

	UNUSED(state);
	// Exactly as large as the message, so that ASAN sees a read past its end
	test_data = (BaseMessage *)malloc(sizeof(char) + sizeof(uint32_t));
	test_data->type = PSQL_Describe;
	test_data->length = htonl(sizeof(uint32_t)); // Only the length field itself
	assert_null(read_describe(test_data));
	free(test_data);
}

int main(void) {
	octo_init(0, NULL);
	const struct CMUnitTest tests[] = {
	    cmocka_unit_test(test_valid_input),
	    cmocka_unit_test(test_non_terminated_input),
	    cmocka_unit_test(test_invalid_type),
	    cmocka_unit_test(test_invalid_item),
	    cmocka_unit_test(test_unexpectedly_terminated_input),
	    cmocka_unit_test(test_missing_item),
	};
	return cmocka_run_group_tests(tests, NULL, NULL);
}
