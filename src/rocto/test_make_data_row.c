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
#include "octo.h"
#include "octo_types.h"
#include "message_formats.h"

static void test_null_input(void **state) {
	DataRow *response = NULL;
	DataRow *received_response = NULL;

	int32_t expected_length = sizeof(uint32_t) + sizeof(int16_t);
	response = make_data_row(NULL, 0, NULL);
	received_response = read_data_row((BaseMessage *)&response->type);

	// Standard checks
	assert_non_null(received_response);
	assert_null(received_response->parms);
	assert_int_equal(received_response->length, expected_length);
	assert_int_equal(received_response->num_columns, 0);

	free(response);
	free_data_row(received_response);
}

static void test_zero_parms(void **state) {
	DataRow	   *response = NULL;
	DataRow	   *received_response = NULL;
	int32_t	    num_parms = 0;
	DataRowParm parms[num_parms];

	// DataRow.length + DataRow.num_columns + DataRowParms (each parm: length + string value)
	int32_t expected_length = sizeof(uint32_t) + sizeof(int16_t) + (sizeof(uint32_t)) * num_parms;

	response = make_data_row(parms, num_parms, NULL);
	received_response = read_data_row((BaseMessage *)&response->type);

	// Standard checks
	assert_non_null(received_response);
	assert_null(received_response->parms);
	assert_int_equal(received_response->length, expected_length);
	assert_int_equal(received_response->num_columns, 0);

	free(response);
	free_data_row(received_response);
}

static void test_one_text_parm(void **state) {
	DataRow	   *response = NULL;
	DataRow	   *received_response = NULL;
	int32_t	    num_parms = 1, i = 0;
	DataRowParm parms[num_parms];

	memset(parms, 0, sizeof(DataRowParm) * num_parms);
	char   *parm_value = "helloWorld";
	int32_t parm_length = strlen(parm_value);
	parms[0].length = parm_length;
	parms[0].value = (char *)malloc(parm_length * sizeof(char));
	strncpy(parms[0].value, parm_value, parm_length);
	// DataRow.length + DataRow.num_columns + DataRowParms (each parm: length + string value)
	int32_t expected_length = sizeof(uint32_t) + sizeof(int16_t) + (sizeof(uint32_t)) * num_parms + parm_length;

	response = make_data_row(parms, num_parms, NULL);
	received_response = read_data_row((BaseMessage *)&response->type);

	// Standard checks
	assert_non_null(received_response);
	assert_non_null(received_response->parms);
	assert_int_equal(received_response->length, expected_length);
	assert_int_equal(received_response->num_columns, num_parms);
	assert_int_equal(received_response->parms[0].length, parm_length);
	assert_memory_equal(received_response->parms[0].value, parm_value, parm_length);

	free(response);
	free_data_row(received_response);
	free(parms[0].value);
}

static void test_two_text_parms(void **state) {
	DataRow	   *response = NULL;
	DataRow	   *received_response = NULL;
	int32_t	    num_parms = 2;
	DataRowParm parms[num_parms];
	memset(parms, 0, sizeof(DataRowParm) * num_parms);

	char   *parm1_value = "helloWorld";
	int32_t parm1_length = strlen(parm1_value);
	parms[0].length = parm1_length;
	parms[0].value = (char *)malloc(parm1_length * sizeof(char));
	strncpy(parms[0].value, parm1_value, parm1_length);

	char   *parm2_value = "helloUniverse";
	int32_t parm2_length = strlen(parm2_value);
	parms[1].length = parm2_length;
	parms[1].value = (char *)malloc(parm2_length * sizeof(char));
	strncpy(parms[1].value, parm2_value, parm2_length);

	// DataRow.length + DataRow.num_columns + DataRowParms (each parm: length + string value)
	int32_t expected_length = sizeof(uint32_t) + sizeof(int16_t) + (sizeof(uint32_t)) * num_parms + parm1_length + parm2_length;

	response = make_data_row(parms, num_parms, NULL);
	received_response = read_data_row((BaseMessage *)&response->type);

	// Standard checks
	assert_non_null(received_response);
	assert_non_null(received_response->parms);
	assert_int_equal(received_response->length, expected_length);
	assert_int_equal(received_response->num_columns, num_parms);
	assert_int_equal(received_response->parms[0].length, parm1_length);
	assert_memory_equal(received_response->parms[0].value, parm1_value, parm1_length);
	assert_int_equal(received_response->parms[1].length, parm2_length);
	assert_memory_equal(received_response->parms[1].value, parm2_value, parm2_length);

	free(response);
	free_data_row(received_response);
	free(parms[0].value);
	free(parms[1].value);
}

static void test_three_text_parms(void **state) {
	DataRow	   *response = NULL;
	DataRow	   *received_response = NULL;
	int32_t	    num_parms = 3;
	DataRowParm parms[num_parms];
	memset(parms, 0, sizeof(DataRowParm) * num_parms);

	char   *parm1_value = "helloWorld";
	int32_t parm1_length = strlen(parm1_value);
	parms[0].length = parm1_length;
	parms[0].value = (char *)malloc(parm1_length * sizeof(char));
	strncpy(parms[0].value, parm1_value, parm1_length);

	char   *parm2_value = "helloUniverse";
	int32_t parm2_length = strlen(parm2_value);
	parms[1].length = parm2_length;
	parms[1].value = (char *)malloc(parm2_length * sizeof(char));
	strncpy(parms[1].value, parm2_value, parm2_length);

	char   *parm3_value = "helloThingBiggerThanUniverse";
	int32_t parm3_length = strlen(parm3_value);
	parms[2].length = parm3_length;
	parms[2].value = (char *)malloc(parm3_length * sizeof(char));
	strncpy(parms[2].value, parm3_value, parm3_length);

	// DataRow.length + DataRow.num_columns + DataRowParms (each parm: length + string value)
	int32_t expected_length
	    = sizeof(uint32_t) + sizeof(int16_t) + (sizeof(uint32_t)) * num_parms + parm1_length + parm2_length + parm3_length;

	response = make_data_row(parms, num_parms, NULL);
	received_response = read_data_row((BaseMessage *)&response->type);

	// Standard checks
	assert_non_null(received_response);
	assert_non_null(received_response->parms);
	assert_int_equal(received_response->length, expected_length);
	assert_int_equal(received_response->num_columns, num_parms);
	assert_int_equal(received_response->parms[0].length, parm1_length);
	assert_memory_equal(received_response->parms[0].value, parm1_value, parm1_length);
	assert_int_equal(received_response->parms[1].length, parm2_length);
	assert_memory_equal(received_response->parms[1].value, parm2_value, parm2_length);
	assert_int_equal(received_response->parms[2].length, parm3_length);
	assert_memory_equal(received_response->parms[2].value, parm3_value, parm3_length);

	free(response);
	free_data_row(received_response);
	free(parms[0].value);
	free(parms[1].value);
	free(parms[2].value);
}

/* Test that "make_data_row()" sends a value of type "type", whose text is "text", as the "expected_length" bytes of "expected"
 *
 * The column is sent between two text columns, so that a wrong length also shows in the column after it.
 * A NULL "text" is a NULL value.
 */
static void check_binary_column(PSQL_TypeOid type, char *text, char *expected, int32_t expected_length) {
	DataRow	   *response, *received_response;
	DataRowParm parms[3];
	int32_t	    col_data_types[3] = {PSQL_TypeOid_varchar, type, PSQL_TypeOid_varchar};
	int32_t	    message_length;

	memset(parms, 0, sizeof(parms));
	parms[0].value = "before";
	parms[0].length = strlen(parms[0].value);
	parms[0].format = TEXT_FORMAT;
	parms[1].value = text;
	parms[1].length = (NULL == text) ? PSQL_NULL : (int32_t)strlen(text);
	parms[1].format = BINARY_FORMAT;
	parms[2].value = "after";
	parms[2].length = strlen(parms[2].value);
	parms[2].format = TEXT_FORMAT;

	response = make_data_row(parms, 3, col_data_types);
	assert_non_null(response);

	// DataRow.length + DataRow.num_columns + 3 columns (each one: length + value, but a NULL has no value)
	message_length = sizeof(uint32_t) + sizeof(int16_t) + 3 * sizeof(uint32_t) + parms[0].length + parms[2].length;
	message_length += (NULL == text) ? 0 : expected_length;
	assert_int_equal(ntohl(response->length), message_length);

	if (NULL == text) {
		int32_t null_length;

		memcpy(&null_length, response->data + sizeof(uint32_t) + parms[0].length, sizeof(int32_t));
		assert_int_equal((int32_t)ntohl(null_length), PSQL_NULL);
		free(response);
		return; // read_data_row() does not support NULL values
	}
	received_response = read_data_row((BaseMessage *)&response->type);
	assert_int_equal(received_response->num_columns, 3);
	assert_memory_equal(received_response->parms[0].value, parms[0].value, parms[0].length);
	assert_int_equal(received_response->parms[1].length, expected_length);
	assert_memory_equal(received_response->parms[1].value, expected, expected_length);
	assert_int_equal(received_response->parms[2].length, parms[2].length);
	assert_memory_equal(received_response->parms[2].value, parms[2].value, parms[2].length);

	free(response);
	free_data_row(received_response);
}

static void test_binary_int4(void **state) {
	check_binary_column(PSQL_TypeOid_int4, "12", "\x00\x00\x00\x0c", 4);
	check_binary_column(PSQL_TypeOid_int4, "2147483647", "\x7f\xff\xff\xff", 4);
	check_binary_column(PSQL_TypeOid_int4, "-2147483648", "\x80\x00\x00\x00", 4);
}

static void test_binary_date(void **state) {
	// Days since 2000-01-01
	check_binary_column(PSQL_TypeOid_date, "2000-01-01", "\x00\x00\x00\x00", 4);
	check_binary_column(PSQL_TypeOid_date, "2000-01-02", "\x00\x00\x00\x01", 4);
	check_binary_column(PSQL_TypeOid_date, "1999-12-31", "\xff\xff\xff\xff", 4);
	check_binary_column(PSQL_TypeOid_date, "0001-01-01", "\xff\xf4\xdb\xf9", 4); // -730119
	check_binary_column(PSQL_TypeOid_date, "9999-12-31", "\x00\x2c\x95\xd3", 4); // 2921939
}

static void test_binary_time(void **state) {
	// Microseconds since midnight
	check_binary_column(PSQL_TypeOid_time, "00:00:00", "\x00\x00\x00\x00\x00\x00\x00\x00", 8);
	check_binary_column(PSQL_TypeOid_time, "00:00:01.5", "\x00\x00\x00\x00\x00\x16\xe3\x60", 8);	  // 1500000
	check_binary_column(PSQL_TypeOid_time, "23:59:59.999999", "\x00\x00\x00\x14\x1d\xd7\x5f\xff", 8); // 86399999999

	// The local time as above, then the seconds that the time zone is west of UTC
	check_binary_column(PSQL_TypeOid_timetz, "00:00:01.5+00", "\x00\x00\x00\x00\x00\x16\xe3\x60\x00\x00\x00\x00", 12);
	check_binary_column(PSQL_TypeOid_timetz, "00:00:01.5-05", "\x00\x00\x00\x00\x00\x16\xe3\x60\x00\x00\x46\x50", 12); // 18000
	check_binary_column(PSQL_TypeOid_timetz, "00:00:01.5+05:30", "\x00\x00\x00\x00\x00\x16\xe3\x60\xff\xff\xb2\xa8",
			    12); // -19800
	check_binary_column(PSQL_TypeOid_timetz, "00:00:01.5-04:56:02", "\x00\x00\x00\x00\x00\x16\xe3\x60\x00\x00\x45\x62",
			    12); // 17762
}

static void test_binary_timestamp(void **state) {
	// Microseconds since 2000-01-01 00:00:00
	check_binary_column(PSQL_TypeOid_timestamp, "2000-01-01 00:00:00", "\x00\x00\x00\x00\x00\x00\x00\x00", 8);
	check_binary_column(PSQL_TypeOid_timestamp, "2000-01-01 00:00:01.5", "\x00\x00\x00\x00\x00\x16\xe3\x60", 8);
	check_binary_column(PSQL_TypeOid_timestamp, "1999-12-31 23:59:59.999999", "\xff\xff\xff\xff\xff\xff\xff\xff", 8);

	// The same, in UTC
	check_binary_column(PSQL_TypeOid_timestamptz, "2000-01-01 00:00:01.5+00", "\x00\x00\x00\x00\x00\x16\xe3\x60", 8);
	check_binary_column(PSQL_TypeOid_timestamptz, "1999-12-31 19:00:01.5-05", "\x00\x00\x00\x00\x00\x16\xe3\x60", 8);
	check_binary_column(PSQL_TypeOid_timestamptz, "2000-01-01 05:30:01.5+05:30", "\x00\x00\x00\x00\x00\x16\xe3\x60", 8);
	check_binary_column(PSQL_TypeOid_timestamptz, "1999-12-31 19:03:59.5-04:56:02", "\x00\x00\x00\x00\x00\x16\xe3\x60", 8);
}

static void test_binary_text(void **state) {
	// The binary format of a VARCHAR is its text
	check_binary_column(PSQL_TypeOid_varchar, "hello", "hello", 5);
	check_binary_column(PSQL_TypeOid_varchar, "", "", 0);
}

static void test_binary_null(void **state) {
	check_binary_column(PSQL_TypeOid_int4, NULL, NULL, 0);
	check_binary_column(PSQL_TypeOid_date, NULL, NULL, 0);
	check_binary_column(PSQL_TypeOid_time, NULL, NULL, 0);
	check_binary_column(PSQL_TypeOid_timetz, NULL, NULL, 0);
	check_binary_column(PSQL_TypeOid_timestamp, NULL, NULL, 0);
	check_binary_column(PSQL_TypeOid_timestamptz, NULL, NULL, 0);
	check_binary_column(PSQL_TypeOid_varchar, NULL, NULL, 0);
}

int main(void) {
	const struct CMUnitTest tests[] = {
	    cmocka_unit_test(test_null_input),	   cmocka_unit_test(test_zero_parms),	    cmocka_unit_test(test_one_text_parm),
	    cmocka_unit_test(test_two_text_parms), cmocka_unit_test(test_three_text_parms), cmocka_unit_test(test_binary_int4),
	    cmocka_unit_test(test_binary_date),	   cmocka_unit_test(test_binary_time),	    cmocka_unit_test(test_binary_timestamp),
	    cmocka_unit_test(test_binary_text),	   cmocka_unit_test(test_binary_null)};
	return cmocka_run_group_tests(tests, NULL, NULL);
}
