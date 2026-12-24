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
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>
#include <errno.h>

// Used to convert between network and host endian
#include <arpa/inet.h>

#include "octo.h"
#include "octo_types.h"
#include "message_formats.h"
#include "rocto.h"

#define COPY_TEXT_PARM(DATA_PTR, PARM)                             \
	{                                                          \
		*((int32_t *)DATA_PTR) = htonl(PARM.length);       \
		DATA_PTR += sizeof(int32_t);                       \
		if (PSQL_NULL != PARM.length) {                    \
			memcpy(DATA_PTR, PARM.value, PARM.length); \
			DATA_PTR += PARM.length;                   \
		}                                                  \
	}

// Seconds from 1970-01-01 (Unix time) to 2000-01-01, the day that the PostgreSQL binary format counts dates from
#define PSQL_EPOCH_IN_UNIX_TIME INT64_C(946684800)

#define MICROSECONDS_PER_SECOND INT64_C(1000000)
#define MICROSECONDS_PER_DAY	(24 * 60 * 60 * MICROSECONDS_PER_SECOND)

// More than the longest date/time text, e.g. "2024-02-29 12:34:56.123456-04:56:02"
#define MAX_DATE_TIME_TEXT_LEN 64

/* Test if "make_data_row()" converts values of a type to a binary format of a fixed size
 *
 * Values of the other types are sent as text, even if the client asks for binary format.
 */
static boolean_t has_binary_conversion(PSQL_TypeOid type) {
	switch (type) {
	case PSQL_TypeOid_int4:
	case PSQL_TypeOid_date:
	case PSQL_TypeOid_time:
	case PSQL_TypeOid_timetz:
	case PSQL_TypeOid_timestamp:
	case PSQL_TypeOid_timestamptz:
		return TRUE;
	default:
		return FALSE;
	}
}

/* Issue an error for a value that has no binary format, e.g. an INTEGER that does not fit in an int4 */
static void issue_binary_format_error(DataRowParm *parm, PSQL_TypeOid type) {
	char *value;

	value = (char *)malloc(parm->length + 1);
	memcpy(value, parm->value, parm->length);
	value[parm->length] = '\0';
	ERROR(ERR_ROCTO_NO_BINARY_FORMAT, value, get_user_visible_type_string(get_sqlvaluetype_from_psql_type(type)));
	free(value);
}

/* Write an integer in network byte order, and return the address after it. "dest" need not be aligned. */
static char *write_int32(char *dest, int32_t value) {
	uint32_t network_value = htonl((uint32_t)value);

	memcpy(dest, &network_value, sizeof(network_value));
	return dest + sizeof(network_value);
}

static char *write_int64(char *dest, int64_t value) {
	dest = write_int32(dest, (int32_t)((uint64_t)value >> 32));
	return write_int32(dest, (int32_t)((uint64_t)value & UINT32_MAX));
}

/* Return the offset from UTC, in seconds, at the end of the text of a TIME WITH TIME ZONE, e.g. -18000 for "12:34:56-05"
 *
 * The caller has checked that the text is valid. The offset has the format +HH[:MM[:SS]] or -HH[:MM[:SS]].
 */
static int32_t get_time_zone_offset(char *time_text) {
	char *sign;
	int   hours = 0, minutes = 0, seconds = 0;

	sign = time_text + strcspn(time_text, "+-");
	assert('\0' != *sign); // Octo always shows the time zone of this type
	sscanf(sign, "%*1[+-]%2d:%2d:%2d", &hours, &minutes, &seconds);
	seconds += 60 * (minutes + 60 * hours);
	return ('-' == *sign) ? -seconds : seconds;
}

/* Convert the text of a date/time value to the PostgreSQL binary format, and write that to "dest"
 *
 * The formats are (see e.g. "date_send()" and "timetz_send()" in the PostgreSQL source):
 *	DATE: days since 2000-01-01, as an int4
 *	TIME: microseconds since midnight, as an int8
 *	TIME WITH TIME ZONE: as TIME, then the seconds that the time zone is WEST of UTC, as an int4
 *	TIMESTAMP: microseconds since 2000-01-01 00:00:00, as an int8
 *	TIMESTAMP WITH TIME ZONE: as TIMESTAMP, in UTC
 *
 * Returns the address after the value written, or NULL if the text is not a valid value of the type.
 */
static char *write_binary_date_time(char *dest, DataRowParm *parm, PSQL_TypeOid type) {
	SqlValueType value_type;
	char	     text[MAX_DATE_TIME_TEXT_LEN + 1], *text_ptr = text;
	const char  *format;
	ydb_string_t text_string, format_string;
	int32_t	     text_length;
	int64_t	     microseconds;

	// A longer text is cut off here, but it is not a date/time value, so the below returns for it
	text_length = (MAX_DATE_TIME_TEXT_LEN < parm->length) ? MAX_DATE_TIME_TEXT_LEN : parm->length;
	memcpy(text, parm->value, text_length);
	text[text_length] = '\0';

	// The value has the format that the plan gave it. That does not depend on "datestyle".
	value_type = get_sqlvaluetype_from_psql_type(type);
	GET_DATE_TIME_OUTPUT_FORMAT_SPECIFIER_FOR_TYPE(value_type, format);
	if ((text_length != parm->length)
	    || (0 != validate_date_time_value(&text_ptr, value_type, OPTIONAL_DATE_TIME_TEXT, (char *)format))) {
		return NULL; // Not a date/time value, e.g. it is an array of them
	}

	text_string.address = text;
	text_string.length = text_length;
	if (TIME_WITH_TIME_ZONE_LITERAL == value_type) {
		// PostgreSQL wants the local time, so do not let the below call convert it to UTC
		format = DEFAULT_OUTPUT_TIME_FORMAT;
	}
	format_string.address = (char *)format;
	format_string.length = strlen(format);
	microseconds = ydboctoText2InternalFormatC(2, &text_string, &format_string); // Since 1970-01-01

	switch (type) {
	case PSQL_TypeOid_time:
	case PSQL_TypeOid_timetz:
		// Octo stores a time as one on some day before 1970, so remove the days. The result of % can be negative.
		microseconds = ((microseconds % MICROSECONDS_PER_DAY) + MICROSECONDS_PER_DAY) % MICROSECONDS_PER_DAY;
		dest = write_int64(dest, microseconds);
		if (PSQL_TypeOid_timetz == type) {
			dest = write_int32(dest, -get_time_zone_offset(text));
		}
		break;
	case PSQL_TypeOid_date:
		microseconds -= PSQL_EPOCH_IN_UNIX_TIME * MICROSECONDS_PER_SECOND;
		assert(0 == (microseconds % MICROSECONDS_PER_DAY));
		dest = write_int32(dest, (int32_t)(microseconds / MICROSECONDS_PER_DAY));
		break;
	default:
		assert((PSQL_TypeOid_timestamp == type) || (PSQL_TypeOid_timestamptz == type));
		dest = write_int64(dest, microseconds - PSQL_EPOCH_IN_UNIX_TIME * MICROSECONDS_PER_SECOND);
		break;
	}
	return dest;
}

/* Convert the text of an INTEGER to an int4 in network byte order, and write that to "dest"
 *
 * Returns the address after the value written, or NULL if the value does not fit in an int4.
 */
static char *write_binary_int4(char *dest, DataRowParm *parm) {
	char int_buffer[INT32_TO_STRING_MAX];
	long int4_value;

	if ((int32_t)sizeof(int_buffer) <= parm->length) {
		return NULL; // Has more characters than any int4, so it does not fit in one (YDBOcto#1228)
	}
	// Convert parameter value to null-terminated string for conversion into an integer
	memcpy(int_buffer, parm->value, parm->length);
	int_buffer[parm->length] = '\0';
	int4_value = strtol(int_buffer, NULL, 10);
	if ((INT32_MIN > int4_value) || (INT32_MAX < int4_value)) {
		return NULL; // Octo allows larger INTEGER values than an int4, which is the type rocto reports for them
	}
	return write_int32(dest, (int32_t)int4_value);
}

/* Make a DataRow message of the "num_parms" column values in "parms"
 *
 * "col_data_types" has the type of each column. It can be NULL if all values are sent in text format.
 *
 * Returns the message, which the caller must free. If a value cannot be sent in the binary format that the client asked for,
 * issues an error and returns NULL.
 */
DataRow *make_data_row(DataRowParm *parms, int16_t num_parms, int32_t *col_data_types) {
	int32_t	 length;
	int32_t	 i;
	DataRow *ret;
	char	*c;

	// Get the length we need to malloc
	length = 0;
	if (num_parms != 0) {
		// We dereference this in the loops below; this turns UB into a crash with a backtrace.
		assert(parms != NULL);
	}
	for (i = 0; i < num_parms; i++) {
		assert((TEXT_FORMAT == parms[i].format) || (NULL != col_data_types));
		length += sizeof(int32_t);
		if (PSQL_NULL == parms[i].length) {
			// A NULL has a length field (-1), but no value
		} else if ((TEXT_FORMAT != parms[i].format) && has_binary_conversion(col_data_types[i])) {
			length += get_type_size_from_psql_type(col_data_types[i]);
		} else {
			length += parms[i].length;
		}
	}

	ret = (DataRow *)malloc(sizeof(DataRow) + length);
	ret->type = PSQL_DataRow;
	// Include the length of the length field and of the num_parms field
	ret->length = htonl(length + sizeof(int32_t) + sizeof(int16_t));
	ret->num_columns = htons(num_parms);

	c = ret->data;
	for (i = 0; i < num_parms; i++) {
		char *value_end;

		if ((PSQL_NULL == parms[i].length) || (TEXT_FORMAT == parms[i].format)
		    || !has_binary_conversion(col_data_types[i])) {
			COPY_TEXT_PARM(c, parms[i]);
			continue;
		}
		c = write_int32(c, get_type_size_from_psql_type(col_data_types[i]));
		if (PSQL_TypeOid_int4 == col_data_types[i]) {
			value_end = write_binary_int4(c, &parms[i]);
		} else {
			value_end = write_binary_date_time(c, &parms[i], col_data_types[i]);
		}
		if (NULL == value_end) {
			issue_binary_format_error(&parms[i], col_data_types[i]);
			free(ret);
			return NULL;
		}
		assert(value_end == (c + get_type_size_from_psql_type(col_data_types[i])));
		c = value_end;
	}
	assert(c == (ret->data + length));

	return ret;
}
