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

#include <stdlib.h>
#include <string.h>
#include <assert.h>
#include <errno.h>

#include <libyottadb.h>

#include "octo.h"
#include "octo_types.h"
#include "rocto.h"
#include "message_formats.h"
#include "helpers.h"

// Used to indicate index 0 for the array of bind parameter format codes specified by a PostgreSQL client in a Bind message
// Details linked in message_formats.h
#define FIRST_FORMAT_CODE 0

#define CLEANUP_FROM_BIND()                                                       \
	status = ydb_delete_s(&portal_subs[0], 3, &portal_subs[1], YDB_DEL_TREE); \
	YDB_ERROR_CHECK(status);                                                  \
	YDB_FREE_BUFFER(&parm_value_buf);                                         \
	YDB_FREE_BUFFER(&sql_expression);

/* Copies the value of a text format Bind parameter into BUFFER, expanding BUFFER if needed.
 * The protocol sends the value as exactly PARM.length bytes with no null terminator. So copy that many bytes, and not
 * up to the first null byte: the bytes after the value are the next field of the message (e.g. the length of the next
 * parameter, which is FF FF FF FF for a NULL value) and would otherwise become part of the value (YDBOcto#1127).
 */
#define COPY_TEXT_PARAMETER_AND_EXPAND_BUFFER_IF_NEEDED(PARM, BUFFER)          \
	{                                                                      \
		size_t parm_len;                                               \
                                                                               \
		assert(0 <= (PARM).length);                                    \
		parm_len = (size_t)(PARM).length;                              \
		if (parm_len > BUFFER.len_alloc) {                             \
			YDB_FREE_BUFFER(&BUFFER);                              \
			OCTO_MALLOC_NULL_TERMINATED_BUFFER(&BUFFER, parm_len); \
		}                                                              \
		memcpy(BUFFER.buf_addr, (PARM).value, parm_len);               \
		BUFFER.len_used = parm_len;                                    \
		BUFFER.buf_addr[parm_len] = '\0';                              \
	}

/* Switch the portal to the plan of a new parse of the query, if "get_bind_replan_routine()" made one.
 *
 * "routine_buf" holds the plan of the Parse message, and on return the plan of the portal.
 * Returns 0 on success, and -1 on error (already issued).
 */
static int32_t set_bind_replan_routine(Bind *bind, RoctoSession *session, ydb_buffer_t *routine_buf, ydb_buffer_t *portal_subs) {
	int32_t status;

	status = get_bind_replan_routine(bind, session, routine_buf);
	if (1 != status) {
		/* The plan of the Parse message is used (0), or an error was issued (-1) */
		return status;
	}
	// SET %ydboctosession(id,"bound",<portal>,"routine")=<plan of the new parse>
	YDB_STRING_TO_BUFFER(OCTOLIT_ROUTINE, &portal_subs[4]);
	status = ydb_set_s(&portal_subs[0], 4, &portal_subs[1], routine_buf);
	YDB_ERROR_CHECK(status);
	return (YDB_OK == status) ? 0 : -1;
}

// Args:
//	Bind *bind: A PostgreSQL Bind message
//	RoctoSession *session: Structu containing data for the current client session
// Returns:
//	0 for success, 1 for error
int handle_bind(Bind *bind, RoctoSession *session) {
	// At the moment, we don't have "bound function"
	// This feature should be implemented before 1.0
	ydb_buffer_t	 num_parms_buf, cur_parm_buf, bind_number_buf, parm_value_buf;
	ydb_buffer_t	 sql_expression, routine_buf, tag_buf, value_buffer;
	ydb_buffer_t	 statement_subs[7], bind_number_subs[7];
	ydb_buffer_t	 portal_subs[6];
	ydb_buffer_t	 all_statement_parms_subs[7];
	ydb_buffer_t	 all_portal_parms_subs[7];
	char		 value_str[INT16_TO_STRING_MAX];
	char		 num_parms_str[INT16_TO_STRING_MAX];
	char		 tag_str[MAX_TAG_LEN];
	char		 routine_str[MAX_ROUTINE_LEN + 1]; // Null terminator
	char		 bind_number_str[INT16_TO_STRING_MAX];
	char		 cur_format_str[INT16_TO_STRING_MAX];
	char		 cur_parm_str[INT16_TO_STRING_MAX];
	uint32_t	 data_ret;
	int32_t		 status, result;
	int16_t		 num_parms, num_bind_parms, cur_parm, cur_parm_temp;
	int16_t		 num_col_format_codes;
	int32_t		 cur_format_code; // Not int16_t, as it has to go past INT16_MAX to end a loop over that many codes
	long int	 num_parms_long;
	BindComplete	*response;
	SqlStatementType command_tag;
	long int	 temp_long;

	TRACE(INFO_ENTERING_FUNCTION, "handle_bind");

	// Create buffers to get routine name from prepared statement: ^session(id, OCTOLIT_PREPARED, <name>, OCTOLIT_ROUTINE)
	YDB_STRING_TO_BUFFER(config->global_names.session, &statement_subs[0]);
	YDB_STRING_TO_BUFFER(session->session_id->buf_addr, &statement_subs[1]);
	YDB_STRING_TO_BUFFER(OCTOLIT_PREPARED, &statement_subs[2]);
	YDB_STRING_TO_BUFFER(bind->source, &statement_subs[3]);
	YDB_STRING_TO_BUFFER(OCTOLIT_ROUTINE, &statement_subs[4]);

	// Create buffers to store routine name on portal: ^session(id, OCTOLIT_BOUND, <name>, OCTOLIT_ROUTINE)
	YDB_STRING_TO_BUFFER(config->global_names.session, &portal_subs[0]);
	YDB_STRING_TO_BUFFER(session->session_id->buf_addr, &portal_subs[1]);
	YDB_STRING_TO_BUFFER(OCTOLIT_BOUND, &portal_subs[2]);
	YDB_STRING_TO_BUFFER(bind->dest, &portal_subs[3]);
	YDB_STRING_TO_BUFFER(OCTOLIT_ROUTINE, &portal_subs[4]);

	/* If a portal with the same name exists, delete it. If it is suspended, it may still have a cursor with its rows.
	 * M: KILL %ydboctocursor(%ydboctosession(id,"bound",<portal>,"cursor")),%ydboctosession(id,"bound",<portal>)
	 */
	if (0 != drop_portal(session, bind->dest)) {
		return GENERIC_ERROR; // The error was issued in the above call
	}

	// Copy routine name to portal for later execution in handle_execute
	OCTO_SET_BUFFER(routine_buf, routine_str);
	status = ydb_get_s(&statement_subs[0], 4, &statement_subs[1], &routine_buf);
	if (YDB_ERR_LVUNDEF == status) {
		/* The client named a prepared statement that does not exist */
		ERROR(ERR_ROCTO_DB_LOOKUP, "handle_bind", "routine name of prepared statement");
		return GENERIC_ERROR;
	}
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		return GENERIC_ERROR;
	}
	routine_buf.buf_addr[routine_buf.len_used] = '\0';
	status = ydb_set_s(&portal_subs[0], 4, &portal_subs[1], &routine_buf);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		return GENERIC_ERROR;
	}

	// Copy command tag to portal for later retrieval in handle_execute
	OCTO_SET_NULL_TERMINATED_BUFFER(tag_buf, tag_str); /* "strtol" call below requires null terminated buffer */
	YDB_STRING_TO_BUFFER(OCTOLIT_TAG, &statement_subs[4]);
	status = ydb_get_s(&statement_subs[0], 4, &statement_subs[1], &tag_buf);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		return GENERIC_ERROR;
	}
	YDB_STRING_TO_BUFFER(OCTOLIT_TAG, &portal_subs[4]);
	status = ydb_set_s(&portal_subs[0], 4, &portal_subs[1], &tag_buf);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		status = ydb_delete_s(&portal_subs[0], 3, &portal_subs[1], YDB_DEL_TREE);
		YDB_ERROR_CHECK(status);
		return GENERIC_ERROR;
	}

	/* Copy the number of the LIMIT parameter, if any, to the portal for "handle_execute()". The buffer is large enough.
	 * M: IF $DATA(%ydboctosession(id,"prepared",<name>,"limitparm")) DO
	 *    . SET %ydboctosession(id,"bound",<portal>,"limitparm")=%ydboctosession(id,"prepared",<name>,"limitparm")
	 */
	YDB_STRING_TO_BUFFER(OCTOLIT_LIMITPARM, &statement_subs[4]);
	OCTO_SET_BUFFER(value_buffer, value_str);
	status = ydb_get_s(&statement_subs[0], 4, &statement_subs[1], &value_buffer);
	if (YDB_ERR_LVUNDEF != status) {
		if (YDB_OK == status) {
			YDB_STRING_TO_BUFFER(OCTOLIT_LIMITPARM, &portal_subs[4]);
			status = ydb_set_s(&portal_subs[0], 4, &portal_subs[1], &value_buffer);
		}
		YDB_ERROR_CHECK(status);
		if (YDB_OK != status) {
			status = ydb_delete_s(&portal_subs[0], 3, &portal_subs[1], YDB_DEL_TREE);
			YDB_ERROR_CHECK(status);
			return GENERIC_ERROR;
		}
	}

	/* Check if the tag corresponds to a SHOW or SET command. If so, copy over a few more lvns from PREPARED to BOUND lvns */
	tag_buf.buf_addr[tag_buf.len_used] = '\0';
	temp_long = strtol(tag_buf.buf_addr, NULL, 10);
	if (!STRTOL_VALUE_OUT_OF_RANGE(temp_long) && (0 <= temp_long) && (INT32_MAX >= temp_long)
	    && (invalid_STATEMENT >= temp_long)) {
		command_tag = (int32_t)temp_long;
	} else {
		status = ydb_delete_s(&portal_subs[0], 3, &portal_subs[1], YDB_DEL_TREE);
		YDB_ERROR_CHECK(status);
		return GENERIC_ERROR;
	}
	switch (command_tag) {
	case set_STATEMENT:
	case show_STATEMENT: {
		int   i, max;
		char *litsubs[2];

		litsubs[0] = OCTOLIT_VARIABLE;
		if (set_STATEMENT == command_tag) {
			max = 2;
			litsubs[1] = OCTOLIT_VALUE;
		} else {
			max = 1;
		}
		OCTO_MALLOC_NULL_TERMINATED_BUFFER(&parm_value_buf, OCTO_INIT_BUFFER_LEN);
		for (i = 0; i < max; i++) {
			YDB_STRING_TO_BUFFER(litsubs[i], &statement_subs[4]);
			status = ydb_get_s(&statement_subs[0], 4, &statement_subs[1], &parm_value_buf);
			if (YDB_ERR_INVSTRLEN == status) {
				EXPAND_YDB_BUFFER_T_ALLOCATION(parm_value_buf);
				status = ydb_get_s(&statement_subs[0], 4, &statement_subs[1], &parm_value_buf);
				assert(YDB_ERR_INVSTRLEN != status);
			}
			YDB_ERROR_CHECK(status);
			if (YDB_OK != status) {
				status = ydb_delete_s(&portal_subs[0], 3, &portal_subs[1], YDB_DEL_TREE);
				YDB_ERROR_CHECK(status);
				YDB_FREE_BUFFER(&parm_value_buf);
				return GENERIC_ERROR;
			}
			YDB_STRING_TO_BUFFER(litsubs[i], &portal_subs[4]);
			status = ydb_set_s(&portal_subs[0], 4, &portal_subs[1], &parm_value_buf);
			YDB_ERROR_CHECK(status);
			if (YDB_OK != status) {
				status = ydb_delete_s(&portal_subs[0], 3, &portal_subs[1], YDB_DEL_TREE);
				YDB_ERROR_CHECK(status);
				YDB_FREE_BUFFER(&parm_value_buf);
				return GENERIC_ERROR;
			}
		}
		YDB_FREE_BUFFER(&parm_value_buf);
		break;
	}
	default:
		break;
	}

	// Reassign buffers to access prepared statement info: ^session(id, OCTOLIT_PREPARED, <name>, ...)
	YDB_STRING_TO_BUFFER(OCTOLIT_PARAMETERS, &statement_subs[4]);
	YDB_STRING_TO_BUFFER(OCTOLIT_ALL, &statement_subs[5]);

	// Reassign buffer for storing portal ("bound statement") info: ^session(id, OCTOLIT_BOUND, <name>, ...)
	YDB_STRING_TO_BUFFER(OCTOLIT_PARAMETERS, &portal_subs[4]);

	// Retrieve the number of bind parameters on the prepared statement
	OCTO_SET_BUFFER(num_parms_buf, num_parms_str);
	status = ydb_get_s(&statement_subs[0], 4, &statement_subs[1], &num_parms_buf);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		status = ydb_delete_s(&portal_subs[0], 3, &portal_subs[1], YDB_DEL_TREE);
		YDB_ERROR_CHECK(status);
		return GENERIC_ERROR;
	}
	num_parms_buf.buf_addr[num_parms_buf.len_used] = '\0';
	// Store this number on the portal for use in handle_describe
	status = ydb_set_s(&portal_subs[0], 4, &portal_subs[1], &num_parms_buf);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		status = ydb_delete_s(&portal_subs[0], 3, &portal_subs[1], YDB_DEL_TREE);
		YDB_ERROR_CHECK(status);
		return GENERIC_ERROR;
	}
	// Convert number of bind parameters to an integer for use below
	num_parms_long = strtol(num_parms_buf.buf_addr, NULL, 10);
	if (!STRTOL_VALUE_OUT_OF_RANGE(num_parms_long) && (0 <= num_parms_long) && (INT16_MAX >= num_parms_long)) {
		num_bind_parms = (int16_t)num_parms_long;
	} else {
		ERROR(ERR_LIBCALL, "strtol");
		status = ydb_delete_s(&portal_subs[0], 3, &portal_subs[1], YDB_DEL_TREE);
		YDB_ERROR_CHECK(status);
		return GENERIC_ERROR;
	}
	if (num_bind_parms != bind->num_parms) {
		ERROR(ERR_ROCTO_INVALID_NUMBER_BIND_PARAMETERS, "handle_bind", num_bind_parms, bind->num_parms);
		status = ydb_delete_s(&portal_subs[0], 3, &portal_subs[1], YDB_DEL_TREE);
		YDB_ERROR_CHECK(status);
		return GENERIC_ERROR;
	}

	// Retrieve the total number of parameters on the prepared statement (can discard old value after it's converted and stored)
	// Set the subscripts for all prepared statement parameters: session(id, OCTOLIT_PREPARED, <name>, OCTOLIT_PARAMETERS,
	// OCTOLIT_ALL, ...)
	YDB_STRING_TO_BUFFER(config->global_names.session, &all_statement_parms_subs[0]);
	YDB_STRING_TO_BUFFER(session->session_id->buf_addr, &all_statement_parms_subs[1]);
	YDB_STRING_TO_BUFFER(OCTOLIT_PREPARED, &all_statement_parms_subs[2]);
	YDB_STRING_TO_BUFFER(bind->source, &all_statement_parms_subs[3]);
	YDB_STRING_TO_BUFFER(OCTOLIT_PARAMETERS, &all_statement_parms_subs[4]);
	YDB_STRING_TO_BUFFER(OCTOLIT_ALL, &all_statement_parms_subs[5]);
	status = ydb_get_s(&all_statement_parms_subs[0], 5, &all_statement_parms_subs[1], &num_parms_buf);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		status = ydb_delete_s(&portal_subs[0], 3, &portal_subs[1], YDB_DEL_TREE);
		YDB_ERROR_CHECK(status);
		return GENERIC_ERROR;
	}
	num_parms_buf.buf_addr[num_parms_buf.len_used] = '\0';

	// Store the total number of parameters for use in handle_execute
	// Set the subscripts for all prepared statement parameters: session(id, OCTOLIT_PREPARED, <name>, OCTOLIT_PARAMETERS,
	// OCTOLIT_ALL, ...)
	YDB_STRING_TO_BUFFER(config->global_names.session, &all_portal_parms_subs[0]);
	YDB_STRING_TO_BUFFER(session->session_id->buf_addr, &all_portal_parms_subs[1]);
	YDB_STRING_TO_BUFFER(OCTOLIT_BOUND, &all_portal_parms_subs[2]);
	YDB_STRING_TO_BUFFER(bind->dest, &all_portal_parms_subs[3]);
	YDB_STRING_TO_BUFFER(OCTOLIT_PARAMETERS, &all_portal_parms_subs[4]);
	YDB_STRING_TO_BUFFER(OCTOLIT_ALL, &all_portal_parms_subs[5]);
	status = ydb_set_s(&all_portal_parms_subs[0], 5, &all_portal_parms_subs[1], &num_parms_buf);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		status = ydb_delete_s(&portal_subs[0], 3, &portal_subs[1], YDB_DEL_TREE);
		YDB_ERROR_CHECK(status);
		return GENERIC_ERROR;
	}
	// Convert total number of parameters to an integer for use below
	num_parms_long = strtol(num_parms_buf.buf_addr, NULL, 10);
	if (!STRTOL_VALUE_OUT_OF_RANGE(num_parms_long) && (0 <= num_parms_long) && (INT16_MAX >= num_parms_long)) {
		num_parms = (int16_t)num_parms_long;
	} else {
		ERROR(ERR_LIBCALL, "strtol")
		status = ydb_delete_s(&portal_subs[0], 3, &portal_subs[1], YDB_DEL_TREE);
		YDB_ERROR_CHECK(status);
		return GENERIC_ERROR;
	}

	// Retrieve the prepared statement query string
	OCTO_MALLOC_NULL_TERMINATED_BUFFER(&sql_expression, OCTO_INIT_BUFFER_LEN);
	status = ydb_get_s(&statement_subs[0], 3, &statement_subs[1], &sql_expression);
	if (YDB_ERR_INVSTRLEN == status) {
		EXPAND_YDB_BUFFER_T_ALLOCATION(sql_expression);
		status = ydb_get_s(&statement_subs[0], 3, &statement_subs[1], &sql_expression);
		assert(YDB_ERR_INVSTRLEN != status);
	}
	if (YDB_ERR_LVUNDEF == status) {
		ERROR(ERR_ROCTO_BIND_TO_UNKNOWN_QUERY, "");
		status = ydb_delete_s(&portal_subs[0], 3, &portal_subs[1], YDB_DEL_TREE);
		YDB_ERROR_CHECK(status);
		YDB_FREE_BUFFER(&sql_expression);
		return GENERIC_ERROR;
	}
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		status = ydb_delete_s(&portal_subs[0], 3, &portal_subs[1], YDB_DEL_TREE);
		YDB_ERROR_CHECK(status);
		YDB_FREE_BUFFER(&sql_expression);
		return GENERIC_ERROR;
	}
	sql_expression.buf_addr[sql_expression.len_used] = '\0';

	// Revise portal buffers to set column format information
	YDB_STRING_TO_BUFFER("col_formats", &portal_subs[4]);
	// Store number of column format codes: 0, 1, or > 1
	num_col_format_codes = bind->num_result_col_format_codes;
	OCTO_SET_BUFFER(value_buffer, value_str);
	OCTO_INT16_TO_BUFFER(num_col_format_codes, &value_buffer);
	status = ydb_set_s(&portal_subs[0], 4, &portal_subs[1], &value_buffer);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		YDB_FREE_BUFFER(&sql_expression);
		return GENERIC_ERROR;
	}
	// Store the format code for all columns:
	//	Number of codes == 0: All are text format
	//	Number of codes == 1: All are text or all are binary format, depending on what code is specified
	//	Number of codes > 1:  Column formats may be a combination of text and binary, specified per column
	OCTO_SET_BUFFER(portal_subs[5], cur_format_str);
	if (1 >= num_col_format_codes) {
		// Store the sole format code under the first column
		OCTO_INT16_TO_BUFFER((int16_t)1, &portal_subs[5]);
		if (0 == num_col_format_codes) {
			// Use the default code (0) to specify text format
			OCTO_INT16_TO_BUFFER((int16_t)TEXT_FORMAT, &value_buffer);
		} else {
			// Use the sole specified format code
			OCTO_INT16_TO_BUFFER(bind->result_col_format_codes[0], &value_buffer);
		}
		status = ydb_set_s(&portal_subs[0], 5, &portal_subs[1], &value_buffer);
		YDB_ERROR_CHECK(status);
		if (YDB_OK != status) {
			YDB_FREE_BUFFER(&sql_expression);
			return GENERIC_ERROR;
		}
	} else {
		// Store each specified format code under its matching column.
		// Columns are indexed from 1, so start there instead of 0.
		for (cur_format_code = 1; cur_format_code <= num_col_format_codes; cur_format_code++) {
			OCTO_INT16_TO_BUFFER((int16_t)cur_format_code, &portal_subs[5]);
			OCTO_INT16_TO_BUFFER(bind->result_col_format_codes[cur_format_code - 1], &value_buffer); // 0-indexing here
			status = ydb_set_s(&portal_subs[0], 5, &portal_subs[1], &value_buffer);
			YDB_ERROR_CHECK(status);
			if (YDB_OK != status) {
				YDB_FREE_BUFFER(&sql_expression);
				return GENERIC_ERROR;
			}
		}
	}

	// This check covers two cases:
	//	1. This is a SELECT query with no parameters
	//	2. This is a SET, SHOW, or CREATE statement (and therefore has no physical plan or parameters)
	// Just copy the query as-is and use the routine from above
	if ((0 == num_parms) || (0 == strncmp(routine_buf.buf_addr, OCTOLIT_NONE, MAX_ROUTINE_LEN))) {
		/* DDL may have discarded the plan since the Parse message. Then use the plan of a new parse. */
		if (0 != set_bind_replan_routine(bind, session, &routine_buf, portal_subs)) {
			status = ydb_delete_s(&portal_subs[0], 3, &portal_subs[1], YDB_DEL_TREE);
			YDB_ERROR_CHECK(status);
			YDB_FREE_BUFFER(&sql_expression);
			return GENERIC_ERROR;
		}
		// Store the query for command tag generation in handle_execute
		status = ydb_set_s(&portal_subs[0], 3, &portal_subs[1], &sql_expression);
		YDB_FREE_BUFFER(&sql_expression);
		YDB_ERROR_CHECK(status);
		if (YDB_OK != status) {
			status = ydb_delete_s(&portal_subs[0], 3, &portal_subs[1], YDB_DEL_TREE);
			YDB_ERROR_CHECK(status);
			return GENERIC_ERROR;
		}
		// Need to set the number of parameters to 0 for case 1.
		status = ydb_set_s(&all_portal_parms_subs[0], 5, &all_portal_parms_subs[1], &num_parms_buf);
		YDB_ERROR_CHECK(status);
		if (YDB_OK != status) {
			status = ydb_delete_s(&portal_subs[0], 3, &portal_subs[1], YDB_DEL_TREE);
			YDB_ERROR_CHECK(status);
			return GENERIC_ERROR;
		}
		response = make_bind_complete();
		result = send_message(session, (BaseMessage *)response);
		free(response);
		return result;
	}

	/* Go through all the parameters of the query, literals and bind parameters, in the order in which they occur, and store
	 * the value of each on the portal. A literal's value was stored by "handle_parse()". A bind parameter $n gets the n-th
	 * value of the Bind message, whatever its position among the parameters, as in PostgreSQL (YDBOcto#1165). So $2 may
	 * occur before $1, and the same $n may occur more than once. "handle_parse()" stored the n of each bind parameter:
	 *	%ydboctosession(id,"prepared",<name>,"parameters","bindnumber",<position>)=n
	 * For examples/combinations, please see the various test cases in psql_go_connection.bats.in.
	 */
	YDB_STRING_TO_BUFFER(config->global_names.session, &bind_number_subs[0]);
	YDB_STRING_TO_BUFFER(session->session_id->buf_addr, &bind_number_subs[1]);
	YDB_STRING_TO_BUFFER(OCTOLIT_PREPARED, &bind_number_subs[2]);
	YDB_STRING_TO_BUFFER(bind->source, &bind_number_subs[3]);
	YDB_STRING_TO_BUFFER(OCTOLIT_PARAMETERS, &bind_number_subs[4]);
	YDB_STRING_TO_BUFFER(OCTOLIT_BINDNUMBER, &bind_number_subs[5]);
	OCTO_SET_BUFFER(cur_parm_buf, cur_parm_str);
	OCTO_MALLOC_NULL_TERMINATED_BUFFER(&parm_value_buf, OCTO_INIT_BUFFER_LEN);
	OCTO_SET_BUFFER(bind_number_buf, bind_number_str);
	for (cur_parm = 0; cur_parm < num_parms; cur_parm++) {
		boolean_t is_null_parm;

		is_null_parm = FALSE;
		cur_parm_temp = cur_parm + 1; // Convert to 1-indexing for parameter number mapping
		OCTO_INT16_TO_BUFFER(cur_parm_temp, &cur_parm_buf);
		// Set the current overall parameter
		YDB_STRING_TO_BUFFER(cur_parm_buf.buf_addr, &all_statement_parms_subs[6]);
		// Check if parameter has a value. If so, retrieve it; if not, it's a bind parameter
		status = ydb_data_s(&all_statement_parms_subs[0], 6, &all_statement_parms_subs[1], &data_ret);
		YDB_ERROR_CHECK(status);
		if (YDB_OK != status) {
			CLEANUP_FROM_BIND();
			return GENERIC_ERROR;
		}
		if (1 == data_ret) {
			status = ydb_get_s(&all_statement_parms_subs[0], 6, &all_statement_parms_subs[1], &parm_value_buf);
			if (YDB_ERR_INVSTRLEN == status) {
				EXPAND_YDB_BUFFER_T_ALLOCATION(parm_value_buf);
				status = ydb_get_s(&all_statement_parms_subs[0], 6, &all_statement_parms_subs[1], &parm_value_buf);
				assert(YDB_ERR_INVSTRLEN != status);
			}
			YDB_ERROR_CHECK(status);
			if (YDB_OK != status) {
				CLEANUP_FROM_BIND();
				return GENERIC_ERROR;
			}
		} else {
			int16_t	 value_index;
			long int bind_number_long;

			// This is a bind parameter $n, as no value was stored for it during the initial parse. Get its n.
			YDB_STRING_TO_BUFFER(cur_parm_buf.buf_addr, &bind_number_subs[6]);
			status = ydb_get_s(&bind_number_subs[0], 6, &bind_number_subs[1], &bind_number_buf);
			YDB_ERROR_CHECK(status);
			if (YDB_OK != status) {
				CLEANUP_FROM_BIND();
				return GENERIC_ERROR;
			}
			bind_number_buf.buf_addr[bind_number_buf.len_used] = '\0';
			bind_number_long = strtol(bind_number_buf.buf_addr, NULL, 10);
			/* "handle_parse()" stored an n from 1 to the number of parameters, and the Bind message has one value per
			 * parameter (checked above)
			 */
			assert((1 <= bind_number_long) && (num_bind_parms >= bind_number_long));
			if ((1 > bind_number_long) || (num_bind_parms < bind_number_long)) {
				ERROR(ERR_LIBCALL, "strtol")
				CLEANUP_FROM_BIND();
				return GENERIC_ERROR;
			}
			value_index = (int16_t)(bind_number_long - 1); // $n gets the n-th value (index n - 1)
			// Get bind parameter value if it is a binary parameter and update the parm_value_buf accordingly
			// The logic here enumerates the possible combinations of bind parameter formats that may be specified
			// by clients in a PostgreSQL Bind message. These combinations follow from the definition of a Bind message
			// at https://www.postgresql.org/docs/11/protocol-message-formats.html.
			if ((PSQL_NULL == bind->parms[value_index].length) || (0 == bind->parms[value_index].length)) {
				/* The value is NULL (e.g. from JDBC "setNull()"). It has no value bytes to copy (YDBOcto#1127).
				 * Store an empty string as the value and note below that it is NULL.
				 *
				 * A zero-length value (e.g. from JDBC "setString(n, \"\")") is NULL too, as Octo treats the empty
				 * string as NULL. Otherwise the same query would give a different result for a bound '' than for
				 * the literal '' (YDBOcto#1174).
				 */
				assert((PSQL_NULL != bind->parms[value_index].length) || (NULL == bind->parms[value_index].value));
				parm_value_buf.len_used = 0;
				is_null_parm = TRUE;
			} else if (1 < bind->num_parm_format_codes) {
				// One format code per parameter, so the n-th one is the format of the n-th value
				if (BINARY_FORMAT == bind->parm_format_codes[value_index]) { // Binary
					status = copy_binary_parameter(bind, value_index, &parm_value_buf);
					if (0 > status) {
						CLEANUP_FROM_BIND();
						return GENERIC_ERROR;
					}
					// parse_literal_to_parameter should have already enforced this limit, so confirm here
					assert(YDB_MAX_STR >= parm_value_buf.len_used);
				} else { // Text
					COPY_TEXT_PARAMETER_AND_EXPAND_BUFFER_IF_NEEDED(bind->parms[value_index], parm_value_buf);
					// parse_literal_to_parameter should have already enforced this limit, so confirm here
					assert(YDB_MAX_STR >= parm_value_buf.len_used);
				}
			} else if (1 == bind->num_parm_format_codes) {
				if (BINARY_FORMAT == bind->parm_format_codes[FIRST_FORMAT_CODE]) { // Binary
					status = copy_binary_parameter(bind, value_index, &parm_value_buf);
					if (0 > status) {
						CLEANUP_FROM_BIND();
						return GENERIC_ERROR;
					}
					// parse_literal_to_parameter should have already enforced this limit, so confirm here
					assert(YDB_MAX_STR >= parm_value_buf.len_used);
				} else { // Text
					COPY_TEXT_PARAMETER_AND_EXPAND_BUFFER_IF_NEEDED(bind->parms[value_index], parm_value_buf);
					// parse_literal_to_parameter should have already enforced this limit, so confirm here
					assert(YDB_MAX_STR >= parm_value_buf.len_used);
				}
			} else { // Text
				COPY_TEXT_PARAMETER_AND_EXPAND_BUFFER_IF_NEEDED(bind->parms[value_index], parm_value_buf);
				// parse_literal_to_parameter should have already enforced this limit, so confirm here
				assert(YDB_MAX_STR >= parm_value_buf.len_used);
			}
		}
		// Store the parameter value on the portal, whether bind parameter or literal from previous parse
		YDB_STRING_TO_BUFFER(cur_parm_buf.buf_addr, &all_portal_parms_subs[6]);
		status = ydb_set_s(&all_portal_parms_subs[0], 6, &all_portal_parms_subs[1], &parm_value_buf);
		YDB_ERROR_CHECK(status);
		if (YDB_OK != status) {
			CLEANUP_FROM_BIND();
			return GENERIC_ERROR;
		}
		if (is_null_parm) {
			/* The empty string stored above cannot tell a NULL value from an empty string. So also note the NULL in
			 * ^session(id, OCTOLIT_BOUND, <name>, OCTOLIT_NULLPARAMETERS, <parameter number>). "handle_execute()"
			 * passes this on to the query so it sees the parameter as $ZYSQLNULL (YDBOcto#1127).
			 */
			YDB_STRING_TO_BUFFER(OCTOLIT_NULLPARAMETERS, &portal_subs[4]);
			YDB_STRING_TO_BUFFER(cur_parm_buf.buf_addr, &portal_subs[5]);
			status = ydb_set_s(&portal_subs[0], 5, &portal_subs[1], NULL);
			YDB_ERROR_CHECK(status);
			if (YDB_OK != status) {
				CLEANUP_FROM_BIND();
				return GENERIC_ERROR;
			}
		}
		parm_value_buf.len_used = 0; // Reset to empty buffer before reuse on next parameter
	}
	/* If the plan of the query depends on the values of bind parameters (e.g. "col LIKE $1"), the plan from the Parse
	 * message is one that is right for any value (a table scan for "col LIKE $1"). Now that the values are known, switch the
	 * portal to the plan for them (e.g. one that walks a cross reference for 'PAT%'). See "get_bind_replan_routine()"
	 * (YDBOcto#1158). Also switch it if DDL discarded the plan since the Parse message.
	 */
	if (0 != set_bind_replan_routine(bind, session, &routine_buf, portal_subs)) {
		CLEANUP_FROM_BIND();
		return GENERIC_ERROR;
	}
	YDB_FREE_BUFFER(&parm_value_buf);
	YDB_FREE_BUFFER(&sql_expression);

	// Construct the response message
	response = make_bind_complete();
	result = send_message(session, (BaseMessage *)response);
	free(response);

	return result;
}
