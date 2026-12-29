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
#include "message_formats.h"
#include "rocto.h"
#include "helpers.h"

/* Run the portal that an Execute message names, and send its rows or its command tag.
 *
 * The caller, "handle_execute()", holds the shared DDL lock. Returns as "handle_execute()" does.
 */
static int32_t execute_portal(Execute *execute, RoctoSession *session) {
	CommandComplete	   *command_complete;
	PortalSuspended	   *portal_suspended;
	QueryResponseParms  parms;
	EmptyQueryResponse *empty;
	ydb_buffer_t	    portal_subs[8], cursor_subs[5];
	ydb_buffer_t	    null_portal_subs[6], null_cursor_subs[4];
	unsigned int	    data_ret;
	ydb_buffer_t	    routine_buffer, tag_buf, num_parms_buf, parm_buf;
	ydb_buffer_t	    cursor_buffer;
	ydb_string_t	    ci_routine;
	ydb_long_t	    result;
	boolean_t	    canceled = FALSE, limit_lowered = FALSE;
	int64_t		    portal_cursor, portal_complete, rows_sent, limit_parm;
	ydb_long_t	    cursorId;
	long int	    temp_long;
	int32_t		    status, tmp_status, ret = 0;
	int16_t		    num_parms, cur_parm, cur_parm_temp;
	char		    filename[OCTO_PATH_MAX], routine_str[MAX_ROUTINE_LEN + 1]; // Null terminator
	char		    tag_str[INT32_TO_STRING_MAX], num_parms_str[INT16_TO_STRING_MAX];
	char		    cur_parm_str[INT16_TO_STRING_MAX], cursor_str[YDB_MAX_IDENT + 1]; // Null terminator
	SqlStatementType    command_tag;
	SqlStatement	    stmt;

	TRACE(INFO_ENTERING_FUNCTION, "handle_execute");

	// Prepare callback parameters
	memset(&parms, 0, sizeof(QueryResponseParms));
	parms.session = session;
	parms.parm_name = execute->source;
	parms.max_data_to_send = execute->rows_to_return;

	// Set subscripts to access routine on portal: ^session(id, OCTOLIT_BOUND, <name>, OCTOLIT_ROUTINE
	YDB_STRING_TO_BUFFER(config->global_names.session, &portal_subs[0]);
	YDB_STRING_TO_BUFFER(session->session_id->buf_addr, &portal_subs[1]);
	YDB_STRING_TO_BUFFER(OCTOLIT_BOUND, &portal_subs[2]);
	YDB_STRING_TO_BUFFER(execute->source, &portal_subs[3]);
	YDB_STRING_TO_BUFFER(OCTOLIT_ROUTINE, &portal_subs[4]);
	// Retrieve routine from portal
	OCTO_SET_BUFFER(routine_buffer, routine_str);
	/* M: %ydboctosession(id,"bound",<portal>,"routine"), read into the C variable "routine_buffer" */
	status = ydb_get_s(&portal_subs[0], 4, &portal_subs[1], &routine_buffer);
	if (YDB_ERR_LVUNDEF == status) {
		/* The client closed the portal, or its transaction ended, or it never existed */
		ERROR(ERR_ROCTO_NO_SUCH_PORTAL, execute->source);
		return GENERIC_ERROR;
	}
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		return GENERIC_ERROR;
	}
	routine_buffer.buf_addr[routine_buffer.len_used] = '\0';
	/* The below call updates "filename" to be the full path including "routine_name" at the end */
	status = get_full_path_of_generated_m_file(filename, sizeof(filename), &routine_buffer.buf_addr[1]);
	if (status) {
		/* Error message would have already been issued in above function call. Just return non-zero status. */
		return GENERIC_ERROR;
	}
	// Retrieve command tag from portal
	YDB_LITERAL_TO_BUFFER(OCTOLIT_TAG, &portal_subs[4]);
	OCTO_SET_NULL_TERMINATED_BUFFER(tag_buf, tag_str);
	status = ydb_get_s(&portal_subs[0], 4, &portal_subs[1], &tag_buf);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		return GENERIC_ERROR;
	}
	tag_buf.buf_addr[tag_buf.len_used] = '\0';
	temp_long = strtol(tag_buf.buf_addr, NULL, 10);
	if (!STRTOL_VALUE_OUT_OF_RANGE(temp_long) && (0 <= temp_long) && (INT32_MAX >= temp_long)
	    && (invalid_STATEMENT >= temp_long)) {
		command_tag = (int32_t)temp_long;
	} else {
		return GENERIC_ERROR;
	}

	/* DDL may have discarded the plan since the Bind message, which checked it (see "get_bind_replan_routine()").
	 * This process may still have the old routine linked, but its metadata is gone, and it may read a dropped table
	 * or cross reference. This process now holds the shared DDL lock, so the plan cannot be discarded after this, until
	 * "send_result_rows()" has read its metadata and releases the lock.
	 * This also checks a suspended portal, as DDL can run between two of its Execute messages. Its rows are still on the
	 * cursor, but "send_result_rows()" needs the metadata of the plan to send them.
	 */
	status = plan_discarded(&routine_buffer); /* 0 if there is no plan (e.g. SET or SHOW) */
	if (status != 0) {
		/* A new Bind parses the query again, and gets a new plan */
		if (status == 1)
			ERROR(ERR_ROCTO_PORTAL_PLAN_DISCARDED, "");
		/* Else the error was issued in the above call */
		return GENERIC_ERROR;
	}

	/* See how far earlier Execute messages have read the rows of this portal (see "portal_state.c").
	 * M: $GET(%ydboctosession(id,"bound",<portal>,"cursor"),-1), read into the C variable "portal_cursor"
	 *    $GET(%ydboctosession(id,"bound",<portal>,"complete"),-1), read into the C variable "portal_complete"
	 *    $GET(%ydboctosession(id,"bound",<portal>,"rows_sent"),-1), read into the C variable "rows_sent"
	 */
	if ((0 != get_portal_value(session, execute->source, OCTOLIT_CURSOR, &portal_cursor))
	    || (0 != get_portal_value(session, execute->source, OCTOLIT_COMPLETE, &portal_complete))
	    || (0 != get_portal_value(session, execute->source, OCTOLIT_ROWS_SENT, &rows_sent))) {
		return GENERIC_ERROR; /* The error was issued in the above call */
	}

	/* Skip plan execution
	 * a) for query types that don't have any plans (e.g. SET, SHOW, CREATE) OR
	 * b) when the portal is suspended, and has a cursor with the rows that remain OR
	 * c) when the client already got all rows of the portal.
	 */
	if (0 < portal_complete) {
		assert(select_STATEMENT == command_tag);
		parms.data_sent = TRUE; /* As in PostgreSQL, send a CommandComplete with no rows, and no EmptyQueryResponse */
	} else if ((0 != strncmp(routine_buffer.buf_addr, OCTOLIT_NONE, MAX_ROUTINE_LEN)) && (0 > portal_cursor)) {
		boolean_t wrapInTp;

		assert((select_STATEMENT == command_tag) || (insert_STATEMENT == command_tag)
		       || (delete_from_STATEMENT == command_tag) || (update_STATEMENT == command_tag));

		// Fetch number of parameters
		YDB_STRING_TO_BUFFER(OCTOLIT_PARAMETERS, &portal_subs[4]);
		YDB_STRING_TO_BUFFER(OCTOLIT_ALL, &portal_subs[5]);
		OCTO_SET_BUFFER(num_parms_buf, num_parms_str);
		status = ydb_get_s(&portal_subs[0], 5, &portal_subs[1], &num_parms_buf);
		YDB_ERROR_CHECK(status);
		if (YDB_OK != status) {
			return GENERIC_ERROR;
		}
		num_parms_buf.buf_addr[num_parms_buf.len_used] = '\0';
		result = strtol(num_parms_buf.buf_addr, NULL, 10);
		if (!STRTOL_VALUE_OUT_OF_RANGE(result) && (0 <= result) && (INT16_MAX >= result)) {
			num_parms = (int16_t)result;
		} else {
			ERROR(ERR_LIBCALL, "strtol")
			return GENERIC_ERROR;
		}

		// Create a new cursor
		OCTO_SET_BUFFER(cursor_buffer, cursor_str);
		cursorId = create_cursor(&cursor_buffer);

		YDB_STRING_TO_BUFFER(config->global_names.cursor, &cursor_subs[0]);
		YDB_STRING_TO_BUFFER(cursor_buffer.buf_addr, &cursor_subs[1]);
		YDB_STRING_TO_BUFFER(OCTOLIT_PARAMETERS, &cursor_subs[2]);
		YDB_STRING_TO_BUFFER(OCTOLIT_PARAMETERS, &portal_subs[4]);
		YDB_STRING_TO_BUFFER(OCTOLIT_ALL, &portal_subs[5]);
		OCTO_SET_BUFFER(cursor_subs[3], cur_parm_str);
		OCTO_SET_BUFFER(portal_subs[6], cur_parm_str);
		OCTO_MALLOC_NULL_TERMINATED_BUFFER(&parm_buf, OCTO_INIT_BUFFER_LEN);
		/* Subscripts for the NULL bind parameters noted by "handle_bind()": read from
		 * ^session(id, OCTOLIT_BOUND, <name>, OCTOLIT_NULLPARAMETERS, <parameter number>) and copied to
		 * %ydboctocursor(cursorId, OCTOLIT_NULLPARAMETERS, <parameter number>). Both share "cur_parm_str" with the
		 * subscripts above so they always name the current parameter.
		 */
		memcpy(null_portal_subs, portal_subs, sizeof(ydb_buffer_t) * 4);
		YDB_STRING_TO_BUFFER(OCTOLIT_NULLPARAMETERS, &null_portal_subs[4]);
		null_portal_subs[5] = portal_subs[6];
		memcpy(null_cursor_subs, cursor_subs, sizeof(ydb_buffer_t) * 2);
		YDB_STRING_TO_BUFFER(OCTOLIT_NULLPARAMETERS, &null_cursor_subs[2]);
		null_cursor_subs[3] = cursor_subs[3];
		/* Get the number of the parameter that is the LIMIT of the query. There is none for e.g. a UNION (YDBOcto#1226).
		 * M: $GET(%ydboctosession(id,"bound",<portal>,"limitparm"),-1), read into the C variable "limit_parm"
		 */
		if (0 != get_portal_value(session, execute->source, OCTOLIT_LIMITPARM, &limit_parm)) {
			YDB_FREE_BUFFER(&parm_buf);
			return GENERIC_ERROR; /* The error was issued in the above call */
		}
		for (cur_parm = 0; cur_parm < num_parms; cur_parm++) {
			// Get parameter value
			cur_parm_temp = cur_parm + 1;
			// This takes care of cursor_subs[3] as well as these buffers share the same buf_addr
			OCTO_INT16_TO_BUFFER(cur_parm_temp, &portal_subs[6]); // Convert from 0-indexed to 1-indexed
			status = ydb_get_s(&portal_subs[0], 6, &portal_subs[1], &parm_buf);
			if (YDB_ERR_INVSTRLEN == status) {
				EXPAND_YDB_BUFFER_T_ALLOCATION(parm_buf);
				status = ydb_get_s(&portal_subs[0], 6, &portal_subs[1], &parm_buf);
				assert(YDB_ERR_INVSTRLEN != status);
			}
			YDB_ERROR_CHECK(status);
			if (YDB_OK != status) {
				// Only cleanup tree after one or more parameters is set
				if (0 < cur_parm) {
					status = ydb_delete_s(&cursor_subs[0], 1, &cursor_subs[1], YDB_DEL_TREE);
					YDB_ERROR_CHECK(status);
				}
				YDB_FREE_BUFFER(&parm_buf);
				return GENERIC_ERROR;
			}
			parm_buf.buf_addr[parm_buf.len_used] = '\0';
			/* If the Execute message has a row limit (max_data_to_send), lower the LIMIT of the query to it, unless the
			 * query has a lower one. That way, a client that only shows the first rows of a huge table does not wait
			 * until all of them are computed (YDBOcto#1014). "src/parser.y" added a LIMIT to a query without one.
			 *
			 * Only do so for the unnamed portal. A client that names a portal does so to read all of its rows in
			 * batches, e.g. the JDBC driver if a fetch size is set. In that case, compute all rows now. As in
			 * PostgreSQL, the later batches are then from the same run of the query, and do not see later changes.
			 *
			 * A client can also ask for more rows of the unnamed portal, although e.g. the JDBC driver never does. The
			 * query then runs once more, without a lowered LIMIT, and the portal keeps the cursor with all rows. The
			 * client can miss a row, or get one twice, if the two runs do not return the same rows in the same order.
			 * This can happen if the data changes between them, or if the query calls a function that does not always
			 * return the same value, e.g. a random number or the current time.
			 */
			if ((cur_parm_temp == limit_parm) && (0 < parms.max_data_to_send) && (0 > rows_sent)
			    && ('\0' == execute->source[0])) {
				temp_long = strtol(parm_buf.buf_addr, NULL, 10);
				if (temp_long > parms.max_data_to_send) {
					parm_buf.len_used
					    = snprintf(parm_buf.buf_addr, parm_buf.len_alloc, "%d", parms.max_data_to_send);
					assert(parm_buf.len_used <= parm_buf.len_alloc);
					limit_lowered = TRUE;
				}
			}
			// Store parameter value on cursor
			// M: SET %ydboctocursor(cursorId,"parameters",cur_parm_temp)=<value in parm_buf>
			OCTO_INT16_TO_BUFFER(cur_parm_temp, &cursor_subs[3]); // Convert from 0-indexed to 1-indexed
			status = ydb_set_s(&cursor_subs[0], 3, &cursor_subs[1], &parm_buf);
			YDB_ERROR_CHECK(status);
			if (YDB_OK != status) {
				// Only cleanup tree after one or more parameters is set
				if (0 < cur_parm) {
					status = ydb_delete_s(&cursor_subs[0], 1, &cursor_subs[1], YDB_DEL_TREE);
					YDB_ERROR_CHECK(status);
				}
				YDB_FREE_BUFFER(&parm_buf);
				return GENERIC_ERROR;
			}
			/* If the value is NULL (e.g. from JDBC "setNull()"), note that on the cursor. C code cannot set the
			 * parameter itself to $ZYSQLNULL, so "run^%ydboctoselect" does that before the query runs (YDBOcto#1127).
			 */
			null_portal_subs[5].len_used = portal_subs[6].len_used;
			null_cursor_subs[3].len_used = cursor_subs[3].len_used;
			status = ydb_data_s(&null_portal_subs[0], 5, &null_portal_subs[1], &data_ret);
			YDB_ERROR_CHECK(status);
			if ((YDB_OK == status) && data_ret) {
				status = ydb_set_s(&null_cursor_subs[0], 3, &null_cursor_subs[1], NULL);
				YDB_ERROR_CHECK(status);
			}
			if (YDB_OK != status) {
				status = ydb_delete_s(&cursor_subs[0], 1, &cursor_subs[1], YDB_DEL_TREE);
				YDB_ERROR_CHECK(status);
				YDB_FREE_BUFFER(&parm_buf);
				return GENERIC_ERROR;
			}
		}
		YDB_FREE_BUFFER(&parm_buf);
		// Prepare call-in interface to execute query
		ci_routine.address = routine_buffer.buf_addr;
		ci_routine.length = routine_buffer.len_used;
		/* Currently read-only queries are not wrapped in TP and read-write queries are wrapped in TP. */
		wrapInTp = (select_STATEMENT != command_tag);
		/* Run the target routine, unless a CancelRequest that arrived before it runs (for example while the query was
		 * parsed or its plan generated for the Parse message) canceled the query. In that case, set "%ydboctoCancel"
		 * instead (as "run^%ydboctoCleanup" does for a canceled query) so that "is_query_canceled()" below reports the
		 * query as canceled. See "cancel_signal_handler()" in "rocto.c" for why the M code would not see it.
		 */
		if (ctrlc_pressed) {
			ydb_buffer_t ydbocto_cancel, cancel_value;

			YDB_LITERAL_TO_BUFFER(OCTOLIT_YDBOCTOCANCEL, &ydbocto_cancel);
			YDB_LITERAL_TO_BUFFER("1", &cancel_value);
			status = ydb_set_s(&ydbocto_cancel, 0, NULL, &cancel_value);
		} else {
			ydb_string_t plan_file;

			/* This process holds the shared DDL lock (see "handle_execute()"). An automatic index build in the plan
			 * releases it while it builds, then retakes it with this timeout, in seconds. If DDL discarded the plan
			 * meanwhile, the build stops the query with an error, as the plan file has no metadata any more (see
			 * "autoBuild^%ydboctoLock").
			 */
			plan_file.address = filename;
			plan_file.length = strlen(filename);
			status = ydb_ci("_ydboctoselect", cursorId, &ci_routine, (ydb_int_t)wrapInTp,
					(ydb_int_t)(TIMEOUT_DDL_EXCLUSIVELOCK / TIMEOUT_1_SEC), &plan_file);
		}
		YDB_ERROR_CHECK(status);
		if (YDB_OK != status) {
			/* An M error may have cut off an automatic index build. Release its build lock, which this rocto process
			 * would else hold until the connection ends, so that DDL on the table would fail meanwhile.
			 */
			end_auto_build();
			// Cleanup cursor parameters
			status = ydb_delete_s(&cursor_subs[0], 1, &cursor_subs[1], YDB_DEL_TREE);
			YDB_ERROR_CHECK(status);
			return GENERIC_ERROR;
		}
		// Check for cancel requests
		if (config->is_rocto) {
			canceled = is_query_canceled(&handle_query_response);
			if (canceled) {
				// Cleanup cursor parameters
				status = ydb_delete_s(&cursor_subs[0], 1, &cursor_subs[1], YDB_DEL_TREE);
				YDB_ERROR_CHECK(status);
				return QUERY_CANCELED;
			}
		}
		stmt.type = command_tag; /* needed by "handle_query_response" to know which message to handle */
		status = handle_query_response(&stmt, cursorId, (void *)&parms, filename, PSQL_Execute);
		tmp_status = status; // Store status so it doesn't get overwritten by result of ydb_delete_s
		if ((PORTAL_SUSPENDED == status) && !limit_lowered) {
			/* Keep the cursor, with all rows of the query, for later Execute messages of this portal.
			 * M: SET %ydboctosession(id,"bound",<portal>,"cursor")=cursorId
			 */
			if (0 != set_portal_value(session, execute->source, OCTOLIT_CURSOR, cursorId)) {
				return GENERIC_ERROR;
			}
		} else {
			// Cleanup cursor parameters
			status = ydb_delete_s(&cursor_subs[0], 1, &cursor_subs[1], YDB_DEL_TREE);
			YDB_ERROR_CHECK(status);
			if (YDB_OK != status)
				return GENERIC_ERROR;
			else
				status = tmp_status;
		}
	} else if (0 <= portal_cursor) {
		// A PortalSuspended message was previously issued, and the portal still has its cursor. So send the next rows.
		status = send_result_rows(portal_cursor, &parms, filename, NULL);
		/* M: KILL %ydboctocursor(portal_cursor),%ydboctosession(id,"bound",<portal>,"cursor") */
		if ((0 == status) && (0 != drop_portal_cursor(session, execute->source))) {
			return GENERIC_ERROR;
		}
	} else {
		switch (command_tag) {
		case show_STATEMENT:
		case set_STATEMENT:
			stmt.type = command_tag;
			status = handle_query_response(&stmt, -1, (void *)&parms, filename, PSQL_Execute); /* There is no cursor */
			parms.data_sent = TRUE; /* to avoid sending EmptyQueryResponse message */
			break;
		case commit_STATEMENT:
		case rollback_STATEMENT:
			change_transaction_state(command_tag);
			/* Delete %ydboctocursor(...) of each %ydboctosession(id,"bound",<portal>,"cursor"), and all portals */
			if (0 != drop_all_portals(session)) {
				return GENERIC_ERROR; /* The error was issued in the above call */
			}
			parms.data_sent = TRUE; /* to avoid sending EmptyQueryResponse message */
			break;
		case begin_STATEMENT:
			change_transaction_state(command_tag);
			parms.data_sent = TRUE; /* to avoid sending EmptyQueryResponse message */
			break;
		default:
			parms.data_sent = FALSE;
			break;
		}
	}

	/* The statement has run. "send_result_rows()" released the lock already, but e.g. an INSERT does not call it. */
	release_shared_ddl_lock();
	if (0 == status) { // No errors, all rows sent
		/* We are done sending all rows but we did not go through "run_query()" (because this is an extended query
		 * and we went through only the early part of "run_query()" for the Parse message, but not for the Bind,
		 * Describe and Execute messages) and so we did not log the INFO_EXECUTION_DONE message so do that now.
		 */
		LOG_LOCAL_ONLY(INFO, INFO_EXECUTION_DONE, "");
		/* M: SET:command_tag=select_STATEMENT %ydboctosession(id,"bound",<portal>,"complete")=1 */
		if ((select_STATEMENT == command_tag)
		    && (0 != set_portal_value(session, execute->source, OCTOLIT_COMPLETE, TRUE))) {
			return GENERIC_ERROR;
		}
		command_complete = make_command_complete(command_tag, parms.row_count);
		if (NULL != command_complete) {
			ret = send_message(session, (BaseMessage *)(&command_complete->type));
			free(command_complete);
		}
		if (SOCK_OP_SHUTDOWN == ret) {
			return ret;
		}
	} else if (PORTAL_SUSPENDED == status) { // As many rows sent as the row limit allows, so more may remain
		portal_suspended = make_portal_suspended();
		assert(NULL != portal_suspended);
		ret = send_message(session, (BaseMessage *)(&portal_suspended->type));
		free(portal_suspended);
		if (SOCK_OP_SHUTDOWN == ret) {
			return ret;
		}
	} else { // Error occurred
		return status;
	}
	if (!parms.data_sent) {
		empty = make_empty_query_response();
		ret = send_message(session, (BaseMessage *)(&empty->type));
		free(empty);
	}
	return ret;
}

/* Handle an Execute message: run the portal it names, while this process holds the shared DDL lock.
 *
 * "run_query()" takes the same lock, ^%ydboctoocto("ddl",<pid>), for a query sent with the simple query protocol, and for
 * the Parse message of the extended one. It releases it when the Parse ends. Without the lock here, DDL could run while
 * the query of an Execute message runs (YDBOcto#1214). It could discard the plan, and its metadata that
 * "send_result_rows()" reads, or kill a cross reference that the plan reads, which would return only some of the rows.
 * The lock is taken for each Execute message. It is released once the statement has run, before its rows or its
 * CommandComplete message are sent, so a client that reads slowly does not block DDL. After an error, it is released here.
 * Returns 0 on success, GENERIC_ERROR, QUERY_CANCELED, or a "send_message()" status.
 */
int32_t handle_execute(Execute *execute, RoctoSession *session) {
	ydb_buffer_t query_lock[3];
	char	     pid_buffer[INT64_TO_STRING_MAX];
	int32_t	     status, lock_status;

	init_shared_ddl_lock(query_lock, pid_buffer);

	/* Wait as long as "run_query()" does. A timeout means that DDL held the exclusive lock throughout. */
	status = ydb_lock_incr_s(TIMEOUT_DDL_EXCLUSIVELOCK, &query_lock[0], 2, &query_lock[1]);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		/* The error is issued, which sends an ErrorResponse. The client then skips to the Sync message. */
		return GENERIC_ERROR;
	}

	/* Do not let a slow client block this process while it holds the shared DDL lock (see "hold_messages()") */
	hold_messages();
	status = execute_portal(execute, session);
	if ((GENERIC_ERROR == status) || (QUERY_CANCELED == status)) {
		/* M: KILL %ydboctocursor(%ydboctosession(id,"bound",<portal>,"cursor"))
		 *    KILL %ydboctosession(id,"bound",<portal>,"cursor")
		 */
		drop_portal_cursor(session, execute->source); // An error in it was issued in the call
	}

	/* Release the lock even if the Execute failed. If "execute_portal()" released it, or an automatic index build could
	 * not retake it, this process holds none. Releasing a lock that is not held does nothing.
	 */
	lock_status = ydb_lock_decr_s(&query_lock[0], 2, &query_lock[1]);
	YDB_ERROR_CHECK(lock_status);
	stop_holding_messages();
	return status;
}
