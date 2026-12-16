/****************************************************************
 *								*
 * Copyright (c) 2026 YottaDB LLC and/or its subsidiaries.	*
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

#include <libyottadb.h>

#include "octo.h"
#include "octo_types.h"
#include "message_formats.h"
#include "rocto.h"

/* Free everything "get_bind_replan_routine()" allocated */
#define CLEANUP_BIND_REPLAN_ROUTINE()                  \
	{                                              \
		free(parse_context.types);             \
		free(parse_context.is_bind_parm);      \
		free(parse_context.bind_parm_numbers); \
		free(bind_parm_values);                \
		free(parse_context_array);             \
		YDB_FREE_BUFFER(&sql_expression);      \
	}

/* Test if DDL discarded the plan "routine" (e.g. "%ydboctoP...").
 *
 * The plan is discarded if its "output_key" metadata node is gone, as "emit_physical_or_xref_plan()" checks before it
 * reuses a plan.
 * Returns 1 if the plan was discarded, 0 if not or for OCTOLIT_NONE, and -1 on error (already issued).
 */
int32_t plan_discarded(ydb_buffer_t *routine) {
	ydb_buffer_t varname, subs[3];
	char	     filename[OCTO_PATH_MAX], routine_str[MAX_ROUTINE_LEN + 1];
	unsigned int data_ret;
	int	     status;

	if (0 == strncmp(routine->buf_addr, OCTOLIT_NONE, MAX_ROUTINE_LEN)) {
		/* A statement with no plan (e.g. SET or SHOW) */
		return 0;
	}
	assert(routine->len_used <= MAX_ROUTINE_LEN);
	memcpy(routine_str, routine->buf_addr, routine->len_used);
	routine_str[routine->len_used] = '\0';

	/* The below call updates "filename" to be the full path including the routine name (without its "%") at the end */
	if (get_full_path_of_generated_m_file(filename, sizeof(filename), &routine_str[1])) {
		/* The error was issued in the above call */
		return -1;
	}

	// $DATA(^%ydboctoocto("plan_metadata",<filename>,"output_key"))
	YDB_STRING_TO_BUFFER(config->global_names.octo, &varname);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_PLAN_METADATA, &subs[0]);
	YDB_STRING_TO_BUFFER(filename, &subs[1]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_OUTPUT_KEY, &subs[2]);
	status = ydb_data_s(&varname, 3, subs, &data_ret);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		/* The error was issued above */
		return -1;
	}
	return (0 == data_ret) ? 1 : 0;
}

/* Test if a table that the plan "routine" reads started a new index generation since the plan was generated.
 *
 * E.g. a statement prepared while a CREATE INDEX built a cross reference of its table got a plan that scans the table. The
 * end of the build started a new generation, but discarded no plan (see "indexGenChanged^%ydboctoDiscard").
 * Returns 1 if a generation changed, 0 if not or for OCTOLIT_NONE, and -1 on error (already issued).
 */
static int32_t plan_index_gen_changed(ydb_buffer_t *routine) {
	char	     filename[OCTO_PATH_MAX], routine_str[MAX_ROUTINE_LEN + 1];
	ydb_string_t ci_filename;
	ydb_int_t    changed;
	int32_t	     status;

	if (0 == strncmp(routine->buf_addr, OCTOLIT_NONE, MAX_ROUTINE_LEN)) {
		/* A statement with no plan (e.g. SET or SHOW) */
		return 0;
	}
	assert(routine->len_used <= MAX_ROUTINE_LEN);
	memcpy(routine_str, routine->buf_addr, routine->len_used);
	routine_str[routine->len_used] = '\0';

	/* The below call updates "filename" to be the full path including the routine name (without its "%") at the end */
	if (get_full_path_of_generated_m_file(filename, sizeof(filename), &routine_str[1])) {
		/* The error was issued in the above call */
		return -1;
	}

	ci_filename.address = filename;
	ci_filename.length = strlen(filename);
	status = ydb_ci("_ydboctoIndexGenChanged", &changed, &ci_filename);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		/* The error was issued above */
		return -1;
	}
	return changed ? 1 : 0;
}

/* Test if the plan "new_routine" returns the same columns as the plan "old_routine", which DDL discarded.
 *
 * A client may have described the prepared statement (a Describe message) for the plan of its Parse message. A new parse
 * at Bind may return other columns, e.g. after DROP TABLE and CREATE TABLE of a table that "SELECT *" reads. The client
 * would then decode the rows wrongly. So issue ERR_ROCTO_PLAN_RESULT_TYPE_CHANGED, as PostgreSQL does.
 * "sameColumns^%ydboctoDiscard" compares the columns.
 * Returns 0 if the columns are the same or unknown, and -1 if they differ or on error (already issued).
 */
static int32_t check_result_columns(char *old_routine, char *new_routine) {
	char	     old_filename[OCTO_PATH_MAX], new_filename[OCTO_PATH_MAX];
	ydb_string_t ci_old_filename, ci_new_filename;
	ydb_int_t    same;
	int32_t	     status;

	/* The below calls update each file name to be the full path including the routine name (without its "%") */
	if (get_full_path_of_generated_m_file(old_filename, sizeof(old_filename), &old_routine[1])
	    || get_full_path_of_generated_m_file(new_filename, sizeof(new_filename), &new_routine[1])) {
		/* The error was issued in the above calls */
		return -1;
	}

	ci_old_filename.address = old_filename;
	ci_old_filename.length = strlen(old_filename);
	ci_new_filename.address = new_filename;
	ci_new_filename.length = strlen(new_filename);
	status = ydb_ci("_ydboctoSameColumns", &same, &ci_old_filename, &ci_new_filename);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		/* The error was issued above */
		return -1;
	}
	if (!same) {
		/* The client would decode the rows of the new plan with the columns of the old one */
		ERROR(ERR_ROCTO_PLAN_RESULT_TYPE_CHANGED, "");
		return -1;
	}
	return 0;
}

/* Return the plan for a Bind message, if it differs from the plan of the Parse message.
 *
 * Called by "handle_bind()" once the values of the Bind message are known. "routine_buf" holds the plan from the Parse
 * message. The query is parsed again in two cases (see "store_bind_replan_info()"):
 *   1. Its plan depends on the values of bind parameters (YDBOcto#1158), as described below.
 *   2. DDL discarded its plan since the Parse message, e.g. a CREATE INDEX that builds a cross reference of its table.
 *      The plan of the new parse is right for the tables and indexes that exist now. It has a new name if the DDL
 *      started a new index generation of a table (see "hash_canonical_query()").
 *   3. A table that its plan reads started a new index generation since the plan was generated, e.g. the statement was
 *      prepared while a CREATE INDEX built a cross reference of the table, and the build has ended since. The plan of
 *      the new parse reads the new index.
 * A query whose plan depends on the values of bind parameters (see "plan_depends_on_bind_values" in "ParseContext") was
 * parsed for the Parse message without knowing those values, and got the plan that is right for any value.
 * "store_bind_replan_info()" stored the data types of the Parse message for such a query. Here, the query is parsed again
 * exactly as "handle_parse()" did, but with the bound values in "parse_context.bind_parm_values", so each optimization
 * that depends on a value can pick the plan for it. Any future such optimization works the same way.
 *
 * Currently the only such optimization is a LIKE or ILIKE whose pattern is a bind parameter (e.g. "col LIKE $1").
 * "get_like_prefix_operation()" classifies the value of $1 exactly as it does a literal pattern:
 *	'PAT'		 : "=", like a literal 'PAT' that "regex_has_no_special_characters()" converts
 *	'PAT%'		 : walk the cross reference over 'PAT', no LIKE check
 *	'PAT%ENT'	 : walk the cross reference over 'PAT', check the LIKE
 *	'%PAT', '', NULL : table scan, no cross reference built
 * For an ILIKE pattern the prefix ends at the first letter ('12%' walks over '12', 'pat%' is a table scan).
 * The bound value is not part of the plan hash, so all values of the same shape share one plan: the parse generates it
 * once and finds it on later Bind messages.
 *
 * Returns
 *	0 if the plan of the Parse message is used ("routine_buf" is untouched),
 *	1 if "routine_buf" was set to the plan of a new parse,
 *	-1 on error.
 */
int32_t get_bind_replan_routine(Bind *bind, RoctoSession *session, ydb_buffer_t *routine_buf) {
	QueryResponseParms response_parms;
	ParseContext	   parse_context;
	BindParmValue	  *bind_parm_values;
	ydb_buffer_t	   statement_subs[6], cursor_subs[2], sql_expression, value_buffer;
	char		   parm_num_str[INT16_TO_STRING_MAX], value_str[INT32_TO_STRING_MAX];
	char		   cursor_str[INT64_TO_STRING_MAX];
	char		   parse_routine[MAX_ROUTINE_LEN + 1], new_routine[MAX_ROUTINE_LEN + 1];
	int32_t		   status, discarded, *parse_context_array, cur_type;
	int16_t		   cur_parm;
	unsigned int	   data_ret;

	/* Test if DDL discarded the plan of the Parse message. Only then may the new parse return other columns.
	 * This process does not hold the shared DDL lock yet, so DDL can still discard the plan after this. It is tested again
	 * after the new parse below. If there is no new parse, "handle_execute()" tests it.
	 */
	discarded = plan_discarded(routine_buf);
	if (-1 == discarded) {
		/* The error was issued in the above call */
		return -1;
	}

	YDB_STRING_TO_BUFFER(config->global_names.session, &statement_subs[0]);
	YDB_STRING_TO_BUFFER(session->session_id->buf_addr, &statement_subs[1]);
	YDB_STRING_TO_BUFFER(OCTOLIT_PREPARED, &statement_subs[2]);
	YDB_STRING_TO_BUFFER(bind->source, &statement_subs[3]);
	YDB_STRING_TO_BUFFER(OCTOLIT_BINDVALUEPLAN, &statement_subs[4]);
	// $DATA(%ydboctosession(id,"prepared",<name>,"bindvalueplan")) (see "store_bind_replan_info()")
	status = ydb_data_s(&statement_subs[0], 4, &statement_subs[1], &data_ret);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		return -1;
	}
	if (0 == data_ret) {
		/* The plan does not depend on the bound values. The plan from the Parse message is right for any value, unless
		 * DDL discarded it, or a table that it reads started a new index generation since it was generated.
		 */
		if (!discarded) {
			int32_t changed;

			changed = plan_index_gen_changed(routine_buf);
			if (-1 == changed) {
				/* The error was issued in the above call */
				return -1;
			}
			if (!changed) {
				/* The plan of the Parse message is still the plan of the query */
				return 0;
			}
		}
	} else {
		/* The query has at least one bind parameter (whose value the plan depends on), and "handle_bind()" already
		 * checked that the Bind message has one value per bind parameter.
		 */
		assert(0 < bind->num_parms);
	}
	YDB_STRING_TO_BUFFER(OCTOLIT_PARSETYPES, &statement_subs[4]);

	memset(&parse_context, 0, sizeof(ParseContext));
	parse_context_array = (int32_t *)calloc((INT16_MAX * 2), sizeof(int32_t));
	YDB_MALLOC_BUFFER(&sql_expression, OCTO_INIT_BUFFER_LEN);

	/* The bound values, for the optimizations that depend on them (e.g. "get_like_prefix_operation()"). A binary format
	 * value is converted to text later ("copy_binary_parameter()"), so its bytes here may not be the text of the value:
	 * leave it NULL like an SQL NULL.
	 */
	bind_parm_values = (BindParmValue *)calloc(bind->num_parms, sizeof(BindParmValue));
	for (cur_parm = 0; cur_parm < bind->num_parms; cur_parm++) {
		BindParm *parm;
		int16_t	  format_code;

		parm = &bind->parms[cur_parm];
		if (0 == bind->num_parm_format_codes) {
			format_code = TEXT_FORMAT;
		} else if (1 == bind->num_parm_format_codes) {
			format_code = bind->parm_format_codes[0];
		} else {
			format_code = bind->parm_format_codes[cur_parm];
		}
		if ((PSQL_NULL != parm->length) && (TEXT_FORMAT == format_code)) {
			bind_parm_values[cur_parm].value = (const char *)parm->value;
			bind_parm_values[cur_parm].length = parm->length;
		}
	}

	// The query of the Parse message: SET sql_expression=%ydboctosession(id,"prepared",<name>)
	status = ydb_get_s(&statement_subs[0], 3, &statement_subs[1], &sql_expression);
	if (YDB_ERR_INVSTRLEN == status) {
		EXPAND_YDB_BUFFER_T_ALLOCATION(sql_expression);
		status = ydb_get_s(&statement_subs[0], 3, &statement_subs[1], &sql_expression);
		assert(YDB_ERR_INVSTRLEN != status);
	}
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		CLEANUP_BIND_REPLAN_ROUTINE();
		return -1;
	}
	COPY_QUERY_TO_INPUT_BUFFER(sql_expression.buf_addr, (int)sql_expression.len_used, NEWLINE_NEEDED_FALSE);

	/* The data types of the Parse message (see "store_bind_replan_info()"):
	 *	SET num=%ydboctosession(id,"prepared",<name>,"parsetypes")
	 *	FOR i=1:1:num SET types(i)=%ydboctosession(id,"prepared",<name>,"parsetypes",i)
	 */
	OCTO_SET_BUFFER(value_buffer, value_str);
	status = ydb_get_s(&statement_subs[0], 4, &statement_subs[1], &value_buffer);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		CLEANUP_BIND_REPLAN_ROUTINE();
		return -1;
	}
	value_buffer.buf_addr[value_buffer.len_used] = '\0';
	parse_context.num_bind_parm_types = (int16_t)strtol(value_buffer.buf_addr, NULL, 10);
	parse_context.types_size = ((0 < parse_context.num_bind_parm_types) ? parse_context.num_bind_parm_types : 8);
	parse_context.types = (PSQL_TypeOid *)calloc(parse_context.types_size, sizeof(PSQL_TypeOid));
	OCTO_SET_BUFFER(statement_subs[5], parm_num_str);
	for (cur_type = 0; cur_type < parse_context.num_bind_parm_types; cur_type++) {
		OCTO_INT16_TO_BUFFER((int16_t)(cur_type + 1), &statement_subs[5]);
		status = ydb_get_s(&statement_subs[0], 5, &statement_subs[1], &value_buffer);
		YDB_ERROR_CHECK(status);
		if (YDB_OK != status) {
			CLEANUP_BIND_REPLAN_ROUTINE();
			return -1;
		}
		value_buffer.buf_addr[value_buffer.len_used] = '\0';
		parse_context.types[cur_type] = (PSQL_TypeOid)strtol(value_buffer.buf_addr, NULL, 10);
	}

	// Parse the query again, as "handle_parse()" did, but with the bound values
	parse_context.is_extended_query = TRUE;
	parse_context.parm_start = &parse_context_array[0];
	parse_context.parm_end = &parse_context_array[INT16_MAX];
	parse_context.is_bind_parm_size = 8;
	parse_context.is_bind_parm = (boolean_t *)calloc(parse_context.is_bind_parm_size, sizeof(boolean_t));
	parse_context.bind_parm_values = bind_parm_values;
	parse_context.num_bind_parm_values = bind->num_parms;
	/* Keep the cursor until the plan name is copied below, as "handle_parse()" does. It is deleted right after. */
	parse_context.skip_cursor_cleanup = TRUE;
	response_parms.session = session;
	response_parms.parm_name = bind->source;
	/* With PSQL_Parse, "run_query()" parses the query and generates its plan (or finds it, if it already exists), but does
	 * not run it. All this function needs from it is the name of that plan, in "parse_context.routine".
	 */
	hold_messages();
	status = run_query(&handle_query_response, (void *)&response_parms, PSQL_Parse, &parse_context);
	send_held_messages();
	if (0 != status) {
		/* The same query parsed fine for the Parse message, but something it uses can have changed since then (e.g.
		 * another connection dropped the table). The error was already issued.
		 */
		CLEANUP_BIND_REPLAN_ROUTINE();
		return -1;
	}

	/* The cursor holds the literal parameters of this parse. They are the same as those stored on the portal (same query
	 * text, so same numbering). Only the plan name is needed, so delete the cursor.
	 */
	// KILL %ydboctocursor(cursorId)
	snprintf(cursor_str, sizeof(cursor_str), "%ld", parse_context.cursorId);
	YDB_STRING_TO_BUFFER(config->global_names.cursor, &cursor_subs[0]);
	YDB_STRING_TO_BUFFER(cursor_str, &cursor_subs[1]);
	status = ydb_delete_s(&cursor_subs[0], 1, &cursor_subs[1], YDB_DEL_TREE);
	YDB_ERROR_CHECK(status);

	CLEANUP_BIND_REPLAN_ROUTINE();
	if (YDB_OK != status) {
		/* The error was issued above */
		return -1;
	}

	/* Fail the Bind if DDL discarded the plan of the Parse message, and the new plan returns other columns. A plan that
	 * depends on the bound values differs from that of the Parse message, but returns the same columns, unless DDL
	 * changed a table since.
	 */
	assert((MAX_ROUTINE_LEN >= routine_buf->len_used) && (MAX_ROUTINE_LEN <= routine_buf->len_alloc));
	memcpy(parse_routine, routine_buf->buf_addr, routine_buf->len_used);
	parse_routine[routine_buf->len_used] = '\0';
	memcpy(new_routine, parse_context.routine, MAX_ROUTINE_LEN);
	new_routine[MAX_ROUTINE_LEN] = '\0';
	if (strcmp(parse_routine, new_routine) != 0) {
		if (!discarded) {
			/* Test again if DDL discarded the plan, as it may have done so after the first test, while this process
			 * did not yet hold the shared DDL lock that "run_query()" takes. Else the columns would go unchecked.
			 */
			discarded = plan_discarded(routine_buf);
			if (discarded == -1)
				return -1; /* The error was issued in the above call */
		}
		if (discarded && check_result_columns(parse_routine, new_routine) != 0)
			return -1; /* The error was issued in the above call */
	}
	memcpy(routine_buf->buf_addr, new_routine, MAX_ROUTINE_LEN);
	routine_buf->len_used = MAX_ROUTINE_LEN;

	/* A plan that DDL discarded is gone for good, and one of an old index generation is no longer the plan of the query.
	 * So store the new plan on the prepared statement too, unless the plan depends on the bound values. Else each later
	 * Bind would parse the query again.
	 *	SET %ydboctosession(id,"prepared",<name>,"routine")=<plan of the new parse>
	 */
	if (0 == data_ret) {
		YDB_LITERAL_TO_BUFFER(OCTOLIT_ROUTINE, &statement_subs[4]);
		status = ydb_set_s(&statement_subs[0], 4, &statement_subs[1], routine_buf);
		YDB_ERROR_CHECK(status);
		if (YDB_OK != status) {
			/* The error was issued above */
			return -1;
		}
	}
	return 1;
}
