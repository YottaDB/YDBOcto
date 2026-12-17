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

#include <string.h>

#include "octo.h"
#include "octo_types.h"

/* Set up the state that "parse_stored_statement()" needs
 *
 * Clears "parse_context", allocates "memory_chunks", and creates the cursor of the parse. "cursor_buffer"
 * (INT64_TO_STRING_MAX bytes) gets its id, and "cursor_ydb_buff" points to it.
 * Once done with the parsed statement, the caller frees "memory_chunks" (OCTO_CFREE), and deletes the local variables of
 * the cursor (DELETE_QUERY_PARAMETER_CURSOR_LVN).
 * Returns 0 on success, or 1 on failure (an ERROR will already have been issued). "memory_chunks" is then freed again.
 */
int init_stored_statement_parse(ParseContext *parse_context, ydb_buffer_t *cursor_ydb_buff, char *cursor_buffer) {
	ydb_buffer_t schema_global;
	ydb_long_t   cursor_id;

	memset(parse_context, 0, sizeof(*parse_context));
	memory_chunks = alloc_chunk(MEMORY_CHUNK_SIZE);
	YDB_STRING_TO_BUFFER(config->global_names.schema, &schema_global);
	cursor_ydb_buff->buf_addr = cursor_buffer;
	cursor_ydb_buff->len_alloc = INT64_TO_STRING_MAX;
	cursor_ydb_buff->len_used = 0;
	cursor_id = create_cursor(&schema_global, cursor_ydb_buff);
	if (0 > cursor_id) {
		/* No cursor, so no parse. The error was issued already. */
		OCTO_CFREE(memory_chunks);
		return 1;
	}

	parse_context->cursorId = cursor_id;
	parse_context->cursorIdString = cursor_ydb_buff->buf_addr;
	return 0;
}

/* Parse a statement that was read from the catalog
 *
 * The caller copied the stored text of a CREATE statement to the start of "input_buffer_combined", e.g. with
 * "get_table_or_view_text_definition()", and set up "parse_context" with "init_stored_statement_parse()".
 * The text is the only statement in the buffer, so the previous statement is taken to end at its start. Then "yyerror()"
 * shows the stored text from its first character, and "cur_input_index - old_input_index" is its length.
 * Returns the parsed statement, or NULL on failure (an ERROR will already have been issued).
 */
SqlStatement *parse_stored_statement(ParseContext *parse_context) {
	SqlStatement *result;
	int	      status;

	old_input_index = 0;
	old_input_line_num = 0;
	old_input_line_begin = input_buffer_combined;

	/* Kill the view cache of the previous statement */
	INIT_VIEW_CACHE_FOR_CURRENT_QUERY(config->global_names.loadedschemas, status);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		/* The cache cannot be reset. The error was issued just above. */
		return NULL;
	}

	result = parse_line(parse_context);
	if (NULL == result)
		INFO(INFO_RETURNING_FAILURE, "parse_line");
	return result;
}
