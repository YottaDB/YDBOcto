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

#include <assert.h>
#include <stdio.h>

#include "octo.h"

/* Create a cursor: assign the next cursor id of this process
 *
 * The id is only used as a subscript of the local variable %ydboctocursor, so it only has to be unique in this process.
 * A rocto server process inherits both this counter and its local variables from the listener, so its ids stay unique too.
 * Returns the id, and stores it as a null-terminated string in "cursor_buffer", which needs room for INT64_TO_STRING_MAX bytes.
 */
ydb_long_t create_cursor(ydb_buffer_t *cursor_buffer) {
	static ydb_long_t cursor_id = 0;

	cursor_id++;
	cursor_buffer->len_used = snprintf(cursor_buffer->buf_addr, cursor_buffer->len_alloc, "%ld", cursor_id);
	assert(cursor_buffer->len_used < cursor_buffer->len_alloc);

	return cursor_id;
}
