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

#include <assert.h>
#include <string.h>

#include "octo.h"
#include "octo_types.h"

/* Returns a newly "octo_cmalloc"ed, NUL-terminated copy of the current SQL statement's source text spanned by
 * "loc" (a "SqlStatement.loc", set by Bison's "%locations" tracking -- see "src/lexer.l"'s "YY_USER_ACTION" for
 * how "first_line"/"first_column"/"last_line"/"last_column" are computed).
 *
 * "loc"'s line/column numbers are relative to the start of the CURRENT query. So this walks from
 * "old_input_line_begin", byte by byte, using the exact same per-byte line/column counting rule the
 * lexer itself uses, to find the byte offsets matching "loc"'s start and (exclusive) end.
 *
 * Used only by CREATE INDEX's expression-column routine naming, a rare DDL operation, so this always re-walks
 * from "old_input_line_begin" rather than reusing "yyerror.c"'s incremental-line-tracking optimization -- not
 * worth the extra bookkeeping for how infrequently this runs.
 */
char *get_source_text_for_loc(struct YYLTYPE *loc) {
	char	 *c;
	int	  line, column;
	long	  start_offset, end_offset;
	boolean_t have_start;
	long	  len;
	char	 *out;

	/* "loc"'s line/column are both 0-based relative to "old_input_line_begin" (see "src/lexer.l"'s
	 * "YY_USER_ACTION"/"LEADING_SPACE_FINISH": the current query's first "YYLTYPE" starts at {0,0,0,0}, and a
	 * newline resets the column to 1 -- so line 0 always starts at column 0, every other line starts at column
	 * 1). "column" is a plain 0-based byte offset within its line, not a codepoint count -- matching that
	 * (rather than being UTF-8-aware) is what keeps this walk's notion of position identical to the lexer's,
	 * regardless of what it "really" means visually.
	 */
	line = 0;
	column = 0;
	start_offset = -1;
	have_start = FALSE;
	for (c = old_input_line_begin;; c++) {
		if (!have_start && line == loc->first_line && column == loc->first_column) {
			start_offset = c - old_input_line_begin;
			have_start = TRUE;
		}
		if (have_start && line == loc->last_line && column == loc->last_column) {
			end_offset = c - old_input_line_begin;
			break;
		}
		assert('\0' != *c); /* "loc" must lie within the buffer walked so far */
		if ('\n' == *c) {
			line++;
			column = 1;
		} else {
			column++;
		}
	}
	assert(end_offset >= start_offset);
	len = end_offset - start_offset;
	out = octo_cmalloc(memory_chunks, len + 1);
	memcpy(out, old_input_line_begin + start_offset, len);
	out[len] = '\0';
	return out;
}
