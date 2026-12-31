%{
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
#include <ctype.h>
#include <assert.h>

#include "octo.h"
#include "octo_types.h"
#include "parser.h"
#include "memory_chunk.h"

/* Reads 1 byte of input per invocation.
 *
 * The scanner always reads one character past the token it matches. A newline that ends a backslash command, e.g. `\d` (see
 * END_BACKSLASH_COMMAND) must not wait for the user to enter another line, so report the end of input there instead. That only
 * ends the match of the newline: "eof_hit" stays unset. A newline inside a quoted name or a C-style comment does not end the
 * command, hence the check of the start condition.
 *
 * "yyextra" is TRUE once the scanner has matched a backslash command other than `\q`. "yylex_init()" clears it before each query.
 */
#define YY_INPUT(buf, result, max_size)								\
	if (yyextra && ((INITIAL == YY_START) || (COMMENT == YY_START))				\
	    && ('\n' == input_buffer_combined[cur_input_index - 1])) {				\
		result = 0;									\
	} else {										\
		result = get_input(buf, max_size);						\
	}

#define YY_USER_ACTION							\
	yylloc->first_line = yylloc->last_line;				\
	yylloc->first_column = yylloc->last_column;			\
	for (int i = 0; yytext[i] != '\0'; i++) {			\
		if (yytext[i] == '\n') {				\
			cur_input_line_num++;				\
			yylloc->last_line++;				\
			yylloc->last_column = 1;			\
		} else {						\
			yylloc->last_column++;				\
		}							\
	}

/*
 The first set of tokens are auto converted; copy pasts from .y, and run
	s/%token \([A-Z_]\+\)/(?i:\1) { return \1; }/
 on the lines
*/

/* Copies from src to dst, incrementing both pointers as it goes
 * copied will be incremented by the number of characters copied
 */
#define COPY_STRING(dst, src, copied)							\
	{										\
		size_t total_len;							\
		char * dst_str;								\
											\
		total_len = strlen(src);						\
		if (dst->len_alloc <= (copied + total_len)) {				\
			char *tmp;							\
			int len_used;							\
											\
			tmp = (char*)malloc(sizeof(char) * (copied + total_len + 1));	\
			memcpy(tmp, dst->buf_addr, dst->len_used);			\
			len_used = dst->len_used;					\
			free(dst->buf_addr);						\
			dst->len_alloc = copied + total_len + 1;			\
			dst->buf_addr = tmp;						\
			dst->len_used = len_used;					\
		}									\
		dst_str =  dst->buf_addr + dst->len_used;				\
		while ((*src)) {							\
			*dst_str++ = *src++;						\
			(copied)++;							\
			dst->len_used++;						\
		}									\
		*dst_str = '\0';							\
	}

#define RESET_BUFFER(BUFFER) \
	BUFFER.len_used = 0; /* Reset the length of the buffer to indicate the value is no longer needed */ \
	BUFFER.buf_addr[0] = '\0'; /* Reset the length of the buffer to indicate the value is no longer needed */

/* Let the query start at column 0 of line 0, after its leading space. LENGTH is that of the text that ended the space. */
#define	LEADING_SPACE_FINISH(LENGTH)							\
	if (0 == save_yylloc_first_line) {						\
		/* skip leading whitespace */						\
		old_input_index += copied_so_far;					\
		assert(old_input_line_num <= cur_input_line_num);			\
		old_input_line_num = cur_input_line_num;				\
		old_input_line_begin = &input_buffer_combined[old_input_index];		\
		yylloc->last_column = LENGTH;						\
		yylloc->last_line = 0;							\
	}

/* The lexer matches a quoted string in several pieces. Remember where its opening quote is, and at the closing quote let the
 * token start there, so that an error marks all of it.
 */
#define	START_QUOTED_TOKEN				\
	quote_line = yylloc->first_line;		\
	quote_column = yylloc->first_column;

#define	END_QUOTED_TOKEN				\
	yylloc->first_line = quote_line;		\
	yylloc->first_column = quote_column;

/* If a Ctrl-C discarded the query ("readline_get_more()" set "eof_hit"), first return a token no rule accepts so that the
 * parser stops right away and does not act on the query ("yyerror()" does not report the resulting syntax error). Then
 * return ENDOFFILE, which ends the "error semicolon_or_eof" rule the parser recovers with.
 */
#define	EOF_HIT					\
	if (IS_EOF_CANCEL(eof_hit)) {		\
		if (CANCELLED != YY_START) {	\
			BEGIN(CANCELLED);	\
			return INVALID_TOKEN;	\
		}				\
		return ENDOFFILE;		\
	}					\
	eof_hit = EOF_CTRLD;			\
	/* An error here is after the last token. If that is a newline (the column is then 1, on a new line), stay before	\
	 * it, and so on the line of the query. The last token can also be a string that has a newline.				\
	 */							\
	if ((yylloc->first_line == yylloc->last_line) || (1 < yylloc->last_column)) {	\
		yylloc->first_line = yylloc->last_line;		\
		yylloc->first_column = yylloc->last_column;	\
	}							\
	return ENDOFFILE;

/* End a backslash command, e.g. `\d`, at the newline that was just matched.
 *
 * Leave the newline in the input, uncounted, as is the case for the newline after a query that ends with a semicolon.
 *
 * If the newline is the last character of a file (or pipe), skip it instead. The scanner then returns ENDOFFILE, which ends
 * the command too. Otherwise the caller would go on to run (and print, with "octo -p") an empty query after the command.
 * Do not check for this at the OCTO> prompt, as that would wait for the user to enter another line.
 */
#define	END_BACKSLASH_COMMAND										\
	if (config->is_tty || ('\0' != input_buffer_combined[cur_input_index]) || (0 != cur_input_more())) {	\
		cur_input_index--;									\
		cur_input_line_num--;									\
		return END_OF_LINE;									\
	}

#define YYSTYPE SqlStatement *

int copied_so_far;
int save_yylloc_first_line;
int quote_line, quote_column;

%}

%option stack
%option reentrant noyywrap never-interactive nounistd
%option bison-bridge
%option bison-locations
%option noyy_top_state
%option noyy_pop_state
%option noyy_push_state
%option noinput
%option nounput

/* The type of "yyextra", the one variable flex lets a caller keep in the scanner (the default is "void *"). See YY_INPUT above. */
%option extra-type="boolean_t"

%x STRING
%x SINGLE_STRING
%x IDENTIFIER
%x COMMENT
%x COMMENT_CSTYLE
%x LEADING_SPACE
%x CANCELLED

%%

(?i:ADVANCE) { return ADVANCE; }
(?i:AIMTYPE) { return AIMTYPE; }
(?i:ALL) { return ALL; }
(?i:AND) { return AND; }
(?i:ANY) { return ANY; }
(?i:ARRAY) { return ARRAY; }
(?i:AS) { return AS; }
(?i:ASC) { return ASC; }
(?i:AVG) { return AVG; }
(?i:BEGIN) { return BEG; }	/* cannot return a token named BEGIN as it conflicts with an internal flex defined macro */
(?i:BETWEEN) { return BETWEEN; }
(?i:BIGINT) { return BIGINT; }
(?i:BOOL) { return BOOL; }
(?i:BOOLEAN) { return BOOLEAN; }
(?i:BY) { return BY; }
(?i:CASCADE) { return CASCADE; }
(?i:CASE) { return CASE; }
(?i:CAST) { return CAST; }
(?i:CHAR) { return CHAR; }
(?i:CHARACTER) { return CHARACTER; }
(?i:CHECK) { return CHECK; }
(?i:COALESCE) { return COALESCE; }
(?i:COLLATE) { return COLLATE; }
(?i:COMMIT) { return COMMIT; }
(?i:CONSTRAINT) { return CONSTRAINT; }
(?i:CORRESPONDING) { return CORRESPONDING; }
(?i:COUNT) { return COUNT; }
(?i:CREATE) { return CREATE; }
(?i:CROSS) { return CROSS; }
(?i:DATE) { return DATE; }
(?i:DEALLOCATE) { return DEALLOCATE; }
(?i:DEC) { return DEC; }
(?i:DECIMAL) { return DECIMAL; }
(?i:DEFAULT) { return DEFAULT; }
(?i:DELETE) { return DELETE; }
(?i:DELIM) { return DELIM; }
(?i:DELIMS) { return DELIMS; }
(?i:DESC) { return DESC; }
(?i:DISCARD) { return DISCARD; }
(?i:DISTINCT) { return DISTINCT; }
(?i:DROP) { return DROP; }
(?i:ELSE) { return ELSE; }
(?i:END) { return END; }
(?i:ENDPOINT) { return ENDPOINT; }
(?i:EXCEPT) { return EXCEPT; }
(?i:EXISTS) { return EXISTS; }
(?i:EXTRACT) { return EXTRACT; }
(?i:FROM) { return FROM; }
(?i:FULL) { return FULL; }
(?i:FUNCTION) { return FUNCTION; }
(?i:FILEMAN) { return DATE_TIME_FILEMAN; }
(?i:GENERATED[ \t\n]+ALWAYS[ \t\n]+AS[ \t\n]+IDENTITY) { return GENERATED_ALWAYS_AS_IDENTITY; }
(?i:GENERATED[ \t\n]+BY[ \t\n]+DEFAULT[ \t\n]+AS[ \t\n]+IDENTITY) { return GENERATED_BY_DEFAULT_AS_IDENTITY; }
(?i:GLOBAL) { return GLOBAL; }
(?i:GREATEST) { return GREATEST; }
(?i:GROUP) { return GROUP; }
(?i:HAVING) { return HAVING; }
(?i:HOROLOG) { return DATE_TIME_HOROLOG; }
(?i:IF) { return IF; }
(?i:ILIKE) { return ILIKE; }
(?i:IN) { return IN; }
(?i:INDEX) { return INDEX; }
(?i:INNER) { return INNER; }
(?i:INSERT) { return INSERT; }
(?i:INT) { return INT; }
(?i:INT2) { return INT2; }
(?i:INT4) { return INT4; }
(?i:INT8) { return INT8; }
(?i:INTEGER) { return INTEGER; }
(?i:INTERSECT) { return INTERSECT; }
(?i:ITERATOR) { return ITERATOR; }
(?i:VIRTUAL) { return VIRTUAL; }
(?i:INTO) { return INTO; }
(?i:IS) { return IS; }
(?i:JOIN) { return JOIN; }
(?i:KEEPDATA) { return KEEPDATA; }
(?i:KEY) { return KEY; }
(?i:LEAST) { return LEAST; }
(?i:LEFT) { return LEFT; }
(?i:LIKE) { return LIKE; }
(?i:LIMIT) { return LIMIT; }
(?i:MAX) { return MAX; }
(?i:MIN) { return MIN; }
(?i:NATURAL) { return NATURAL; }
(?i:NAME) { return NAME; }			/* A NAME is a VARCHAR representing an internal system name. Since Octo doesn't
						 * distinguish between "system" strings and regular strings, we can just treat this
						 * as a regular VARCHAR.
						 *
						 * For more background, see: https://www.postgresql.org/docs/9.6/datatype-character.html
						 */
(?i:NOT) { return NOT; }
(?i:NUM) { return NUM; }
(?i:NULLIF) { return NULLIF; }
(?i:NUMERIC) { return NUMERIC; }
(?i:ON) { return ON; }
(?i:OPERATOR) { return OPERATOR; }
(?i:OR) { return OR; }
(?i:ORDER) { return ORDER; }
(?i:OUTER) { return OUTER; }
(?i:OVER) { return OVER; }
(?i:OVERRIDING[ \t\n]+SYSTEM[ \t\n]+VALUE) { return OVERRIDING_SYSTEM_VALUE; }
(?i:OVERRIDING[ \t\n]+USER[ \t\n]+VALUE) { return OVERRIDING_USER_VALUE; }
(?i:PACK) { return PACK; }
(?i:PARTITION) { return PARTITION; }
(?i:PIECE) { return PIECE; }
(?i:PIECES) { return PIECES; }
(?i:PREPARE) { return PREPARE; }
(?i:PRIMARY) { return PRIMARY; }
(?i:READONLY) { return READONLY; }
(?i:READWRITE) { return READWRITE; }
(?i:REGCLASS) { return REGCLASS; }
(?i:REGNAMESPACE) { return REGNAMESPACE; }
(?i:REGPROC) { return REGPROC; }
(?i:REGTYPE) { return REGTYPE; }
(?i:UNNEST) { return UNNEST; }
(?i:RESTRICT) { return RESTRICT; }
(?i:RETURNS) { return RETURNS; }
(?i:RIGHT) { return RIGHT; }
(?i:ROLLBACK) { return ROLLBACK; }
(?i:SELECT) { return SELECT; }
(?i:SET) { return SET; }
(?i:SIMILAR) { return SIMILAR; }
(?i:SHOW) { return SHOW; }
(?i:SMALLINT) { return SMALLINT; }
(?i:SKIP) { return SKIP; }
(?i:SKIPCONDITION) { return SKIPCONDITION; }
(?i:SOME) { return SOME; }
(?i:START) { return START; }
(?i:STARTINCLUDE) { return STARTINCLUDE; }
(?i:SUBSTR) { return SUBSTR; }
(?i:SUM) { return SUM; }
(?i:TABLE) { return TABLE; }
(?i:TEXT) { return TEXT; }
(?i:THEN) { return THEN; }
(?i:TIME) { return TIME; }
(?i:TIMESTAMP) { return TIMESTAMP; }
(?i:TO) { return TO; }
(?i:TRUNCATE) { return TRUNCATE; }
(?i:UNION) { return UNION; }
(?i:UNIQUE) { return UNIQUE; }
(?i:UNKNOWN) { return UNKNOWN; }
(?i:UNPACK) { return UNPACK; }
(?i:UPDATE) { return UPDATE; }
(?i:USING) { return USING; }
(?i:VALUES) { return VALUES; }
(?i:VARCHAR) { return VARCHAR; }
(?i:VARYING) { return VARYING; }
(?i:VIEW) { return VIEW; }
(?i:WHEN) { return WHEN; }
(?i:WHERE) { return WHERE; }
(?i:WITH[ \t\n]+TIME[ \t\n]+ZONE) { return WITH_TIME_ZONE; }
(?i:WITHOUT[ \t\n]+TIME[ \t\n]+ZONE) { return WITHOUT_TIME_ZONE; }
(?i:EXIT) { return EXIT; }
(?i:QUIT) { return QUIT; }
(?i:XREFS) { return XREFS; }
(?i:ZHOROLOG) { return DATE_TIME_ZHOROLOG; }
(?i:ZUT) { return DATE_TIME_ZUT; }

(?i:NULL) { return NULL_TOKEN; }
(?i:FALSE) { return FALSE_TOKEN; }
(?i:TRUE) { return TRUE_TOKEN; }
, { return COMMA; }
\( { return LEFT_PAREN; }
\) { return RIGHT_PAREN; }
; { return SEMICOLON; }
\+ { return PLUS; }
- { return MINUS; }
\* { return ASTERISK; }
\/ { return SOLIDUS; }
\% { return PERCENT; }
\. { return PERIOD; }
\= { return EQUALS; }
\<= { return LESS_THAN_OR_EQUALS; }
\>= { return GREATER_THAN_OR_EQUALS; }
\<\> { return NOT_EQUALS; }
\!\= { return NOT_EQUALS; }
\< { return LESS_THAN; }
\> { return GREATER_THAN; }
\| { return PIPE; }
\~ { return TILDE; }
\! { return EXCLAMATION; }
\[ { return LEFT_BRACKET; }
\] { return RIGHT_BRACKET; }
\: { return COLON; }
\\q { return QUIT; }	/* exits at once, whatever follows it, so it does not need a newline to end it */
\\s { yyextra = TRUE; return HISTORY; }
\\d { yyextra = TRUE; return DISPLAY; }
\\dv { yyextra = TRUE; return DISPLAY_VIEW; }

^[ \t\r\n]  {
		BEGIN(LEADING_SPACE);
		save_yylloc_first_line = yylloc->first_line;
		copied_so_far = 1;
	}
<LEADING_SPACE>[ \t\r\n] {
		copied_so_far++;
	}
<LEADING_SPACE><<EOF>> {
		BEGIN(INITIAL);
		LEADING_SPACE_FINISH(0);
		EOF_HIT;
	}
<LEADING_SPACE>[^ \t\r\n] {
		BEGIN(INITIAL);
		LEADING_SPACE_FINISH(1);
		/* Undo the effect of reading one extra character that is not a space, tab or newline */
		yyless(0);
		yylloc->last_column--;
	}

[0-9]*(\.)[0-9]* {
                copied_so_far = 0;
                char *yptr = yytext;
                COPY_STRING((&lex_buffer), yptr, copied_so_far);
		SQL_VALUE_MALLOC_STATEMENT(*yylval, NUMERIC_LITERAL, copied_so_far);
                strncpy((*yylval)->v.value->v.string_literal, lex_buffer.buf_addr, copied_so_far+1);
		RESET_BUFFER(lex_buffer);
                return LITERAL;
              }
[0-9]* {
                copied_so_far = 0;
                char *yptr = yytext;
                COPY_STRING((&lex_buffer), yptr, copied_so_far);
		SQL_VALUE_MALLOC_STATEMENT(*yylval, INTEGER_LITERAL, copied_so_far);
                strncpy((*yylval)->v.value->v.string_literal, lex_buffer.buf_addr, copied_so_far+1);
		RESET_BUFFER(lex_buffer);
                return LITERAL;
              }
\$\$[%a-zA-Z0-9]?[a-zA-Z0-9]*\^?[%a-zA-Z][a-zA-Z0-9]* {	/* M labels and M routine-names can have % as leading character.
							 * M labels can be all digits. M labels can be optional too. Hence this fancy regex rule.
							 * Note that this rule does not account an extra '%' in the label name, e.g. $$BAD%FUNC.
							 * This case is handled manually in the EXTRINSIC_FUNCTION rule in parser.y.
							 */
                copied_so_far = 0;
                char *yptr = yytext;
                COPY_STRING((&lex_buffer), yptr, copied_so_far);
		SQL_VALUE_MALLOC_STATEMENT(*yylval, COLUMN_REFERENCE, copied_so_far);
                char *d = (*yylval)->v.value->v.string_literal;
                char *c = lex_buffer.buf_addr;
                while(*c != '\0') {
                  *d++ = *c++;
                }
                *d = '\0';
		RESET_BUFFER(lex_buffer);
                return EXTRINSIC_FUNCTION;
	       }
\$[0-9]+ {
                copied_so_far = 0;
                char *yptr = yytext;
                COPY_STRING((&lex_buffer), yptr, copied_so_far);
		SQL_VALUE_MALLOC_STATEMENT(*yylval, PARAMETER_VALUE, copied_so_far);
                char *d = (*yylval)->v.value->v.string_literal;
		TOLOWER(d, d+copied_so_far+1, lex_buffer.buf_addr, &lex_buffer.buf_addr[lex_buffer.len_used]);
		RESET_BUFFER(lex_buffer);
                return LITERAL;
              }
\$[a-zA-Z]+ {
                copied_so_far = 0;
                char *yptr = yytext;
                COPY_STRING((&lex_buffer), yptr, copied_so_far);
		SQL_VALUE_MALLOC_STATEMENT(*yylval, COLUMN_REFERENCE, copied_so_far);
                char *d = (*yylval)->v.value->v.string_literal;
		TOLOWER(d, d+copied_so_far+1, lex_buffer.buf_addr, &lex_buffer.buf_addr[lex_buffer.len_used]);
		RESET_BUFFER(lex_buffer);
                return INTRINSIC_FUNCTION;
              }
(?i:current_catalog|current_role|current_user|current_schema|session_user|user|localtime|localtimestamp|current_time|current_timestamp) {
		/* These SQL functions are syntactically exceptional in that they must be called without parentheses.
		 * See the note at https://www.postgresql.org/docs/11/functions-info.html for details.
		 */
                copied_so_far = 0;
                char *yptr = yytext;
                COPY_STRING((&lex_buffer), yptr, copied_so_far);
		SQL_VALUE_MALLOC_STATEMENT(*yylval, COLUMN_REFERENCE, copied_so_far);
                char *d = (*yylval)->v.value->v.string_literal;
		TOLOWER(d, d+copied_so_far+1, lex_buffer.buf_addr, &lex_buffer.buf_addr[lex_buffer.len_used]);
		RESET_BUFFER(lex_buffer);
                return PARENLESS_FUNCTION;
              }
[a-zA-Z_][a-zA-Z0-9_$^]* {
                copied_so_far = 0;
                char *yptr = yytext;
                COPY_STRING((&lex_buffer), yptr, copied_so_far);
		SQL_VALUE_MALLOC_STATEMENT(*yylval, COLUMN_REFERENCE, copied_so_far);
		strncpy((*yylval)->v.value->v.string_literal, lex_buffer.buf_addr, copied_so_far+1);
		RESET_BUFFER(lex_buffer);
                return IDENTIFIER_ALONE;
              }
-- { BEGIN(COMMENT); }
# { BEGIN(COMMENT); }
"/*" { BEGIN(COMMENT_CSTYLE); }

[ \t\r]      ;  /* skip whitespace which is not part of a string */
\n {
		if (yyextra) {
			END_BACKSLASH_COMMAND;
		}
		/* else: skip a newline which is not part of a string */
	}

	/* Take at most 256 bytes of a quoted string at once, here and in the rules for the other two quotes below. YY_INPUT gives
	 * the scanner one byte at a time, and at each one it scans the text that it has not taken yet again from its start. So
	 * without a limit, the time grows with the square of the length of the string.
	 */
\' { copied_so_far = 0; START_QUOTED_TOKEN; BEGIN(SINGLE_STRING); }
<SINGLE_STRING>\'\' { char *yptr = yytext + 1; COPY_STRING((&lex_buffer), yptr, copied_so_far); }
<SINGLE_STRING>[^\']{1,256} { char *yptr = yytext; COPY_STRING((&lex_buffer), yptr, copied_so_far); }
<SINGLE_STRING>\' {
		int	retval;

		/* Reset the start of the lexer token to the opening quote to allow correct syntax highlighting in case of
		 * error. If this step is omitted, then the syntax highlighting will only begin at the closing quote.
		 */
		END_QUOTED_TOKEN;
		if (copied_so_far) {
			/* We have read at least one byte between the starting and ending single-quote */
			SQL_VALUE_MALLOC_STATEMENT(*yylval, STRING_LITERAL, copied_so_far);
			strncpy((*yylval)->v.value->v.string_literal, lex_buffer.buf_addr, copied_so_far+1);
			retval = LITERAL;
		} else {
			/* We saw no bytes in between the starting and ending single-quote.
			 * That is, it is an empty string. Treat it as if a NULL keyword was specified,
			 * but since "IS NULL" and "IS ''" are treated differently (former is allowed, but latter
			 * should issue a syntax error), return a different lexical token in this case than what
			 * would have been returned for NULL (i.e. NULL_TOKEN). The parser will take care of issuing
			 * an error for the "IS ''" case and otherwise merge these two tokens into one type (NUL_VALUE).
			 */
			retval = EMPTY_STRING;
		}
		RESET_BUFFER(lex_buffer);
		BEGIN(INITIAL);
		return retval;
            }

\" { copied_so_far = 0; START_QUOTED_TOKEN; BEGIN(STRING); }
<STRING>\"\" { char *yptr = yytext + 1; COPY_STRING((&lex_buffer), yptr, copied_so_far); }
<STRING>[^\"]{1,256} { char *yptr = yytext; COPY_STRING((&lex_buffer), yptr, copied_so_far); }
<STRING>\" {

		SQL_VALUE_MALLOC_STATEMENT(*yylval, STRING_LITERAL, copied_so_far);
		strncpy((*yylval)->v.value->v.string_literal, lex_buffer.buf_addr, copied_so_far+1);
		/* Double quoted literals may be identifiers or string literals, depending on context.
		 * In either case, they are case sensitive, so signal that here.
		 */
		(*yylval)->v.value->is_double_quoted = TRUE;
		RESET_BUFFER(lex_buffer);
		BEGIN(INITIAL);
		/* Reset the start of the lexer token to the opening quote to allow correct syntax highlighting in case of
		 * error. If this step is omitted, then the syntax highlighting will only begin at the closing quote.
		 */
		END_QUOTED_TOKEN;
		return DOUBLE_QUOTE_LITERAL;
            }

` { copied_so_far = 0; START_QUOTED_TOKEN; BEGIN(IDENTIFIER); }
<IDENTIFIER>[^`]{1,256} { char *yptr = yytext; COPY_STRING((&lex_buffer), yptr, copied_so_far); }
<IDENTIFIER>` {
		BEGIN(INITIAL);
		SQL_VALUE_MALLOC_STATEMENT(*yylval, COLUMN_REFERENCE, copied_so_far);
		strncpy((*yylval)->v.value->v.string_literal, lex_buffer.buf_addr, copied_so_far+1);
                BEGIN(INITIAL);
		/* Reset the start of the lexer token to the opening quote to allow correct syntax highlighting in case of
		 * error. If this step is omitted, then the syntax highlighting will only begin at the closing quote.
		 */
		END_QUOTED_TOKEN;
		RESET_BUFFER(lex_buffer);
                return IDENTIFIER_BACK_TICK;
              }

<COMMENT>[\n\r] {
		BEGIN(INITIAL);
		if (yyextra && ('\n' == yytext[0])) {
			END_BACKSLASH_COMMAND;
		}
	}
<COMMENT>.* { /* Ignore comments */ }

<COMMENT_CSTYLE>"*/" { BEGIN(INITIAL); }
<COMMENT_CSTYLE>. { /* Ignore comments */ }
<COMMENT_CSTYLE>[\n\r] { /* Ignore multi-line C-style comments */ }

<<EOF>> { EOF_HIT; }

. { return INVALID_TOKEN; }

%%
