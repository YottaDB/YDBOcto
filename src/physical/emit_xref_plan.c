/****************************************************************
 *								*
 * Copyright (c) 2021-2026 YottaDB LLC and/or its subsidiaries.	*
 * All rights reserved.						*
 *								*
 *	This source code contains the intellectual property	*
 *	of its copyright holder(s), and is made available	*
 *	under a license.  If you do not know the terms of	*
 *	the license, please stop and do not read further.	*
 *								*
 ****************************************************************/

#include <stdio.h>
#include <unistd.h>
#include <assert.h>

#include "octo.h"
#include "physical_plan.h"
#include "template_helpers.h"

/* Emits an xref plan (_ydboctoX*.m).
 * Returns
 *	0 on sucess.
 *	1 on failure.
 */
int emit_xref_plan(char *plan_filename, char *tableName, char *columnName, PhysicalPlan *xref_plan) {
	ydb_buffer_t table_buff[4];
	FILE	    *memstream, *output_file;
	uint64_t     buffer_index, buffer_len;
	int	     fd, status;
	SqlKey	    *xref_key;
	SqlValue    *value;
	char	    *buffer;
	char	    *outbuf;
	size_t	     outsize;

	memstream = open_memstream(&outbuf, &outsize);
	if (NULL == memstream) {
		ERROR(ERR_SYSCALL_WITH_ARG, "open_memstream()", errno, strerror(errno), "memstream");
		return 1;
	}

	xref_key = xref_plan->outputKey;
	if (NULL == xref_key->index_column_expression_routine) {
		fprintf(memstream,
			";; This is a generated file; do not modify.\n"
			";; %s\n;; Generated M code maintains cross reference for [%s] column in [%s] table\n;; %s\n",
			HYPHEN_LINE, columnName, tableName, HYPHEN_LINE);
	} else {
		/* "columnName" is the name of the transform routine here (see "emit_and_reserve_xref_plan()"), so take
		 * the name of the column from the key. The header of the transform routine shows the expression.
		 */
		UNPACK_SQL_STATEMENT(value, xref_key->column->columnName, value);
		fprintf(memstream,
			";; This is a generated file; do not modify.\n"
			";; %s\n"
			";; Generated M code maintains cross reference for CREATE INDEX expression on [%s] column in [%s] table\n"
			";; Transform routine [%s] computes the expression\n"
			";; %s\n",
			HYPHEN_LINE, value->v.reference, tableName, columnName, HYPHEN_LINE);
	}

	buffer_len = INIT_M_ROUTINE_LENGTH;
	buffer = calloc(buffer_len, sizeof(char));
	buffer_index = 0;

	/* YDBOcto#1146: An xref plan is an M routine of its own, so it gets its own set of context labels. Although this
	 * function is reached from the middle of "emit_physical_plan()", that function emits every xref plan (its loop
	 * over "xrefplan.next") BEFORE it emits any "octoPlanNN" body, so no labels of the enclosing _ydboctoP*.m routine
	 * can be outstanding here. Assert that rather than saving and restoring a list around this call.
	 */
	assert(ctx_label_list_is_empty());
	ctx_label_reset();

	tmpl_physical_plan(&buffer, &buffer_len, &buffer_index, xref_plan);

	fprintf(memstream, "%s\n", buffer);
	free(buffer);

	/* Emit the context labels for any EXTRACT or ITERATOR column this xref plan references, so that a call emitted
	 * above always has a label to reach (a missing one would be a LABELMISSING at plan compile time).
	 */
	ctx_label_emit(memstream); /* Also empties the list, so the enclosing routine resumes with none outstanding */

	fclose(memstream);

	output_file = fopen(plan_filename, "w");
	if (NULL == output_file) {
		ERROR(ERR_SYSCALL_WITH_ARG, "fopen()", errno, strerror(errno), plan_filename);
		free(outbuf);
		return 1;
	}

	SAFE_PRINTF(fprintf, output_file, NULL, NULL, "%s", outbuf);
	free(outbuf);

	fd = fileno(output_file);
	fsync(fd);
	fclose(output_file);

	/* Record the fact that an xref plan got generated for this TABLE so we will know to delete this plan
	 * when a DROP TABLE or CREATE TABLE or DISCARD ALL is done. Deliberately "tablexrefplans", not
	 * "tableplans": the latter is also swept by CREATE INDEX/DROP INDEX (see run_query.c's
	 * "_ydboctoDiscardTablePlans" call) to force a table's SELECT plans to replan against new index state --
	 * this xref build/metadata routine is not one of those disposable SELECT plans (nothing about it goes
	 * stale just because the table gained or lost an index), so it must not be swept by that same call, or
	 * CREATE INDEX on an already-indexed column would regenerate it every time instead of reusing it (see
	 * "discardTableXREFPlans()" in "src/aux/_ydboctoDiscard.m" for the matching DROP TABLE/DISCARD ALL side).
	 */
	YDB_STRING_TO_BUFFER(config->global_names.octo, &table_buff[0]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_TABLEXREFPLANS, &table_buff[1]);
	YDB_STRING_TO_BUFFER(tableName, &table_buff[2]);
	YDB_STRING_TO_BUFFER(plan_filename, &table_buff[3]);
	/* Store gvn that links plan and this table.
	 * Same as SET ^%ydboctoocto("tablexrefplans",TABLENAME,"_ydbocto*.m")=""
	 */
	status = ydb_set_s(&table_buff[0], 3, &table_buff[1], NULL);
	YDB_ERROR_CHECK(status);
	if (YDB_OK != status) {
		return 1;
	}
	status = store_plandirs_gvn(plan_filename); /* Track this plan in Octo internal gvns */
	return status;
}
