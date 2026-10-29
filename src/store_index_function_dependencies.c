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

#include "octo.h"
#include "octo_types.h"

/* Deletes the lvn in which "qualify_create_index_expression()" records the functions an index uses.
 * CREATE INDEX calls this before qualifying its first element, so the lvn holds only that index's functions.
 * Returns YDB_OK on success, or a YDB_ERR_* status (already reported) on failure.
 */
int clear_index_function_dependencies(void) {
	ydb_buffer_t ydboctoIndexDependency;
	int	     status;

	YDB_LITERAL_TO_BUFFER(OCTOLIT_YDBOCTOINDEXDEPENDENCY, &ydboctoIndexDependency);
	status = ydb_delete_s(&ydboctoIndexDependency, 0, NULL, YDB_DEL_TREE);
	YDB_ERROR_CHECK(status);
	return status;
}

/* Stores the functions an index uses, so a later DROP FUNCTION can issue an error while the index exists.
 * Moves the lvn data recorded by "qualify_create_index_expression()" into gvns, then deletes the lvn.
 * Example, where "ACNPAD" is the function name and "%ydboctoFN..." its hash:
 *	Lvn   - %ydboctoIndexDependency("ACNPAD","%ydboctoFNxK2...")=""
 *	Gvn 1 - ^%ydboctoocto("functionindexdependency","ACNPAD","%ydboctoFNxK2...","gsimple_pad")="gsimple"
 *	Gvn 2 - ^%ydboctoocto("indexdependency","gsimple_pad","functions","ACNPAD","%ydboctoFNxK2...")=""
 * Gvn 1 holds the table name for the DROP FUNCTION error. Gvn 2 lets DROP INDEX find Gvn 1 without a full walk.
 * Returns YDB_OK on success, or a YDB_ERR_* status (already reported) on failure.
 */
int store_index_function_dependencies(char *index_name, char *table_name) {
	ydb_buffer_t ydboctoIndexDependency, octo_global, lvn_subs[2], gvn_subs[5], table_name_buff;
	char	     function_name_buff[OCTO_MAX_IDENT + 1], function_hash_buff[MAX_ROUTINE_LEN + 1];
	int	     status;

	YDB_LITERAL_TO_BUFFER(OCTOLIT_YDBOCTOINDEXDEPENDENCY, &ydboctoIndexDependency);
	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_STRING_TO_BUFFER(table_name, &table_name_buff);
	lvn_subs[0].buf_addr = function_name_buff;
	lvn_subs[0].len_alloc = sizeof(function_name_buff) - 1; /* reserve 1 byte for null terminator */
	lvn_subs[0].len_used = 0;
	lvn_subs[1].buf_addr = function_hash_buff;
	lvn_subs[1].len_alloc = sizeof(function_hash_buff) - 1; /* reserve 1 byte for null terminator */
	for (;;) {
		status = ydb_subscript_next_s(&ydboctoIndexDependency, 1, &lvn_subs[0], &lvn_subs[0]);
		if (status == YDB_ERR_NODEEND)
			break;
		YDB_ERROR_CHECK(status);
		if (status != YDB_OK)
			return status;
		lvn_subs[1].len_used = 0;
		for (;;) {
			status = ydb_subscript_next_s(&ydboctoIndexDependency, 2, &lvn_subs[0], &lvn_subs[1]);
			if (status == YDB_ERR_NODEEND)
				break;
			YDB_ERROR_CHECK(status);
			if (status != YDB_OK)
				return status;
			/* Gvn 1 */
			YDB_LITERAL_TO_BUFFER(OCTOLIT_FUNCTIONINDEXDEPENDENCY, &gvn_subs[0]);
			gvn_subs[1] = lvn_subs[0];
			gvn_subs[2] = lvn_subs[1];
			YDB_STRING_TO_BUFFER(index_name, &gvn_subs[3]);
			status = ydb_set_s(&octo_global, 4, &gvn_subs[0], &table_name_buff);
			YDB_ERROR_CHECK(status);
			if (status != YDB_OK)
				return status;
			/* Gvn 2 */
			YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEXDEPENDENCY, &gvn_subs[0]);
			YDB_STRING_TO_BUFFER(index_name, &gvn_subs[1]);
			YDB_LITERAL_TO_BUFFER(OCTOLIT_FUNCTIONS, &gvn_subs[2]);
			gvn_subs[3] = lvn_subs[0];
			gvn_subs[4] = lvn_subs[1];
			status = ydb_set_s(&octo_global, 5, &gvn_subs[0], NULL);
			YDB_ERROR_CHECK(status);
			if (status != YDB_OK)
				return status;
		}
	}
	return clear_index_function_dependencies();
}

/* Deletes the gvns "store_index_function_dependencies()" stored for "index_name". DROP INDEX and the DROP TABLE
 * cascade call this, so DROP FUNCTION succeeds again once no index uses the function.
 * Returns YDB_OK on success, or a YDB_ERR_* status (already reported) on failure.
 */
int delete_index_function_dependencies(char *index_name) {
	ydb_buffer_t octo_global, subs[5], fid_subs[4];
	char	     function_name_buff[OCTO_MAX_IDENT + 1], function_hash_buff[MAX_ROUTINE_LEN + 1];
	int	     status;

	YDB_STRING_TO_BUFFER(config->global_names.octo, &octo_global);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_INDEXDEPENDENCY, &subs[0]);
	YDB_STRING_TO_BUFFER(index_name, &subs[1]);
	YDB_LITERAL_TO_BUFFER(OCTOLIT_FUNCTIONS, &subs[2]);
	subs[3].buf_addr = function_name_buff;
	subs[3].len_alloc = sizeof(function_name_buff) - 1; /* reserve 1 byte for null terminator */
	subs[3].len_used = 0;
	subs[4].buf_addr = function_hash_buff;
	subs[4].len_alloc = sizeof(function_hash_buff) - 1; /* reserve 1 byte for null terminator */
	YDB_LITERAL_TO_BUFFER(OCTOLIT_FUNCTIONINDEXDEPENDENCY, &fid_subs[0]);
	fid_subs[3] = subs[1];
	for (;;) {
		status = ydb_subscript_next_s(&octo_global, 4, &subs[0], &subs[3]);
		if (status == YDB_ERR_NODEEND)
			break;
		YDB_ERROR_CHECK(status);
		if (status != YDB_OK)
			return status;
		subs[4].len_used = 0;
		for (;;) {
			status = ydb_subscript_next_s(&octo_global, 5, &subs[0], &subs[4]);
			if (status == YDB_ERR_NODEEND)
				break;
			YDB_ERROR_CHECK(status);
			if (status != YDB_OK)
				return status;
			/* KILL ^%ydboctoocto("functionindexdependency",function_name,function_hash,index_name) */
			fid_subs[1] = subs[3];
			fid_subs[2] = subs[4];
			status = ydb_delete_s(&octo_global, 4, &fid_subs[0], YDB_DEL_TREE);
			YDB_ERROR_CHECK(status);
			if (status != YDB_OK)
				return status;
		}
	}
	/* KILL ^%ydboctoocto("indexdependency",index_name) */
	status = ydb_delete_s(&octo_global, 2, &subs[0], YDB_DEL_TREE);
	YDB_ERROR_CHECK(status);
	return status;
}
