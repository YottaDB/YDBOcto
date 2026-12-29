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

#include "octo.h"

/* Start or end a transaction, for a BEGIN, COMMIT or ROLLBACK
 *
 * Octo does not support SQL transactions yet, so this does not start or end a YottaDB transaction (no TSTART, TCOMMIT or
 * TROLLBACK). It only sets the flag "in_sql_transaction". While that is set, Octo rejects all commands that change data
 * (ERR_TRANSACTION_NO_UPDATES), so there is never anything to commit or to roll back.
 *
 * Issues a warning if there is already a transaction, or none to end.
 * With the extended query protocol, this must be called for the Execute message, and not for the Parse message. A client
 * can prepare such a statement once, and then execute it many times. The JDBC driver does so.
 */
void change_transaction_state(SqlStatementType type) {
	if (begin_STATEMENT == type) {
		if (in_sql_transaction) {
			WARNING(ERR_TRANSACTION_IN_PROGRESS, "");
		}
		in_sql_transaction = TRUE;
	} else {
		assert((commit_STATEMENT == type) || (rollback_STATEMENT == type));
		if (!in_sql_transaction) {
			WARNING(ERR_NO_TRANSACTION_IN_PROGRESS, "");
		}
		in_sql_transaction = FALSE;
	}
}
