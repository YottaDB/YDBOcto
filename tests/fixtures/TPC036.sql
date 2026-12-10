#################################################################
#								#
# Copyright (c) 2026 YottaDB LLC and/or its subsidiaries.	#
# All rights reserved.						#
#								#
#	This source code contains the intellectual property	#
#	of its copyright holder(s), and is made available	#
#	under a license.  If you do not know the terms of	#
#	the license, please stop and do not read further.	#
#								#
#################################################################

CREATE INDEX names_firstName ON names (firstName);
SELECT c2.relname, i.indisunique, i.indisprimary, pg_catalog.pg_get_indexdef(i.indexrelid, 0, true)
FROM pg_catalog.pg_class c, pg_catalog.pg_class c2, pg_catalog.pg_index i
WHERE c.relname = 'names' AND c.oid = i.indrelid AND i.indexrelid = c2.oid
ORDER BY c2.relname;
DROP INDEX names_firstName;
SELECT c2.relname, i.indisunique, i.indisprimary, pg_catalog.pg_get_indexdef(i.indexrelid, 0, true)
FROM pg_catalog.pg_class c, pg_catalog.pg_class c2, pg_catalog.pg_index i
WHERE c.relname = 'names' AND c.oid = i.indrelid AND i.indexrelid = c2.oid
ORDER BY c2.relname;
