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


CREATE INDEX names_lastName ON names (lastName);
CREATE INDEX names_expr ON names (concat(firstName, '!'));
CREATE INDEX names_two ON names (lastName, (firstName || '|'));
SELECT pg_get_indexdef(oid, 1, true) FROM pg_catalog.pg_class WHERE relname = 'names_lastname';
SELECT pg_get_indexdef(oid, 1, true) FROM pg_catalog.pg_class WHERE relname = 'names_expr';
SELECT pg_get_indexdef(oid, 1, true) FROM pg_catalog.pg_class WHERE relname = 'names_two';
SELECT pg_get_indexdef(oid, 2, true) FROM pg_catalog.pg_class WHERE relname = 'names_two';
SELECT pg_get_indexdef(oid, 3, true) FROM pg_catalog.pg_class WHERE relname = 'names_two';
SELECT pg_catalog.pg_get_indexdef(oid) FROM pg_catalog.pg_class WHERE relname = 'names_two';
SELECT c.relname, i.indkey, pg_catalog.pg_get_expr(i.indexprs, i.indrelid, true) AS expr
FROM pg_catalog.pg_class c, pg_catalog.pg_index i
WHERE i.indexrelid = c.oid AND c.relname LIKE 'names\_%' ORDER BY 1;
