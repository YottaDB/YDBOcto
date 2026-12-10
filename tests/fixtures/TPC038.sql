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
SELECT pg_get_indexdef(oid, 0, true) FROM pg_catalog.pg_class WHERE relname = 'names_firstname';
SELECT pg_get_indexdef(999999, 0, true);
SELECT c.relname, pg_get_indexdef(i.indexrelid, 0, true)
FROM pg_catalog.pg_class c LEFT JOIN pg_catalog.pg_index i ON i.indexrelid = c.oid
WHERE c.relname IN ('names', 'names_firstname') ORDER BY 1;
