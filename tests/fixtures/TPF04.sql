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

-- Not crosschecked against real Postgres: like "regclass"/"regtype"/"regproc" (see TPF03/TTC002/
-- TJC021), Octo's "regnamespace" is a simplistic stub (identity function), not a real
-- oid-to-name-lookup pseudo-type. This confirms only that the new type/CAST parses and runs
-- without error -- added for real psql's "\d tablename" extended-statistics-objects query, which
-- casts "stxnamespace::pg_catalog.regnamespace".
SELECT regnamespace(oid) FROM pg_catalog.pg_namespace WHERE nspname = 'pg_catalog';
SELECT oid::pg_catalog.regnamespace FROM pg_catalog.pg_namespace WHERE nspname = 'pg_catalog';
-- "regnamespace" is also usable as an ordinary (non-reserved-keyword) identifier, like the other reg* words.
SELECT 1 AS regnamespace;
