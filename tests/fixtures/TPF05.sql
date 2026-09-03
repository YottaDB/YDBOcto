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
-- TJC021), Octo's "unnest(...) alias(...)" is a fixed, single-NULL-row fudge, not a real
-- set-returning function -- real Postgres would return one row per array element. Added for real
-- psql's "\d tablename" extended-statistics-objects query, which uses "FROM pg_catalog.unnest(stxkeys)
-- s(attnum)" only against an always-empty "pg_catalog.pg_statistic_ext", so the exact row shape here
-- is never actually observed by any known caller. This confirms only that the syntax parses and binds.
SELECT attnum FROM pg_catalog.unnest(1) s(attnum);
SELECT s.attnum FROM pg_catalog.unnest('{1,2,3}') s(attnum) WHERE s.attnum = 1;

-- "pg_catalog.quote_ident()"/"pg_catalog.string_agg()" are plain (non-aggregate) function stubs --
-- see src/aux/_ydboctopgfunctions.m for why that's safe for their only known caller.
SELECT pg_catalog.quote_ident('plaincolumn');
SELECT pg_catalog.string_agg('a', ',');

-- The combined shape real psql's query actually uses: a scalar subquery whose FROM is the "unnest"
-- fudge, computing a "string_agg(quote_ident(...))" value with no GROUP BY.
SELECT (SELECT pg_catalog.string_agg(pg_catalog.quote_ident(s.attnum::varchar), ', ') FROM pg_catalog.unnest(1) s(attnum)) AS columns;
