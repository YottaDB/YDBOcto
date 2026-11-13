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

-- Not crosschecked against real Postgres: Octo has no array types, so it cannot implement "unnest()".
-- It accepts only psql's "\d tablename" use, "FROM pg_catalog.unnest(stxkeys) s(attnum)".
-- Any other argument would get a wrong answer, so it issues ERR_FEATURE_NOT_IMPLEMENTED.
SELECT attnum FROM pg_catalog.unnest(1) s(attnum);
SELECT s.attnum FROM pg_catalog.unnest('{1,2,3}') s(attnum) WHERE s.attnum = 1;

-- "pg_catalog.quote_ident()"/"pg_catalog.string_agg()" are plain (non-aggregate) function stubs --
-- see src/aux/_ydboctopgfunctions.m for why that's safe for their only known caller.
SELECT pg_catalog.quote_ident('plaincolumn');
SELECT pg_catalog.string_agg('a', ',');

-- The shape real psql's query uses: a scalar subquery over "unnest(stxkeys)", for each row of the always-empty
-- "pg_catalog.pg_statistic_ext". So it returns no rows.
SELECT (SELECT pg_catalog.string_agg(pg_catalog.quote_ident(s.attnum::varchar), ', ')
	FROM pg_catalog.unnest(stxkeys) s(attnum)) AS columns FROM pg_catalog.pg_statistic_ext;

-- The fudge needs a schema prefix, as psql always sends one. So "unnest" alone is an ordinary identifier.
CREATE TABLE tunnest (unnest INTEGER PRIMARY KEY);
INSERT INTO tunnest VALUES (1), (2);
SELECT unnest FROM tunnest;
SELECT tunnest.unnest FROM tunnest WHERE unnest = 2;
CREATE TABLE unnest (id INTEGER PRIMARY KEY);
INSERT INTO unnest VALUES (5);
SELECT * FROM unnest;
SELECT u.id FROM unnest u;
-- Without a schema prefix, "unnest" is a table name, so the "(" after it is a syntax error
SELECT attnum FROM unnest(1) s(attnum);
DROP TABLE unnest;
DROP TABLE tunnest;
-- Once no table has that name, the table lookup fails before the parser reaches the "("
SELECT attnum FROM unnest(1) s(attnum);
-- A schema other than pg_catalog is rejected, as for "::schema.typename" casts
SELECT attnum FROM notaschema.unnest(1) s(attnum);
