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

-- Not crosschecked against PostgreSQL, which has array types and so can evaluate "x = ANY (value)".
-- Octo has no array types, so it issues an error instead, except for the two psql catalog columns below.

-- "ANY/ALL/SOME against a value" issues ERR_FEATURE_NOT_IMPLEMENTED, rather than return a wrong FALSE.
SELECT 1 WHERE 1 = ANY ('{1,2,3}');
SELECT 1 WHERE 1 = ALL ('{1,2,3}');
SELECT 1 WHERE 1 <> ANY ('{1,2,3}');
SELECT * FROM names WHERE id = ANY (1);

-- The exceptions are columns named "polroles" and "stxkind", for psql's "\d tablename" queries.
-- They read the always-empty "pg_catalog.pg_policy" and "pg_catalog.pg_statistic_ext", so they always return FALSE.
SELECT 1 FROM (SELECT 1 AS polroles) x WHERE 1 = ANY (x.polroles);
SELECT 'd' = ANY (stxkind) FROM (SELECT 'd' AS stxkind) x;
SELECT 1 FROM (SELECT 1 AS polroles) x WHERE 1 = ANY (polroles + 1);

-- The pre-existing "ANY/ALL/SOME against a subquery" form is unaffected by the above: real
-- membership semantics, no warning.
SELECT 1 WHERE 1 = ANY (SELECT 1);
SELECT 1 WHERE 1 = ANY (SELECT 2);
SELECT 1 WHERE 1 = ALL (SELECT 1 UNION SELECT 1);

-- COLLATE issues ERR_FEATURE_NOT_IMPLEMENTED, as Octo has no collation support.
-- The default collation changes nothing, so it is accepted, for psql's "\d tablename" query.
SELECT * FROM names WHERE firstname = 'Zero' COLLATE "C";
SELECT * FROM names WHERE firstname = 'Zero' COLLATE pg_catalog."C";
SELECT * FROM names WHERE firstname = 'Zero' COLLATE pg_catalog.default;
SELECT * FROM names WHERE firstname = 'Zero' COLLATE "default";
