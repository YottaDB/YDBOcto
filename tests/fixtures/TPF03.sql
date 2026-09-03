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

-- Not crosschecked against real Postgres: like "regtype"/"regproc" (see TTC002/TJC021), Octo's
-- "regclass" is a simplistic stub, not a real oid-to-name-lookup pseudo-type. This confirms only
-- that the new INTEGER-argument overload (added for real psql's "\d tablename" "Inherits:"/
-- child-table queries, which cast "c.oid::pg_catalog.regclass") parses and runs without error,
-- alongside the pre-existing VARCHAR-argument overload (name -> oid).
SELECT regclass('pg_catalog.pg_class');
SELECT regclass(oid) FROM pg_catalog.pg_class WHERE relname = 'pg_class';
SELECT oid::pg_catalog.regclass FROM pg_catalog.pg_class WHERE relname = 'pg_class';
