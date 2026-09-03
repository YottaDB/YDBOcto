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

-- TQO008 : #1141 : Only comparison and regex operators are accepted inside OPERATOR()
-- Anything else is a syntax error. Octo supports OPERATOR() for the comparison operators
-- and also regex operators ~/~*/!~/!~* because psql `\d tablename` needs them.
-- Arithmetic, string concatenation, and the ~~/!~~ LIKE spellings unsupported.
-- Each query below is expected to fail with a syntax error at the offending operator.

select id from names where id operator(pg_catalog.+) 1 = 4;
select id from names where id operator(pg_catalog.-) 1 = 2;
select id from names where id operator(pg_catalog.*) 1 = 3;
select id from names where id operator(pg_catalog./) 1 = 3;
select id from names where id operator(pg_catalog.%) 2 = 1;
select firstname from names where firstname operator(pg_catalog.||) 'x' = 'Zerox';
select firstname from names where firstname operator(pg_catalog.~~) 'Zero';
select firstname from names where firstname operator(pg_catalog.!~~) 'Zero';
select id from names where id operator() 3;
select id from names where id operator(pg_catalog.) 3;
select id from names where id operator(pg_catalog.pg_class.=) 3;
