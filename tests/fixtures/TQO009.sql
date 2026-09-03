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

-- TQO009 : #1141 : "pg_catalog" is the only schema name accepted inside OPERATOR()
-- Octo has no operator catalog. A schema name can only be accepted or rejected, never
-- resolved. Silently running the built-in operator for a user schema would be wrong. Hence
-- the error below. "public" is rejected too: stock Postgres itself rejects OPERATOR(public.=)
-- with "operator does not exist".

select id from names where id operator(public.=) 3;
select id from names where id operator(nosuchschema.=) 3;
select id from names where id operator(information_schema.=) 3;
select id from names where id operator(names.>) 3;
select firstname from names where firstname operator(public.~) 'Zero';
