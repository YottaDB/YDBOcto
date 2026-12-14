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

-- TCI074 : queries that use expression indexes return the same rows as PostgreSQL

select * from names where upper(firstName) = 'ZERO' order by id;
select id from names where 'ACID' = upper(firstName);
select * from names where upper(firstName) in ('ZERO', 'JOEY') order by id;
select * from names where upper(lastName) is null;
select * from names where length(firstName) = 4 order by id;
select * from names where upper(firstName) = 'NOBODY';
