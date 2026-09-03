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

-- TQO012 : #1141 : All four regex predicate operators are accepted inside OPERATOR(pg_catalog.op)

select firstname from names where firstname operator(pg_catalog.~) 'Zero';
select firstname from names where firstname operator(pg_catalog.~*) 'zero';
select firstname from names where firstname operator(pg_catalog.!~) 'Zero';
select firstname from names where firstname operator(pg_catalog.!~*) 'zero';
