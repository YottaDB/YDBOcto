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

-- TQO013 : #1141 : The bare and qualified form of each regex operator select the same rows
-- Each query is the symmetric difference of the two forms of one operator. All of them
-- return 0 rows. Mirrors TQO005's approach for the comparison operators.

(select firstname from names where firstname ~ 'Zero' except select firstname from names where firstname operator(pg_catalog.~) 'Zero')
  union (select firstname from names where firstname operator(pg_catalog.~) 'Zero' except select firstname from names where firstname ~ 'Zero');

(select firstname from names where firstname ~* 'zero' except select firstname from names where firstname operator(pg_catalog.~*) 'zero')
  union (select firstname from names where firstname operator(pg_catalog.~*) 'zero' except select firstname from names where firstname ~* 'zero');

(select firstname from names where firstname !~ 'Zero' except select firstname from names where firstname operator(pg_catalog.!~) 'Zero')
  union (select firstname from names where firstname operator(pg_catalog.!~) 'Zero' except select firstname from names where firstname !~ 'Zero');

(select firstname from names where firstname !~* 'zero' except select firstname from names where firstname operator(pg_catalog.!~*) 'zero')
  union (select firstname from names where firstname operator(pg_catalog.!~*) 'zero' except select firstname from names where firstname !~* 'zero');
