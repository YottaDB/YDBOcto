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

-- TQO015 : #1141 : OPERATOR() is case and whitespace insensitive for the four regex operators too

select firstname from names where firstname OPERATOR(PG_CATALOG.~) 'Zero';
select firstname from names where firstname OpErAtOr(Pg_CaTaLoG.~*) 'zero';
select firstname from names where firstname operator ( pg_catalog . !~ ) 'Zero';
select firstname from names where firstname operator(
	pg_catalog.!~*
) 'zero';
