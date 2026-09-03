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

-- TQO014 : #1141 : The schema name is optional inside OPERATOR() for the four regex operators too

select firstname from names where firstname operator(~) 'Zero';
select firstname from names where firstname operator(~*) 'zero';
select firstname from names where firstname operator(!~) 'Zero';
select firstname from names where firstname operator(!~*) 'zero';
