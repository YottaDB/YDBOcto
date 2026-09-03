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

-- TCT023 : coerce a quoted numeric-string literal against an INTEGER column, without an explicit CAST

select * from names where id = '1';
select * from names where '1' = id;
select * from names where id <> '1';
select * from names where '1' <> id;
select * from names where id < '2';
select * from names where id > '2';
select * from names where id <= '1';
select * from names where id >= '1';
