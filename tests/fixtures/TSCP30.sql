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

-- TSCP30 : Test UPPER() and LOWER() string functions

select upper('hello world');
select upper('Hello World');
select upper(NULL);
select lower('hello world');
select lower('Hello World');
select lower(NULL);
