#################################################################
#								#
# Copyright (c) 2024-2026 YottaDB LLC and/or its subsidiaries.	#
# All rights reserved.						#
#								#
#	This source code contains the intellectual property	#
#	of its copyright holder(s), and is made available	#
#	under a license.  If you do not know the terms of	#
#	the license, please stop and do not read further.	#
#								#
#################################################################

select replace('abca','a','b');
select replace(NULL,'a','b');
select replace('SQL asAdSQL asd SQL','SQL','LQS');
select replace('abca','a','ab');
select replace('aab','bc','to');
select replace('roger cat hello cat asdfasdfcatasdf','cat','dog');
select replace('aabcek','bca','to');
select replace('aabcek','bc','to');

select replace('ABCA','A','B');
select replace(NULL,'A','B');
select replace('sql ASaDsql ASD sql','sql','lqs');
select replace('roger cat hello cat asdfasdfcatasdf','cat',' ');
select replace('abca','c','');
select replace('ABCA','C','');

-- A match that starts inside a partial match
select replace('ababac','abac','x');
select replace('aaab','aab','x');
select replace('aaaab aab ab','aab','<>');
select replace('mississippi','issip','ISSIP');
select replace('äöäöäü','äöäü','ß');

-- Matches that touch each other or the ends of the string, and that overlap
select replace('ababab','ab','x');
select replace('aaaaa','aa','b');
select replace('abcab','ab','');
select replace('abcab','ab','abab');
select replace('ab','abc','x');
