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

-- TNK06 : OCTO1174 : An empty string computed while the query runs is NULL, and || takes a NULL operand as the empty string

-- ### 1. The data. Row 4 (Joey) has no last name (NULL). No first name is longer than 6 characters.
select * from names;

-- ### 2. A function call that returns the empty string returns NULL. Before YDBOcto#1174, each of these was f.
select concat('','') is null as concat_of_nulls;
select substring('ab',5,1) is null as substring_past_end;
select replace('a','a',NULL) is null as replace_all;
select lpad('abc',0,'x') is null as lpad_to_0;
select current_user is null as current_user_in_octo;

-- ### 3. A string cast to a VARCHAR too short to keep any of it is NULL. Before YDBOcto#1174, this was f.
select cast('abc' as varchar(0)) is null as cast_to_varchar_0;

-- ### 4. In a WHERE clause. Before YDBOcto#1174, the first query returned no rows, and the second only row 4.
-- (Not "select * from names": TCV044 crosschecks each such query of the fixtures with PostgreSQL, which differs here.)
select id, firstname, lastname from names where substring(firstname,9,1) is null;
select id, firstname, lastname from names where substring(lastname,5,1) is null;

-- ### 5. What NULL does that the empty string did not
-- COALESCE skips it. Before YDBOcto#1174, this returned an empty string.
select coalesce(substring('ab',5,1), 'was NULL') as coalesce_skips_it;
-- COUNT(x) does not count it. Before YDBOcto#1174, this returned 6.
select count(substring(firstname,9,1)) as counted from names;
-- substring(lastname,5,1) is NULL for Cool, Burn and Cool (4 characters) and for Joey (no last name), so these are
-- one group / one value. Before YDBOcto#1174, Joey's NULL was a group of its own, apart from the other 3.
select substring(lastname,5,1) as fifth_letter, count(*) from names group by substring(lastname,5,1) order by 1;
select distinct substring(lastname,5,1) as fifth_letter from names order by 1;

-- ### 6. || takes a NULL operand as the empty string, and its result is NULL only if both are NULL.
-- Before YDBOcto#1174, each result was NULL.
select 'a' || NULL as a_or_null, NULL || 'b' as null_or_b;
select '[' || substring('ab',5,1) || ']' as brackets;
select id, firstname || lastname as full_name from names order by id;
select 'a_' || firstname || '_' || lastname || '_b' as joined from names where id = 4;
-- Both operands NULL: the result is NULL. This was the case before YDBOcto#1174 too.
select (NULL || NULL) is null as null_or_null;
select (lastname || substring(firstname,9,1)) is null as both_null from names where id = 4;

-- ### 7. UPDATE ... SET col = <expression>. The plan computes the value inside a larger M expression (see the plan below).
create table tnk06u (id integer primary key, a varchar, b varchar, c varchar);
insert into tnk06u values (1, 'x', 'y', 'z');
update tnk06u set a = substring(a,9,1), b = b || NULL, c = '[' || substring(c,9,1) || ']';
select id, a is null as a_is_null, b, c from tnk06u;

-- ### 8. An EXTRACT column whose function returns the empty string is NULL (the data in ^TNK06 is shown above).
create table tnk06x (id integer primary key, f1 varchar, f2 varchar, f12 varchar extract concat(f1, f2)) global "^TNK06(keys(""id""))" readonly;
select id, f12, f12 is null as f12_is_null from tnk06x order by id;
