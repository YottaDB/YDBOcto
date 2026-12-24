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

-- ############################################################################################################
-- Part A: a DATE column with an index. Rows 2 and 4 have the same date, row 5 has no date.
CREATE TABLE TWO28a (id INTEGER PRIMARY KEY, dob DATE, name VARCHAR);
CREATE INDEX TWO28a_dob ON TWO28a (dob);
INSERT INTO TWO28a VALUES (1, DATE '1949-12-31', 'Ann'), (2, DATE '1950-01-01', 'Bob'), (3, DATE '1950-01-02', 'Cat'), (4, DATE '1950-01-01', 'Dan'), (5, NULL, 'Eve');
SELECT * FROM TWO28a;
-- [index] a date literal, for comparison with the casts below: 2 and 4
SELECT id FROM TWO28a WHERE dob = DATE '1950-01-01';
-- [index] the same date as a cast: 2 and 4
SELECT id FROM TWO28a WHERE dob = '1950-01-01'::date;
-- [index] the same with CAST: 2 and 4
SELECT id FROM TWO28a WHERE dob = CAST('1950-01-01' AS date);
-- [index] the cast on the left: 2 and 4
SELECT id FROM TWO28a WHERE '1950-01-01'::date = dob;
-- [index] a cast of a cast: 2 and 4
SELECT id FROM TWO28a WHERE dob = '1950-01-01 10:20:30'::timestamp::date;
-- [index, walk] one bound: 2, 4 and 3
SELECT id FROM TWO28a WHERE dob >= '1950-01-01'::date;
-- [index, walk] the cast on the left, so the bound is an upper one: 1
SELECT id FROM TWO28a WHERE '1950-01-01'::date > dob;
-- [index, walk] two bounds: 1, 2 and 4
SELECT id FROM TWO28a WHERE dob BETWEEN '1949-12-31'::date AND '1950-01-01'::date;
-- [index, walk] two bounds, in descending order with no sort: 3, then 2 and 4
SELECT id, dob FROM TWO28a WHERE dob > '1949-12-31'::date AND dob <= '1950-01-02'::date ORDER BY dob DESC;
-- [index] each side of an OR: 1 and 3
SELECT id FROM TWO28a WHERE dob = '1949-12-31'::date OR dob = '1950-01-02'::date;
-- [index] a date that no row has: no row
SELECT id FROM TWO28a WHERE dob = '2000-01-01'::date;
-- [no index] the cast is of the column, not of a value: 2 and 4
SELECT id FROM TWO28a WHERE dob::timestamp = TIMESTAMP '1950-01-01 00:00:00';
-- [index] UPDATE, then DELETE, of the rows with a date
UPDATE TWO28a SET name = 'Zed' WHERE dob = '1950-01-02'::date;
DELETE FROM TWO28a WHERE dob = '1949-12-31'::date;
-- 2, 3 with the name Zed, 4 and 5
SELECT * FROM TWO28a;

-- ############################################################################################################
-- Part B: a comparison with NULL is never true, so none of these gives a row. Row 5 has no date and gets no name here.
UPDATE TWO28a SET name = NULL WHERE id = 5;
CREATE INDEX TWO28a_name ON TWO28a (name);
-- [index] no row, with NULL and with an empty string, which Octo treats as NULL
SELECT id FROM TWO28a WHERE name = NULL::varchar;
SELECT id FROM TWO28a WHERE name = ''::varchar;
-- [index, walk] no row, for a range with one bound, in both directions, and for one with two bounds
SELECT id FROM TWO28a WHERE name > ''::varchar;
SELECT id FROM TWO28a WHERE name <= ''::varchar;
SELECT id FROM TWO28a WHERE name BETWEEN 'A'::varchar AND ''::varchar;
-- [key] no row, on a primary key column
SELECT id FROM TWO28a WHERE id = NULL::integer;
SELECT id FROM TWO28a WHERE id >= NULL::integer;

-- ############################################################################################################
-- Part C: outer joins
-- [index] in the ON: each of the rows 2 to 5 of x, with the rows 2 and 4 of y
SELECT x.id, y.id FROM TWO28a x LEFT JOIN TWO28a y ON y.dob = '1950-01-01'::date ORDER BY x.id, y.id;
-- in the ON, with NULL: each of the rows 2 to 5 of x, with no row of y
SELECT x.id, y.id FROM TWO28a x LEFT JOIN TWO28a y ON y.name = ''::varchar ORDER BY x.id, y.id;
-- in the WHERE: only the row 3 of x has a row of y with that date
SELECT x.id, y.id FROM TWO28a x LEFT JOIN TWO28a y ON x.id = y.id WHERE y.dob = '1950-01-02'::date;
-- in an INNER JOIN: 3|3
SELECT x.id, y.id FROM TWO28a x INNER JOIN TWO28a y ON x.id = y.id AND y.dob = '1950-01-02'::date;
-- in a sub-query: 2 and 4
SELECT id FROM TWO28a WHERE id IN (SELECT y.id FROM TWO28a y WHERE y.dob = '1950-01-01'::date);

-- ############################################################################################################
-- Part D: the other types
CREATE TABLE TWO28d (id INTEGER PRIMARY KEY, n NUMERIC, s VARCHAR, b BOOLEAN, t TIME, ts TIMESTAMP, tz TIMESTAMP WITH TIME ZONE);
INSERT INTO TWO28d VALUES (1, 1.5, '5', TRUE, TIME '10:00:00', TIMESTAMP '1950-01-01 00:00:00', TIMESTAMP WITH TIME ZONE '1950-01-01 00:00:00+00'), (2, 2, '05', FALSE, TIME '11:00:00', TIMESTAMP '1950-01-01 10:00:00', TIMESTAMP WITH TIME ZONE '1950-01-01 10:00:00+00'), (5, -5, 'abc', NULL, NULL, NULL, NULL);
SELECT * FROM TWO28d;
-- [key] INTEGER: 5
SELECT id FROM TWO28d WHERE id = '5'::integer;
-- [key] a cast that rounds, 1.5 to 2: 2
SELECT id FROM TWO28d WHERE id = 1.5::integer;
-- [key] a sign before a cast: no row
SELECT id FROM TWO28d WHERE id = -'5'::integer;
-- [key, walk] 2 and 5
SELECT id FROM TWO28d WHERE id > '1'::integer;
-- [xref] NUMERIC: 1
SELECT id FROM TWO28d WHERE n = '1.50'::numeric;
-- [xref] NUMERIC with a precision and a scale, which round 1.49 to 1.5: 1
SELECT id FROM TWO28d WHERE n = 1.49::numeric(3,1);
-- [xref] a sign before a cast: 5
SELECT id FROM TWO28d WHERE n = -'5'::numeric;
-- [xref] VARCHAR: 1, and not 2 ('05')
SELECT id FROM TWO28d WHERE s = 5::varchar;
-- [xref] VARCHAR with a size, which cuts 'abcdef' to 'abc': 5
SELECT id FROM TWO28d WHERE s = 'abcdef'::varchar(3);
-- [xref, walk] VARCHAR: 5
SELECT id FROM TWO28d WHERE s > 5::varchar;
-- [xref] BOOLEAN: 1, then 2
SELECT id FROM TWO28d WHERE b = 'yes'::boolean;
SELECT id FROM TWO28d WHERE b = 0::boolean;
-- [xref] TIME: 2
SELECT id FROM TWO28d WHERE t = '11:00:00'::time;
-- [xref] TIMESTAMP: 2
SELECT id FROM TWO28d WHERE ts = '1950-01-01 10:00:00'::timestamp;
-- [xref] TIMESTAMP WITH TIME ZONE: 2, also when the value is given in another time zone
SELECT id FROM TWO28d WHERE tz = '1950-01-01 10:00:00+00'::timestamp with time zone;
SELECT id FROM TWO28d WHERE tz = '1950-01-01 12:00:00+02'::timestamp with time zone;

CREATE TABLE TWO28e (id INTEGER PRIMARY KEY, s VARCHAR, tz TIME WITH TIME ZONE);
INSERT INTO TWO28e VALUES (1, 'true', TIME WITH TIME ZONE '10:00:00+00'), (2, '1950-01-01', TIME WITH TIME ZONE '11:00:00+00'), (3, NULL, NULL);
SELECT * FROM TWO28e;
-- [xref] BOOLEAN to VARCHAR: 1
SELECT id FROM TWO28e WHERE s = TRUE::varchar;
-- [xref] DATE to VARCHAR: 2
SELECT id FROM TWO28e WHERE s = (DATE '1950-01-01')::varchar;
-- [xref] VARCHAR with a size of 0, which leaves an empty string, i.e. NULL: no row, so not 3
SELECT id FROM TWO28e WHERE s = 'abc'::varchar(0);
-- [xref] TIME WITH TIME ZONE: 2, also when the value is given in another time zone
SELECT id FROM TWO28e WHERE tz = '11:00:00+00'::time with time zone;
SELECT id FROM TWO28e WHERE tz = '13:00:00+02'::time with time zone;

-- ############################################################################################################
-- Part E: a cast to a date/time type other than that of the column
-- a DATE column and a timestamp: midnight is 2 and 4, 10 o'clock is no row
SELECT id FROM TWO28a WHERE dob = '1950-01-01 00:00:00'::timestamp;
SELECT id FROM TWO28a WHERE dob = '1950-01-01 10:00:00'::timestamp;
-- a DATE column and a timestamp with time zone: 2 and 4
SELECT id FROM TWO28a WHERE dob = '1950-01-01 00:00:00+00'::timestamp with time zone;
-- a TIMESTAMP column and a date: 1
SELECT id FROM TWO28d WHERE ts = '1950-01-01'::date;
-- a range on a TIMESTAMP column that starts at a date: 1 and 2
SELECT id FROM TWO28d WHERE ts >= '1950-01-01'::date;
-- a TIMESTAMP column and a timestamp with time zone: 2
SELECT id FROM TWO28d WHERE ts = '1950-01-01 10:00:00+00'::timestamp with time zone;
-- a TIMESTAMP WITH TIME ZONE column and a date: 1
SELECT id FROM TWO28d WHERE tz = '1950-01-01'::date;
-- a TIMESTAMP WITH TIME ZONE column and a timestamp: 2
SELECT id FROM TWO28d WHERE tz = '1950-01-01 10:00:00'::timestamp;

-- ############################################################################################################
-- Part F: a cast on both sides and no column: all rows, then no row
SELECT id FROM TWO28d WHERE '1'::integer = 1;
SELECT id FROM TWO28d WHERE 1::integer = -'1'::integer;

-- ############################################################################################################
-- Part G: a DATE primary key column of a READONLY table, whose global holds the dates as text. Only the cross reference
-- of the column can serve a condition on it. Then, with two key columns, one on the second.
SELECT XECUTE_M_CODE('set ^TWO28g("1950-01-01")=1,^TWO28g("1950-01-02")=2');
CREATE TABLE TWO28g (d DATE PRIMARY KEY, v INTEGER PIECE 1) GLOBAL "^TWO28g(keys(""d""))" READONLY;
-- [xref] 1950-01-02|2
SELECT * FROM TWO28g WHERE d = '1950-01-02'::date;
CREATE TABLE TWO28k (a INTEGER, b INTEGER, v INTEGER, PRIMARY KEY (a, b));
INSERT INTO TWO28k VALUES (1, 1, 11), (1, 2, 12), (2, 1, 21), (2, 2, 22);
-- [xref of b] 12 and 22
SELECT v FROM TWO28k WHERE b = '2'::integer;
-- [both keys] 21
SELECT v FROM TWO28k WHERE a = '2'::integer AND b = '1'::integer;
