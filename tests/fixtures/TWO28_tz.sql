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
-- Part H: a value with a time zone and a column without one, in the time zone America/New_York (UTC-5 in January 1950).
-- The value is converted to the local time before it is looked up. Each condition comes three times: with a cast, with a
-- literal, and inside a CASE, which is checked on each row. All three must give the same rows.
-- a DATE column. Midnight in New York is 5 o'clock in UTC: 2 and 4
SELECT id FROM TWO28a WHERE dob = '1950-01-01 05:00:00+00'::timestamp with time zone;
SELECT id FROM TWO28a WHERE dob = TIMESTAMP WITH TIME ZONE '1950-01-01 05:00:00+00';
SELECT id FROM TWO28a WHERE CASE WHEN dob = '1950-01-01 05:00:00+00'::timestamp with time zone THEN 1 ELSE 0 END = 1;
-- a DATE column. Midnight in UTC is still 1949 in New York: no row
SELECT id FROM TWO28a WHERE dob = '1950-01-01 00:00:00+00'::timestamp with time zone;
SELECT id FROM TWO28a WHERE dob = TIMESTAMP WITH TIME ZONE '1950-01-01 00:00:00+00';
SELECT id FROM TWO28a WHERE CASE WHEN dob = '1950-01-01 00:00:00+00'::timestamp with time zone THEN 1 ELSE 0 END = 1;
-- a TIMESTAMP column. 10 o'clock in New York is 15 o'clock in UTC: 2
SELECT id FROM TWO28d WHERE ts = '1950-01-01 15:00:00+00'::timestamp with time zone;
SELECT id FROM TWO28d WHERE ts = TIMESTAMP WITH TIME ZONE '1950-01-01 15:00:00+00';
SELECT id FROM TWO28d WHERE CASE WHEN ts = '1950-01-01 15:00:00+00'::timestamp with time zone THEN 1 ELSE 0 END = 1;
-- a range on a TIMESTAMP column: 2
SELECT id FROM TWO28d WHERE ts >= '1950-01-01 15:00:00+00'::timestamp with time zone;
SELECT id FROM TWO28d WHERE ts >= TIMESTAMP WITH TIME ZONE '1950-01-01 15:00:00+00';
SELECT id FROM TWO28d WHERE CASE WHEN ts >= '1950-01-01 15:00:00+00'::timestamp with time zone THEN 1 ELSE 0 END = 1;
-- a TIME column. 11 o'clock in New York is 16 o'clock in UTC: 2
SELECT id FROM TWO28d WHERE t = '16:00:00+00'::time with time zone;
SELECT id FROM TWO28d WHERE t = TIME WITH TIME ZONE '16:00:00+00';
SELECT id FROM TWO28d WHERE CASE WHEN t = '16:00:00+00'::time with time zone THEN 1 ELSE 0 END = 1;
-- a join of a TIMESTAMP column with a TIMESTAMP WITH TIME ZONE column. The latter's 10 o'clock in UTC is 5 o'clock in New
-- York, so row 3, with 5 o'clock, joins row 2: 3|2
INSERT INTO TWO28d VALUES (3, 3, 'x', NULL, NULL, TIMESTAMP '1950-01-01 05:00:00', NULL);
SELECT x.id, y.id FROM TWO28d y INNER JOIN TWO28d x ON x.ts = y.tz;
SELECT x.id, y.id FROM TWO28d y INNER JOIN TWO28d x ON CASE WHEN x.ts = y.tz THEN 1 ELSE 0 END = 1;
