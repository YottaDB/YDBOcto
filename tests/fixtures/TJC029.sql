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

-- TJC029 : OCTO1237 : Result columns in binary format: date/time types, NULL values and integers that do not fit in an int4
-- The rows are read by TJC029.java. Dates are on both sides of 2000-01-01, which is day 0 of the binary format.

CREATE TABLE TJC029 (id INTEGER PRIMARY KEY, d DATE, t TIME, ttz TIME WITH TIME ZONE, ts TIMESTAMP,
	tstz TIMESTAMP WITH TIME ZONE, i INTEGER) GLOBAL "^TJC029";
INSERT INTO TJC029 VALUES (1, date'2024-02-29', time'12:34:56', time with time zone'12:34:56+05:30',
	timestamp'2024-02-29 12:34:56', timestamp with time zone'2024-02-29 12:34:56+05:30', 2147483647);
INSERT INTO TJC029 VALUES (2, date'1969-07-20', time'23:59:59.123456', time with time zone'23:59:59.123456-08:00',
	timestamp'1969-07-20 20:17:40.123456', timestamp with time zone'1969-07-20 20:17:40.5+00:00', -2147483648);
INSERT INTO TJC029 VALUES (3, date'2000-01-01', time'00:00:00', time with time zone'00:00:00+00:00',
	timestamp'2000-01-01 00:00:00', timestamp with time zone'2000-01-01 00:00:00+00:00', 0);
INSERT INTO TJC029 VALUES (4, date'0001-01-01', time'00:00:00.000001', time with time zone'12:00:00.000001+00:00',
	timestamp'0001-01-01 00:00:00.000001', timestamp with time zone'1900-01-01 00:00:00.000001+00:00', -1);
INSERT INTO TJC029 VALUES (5, date'9999-12-31', time'23:59:59.999999', time with time zone'23:59:59.999999+00:00',
	timestamp'9999-12-31 23:59:59.999999', timestamp with time zone'9999-12-30 23:59:59.999999+00:00', 1);
INSERT INTO TJC029 VALUES (6, NULL, NULL, NULL, NULL, NULL, NULL);

-- Integers of 10, 11, 12 and 18 characters. None fits in an int4, the type rocto reports for an INTEGER column.
CREATE TABLE TJC029B (id INTEGER PRIMARY KEY, i INTEGER) GLOBAL "^TJC029B";
INSERT INTO TJC029B VALUES (1, 2147483648), (2, 12345678901), (3, 123456789012), (4, 123456789012345678);
