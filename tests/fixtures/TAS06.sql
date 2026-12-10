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

-- TAS06 : OCTO141 : ARRAY as the left operand of BETWEEN, which Octo copies when it parses the query

-- "x BETWEEN low AND high" is parsed as "x >= low AND x <= high", with a copy of x for the second comparison.
-- "x NOT BETWEEN low AND high" is parsed as "x < low OR x > high", with a copy of x likewise.
-- Here x is an ARRAY, and each query is one that failed when "copy_sql_statement()" could not copy an ARRAY.
-- 1 is between 0 and 2. So the first query returns one row, the second returns every row of names, and the third returns
-- false for every row of names.
SELECT 1 WHERE ARRAY(SELECT 1) BETWEEN ARRAY(SELECT 0) AND ARRAY(SELECT 2);
SELECT id FROM names WHERE ARRAY(SELECT 1) BETWEEN ARRAY(SELECT 0) AND ARRAY(SELECT 2) ORDER BY id;
SELECT id, ARRAY(SELECT 1) NOT BETWEEN ARRAY(SELECT 0) AND ARRAY(SELECT 2) FROM names ORDER BY id;
