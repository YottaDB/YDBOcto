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
-- Part A: a plain NUMERIC column. AIM coerces each value itself, with force="+" (YDBAIM#105). The global holds
-- "-0.25", "1.50" and "010", which are not canonical numbers, 2 and .5, which are, and an empty value, which is NULL.
SELECT XECUTE_M_CODE('set ^TX29a(1)="-0.25",^TX29a(2)="1.50",^TX29a(3)="010",^TX29a(4)=2,^TX29a(5)=.5,^TX29a(6)=""');
SELECT XECUTE_M_CODE('zwrite ^TX29a');
CREATE TABLE TX29a (id INTEGER PRIMARY KEY, n NUMERIC) GLOBAL "^TX29a(keys(""id""))" READONLY;
-- [no xref] all 6 rows, n as the global holds it: 1|-0.25, 2|1.50, 3|010, 4|2, 5|.5 and the NULL 6|
SELECT * FROM TX29a;
-- [xref] 1|-.25. This query returned no rows: "-0.25" was a string subscript, after every number.
SELECT id, n FROM TX29a WHERE n < 0;
-- [no xref] 1|-0.25
SELECT id, n FROM TX29a WHERE n + 0 < 0;
-- [xref] 2|1.5. This query returned no rows: the cross reference held "1.50", not 1.5.
SELECT id, n FROM TX29a WHERE n = 1.5;
-- [no xref] 2|1.50
SELECT id, n FROM TX29a WHERE n + 0 = 1.5;
-- [xref] 2|1.5, 4|2 and 3|10. This query also returned 1|-0.25.
SELECT id, n FROM TX29a WHERE n > 1;
-- [no xref] 2|1.50, 3|010 and 4|2
SELECT id, n FROM TX29a WHERE n + 0 > 1;
-- [xref] literals that are not canonical numbers themselves find the canonical numbers of the cross reference: 2|1.5
SELECT id, n FROM TX29a WHERE n = 1.50;
-- [no xref] 2|1.50
SELECT id, n FROM TX29a WHERE n + 0 = 1.50;
-- [xref] 3|10
SELECT id, n FROM TX29a WHERE n >= 010;
-- [no xref] 3|010
SELECT id, n FROM TX29a WHERE n + 0 >= 010;
-- [xref] 5|.5, 2|1.5 and 4|2
SELECT id, n FROM TX29a WHERE n BETWEEN 0.50 AND 2.0;
-- [no xref] 2|1.50, 4|2 and 5|.5
SELECT id, n FROM TX29a WHERE n + 0 BETWEEN 0.50 AND 2.0;
-- [xref] 2|1.5 and 3|10
SELECT id, n FROM TX29a WHERE n IN (1.50, 010);
-- [no xref] 2|1.50 and 3|010
SELECT id, n FROM TX29a WHERE n + 0 IN (1.50, 010);
-- [no sort, ascending walk] 1|-.25, 5|.5, 2|1.5, 4|2, 3|10, then the NULL 6|. These queries sorted before.
SELECT id, n FROM TX29a ORDER BY n, id;
-- [no sort, descending walk] the same rows in the other order: 6|, 3|10, 4|2, 2|1.5, 5|.5 and 1|-.25
SELECT id, n FROM TX29a ORDER BY n DESC, id;
-- [xref] 6|. The empty value is under the "" subscript of the cross reference, not coerced to 0.
SELECT id, n FROM TX29a WHERE n IS NULL;
-- [xref] no rows: no value is 0
SELECT id, n FROM TX29a WHERE n = 0;
-- [one value] -.25|10, the first and last values of the cross reference
SELECT MIN(n), MAX(n) FROM TX29a;
-- The cross reference that the queries above used: the canonical number of each value, and "" for the NULL
SELECT XECUTE_M_CODE('do zwriteXref^aimutils("tx29a","n")');

-- ############################################################################################################
-- Part B: a chained DELIMS/PIECES NUMERIC column, piece 1 of piece 2. Its transformation function is the piece
-- step, so it cannot use force="+": PieceOfPieceXform coerces the value after the piece step instead, with its
-- new "n" conversion. The values are those of Part A.
SELECT XECUTE_M_CODE('set ^TX29b(1)="x|-0.25^y",^TX29b(2)="x|1.50^y",^TX29b(3)="x|010^y",^TX29b(4)="x|2^y"');
SELECT XECUTE_M_CODE('set ^TX29b(5)="x|.5^y",^TX29b(6)="x|^y"');
SELECT XECUTE_M_CODE('zwrite ^TX29b');
CREATE TABLE TX29b (id INTEGER PRIMARY KEY, n NUMERIC DELIMS ("|","^") PIECES (2,1)) GLOBAL "^TX29b(keys(""id""))" READONLY;
-- [no xref] all 6 rows, n as the global holds it: 1|-0.25, 2|1.50, 3|010, 4|2, 5|.5 and the NULL 6|
SELECT * FROM TX29b;
-- [xref] 1|-.25
SELECT id, n FROM TX29b WHERE n < 0;
-- [no xref] 1|-0.25
SELECT id, n FROM TX29b WHERE n + 0 < 0;
-- [xref] 2|1.5
SELECT id, n FROM TX29b WHERE n = 1.5;
-- [no xref] 2|1.50
SELECT id, n FROM TX29b WHERE n + 0 = 1.5;
-- [xref] 2|1.5, 4|2 and 3|10
SELECT id, n FROM TX29b WHERE n > 1;
-- [no xref] 2|1.50, 3|010 and 4|2
SELECT id, n FROM TX29b WHERE n + 0 > 1;
-- [no sort, ascending walk] 1|-.25, 5|.5, 2|1.5, 4|2, 3|10, then the NULL 6|
SELECT id, n FROM TX29b ORDER BY n, id;
-- [xref] 6|
SELECT id, n FROM TX29b WHERE n IS NULL;
-- [one value] -.25|10
SELECT MIN(n), MAX(n) FROM TX29b;
-- The cross reference: the canonical number of each value, and "" for the NULL
SELECT XECUTE_M_CODE('do zwriteXref^aimutils("tx29b","n")');

-- ############################################################################################################
-- Part C: a SUBSTR NUMERIC column, characters 3 to 12 of the node. Its transformation function is the $EXTRACT
-- step, so SubstrXform coerces the value after it, with its new "n" conversion. The values are those of Part A.
SELECT XECUTE_M_CODE('set ^TX29c(1)="NN-0.25",^TX29c(2)="NN1.50",^TX29c(3)="NN010",^TX29c(4)="NN2"');
SELECT XECUTE_M_CODE('set ^TX29c(5)="NN.5",^TX29c(6)="NN"');
SELECT XECUTE_M_CODE('zwrite ^TX29c');
CREATE TABLE TX29c (id INTEGER PRIMARY KEY, n NUMERIC SUBSTR 3-12) GLOBAL "^TX29c(keys(""id""))" READONLY;
-- [no xref] all 6 rows, n as the global holds it: 1|-0.25, 2|1.50, 3|010, 4|2, 5|.5 and the NULL 6|
SELECT * FROM TX29c;
-- [xref] 1|-.25
SELECT id, n FROM TX29c WHERE n < 0;
-- [no xref] 1|-0.25
SELECT id, n FROM TX29c WHERE n + 0 < 0;
-- [xref] 2|1.5
SELECT id, n FROM TX29c WHERE n = 1.5;
-- [no xref] 2|1.50
SELECT id, n FROM TX29c WHERE n + 0 = 1.5;
-- [xref] 2|1.5, 4|2 and 3|10
SELECT id, n FROM TX29c WHERE n > 1;
-- [no xref] 2|1.50, 3|010 and 4|2
SELECT id, n FROM TX29c WHERE n + 0 > 1;
-- [no sort, ascending walk] 1|-.25, 5|.5, 2|1.5, 4|2, 3|10, then the NULL 6|
SELECT id, n FROM TX29c ORDER BY n, id;
-- [xref] 6|
SELECT id, n FROM TX29c WHERE n IS NULL;
-- [one value] -.25|10
SELECT MIN(n), MAX(n) FROM TX29c;
-- The cross reference: the canonical number of each value, and "" for the NULL
SELECT XECUTE_M_CODE('do zwriteXref^aimutils("tx29c","n")');

-- ############################################################################################################
-- Part D: a SUBSTR of a piece, characters 2 to 5 of piece 2. It reaches XREFDATA with a separator and a piece
-- number, unlike Part C, and SubstrXform coerces the value after the $EXTRACT step the same way. "0010" has two
-- leading zeros, and the extraction of id 4 is empty, which is NULL.
SELECT XECUTE_M_CODE('set ^TX29d(1)="x|A0010",^TX29d(2)="x|A1.50",^TX29d(3)="x|A2",^TX29d(4)="x|A"');
SELECT XECUTE_M_CODE('zwrite ^TX29d');
CREATE TABLE TX29d (id INTEGER PRIMARY KEY, n NUMERIC PIECE 2 SUBSTR 2-5) GLOBAL "^TX29d(keys(""id""))" READONLY;
-- [no xref] all 4 rows, n as the global holds it: 1|0010, 2|1.50, 3|2 and the NULL 4|
SELECT * FROM TX29d;
-- [xref] 1|10
SELECT id, n FROM TX29d WHERE n = 10;
-- [no xref] 1|0010
SELECT id, n FROM TX29d WHERE n + 0 = 10;
-- [xref] 2|1.5
SELECT id, n FROM TX29d WHERE n = 1.5;
-- [no xref] 2|1.50
SELECT id, n FROM TX29d WHERE n + 0 = 1.5;
-- [xref] 2|1.5, 3|2 and 1|10
SELECT id, n FROM TX29d WHERE n > 1;
-- [no xref] 1|0010, 2|1.50 and 3|2
SELECT id, n FROM TX29d WHERE n + 0 > 1;
-- [no sort, ascending walk] 2|1.5, 3|2, 1|10, then the NULL 4|
SELECT id, n FROM TX29d ORDER BY n, id;
-- [xref] 4|
SELECT id, n FROM TX29d WHERE n IS NULL;
-- [one value] 1.5|10
SELECT MIN(n), MAX(n) FROM TX29d;
-- The cross reference: the canonical number of each value, and "" for the NULL
SELECT XECUTE_M_CODE('do zwriteXref^aimutils("tx29d","n")');

-- ############################################################################################################
-- Part E: a NUMERIC column on a node of its own, ^TX29e(id,1), below the record ^TX29e(id). Its cross reference
-- needs the record specified apart from the value, so its XREFDATA call is type 4 with force="+". Record 5 has no
-- value node, which is NULL: AIM cross references it under "".
SELECT XECUTE_M_CODE('set ^TX29e(1)="a",^TX29e(1,1)="-0.25",^TX29e(2)="b",^TX29e(2,1)="1.50",^TX29e(3)="c"');
SELECT XECUTE_M_CODE('set ^TX29e(3,1)="010",^TX29e(4)="d",^TX29e(4,1)=2,^TX29e(5)="e"');
SELECT XECUTE_M_CODE('zwrite ^TX29e');
CREATE TABLE TX29e (id INTEGER PRIMARY KEY, name VARCHAR PIECE 1, n NUMERIC GLOBAL "^TX29e(keys(""id""),1)" PIECE 1) GLOBAL "^TX29e(keys(""id""))" READONLY;
-- [no xref] all 5 rows, n as the global holds it: 1|a|-0.25, 2|b|1.50, 3|c|010, 4|d|2 and 5|e| with no value node
SELECT * FROM TX29e;
-- [xref] 1|-.25
SELECT id, n FROM TX29e WHERE n < 0;
-- [no xref] 1|-0.25
SELECT id, n FROM TX29e WHERE n + 0 < 0;
-- [xref] 2|1.5
SELECT id, n FROM TX29e WHERE n = 1.5;
-- [no xref] 2|1.50
SELECT id, n FROM TX29e WHERE n + 0 = 1.5;
-- [xref] 2|1.5, 4|2 and 3|10
SELECT id, n FROM TX29e WHERE n > 1;
-- [no xref] 2|1.50, 3|010 and 4|2
SELECT id, n FROM TX29e WHERE n + 0 > 1;
-- [no sort, ascending walk] 1|-.25, 2|1.5, 4|2, 3|10, then the NULL 5|
SELECT id, n FROM TX29e ORDER BY n, id;
-- [xref] 5|, the record with no value node
SELECT id, n FROM TX29e WHERE n IS NULL;
-- [one value] -.25|10
SELECT MIN(n), MAX(n) FROM TX29e;
-- The cross reference: the canonical number of each value, and "" for the record with no value node
SELECT XECUTE_M_CODE('do zwriteXref^aimutils("tx29e","n")');

-- ############################################################################################################
-- Part F: a join of TX29f with the table TX29a of Part A. The value looked up in one table's cross reference comes
-- from a row of the other table, read from its global as the application wrote it: "1.50" and "010" must find the
-- 1.5 and the 10 of TX29a. "7" matches nothing, and the empty value, NULL, matches nothing either. TX29f.val is a
-- READONLY NUMERIC column too, so each order of the join probes a coerced cross reference.
SELECT XECUTE_M_CODE('set ^TX29f(1)="1.50",^TX29f(2)="010",^TX29f(3)=7,^TX29f(4)=""');
SELECT XECUTE_M_CODE('zwrite ^TX29f');
CREATE TABLE TX29f (id INTEGER PRIMARY KEY, val NUMERIC) GLOBAL "^TX29f(keys(""id""))" READONLY;
-- [no xref] all 4 rows: 1|1.50, 2|010, 3|7 and the NULL 4|
SELECT * FROM TX29f;
-- [xref] 1|2 and 2|3, probing the cross reference of TX29a.n
SELECT TX29f.id, TX29a.id FROM TX29f INNER JOIN TX29a ON TX29a.n = TX29f.val ORDER BY TX29f.id, TX29a.id;
-- [no xref] the same pairs
SELECT TX29f.id, TX29a.id FROM TX29f INNER JOIN TX29a ON TX29a.n + 0 = TX29f.val + 0 ORDER BY TX29f.id, TX29a.id;
-- [xref] 2|1 and 3|2, probing the cross reference of TX29f.val
SELECT TX29a.id, TX29f.id FROM TX29a INNER JOIN TX29f ON TX29f.val = TX29a.n ORDER BY TX29a.id, TX29f.id;
-- [no xref] the same pairs
SELECT TX29a.id, TX29f.id FROM TX29a INNER JOIN TX29f ON TX29f.val + 0 = TX29a.n + 0 ORDER BY TX29a.id, TX29f.id;
