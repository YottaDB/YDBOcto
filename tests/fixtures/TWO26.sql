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

-- Row 2 has a NULL name. As strings, '10' comes before '9', and both before 'Alice'.
SELECT XECUTE_M_CODE('set ^TWO26(1)="Alice",^TWO26(2)="",^TWO26(3)="10",^TWO26(4)="9",^TWO26(5)="Bob",^TWO26(6)="Bobby",^TWO26(7)="Carl",^TWO26(8)="Bob"');
SELECT XECUTE_M_CODE('zwrite ^TWO26');
CREATE TABLE TWO26 (id INTEGER PRIMARY KEY, name VARCHAR) GLOBAL "^TWO26" READONLY;

-- An ascending walk with no lower bound starts at "#", the subscript of the NULL values, and moves past it
-- [xref on name] 1|Alice, 3|10 and 4|9
SELECT id, name FROM TWO26 WHERE name < 'Bob' ORDER BY id;

-- A descending walk with no lower bound ends at "#" or "", whichever it reaches first (']"#" is true of both)
-- [xref on name] Bob, Bob, Alice, 9 and 10
SELECT name FROM TWO26 WHERE name < 'Bobby' ORDER BY name DESC;
-- [xref on name] Bob, Bob and Alice
SELECT name FROM TWO26 WHERE name <= 'Bob' ORDER BY name DESC LIMIT 3;

-- A range with both bounds, and one with a lower bound only, in both directions
-- [xref on name] 1|Alice, 3|10, 4|9, 5|Bob and 8|Bob
SELECT id, name FROM TWO26 WHERE name BETWEEN '10' AND 'Bob' ORDER BY id;
-- [xref on name] Alice, Bob, Bob, Bobby and Carl
SELECT name FROM TWO26 WHERE name > '9' ORDER BY name;
-- [xref on name] Carl, Bobby, Bob, Bob, Alice and 9
SELECT name FROM TWO26 WHERE name >= '9' ORDER BY name DESC;

-- A LIKE prefix in both directions. The ascending walk runs its loop body for the prefix itself unless the prefix is
-- empty, which is "#" as a subscript
-- [xref on name] 5|Bob, 6|Bobby and 8|Bob
SELECT id, name FROM TWO26 WHERE name LIKE 'Bo%' ORDER BY id;
-- [xref on name] Bobby, Bob and Bob
SELECT name FROM TWO26 WHERE name LIKE 'Bo%' ORDER BY name DESC;
