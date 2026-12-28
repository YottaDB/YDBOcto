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

-- === A second query on the same line, without a space before it ===
-- Expect nosuch to be marked.
-- Wrong: the underline starts one character too early.
SELECT 1;SELECT nosuch FROM names;

-- === The same with three spaces before the second query ===
-- Expect nosuch to be marked.
-- Wrong: the underline starts two characters too late.
SELECT 1;   SELECT nosuch FROM names;

-- === The first query starts after spaces, the second one does not ===
-- Expect nosuch to be marked.
-- Wrong: the underline starts two characters too late, as the spaces before the first query still count.
   SELECT 1;SELECT nosuch FROM names;

-- === A second query on the same line, with the error on its last line ===
-- Expect nosuch to be marked in LINE 3:3, which is line 3 of the input, and also of the query.
-- Wrong: the underline starts one character too early.
SELECT 1; SELECT id
FROM names
WHERE nosuch = 1;

-- === A tab before the query ===
-- Expect nosuch to be marked.
	SELECT id, nosuch FROM names;

-- === Letters of 2 bytes before the error ===
-- Expect nosuch to be marked.
-- Wrong: the underline starts 4 characters too late, one for each of these letters.
SELECT 'żółć', nosuch FROM names;

-- === The expression that is wrong continues on the next line ===
-- Expect the underline to start at CAST, and to end with the line that is shown.
-- Wrong: there is no underline.
CREATE INDEX names_date ON names (CAST(firstName
  AS DATE));

-- === A string that has two quotes and a newline ===
-- Expect the first line of the string to be marked, from its opening quote on.
SELECT id FROM names WHERE id = 1 'it''s
 long';

-- === An empty string ===
-- Expect both quotes to be marked.
SELECT id FROM names WHERE id IS '';
