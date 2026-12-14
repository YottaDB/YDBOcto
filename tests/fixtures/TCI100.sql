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

-- TCI100 : queries on an expression of a SUBSTR column whose values have multi-byte UTF-8 characters.
-- "head3" is the first 3 CHARACTERS of piece 1. An index entry built from 3 BYTES would match none of these.

-- "Xé日Y" and "Xé日Z": 1-, 2- and 3-byte characters. Their first 3 characters in upper case are "XÉ日".
SELECT label, head3 FROM ux WHERE upper(head3) = 'XÉ日' ORDER BY label;

-- "日本語": all 3-byte characters. "abcdef": bytes and characters are the same. "東京都": the value after the change.
SELECT label, head3 FROM ux WHERE upper(head3) IN ('日本語', 'ABC', '東京都') ORDER BY label;

-- An empty piece 1 is a NULL column
SELECT label, head3 FROM ux WHERE upper(head3) IS NULL ORDER BY label;
