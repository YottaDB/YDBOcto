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

-- TCI114 : tables whose DELIMS (..) have a multi-byte UTF-8 delimiter. The data is that of TX15-G.zwr.

-- A multi-byte character as the outer (level 2) delimiter, which the routine of an expression index extracts.
-- "䀀" is U+4000 (bytes E4.80.80). ^ppu1 nodes are "<v1>䀀<v2>|<v3>䀀<v4>".
CREATE TABLE mbchar (id INTEGER PRIMARY KEY, v2 VARCHAR DELIMS ("|","䀀") PIECES (1,2), v4 VARCHAR DELIMS ("|","䀀") PIECES (2,2))
  GLOBAL "^ppu1(keys(""id""))";
SELECT * FROM mbchar;

-- The same character as the inner (level 1) delimiter, which AIM extracts. The routine extracts the "|" piece.
CREATE TABLE mbinner (id INTEGER PRIMARY KEY, w2 VARCHAR DELIMS ("䀀","|") PIECES (2,1)) GLOBAL "^ppu1(keys(""id""))";
SELECT * FROM mbinner;

-- A string of two multi-byte characters as the outer delimiter.
-- "上下" is U+4E0A U+4E0B (bytes E4.B8.8A E4.B8.8B). ^ppu2 nodes are "<a>上下<b>|<c>上下<d>".
CREATE TABLE mbstr (id INTEGER PRIMARY KEY, d VARCHAR DELIMS ("|","上下") PIECES (2,2)) GLOBAL "^ppu2(keys(""id""))";
SELECT * FROM mbstr;

-- An ASCII character and a multi-byte character in one outer delimiter. ^ppu3 nodes are "<c>Y上<d>|<e>Y上<f>".
CREATE TABLE mbmix (id INTEGER PRIMARY KEY, n VARCHAR DELIMS ("|","Y上") PIECES (1,2)) GLOBAL "^ppu3(keys(""id""))";
SELECT * FROM mbmix;
