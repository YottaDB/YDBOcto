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

-- PART A: an integer key column. The rows below START (5, 6 and 7), and START itself (8) unless STARTINCLUDE is present, are
-- not rows of the tables.
SELECT XECUTE_M_CODE('for i=5:1:12 set ^TWO27a(i)="n"_i');
CREATE TABLE TWO27a (id INTEGER PRIMARY KEY START 8, name VARCHAR) GLOBAL "^TWO27a" READONLY;
CREATE TABLE TWO27ai (id INTEGER PRIMARY KEY START 8 STARTINCLUDE, name VARCHAR) GLOBAL "^TWO27a" READONLY;

-- START alone bounds the walk from below: 9 and 10, in both directions
SELECT id FROM TWO27a WHERE id < 11 ORDER BY id;
SELECT id FROM TWO27a WHERE id < 11 ORDER BY id DESC;
-- With STARTINCLUDE: 8, 9 and 10, in both directions
SELECT id FROM TWO27ai WHERE id < 11 ORDER BY id;
SELECT id FROM TWO27ai WHERE id < 11 ORDER BY id DESC;

-- START is above the lower bound of the condition: 9 to 12
SELECT id FROM TWO27a WHERE id > 6 ORDER BY id;
SELECT id FROM TWO27a WHERE id > 6 ORDER BY id DESC;
SELECT id FROM TWO27a WHERE id >= 6 ORDER BY id;
SELECT id FROM TWO27a WHERE id >= 6 ORDER BY id DESC;
-- With STARTINCLUDE: 8 to 12
SELECT id FROM TWO27ai WHERE id > 6 ORDER BY id;
SELECT id FROM TWO27ai WHERE id > 6 ORDER BY id DESC;
SELECT id FROM TWO27ai WHERE id >= 6 ORDER BY id;
SELECT id FROM TWO27ai WHERE id >= 6 ORDER BY id DESC;

-- START is the lower bound of the condition: only ">=" with STARTINCLUDE has 8
SELECT id FROM TWO27a WHERE id > 8 AND id < 11 ORDER BY id;
SELECT id FROM TWO27a WHERE id >= 8 AND id < 11 ORDER BY id DESC;
SELECT id FROM TWO27ai WHERE id > 8 AND id < 11 ORDER BY id DESC;
SELECT id FROM TWO27ai WHERE id >= 8 AND id < 11 ORDER BY id;

-- START is below the lower bound of the condition: 11 and 12 for ">", 10 to 12 for ">="
SELECT id FROM TWO27a WHERE id > 10 ORDER BY id;
SELECT id FROM TWO27a WHERE id >= 10 ORDER BY id DESC;
SELECT id FROM TWO27ai WHERE id > 10 ORDER BY id DESC;
SELECT id FROM TWO27ai WHERE id >= 10 ORDER BY id;

-- No rows: the range is empty, or it ends below START
SELECT id FROM TWO27ai WHERE id BETWEEN 11 AND 9 ORDER BY id;
SELECT id FROM TWO27ai WHERE id BETWEEN 11 AND 9 ORDER BY id DESC;
SELECT id FROM TWO27ai WHERE id <= 7 ORDER BY id;
SELECT id FROM TWO27ai WHERE id <= 7 ORDER BY id DESC;

-- The lower bound is a column of a table joined before, and is NULL for k = 2: 1|11, 1|12 and 3|8 to 3|12
SELECT XECUTE_M_CODE('set ^TWO27n(1)=11,^TWO27n(2)="",^TWO27n(3)=6');
CREATE TABLE TWO27n (k INTEGER PRIMARY KEY, v INTEGER) GLOBAL "^TWO27n" READONLY;
SELECT n.k, a.id FROM TWO27n n INNER JOIN TWO27ai a ON a.id >= n.v ORDER BY n.k, a.id;
SELECT n.k, a.id FROM TWO27n n INNER JOIN TWO27ai a ON a.id >= n.v ORDER BY n.k, a.id DESC;

-- PART B: a string key column
SELECT XECUTE_M_CODE('for i="a","b","c","d","e","f" set ^TWO27b(i)="n"_i');
CREATE TABLE TWO27b (id VARCHAR PRIMARY KEY START '"b"', name VARCHAR) GLOBAL "^TWO27b" READONLY;
CREATE TABLE TWO27bi (id VARCHAR PRIMARY KEY START '"b"' STARTINCLUDE, name VARCHAR) GLOBAL "^TWO27b" READONLY;

-- c and d, in both directions
SELECT id FROM TWO27b WHERE id < 'e' ORDER BY id;
SELECT id FROM TWO27b WHERE id < 'e' ORDER BY id DESC;
-- With STARTINCLUDE: b, c and d, in both directions
SELECT id FROM TWO27bi WHERE id < 'e' ORDER BY id;
SELECT id FROM TWO27bi WHERE id < 'e' ORDER BY id DESC;
-- START is above the lower bound of the condition: c to f, and with STARTINCLUDE b to f
SELECT id FROM TWO27b WHERE id > 'a' ORDER BY id;
SELECT id FROM TWO27b WHERE id >= 'a' ORDER BY id DESC;
SELECT id FROM TWO27bi WHERE id > 'a' ORDER BY id DESC;
SELECT id FROM TWO27bi WHERE id >= 'a' ORDER BY id;
-- START is below the lower bound of the condition: e and f for ">", d to f for ">="
SELECT id FROM TWO27b WHERE id > 'd' ORDER BY id DESC;
SELECT id FROM TWO27b WHERE id >= 'd' ORDER BY id;
SELECT id FROM TWO27bi WHERE id > 'd' ORDER BY id;
SELECT id FROM TWO27bi WHERE id >= 'd' ORDER BY id DESC;

-- PART C: START STARTINCLUDE at the first subscript of the global, which is negative: nothing comes before it
SELECT XECUTE_M_CODE('for i=-3:1:2 set ^TWO27c(i)="n"_i');
CREATE TABLE TWO27c (id INTEGER PRIMARY KEY START '-3' STARTINCLUDE ENDPOINT 1, name VARCHAR) GLOBAL "^TWO27c" READONLY;
-- -3 to 1, in both directions
SELECT id FROM TWO27c WHERE id >= -5 ORDER BY id;
SELECT id FROM TWO27c WHERE id >= -5 ORDER BY id DESC;
-- -3 to -1, in both directions
SELECT id FROM TWO27c WHERE id < 0 ORDER BY id;
SELECT id FROM TWO27c WHERE id < 0 ORDER BY id DESC;

-- PART D: the second column of a composite key has START, and the walk runs once for each value of the first column
SELECT XECUTE_M_CODE('for i=1,2 for j=1:1:4 set ^TWO27d(i,j)="n"_i_j');
CREATE TABLE TWO27d (id1 INTEGER, id2 INTEGER START 2 STARTINCLUDE, name VARCHAR, PRIMARY KEY (id1, id2)) GLOBAL "^TWO27d" READONLY;
-- 2, 3 and 4 under both 1 and 2
SELECT id1, id2 FROM TWO27d WHERE id2 >= 1 ORDER BY id1, id2;
-- 3 and 2 under 2
SELECT id1, id2 FROM TWO27d WHERE id1 = 2 AND id2 < 4 ORDER BY id2 DESC;

-- PART E: the global has letter subscripts, which sort after the integers and past ENDPOINT. A descending walk passes over them
SELECT XECUTE_M_CODE('for i=5:1:12 set ^TWO27e(i)="n"_i');
SELECT XECUTE_M_CODE('set ^TWO27e("B","n5",5)=""');
CREATE TABLE TWO27e (id INTEGER PRIMARY KEY START 8 ENDPOINT 12, name VARCHAR) GLOBAL "^TWO27e" READONLY;
-- 9 to 12, in both directions
SELECT id FROM TWO27e WHERE id > 6 ORDER BY id;
SELECT id FROM TWO27e WHERE id > 6 ORDER BY id DESC;
-- 12, 11 and 10
SELECT id FROM TWO27e WHERE id >= 10 ORDER BY id DESC;

-- PART F: a START that is the empty string bounds nothing: the ids 0 and below are rows too
CREATE TABLE TWO27f (id INTEGER PRIMARY KEY START '""', name VARCHAR) GLOBAL "^TWO27c" READONLY;
-- -3 to 1, in both directions
SELECT id FROM TWO27f WHERE id < 2 ORDER BY id;
SELECT id FROM TWO27f WHERE id < 2 ORDER BY id DESC;
