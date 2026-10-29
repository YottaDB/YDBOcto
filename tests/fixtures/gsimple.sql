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

-- Accession numbers are stored unpadded. ACNPAD() (accession number pad) returns the padded form users search for.
-- Data is in gsimple.zwr and the function in acn.m.
CREATE FUNCTION ACNPAD(VARCHAR) RETURNS VARCHAR AS $$PAD^acn;
CREATE TABLE gsimple (id INTEGER PRIMARY KEY, accession VARCHAR) GLOBAL "^GSIMPLE(keys(""id""))" READONLY;
