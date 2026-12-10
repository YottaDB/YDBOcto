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

SELECT * FROM names WHERE lastName = 'Cool' ORDER BY id;
SELECT * FROM names WHERE firstName = 'Zero' ORDER BY id;
CREATE INDEX names_firstName ON names (firstName);
CREATE INDEX idx_upper ON names (upper(lastName));
