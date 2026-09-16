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

-- Octo treats the empty string '' the same as NULL (see src/octo_types.h NUL_VALUE), so unlike
-- real Postgres, upper('')/lower('') return NULL here. Verified against a static reference
-- instead of crosschecked against Postgres, matching the REPLACE() precedent in TSCP29_empty_string.
select upper('');
select lower('');
