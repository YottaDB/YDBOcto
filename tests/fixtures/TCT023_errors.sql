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

-- TCT023_errors : quoted strings that must stay a type mismatch even with the new coercion

-- Not an integer at all -- stays a mismatch.
select * from names where id = 'notanumber';

-- NUMERIC_LITERAL-shaped (has a '.') against an INTEGER column -- int4in() itself rejects a decimal point in real
-- Postgres, so this stays a mismatch too rather than being coerced.
select * from names where id = '1.0';

-- Signed quoted literal -- out of scope (the lexer's own INTEGER_LITERAL/NUMERIC_LITERAL grammar never includes a
-- leading sign), stays a mismatch.
select * from names where id = '-1';
