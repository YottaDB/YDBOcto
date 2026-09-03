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

-- Not crosschecked against real Postgres: "x = ANY (value)" (as opposed to "x = ANY (SELECT ...)")
-- is a fudge -- Octo has no real SQL array type, so it always folds to a fixed FALSE result rather
-- than a real membership test (see src/parser.y's "quantified_comparison_predicate"). Real Postgres
-- evaluates real membership, so a live diff would be noise, same rationale as regclass/regtype
-- (TTC002/TJC021).

-- The new "ANY/ALL/SOME against a value" form: parses, warns, and always evaluates FALSE.
SELECT 1 WHERE 1 = ANY ('{1,2,3}');
SELECT 1 WHERE 1 = ALL ('{1,2,3}');
SELECT 1 WHERE 1 <> ANY ('{1,2,3}');

-- The pre-existing "ANY/ALL/SOME against a subquery" form is unaffected by the above: real
-- membership semantics, no warning.
SELECT 1 WHERE 1 = ANY (SELECT 1);
SELECT 1 WHERE 1 = ANY (SELECT 2);
SELECT 1 WHERE 1 = ALL (SELECT 1 UNION SELECT 1);
