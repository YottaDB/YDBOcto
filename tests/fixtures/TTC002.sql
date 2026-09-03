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

-- TTC002 : #1141 : "::schema.typename" CAST syntax, including "::regtype"

-- Schema-qualified ordinary types now parse and work, not just bare types.
select 1::pg_catalog.integer;
select 'x'::pg_catalog.text;

-- The exact chained-cast psql's "\d tablename" query uses:
-- "c.reloftype::pg_catalog.regtype::pg_catalog.text".
select 954::pg_catalog.regtype;
select 954::pg_catalog.regtype::pg_catalog.text;

-- Unqualified "::regtype" still works too, mirroring TJC021's unqualified "::regclass"/"::regproc" coverage.
select 954::regtype;
select NULL::regtype;

-- Whitespace/case insensitivity for the qualified form, mirroring TQO004's coverage for OPERATOR().
select 1::PG_CATALOG.INTEGER;
select 1::Pg_Catalog.Integer;
select 1:: pg_catalog . integer;
select 954::pg_catalog
	.regtype;

-- Unknown schema: ERR_TYPE_SCHEMA_UNKNOWN, not a swallowed/wrong error.
select 1::badschema.integer;
select 1::public.integer;

-- Schema valid, type name unknown: still ERR_INVALID_TYPE, same as the unqualified "::bogus" case.
select 1::pg_catalog.bogus_type;
select 1::bogus_type;
