;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;								;
; Copyright (c) 2019-2026 YottaDB LLC and/or its subsidiaries.	;
; All rights reserved.						;
;								;
;	This source code contains the intellectual property	;
;	of its copyright holder(s), and is made available	;
;	under a license.  If you do not know the terms of	;
;	the license, please stop and do not read further.	;
;								;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

; Functions that return a fixed value, because Octo does not have the feature they report on.
; Most are correct for Octo, which has one role, no privileges, no recovery, no partitions and no publications.
; Those marked 'stub' give only rough answers. Clients may call them on real rows, so they do not raise errors.
pgArrayLower(array,dimension) QUIT 0	; stub
pgArrayUpper(array,dimension) QUIT 0	; stub
pgBackendPid() QUIT ""	; stub
pgCurrentCatalog() QUIT "octo"
pgCurrentDatabase() QUIT "octo"
pgCurrentSchema() QUIT "public"	; Until schemas are supported (YDBOcto#99 and/or YDBOcto#417)
pgCurrentSchemas(implicit) QUIT ""	; stub
pgEncodingToChar(encnum) QUIT "SQL_ASCII"	; Until pg_database is fully implemented (YDBOcto#417)
pgGenerateSeries(start,stop) QUIT 0	; stub
pgGetConstraintDef(constraintoid,pretty) QUIT ""	; stub
pgGetExpr(a,b,c,d,e,f) QUIT ""	; stub
pgGetPartKeyDef(tableoid) QUIT $ZYSQLNULL	; No partitioned tables
pgGetRuleDef(ruleoid,pretty) QUIT ""	; stub
pgGetUserById(a) QUIT "octo"	; The only role
pgHasDatabasePrivilege(user,database,privilege) QUIT 1	; No privileges, so the two-argument form would also be TRUE
pgIsInRecovery() QUIT 0	; No recovery from backups
pgIsXlogReplayPaused() QUIT 0	; No recovery from backups
pgObjDescription(a,b) QUIT "No description"	; stub: PostgreSQL returns NULL when an object has no description
pgRelationIsPublishable(oid) QUIT 0	; No publications. Also registered for VARCHAR, as psql's \d passes the oid as a quoted string
pgRelationSize(tableoid) QUIT ""	; stub
pgStatGetNumScans(tableoid) QUIT 0	; No statistics collection
pgTableIsVisible(a) QUIT 1	; Until schemas are supported, every table is on the search path
pgTableSpaceLocation(tablespaceoid) QUIT $ZYSQLNULL	; No tablespaces
pgTotalRelationSize(tableoid) QUIT ""	; stub

; Placeholders for PostgreSQL functions that Octo cannot implement yet, mostly because it has no array types.
; Octo rejects a query that calls an unknown function, even if no row would reach the call.
; So these are registered only so that psql's "\d tablename" queries compile.
; Those queries call them only over always-empty catalog tables, so they never run.
; Any call that does run would get a wrong answer, so each raises ERR_FEATURE_NOT_IMPLEMENTED instead.
; Note that "string_agg()" is an aggregate in PostgreSQL, but is registered here as an ordinary function.
pgArrayToString(arr,delim) QUIT $$FeatureNotImplemented("pg_catalog.array_to_string()")
pgGetStatisticsObjDefColumns(stxoid) QUIT $$FeatureNotImplemented("pg_catalog.pg_get_statisticsobjdef_columns()")
pgQuoteIdent(str) QUIT $$FeatureNotImplemented("pg_catalog.quote_ident()")
pgStringAgg(val,delim) QUIT $$FeatureNotImplemented("pg_catalog.string_agg()")

FeatureNotImplemented(feature)	; Raise ERR_FEATURE_NOT_IMPLEMENTED for "feature"
	; Raise ERR_FEATURE_NOT_IMPLEMENTED for "feature". See the FEATURENOTIMPLEMENTED case in "src/ydb_error_check.c".
	SET %ydboctoerror("FEATURENOTIMPLEMENTED",1)=feature	; pass parameter to `src/ydb_error_check.c`
	ZMESSAGE %ydboctoerror("FEATURENOTIMPLEMENTED")
	QUIT ""	; not reached

pgUser()
	; Look up the name of the currently active user. Note that this function currently implements three SQL functions:
	; current_user, current_role, and session_user. This is because Octo presently does not distinguish between roles, users,
	; and session users. If these distinctions are ever implemented, then this function will need to be broken up into several
	; different functions accordingly.
	;
	; Similarly, note also that currently no session_id is needed to look up the username for the current session. This is because the
	; session_id will always be the same, as described in rocto.c where the session_id is created by ydb_incr_s. However, if
	; sessions are distinguished in the future and, accordingly, the session_id may vary, then this code will need to be updated
	; to include the session_id as a subscript for the lookup of the username.
	QUIT $GET(%ydboctosession("user"))

pgRowNumber()
	QUIT $I(%ydboctopgRowNumber)

setConfig(setting,value,local)
	SET %ydboctosession(0,"variables",setting)=value
	QUIT %ydboctosession(0,"variables",setting)

pgRegClass(tablename)
	; -------------------------------------------------------------------------------------------------------------
	; This is a simplistic implementation of "::regclass" that enabled SquirrelSQL to work with JDBC driver 42.6.0.
	; The fully-fledged implementation will have to wait for YDBOcto#967.
	; -------------------------------------------------------------------------------------------------------------
	QUIT:$ZYISSQLNULL(tablename) $ZYSQLNULL
	; Given a "tablename" argument, we need to find its corresponding OID.
	NEW tbl,tbl2,oid
	; Note that a tablename could be of the form "tablename" or "schemaname"."tablename".
	; Check for both forms in the order "schemaname"."tablename" and then just "tablename" by stripping off
	; the schema name (if present) and retrying the search.  This is similar to what "src/find_table.c" does.
	SET tbl=tablename
	FOR  DO  QUIT:(tbl="")!(oid'=0)  SET tbl=$piece(tbl,".",2)
	. set tbl2=$translate(tbl,"""")	; In case schema or table name is surrounded by double-quotes, remove it before checking.
	. SET oid=$get(^%ydboctoschema(tbl2,"pg_class"),0)
	DO:(0=oid)
	.	SET %ydboctoerror("UNKNOWNTABLE",1)=tablename	; pass parameter to `src/ydb_error_check.c`
	.	ZMESSAGE %ydboctoerror("UNKNOWNTABLE")
	QUIT oid

pgRegClassOid(oid)	; Implement "::regclass" from an OID
	; -------------------------------------------------------------------------------------------------------------
	; This is "::regclass" in the OID -> regclass direction (the opposite direction from pgRegClass(), which goes
	; name -> OID). Unlike "regtype", real Postgres's "regclass" pseudo-type IS an OID at the binary/storage level
	; -- it only *displays* differently (as the relation's name) when further cast to ::text. Since Octo has no
	; table-inheritance/partitioning support (see "src/*.c" -- nothing ever INSERTs into "pg_inherits"), the only
	; caller of this overload (psql's "\d tablename" query for "Inherits:"/child tables) always queries an
	; empty "pg_inherits", so this is dead code in practice. Return the OID unchanged; a real name lookup can be
	; added later if necessary (mirroring pgRegClass()'s own reverse direction, scanning "^%ydboctoschema")
	; -------------------------------------------------------------------------------------------------------------
	QUIT oid

pgRegNamespace(oid)	; Implement "::regnamespace" from an OID
	; -------------------------------------------------------------------------------------------------------------
	; "::regnamespace" in the OID direction -- same identity-function reasoning as pgRegClassOid() above (regnamespace
	; IS an oid at the storage level; only ::text formats it as a name). Dead code in practice: the only caller
	; (psql's "\d tablename" query for extended-statistics objects) always queries an empty "pg_statistic_ext"
	; (see octo-seed.sql), so this never actually runs against real data.
	; -------------------------------------------------------------------------------------------------------------
	QUIT oid

pgRegProc(procname)
	; -------------------------------------------------------------------------------------------------------------
	; This is a simplistic implementation of "::regproc" that enabled SquirrelSQL to work with JDBC driver 42.6.0.
	; The fully-fledged implementation will have to wait for YDBOcto#967.
	; -------------------------------------------------------------------------------------------------------------
	; For now we return the procedure/function name as is. This simplistic approach is good enough for right now.
	; Will need to revisit it if/when the need arises.
	QUIT procname

pgRegType(typeoid)	; Implement "::regtype" for psql's \d
	; -------------------------------------------------------------------------------------------------------------
	; This is a simplistic implementation of "::regtype" sufficient for real psql's "\d tablename" query, which
	; casts "reloftype::regtype::text" -- Octo never populates "reloftype" with anything but 0 (no "CREATE TABLE
	; OF type" support), so this branch is dead code in practice, but implementat it since it's just as easy as
	; a stub. The fully-fledged implementation will have to wait for YDBOcto#967.
	; -------------------------------------------------------------------------------------------------------------
	QUIT $$pgFormatType^%ydboctopgfunctions(typeoid,$ZYSQLNULL)

pgFormatType(typeoid,typemod)
	; This implements the "format_type(typeoid,typemod)" function.
	; This function returns the human-readable name of a data type whose oid is "typeoid".
	; For example, "format_type(23,NULL)" would return the string "integer" as the oid of 23 is for the INTEGER type.
	;    The typemod parameter is not applicable for the integer type and so a NULL needs to be passed in for that.
	;    Any non-NULL typemod parameter in that case is ignored by this function.
	; For example, "format_type(1043,34)" would return the string "varchar(30)" as the oid of 1043 is for the VARCHAR type
	;    and the type modified value of "34" implies the VARCHAR is of size 34 - 4 bytes (overhead) = 30.
	; If no data type matches the specified typeoid/typemod combination. the string "???" is returned.
	; See https://pgpedia.info/f/format_type.html for more details
	NEW typename
	; See "PSQL_TypeOid" in "src/octo_types.h" for a list of type oids that Octo currently supports. Those are the
	; ones which are recognized below.
	QUIT:$ZYISSQLNULL(typeoid) "null"	; typemod is ignored in this case
	QUIT:typeoid=16 "boolean"		; typemod is ignored in this case
	QUIT:typeoid=23 "integer"		; typemod is ignored in this case
	IF typeoid=1043 DO  QUIT typename
	.	SET typename="varchar"
	.	; See code in "src/store_table_in_pg_class.c" under "case STRING_TYPE" for how "atttypmod" is updated.
	.	; The below code does the inverse of that logic to get the user specified size.
	.	SET:typemod>4 typename=typename_"("_(typemod-4)_")"
	IF typeoid=1700 DO  QUIT typename
	.	SET typename="numeric"
	.	QUIT:$ZYISSQLNULL(typemod)
	.	; See code in "src/store_table_in_pg_class.c" under "case NUMERIC_TYPE" for how "atttypmod" is updated.
	.	; The below code does the inverse of that logic to get the user specified size.
	.	QUIT:typemod<4		; typemod less than 4 implies an out-of-range value. Handle it by ignoring it.
	.				; Postgres 14 accepts values in the range 0-4 but I suspect that is not intentional.
	.	SET typemod=typemod-4
	.	SET typename=typename_"("_(typemod\(2**16))_","_(typemod#(2**16))_")"
	QUIT:typeoid=1082 "date" ; Refers PSQL_TypeOid_date
	QUIT:typeoid=1083 "time without time zone" ; Refers PSQL_TypeOid_time
	QUIT:typeoid=1266 "time with time zone" ; Refers PSQL_TypeOid_timetz
	QUIT:typeoid=1114 "timestamp without time zone" ; Refers PSQL_TypeOid_timestamp
	QUIT:typeoid=1184 "timestamp with time zone" ; Refers PSQL_TypeOid_timestamptz
	QUIT "unknown"

pgGetIndexDef(indexrelid,colno,pretty)	; Implement pg_catalog.pg_get_indexdef()
	; This implements the "pg_catalog.pg_get_indexdef()" function.
	; See https://pgpedia.info/p/pg_get_indexdef.html for more details.
	; Octo only supports the whole-index form (colno=0, or NULL).
	; That's all "\d tablename" ever requests.
	; A per-column call (colno>0, used by e.g. pg_dump) is not implemented.
	QUIT:'$ZYISSQLNULL(colno)&(colno'=0) $ZYSQLNULL
	; A NULL oid names no index. It cannot be a subscript below (ZYSQLNULLNOTVALID). A LEFT JOIN on "pg_index" passes
	; one for each row that has no index.
	QUIT:$ZYISSQLNULL(indexrelid) $ZYSQLNULL
	; Look up the index's own pg_class row for its name, and its pg_index row for indrelid.
	; The "USING btree (...)" tail comes from the index record, via defSuffix^%ydboctoIndex.
	NEW indexclassrow,indexrow,indrelid,tableclassrow,indexname,tablename
	SET indexclassrow=$GET(^%ydboctoocto("tables","pg_catalog","pg_class",indexrelid))
	QUIT:indexclassrow="" $ZYSQLNULL
	SET indexrow=$GET(^%ydboctoocto("tables","pg_catalog","pg_index",indexrelid))
	QUIT:indexrow="" $ZYSQLNULL
	SET indexname=$PIECE(indexclassrow,"|",1)
	SET indrelid=$PIECE(indexrow,"|",2)
	; Look up the target table's pg_class row, for its name, via indrelid.
	SET tableclassrow=$GET(^%ydboctoocto("tables","pg_catalog","pg_class",indrelid))
	QUIT:tableclassrow="" $ZYSQLNULL
	SET tablename=$PIECE(tableclassrow,"|",1)
	QUIT "CREATE INDEX "_indexname_" ON "_tablename_$$defSuffix^%ydboctoIndex(indexname)

pgSubString(str,start,len)	;
	; This implements the Postgres "substring" function.
	; See https://www.postgresql.org/docs/9.1/functions-string.html for more details.
	; Returns substring starting from "start" up to a length of "len".
	; If "len" is omitted, returns the string from "start" to end.
	; If "start" is omitted, returns the entire string.
	QUIT:$ZYISSQLNULL(str) $ZYSQLNULL
	QUIT:$ZYISSQLNULL(start) $ZYSQLNULL
	QUIT:$ZYISSQLNULL(len) $ZYSQLNULL
	QUIT:'$data(start) str
	IF '$data(len) DO  QUIT $EXTRACT(str,start,$LENGTH(str))
	. IF (0>=start) SET start=1
	ZMESSAGE:(0>len) %ydboctoerror("NEGATIVESUBSTRINGLENGTH")
	IF (0>=start) SET len=start+len-1,start=1
	ELSE  SET len=start+len-1
	QUIT $EXTRACT(str,start,len)
