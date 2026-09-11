;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;								;
; Copyright (c) 2026 YottaDB LLC and/or its subsidiaries.	;
; All rights reserved.						;
;								;
;	This source code contains the intellectual property	;
;	of its copyright holder(s), and is made available	;
;	under a license.  If you do not know the terms of	;
;	the license, please stop and do not read further.	;
;								;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

; -------------------------------------------------------------
; The one writer and the one deleter of index records.
;
; Every index has one record, whether CREATE INDEX made it or a query's automatic cross reference did:
;   ^%ydboctoschema(name)="INDEX" or "AUTOINDEX"
;   ^%ydboctoschema(name,"table")=table name
;   ^%ydboctoschema(name,"columns")=column count
;   ^%ydboctoschema(name,"columns",n)=display text of column n
;   ^%ydboctoschema(name,"cachekeys",n)=key of column n's cross reference in ^%ydbAIMOctoCache(table,key)
;   ^%ydboctoschema(name,"pg_class")=oid of its pg_class and pg_index rows
; Native \d reads the record. The derived entries below let ROcto's \d read the same data, and they let a table find
; its indexes. They are written and deleted only here, in one transaction with the record, so they cannot disagree:
;   ^%ydboctoocto("tables","pg_catalog","pg_class",oid) and ^%ydboctoocto("tables","pg_catalog","pg_index",oid)
;   ^%ydboctoocto("tableindexdependency",table,name)
; These are stored, as SQL reads the pg_catalog rows directly, and a table's indexes must be found without a scan.
; pg_get_indexdef()'s "USING btree (...)" text is not stored. defSuffix() builds it from the record on each call.
; Nor is the "indexprs" column of pg_index, which indexprs() builds the same way.
; Each function an expression index uses also gets two entries, written and deleted in that same transaction.
; Example, where "ACNPAD" is the function name, "%ydboctoFN..." its hash, and "gsimple_pad" an index on table "gsimple":
;   ^%ydboctoocto("functionindexdependency","ACNPAD","%ydboctoFNxK2...","gsimple_pad")="gsimple"
;   ^%ydboctoocto("indexdependency","gsimple_pad","functions","ACNPAD","%ydboctoFNxK2...")=""
; The first makes DROP FUNCTION fail while the index exists, and names the table in its error.
; The second lets deleteIndex() find the first without walking every function.
; ^%ydbAIMOctoCache(table,key) holds only the state of the built cross reference.
; A cross reference stays while the record of a CREATE INDEX object names it.
; -------------------------------------------------------------

%ydboctoIndex	; Not an entry point: call one of its labels
	QUIT

storeIndex(indexName,tableName,indkey,text)	; Store the index record of a CREATE INDEX
	; Called by CREATE INDEX (store_index_in_pg_catalog() C function), which sets %ydboctoIndexDef first.
	; Before that, qualify_create_index_expression() C function sets %ydboctoIndexDependency(fn,hash) for each function used.
	; Adopting a column's automatic cross reference replaces its record, so \d and pg_catalog show one index.
	; "text" is the CREATE INDEX statement. A plan-format upgrade re-parses it to regenerate expression transform routines
	; (see regenerate_index_expression_routines() C function). Process start re-parses it too, to rebuild the
	; cross references of every index after the AIM region was recreated (see repair_index_xrefs() C function).
	; Storing it in this transaction means a crash cannot leave an index without its text.
	; Its layout matches store_table_definition() C function: fragments of MAX_DEFINITION_FRAGMENT_SIZE (32768) bytes.
	; The same transaction marks each column's cross reference complete, which its build did not (see the
	; "%ydboctoForcedIndexBuild" check in "tmpl_physical_plan.ctemplate"). So the planner ignores an xref until it's built.
	; It also kills the build marker (see "_ydboctoLock.m"), whose index name the stored record now reserves.
	; And it starts a new index generation of the table, so the next query on it gets a new plan, which uses the index
	; (see newIndexGen^%ydboctoDiscard). The caller holds no DDL lock, so plans are not discarded: a query may run one
	; meanwhile. A crash then leaves either no index and the old generation, or the index and a new one.
	NEW num,fn,hash,len,i,key
	TSTART ()
	SET num="" FOR  SET num=$ORDER(%ydboctoIndexDef("cachekeys",num))  QUIT:""=num  DO
	. SET key=%ydboctoIndexDef("cachekeys",num)
	. DO deleteAutoIndex(tableName,key)
	. SET:$DATA(^%ydbAIMOctoCache(tableName,key)) ^%ydbAIMOctoCache(tableName,key,"completed?")=1
	KILL ^%ydboctoocto("indexbuild",tableName)
	DO newIndexGen^%ydboctoDiscard(tableName)
	DO storeRecord(indexName,tableName,"INDEX",indkey)
	; Store the CREATE INDEX text
	SET len=$ZLENGTH(text)
	FOR i=0:1 QUIT:i*32768'<len  SET ^%ydboctoschema(indexName,"text",i)=$ZEXTRACT(text,i*32768+1,i+1*32768)
	SET ^%ydboctoschema(indexName,"text_length")=len
	; Store the entries for the functions the index uses (see the top of this file)
	SET fn="" FOR  SET fn=$ORDER(%ydboctoIndexDependency(fn))  QUIT:""=fn  DO
	. SET hash="" FOR  SET hash=$ORDER(%ydboctoIndexDependency(fn,hash))  QUIT:""=hash  DO
	. . SET ^%ydboctoocto("functionindexdependency",fn,hash,indexName)=tableName
	. . SET ^%ydboctoocto("indexdependency",indexName,"functions",fn,hash)=""
	TCOMMIT
	KILL %ydboctoIndexDef,%ydboctoIndexDependency
	QUIT

storeAutoIndex(tableName,column,attnum)	; Store the record of an automatic index after a query built its cross reference
	; Called by a generated xrefPlan after a query builds a cross reference (see autoBuild^%ydboctoLock), including a
	; rebuild from a cached plan. A CREATE INDEX build does not call it (see the "%ydboctoForcedIndexBuild" check in
	; "tmpl_physical_plan.ctemplate").
	; In one transaction, it records the automatic index, marks the cross reference complete, and starts a new index
	; generation of the table if a plan scans the table because the cross reference was incomplete (see
	; newIndexGenIfScanned^%ydboctoDiscard). So queries that scanned the table while it was built get a new plan, which
	; uses it. A crash then leaves either an incomplete cross reference, which the next query builds again, or a complete
	; one and a new generation.
	; So the cross reference has a record whichever query path built it. The record outlives the cross reference only
	; when the AIM region is recreated or an index-format upgrade discards the AIM data. The next process start then
	; builds the cross reference again (see listRebuilds()).
	; Its name is "<table>_<column>_autoindex". If a table, a view or another index has that name, it takes the next free
	; name (see freeAutoIndexName()). So \d and pg_catalog list every automatic index, and DROP INDEX can name it.
	; "attnum" is the pg_attribute number of the column. It is 0 for a cross reference that gets no record: that of an
	; expression, or of a column of one of Octo's own catalog tables (see "tmpl_physical_plan.ctemplate").
	NEW %ydboctoIndexDef
	SET %ydboctoIndexDef("columns",1)=column,%ydboctoIndexDef("cachekeys",1)=column
	; The build lock keeps other automatic builds of the table out, but the transaction still makes the checks atomic
	; with a CREATE INDEX of another table that stores its record meanwhile.
	TSTART ()
	; Store only if index not already recorded
	IF attnum DO:'$$indexOnXref(tableName,column,0) storeRecord($$freeAutoIndexName(tableName,column),tableName,"AUTOINDEX",attnum)
	SET ^%ydbAIMOctoCache(tableName,column,"completed?")=1
	DO newIndexGenIfScanned^%ydboctoDiscard(tableName)
	TCOMMIT
	QUIT

freeAutoIndexName(tableName,column)	; Return a name for the automatic index of "column" that no table, view or index has
	; Returns "<table>_<column>_autoindex" if it is free. Else returns the first free name with a number after it, as
	; PostgreSQL does for an index it names: "<table>_<column>_autoindex1", then "<table>_<column>_autoindex2" and so on.
	; See autoIndexName() for how a long name is trimmed.
	; The caller is in a transaction, so no other process takes the returned name before the caller stores it.
	; A name that a CREATE INDEX build reserves is not free either, though its record is not stored yet. That build holds
	; no DDL lock, so queries build automatic indexes meanwhile. storeIndex() would then write its record over this one.
	NEW number,name
	SET name=$$autoIndexName(tableName,column,"")
	FOR number=1:1  QUIT:$$nameFree(name)  SET name=$$autoIndexName(tableName,column,number)
	QUIT name

autoIndexName(tableName,column,number)	; Return the name "<table>_<column>_autoindex<number>" of an automatic index
	; "number" is "" for none. Like PostgreSQL's "makeObjectName()", it keeps the label and number whole.
	; A name is at most 63 bytes (OCTO_MAX_IDENT in octo.h). If it is too long, this trims the longer of the table and
	; column names (the column if they tie), one byte at a time. So each column of a long table still gets a distinct
	; name that shows the column. Then it backs each trimmed name up to the start of a UTF-8 character, so a trim never
	; splits one. $ZEXTRACT() and $ZASCII() count bytes, so the result is the same with "ydb_chset" M or UTF-8.
	NEW room,tableLen,columnLen,longer
	SET room=63-$ZLENGTH("__autoindex"_number),tableLen=$ZLENGTH(tableName),columnLen=$ZLENGTH(column)
	FOR  QUIT:tableLen+columnLen'>room  SET longer=tableLen>columnLen,tableLen=tableLen-longer,columnLen=columnLen-'longer
	; A byte from 128 to 191 continues a UTF-8 character
	FOR  QUIT:'tableLen  QUIT:$ZASCII(tableName,tableLen+1)\64'=2  SET tableLen=tableLen-1
	FOR  QUIT:'columnLen  QUIT:$ZASCII(column,columnLen+1)\64'=2  SET columnLen=columnLen-1
	QUIT $ZEXTRACT(tableName,1,tableLen)_"_"_$ZEXTRACT(column,1,columnLen)_"_autoindex"_number

nameFree(name)	; Test if no table, view or index has the name "name", and no CREATE INDEX build reserves it
	QUIT:$DATA(^%ydboctoschema(name)) 0
	QUIT $$nameMarkerTable^%ydboctoLock(name)=""

storeRecord(indexName,tableName,type,indkey)	; Write a new index record and its derived entries
	; They come from %ydboctoIndexDef. See "octo-seed.sql" for the pg_class and
	; pg_index column order. Most fields are placeholders that make the rows look as a psql client expects.
	; 403 is the btree access method oid. See the "pg_am" seed row in "tests/fixtures/octo-seed.zwr".
	NEW oid,numColumns,num,rowStart
	SET oid=$INCREMENT(^%ydboctoocto("oid"))
	SET numColumns=$ORDER(%ydboctoIndexDef("columns",""),-1)
	SET rowStart=indexName_"|2200|16388|0|16385|403|16386|0|0|0|0|16389|1|0|p|i|"_numColumns
	SET ^%ydboctoocto("tables","pg_catalog","pg_class",oid)=rowStart_"|0|0|1|0|0|0|0|0|1|d|0|571|1||||"_oid
	SET rowStart=oid_"|"_$GET(^%ydboctoschema(tableName,"pg_class"))_"|"_numColumns_"|"_numColumns
	SET ^%ydboctoocto("tables","pg_catalog","pg_index",oid)=rowStart_"|0|0|0|1|0|1|0|1|1|0|"_indkey_"||||||"_oid
	SET ^%ydboctoschema(indexName)=type
	SET ^%ydboctoschema(indexName,"table")=tableName
	SET ^%ydboctoschema(indexName,"columns")=numColumns
	FOR num=1:1:numColumns  DO
	. SET ^%ydboctoschema(indexName,"columns",num)=%ydboctoIndexDef("columns",num)
	. SET ^%ydboctoschema(indexName,"cachekeys",num)=%ydboctoIndexDef("cachekeys",num)
	SET ^%ydboctoschema(indexName,"pg_class")=oid
	; ^%ydbAIMOctoGen lives in the AIM region with the cross references, and the record lives in Octo's regions.
	; So if the AIM region is recreated empty, the record survives, but the sentinel is gone.
	; Process start then rebuilds the lost cross references (see check_index_definitions() C function).
	; Set it only when no index record exists yet. Once records exist, only finishRebuilds() may set it.
	; Else a new record would hide a repair that a process start has yet to do, or to finish.
	; This check must precede the "tableindexdependency" SET that follows, or it would always see a record.
	SET:'$DATA(^%ydboctoocto("tableindexdependency")) ^%ydbAIMOctoGen=1
	SET ^%ydboctoocto("tableindexdependency",tableName,indexName)=""
	QUIT

defSuffix(indexName)	; Return the "USING btree (...)" tail that pg_get_indexdef() shows, from the display text in the index record
	; Building it on each call means it cannot disagree with the record, which native \d reads.
	NEW suffix,num
	SET suffix=" USING btree ("
	FOR num=1:1:^%ydboctoschema(indexName,"columns")  DO
	. SET suffix=suffix_$SELECT(num=1:"",1:", ")_^%ydboctoschema(indexName,"columns",num)
	QUIT suffix_")"

indexprs(oid)	; Return the text of the expression columns of an index, for the "indexprs" column of "pg_catalog.pg_index"
	; PostgreSQL holds a node tree there, which pg_get_expr() turns into text. Octo has no such format, so the column
	; holds the text itself, and pgGetExpr^%ydboctopgfunctions returns it as is. DBeaver's Indexes tab reads it this way.
	; A column is an expression when its "indkey" entry is 0. Their texts are joined with ", ", in column order.
	; An index with no expression column returns NULL, as in PostgreSQL.
	; Building it on each call means it cannot disagree with the record, and an expression may contain the "|" that
	; delimits the stored row. It also serves an index made before this column was filled in.
	NEW indexName,indkey,exprs,num
	SET indexName=$PIECE($GET(^%ydboctoocto("tables","pg_catalog","pg_class",oid)),"|",1)
	SET indkey=$PIECE($GET(^%ydboctoocto("tables","pg_catalog","pg_index",oid)),"|",15)
	SET exprs=""
	FOR num=1:1:$LENGTH(indkey," ")  DO:0=$PIECE(indkey," ",num)
	. SET exprs=exprs_$SELECT(""=exprs:"",1:", ")_$GET(^%ydboctoschema(indexName,"columns",num))
	QUIT $SELECT(""=exprs:$ZYSQLNULL,1:exprs)

setColumnText(indexName,num,text)	; Set the display text of column "num" of an index record
	; Called by a plan-format upgrade (refresh_index_display_text() C function), when Octo prints an expression differently.
	; Native \d and pg_get_indexdef() both read it from there.
	; A one-line function may seem unnecessary but having it here keeps _ydboctoIndex.m as the sole writer of index records.
	SET ^%ydboctoschema(indexName,"columns",num)=text
	QUIT

rekeyIndexColumn(indexName,num,cacheKey,text)	; Set the cross reference key and display text of column "num" of an index record
	; Called by an index-format upgrade (rekey_index_columns() C function), for an index expression whose cross reference
	; this Octo keys differently from the Octo that stored the record. The key is the name of the routine that computes
	; the expression, which is a hash of the display text.
	; Both are set in one transaction: a query finds the index by the text, and reads the cross reference by the key.
	TSTART ()
	SET ^%ydboctoschema(indexName,"cachekeys",num)=cacheKey
	SET ^%ydboctoschema(indexName,"columns",num)=text
	TCOMMIT
	QUIT

deleteIndex(indexName)	; Delete an index record and its derived entries, but not its cross references (see dropIndex() for those)
	; Also deletes the entries for the functions the index uses (see the top of this file).
	; So a crash cannot leave them behind, blocking DROP FUNCTION for an index that no longer exists.
	NEW oid,tableName,fn,hash
	TSTART ()
	SET oid=$GET(^%ydboctoschema(indexName,"pg_class")),tableName=$GET(^%ydboctoschema(indexName,"table"))
	IF ""'=oid  DO
	. KILL ^%ydboctoocto("tables","pg_catalog","pg_class",oid)
	. KILL ^%ydboctoocto("tables","pg_catalog","pg_index",oid)
	KILL:""'=tableName ^%ydboctoocto("tableindexdependency",tableName,indexName)
	; Delete the entries for the functions the index uses
	SET fn="" FOR  SET fn=$ORDER(^%ydboctoocto("indexdependency",indexName,"functions",fn))  QUIT:""=fn  DO
	. SET hash="" FOR  SET hash=$ORDER(^%ydboctoocto("indexdependency",indexName,"functions",fn,hash))  QUIT:""=hash  DO
	. . KILL ^%ydboctoocto("functionindexdependency",fn,hash,indexName)
	KILL ^%ydboctoocto("indexdependency",indexName)
	KILL ^%ydboctoschema(indexName)
	TCOMMIT
	QUIT

deleteAutoIndex(tableName,cacheKey)	; Delete the automatic index record of cross reference (tableName,cacheKey), if it has one
	NEW name
	SET name=$$autoIndexOnXref(tableName,cacheKey)
	DO:""'=name deleteIndex(name)
	QUIT

dropIndex(indexName,countIsBuilt)	; Drop an index record and the cross references that no other index names
	; Called by DROP INDEX, the DROP TABLE cascade, DISCARD XREFS and DISCARD ALL (drop_index_and_xrefs() C function).
	; Also called by dropFailedRebuild(), for an index that a process start could not rebuild.
	; The drop of the record and the teardown happen in one transaction, so a crash cannot leave a built cross reference
	; that no record names.
	; Transform routine files are deleted after the commit, since a rollback cannot restore a deleted file.
	; If Octo stops before then, the routine is an orphan that nothing calls, and DISCARD ALL or DISCARD XREFS deletes it.
	; If "countIsBuilt" is 1, the caller already counted the users of each AIM global ("aimGblRefs"), and this uses and
	; updates that count. DISCARD XREFS and DISCARD ALL pass that, as they drop many indexes (see buildAimGblRefs^%ydboctoDiscard).
	; Returns 1 if it tore down any cross reference, and 0 otherwise.
	NEW tableName,num,keys,discarded
	SET countIsBuilt=+$GET(countIsBuilt)
	NEW:'countIsBuilt aimGblRefs
	; A restart restores the caller's count, and the counts of what was discarded (see discardXREFAIMData^%ydboctoDiscard)
	TSTART (aimGblRefs,%ydboctoDiscarded)
	KILL keys,discarded
	; Count the users of each AIM global once for all of this index's columns, not once per column.
	; Build it inside the transaction, so a restart recounts from the restarted state.
	DO:'countIsBuilt buildAimGblRefs^%ydboctoDiscard
	SET tableName=$GET(^%ydboctoschema(indexName,"table"))
	FOR num=1:1:$GET(^%ydboctoschema(indexName,"columns"))  SET keys(num)=^%ydboctoschema(indexName,"cachekeys",num)
	DO deleteIndex(indexName)
	SET num="" FOR  SET num=$ORDER(keys(num))  QUIT:""=num  DO discardUnusedXref^%ydboctoDiscard(tableName,keys(num),.discarded)
	TCOMMIT
	DO discardXformPlansOf^%ydboctoDiscard(tableName,.discarded)
	QUIT ''$DATA(discarded)

indexOnXref(tableName,cacheKey,userOnly)	; Test if an index record on "tableName" names cross reference "cacheKey"
	; If "userOnly" is 1, it considers only CREATE INDEX objects, and ignores automatic index records.
	QUIT $$nextIndexOnXref(tableName,cacheKey,userOnly,"")'=""

nextIndexOnXref(tableName,cacheKey,userOnly,name)	; Return the next index after "name" whose record names a cross reference
	; The cross reference is (tableName,cacheKey). "name" is "" to start at the first index of "tableName". Returns "" after
	; the last one.
	; If "userOnly" is 1, it considers only CREATE INDEX objects, and ignores automatic index records.
	; Also called by find_index_using_cache_key() C function, which walks all such indexes.
	NEW num,found
	SET found=0
	FOR  SET name=$ORDER(^%ydboctoocto("tableindexdependency",tableName,name))  QUIT:""=name  DO  QUIT:found
	. QUIT:userOnly&("INDEX"'=$GET(^%ydboctoschema(name)))
	. SET num="" FOR  SET num=$ORDER(^%ydboctoschema(name,"cachekeys",num))  QUIT:(""=num)!found  DO
	. . SET:cacheKey=^%ydboctoschema(name,"cachekeys",num) found=1
	QUIT name

autoIndexOnXref(tableName,cacheKey)	; Return the automatic index record of cross reference (tableName,cacheKey), or "" if it has none
	NEW name,result
	SET result="",name=""
	FOR  SET name=$ORDER(^%ydboctoocto("tableindexdependency",tableName,name))  QUIT:(""=name)!(""'=result)  DO
	. QUIT:"AUTOINDEX"'=$GET(^%ydboctoschema(name))
	. SET:cacheKey=$GET(^%ydboctoschema(name,"cachekeys",1)) result=name
	QUIT result

deleteStaleAutoIndexes(tableName)	; Delete the automatic index records of "tableName" whose cross reference no longer exists
	; A cross reference can vanish without its record, e.g. if the AIM region is wiped or recreated.
	; ^%ydbAIMOctoCache lives in that region, but index records live in Octo's regions, so they stay behind.
	; Called by DISCARD XREFS. A process start rebuilds such an index instead (see listRebuilds()).
	NEW name,key
	SET name=""
	FOR  SET name=$ORDER(^%ydboctoocto("tableindexdependency",tableName,name))  QUIT:""=name  DO
	. QUIT:"AUTOINDEX"'=$GET(^%ydboctoschema(name))
	. SET key=$GET(^%ydboctoschema(name,"cachekeys",1))
	. DO:(""=key)!'$DATA(^%ydbAIMOctoCache(tableName,key)) deleteIndex(name)
	QUIT

listRebuilds()	; List the indexes that a process start rebuilds
	; Called at process start under the DDL lock, once ^%ydbAIMOctoGen was found missing (repair_index_xrefs() C function).
	; Returns 0 if ^%ydbAIMOctoGen now exists, as a concurrent process start then already repaired. Else returns 1.
	; In that case, it first lists in %ydboctoIndexRebuild the work for that C function and for finishRebuilds():
	;   %ydboctoIndexRebuild(table)="" for each table that has an index record, so finishRebuilds() starts a new index generation
	;   of it
	;   %ydboctoIndexRebuild(table,name)="" for each CREATE INDEX index with an incomplete cross reference
	;   %ydboctoIndexRebuild(table,name)=column for each automatic index whose cross reference is not complete
	; The C function rebuilds each listed index, as only it can re-parse the stored CREATE INDEX text. It drops one that
	; cannot be rebuilt (see dropFailedRebuild()).
	; It takes the build lock of each table with an index to rebuild, which finishRebuilds() releases. The C function
	; then builds with no DDL lock, so other processes keep running. A table that a CREATE INDEX is building is skipped
	; rather than waited for. Then ^%ydbAIMOctoGen stays unset, so the next start rebuilds that table's indexes.
	; It also discards the plans of each table it locks. A cached plan would otherwise build an automatic index's
	; cross reference itself while the C function builds it. A new plan skips a cross reference that is not complete
	; while the build lock is held (see index_build_in_progress() C function).
	NEW table,name,type,num,key
	KILL %ydboctoIndexRebuild,%ydboctoIndexRebuildSkipped
	QUIT:$DATA(^%ydbAIMOctoGen) 0
	SET table=""
	FOR  SET table=$ORDER(^%ydboctoocto("tableindexdependency",table))  QUIT:table=""  DO
	. SET %ydboctoIndexRebuild(table)=""
	. SET name=""
	. FOR  SET name=$ORDER(^%ydboctoocto("tableindexdependency",table,name))  QUIT:name=""  DO
	. . SET type=$GET(^%ydboctoschema(name))
	. . QUIT:(type'="INDEX")&(type'="AUTOINDEX")
	. . SET num="" FOR  SET num=$ORDER(^%ydboctoschema(name,"cachekeys",num))  QUIT:num=""  DO
	. . . SET key=^%ydboctoschema(name,"cachekeys",num)
	. . . QUIT:$GET(^%ydbAIMOctoCache(table,key,"completed?"))=1
	. . . ; The one cross reference of an automatic index is that of a column, which is its key
	. . . SET %ydboctoIndexRebuild(table,name)=$SELECT(type="AUTOINDEX":key,1:"")
	. QUIT:$DATA(%ydboctoIndexRebuild(table))<10
	. IF $$lockTableForRepair^%ydboctoLock(table) DO discardTablePlans^%ydboctoDiscard(table) QUIT
	. KILL %ydboctoIndexRebuild(table)
	. SET %ydboctoIndexRebuild(table)="",%ydboctoIndexRebuildSkipped=1
	QUIT 1

dropFailedRebuild(indexName)	; Drop an index that a process start could not rebuild, automatic or made by CREATE INDEX
	; Called by rebuild_listed_indexes() C function, which retakes the DDL lock for it. The next start would fail on the
	; index the same way, e.g. on a row whose value its expression rejects. So it is dropped as DROP INDEX would drop it,
	; and not tried again. That also tears down what the failed build left for each of its columns, as the undo of a
	; failed CREATE INDEX does, but keeps a cross reference that another CREATE INDEX record names.
	; First clear the state that the failed build left in this process (see clearFailedBuild^%ydboctoDiscard).
	NEW tableName,num,keys,unused
	SET tableName=$GET(^%ydboctoschema(indexName,"table"))
	FOR num=1:1:$GET(^%ydboctoschema(indexName,"columns"))  SET keys(^%ydboctoschema(indexName,"cachekeys",num))=""
	DO clearFailedBuild^%ydboctoDiscard(tableName,.keys)
	SET unused=$$dropIndex(indexName,0)
	QUIT

finishRebuilds(incomplete)	; End a repair: new index generations, and ^%ydbAIMOctoGen
	; Called by repair_index_xrefs() C function after it rebuilt, or dropped, each index that listRebuilds() listed.
	; Starts a new index generation of each listed table, so each query gets a new plan, made against the cross references
	; that now exist (see newIndexGen^%ydboctoDiscard). The caller holds no DDL lock, so plans are not discarded: a query
	; may run one during the repair. A plan generated during the repair has the old generation in its name, so it is not
	; used once this is done.
	; Sets ^%ydbAIMOctoGen unless "incomplete" is 1, which says that an error stopped the repair before the last listed
	; index, or unless listRebuilds() skipped a table. The next process start then does what is left. So does it after a
	; process that was stopped during the repair, as that process did not get here.
	; Then releases the build locks that listRebuilds() took.
	NEW table
	SET table=""
	FOR  SET table=$ORDER(%ydboctoIndexRebuild(table))  QUIT:table=""  DO newIndexGen^%ydboctoDiscard(table)
	SET:'incomplete&'$DATA(%ydboctoIndexRebuildSkipped) ^%ydbAIMOctoGen=1
	KILL %ydboctoIndexRebuild,%ydboctoIndexRebuildSkipped
	DO unlockTablesForRepair^%ydboctoLock
	QUIT
