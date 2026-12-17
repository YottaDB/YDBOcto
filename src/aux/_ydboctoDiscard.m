;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;								;
; Copyright (c) 2020-2026 YottaDB LLC and/or its subsidiaries.	;
; All rights reserved.						;
;								;
;	This source code contains the intellectual property	;
;	of its copyright holder(s), and is made available	;
;	under a license.  If you do not know the terms of	;
;	the license, please stop and do not read further.	;
;								;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

; -------------------------------------------------------------
; Below helper functions are used by the DISCARD command
; Currently only DISCARD ALL is supported. But in the future
; DISCARD XREFS and DISCARD PLANS would be supported
; -------------------------------------------------------------

%ydboctoDiscard	;
	QUIT

killGvnTree(gvnlist)	;
	; KILL the data subtrees of the globals in "gvnlist", a comma-separated list of
	; M global variable names each of which may be an extended reference such as ^|"gld"|name.
	; Used by TRUNCATE TABLE
	QUIT:gvnlist=""
	TSTART ()
	KILL @gvnlist
	TCOMMIT
	QUIT

discardAllPlans	; Discard the plans and cross reference plans of all tables, and the plans of all views
	; This keeps every index, automatic or made by CREATE INDEX, with its cross references, their triggers and its
	; transform routines. That is what a plan-format upgrade needs (auto_upgrade_plan_definition_if_needed() C function):
	; an Octo upgrade does not drop an index.
	; DISCARD ALL drops every index before it calls this, and names each one as it goes (discard_indexes_and_xrefs()
	; C function and then discardXREFS() of this routine). So normally nothing is left of them by the time it gets here.
	; If that drop failed part way, DISCARD ALL still calls this, and the indexes left keep their routines (see below).
	NEW tableOrViewName
	; Go through list of all tables and views
	SET tableOrViewName="" FOR  SET tableOrViewName=$ORDER(^%ydboctoschema(tableOrViewName))  QUIT:""=tableOrViewName  DO
	. if ("view"=$GET(^%ydboctoschema(tableOrViewName))) DO discardView(tableOrViewName) IF 1
	. else  DO discardTablePlans(tableOrViewName),discardTableXREFPlans(tableOrViewName)
	; At this point all plans should have been removed but it is possible some still remain
	; in case of application integrity error situation (e.g. for some tableOrViewName say TABLE, ^%ydboctoschema(TABLE)
	; does not exist but ^%ydboctoocto("tableplans",TABLE,*) does exist. Since we know we have to discard
	; every plan, we just KILL all such possible out-of-sync global nodes and delete all known plans etc.
	; Keep the transform routine of every live expression index (see comments on OCTOLIT_INDEXXFORMPLANS in octo.h).
	; Its AIM trigger was kept above and calls it, so deleting it would fail every write to the table.
	; Discard the routine only if no index uses it any more (e.g. left by a CREATE INDEX that stopped before it removed it).
	NEW srcPlan,keepPlan,tableName,cacheKey
	SET tableName="" FOR  SET tableName=$ORDER(^%ydboctoocto("indexxformplans",tableName))  QUIT:""=tableName  DO
	. SET cacheKey="" FOR  SET cacheKey=$ORDER(^%ydboctoocto("indexxformplans",tableName,cacheKey))  QUIT:""=cacheKey  DO
	. . DO discardUnusedXformPlan(tableName,cacheKey)
	. . QUIT:'$DATA(^%ydboctoocto("indexxformplans",tableName,cacheKey))
	. . SET keepPlan(^%ydboctoocto("indexxformplans",tableName,cacheKey))=""
	SET srcPlan="" FOR  SET srcPlan=$ORDER(^%ydboctoocto("plandirs",srcPlan))  QUIT:""=srcPlan  DO
	. DO:'$DATA(keepPlan(srcPlan)) discardPlan(srcPlan)
	KILL ^%ydboctoocto("plan_metadata")
	KILL ^%ydboctoocto("tableplans")
	KILL ^%ydboctoocto("tablexrefplans")
	KILL ^%ydboctoocto("viewplans")
	QUIT

discardXREFS	;
	; Remove AIM data (xref and triggers) stored in the AIM global.
	; DISCARD XREFS first discards each cross reference by itself, those of CREATE INDEX indexes too, so that it can
	; name each one as it goes (discard_indexes_and_xrefs() C function). This then does what is left for each table.
	NEW aimGblRefs
	DO buildAimGblRefs
	SET tableOrViewName="" FOR  SET tableOrViewName=$ORDER(^%ydboctoschema(tableOrViewName))  QUIT:""=tableOrViewName  DO
	. DO discardXREFTable(tableOrViewName) ;  For each table/view discard xref & triggers
	QUIT

discardXREFTable(tableName)
	; Delete all generated cross references, and the triggers that maintain them, associated with columns in "tableName",
	; except for columns whose AIM entry is still referenced by at least one CREATE INDEX object.
	; DROP INDEX and DROP TABLE remove those. So do DISCARD XREFS and DISCARD ALL, which drop each such index before they
	; get here (discard_indexes_and_xrefs() C function). A plan-format upgrade does not get here at all: it keeps every
	; index (see discardAllPlans()).
	; The cross references of a table stored in a global variable are AIM cross references. A table stored in a local
	; variable (e.g. pg_settings) keeps its cross references in the local variable %ydboctoxref, which lives and dies
	; with the process, so there is nothing to discard for it here.
	NEW column,discarded,builtRefs,cacheKey
	; Callers that discard many tables build this once. Otherwise, build it here for this one table, inside the
	; transaction below.
	SET builtRefs=$DATA(aimGblRefs)
	NEW:'builtRefs aimGblRefs
	; Remove AIM data (xref and triggers) stored in the AIM global.
	; A failed CREATE INDEX on another table that maps the same source global may undo its cross references meanwhile,
	; holding no DDL lock (see undoFailedIndex()). So count each AIM global's users and tear down in one transaction,
	; which that undo restarts. Under the exclusive DDL lock, every Octo user of an AIM global has a cache entry, so
	; AIM's teardown never waits for its M lock here.
	; A restart restores the counts of what was discarded, so a DISCARD command reports no teardown twice.
	TSTART (%ydboctoDiscarded)
	; A restart restores no other local variables, so set them inside the transaction.
	; After a restart, the caller's counts are stale too, so count afresh. Earlier tables' entries are gone by then.
	KILL discarded
	IF 'builtRefs!$TRESTART KILL aimGblRefs DO buildAimGblRefs
	SET column="" FOR  SET column=$ORDER(^%ydbAIMOctoCache(tableName,column))  QUIT:""=column  DO
	.  DO discardUnusedXref(tableName,column,.discarded)
	TCOMMIT
	; Delete each expression index transform routine of the table that no CREATE INDEX index uses. A CREATE INDEX that
	; failed after it wrote its routine (e.g. in the AIM build) leaves one. Nothing calls it, as no trigger was left.
	; This comes after the commit, as a rollback cannot restore a deleted file.
	SET cacheKey="" FOR  SET cacheKey=$ORDER(^%ydboctoocto("indexxformplans",tableName,cacheKey))  QUIT:""=cacheKey  DO
	.  DO discardUnusedXformPlan(tableName,cacheKey)
	DO deleteStaleAutoIndexes^%ydboctoIndex(tableName)
	; A cached plan of this table would rebuild a discarded cross reference, even with "autoindex" off.
	; So discard the plans too, as DROP INDEX does. Each query then replans for the current "autoindex" setting.
	DO:$DATA(discarded) discardTablePlans(tableName)
	QUIT

discardXREFColumn(tableName,column)	; Discard the cross reference on (tableName,column) and its transform routine
	; The cross reference is its trigger, AIM global and bookkeeping. Call this once no CREATE INDEX record names it.
	; DROP INDEX, the undo of a failed CREATE INDEX and DISCARD XREFS call discardUnusedXref() instead. That one skips an
	; entry that an index still names, and leaves the transform routine for its caller to delete after a commit.
	DO discardXREFColumnData(tableName,column)
	; An expression index's transform routine lives exactly as long as the trigger that calls it
	DO discardIndexXformPlan(tableName,column)
	QUIT

undoFailedIndex(tableName,timeout)	; Undo the cross references that a failed or canceled CREATE INDEX set up
	; Called by a failed or canceled CREATE INDEX (discard_failed_index_columns() C function).
	; It set up the cross reference of each key in %ydboctoFailedKeys(key), which the caller sets.
	; Without this, a half-built cross reference's trigger fails every write of a value its expression rejects.
	; Also kills the build marker ^%ydboctoocto("indexbuild",tableName), in the same transaction as the undo.
	; The caller holds the table's build lock, so no DDL touches the table meanwhile, but holds no DDL lock.
	; So another process may add or remove a cache entry of a shared AIM global meanwhile: a query on another
	; table mapping the same source global, or its DROP TABLE. The count of each AIM global's users and its teardown
	; therefore run in one transaction, which such a change restarts.
	; AIM's teardown waits for the AIM global's M lock with no timeout, inside its own transaction. So take each lock
	; first, outside the transaction, with zero timeout. M locks count per process, so AIM's own LOCK then never waits.
	; If the lock is busy, another Octo process is building or tearing down that global. Its cache entry then keeps the count
	; above 0, so this undo removes only its own bookkeeping, and needs no lock.
	; If the count still reaches 0, the holder is M code outside Octo. Then roll back, and wait up to "timeout" seconds.
	; Returns "" on success. Else returns the key of a cross reference left in place, as its lock stayed busy.
	; Its cache entry stays too, so DISCARD XREFS removes it.
	NEW key,aimgbl,locked,need,skip,discarded,aimGblRefs,count,leftover
	DO clearFailedBuild(tableName,.%ydboctoFailedKeys)
	SET key="" FOR  SET key=$ORDER(%ydboctoFailedKeys(key))  QUIT:key=""  DO
	. SET aimgbl=$$builtAimGbl(tableName,key)
	. QUIT:(aimgbl="")!$DATA(locked(aimgbl))
	. LOCK +@aimgbl:0
	. SET locked(aimgbl)=$TEST
	SET leftover=""
	FOR  DO  QUIT:'$DATA(need)
	. TSTART ()
	. ; A restart restores no local variables, so build them all inside the transaction
	. KILL aimGblRefs,need,discarded,count
	. DO buildAimGblRefs
	. ; Count this undo's own users of each AIM global, to see which globals it tears down
	. SET key="" FOR  SET key=$ORDER(%ydboctoFailedKeys(key))  QUIT:key=""  DO
	. . QUIT:$DATA(skip(key))!$$indexOnXref^%ydboctoIndex(tableName,key,1)
	. . SET aimgbl=$$builtAimGbl(tableName,key)
	. . IF aimgbl'="" IF $INCREMENT(count(aimgbl))
	. SET aimgbl="" FOR  SET aimgbl=$ORDER(count(aimgbl))  QUIT:aimgbl=""  DO
	. . SET:(aimGblRefs(aimgbl)'>count(aimgbl))&'$GET(locked(aimgbl)) need(aimgbl)=""
	. IF $DATA(need) TROLLBACK  DO waitAimLocks(tableName,timeout,.need,.locked,.skip,.leftover)  QUIT
	. SET key="" FOR  SET key=$ORDER(%ydboctoFailedKeys(key))  QUIT:key=""  DO
	. . QUIT:$DATA(skip(key))
	. . DO discardUnusedXref(tableName,key,.discarded)
	. KILL ^%ydboctoocto("indexbuild",tableName)
	. TCOMMIT
	DO discardXformPlansOf(tableName,.discarded)
	SET aimgbl="" FOR  SET aimgbl=$ORDER(locked(aimgbl))  QUIT:aimgbl=""  LOCK:locked(aimgbl) -@aimgbl
	KILL %ydboctoFailedKeys
	QUIT leftover

waitAimLocks(tableName,timeout,need,locked,skip,leftover)	; Wait for the M lock of each AIM global that M code outside Octo holds
	; Called by undoFailedIndex(), outside a transaction, for each AIM global in "need" that has an M lock held by M
	; code outside Octo. Waits up to "timeout" seconds for each. On a timeout, adds the keys of that global to "skip",
	; so the undo leaves them alone, and notes the first in "leftover".
	NEW aimgbl,key
	SET aimgbl="" FOR  SET aimgbl=$ORDER(need(aimgbl))  QUIT:aimgbl=""  DO
	. LOCK +@aimgbl:timeout
	. SET locked(aimgbl)=$TEST
	. QUIT:$TEST
	. SET key="" FOR  SET key=$ORDER(%ydboctoFailedKeys(key))  QUIT:key=""  DO
	. . QUIT:aimgbl'=$$builtAimGbl(tableName,key)
	. . SET skip(key)=""
	. . SET:leftover="" leftover=key
	QUIT

builtAimGbl(tableName,key)	; Return the AIM global of the cross reference on (tableName,key) if AIM built it, else ""
	; Only a built one has a trigger to remove, and only its teardown takes AIM's M lock (see discardXREFAIMData()).
	NEW aimgbl
	QUIT:'($DATA(^%ydbAIMOctoCache(tableName,key,"location"))#10) ""
	SET aimgbl=$$aimGblFromLocation(^%ydbAIMOctoCache(tableName,key,"location"))
	QUIT $SELECT($DATA(@aimgbl)#10:aimgbl,1:"")

discardXREFColumnData(tableName,column)	; Discard the trigger, AIM data and bookkeeping of a cross reference
	; Also deletes the record of its automatic index, if it has one.
	; A CREATE INDEX object's record stays until DROP INDEX.
	; Unlike discardXREFColumn(), which calls this, keep an expression index's transform routine.
	; Also used to rebuild the AIM data after a plan-format upgrade regenerated that routine.
	DO discardXREFAIMData(tableName,column)
	DO deleteAutoIndex^%ydboctoIndex(tableName,column)
	QUIT

discardUnusedXref(tableName,key,discarded)	; Discard the cross reference (tableName,key) if no CREATE INDEX record names it
	; If it discards the cross reference, as discardXREFColumnData() does, it also sets discarded(key)="".
	; It keeps the transform routine of an expression index. The caller deletes that after its transaction commits, as a
	; rollback cannot restore a deleted file. DROP INDEX (dropIndex^%ydboctoIndex) and the undo of a failed CREATE INDEX
	; (undoFailedIndex()) do so with discardXformPlansOf(). DISCARD XREFS (discardXREFTable()) deletes every routine of the
	; table that no index names instead, as a failed CREATE INDEX may have left one with no cross reference.
	QUIT:$$indexOnXref^%ydboctoIndex(tableName,key,1)
	DO discardXREFColumnData(tableName,key)
	SET discarded(key)=""
	QUIT

discardXformPlansOf(tableName,discarded)	; Delete the transform routine of each cross reference in "discarded"
	; discardUnusedXref() lists them there. Call this after the transaction that discarded them commits.
	NEW key
	SET key="" FOR  SET key=$ORDER(discarded(key))  QUIT:""=key  DO discardIndexXformPlan(tableName,key)
	QUIT

discardUnusedXformPlan(tableName,cacheKey)	; Delete the transform routine of (tableName,cacheKey) if no CREATE INDEX record names it
	; Two indexes on one expression share its routine. So the routine goes only once no index record has its key.
	; Also called by an index-format upgrade (rekey_index_columns() C function), for the key that an index no longer has.
	DO:'$$indexOnXref^%ydboctoIndex(tableName,cacheKey,1) discardIndexXformPlan(tableName,cacheKey)
	QUIT

clearFailedBuild(tableName,keys)	; Clear the state that a failed index build left in this process
	; "keys(key)" lists the cross references of "tableName" that it built. Their "aimXref" cancel subscript would
	; otherwise make the next query report that it was canceled.
	; AIM keeps the metadata of its scan in ^%ydbAIMtmp after the scan fails, so this kills that too.
	; Used by the undo of a failed CREATE INDEX (undoFailedIndex()) and by dropFailedRebuild^%ydboctoIndex.
	NEW key
	SET key="" FOR  SET key=$ORDER(keys(key))  QUIT:key=""  KILL %ydboctoCancel(tableName,key)
	KILL %ydboctoForcedIndexBuild,^%ydbAIMtmp("%YDBAIM",$JOB)
	QUIT

upgradeIndexFormat(format)	; Discard every cross reference if the index format of the database is not "format"
	; Called at process start under the DDL lock, with the FMT_INDEX_DEFINITION of this Octo, when the stored index
	; format was found to differ (upgrade_index_format_if_needed() C function). Does nothing if it is now the same, as
	; a concurrent process start then already did the upgrade.
	; A cross reference that an older Octo built may be wrong for this one, with its trigger. AIM would reuse it as it
	; is if only asked to build it. So the trigger, AIM data and bookkeeping of each one is removed here.
	; Every index record stays, that of an automatic index too, and the transform routine of each expression.
	; Killing ^%ydbAIMOctoGen first is what makes this process, or a later one if this one stops, build the cross
	; references of every index record again, as after a recreated AIM region (repair_index_xrefs() C function).
	; A cross reference with no index record, as an Octo from before automatic indexes had records left it, is only
	; discarded. The queries that need it build it again.
	; The plans of each table go too, and the routines that build its cross references: a plan that is left would
	; build a discarded cross reference again, even with "autoindex" off.
	; This is not one transaction, as AIM cannot remove many cross references in one. The caller stores the format once
	; every cross reference is gone and every index has the cross reference keys of this Octo (see the C function). So
	; if the process stops before that, the next process does what is left.
	NEW tableName,column,aimGblRefs,%ydboctoDiscarded
	QUIT:format=$GET(^%ydboctoocto("indexfmt"))
	KILL ^%ydbAIMOctoGen
	DO buildAimGblRefs
	SET tableName="" FOR  SET tableName=$ORDER(^%ydbAIMOctoCache(tableName))  QUIT:""=tableName  DO
	.  SET column="" FOR  SET column=$ORDER(^%ydbAIMOctoCache(tableName,column))  QUIT:""=column  DO
	.  .  DO discardXREFAIMData(tableName,column)
	.  DO discardTablePlans(tableName),discardTableXREFPlans(tableName)
	QUIT

discardIndexXformPlan(tableName,cacheKey)	; Delete the transform routine registered under (tableName,cacheKey), if any
	; Also delete its OCTOLIT_INDEXXFORMPLANS bookkeeping, including the "bodyhash" subnode.
	; Call this only once no index uses the routine. To replace the routine of a live index, use discardPlan() instead.
	NEW srcPlan
	SET srcPlan=$GET(^%ydboctoocto("indexxformplans",tableName,cacheKey))
	IF srcPlan'="" DO discardXformTriggers(cacheKey,srcPlan_".triggers"_$JOB),discardPlan(srcPlan)
	KILL ^%ydboctoocto("indexxformplans",tableName,cacheKey)
	QUIT

discardXformTriggers(routine,listFile)	; Delete the triggers left that call the transform routine "routine", with the other triggers of its cross reference
	; Else each later write to the table would fail with ZLINKFILE, once the routine is deleted.
	;
	; Normally, discardXREFAIMData() already deleted them. But it finds them through the AIM region. If that was recreated
	; empty, the triggers are still in the table's region. So this looks for them in the list of all triggers.
	; $ZTRIGGER() can only write that list to the current device, so write it to the temporary file "listFile".
	; AIM names the triggers of one cross reference "%ydb", a hash of 22 characters, and a suffix that tells them apart.
	NEW io,output,line,name,found,unused
	SET io=$IO,output=$VIEW("ZTRIGGER_OUTPUT")
	OPEN listFile:NEWVERSION
	USE listFile
	VIEW "ZTRIGGER_OUTPUT":1
	SET unused=$ZTRIGGER("SELECT")
	VIEW "ZTRIGGER_OUTPUT":output
	CLOSE listFile
	OPEN listFile:READONLY
	USE listFile
	; Each trigger is a line like ";trigger name: %ydb<hash>S (region DEFAULT)  cycle: 1", then its definition
	SET name="" FOR  READ line QUIT:$ZEOF  DO
	. IF $EXTRACT(line,1,15)=";trigger name: " SET name=$PIECE(line," ",3) QUIT
	. SET:line[("$$XFORM^"_routine_"(") found($EXTRACT(name,1,26))=""
	CLOSE listFile:DELETE
	USE io
	SET name="" FOR  SET name=$ORDER(found(name))  QUIT:""=name  SET unused=$ZTRIGGER("item","-"_name_"*")
	QUIT

aimGblFromLocation(location)	; Return the AIM global of an ^%ydbAIMOctoCache "location" value
	; Given a "^%ydbAIMOctoCache(tableName,column,"location")" value -- an extended reference into one
	; specific piece/field of an AIM destination global, e.g. "^%ydbAIMDxxx(1)" or an extended-reference
	; form thereof -- returns the bare destination global name/extended-reference with no further
	; subscripts, e.g. "^%ydbAIMDxxx". Used by discardXREFAIMData() below to detect when two different
	; columns' independent cross references have been colocated by AIM into the SAME physical
	; destination global.
	NEW gbleref,gbl
	SET gbleref=$QSUBSCRIPT(location,-1)
	SET gbl=$QSUBSCRIPT(location,0)
	IF gbleref'="" SET gbl="^|"""_gbleref_"""|"_$ZPIECE(gbl,"^",2)
	QUIT gbl

buildAimGblRefs	; Set aimGblRefs(aimgbl) to the number of cache entries that point at each AIM global
	; The caller NEWs aimGblRefs, except for DISCARD XREFS and DISCARD ALL (see below).
	; discardXREFAIMData() decrements these counts. So discarding many columns reads the whole cache only once.
	; DISCARD XREFS and DISCARD ALL call this by itself (_ydboctoBuildAimGblRefs call-in). The variable is then not NEWed,
	; and stays for the calls that discard one cross reference each, until discard_indexes_and_xrefs() C function deletes it.
	; Counting again in each of those calls would cost one read of the whole cache per cross reference.
	; The root node marks the map as built, even if the cache is empty.
	NEW table,column
	SET aimGblRefs=1
	SET table="" FOR  SET table=$ORDER(^%ydbAIMOctoCache(table)) QUIT:""=table  DO
	.  SET column="" FOR  SET column=$ORDER(^%ydbAIMOctoCache(table,column)) QUIT:""=column  DO
	.  .  QUIT:'($DATA(^%ydbAIMOctoCache(table,column,"location"))#10)
	.  .  IF $INCREMENT(aimGblRefs($$aimGblFromLocation(^%ydbAIMOctoCache(table,column,"location"))))
	QUIT

discardXREFAIMData(tableName,column)	; Remove the AIM data and triggers of the cross reference on (tableName,column)
	; This keeps the record of an automatic index on it. Only an index-format upgrade wants that (upgradeIndexFormat()).
	; Every other caller goes through discardXREFColumnData(), which deletes that record too.
	NEW aimgbl
	; Callers that discard many columns build this once. Otherwise, build it here for this one column.
	NEW:'$DATA(aimGblRefs) aimGblRefs
	DO:'$DATA(aimGblRefs) buildAimGblRefs
	; A missing "location" node means there is no AIM cross reference left to identify or tear down here --
	; e.g. bookkeeping left behind by an earlier interrupted CREATE INDEX. Skip straight to this column's own
	; catalog cleanup below instead of erroring on the undefined read.
	IF $DATA(^%ydbAIMOctoCache(tableName,column,"location"))#10  DO
	.  SET aimgbl=$$aimGblFromLocation(^%ydbAIMOctoCache(tableName,column,"location"))
	.  ; AIM colocates the cross references of more than one column into a SINGLE physical destination
	.  ; global whenever those columns are separately-delimited pieces of the exact same source-global
	.  ; node (e.g. a multi-column CREATE INDEX on names.firstName/names.lastName, both pieces of one
	.  ; ^names(id) node per the DELIMS "|" mapping) -- confirmed by reading _YDBAIM.m's XREFDATA(): the
	.  ; destination global's name is derived from the source global and key structure, not from which
	.  ; piece/column is being cross-referenced, so two such columns' "location" values differ only in
	.  ; their trailing piece-number subscript (e.g. "...(1)" vs "...(2)"), not in the underlying global
	.  ; itself. UNXREFDATA^%YDBAIM has no notion of removing just one piece's data -- it always deletes
	.  ; the ENTIRE destination global (confirmed by reading its "unxref" internal tag: "KILL @xrefgbl").
	.  ; So "aimGblRefs" counts the remaining (table,column) entries in the AIM cache that point at "aimgbl".
	.  ; If any remain after this column's, only remove this column's own bookkeeping below. Leave the shared
	.  ; physical data (and its trigger) alone for the other column(s) still using it -- it is reclaimed once the
	.  ; last column sharing it is itself discarded.
	.  ; The other entry can belong to another table, if two tables map the same source global.
	.  ; So "aimGblRefs" counts the entries of every table, not just of "tableName".
	.  SET aimGblRefs(aimgbl)=$GET(aimGblRefs(aimgbl))-1
	.  IF aimGblRefs(aimgbl)'>0 DO
	.  .  ; The AIM global is built in two steps. At plan generation time (emit_physical_plan.c),
	.  .  ; "xrefMetadata" only reserves the AIM global NAME (it calls XREFDATA^%YDBAIM with nmonly=1, so AIM
	.  .  ; itself creates nothing) and records ^%ydbAIMOctoCache(tableName,column,"completed?")=0 (if not 1) along with
	.  .  ; a comment node in the not-yet-existing AIM global. The cross reference proper is built later, at
	.  .  ; query execution time, by "xrefPlan"; only then does AIM set a value at the root of the AIM global.
	.  .  ; Therefore, if the session went away in between (e.g. a client that PREPAREs a query and then
	.  .  ; disconnects before EXECUTE, see the TJC024 subtest), the AIM global has descendants but no value
	.  .  ; at its root. UNXREFDATA^%YDBAIM would do "set gbl=@xrefvar" on that valueless root and issue a
	.  .  ; GVUNDEF error. No cross reference, trigger or ^%ydbAIMDxref entry exists to be removed in that
	.  .  ; case, so KILL the leftover nodes directly instead of asking AIM to undo work it never did.
	.  .  ; A primary key column's cross reference is a subscript cross reference, ^%ydbAIMS* (YDBOcto#660), which
	.  .  ; UNXREFSUB^%YDBAIM removes. All key columns of a table share one when their type agrees. The "aimGblRefs"
	.  .  ; count above then keeps it until the last of those columns is discarded.
	.  .  IF $DATA(@aimgbl)#10  DO
	.  .  .  IF $EXTRACT($QSUBSCRIPT(aimgbl,0),1,9)="^%ydbAIMS" DO UNXREFSUB^%YDBAIM(aimgbl) IF 1
	.  .  .  ELSE  DO UNXREFDATA^%YDBAIM(aimgbl)
	.  .  ELSE  KILL @aimgbl
	.  .  ; The AIM global is gone. Count it for the INFO_DISCARD_COUNTS message (see report_discard_counts() in run_query.c).
	.  .  IF $INCREMENT(%ydboctoDiscarded("aimglobals"))
	.  ; The cross reference is gone, with its AIM global or not. Count it for the INFO_DISCARD_COUNTS message.
	.  ; An entry with no "location" node had no cross reference, so it is not counted.
	.  IF $INCREMENT(%ydboctoDiscarded("xrefs"))
	; A plan of the table may have read the cross reference. Start a new index generation (see newIndexGen()), so the next
	; plan of its query, which cannot read it, gets a new name. Else a process that linked the old plan would run it under
	; the name of the new one. The caller discards the plans of the table after this, when the entry is gone, so
	; discardTablePlans() cannot tell that the table had a cross reference.
	DO killXrefCacheEntry(tableName,column)
	QUIT

killXrefCacheEntry(tableName,column)	; Kill the AIM cache entry ^%ydbAIMOctoCache(tableName,column)
	; If it existed, first starts a new index generation of the table (see newIndexGen()).
	; Also called by run^%ydboctoCleanup on a cancel.
	DO:$DATA(^%ydbAIMOctoCache(tableName,column)) newIndexGen(tableName)
	KILL ^%ydbAIMOctoCache(tableName,column)
	QUIT

discardTablePlans(tableName)	; Delete the _ydboctoP*.m plans of "tableName" and their metadata
	; Keeps its cross references (see discardXREFTable() and discardTableXREFPlans() for those).
	;
	; Used by DROP TABLE, CREATE/DROP INDEX, DISCARD XREFS and DISCARD ALL, by a plan-format or index-format upgrade, and
	; by the startup repair of indexes (listRebuilds^%ydboctoIndex, mark_index_xref_incomplete() C function).
	; Discarding a plan forces the table's next query to replan against the new index state.
	; If the table has a cross reference, a plan of it may read it, so it starts a new index generation too (see
	; newIndexGen()). So the new plan has a new name, and a process that linked the old plan before the DDL cannot run it
	; in its place. A cross reference that DDL or a cancel removed started one already (see discardXREFAIMData() and
	; run^%ydboctoCleanup). A table that never had a cross reference never had a plan whose code depends on one, so its
	; plan names stay those of earlier Octo releases.
	NEW planName
	SET planName="" FOR  SET planName=$ORDER(^%ydboctoocto("tableplans",tableName,planName))  QUIT:""=planName  DO
	.  DO discardPlan(planName)
	KILL ^%ydboctoocto("tableplans",tableName)
	DO:$DATA(^%ydbAIMOctoCache(tableName)) newIndexGen(tableName)
	QUIT

newIndexGen(tableName)	; Start a new index generation of "tableName": increment ^%ydboctoocto("indexgen",tableName)
	; The name of a plan hashes the index generation of each table it reads (hash_canonical_query() C function), so the
	; next query on the table gets a new plan name, and a new plan that reads the cross references that exist now.
	; Its old plans stay, under their old names, so a query that runs one meanwhile is not disturbed. Later DDL on the
	; table, or DISCARD ALL, deletes them.
	; Used by CREATE INDEX, inside the transaction that marks its cross references complete (storeIndex^%ydboctoIndex),
	; and at the end of the startup rebuild of indexes (finishRebuilds^%ydboctoIndex), with no DDL lock.
	; Also kills the "scanned" note of the table (see newIndexGenIfScanned()), before the increment. A planner that reads
	; the old generation, and notes its scan after this kill, then leaves its note for the next build to see. The other
	; order would lose that note when the caller holds no transaction (finishRebuilds^%ydboctoIndex), and the plan would
	; scan the table for good.
	KILL ^%ydboctoocto("indexgen",tableName,"scanned")
	IF $INCREMENT(^%ydboctoocto("indexgen",tableName))
	QUIT

newIndexGenIfScanned(tableName)	; Start a new index generation of "tableName" if a plan scanned it
	; See newIndexGen(). The plan scanned the table because a cross reference was incomplete when it was generated
	; (see note_scan_of_incomplete_xref() C function): another process was building it, or autoindex was off.
	; Used by an automatic index build, inside the transaction that marks its cross reference complete
	; (storeAutoIndex^%ydboctoIndex). The query that built it already reads it, so with no such plan, a new generation
	; would only make every query on the table generate the same plan again.
	; The planner notes the scan before it reads "completed?" again. So if it does so after this transaction read the
	; note, YottaDB restarts the transaction at its commit, and it sees the note. Else the planner sees the cross
	; reference complete, and reads it.
	DO:$DATA(^%ydboctoocto("indexgen",tableName,"scanned")) newIndexGen(tableName)
	QUIT

discardTableXREFPlans(tableName)	; Delete the _ydboctoX*.m cross reference routines of "tableName", and their metadata
	; There is one per column with a cross reference. This deletes the routine files, not the AIM data and triggers that
	; they built (see discardXREFTable() for those).
	;
	; Used ONLY by DROP TABLE (via discardTable()), by discardAllPlans() and by upgradeIndexFormat() -- unlike
	; discardTablePlans() above, CREATE INDEX/DROP INDEX must NOT sweep this list: these routines are not invalidated by a
	; column gaining or losing an index the way a cached SELECT plan is, so deleting them there would only
	; force needless regeneration the next time the same column's cross reference is (re)built.
	NEW planName
	SET planName="" FOR  SET planName=$ORDER(^%ydboctoocto("tablexrefplans",tableName,planName))  QUIT:""=planName  DO
	.  DO discardPlan(planName)
	KILL ^%ydboctoocto("tablexrefplans",tableName)
	QUIT

discardTable(tableName,tableGVNAME)	;
	; ----------------------------------------------------------------------------
	; Discards all generated xrefs, plans and triggers associated with a table.
	; Also KILLs the M global name associated with a table in case "tableGVNAME" parameter is set to a non-empty string.
	; ----------------------------------------------------------------------------
	; The second parameter "tableGVNAME ", if defined, indicates this is a call from DROP TABLE, which is the only
	; caller now: discardAllPlans() keeps the cross references, and so discards the plans of each table by itself.
	; ----------------------------------------------------------------------------
	DO discardTablePlans(tableName)
	DO discardTableXREFPlans(tableName)
	DO discardXREFTable(tableName)
	DO:$DATA(tableGVNAME)
	. ; ----------------------
	. ; tableGVNAME is defined. This means it is a call from DROP TABLE. Do additional cleanup.
	. ; ----------------------
	. ; If tableGVNAME is not "", it points to an gvn whose subtree needs to be KILLed as part of the DROP TABLE
	. KILL:(""'=tableGVNAME) @tableGVNAME
	. ; Keep the index generation, which discardTablePlans() above incremented if a plan could depend on the cross
	. ; references. A process may still have a plan of the table linked. A table created later with this name then
	. ; continues from it, so its plans never take the name of such a plan.
	. ; DROP TABLE's index cascade (run_query.c) already deleted the transform routine of each expression index.
	. ; discardXREFTable() above deleted the routine that a failed CREATE INDEX may have left with no index.
	. ; Now that we know we are in the middle of a DROP TABLE and this table is going away, remove global variable nodes
	. ; that record which functions this table's CHECK constraints depend on.
	. NEW gvn,i
	. FOR i=1:1:2  DO
	. . SET gvn=$SELECT(1=i:"^%ydboctoocto(""tableconstraint"",tableName)",2=i:"^%ydboctoocto(""extractfunction"",tableName)")
	. . ; Note that these global variable nodes need not exist in case of a DROP TABLE IF EXISTS hence the $DATA check below.
	. . DO:$DATA(@gvn)
	. . . FOR  SET gvn=$QUERY(@gvn)  QUIT:$QSUBSCRIPT(gvn,2)'=tableName  DO
	. . . . ; gvn would be like ^%ydboctoocto("tableconstraint","NAMES","NAME1","SAMEVALUE","%ydboctoFN0uUSDY6E7G9VcjaOGNP9G")=""
	. . . . NEW constraintName,functionName,functionHash
	. . . . SET constraintName=$QSUBSCRIPT(gvn,3)
	. . . . SET functionName=$QSUBSCRIPT(gvn,4)
	. . . . SET functionHash=$QSUBSCRIPT(gvn,5)
	. . . . KILL @gvn
	. . . . ; Need to also kill the following gvn which is maintained in sync with the above
	. . . . ; ^%ydboctoocto("functions","SAMEVALUE","%ydboctoFN0uUSDY6E7G9VcjaOGNP9G","check_constraint","NAMES","NAME1")=""
	. . . . SET gvn=$SELECT(1=i:"^%ydboctoocto(""functions"","""_functionName_""","""_functionHash_""",""check_constraint"","""_tableName_""","""_constraintName_""")",2=i:"^%ydboctoocto(""functions"","""_functionName_""","""_functionHash_""",""extractfunction"","""_tableName_""","""_constraintName_""")")
	. . . . KILL @gvn
	. ;
	. ; Remove global nodes that help maintain uniqueness of PRIMARY KEY constraint name across all tables
	. ; Note that these global variable nodes need not exist in case of a DROP TABLE IF EXISTS hence the $DATA check below.
	. DO:$DATA(^%ydboctoschema(tableName,"primary_key_name"))
	. . NEW primaryKeyConstraintName
	. . SET primaryKeyConstraintName=^%ydboctoschema(tableName,"primary_key_name")
	. . KILL ^%ydboctoocto("primary_key_name",primaryKeyConstraintName)
	. . KILL ^%ydboctoschema(tableName,"primary_key_name")
	QUIT

discardFunction(functionName,functionHash,isAutoLoad)	;
	; --------------------------------------------------------------------------------------------------
	; Discards all generated plans associated with a function whose name and hash are provided as input.
	; --------------------------------------------------------------------------------------------------
	NEW planName
	SET planName="" FOR  DO  QUIT:""=planName  DO discardPlan(planName)
	.  SET planName=$ORDER(^%ydboctoocto("functions",functionName,functionHash,"plan_metadata",planName))
	; If Octo is performing an auto load of octo-seed, discardFunction() is called with `isAutoLoad` set to 1.
	; In such a case avoid deleting dependency nodes as these are only created during CREATE command execution
	; for the entity which depends on this function and It is not guranteed that the entity will go through CREATE
	; during auto load of octo-seed.
	NEW sub
	IF (isAutoLoad) DO
	. SET sub="" FOR  DO  QUIT:""=sub
	. . SET sub=$ORDER(^%ydboctoocto("functions",functionName,functionHash,sub))
	. . KILL:("check_constraint"'=sub) ^%ydboctoocto("functions",functionName,functionHash,sub)
	ELSE  KILL ^%ydboctoocto("functions",functionName,functionHash);
	QUIT

discardView(viewName,viewGVNAME)
	; This routine is similar to discardTable any changes there may require changes here
	; -----------------
	; Discard plans (_ydboctoP*.m) associated with this view and gvn's maintained to know this association
	; -----------------
	NEW planName,tablePlanNames
	SET planName="" FOR  SET planName=$ORDER(^%ydboctoocto("viewplans",viewName,planName))  QUIT:""=planName  DO
	. Do discardPlan(planName)
	. SET tablePlanNames(planName)="" ; Used while discarding table dependency to the view
	KILL ^%ydboctoocto("viewplans",viewName)
	DO:$DATA(viewGVNAME)
	. ; ----------------
	. ; viewGVNAME is defined. This means it is a call from DROP VIEW.
	. ; Note: viewGVNAME though defined its value will be an empty string
	. ; ----------------
	. ; Remove global variable nodes that record which functions this view depend on.
	. ; ----------------
	. NEW gvn
	. SET gvn="^%ydboctoocto(""viewdependency"",viewName)"
	. ; Note that these global variable nodes need not exist in case of a DROP VIEW IF EXISTS hence the $DATA check below.
	. DO:$DATA(@gvn)
	. . SET gvn="^%ydboctoocto(""viewdependency"",viewName,""functions"")"
	. . ; Note the above gvn might not exist if no function depends on the view
	. . DO:$DATA(@gvn)
	. . . FOR  SET gvn=$QUERY(@gvn)  QUIT:((""=gvn)!(($QSUBSCRIPT(gvn,2)'=viewName)!($QSUBSCRIPT(gvn,3)'="functions")))  DO
	. . . . ; gvn would be like ^%ydboctoocto("viewdependency","V2","functions","SAMEVALUE","ydboctoFN0uUSDY6E7G9VcjaOGNP9G")
	. . . . NEW functionName,functionHash
	. . . . SET functionName=$QSUBSCRIPT(gvn,4)
	. . . . SET functionHash=$QSUBSCRIPT(gvn,5)
	. . . . KILL @gvn
	. . . . ; Need to also kill the following gvn which is maintained in sync with the above
	. . . . ; ^%ydboctoocto("functionviewdependency","SAMEVALUE","ydboctoFN0uUSDY6E7G9VcjaOGNP9G","V2")
	. . . . KILL ^%ydboctoocto("functionviewdependency",functionName,functionHash,viewName)
	. . ; ----------------
	. . ; Remove global variable nodes that record which tables this view depends on.
	. . ; ----------------
	. . ; Note the below gvn might not exist if no table depends on the view
	. . DO:$DATA(^%ydboctoocto("viewdependency",viewName,"tables"))
	. . . NEW tableName SET tableName=""
	. . . FOR  SET tableName=$ORDER(^%ydboctoocto("viewdependency",viewName,"tables",tableName))  QUIT:(""=tableName)  DO
	. . . . ; gvn would be like ^%ydboctoocto(""viewdependency","V2","tables","NAMES")
	. . . . KILL ^%ydboctoocto("viewdependency",viewName,"tables",tableName)
	. . . . ; Need to also kill the following gvn which is maintained in sync with the above
	. . . . ; ^%ydboctoocto("tableviewdependency","NAMES","V2")
	. . . . KILL ^%ydboctoocto("tableviewdependency",tableName,viewName)
	. . . . ; Need to also kill the following gvn which refers to the views plan
	. . . . ; ^%ydboctoocto("tableplans","NAMES","/home/ganesh/.yottadb/r995_x86_64/r/_ydboctoP6SMPLe3ZMQquRLJujRVjKL.m")=""
	. . . . set tmp=""
	. . . . FOR  SET tmp=$ORDER(tablePlanNames(tmp))  QUIT:(""=tmp)  DO
	. . . . . if $DATA(^%ydboctoocto("tableplans",tableName,tmp)) kill ^%ydboctoocto("tableplans",tableName,tmp)
	. . ; ----------------
	. . ; Remove global variable nodes that record which views this view depends on.
	. . ; ----------------
	. . ; Note the below gvn might not exist if no view depends on the view
	. . DO:$DATA(^%ydboctoocto("viewdependency",viewName,"views"))
	. . . NEW dependentOnViewName SET dependentOnViewName=""
	. . . FOR  SET dependentOnViewName=$ORDER(^%ydboctoocto("viewdependency",viewName,"views",dependentOnViewName)) QUIT:(""=dependentOnViewName)  DO
	. . . . ; gvn would be like ^%ydboctoocto("viewdependency","V2","views","V1")
	. . . . KILL ^%ydboctoocto("viewdependency",viewName,"views",dependentOnViewName)
	. . . . ; Need to also kill the following gvn which is maintained in sync with the above
	. . . . ; ^%ydboctoocto("viewdependency","V1","fromview","V2")
	. . . . KILL ^%ydboctoocto("viewdependency",dependentOnViewName,"fromview",viewName)
	. . ; ----------------
	. . ; Remove global variable nodes that record if the view depends on VALUES clause
	. . ; ----------------
	. . ; Note the below gvn might not exist if the current view doesn't use a VALUES clause and an auto upgrade hasn't happened
	. . ; for it.
	. . KILL ^%ydboctoocto("viewdependency",viewName,"values")
	QUIT

discardPlan(srcPlan)
	; ---------------------------------------------------------------------------------------------------------------
	; Internal helper function used by $$discardTable() and $$discardFunction()
	; Given a plan name (corresponding to an M file), it
	;   1) Deletes the .m file.
	;   2) Deletes the corresponding .o file.
	;   3) Deletes the M nodes corresponding to the plan, except "output_columns".
	; Thereby ensuring all plan artifacts are erased and recreated the next time a need arises.
	; ---------------------------------------------------------------------------------------------------------------
	;
	; Note first if the plan is there, for the count at the end. Every generated plan has a "plandirs" node, which the
	; KILL below removes. A plan of a join is listed under each of its tables. So a command that discards the plans of
	; several tables gets here once per table for that plan, and finds the node only the first time. A command that
	; discards the plans of only one of those tables leaves the plan listed under the others, with no "plandirs" node.
	; A plan whose .m file was deleted by hand still has the node, and its object files and its nodes to discard.
	NEW existed
	SET existed=$DATA(^%ydboctoocto("plandirs",srcPlan))
	;
	; 1) Delete the .m file.
	DO deleteFile(srcPlan)
	;
	; 2) Delete the corresponding .o file (possible more than one .o file across multiple directories)
	NEW objPlan
	SET objPlan="" FOR  SET objPlan=$order(^%ydboctoocto("plandirs",srcPlan,objPlan)) QUIT:""=objPlan  DO
	. DO deleteFile(objPlan)
	KILL ^%ydboctoocto("plandirs",srcPlan)
	;
	; 3) Delete the M nodes corresponding to the plan, except "output_columns". A rocto Bind of a statement prepared
	; before the discard parses its query again, and compares the columns of the new plan with these (see sameColumns()
	; below, and get_bind_replan_routine() C function). A regenerated plan sets the node again (see emit_sql_statement()
	; C function).
	NEW sub
	SET sub="" FOR  SET sub=$ORDER(^%ydboctoocto("plan_metadata",srcPlan,sub)) QUIT:sub=""  DO
	. KILL:sub'="output_columns" ^%ydboctoocto("plan_metadata",srcPlan,sub)
	; The plan is gone. Count it for the INFO_DISCARD_COUNTS message (see report_discard_counts() in run_query.c),
	; unless it was gone already.
	IF existed,$INCREMENT(%ydboctoDiscarded("routines"))
	QUIT

sameColumns(oldPlan,newPlan)	; Test if "newPlan" returns the same columns as "oldPlan", which DDL discarded
	; "oldPlan" and "newPlan" are the full paths of the plans' M files. Compares each node of the "output_columns"
	; metadata of the plans (see emit_sql_statement() C function): the name, type and format of each column.
	; discardPlan() keeps that node of a discarded plan. DISCARD ALL deletes it, and a plan with no output (e.g. INSERT) has
	; none. The columns of the old plan are then unknown, and count as the same.
	; Called by get_bind_replan_routine() C function. Returns 1 if the columns are the same or unknown, else 0.
	NEW old,new,same,column,field
	SET old=$NAME(^%ydboctoocto("plan_metadata",oldPlan,"output_columns"))
	SET new=$NAME(^%ydboctoocto("plan_metadata",newPlan,"output_columns"))
	QUIT:'$DATA(@old) 1
	SET same=($GET(@old)=$GET(@new))
	FOR column=1:1:$GET(@old) QUIT:'same  SET field="" FOR  SET field=$ORDER(@old@(column,field)) QUIT:""=field  DO  QUIT:'same
	. SET:@old@(column,field)'=$GET(@new@(column,field)) same=0
	QUIT same

storePlanIndexGen(plan)	; Store in the metadata of "plan" the index generation of each table that its name hashed
	; "plan" is the full path of the plan's M file. hash_index_generation() C function set %ydboctoPlanIndexGen(table) to
	; the generation of each table, or to "" for a table with none. indexGenChanged() reads these nodes.
	; Called by emit_sql_statement() C function as it generates the plan.
	MERGE ^%ydboctoocto("plan_metadata",plan,"indexgen")=%ydboctoPlanIndexGen
	QUIT

indexGenChanged(plan)	; Test if a table that "plan" reads started a new index generation since the plan was generated
	; "plan" is the full path of the plan's M file. A new generation means that a cross reference of the table was
	; completed or removed (see newIndexGen()). Then a new plan of the same query reads the table another way, e.g. reads
	; an index that the plan scans for. A plan generated by an earlier Octo release has no "indexgen" nodes, and counts as
	; unchanged.
	; Called by get_bind_replan_routine() C function, for a prepared statement whose plan DDL did not discard.
	; Returns 1 if a generation changed, else 0.
	NEW table,changed
	SET changed=0,table=""
	FOR  SET table=$ORDER(^%ydboctoocto("plan_metadata",plan,"indexgen",table)) QUIT:(""=table)!changed  DO
	. SET:^%ydboctoocto("plan_metadata",plan,"indexgen",table)'=$GET(^%ydboctoocto("indexgen",table)) changed=1
	QUIT changed

deleteFile(fileName)
	; Deletes the input file.
	; If fileName does not exist, this function will create a file first (in the OPEN command below)
	; and then delete it (in the CLOSE command below). If there are errors in any of the commands,
	; we will skip error handling and return.
	; It is possible we do not have permissions to delete the file. In that
	;    case, skip this and move on to the next step. Hence the "exception" string.
	;    Set $ECODE to empty string in case of an exception just in case it causes error rethrow at caller M frame.
	OPEN fileName:(exception="set $ecode="""" goto deleteFileDone")
	CLOSE fileName:delete
deleteFileDone
	QUIT

