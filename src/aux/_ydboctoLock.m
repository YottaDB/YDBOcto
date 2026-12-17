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
; M locks that keep DDL away from an index build.
;
; Every query holds the shared DDL lock ^%ydboctoocto("ddl",pid). DDL holds the exclusive DDL lock ^%ydboctoocto("ddl").
; A CREATE INDEX build, a startup rebuild of a table's indexes, or a query's automatic index build also holds the build
; lock of its table:
;   ^%ydboctoocto("indexbuild",table)
; It holds no DDL lock while AIM builds, so queries and DDL on other tables keep running.
; DDL that the build depends on waits for that build lock (see take_exclusive_ddl_lock() C function).
; While it holds the build lock, the builder also sets a global node of the same name, the marker:
;   ^%ydboctoocto("indexbuild",table)="index <pid> <index name>" for CREATE INDEX
;   ^%ydboctoocto("indexbuild",table)="repair <pid>" for a startup rebuild
;   ^%ydboctoocto("indexbuild",table)="autoindex <pid> <column>" for an automatic index build (see autoBuild())
; The index or column name comes last, as it may contain spaces: it is everything after the second space.
; M lock names and global nodes are separate, so they do not clash.
; The marker supplies the build name for errors, and reserves the name of an index whose record is not stored yet.
; A dead builder's M lock vanishes, but its marker stays. So a marker counts only while its build lock is held.
; -------------------------------------------------------------

%ydboctoLock	; Not an entry point: call one of its labels
	QUIT

ALLTABLES()	; A "table" value that means every table. Must match WAIT_FOR_ALL_BUILDS in "octo.h".
	QUIT ""

ddlLock(table,timeout)	; Take the exclusive DDL lock after the builds of "table"
	; Called by take_exclusive_ddl_lock() C function. See its comments.
	; Takes the exclusive DDL lock and the build lock of "table", all or none, waiting up to "timeout" seconds.
	; If "table" is $$ALLTABLES, takes every build lock instead, via their parent.
	; Then releases that build lock, and holds only the exclusive DDL lock.
	; Returns "" once locked. On a timeout, returns $$liveBuild(): a live build's description, or "0" if none.
	NEW build
	SET build=$SELECT(table=$$ALLTABLES:$NAME(^%ydboctoocto("indexbuild")),1:$NAME(^%ydboctoocto("indexbuild",table)))
	; Wait for both at once. A wait while holding one of them could deadlock with a builder that retakes the DDL lock.
	LOCK +(^%ydboctoocto("ddl"),@build):timeout
	IF $TEST LOCK -@build QUIT ""
	QUIT $$liveBuild(table)

liveBuild(table)	; Return the description of a live build of "table", or of any live build if "table" is $$ALLTABLES
	; This is just to return at least something meaningful. Returns "0" if there is no live build.
	; Called after a DDL lock timed out, so that the error names the build that blocked it.
	NEW result
	QUIT:table'=$$ALLTABLES $$describeLiveBuild(table)
	SET result="0"
	FOR  SET table=$ORDER(^%ydboctoocto("indexbuild",table))  QUIT:(table="")!(result'="0")  DO
	. SET result=$$describeLiveBuild(table)
	QUIT result

describeLiveBuild(table)	; Return the description of the build that holds the build lock of "table", or "0" if none does
	; Also called by issue_index_build_lock_error() C function, when CREATE INDEX cannot take that lock.
	NEW marker,pid
	SET marker=$$buildMarker(table)
	QUIT:marker="" "0"
	SET pid=$PIECE(marker," ",2)
	QUIT:$PIECE(marker," ")="index" "index "_$$markerIndexName(marker)_" on table "_table_" is being built by pid "_pid
	QUIT:$PIECE(marker," ")="autoindex" $$describeAutoBuild(table,$$markerIndexName(marker),pid)
	QUIT "indexes of table "_table_" are being rebuilt at startup by pid "_pid

buildInProgress(table)	; Test if another process is building an index of "table"
	; Called by index_build_in_progress() C function, when a plan is generated.
	QUIT $$buildMarker(table)'=""

buildMarker(table)	; Return the marker of the build of "table" that another process is running, or "" if none is
	; A build lock held without a marker belongs to a build not yet past its first step. That counts as none.
	; Reads the marker first, and probes the build lock only if its process is alive. A build starts by taking that lock
	; with no marker yet. So a probe then could make it fail, and the usual case, with no build, needs no probe.
	; The build may end at any time, and kill its marker. So a caller that needs the marker must use the one returned here,
	; and not read it again.
	NEW marker
	SET marker=$GET(^%ydboctoocto("indexbuild",table))
	QUIT:'$$markerLive(marker) ""
	QUIT:$$buildLockFree(table) ""
	QUIT marker

markIndexBuild(table,indexName)	; Set the marker of a CREATE INDEX build of the index "indexName" on "table"
	; Called by start_index_build() C function, once it holds the build lock of "table".
	SET ^%ydboctoocto("indexbuild",table)="index "_$JOB_" "_indexName
	QUIT

buildingIndex(name)	; Test if a live CREATE INDEX is building an index named "name"
	; Called by check_relation_name_in_use() C function.
	; Its record is not stored yet.
	; So no new table, view or index takes that name before the build stores the record.
	; An automatic index build reserves no name: its marker names a column, and its record is stored in one transaction.
	NEW table
	SET table=$$nameMarkerTable(name)
	QUIT:table="" 0
	QUIT '$$buildLockFree(table)

nameMarkerTable(name)	; Return the table of a CREATE INDEX marker that reserves the index name "name" for a live process, or ""
	; Unlike buildingIndex(), it does not probe the build lock. So freeAutoIndexName^%ydboctoIndex can call it in a
	; transaction. A reused pid makes a dead build's marker look live, which only costs that caller the next free name.
	NEW table,marker,result
	SET result="",table=""
	FOR  SET table=$ORDER(^%ydboctoocto("indexbuild",table))  QUIT:(table="")!(result'="")  DO
	. SET marker=$GET(^%ydboctoocto("indexbuild",table))
	. QUIT:($PIECE(marker," ")'="index")!(name'=$$markerIndexName(marker))
	. SET:$$markerLive(marker) result=table
	QUIT result

markerLive(marker)	; Test if "marker" names a live process
	; A builder that died leaves its marker behind.
	; Then no probe of its build lock is needed. A probe could make a new build of the table fail to take that lock.
	; A marker with no valid pid counts as dead too. Pid 0 would mean this process to $ZGETJPI().
	NEW pid
	SET pid=$PIECE(marker," ",2)
	QUIT:(pid'?1.N)!'pid 0
	QUIT $ZGETJPI(pid,"ISPROCALIVE")

markerIndexName(marker)	; Return the index name in the CREATE INDEX marker "index <pid> <index name>"
	; The name may contain spaces.
	QUIT $PIECE(marker," ",3,$LENGTH(marker," "))

lockTableForRepair(table)	; Lock "table" for a repair of its indexes at process start
	; Called at process start, before a repair of the indexes of "table" (listRebuilds^%ydboctoIndex and
	; lock_table_for_repair() C function). The caller holds the exclusive DDL lock.
	; Takes the build lock of "table" with zero timeout. So a table whose build lock is held, e.g. by a CREATE INDEX
	; in progress in another process, is skipped, not waited for. Waiting would hold the exclusive DDL lock, and so stall
	; every query and DDL statement, until that build ends, which can take hours.
	; Sets the marker "repair <pid>", so that DDL that times out on this lock names the repair.
	; %ydboctoRepairTables(table) lists the locked tables for unlockTablesForRepair(), which releases them all at the end.
	; Returns 1 if this process holds the build lock, else 0.
	QUIT:$DATA(%ydboctoRepairTables(table)) 1
	LOCK +^%ydboctoocto("indexbuild",table):0
	QUIT:'$TEST 0
	SET ^%ydboctoocto("indexbuild",table)="repair "_$JOB,%ydboctoRepairTables(table)=""
	QUIT 1

unlockTablesForRepair	; Kill the marker and release the build lock of each table that lockTableForRepair() locked
	NEW table
	SET table="" FOR  SET table=$ORDER(%ydboctoRepairTables(table))  QUIT:table=""  DO
	. KILL ^%ydboctoocto("indexbuild",table)
	. LOCK -^%ydboctoocto("indexbuild",table)
	KILL %ydboctoRepairTables
	QUIT

buildLockFree(table)	; Test if no other process holds the build lock of "table"
	; A process's own M locks never conflict, so this process's own build lock counts as free.
	LOCK +^%ydboctoocto("indexbuild",table):0
	QUIT:'$TEST 0
	LOCK -^%ydboctoocto("indexbuild",table)
	QUIT 1

describeAutoBuild(table,column,pid)	; Return the description of an automatic index build of "column" of "table" by process "pid"
	QUIT "automatic index on column "_column_" of table "_table_" is being built by pid "_pid

; -------------------------------------------------------------
; Automatic index builds
;
; The plan of a query builds each cross reference it reads that is not complete, before it reads any row.
; It holds the build lock of the table meanwhile, as CREATE INDEX does, but never the exclusive DDL lock.
; That lock is not needed: an automatic index has no name to reserve, and the plan that builds it is the one using it.
; It releases the query's shared DDL lock while it waits for the build lock and builds, so DDL on other tables runs.
; run^%ydboctoselect passes it %ydboctoDdlTimeout and %ydboctoPlanFile, as formal parameters (see the notes there).
; autoBuild() sets %ydboctoAutoBuildTable while it holds a build lock, for autoBuildEnd().
; -------------------------------------------------------------

autoBuild(table,column,routine,cursorId)	; Build the cross reference (table,column) of a query under the build lock
	; Called by the plan of a query (octoPlan0 in a _ydboctoP*.m routine) for the cross reference (table,column), if it
	; is not complete. Builds it by calling xrefPlan^routine, while it holds the build lock of "table" and no DDL lock.
	; So CREATE TABLE and other DDL on other tables run meanwhile. DDL on "table" waits for the build lock, then fails.
	; If another process holds the build lock, a build of the table runs there, and this waits for it to end.
	NEW timeout,entryref
	SET timeout=%ydboctoDdlTimeout
	; Release the shared DDL lock while this waits for the build lock and builds. A build may take hours.
	LOCK -^%ydboctoocto("ddl",$JOB)
	LOCK +^%ydboctoocto("indexbuild",table)
	SET %ydboctoAutoBuildTable=table
	; DDL on "table" (e.g. DROP TABLE, DROP INDEX or DISCARD XREFS) takes the build lock with its DDL lock, and so may have
	; run while this waited for the build lock. It discards the plan. Then stop before the build: else it would make an
	; automatic index of a table that is gone, or bring back a cross reference that the DDL just removed.
	; The check after the build stays, as DDL on another table that the plan reads may still discard it meanwhile.
	IF $$planDiscarded DO autoBuildEnd ZMESSAGE %ydboctoerror("PLANDISCARDED")
	; Recheck: another builder may have just finished it
	IF '$GET(^%ydbAIMOctoCache(table,column,"completed?"))  DO
	. ; Set the marker only once the build lock is held, as CREATE INDEX does. A marker set first would make a probe by
	. ; a planner or by describeLiveBuild() look like a build.
	. SET ^%ydboctoocto("indexbuild",table)="autoindex "_$JOB_" "_column
	. ; xrefPlan marks the cross reference complete, in a transaction that also starts a new index generation of the table
	. ; if a plan scans it because the cross reference was incomplete (see storeAutoIndex^%ydboctoIndex). Queries that
	. ; scanned the table meanwhile then get a new plan.
	. SET entryref="xrefPlan^"_routine
	. DO @entryref@(cursorId)
	DO autoBuildEnd
	; The query still reads other tables after the build: joins, subqueries and views. The shared DDL lock covers them.
	LOCK +^%ydboctoocto("ddl",$JOB):timeout
	ZMESSAGE:'$TEST %ydboctoerror("DDLLOCKTIMEOUT")
	; DDL on a table that the plan reads discards the plan. So a plan whose metadata is gone may read a dropped table, or
	; a dropped cross reference. Stop the query with an error. A plan of an old index generation still gives correct
	; results.
	ZMESSAGE:$$planDiscarded %ydboctoerror("PLANDISCARDED")
	QUIT

autoBuildEnd	; Kill the marker of the automatic build that autoBuild() started, if any, and release its build lock
	; Also called by run^%ydboctoCleanup on a cancel, and after an M error in the plan (by run_query() and
	; handle_execute() C functions). Else an M error would leave rocto holding the build lock, blocking DDL on the
	; table until the connection ends. A canceled build needs no undo. The next build rescans the whole table, as AIM
	; records a piece as done only once its scan ends. The triggers that AIM set stay, and keep its entries current.
	; A process that dies mid-build leaves its marker, but loses its lock, as CREATE INDEX does. markerLive() then reads
	; the marker as dead, and the next build overwrites it.
	NEW table
	SET table=$GET(%ydboctoAutoBuildTable)
	QUIT:table=""
	KILL:$PIECE($GET(^%ydboctoocto("indexbuild",table))," ",1,2)=("autoindex "_$JOB) ^%ydboctoocto("indexbuild",table)
	LOCK -^%ydboctoocto("indexbuild",table)
	KILL %ydboctoAutoBuildTable
	QUIT

planDiscarded()	; Test if DDL discarded the plan of the query, %ydboctoPlanFile
	; DDL that discards a plan kills its "output_key" metadata node. GET_PLAN_METADATA_DB_NODE in "octo.h" reads that node
	; in C.
	QUIT '$DATA(^%ydboctoocto("plan_metadata",%ydboctoPlanFile,"output_key"))
