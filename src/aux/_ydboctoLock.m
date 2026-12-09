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
; A CREATE INDEX build, or a startup rebuild of a table's indexes, also holds the build lock of its table:
;   ^%ydboctoocto("indexbuild",table)
; It holds no DDL lock while AIM builds, so queries and DDL on other tables keep running.
; DDL that the build depends on waits for that build lock (see lock_ddl_after_builds_of() C function).
; While it holds the build lock, the builder also sets a global node of the same name, the marker:
;   ^%ydboctoocto("indexbuild",table)="index <pid> <index name>" for CREATE INDEX
;   ^%ydboctoocto("indexbuild",table)="repair <pid>" for a startup rebuild
; The index name comes last, as it may contain spaces: it is everything after the second space.
; M lock names and global nodes are separate, so they do not clash.
; The marker supplies the build name for errors, and reserves the name of an index whose record is not stored yet.
; A dead builder's M lock vanishes, but its marker stays. So a marker counts only while its build lock is held.
; -------------------------------------------------------------

%ydboctoLock	;
	QUIT

ALLTABLES()	; A "table" value that means every table. Must match ALL_TABLES in "octo.h".
	QUIT ""

ddlLock(table,timeout)	;
	; Called by lock_ddl_after_builds_of() C function. See its comments.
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

liveBuild(table)	;
	; Returns the description of a live build of "table", or of the first found live build if "table" is $$ALLTABLES.
	; This is just to return at least something meaningful. Returns "0" if there is no live build.
	; Called after a DDL lock timed out, so that the error names the build that blocked it.
	NEW result
	QUIT:table'=$$ALLTABLES $$describeLiveBuild(table)
	SET result="0"
	FOR  SET table=$ORDER(^%ydboctoocto("indexbuild",table))  QUIT:(table="")!(result'="0")  DO
	. SET result=$$describeLiveBuild(table)
	QUIT result

describeLiveBuild(table)	;
	; Returns the description of the build that holds the build lock of "table", from its marker, or "0" if none does.
	; A build lock held without a marker belongs to a build not yet past its first step. That counts as none.
	; Reads the marker first, and probes the build lock only if its process is alive. A build starts by taking that lock
	; with no marker yet. So a probe then could make it fail, and the usual case, with no build, needs no probe.
	NEW marker,pid
	SET marker=$GET(^%ydboctoocto("indexbuild",table))
	QUIT:'$$markerLive(marker) "0"
	QUIT:$$buildLockFree(table) "0"
	SET pid=$PIECE(marker," ",2)
	QUIT:$PIECE(marker," ")="index" "index "_$$markerIndexName(marker)_" on table "_table_" is being built by pid "_pid
	QUIT "indexes of table "_table_" are being rebuilt at startup by pid "_pid

buildingIndex(name)	;
	; Called by check_relation_name_in_use() C function.
	; Returns 1 if a live CREATE INDEX is building an index named "name", whose record is not stored yet. Else returns 0.
	; So no new table, view or index takes that name before the build stores the record.
	NEW table,marker,found
	SET found=0,table=""
	FOR  SET table=$ORDER(^%ydboctoocto("indexbuild",table))  QUIT:(table="")!found  DO
	. SET marker=$GET(^%ydboctoocto("indexbuild",table))
	. QUIT:($PIECE(marker," ")'="index")!(name'=$$markerIndexName(marker))
	. QUIT:'$$markerLive(marker)
	. SET found='$$buildLockFree(table)
	QUIT found

markerLive(marker)	;
	; Returns 1 if "marker" names a process that is alive, else 0. A builder that died leaves its marker behind.
	; Then no probe of its build lock is needed. A probe could make a new build of the table fail to take that lock.
	; A marker with no valid pid counts as dead too, as in index_build_in_progress() C function. Pid 0 would mean
	; this process to $ZGETJPI().
	NEW pid
	SET pid=$PIECE(marker," ",2)
	QUIT:(pid'?1.N)!'pid 0
	QUIT $ZGETJPI(pid,"ISPROCALIVE")

markerIndexName(marker)	;
	; Returns the index name from the CREATE INDEX marker "index <pid> <index name>". The name may contain spaces.
	QUIT $PIECE(marker," ",3,$LENGTH(marker," "))

lockTableForRepair(table)	;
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

unlockTablesForRepair	;
	; Kills the marker and releases the build lock of each table that lockTableForRepair() locked.
	NEW table
	SET table="" FOR  SET table=$ORDER(%ydboctoRepairTables(table))  QUIT:table=""  DO
	. KILL ^%ydboctoocto("indexbuild",table)
	. LOCK -^%ydboctoocto("indexbuild",table)
	KILL %ydboctoRepairTables
	QUIT

buildLockFree(table)	;
	; Returns 1 if no other process holds the build lock of "table", else 0.
	; A process's own M locks never conflict, so this process's own build lock counts as free.
	LOCK +^%ydboctoocto("indexbuild",table):0
	QUIT:'$TEST 0
	LOCK -^%ydboctoocto("indexbuild",table)
	QUIT 1
