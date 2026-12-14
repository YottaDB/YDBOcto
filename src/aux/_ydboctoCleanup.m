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

run
  ; Cancellation with YDBAIM only throws aways the Octo-level metadata, rather than the entire AIM level cross-reference. This
  ; means that cancellation deletes ^%ydbAIMOctoCache(<table>,<column>) but keeps the ^%ydbAIMD* globals. The cross-reference stays
  ; in a half-built state and may be resumed by another query.
  ;
  ; Note: _ydboctoX*.m has the corresponding sets of %ydboctoCancel lvn which are used here.
  NEW tableName,columnName
  SET tableName="",columnName=""
  ; %ydboctoForcedIndexBuild is set while a CREATE INDEX or a process start builds a cross reference (see
  ; "xrefBuild^%ydboctoselect"). If this cancel stopped such a build, keep these entries: the build's caller needs them
  ; to tear its cross references down. Else delete them, as described above.
  IF '$DATA(%ydboctoForcedIndexBuild) FOR  SET tableName=$ORDER(%ydboctoCancel(tableName)) QUIT:""=tableName  DO
  . FOR  SET columnName=$ORDER(%ydboctoCancel(tableName,columnName)) QUIT:""=columnName  DO
  . . KILL:$DATA(%ydboctoCancel(tableName,columnName,"aimXref")) ^%ydbAIMOctoCache(tableName,columnName)
  . . KILL:$DATA(%ydboctoCancel(tableName,columnName,"localTableXref")) @%ydboctoCancel(tableName,columnName,"localTableXref")
  KILL %ydboctoCancel
  ; Set to let run_query know the query was canceled
  SET %ydboctoCancel=1
  ; Rollback TP transaction if active (note: we don't know of a case why it won't be active).
  TROLLBACK:$TLEVEL
  ; Release any existing locks as they are no longer needed for the canceled query.
  ; But if %ydboctoForcedIndexBuild is set, i.e. this cancel stopped a CREATE INDEX build or a rebuild at process
  ; start, keep the locks until its undo ends. CREATE INDEX holds its table's build lock (see "_ydboctoLock.m").
  ; A process start holds the build lock of each table it repairs, and ^%ydboctoocto("rebuilding"). Else another build
  ; could start on such a table before that undo.
  ; Such a build holds no other lock now: no DDL lock while AIM builds, and AIM's interrupt handler released AIM's.
  ; So there is nothing else to release. Releasing all, then retaking the build locks, would leave that gap open.
  ; A canceled automatic index build needs no undo, so it releases its build lock. But first it kills its marker,
  ; ^%ydboctoocto("indexbuild",<table>), which names this process. A planner that finds a marker of a live process
  ; probes the table's build lock, to see whether the build still runs (see "index_build_in_progress()" C function).
  ; A marker left behind would make every plan of the table, in every process, do that probe until this process ends.
  DO autoBuildEnd^%ydboctoLock
  LOCK:'$DATA(%ydboctoForcedIndexBuild)
  QUIT
