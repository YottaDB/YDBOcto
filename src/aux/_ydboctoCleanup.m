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
  ; Make a canceled non-autoindex build keep these entries. CREATE INDEX needs them to tear its cross references down.
  ; See "xrefBuild^%ydboctoselect".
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
  ; But a canceled forced build (CREATE INDEX or a startup rebuild) keeps its locks until its undo ends.
  ; CREATE INDEX holds its table's build lock (see "_ydboctoLock.m"). A startup rebuild holds the build lock of each
  ; table it repairs, and ^%ydboctoocto("rebuilding"). Else another build could start on such a table before that undo.
  ; A forced build holds no other lock now: no DDL lock while AIM builds, and AIM's interrupt handler released AIM's.
  ; So there is nothing else to release. Releasing all, then retaking the build locks, would leave that gap open.
  ; A canceled automatic index build needs no undo, so it releases its build lock. But first it kills its marker, which
  ; would else make planners probe the table's build lock on every plan, while this process lives.
  DO autoBuildEnd^%ydboctoLock
  LOCK:'$DATA(%ydboctoForcedIndexBuild)
  QUIT
