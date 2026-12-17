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

; YDBOcto#1167 : "run" starts with a KILL of %ydboctoCancel. %ydboctoCancel(table,column,...) nodes are set while a cross
; reference is built ("xrefPlan" of a _ydboctoX*.m routine), which only happens inside "run", and are removed when the
; build is done. A build that stopped on an error left its node behind, and the next query was then reported as
; canceled ("is_query_canceled()"). Nothing is being built or canceled when a query starts, so "run" removes what is
; left.
; "%ydboctoDdlTimeout" and "%ydboctoPlanFile" are for autoBuild^%ydboctoLock, which the plan calls. M passes them down, as
; formal parameters are visible to the routines that "run" calls. %ydboctoDdlTimeout is the timeout in seconds to retake
; the shared DDL lock ^%ydboctoocto("ddl",pid) after a build, which the caller holds (run_query() and handle_execute() C
; functions). %ydboctoPlanFile is the path of the plan's M file.
; These notes are not inside "run", so that its line offsets, which M stack traces show, stay.
run(cursorId,routine,wrapInTp,%ydboctoDdlTimeout,%ydboctoPlanFile)	; Run the plan "routine" of a query
  ; * "routine" variable is of the form "%ydboctoPOyAkV0dwqVINYJD702SbAA"
  ;   where the generated M file name is "_ydboctoPOyAkV0dwqVINYJD702SbAA.m".
  ;   We need to prefix a "^" to it before invoking the M program using "DO" with entryref indirection.
  ; * "wrapInTp" is 0 or 1. If 1, the query execution (excluding building any cross references) is wrapped in a TP transaction.
  NEW rtn,zcmpl,%ydboctopgRowNumber KILL %ydboctoCancel	; see the note on %ydboctoCancel above "run"
  SET rtn="^"_routine,zcmpl=$ZCOMPILE DO:$DATA(%ydboctocursor(cursorId,"nullparameters")) nullparameters(cursorId)
  SET:'$ZFIND($ZCONVERT($zcompile,"l"),"-noline_entry") $ZCOMPILE=$ZCOMPILE_" -noline_entry"
  DO @rtn@(cursorId,wrapInTp)
  SET $ZCOMPILE=zcmpl
  QUIT
  ;
nullparameters(cursorId)
  ; YDBOcto#1127 : A bind parameter whose value is NULL (e.g. from JDBC "setNull()") reaches "run" as an empty string in
  ; %ydboctocursor(cursorId,"parameters",n), with %ydboctocursor(cursorId,"nullparameters",n) set by "handle_execute.c"
  ; (C code cannot set a variable to $ZYSQLNULL). Set such parameters to $ZYSQLNULL so the query sees SQL NULL.
  ; "nullparameters" must stay in sync with OCTOLIT_NULLPARAMETERS in "octo.h".
  ; This is a separate label, called from an existing line of "run", so the line offsets of "run" (which show up in
  ; M stack traces, e.g. in a JOBEXAM file) stay the same.
  NEW parm
  SET parm="" FOR  SET parm=$ORDER(%ydboctocursor(cursorId,"nullparameters",parm)) QUIT:""=parm  SET %ydboctocursor(cursorId,"parameters",parm)=$ZYSQLNULL
  QUIT
  ;
xrefBuild(routine) ; Octo entry point (CREATE INDEX, and a startup rebuild of an index) to force the real (nmonly=0)
  ; AIM xref build immediately,
  ; instead of leaving it to whenever a matching query triggers it lazily.
  ; "routine" is of the same form as in "xrefMetadata" below; see that tag's comment for why the ZLINK is needed.
  NEW entryref
  SET entryref="xrefPlan^"_routine
  ZLINK "_"_$ZEXTRACT(routine,2,31)
  ; %ydboctoForcedIndexBuild says that CREATE INDEX or a process start runs this build, not a query. It has two effects:
  ; 1) The build routine called below does not mark the cross reference complete, or record an automatic index.
  ;    The caller marks it complete later, so no query uses the index before then.
  ; 2) If the user cancels a CREATE INDEX, "run^%ydboctoCleanup" does not delete the ^%ydbAIMOctoCache entry of the cross
  ;    reference, or release the table's build lock. CREATE INDEX still needs both, to remove the part-built index.
  ; "run_index_xref_build()" in "build_index_via_aim.c" deletes %ydboctoForcedIndexBuild once the build ends.
  SET %ydboctoForcedIndexBuild=1
  ; 0 is passed as cursorId here because cursorId is unused for xrefs on globals (only local xrefs use it).
  ; (see the comment on the xrefPlan entry point in src/m_templates/tmpl_physical_plan.ctemplate)
  DO @entryref@(0)
  QUIT
  ;
xrefMetadata(routine) ; Octo entry point to get AIM xref metadata before creating xref
  ; The metadata contains the location of the AIM global in
  ; ^%ydbAIMOctoCache(<table>,<column>,"location") so that we can inline it in generated plans.
  ; The metadata also contains comments, and cancellation information
  ; Note: "routine" variable is of the form "%ydboctoXOyAkV0dwqVINYJD702SbAA"
  ;   where the generated M file name is "_ydboctoXOyAkV0dwqVINYJD702SbAA.m".
  ;
  ; The xref routine name is dependent on the names of the table and column corresponding to the xref.
  ; This means it is possible 2 unrelated tables could have the same table and column name but a completely
  ; different structure otherwise and end up with the same xref plan name. If we create one such table, run
  ; a select query that creates the xref M routine and then drop the table and then create the second unrelated
  ; table and run a selecct query that again uses the xref M routine with the same name (but different contents)
  ; we would come here again and the DO call below would use the already loaded M routine from the first table
  ; leading to incorrect query results. Therefore we do an explicit ZLINK to ensure the new M routine contents
  ; are linked/loaded into the process address space (YDBOcto#904) before the DO call below. Since the routine
  ; name can at most be 31 characters long, we use that below as YDB_MAX_IDENT macro cannot be used in M code.
  ZLINK "_"_$ZEXTRACT(routine,2,31)
  DO xrefMetadata^@routine
  QUIT
