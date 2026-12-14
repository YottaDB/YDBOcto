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
; the shared DDL lock ^%ydboctoocto("ddl",pid) after a build, or 0 if this process does not hold it (rocto's Execute).
; %ydboctoPlanFile is the path of the plan's M file, or "" if unknown (rocto's Execute).
; These notes are not inside "run", so that its line offsets, which M stack traces show, stay.
run(cursorId,routine,wrapInTp,%ydboctoDdlTimeout,%ydboctoPlanFile)
  ; * "routine" variable is of the form "%ydboctoPOyAkV0dwqVINYJD702SbAA"
  ;   where the generated M file name is "_ydboctoPOyAkV0dwqVINYJD702SbAA.m".
  ;   Its "octoPlan0" label runs the query, and returns the key that holds its rows.
  ; * "wrapInTp" is 0 or 1. If 1, the query execution (excluding building any cross references) is wrapped in a TP transaction.
  ; The output key goes in the cursor, where print_temporary_table() and send_result_rows() C functions read it. They do not
  ; read it from the plan's metadata, as a CREATE INDEX may flag the plan stale meanwhile, and another process then
  ; regenerates it, maybe with another output key (see flagTablePlans^%ydboctoDiscard).
  ; YottaDB has no "$$@x@(args)" form, so the routine name, not the whole entryref, is indirect.
  NEW zcmpl,%ydboctopgRowNumber KILL %ydboctoCancel	; see the note on %ydboctoCancel above "run"
  SET zcmpl=$ZCOMPILE DO:$DATA(%ydboctocursor(cursorId,"nullparameters")) nullparameters(cursorId)
  SET:'$ZFIND($ZCONVERT($zcompile,"l"),"-noline_entry") $ZCOMPILE=$ZCOMPILE_" -noline_entry"
  SET %ydboctocursor(cursorId,"output_key")=$$octoPlan0^@(routine)(cursorId,wrapInTp)
  SET $ZCOMPILE=zcmpl
  QUIT
  ;
linkPlan(planName)
  ; Link the plan that this process has just generated.
  ;
  ; Called once a new plan is stored (emit_physical_or_xref_plan() C function). "planName" is the path of its M file,
  ; e.g. ".../_ydboctoPOyAkV0dwqVINYJD702SbAA.m".
  ; A CREATE INDEX on a column, a DROP INDEX, or the end of an automatic index build makes the next run of a query
  ; generate its plan again, under the same routine name. YottaDB links a routine again only when told to. So without
  ; this ZLINK, a process that had linked the old plan would call that one in "run".
  ; The ".m" extension makes ZLINK compile the file, whatever the time of the object file that the old plan left. The
  ; compile has the option that "run" would have given it.
  ; If the plan directory is auto-relink enabled ("*" in $ZROUTINES), this ZLINK also publishes the new plan, as a
  ; ZRUPDATE does, and each other process links it at its next call. Else another process that linked the old plan
  ; keeps it until it ends. Its rows are right, as the old plan builds any cross reference that it reads and misses.
  NEW file,zcmpl
  SET file=$ZPIECE(planName,"/",$ZLENGTH(planName,"/")),zcmpl=$ZCOMPILE
  SET:'$ZFIND($ZCONVERT($ZCOMPILE,"l"),"-noline_entry") $ZCOMPILE=$ZCOMPILE_" -noline_entry"
  ZLINK file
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
  ; Tell "run^%ydboctoCleanup" to keep the cross reference's AIM cache entry if this build is canceled (Ctrl-C or a
  ; rocto CancelRequest).
  ; The caller then needs it to tear the cross reference down. "build_index_via_aim.c" deletes this afterwards.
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
