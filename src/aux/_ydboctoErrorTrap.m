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

; -------------------------------------------------------------------------------------------------------------------------
; Error traps that let Octo report an error raised where Octo's error codes are not defined.
;
; Octo's M code raises its own errors with "ZMESSAGE %ydboctoerror(name)", after it puts their parameters in
; %ydboctoerror(name,n). "src/ydb_error_check.c" turns the code back into an Octo error message. An index expression
; runs that code in two places that cannot see the Octo process's local variables:
; - In AIM's worker processes, which scan the table to build a cross reference.
;   AIM then reports only %YDBAIM-F-SCANINCOMPLETE.
; - In a trigger, when a later write updates the cross reference.
;   Its local variables, including the parameters, vanish when the trigger ends.
; Either way, %ydboctoerror(name) is undefined, so the user sees %YDB-E-LVUNDEF instead of the error.
;
; _ydboctoInit.m sets two traps that carry the error to the Octo process, which then raises it again:
; - "worker" is the $ETRAP of AIM's workers, from the "ydb_etrap" environment variable.
;   It saves the error in ^%ydboctoocto("errorrelay",<Octo pid>) and halts.
; - "trap" is the $ETRAP of the Octo process. In a trigger, it saves the error in $ZTWORMHOLE.
;   Outside a trigger, it raises a saved error again.
;
; "trap" clears $ETRAP once it has handled an error outside a trigger, so it does not run again at every stack level.
; "src/ydb_error_check.c" calls "arm" to set $ETRAP again once it has reported the error.
; -------------------------------------------------------------------------------------------------------------------------

%ydboctoErrorTrap	;
	QUIT

arm	;
	; Set the $ETRAP of an Octo or rocto process. _ydboctoInit.m calls this at startup.
	; "src/ydb_error_check.c" calls it after each error, as "trap" clears $ETRAP once it has handled an error.
	; First discard any error that a trap left for a later one to report, as it is stale by now.
	; It may have been left while $ETRAP was empty, or by an earlier process with the same pid.
	SET $ZTWORMHOLE=""
	KILL:$DATA(^%ydboctoocto("errorrelay",$JOB)) ^%ydboctoocto("errorrelay",$JOB)
	SET $ETRAP="DO trap^%ydboctoErrorTrap"
	QUIT

trap	;
	; $ETRAP of an Octo or rocto process. See the comment at the top of this routine.
	NEW zs,name,parm,wormhole,relay,i,piece
	SET zs=$ZSTATUS
	; raiseCode() below raised a YottaDB error with its bare code. Restore the $ZSTATUS it saved.
	IF $PIECE(zs,",",2)?1"raiseCode+"1.N1"^%ydboctoErrorTrap",$DATA(%ydboctoerrorzstatus) DO  QUIT
	. SET $ZSTATUS=%ydboctoerrorzstatus,$ETRAP=""
	. KILL %ydboctoerrorzstatus
	; In a trigger, save the name and parameters of an Octo error, as they vanish when the trigger ends.
	; Keep $ETRAP, as clearing it inside a trigger would not stop this from running at the trigger's lower stack levels.
	; Keep what an inner stack level saved, as an outer one may no longer see the parameters.
	IF $ZTLEVEL DO  QUIT
	. QUIT:$ZTWORMHOLE'=""
	. SET name=$$errorName(zs)
	. QUIT:name=""
	. ; Cut each parameter to 4000 characters, as $ZTWORMHOLE holds at most 128KB
	. SET wormhole=name,i=""
	. FOR  SET i=$ORDER(%ydboctoerror(name,i)) QUIT:i=""  DO
	. . SET wormhole=wormhole_$CHAR(0)_i_"="_$ZWRITE($EXTRACT(%ydboctoerror(name,i),1,4000))
	. SET $ZTWORMHOLE=wormhole
	; Outside a trigger, $ZTWORMHOLE is only ever set above. Clear it, so that a stale value cannot be reported later.
	SET wormhole=$ZTWORMHOLE,$ZTWORMHOLE=""
	; A worker of AIM's scan failed, and AIM reports only that the scan did not complete. Report the worker's error.
	SET relay=$NAME(^%ydboctoocto("errorrelay",$JOB))
	IF zs["SCANINCOMPLETE",$DATA(@relay) DO
	. SET name=$GET(@relay@("name"))
	. MERGE parm=@relay@("parm")
	. SET %ydboctoerrorzstatus=$GET(@relay)
	. KILL @relay
	. ; A YottaDB error, such as DIVZERO, has no Octo name
	. DO:name="" raiseCode(+%ydboctoerrorzstatus)
	. KILL %ydboctoerrorzstatus
	. DO raise(name,.parm)
	; A trigger saved this Octo error. Raise it again with the parameters the trigger saved.
	; Check the name too, in case the error that unwound the trigger was not the one it saved.
	IF wormhole'="" SET name=$PIECE(wormhole,$CHAR(0),1) IF name=$$errorName(zs) DO
	. FOR i=2:1:$LENGTH(wormhole,$CHAR(0)) DO
	. . SET piece=$PIECE(wormhole,$CHAR(0),i)
	. . SET parm($PIECE(piece,"=",1))=$ZWRITE($PIECE(piece,"=",2,$LENGTH(piece,"=")),1)
	. DO raise(name,.parm)
	; Any other error passes through to the C caller unchanged
	SET $ETRAP=""
	QUIT

worker	;
	; $ETRAP of an AIM worker process, which gets it from the "ydb_etrap" environment variable that _ydboctoInit.m sets.
	; "ppid", the pid of the Octo process, is a formal parameter of AIM's worker code.
	; Save the error for "trap" in that process. If several workers fail, the first one to save its error wins.
	; HALT, so that AIM sees the scan of this worker as incomplete.
	NEW name,relay,i
	QUIT:'$DATA(ppid)	; Not an AIM worker, so let the error take its usual course
	TROLLBACK:$TLEVEL	; A worker can fail inside a transaction
	SET relay=$NAME(^%ydboctoocto("errorrelay",ppid))
	TSTART ()
	IF '$DATA(@relay) DO
	. SET name=$$errorName($ZSTATUS)
	. SET @relay=$ZSTATUS,@relay@("name")=name
	. QUIT:name=""
	. SET i="" FOR  SET i=$ORDER(%ydboctoerror(name,i)) QUIT:i=""  SET @relay@("parm",i)=$EXTRACT(%ydboctoerror(name,i),1,4000)
	TCOMMIT
	HALT

errorName(zs)	;
	; Returns the name of the Octo error that $ZSTATUS value "zs" reports, or "" if it is not an Octo error.
	; Where Octo's error codes are undefined, "ZMESSAGE %ydboctoerror(name)" fails with an LVUNDEF that names it.
	; Otherwise, look up the error's code.
	NEW code,name
	IF zs["LVUNDEF",zs["%ydboctoerror(""" QUIT $PIECE($PIECE(zs,"%ydboctoerror(""",2),"""",1)
	SET code=+zs,name=""
	FOR  SET name=$ORDER(%ydboctoerror(name)) QUIT:name=""  QUIT:code=$GET(%ydboctoerror(name))
	QUIT name

raise(name,parm)	;
	; Raise Octo error "name" again with parameters "parm", for "src/ydb_error_check.c" to report.
	; With $ETRAP empty here, the error goes to the caller's level, where "trap" lets it through to the C caller.
	NEW $ETRAP,i
	SET $ETRAP=""
	SET i="" FOR  SET i=$ORDER(parm(i)) QUIT:i=""  SET %ydboctoerror(name,i)=parm(i)
	ZMESSAGE %ydboctoerror(name)
	QUIT

raiseCode(code)	;
	; Raise YottaDB error "code" again. "trap" then restores the $ZSTATUS that the caller saved in %ydboctoerrorzstatus.
	; Raising the bare code would otherwise report this location and lose details, such as an LVUNDEF's variable name.
	NEW $ETRAP
	SET $ETRAP=""
	ZMESSAGE code
	QUIT
