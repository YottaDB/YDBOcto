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

%ydboctoDefaultGld	;
	QUIT

createIfMissing(gldfile,errtext,gdedefaults)
	; Called from octo_init() (src/octo_init.c) when ydb_gbldir is set neither in the environment nor in octo.conf. Octo then
	; defaults the global directory to "gldfile" (octo.gld in the current directory, OCTO_DEFAULT_GBLDIR in src/octo.h),
	; and this routine creates it if it does not exist yet (YDBOcto#808). An existing file is used as is.
	;
	; The creation mirrors what ydb_env_set (set^%YDBENV) does for a new $ydb_dir: GDE is fed the "template" lines and the
	; DEFAULT, YDBOCTO and YDBAIM sections of $ydb_dist/gdedefaults, so that the %ydbocto* and %ydbAIM* globals get their
	; own regions with the key size, record size and null subscript settings Octo and AIM need, and then MUPIP CREATE
	; creates the database file of each region. Two differences from ydb_env_set: the database files go to the current
	; directory next to the global directory (default.dat, %ydbocto.dat, %ydbaim.dat) instead of $ydb_dir/$ydb_rel/g/, and
	; journaling is not turned on, as this is a convenience database for a process that was started without any setup.
	;
	; This routine never deletes a database file, so it cannot delete a user's. Should MUPIP CREATE fail, the database
	; files it did create stay, and the next run reports them as being in the way. If one of the files the new global
	; directory would use is already there, nothing is created.
	;
	; Several processes can start at once in the same directory. octo_init() calls this routine holding an flock(2) lock on
	; the current directory, so one at a time creates, and the others then find "gldfile" and use it. The kernel releases
	; that lock when its holder exits, however it exits. The global directory is built under the private name
	; "gldfile".<pid> and linked to "gldfile" only once every database file exists, so a half-made "gldfile" is never seen.
	; The only file ever deleted is that private one.
	;
	; As in %YDBENV: the global directory names its database files by absolute path, so that it also works when used
	; from another directory (with ydb_gbldir set to it), and messages name files by absolute path too; success is judged
	; by the files GDE and MUPIP leave behind, not only by their error output; PIPE devices are closed with a 30 second
	; timeout rather than the 2 second default, which a loaded system can exceed while GDE or MUPIP is still finishing,
	; leaving $ZCLOSE set to -99 (YDB#1266); MUPIP errors are recognized with the ydb_msgprefix prefix
	; (YDB#945); regions with AutoDB set are left to YottaDB to create; $ydb_dist is used with symbolic links resolved;
	; and an error trap makes sure an unexpected error leaves nothing half made (%YDBENV has its own, Etrap).
	;
	; Returns 0 if the global directory already existed, 2 if it was created, and 1 if creating it failed, in which case
	; "errtext" (an output parameter) holds the reason (the GDE or MUPIP error lines) for the caller to report.
	; "gdedefaults" (optional) is the file to read the GDE commands from, $ydb_dist/gdedefaults if not supplied; octo_init()
	; does not supply it, the default_gbldir tests do, to exercise the error paths with GDE commands of their own.
	NEW dist,utilso,errpat,msgpat,prefix,io,line,section,keep,region,dbfile,tmpgld,mupipmsgs,failed
	SET errtext=""
	QUIT:$ZLENGTH($ZSEARCH(gldfile,-1)) 0
	SET gldfile=$ZPARSE(gldfile)	; absolute path, for the messages below and for GDE and MUPIP
	SET tmpgld=gldfile_"."_$JOB
	; An unexpected error (e.g. an OPEN that fails) removes the private global directory, and then goes on to the caller,
	; octo_init(), which reports it: the trap does not clear $ECODE. It may run once per stack level the error passes;
	; "cleanup" can be repeated.
	NEW $ETRAP
	SET $ETRAP="DO cleanup^%ydboctoDefaultGld"
	SET dist=$ZPARSE($ZTRNLNM("ydb_dist"),,,,"symlink")	; as %YDBENV does
	; GDE is an M program in libyottadbutil.so; give the GDE process that library (the UTF-8 one in UTF-8 mode) as its
	; ydb_routines rather than inheriting this process's, which need not include it
	SET utilso=dist_$SELECT("UTF-8"=$ZCHSET:"/utf8",1:"")_"/libyottadbutil.so"
	SET gdedefaults=$SELECT($DATA(gdedefaults):$ZPARSE(gdedefaults),1:dist_"/gdedefaults")	; absolute path, for the message
	IF '$ZLENGTH($ZSEARCH(gdedefaults,-1)) SET errtext=gdedefaults_" does not exist." QUIT 1
	; Pattern of a GDE or MUPIP error line on stderr (%GDE-E-..., %YDB-E-..., %YDB-F-..., with "YDB" replaced by the
	; ydb_msgprefix prefix if that is set, as %YDBENV does)
	SET prefix=$ZTRNLNM("ydb_msgprefix") SET:'$ZLENGTH(prefix) prefix="YDB"
	SET errpat="1""%""1(1""GDE"",1"""_prefix_""")1""-""1(1""E"",1""F"")1""-"".E"
	; The same with warnings too: newer versions of YottaDB report a failed MUPIP CREATE as %YDB-W-DBOPNERR and %YDB-W-DBNOCRE
	SET msgpat="1""%""1(1""GDE"",1"""_prefix_""")1""-""1(1""E"",1""F"",1""W"")1""-"".E"
	SET io=$IO
	DO delete(tmpgld)	; left by an earlier process with this pid that died while creating: nobody else uses that name
	; ------------------------------------------------------------------------------------------------
	; Create the global directory, under its private name
	; ------------------------------------------------------------------------------------------------
	OPEN gdedefaults:readonly
	; GDE and MUPIP are told the global directory explicitly rather than through whatever ydb_gbldir the environment has
	OPEN "gde":(shell="/bin/sh":command="ydb_gbldir="_$$q(tmpgld)_" ydb_routines="_$$q(utilso)_" "_$$q(dist_"/yottadb")_" -run GDE":stderr="gdeerr")::"pipe"
	SET section=""
	FOR  USE gdedefaults READ line QUIT:$ZEOF  DO
	. ; "! NAME begin" and "! NAME end" lines bracket the GDE commands of each region
	. IF line?1"! "1.E1" begin" SET section=$ZPIECE($ZEXTRACT(line,3,$ZLENGTH(line))," begin",1) QUIT
	. IF line?1"! "1.E1" end" SET section="" QUIT
	. QUIT:"!"=$ZEXTRACT(line)
	. ; Outside the sections keep only the "template" lines; of the sections keep DEFAULT, YDBOCTO and YDBAIM
	. IF ""=section SET keep=(line?1"template ".E)
	. ELSE  SET keep=("DEFAULT"=section)!("YDBOCTO"=section)!("YDBAIM"=section)
	. QUIT:'keep
	. ; No journaling: drop the -journal=(...) qualifier. This and the edits below are made before the current directory is
	. ; put in, so that a directory name containing ")" or "yottadb.dat" is left alone.
	. IF line[" -journal=(" SET line=$ZPIECE(line," -journal=(",1)_$ZPIECE($ZPIECE(line," -journal=(",2),")",2,$ZLENGTH(line))
	. ; The DEFAULT file is named default.dat (octo.dat would be easily confused with %ydbocto.dat, which holds Octo's own
	. ; globals), and every file name is quoted, so that a directory name containing a space is one GDE argument
	. SET line=$$replace(line,"yottadb.dat","default.dat")
	. SET line=$$quotefile(line)
	. ; The database files go to the current directory, by absolute path ($ZDIRECTORY ends with a "/")
	. SET line=$$replace(line,"$ydb_dir/$ydb_rel/g/",$ZDIRECTORY)
	. USE "gde" WRITE line,!
	USE "gde" WRITE "exit",! WRITE /EOF
	; GDE reports an error in a command (e.g. %GDE-E-KEYWRDBAD) on stdout, not stderr, and still creates the global
	; directory, so look for errors in both
	FOR  READ line QUIT:$ZEOF  SET:line?@errpat errtext=errtext_$SELECT($ZLENGTH(errtext):$CHAR(10),1:"")_line
	USE "gdeerr" FOR  READ line QUIT:$ZEOF  SET:line?@errpat errtext=errtext_$SELECT($ZLENGTH(errtext):$CHAR(10),1:"")_line
	USE io CLOSE "gde":(timeout=30),gdedefaults
	IF $ZLENGTH(errtext) DO cleanup QUIT 1
	IF '$ZLENGTH($ZSEARCH(tmpgld,-1)) SET errtext="GDE did not create "_tmpgld_"." DO cleanup QUIT 1
	; ------------------------------------------------------------------------------------------------
	; Create the database file of each region, none of which may exist already
	; ------------------------------------------------------------------------------------------------
	SET $ZGBLDIR=tmpgld
	SET region=$VIEW("GVFIRST")
	FOR  QUIT:'$ZLENGTH(region)  DO  SET region=$VIEW("GVNEXT",region)
	. SET dbfile=$$dbfile(region)
	. IF $ZLENGTH($ZSEARCH(dbfile,-1)) SET errtext=errtext_$SELECT($ZLENGTH(errtext):$CHAR(10),1:"")_"database file "_dbfile_" (region "_region_") already exists and is left alone."
	IF $ZLENGTH(errtext) DO cleanup QUIT 1
	OPEN "mupip":(shell="/bin/sh":command="/bin/sh":stderr="mupiperr")::"pipe"
	USE "mupip"
	SET region=$VIEW("GVFIRST")
	; A region with AutoDB set is created by YottaDB itself at its first use, as in %YDBENV
	FOR  QUIT:'$ZLENGTH(region)  DO  SET region=$VIEW("GVNEXT",region)
	. QUIT:$$^%PEEKBYNAME("gd_region.reservedDBFlags",region)#2
	. WRITE "ydb_gbldir=",$$q(tmpgld)," ",$$q(dist_"/mupip")," create -region=",region,!
	WRITE /EOF
	FOR  READ line QUIT:$ZEOF
	; A warning alone is not a failure (e.g. %YDB-W-LOWSPACECRE, with the file created), but it is part of the reason if one occurs
	SET mupipmsgs="",failed=0
	USE "mupiperr" FOR  READ line QUIT:$ZEOF  DO
	. SET:line?@msgpat mupipmsgs=mupipmsgs_$SELECT($ZLENGTH(mupipmsgs):$CHAR(10),1:"")_line
	. SET:line?@errpat failed=1
	USE io CLOSE "mupip":(timeout=30)
	; Judge MUPIP CREATE by the database files it leaves behind too, not only by its error output (as YDB#1266 does)
	SET region=$VIEW("GVFIRST")
	FOR  QUIT:'$ZLENGTH(region)  DO  SET region=$VIEW("GVNEXT",region)
	. QUIT:$$^%PEEKBYNAME("gd_region.reservedDBFlags",region)#2
	. SET dbfile=$$dbfile(region)
	. SET:'$ZLENGTH($ZSEARCH(dbfile,-1)) errtext=errtext_$SELECT($ZLENGTH(errtext):$CHAR(10),1:"")_"MUPIP CREATE did not create database file "_dbfile_" (region "_region_")."
	IF failed!$ZLENGTH(errtext) SET errtext=mupipmsgs_$SELECT($ZLENGTH(mupipmsgs)&$ZLENGTH(errtext):$CHAR(10),1:"")_errtext DO cleanup QUIT 1
	; ------------------------------------------------------------------------------------------------
	; Everything exists: publish the global directory. "ln" is atomic and fails if the name is taken.
	; ------------------------------------------------------------------------------------------------
	IF $$run("ln "_$$q(tmpgld)_" "_$$q(gldfile),.errtext) DO cleanup QUIT 1
	SET errtext=""
	SET $ZGBLDIR=gldfile
	DO cleanup
	QUIT 2

run(cmd,err)
	; Runs the shell command "cmd", returns its exit status, and sets "err" to what it wrote to stderr
	NEW io,line
	SET io=$IO,err=""
	CLOSE "shellcmd"	; still open if an error occurred while using it and this is the error trap running
	OPEN "shellcmd":(shell="/bin/sh":command=cmd:readonly:stderr="shellerr")::"pipe"
	USE "shellerr" FOR  READ line QUIT:$ZEOF  SET err=err_$SELECT($ZLENGTH(err):" ",1:"")_line
	USE io CLOSE "shellcmd":(timeout=30)
	QUIT $ZCLOSE

cleanup
	; Removes the private global directory of this process, using the local variable "tmpgld" of createIfMissing. Called both
	; directly and from the error trap; it can be repeated. It deletes nothing else: not the published global directory, and
	; never a database file. GDE and MUPIP are waited for first: an error while GDE's input is still open would otherwise
	; leave GDE to write the global directory when this process exits, after it was deleted, and MUPIP could still be
	; creating database files. Closing a device that is not open does nothing.
	QUIT:'$DATA(tmpgld)
	USE $PRINCIPAL
	CLOSE "gde":(timeout=30),"mupip":(timeout=30)
	DO delete(tmpgld)
	QUIT

dbfile(region)
	; Returns the database file of "region" in the current global directory
	QUIT $ZPIECE($$^%PEEKBYNAME("gd_segment.fname",region),$ZCHAR(0),1)

delete(file)
	; Deletes "file" if it exists
	QUIT:'$ZLENGTH($ZSEARCH(file,-1))
	OPEN file:readonly
	CLOSE file:delete
	QUIT

q(str)
	; Returns "str" quoted for /bin/sh: in single quotes, with each single quote in it written as '\''
	QUIT "'"_$$replace(str,"'","'\''")_"'"

quotefile(line)
	; Returns the GDE command "line" with the value of its -file_name qualifier, if any, in double quotes
	NEW head,value,tail
	QUIT:line'["-file_name=" line
	SET head=$ZPIECE(line,"-file_name=",1),value=$ZPIECE(line,"-file_name=",2,$ZLENGTH(line))
	QUIT:""""=$ZEXTRACT(value) line
	SET tail=$SELECT(value[" ":" "_$ZPIECE(value," ",2,$ZLENGTH(value)),1:""),value=$ZPIECE(value," ",1)
	QUIT head_"-file_name="""_value_""""_tail

replace(str,from,to)
	; Returns "str" with every occurrence of "from" replaced by "to"
	NEW result,i
	SET result=$ZPIECE(str,from,1)
	FOR i=2:1:$ZLENGTH(str,from) SET result=result_to_$ZPIECE(str,from,i)
	QUIT result
