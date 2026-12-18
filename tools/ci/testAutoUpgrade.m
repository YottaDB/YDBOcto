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

; Collection of helper M functions that are used by the `test-auto-upgrade` pipeline job

testAutoUpgrade
	QUIT

batsTestsChooseRandom
	;
	; Reads all lines of stdin and randomly filter out certain lines containins "ADD_BATS_TEST(..)"
	; This reduces the runtime of the pipeline test as only a fraction of the bats tests get run.
	; The randomness ensures multiple pipeline job runs cover all tests eventually.
	;
	NEW i,line,nLines,include,batsTestName,mustIncludes,skipEverythingElse
	set skipEverythingElse=0
        FOR  READ line($increment(nLines)) QUIT:$zeof
	KILL line(nLines) if $increment(nLines,-1)
	; Make a list of tests that we never want to exclude
	; NB: hello_db is what exists now to configure Postgres.
	; The old file was called hello_psql, and could be used by the
	; autoupgrade pipeline, as that pipeline checks out an older commit, and
	; hello_db didn't exist yet.
	SET include("hello_db")=""
	SET include("hello_psql")=""
	;
	; mustInclude logic is here to look at a ;;text table at the end of this routine, which is contstructed in build.sh
	; It is only used when debuggging a failing auto-upgrade pipeline
	FOR i=1:1 set line=$text(mustInclude+i) quit:line=""  set include($p(line,";;",2))="",mustIncludes($p(line,";;",2))=""
	IF $DATA(mustIncludes) set skipEverythingElse=1
	;
	SET include("test_query_generator")=""
	; "query_generator" is the same test after the test_ prefix was dropped from bats file names.
	; Keep both names, since this routine may run against an older commit's bats-tests.cmake.
	SET include("query_generator")=""
	FOR i=1:1:nLines DO
	.	NEW skip
	.	SET skip=0
	.	; If the line is of the form "ADD_BATS_TEST(basic_parsing)", then decide whether to pick or skip it.
	.	; If the line is of the form "ADD_BATS_TEST(${TEST_NAME})" which is possible inside a macro like the
	.	;	ADD_BATS_TEST_DML macro, then pick it all the time as it is not a line corresponding to a test
	.	;	but a line needed by a macro definition.
	.	; Hence the use of the "?" operator and 1A below to distinguish "$" from a test name which starts with an alphabet.
	.	; The "$zwrite()" function usage is to add double quotes around the string literal as it is used inside the @
	.	; operator (indirection).
	.	; By similar reasoning, if the line is of the form "ADD_BATS_TEST_DML(insert_into)" then decide to pick/skip.
	.	FOR macro="ADD_BATS_TEST(","ADD_BATS_TEST_DML(" DO  QUIT:skip
	.	.	IF (line(i)?@(".E1"_$zwrite(macro)_"1A.E")) DO  QUIT:skip
	.	.	.	SET batsTestName=$PIECE($PIECE(line(i),macro,2),")",1)
	.	.	.	QUIT:$DATA(include(batsTestName))  ; check if test cannot be excluded
	.	.	.	; We are debugging a pipeline in the next line, so we don't want any other tests included
	.	.	.	IF skipEverythingElse SET skip=1
	.	.	.	; We pick only 10% of the bats tests. This is because we have seen that picking 25% resulted in
	.	.	.	; the `test-auto-upgrade` pipeline job sometime running for as high as 45 minutes which is more
	.	.	.	; than the main jobs (`make-ubuntu` etc.). Hence reduced it to 10% since with enough number of
	.	.	.	; pipeline runs, we will see good coverage eventually and keep each pipeline run reasonably short.
	.	.	.	ELSE  SET skip=$RANDOM(10) ; Include 10% of the tests, Skip 90% of the tests
	.	WRITE:'skip line(i),!
	QUIT

indexFormat
	; Prints the index format stored in the database, i.e. the FMT_INDEX_DEFINITION of the Octo that stored it, or an
	; empty line if there is none.
	; The `test-auto-upgrade` job prints it before and after it simulates a bump of FMT_INDEX_DEFINITION.
	WRITE $GET(^%ydboctoocto("indexfmt")),!
	QUIT
	;
indexState
	;
	; Prints one line for each cross reference of each index record, with its fields separated by a tab:
	;	1) index name, 2) INDEX or AUTOINDEX, 3) table name, 4) key of the cross reference,
	;	5) whether it is marked complete, 6) number of entries, 7) hash of the entries,
	;	8) hash of the other nodes of its AIM global, and 9) the build stamp of its AIM global
	; The `test-auto-upgrade` job prints this before and after it simulates a bump of FMT_INDEX_DEFINITION.
	; It expects every field but the last to be the same then, and the last to differ.
	;
	; See "src/aux/_ydboctoIndex.m" for the layout of an index record. The entries of a cross reference are the nodes
	; under its "location" in ^%ydbAIMOctoCache, e.g. under ^%ydbAIMDxyz(1). The other nodes of the AIM global are
	; what AIM records about the cross reference: the parameters that it was built with (e.g. ^%ydbAIMDxyz(10), the
	; statistics level), the text of its triggers, and its statistics if any (e.g. under ^%ydbAIMDxyz(-1)). If the
	; AIM global holds more than one cross reference, they also include the entries of the others. The build stamp
	; is node (0) of the AIM global. AIM sets it when a build ends, to the time and the process of that build.
	; Node (11) of the AIM global and the nodes under it, the comment that Octo passes to AIM, are left out of the
	; hash. AIM stores the comment in (11) for key columns and in (11,piece) for a piece of a node. It names one
	; column, e.g. "xref for table composite column id6". The key columns of a table share one AIM global, and its
	; comment is that of the column whose cross reference was built last. Tables with the same global share the
	; cross reference of a piece, and its comment is that of the table that built it first. So the comment depends
	; on the order of the builds, which differs between queries and an upgrade.
	;
	NEW name,type,table,num,key,location,complete,count,hash,metahash,root,global,depth,node,stamp,tab
	SET tab=$CHAR(9),name=""
	FOR  SET name=$ORDER(^%ydboctoschema(name))  QUIT:name=""  DO
	.	SET type=$GET(^%ydboctoschema(name))
	.	QUIT:(type'="INDEX")&(type'="AUTOINDEX")
	.	SET table=$GET(^%ydboctoschema(name,"table"))
	.	SET num="" FOR  SET num=$ORDER(^%ydboctoschema(name,"cachekeys",num))  QUIT:num=""  DO
	.	.	SET key=^%ydboctoschema(name,"cachekeys",num)
	.	.	SET complete=+$GET(^%ydbAIMOctoCache(table,key,"completed?"))
	.	.	SET location=$GET(^%ydbAIMOctoCache(table,key,"location"))
	.	.	SET count=0,hash="",metahash="",stamp=""
	.	.	IF location'="" DO
	.	.	.	; Walk the nodes under the location. $NAME() with a depth cuts a node down to its first subscripts.
	.	.	.	SET root=$NAME(@location),depth=$QLENGTH(root),node=root
	.	.	.	FOR  SET node=$QUERY(@node)  QUIT:node=""  QUIT:$NAME(@node,depth)'=root  DO
	.	.	.	.	SET count=count+1,hash=$ZYHASH(hash_node_"="_@node)
	.	.	.	; Walk the other nodes of the AIM global: all but the build stamp, the comment and the entries hashed above
	.	.	.	SET global=$NAME(@root,0),node=global
	.	.	.	FOR  SET node=$QUERY(@node)  QUIT:node=""  DO
	.	.	.	.	QUIT:node=$NAME(@global@(0))
	.	.	.	.	QUIT:$NAME(@node,1)=$NAME(@global@(11))
	.	.	.	.	QUIT:($QLENGTH(node)>depth)&($NAME(@node,depth)=root)
	.	.	.	.	SET metahash=$ZYHASH(metahash_node_"="_@node)
	.	.	.	SET stamp=$GET(@global@(0))
	.	.	WRITE name,tab,type,tab,table,tab,key,tab,complete,tab,count,tab,hash,tab,metahash,tab,stamp,!
	QUIT
	;
	; This tag is used to include tests for debugging purposes and is used by the build.sh script
mustInclude
