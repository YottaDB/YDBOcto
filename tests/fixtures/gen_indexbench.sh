#!/bin/bash
#################################################################
#								#
# Copyright (c) 2026 YottaDB LLC and/or its subsidiaries.	#
# All rights reserved.						#
#								#
#	This source code contains the intellectual property	#
#	of its copyright holder(s), and is made available	#
#	under a license.  If you do not know the terms of	#
#	the license, please stop and do not read further.	#
#								#
#################################################################

# Generates indexbench.zwr: N rows of ^indexbench(id)="firstName|lastName".
# Creates unique firstName|lastName combinations but with single-name repetitions:
# WHERE firstName=<val> matches N/FMOD rows, WHERE lastName=<val> matches N/LMOD rows, and
# WHERE firstName=<val> AND lastName=<val2> matches N/LCM(FMOD,LMOD) rows -- far fewer than either
# column alone, so a query indexing both narrows further than a full scan or a single-column index.
#
# Usage: gen_indexbench.sh > indexbench.zwr
#
# The values baked into tests/index_access_count.bats.in (firstName='Name00', lastName='Surname00')
# assume the defaults below; change both together if N/FMOD/LMOD change.
N=2000
FMOD=40
LMOD=43

echo "YottaDB MUPIP EXTRACT"
echo "21-SEP-2018  14:55:45 ZWR"
for ((id = 0; id < N; id++)); do
	fn=$(printf "Name%02d" $((id % FMOD)))
	ln=$(printf "Surname%02d" $((id % LMOD)))
	echo "^indexbench($id)=\"$fn|$ln\""
done
