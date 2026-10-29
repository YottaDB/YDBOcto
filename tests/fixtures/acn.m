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

; Accession number helper for the ACNPAD() function in gsimple.sql.
; An accession number is stored unpadded, but users search for the padded form.
acn	;
	quit

PAD(a)	; "BE000001B" -> "BE000001000B"
	quit:$zyissqlnull(a) $zysqlnull
	quit $extract(a,1,$length(a)-1)_"000"_$extract(a,$length(a))
