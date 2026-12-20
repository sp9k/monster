;*******************************************************************************
; KERNAL.ASM
; This file contains procedures for calling the KERNAL functions in Commodore
; BASIC.
;*******************************************************************************

.include "../inline.inc"
.include "../zeropage.inc"

.import __ram_mem01

;*******************************************************************************
; OSCALL
; Makes the KERNAL ($e000-$ffff) available and calls the procedure
.proc oscall
@a=zp::banktmp+1
@x=zp::banktmp+2
	stx @x
	sta @a

	; make KERNAL visible
	lda __ram_mem01
	ora #$02
	sta $01
	jsr inline::setup

	jsr inline::getarg_w	; get procedure address
	stx zp::bankjmpvec
	sta zp::bankjmpvec+1
	jsr inline::setup_done

	lda @a			; restore .A
	ldx @x			; restore .X
	jsr zp::bankjmpaddr	; call the target routine
	php
	sta @a			; save .A
	stx @x			; save .X

	lda __ram_mem01		; restore the current context's memory config
	sta $01

	lda @a			; restore .A
	ldx @x			; restore .X
	plp			; restore status
	rts
.endproc

;*******************************************************************************
.macro KERNAL_JUMP proc
	jsr oscall
	.word proc
	rts
.endmacro

;*******************************************************************************
; CHRIN
.export __kernal_chrin
.proc __kernal_chrin
	KERNAL_JUMP $ffcf
.endproc

;*******************************************************************************
; CHROUT
.export __kernal_chrout
.proc __kernal_chrout
	KERNAL_JUMP $ffd2
.endproc

;*******************************************************************************
; CIOUT
.export __kernal_ciout
.proc __kernal_ciout
	KERNAL_JUMP $eddd
.endproc


;*******************************************************************************
; READST
.export __kernal_readst
.proc __kernal_readst
	KERNAL_JUMP $ffb7
.endproc

;*******************************************************************************
; SETNAM
.export __kernal_setnam
.proc __kernal_setnam
	KERNAL_JUMP $ffbd
.endproc

;*******************************************************************************
; SETLFS
.export __kernal_setlfs
.proc __kernal_setlfs
	KERNAL_JUMP $ffba
.endproc

;*******************************************************************************
; LOAD
.export __kernal_load
.proc __kernal_load
	KERNAL_JUMP $ffd5
.endproc

;*******************************************************************************
; CHKIN
.export __kernal_chkin
.proc __kernal_chkin
	KERNAL_JUMP $ffc6
.endproc

;*******************************************************************************
; CHKOUT
.export __kernal_chkout
.proc __kernal_chkout
	KERNAL_JUMP $ffc9
.endproc

;*******************************************************************************
; OPEN
.export __kernal_open
.proc __kernal_open
	KERNAL_JUMP $ffc0
.endproc

;*******************************************************************************
; CLOSE
.export __kernal_close
.proc __kernal_close
	KERNAL_JUMP $ffc3
.endproc

;*******************************************************************************
; CLALL
.export __kernal_clall
.proc __kernal_clall
	KERNAL_JUMP $ffe7
.endproc

;*******************************************************************************
; CLRCHN
.export __kernal_clrchn
.proc __kernal_clrchn
	KERNAL_JUMP $ffcc
.endproc

; serial command-channel calls are used only by code in the FILEDIR bank
.segment "FILEDIR"

;*******************************************************************************
; TALK
; Calls the KERNAL serial bus TALK entry point
; IN:
;   - .A: device number
.export __kernal_talk
.proc __kernal_talk
	KERNAL_JUMP $ffb4
.endproc

;*******************************************************************************
; TKSA
; Calls the KERNAL serial bus TKSA entry point
; IN:
;   - .A: secondary address
.export __kernal_tksa
.proc __kernal_tksa
	KERNAL_JUMP $ff96
.endproc

;*******************************************************************************
; ACPTR
; Calls the KERNAL serial bus ACPTR entry point
; OUT:
;   - .A: received byte
.export __kernal_acptr
.proc __kernal_acptr
	KERNAL_JUMP $ffa5
.endproc

;*******************************************************************************
; UNTLK
; Calls the KERNAL serial bus UNTLK entry point
.export __kernal_untlk
.proc __kernal_untlk
	KERNAL_JUMP $ffab
.endproc

;*******************************************************************************
; LISTEN
; Calls the KERNAL serial bus LISTEN entry point
; IN:
;   - .A: device number
.export __kernal_listen
.proc __kernal_listen
	KERNAL_JUMP $ffb1
.endproc

;*******************************************************************************
; SECOND
; Calls the KERNAL serial bus SECOND entry point
; IN:
;   - .A: secondary address
.export __kernal_second
.proc __kernal_second
	KERNAL_JUMP $ff93
.endproc

;*******************************************************************************
; UNLSN
; Calls the KERNAL serial bus UNLSN entry point
.export __kernal_unlsn
.proc __kernal_unlsn
	KERNAL_JUMP $ffae
.endproc
