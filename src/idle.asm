;*******************************************************************************
; IDLE
; This file contains the routines for dispatching to the idle worker routines.
; Background work like symbol table maintenence is done while the user isn't
; typing. When the user starts typing again, this work is paused until they
; stop.
;*******************************************************************************

.include "ram.inc"
.include "key.inc"
.include "keycodes.inc"
.include "macros.inc"
.include "source.inc"

.import __label_idle_step, __discover_idle, __discover_pending
.import __discover_context, __discover_recheck, __errlog_recheck_duplicates

.DATA
.export __idle_scanning
__idle_scanning: .byte 0
.export __idle_quiet
__idle_quiet: .byte 0		; frames left before starting another repair
QUIET_FRAMES = 12

BANKED_SEG "LABELS", FINAL_BANK_SYMBOLS

;*******************************************************************************
; POLL
; Reads a key before and after one unit of background work.
; OUT:
;   - .A: editor key or zero
;   - .Z: set if no key was read
.export __idle_poll
.proc __idle_poll
	jsr read_key
	bne @key
	lda __idle_quiet
	bne @empty

	; move symbols queued by earlier edits before reading the source again
	jsr __label_idle_step
	bcs @input
	lda __discover_recheck
	beq @source
	CALL FINAL_BANK_ERRLOG, __errlog_recheck_duplicates
	jmp @input

	; look for a buffer that still needs to be scanned
@source:
	lda __discover_pending
	bne @repair
	ldx src::numbuffers
@scan:	dex
	bmi @empty
	lda __discover_context,x
	and #(RESCAN|CHECK_LINES)
	beq @scan
@repair:
	inc __idle_scanning
	CALL FINAL_BANK_MACROS, __discover_idle
	dec __idle_scanning

	; return a key that arrived during the scan
@input:	jsr read_key
	beq @done
@key:	ldx #$01
	stx __discover_pending
@done:	rts
@empty:	lda #$00
	rts
.endproc

;*******************************************************************************
; UI POLL
; Advances symbol locations while a modal window waits for input.
; OUT:
;   - .A: UI key or zero
;   - .Z: set if no key was read
.export __idle_ui_poll
.proc __idle_ui_poll
	jsr read_key
	bne @done
	lda __idle_quiet
	bne @empty
	jsr __label_idle_step
	bcs read_key
@empty:	lda #$00
@done:	rts
.endproc

;*******************************************************************************
; READ KEY
; Reads the oldest buffered key and honors a pending RESTORE.
; OUT:
;   - .A: key code or zero
;   - .Z: set if empty
.proc read_key
	CALLMAIN key::getch
	ldx key::restore_pending
	beq :+
	lda #K_RESTORE
	sta key::raw
:	cmp #$00
	beq @done
	ldx #QUIET_FRAMES
	stx __idle_quiet
@done:	rts
.endproc
