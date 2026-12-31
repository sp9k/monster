;*******************************************************************************
; UDGCANVAS.ASM
; VIC-20 canvas support for the UDG editor (see udgedit.asm).
; The canvas cells are switched to multicolor and the aux color is set while
; the editor is active. The screen mode provides __udg_mode_on/__udg_mode_off
; to set up the display of the canvas area itself.
;*******************************************************************************

.include "../layout.inc"
.include "../macros.inc"
.include "../zeropage.inc"

.import __udg_mode_on
.import __udg_mode_off

.segment "UDGEDIT"

;*******************************************************************************
; CANVAS ON
; Prepares the UDG editor's canvas area for display
.export __udg_canvas_on
.proc __udg_canvas_on
	jsr __udg_mode_on

	; set aux color to light blue (preserve volume)
	lda $900e
	and #$0f
	ora #$e0
	sta $900e

	jmp toggle_mc
.endproc

;*******************************************************************************
; CANVAS OFF
; Restores the display after the UDG editor exits
.export __udg_canvas_off
.proc __udg_canvas_off
	jsr toggle_mc
	jmp __udg_mode_off
.endproc

;*******************************************************************************
; CANVAS UPDATE
; Shows the canvas bitmap's contents (the bitmap is displayed directly)
.export __udg_canvas_update
.proc __udg_canvas_update
	rts
.endproc

;*******************************************************************************
; TOGGLE MC
; Toggles multicolor mode for all cells used by the UDG editor
.proc toggle_mc
@color=r0
	; toggle multicolor for all cells (including border cells)
	ldxy #UDG_MC_ADDR
	stxy @color

	ldx #UDG_MC_ROWS
@l0:	ldy #UDG_MC_COLS-1
@l1:	lda (@color),y
	eor #$08
	sta (@color),y
	dey
	bpl @l1
	lda @color
	clc
	adc #UDG_MC_STRIDE
	sta @color
	bcc :+
	inc @color+1
:	dex
	bne @l0
	rts
.endproc
