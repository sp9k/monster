;*******************************************************************************
; UDGEDIT.ASM
; This file defines the implementation for the 8x8 UDG editor.
; In this implementation, part of the screen is temporarily configured as a
; bitmap.
;*******************************************************************************

.include "layout.inc"
.include "../../macros.inc"
.include "../../zeropage.inc"

;*******************************************************************************
SCREEN_ADDR   = $1800
CHARROM_ADDR  = $8800	; ROM lowercase character set (normal + reversed)
CHARSET_ROM   = $02	; $9005 character base nibble for CHARROM_ADDR
CHARSET_RAM   = $0c	; $9005 character base nibble for UDG_CHARSET
BLOCK_ADDR    = SCREEN_ADDR+UDG_ROW*PHYS_COLS+CONTENT_COL+UDG_COL

.assert UDG_CHARSET = $1000, error, "CHARSET_RAM must select UDG_CHARSET"
.assert UDG_BITMAP+UDG_CELLS*8 <= SCREEN_ADDR, error, "charset overlaps screen"

.segment "UDGEDIT"

;*******************************************************************************
; CANVAS ON
; Prepares the UDG editor's canvas area for display
.export __udg_canvas_on
.proc __udg_canvas_on
@src=r0
@dst=r2
	; copy ROM character set to the RAM character set
	ldxy #CHARROM_ADDR
	stxy @src
	ldxy #UDG_CHARSET
	stxy @dst
	ldx #$08		; 2K
	ldy #$00
@copy:	lda (@src),y
	sta (@dst),y
	iny
	bne @copy
	inc @src+1
	inc @dst+1
	dex
	bne @copy

	; clear the canvas block's character data
	lda #$00
	ldx #UDG_CELLS*4
@clr:	dex
	sta UDG_BITMAP,x
	sta UDG_BITMAP+UDG_CELLS*4,x
	bne @clr

	; select the RAM character set
	lda $9005
	and #$f0
	ora #CHARSET_RAM
	sta $9005

	; give each cell in the block its character (column-major)
	lda #UDG_FIRST_CHAR
	ldx #UDG_CELLS_H
	ldy #$01
	jmp setcells
.endproc

;*******************************************************************************
; CANVAS OFF
; Restores the display after the UDG editor exits
.export __udg_canvas_off
.proc __udg_canvas_off
	; blank the canvas block
	lda #' '
	ldx #$00
	ldy #$00
	jsr setcells

	; select the ROM character set
	lda $9005
	and #$f0
	ora #CHARSET_ROM
	sta $9005
	rts
.endproc

;*******************************************************************************
; SET CELLS
; Fills the canvas block's screen cells with characters
; IN:
;  - .A: character for the top-left cell
;  - .X: amount to add to the character for each column
;  - .Y: amount to add to the character for each row
.proc setcells
@dst=r0
@code=r2
@colinc=r3
@rowinc=r4
@row=r5
	sta @code
	stx @colinc
	sty @rowinc
	ldxy #BLOCK_ADDR
	stxy @dst

	lda #UDG_CELLS_H
	sta @row

@l0:	ldy #$00
	lda @code
@l1:	sta (@dst),y
	clc
	adc @colinc
	iny
	cpy #UDG_CELLS_W
	bne @l1

	; move to next row
	lda @code
	clc
	adc @rowinc
	sta @code
	lda @dst
	clc
	adc #PHYS_COLS
	sta @dst
	bcc :+
	inc @dst+1
:	dec @row
	bne @l0
	rts
.endproc
