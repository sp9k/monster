;*******************************************************************************
; UDGEDIT.ASM
; C64 canvas support for the UDG editor (see udgedit.asm).
; The editor draws into a column-major shadow bitmap, which is copied into a
; 2x2 block of multicolor sprites that display the canvas over a blanked part
; of the text screen.
;*******************************************************************************

.include "markers.inc"
.include "prefs.inc"
.include "../layout.inc"
.include "../macros.inc"
.include "../ram.inc"
.include "../zeropage.inc"

;*******************************************************************************
SCREEN_ADDR = $0400
SPRITE_PTRS = SCREEN_ADDR+$3f8	; sprite data pointers

SHADOW_COLS = 6			; 8-pixel wide columns in the shadow bitmap
SHADOW_ROWS = UDG_COL_STRIDE	; pixel rows in each shadow bitmap column
SPRITE_ROWS = 21		; pixel rows in a sprite
SPRITE_COLS = 3			; 8-pixel wide columns in a sprite
SPRITE_X    = 24+UDG_COL*8	; X position of the left sprites
SPRITE_Y    = 50+UDG_ROW*8	; Y position of the top sprites

BLANK_ROWS  = (SHADOW_ROWS+7)/8	; text rows covered by the sprites
BLANK_ADDR  = SCREEN_ADDR+UDG_ROW*SCREEN_WIDTH+UDG_COL

; sprite data blocks (64 bytes each)
SPRITE_TL = $02c0		; top-left
SPRITE_TR = $0340		; top-right
SPRITE_BL = $0380		; bottom-left
SPRITE_BR = $03c0		; bottom-right

; sprite data that overlays the FP workspace in the cassette buffer
SAVE_ADDR = SPRITE_TR
SAVE_LEN  = $0400-SAVE_ADDR

MC0_COLOR = $0a			; light red: color of %01 pixels
MC1_COLOR = $0e			; light blue: color of %11 pixels

.assert SHADOW_COLS = 2*SPRITE_COLS, error, "canvas must be 2 sprites wide"
.assert SHADOW_ROWS <= 2*SPRITE_ROWS, error, "canvas must be 2 sprites tall"
.assert SPRITE_X+SPRITE_COLS*8 < $100, error, "canvas sprites need X MSB"

.segment "UDGEDIT_BSS"
;*******************************************************************************
; shadow bitmap the UDG editor draws into
.export __udg_shadow
__udg_shadow: .res SHADOW_COLS*SHADOW_ROWS

; contents of the memory under the sprite data while the editor is active
saved: .res SAVE_LEN

.segment "UDGEDIT"

;*******************************************************************************
; CANVAS ON
; Prepares the UDG editor's canvas area for display
.export __udg_canvas_on
.proc __udg_canvas_on
@dst=r0
	lda #$01
	sta markers::suspend+MARKERS_UDG

	; save the workspace under the sprite data and clear the sprites
	ldx #SAVE_LEN
:	lda SAVE_ADDR-1,x
	sta saved-1,x
	lda #$00
	sta SAVE_ADDR-1,x
	dex
	bne :-
	ldx #$3f
:	sta SPRITE_TL,x
	dex
	bpl :-

	; blank the text cells behind the sprites
	ldxy #BLANK_ADDR
	stxy @dst
	ldx #BLANK_ROWS
@l0:	lda #' '
	ldy #SHADOW_COLS-1
:	sta (@dst),y
	dey
	bpl :-
	lda @dst
	clc
	adc #SCREEN_WIDTH
	sta @dst
	bcc :+
	inc @dst+1
:	dex
	bne @l0

	; point each sprite at its data
	ldx #$03
:	lda blocks,x
	sta SPRITE_PTRS,x
	dex
	bpl :-

	IO_BEGIN

	; arrange the sprites in a 2x2 block
	ldx #$07
:	lda positions,x
	sta $d000,x
	dex
	bpl :-

	; unexpanded multicolor sprites, in front of the text
	lda #$00
	sta $d010
	sta $d017
	sta $d01b
	sta $d01d
	lda #$0f
	sta $d01c

	; set the sprite colors
	lda #MC0_COLOR
	sta $d025
	lda #MC1_COLOR
	sta $d026
	lda prefs::text_color
	ldx #$03
:	sta $d027,x
	dex
	bpl :-

	lda #$0f
	sta $d015

	IO_DONE
	rts
.endproc

;*******************************************************************************
; CANVAS OFF
; Restores the display after the UDG editor exits
.export __udg_canvas_off
.proc __udg_canvas_off
	IO_BEGIN
	lda #$00
	sta $d015
	IO_DONE

	lda #$00
	sta markers::suspend+MARKERS_UDG

	; restore the workspace under the sprite data
	ldx #SAVE_LEN
:	lda saved-1,x
	sta SAVE_ADDR-1,x
	dex
	bne :-
	rts
.endproc

;*******************************************************************************
; CANVAS UPDATE
; Copies the shadow bitmap into the canvas sprites
.export __udg_canvas_update
.proc __udg_canvas_update
@src=r0
@dst=r2
@row=r4
@off=r5
@col=r6
	ldxy #UDG_BITMAP
	stxy @src
	ldx #$00

	; get the top sprite address for this column
@l0:	stx @col
	lda toplo,x
	sta @dst
	lda tophi,x
	sta @dst+1
	lda #$00
	sta @row
	sta @off

	; copy a row of the column into the sprite (sprite rows are 3 bytes)
@l1:	ldy @row
	lda (@src),y
	ldy @off
	sta (@dst),y
	tya
	clc
	adc #SPRITE_COLS
	sta @off
	inc @row
	lda @row
	cmp #SHADOW_ROWS
	beq @next
	cmp #SPRITE_ROWS
	bne @l1

	; continue the column in the bottom sprite
	ldx @col
	lda botlo,x
	sta @dst
	lda bothi,x
	sta @dst+1
	lda #$00
	sta @off
	beq @l1			; branch always

	; move to the next shadow column
@next:	lda @src
	clc
	adc #SHADOW_ROWS
	sta @src
	bcc :+
	inc @src+1
:	ldx @col
	inx
	cpx #SHADOW_COLS
	bne @l0
	rts
.endproc

;*******************************************************************************
; sprite data block numbers (top-left, top-right, bottom-left, bottom-right)
blocks:	.byte SPRITE_TL/64, SPRITE_TR/64, SPRITE_BL/64, SPRITE_BR/64

; X/Y positions of each sprite
positions:
	.byte SPRITE_X, SPRITE_Y
	.byte SPRITE_X+SPRITE_COLS*8, SPRITE_Y
	.byte SPRITE_X, SPRITE_Y+SPRITE_ROWS
	.byte SPRITE_X+SPRITE_COLS*8, SPRITE_Y+SPRITE_ROWS

; sprite address of each shadow column's top and bottom rows
toplo:	.byte <SPRITE_TL, <(SPRITE_TL+1), <(SPRITE_TL+2)
	.byte <SPRITE_TR, <(SPRITE_TR+1), <(SPRITE_TR+2)
tophi:	.byte >SPRITE_TL, >(SPRITE_TL+1), >(SPRITE_TL+2)
	.byte >SPRITE_TR, >(SPRITE_TR+1), >(SPRITE_TR+2)
botlo:	.byte <SPRITE_BL, <(SPRITE_BL+1), <(SPRITE_BL+2)
	.byte <SPRITE_BR, <(SPRITE_BR+1), <(SPRITE_BR+2)
bothi:	.byte >SPRITE_BL, >(SPRITE_BL+1), >(SPRITE_BL+2)
	.byte >SPRITE_BR, >(SPRITE_BR+1), >(SPRITE_BR+2)
