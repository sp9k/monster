.include "border.inc"
.include "layout.inc"
.include "macros.inc"
.include "text.inc"

; full-width modal rows are composed in shared RAM before drawing
.ifdef ultimem
.segment "SHAREBSS2"
.else
.BSS
.endif
.export __draw_rowbuf
__draw_rowbuf: .res SCREEN_WIDTH

.CODE
;*******************************************************************************
; BORDER
; Draws a full-width horizontal border using the current text window.
; IN:
;  - .A: screen row
;  - .X: left corner glyph
;  - .Y: right corner glyph
.export __draw_border
.proc __draw_border
	stx __draw_rowbuf
	sty __draw_rowbuf+SCREEN_WIDTH-1
	pha
	lda #BORDER_HBAR
	ldx #SCREEN_WIDTH-2
:	sta __draw_rowbuf,x
	dex
	bne :-
	pla
	ldxy #__draw_rowbuf
	jmp text::puts
.endproc
