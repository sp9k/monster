.include "edit.inc"
.include "layout.inc"
.include "memory.inc"
.include "macros.inc"
.include "ram.inc"
.include "screen.inc"
.include "target.inc"
.include "text.inc"

.import __screen_char_addr

; keep the literal visible while the native row renderer is selected
.if .defined(vic20) .and .defined(soft4x8)
.segment "FASTTEXT"
BITMAP = 1
.import __screen_blanked
.elseif .defined(c64) .and .defined(CART)
.segment "EDITMAIN"
.else
.RODATA
.endif
message: .byte "working..."
WIDTH = *-message

.ifdef c64
.segment "BSS_NOINIT"
.else
.segment "DEBUGINFO_VARS"
.endif
.export __working_depth
__working_depth: .byte $00
saved_row:       .byte $00
resume_irq:      .byte $00
.ifdef BITMAP
.assert WIDTH .mod 2 = 0, error, "bitmap window must cover whole pairs"
AREA = WIDTH/2*8
.else
AREA = WIDTH
.endif
saved: .res AREA

BANKED_SEG "DEBUGINFO_CODE", FINAL_BANK_DEBUG

;*******************************************************************************
; SHOW
; Overlays the busy message on the current status row
; IN:
;   - edit::status_row: row to cover
; OUT:
;   - .X: original value
.export __working_show
.proc __working_show
	inc __working_depth
	lda __working_depth
	cmp #$01
	bne @done

	; save the part of the status row covered by the message
	txa
	pha
	lda edit::status_row
	sta saved_row
	jsr copy_area

	; protect renderer scratch shared with the interrupted operation
	ldx #$09
@save:	lda zp::text,x
	pha
	dex
	bpl @save
	lda text::puts_start
	pha
	lda text::puts_stop
	pha

	; draw the message within the saved columns
	lda #$00
	sta text::puts_start
	lda #WIDTH
	sta text::puts_stop
	ldxy #message
	lda saved_row
	CALLMAIN text::puts

	; restore the text window and renderer scratch
	pla
	sta text::puts_stop
	pla
	sta text::puts_start
	ldx #$00
@load:	pla
	sta zp::text,x
	inx
	cpx #$0a
	bcc @load
	jsr pause_display
	pla
	tax
@done:	rts
.endproc

;*******************************************************************************
; HIDE
; Restores the covered cells when the last busy operation finishes
.export __working_hide
.proc __working_hide
	dec __working_depth
	bne @done
	jsr copy_area
	lda resume_irq
	beq @done
.ifdef vic20
	jsr switch_display
	lda resume_irq		; re-enable other VIA sources after raster sync
	sta $912e
.else
	cli			; C64 blanking only sets the CPU interrupt mask
.endif
@done:	rts
.endproc

;*******************************************************************************
; PAUSE DISPLAY
; Pauses an active editor display for the outermost foreground operation
; OUT:
;   - resume_irq: nonzero if this operation owns the blank
.proc pause_display
	lda #$00
	sta resume_irq
	php
	pla
	and #$04		; leave a caller's interrupt mask in effect
	bne @done
.ifdef vic20
.ifdef BITMAP
	lda __screen_blanked
	bne @done
.else
	lda mem::coloron
	beq @done
.endif

	; save the active raster interrupt settings
	bit $912e		; VIA timer 1 drives the editor raster
	bvc @done
	lda $912e
	and #$df		; row IRQs restart from the next frame interrupt
	sta resume_irq
	lda $911e		; preserve enabled NMI sources, including RESTORE
	pha
	jsr switch_display
	pla
	sta $911e
.else
	inc resume_irq
	CALLMAIN scr::blank
.endif
@done:	rts
.endproc

.ifdef vic20
;*******************************************************************************
; SWITCH DISPLAY
; Switches the VIC raster and gutter between busy and editor display modes
; IN:
;   - __working_depth: nonzero to blank, zero to unblank
.proc switch_display
.ifdef BITMAP
	SIZE = $03		; bitmap column pointer and fill byte
.else
	SIZE = $06		; gutter pointers, row and glyph
.endif
@scratch = r0
	ldx #SIZE-1
@save:	lda @scratch,x
	pha
	dex
	bpl @save

	; switch the display for the current busy state
	lda __working_depth
	beq @resume
	CALLMAIN scr::blank
	jmp @restore
@resume:
	CALLMAIN scr::unblank

@restore:
	ldx #$00
@load:	pla
	sta @scratch,x
	inx
	cpx #SIZE
	bcc @load
	rts
.endproc
.endif

;*******************************************************************************
; COPY AREA
; Copies the covered status cells between the screen and private storage
; IN:
;   - saved_row: physical status row
;   - __working_depth: nonzero to save, zero to restore
.proc copy_area
@screen = zp::text
	lda @screen
	pha
	lda @screen+1
	pha
	lda saved_row
	CALLMAIN __screen_char_addr
	stxy @screen

	; copy the saved area to or from the status row
	ldx #$00
@column:
	ldy #$00
@byte:	lda __working_depth
	beq @restore
	lda (@screen),y
	sta saved,x
	jmp @next
@restore:
	lda saved,x
	sta (@screen),y
@next:	inx
	cpx #AREA
	beq @done
	iny
.ifdef BITMAP
	cpy #$08
	bcc @byte
	; skip to the next bitmap column at the same row
	clc
	lda @screen
	adc #SCREEN_HEIGHT*8
	sta @screen
	bcc @column
	inc @screen+1
	jmp @column
.else
	jmp @byte
.endif

@done:	pla
	sta @screen+1
	pla
	sta @screen
	rts
.endproc
