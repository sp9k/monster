.include "../macros.inc"
.include "../undo-storage.inc"

.segment "UNDO_VARS"
bitmap_page: .res $100

.DATA
cached_page: .byte $ff

; both journal ROMs use the block transfer in always-visible RAM
.CODE

;*******************************************************************************
; READ BLOCK
; Reads journal bytes into the transaction buffer
; IN:
;  - .A: byte count
;  - .X: destination index relative to the header
;  - io: journal offset
; OUT:
;  - __undo_header,x: requested bytes
;  - io:              next journal offset
.export __undo_read_block
.proc __undo_read_block
	ldy #$91
	bne transfer
.endproc

;*******************************************************************************
; WRITE BLOCK
; Writes transaction bytes into the journal
; IN:
;  - .A: byte count
;  - .X: source index relative to the header
;  - io: journal offset
; OUT:
;  - io: next journal offset
.export __undo_write_block
.proc __undo_write_block
	ldy #$90
	; fall through to transfer
.endproc

;*******************************************************************************
; TRANSFER
; Copies a journal fragment, splitting DMA at the end of the ring
; IN:
;  - .A: byte count
;  - .X: buffer index
;  - .Y: REU command
;  - io: journal offset
; OUT:
;  - io: next journal offset
.proc transfer
	php
	sei
	pha
	sta $df07
	txa
	clc
	adc #<__undo_header
	sta $df02
	lda #>__undo_header
	adc #$00
	sta $df03

	lda io
	sta $df04
	lda io+1
	sta $df05
	lda io+2
	clc
	adc #^REU_UNDO_ADDR
	sta $df06
	lda #$00
	sta $df08
	sta $df0a

	lda $df07
	clc
	adc io
	sta io
	bcc @copy
	inc io+1
	bne @copy
	inc io+2
	lda io+2
	cmp #^UNDO_CAPACITY
	bcc @copy
	lda #$00
	sta io+2
	lda io
	beq @copy

	; finish the first fragment and continue at offset zero
	lda $df07
	sec
	sbc io
	sta $df07
	sty $df01
	lda #$00
	sta $df04
	sta $df05
	sta $df08
	lda #^REU_UNDO_ADDR
	sta $df06
	lda io
	sta $df07
@copy:	sty $df01
	pla
	plp
	rts
.endproc

.segment "ERRLOG_CODE"

;*******************************************************************************
; STORE KEY
; Appends the staged typing byte at the pending offset
; IN:
;  - __undo_write_pos: journal offset
;  - __undo_header:    current transaction
;  - __undo_fast_char: accepted source byte
.export __undo_store_key
.proc __undo_store_key
	txa
	pha
	ldxy __undo_write_pos
	stxy io
	lda __undo_write_pos+2
	sta io+2

	lda #INSERT
	sta __undo_header+HEADER
	ldx #$02
@copy:	lda __undo_header+H_AFTER,x
	sta __undo_header+HEADER+1,x
	dex
	bpl @copy
	lda __undo_fast_char
	sta __undo_header+HEADER+4
	ldx #HEADER
	lda #CHANGE
	jsr __undo_write_block

	pla
	tax
	rts
.endproc

.segment "UNDO_CODE"

;*******************************************************************************
; BITMAP ADDRESS
; Maps a page of changed-line flags and clears it on first use per replay
; IN:
;  - r0-r1: bitmap byte offset
; OUT:
;  - r8-r9: byte address in the resident page
;  - .Y:    zero
.export __undo_bitmap_address
.proc __undo_bitmap_address
@offset=r0
@ptr=r8
	ldx @offset+1
	cpx cached_page
	beq @check

	; save the previous page before reusing its buffer
	lda cached_page
	bmi @select
	ldy #$90
	jsr bitmap_dma
@select:
	stx cached_page
	lda __undo_line_pages,x
	beq @clear
	txa
	ldy #$91
	jsr bitmap_dma
	jmp @address

@check:	lda __undo_line_pages,x
	bne @address
@clear:	inc __undo_line_pages,x
	ldy #$00
	tya
@zero:	sta bitmap_page,y
	iny
	bne @zero

@address:
	lda @offset
	clc
	adc #<bitmap_page
	sta @ptr
	lda #>bitmap_page
	adc #$00
	sta @ptr+1
	ldy #$00
	rts
.endproc

;*******************************************************************************
; BITMAP DMA
; Transfers one page between the line bitmap and its resident buffer
; IN:
;  - .A: bitmap page index
;  - .Y: REU command
.proc bitmap_dma
	php
	sei
	clc
	adc #>REU_UNDO_BITMAP
	sta $df05
	lda #^REU_UNDO_BITMAP
	sta $df06
	lda #<bitmap_page
	sta $df02
	lda #>bitmap_page
	sta $df03
	lda #$00
	sta $df0a
	sta $df04
	sta $df07
	lda #$01
	sta $df08
	sty $df01
	plp
	rts
.endproc
