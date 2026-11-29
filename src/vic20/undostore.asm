.include "../macros.inc"
.include "../undo-storage.inc"

header = __undo_header
line_pages = __undo_line_pages
write_pos = __undo_write_pos
fast_char = __undo_fast_char

.segment "UNDO_BITMAP"
line_bits: .res $2000

.segment "UNDO_CODE"
; block I/O saves and restores ra..rf around each transfer
io_count  = ra
io_config = rb
io_banklo = rc
io_bankhi = rd
io_zplo   = re
io_zphi   = rf

STACK_PAGE = $0100
IO_SCRATCH_SIZE   = io_zphi+1-io_count
IO_SAVED_X        = IO_SCRATCH_SIZE+1
IO_SAVED_A        = IO_SCRATCH_SIZE+2

;*******************************************************************************
; SAVE IO
; saves transfer state and maps the journal fragment for block I/O
; IN:
;  - .A: transfer byte count
;  - .X: transfer buffer index
;  - io: journal offset
; OUT:
;  - .X: preserved transfer buffer index
;  - .Y: zero
;  - io_count: transfer byte count
;  - zp::bankaddr0: mapped journal address
;  - stack: state consumed by io_done
.macro SAVE_IO
.local @save
	php
	pha
	txa
	pha
	ldx #$00
@save:	lda io_count,x
	pha
	inx
	cpx #IO_SCRATCH_SIZE
	bne @save
	tsx
	lda STACK_PAGE+IO_SAVED_A,x
	sta io_count
	jsr map
	tsx
	lda STACK_PAGE+IO_SAVED_X,x
	tax
.endmacro

;*******************************************************************************
; MAP
; Saves the BLK2 mapping and maps the journal bank containing io
; IN:
;  - io: journal offset
; OUT:
;  - zp::bankaddr0: mapped byte address
;  - .Y: zero
.proc map
	lda zp::bankaddr0
	sta io_zplo
	lda zp::bankaddr0+1
	sta io_zphi
	lda $9ff2
	sta io_config
	ora #$0c
	sta $9ff2
	lda $9ffa
	sta io_banklo
	lda $9ffb
	sta io_bankhi
	lda io+1
	lsr
	lsr
	lsr
	lsr
	lsr
	clc
	adc #UNDO_RAM_BANK
	sta $9ffa
	lda #$00
	sta $9ffb
	lda io
	sta zp::bankaddr0
	lda io+1
	and #$1f
	ora #$40
	sta zp::bankaddr0+1
	ldy #$00
	rts
.endproc

;*******************************************************************************
; UNMAP
; Restores the BLK2 mapping and byte pointer saved by map
.proc unmap
	lda io_banklo
	sta $9ffa
	lda io_bankhi
	sta $9ffb
	lda io_config
	sta $9ff2
	lda io_zplo
	sta zp::bankaddr0
	lda io_zphi
	sta zp::bankaddr0+1
	rts
.endproc

;*******************************************************************************
; READ BLOCK
; Copies journal bytes into header and journal_buffer
; IN:
;  - .A: byte count
;  - .X: destination index relative to header
;  - io: journal offset
; OUT:
;  - header/journal_buffer: bytes read at the destination index
;  - io: next offset
.export __undo_read_block
.proc __undo_read_block
	SAVE_IO
@loop:	lda (zp::bankaddr0),y
	sta header,x
	inx
	dec io_count
	beq io_done
	jsr next_byte
	jmp @loop
.endproc

;*******************************************************************************
; WRITE BLOCK
; Copies bytes from header and journal_buffer into the journal
; IN:
;  - .A: byte count
;  - .X: source index relative to header
;  - io: journal offset
; OUT:
;  - io: next offset
.export __undo_write_block
.proc __undo_write_block
	SAVE_IO
@loop:	lda header,x
	sta (zp::bankaddr0),y
	inx
	dec io_count
	beq io_done
	jsr next_byte
	jmp @loop
.endproc

;*******************************************************************************
; NEXT BYTE
; Advances the byte pointer, switching journal banks and wrapping at the end
; OUT:
;  - zp::bankaddr0: next mapped byte
.proc next_byte
	inc zp::bankaddr0
	bne @done
	inc zp::bankaddr0+1
	lda zp::bankaddr0+1
	cmp #$60
	bne @done
	lda #$40
	sta zp::bankaddr0+1
	inc $9ffa
	lda $9ffa
	cmp #UNDO_RAM_BANK+UNDO_RAM_BANKS
	bcc @done
	lda #UNDO_RAM_BANK
	sta $9ffa
@done:	rts
.endproc

;*******************************************************************************
; IO DONE
; Advances io by the byte count, then restores the mapping and saved state
; IN:
;  - stack: saved scratch and caller registers
; OUT:
;  - .AX: preserved
;  - io: next offset
.proc io_done
	tsx
	lda STACK_PAGE+IO_SAVED_A,x
	clc
	adc io
	sta io
	lda io+1
	adc #$00
	and #$7f
	sta io+1
	jsr unmap
	ldx #IO_SCRATCH_SIZE-1
@restore:
	pla
	sta io_count,x
	dex
	bpl @restore
	pla
	tax
	pla
	plp
	rts
.endproc

;*******************************************************************************
; BITMAP ADDRESS
; Returns a bitmap byte address and clears its 256-byte block on first use
; IN:
;  - r0-r1: bitmap byte offset
; OUT:
;  - r8-r9: byte address in the annotation RAM mapping
;  - .Y: zero
.export __undo_bitmap_address
.proc __undo_bitmap_address
@offset=r0
@ptr=r8
	ldx @offset+1
	lda line_pages,x
	bne @address
	inc line_pages,x
	lda #<line_bits
	sta @ptr
	txa
	clc
	adc #>line_bits
	sta @ptr+1
	ldy #$00
	lda #$00
@clear:	sta (@ptr),y
	iny
	bne @clear
@address:
	clc
	lda @offset
	adc #<line_bits
	sta @ptr
	lda @offset+1
	adc #>line_bits
	sta @ptr+1
	ldy #$00
	rts
.endproc


.segment "ERRLOG_CODE"

;*******************************************************************************
; STORE KEY
; Writes a five-byte insertion at the pending journal offset
; IN:
;  - write_pos: next journal offset
;  - header:    current transaction
;  - fast_char: accepted source byte
.export __undo_store_key
.proc __undo_store_key
	lda zp::bankaddr0
	pha
	lda zp::bankaddr0+1
	pha

	; map the journal bank into BLK2, then restore annotation RAM bank 62
	lda write_pos
	sta zp::bankaddr0
	lda write_pos+1
	and #$1f
	ora #$40
	sta zp::bankaddr0+1
	lda write_pos+1
	lsr
	lsr
	lsr
	lsr
	lsr
	clc
	adc #UNDO_RAM_BANK
	sta $9ffa
	ldy #$00
	lda #INSERT
	sta (zp::bankaddr0),y
	iny
	lda header+H_AFTER
	sta (zp::bankaddr0),y
	iny
	lda header+H_AFTER+1
	sta (zp::bankaddr0),y
	iny
	lda header+H_AFTER+2
	sta (zp::bankaddr0),y
	iny
	lda fast_char
	sta (zp::bankaddr0),y
	lda #ERRLOG_RAM_BANK+1
	sta $9ffa

	pla
	sta zp::bankaddr0+1
	pla
	sta zp::bankaddr0
	rts
.endproc
