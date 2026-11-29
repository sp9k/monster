; shared journal layout and platform storage entry points
.ifndef UNDO_STORAGE_INC
UNDO_STORAGE_INC = 1
.include "ram.inc"

.if UNDO_CAPACITY > $10000
OFFSET_BYTES = 3
; leave room for both annotation snapshots in the 16-bit record size
RECORD_LIMIT = $fc00
.global __undo_io
io = __undo_io
.else
OFFSET_BYTES = 2
RECORD_LIMIT = UNDO_CAPACITY
io = r8
.endif
OFFSET_MASK = (UNDO_CAPACITY-1) >> (8*(OFFSET_BYTES-1))
.assert (UNDO_CAPACITY & (UNDO_CAPACITY-1)) = 0, error, "journal capacity"
HEADER   = 22
CHANGE   = 5
H_AFTER  = 7
INSERT   = $00

.global __undo_header, __undo_write_pos, __undo_line_pages, __undo_fast_char
.global __undo_read_block, __undo_write_block
.global __undo_store_key, __undo_bitmap_address

;*******************************************************************************
; RING COPY
; Copies a journal offset between cursors
.macro RING_COPY dst, src
	ldxy src
	stxy dst
.if ::OFFSET_BYTES = 3
	lda src+2
	sta dst+2
.endif
.endmacro

;*******************************************************************************
; RING STEP
; Adds or subtracts a record displacement and wraps the result in the journal
.macro RING_STEP dst, src, delta, instruction
	lda src
	instruction delta
	sta dst
	lda src+1
.if .match(.left(1, {delta}), #)
	instruction #$00
.else
	instruction delta+1
.endif
.if ::OFFSET_BYTES = 3
	sta dst+1
	lda src+2
	instruction #$00
.endif
	and #OFFSET_MASK
	sta dst+OFFSET_BYTES-1
.endmacro

.macro RING_ADD dst, src, delta
	clc
	RING_STEP dst, src, delta, adc
.endmacro

.macro RING_SUB dst, src, delta
	sec
	RING_STEP dst, src, delta, sbc
.endmacro

;*******************************************************************************
; RING TEST
; Sets Z if the cursor or remaining count is zero
.macro RING_TEST ptr
	lda ptr
	ora ptr+1
.if ::OFFSET_BYTES = 3
	ora ptr+2
.endif
.endmacro

;*******************************************************************************
; RING CMP
; Sets Z if two journal cursors are equal
.macro RING_CMP lhs, rhs
.local @unequal
.if ::OFFSET_BYTES = 3
	lda lhs+2
	cmp rhs+2
	bne @unequal
.endif
	ldxy lhs
	cmpw rhs
@unequal:
.endmacro

;*******************************************************************************
; CHECK SPACE
; Sets carry if committed and pending bytes reach the reserved journal tail
; IN:
;  - .C:      clear
;  - reserve: minimum space to keep free after the pending record
.macro CHECK_SPACE reserve
	lda used
	adc size
	lda used+1
	adc size+1
.if ::OFFSET_BYTES = 3
	lda used+2
	adc #$00
	cmp #^(UNDO_CAPACITY-reserve)
.else
	cmp #>(UNDO_CAPACITY-reserve)
.endif
.endmacro


.endif
