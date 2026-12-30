.include "cartbanks.inc"
.include "reu.inc"
.include "../config.inc"
.include "../inline.inc"
.include "../macros.inc"
.include "../zeropage.inc"

FINAL_BANK_MAIN = $00

.segment "DATA"

;*******************************************************************************
; BIT MASKS
; Mask of each bit 0-7, readable from resident and banked code
.export __ram_bit_masks
__ram_bit_masks: .byte $01, $02, $04, $08, $10, $20, $40, $80

;*******************************************************************************
; EXECUTION CONTEXT
; The $01 value for the current execution context.  Resident code runs with
; all RAM visible ($34); on the cartridge build the banked subsystems run with
; the cartridge ROM at $8000 and I/O visible ($37).  Routines that toggle $01
; (I/O windows, KERNAL wrappers) must restore this value, not a constant, so
; that they can be called from banked code.
.export __ram_mem01
__ram_mem01: .byte $34

; REU-bank call stack.  Lives outside the zeropage so that it can be deeper
; than the zp allocation allows: cart-build window flows nest up to ~6 frames
reubankstack: .res 16

.export cur_rombank
cur_rombank:  .byte $ff	; ROM bank of the current context ($ff = resident)
rombankstack: .res 16	; ROM bank stack (parallels reubankstack)

;*******************************************************************************
; CODEBANKS
; The cartridge ROM bank containing the code for each logical bank
; ($ff = the code is resident)
codebanks:
	.byte $ff		; $00 MAIN
	.byte $ff		; $01
	.byte CART_BANK_DEBUG	; $02 DEBUG
	.byte $ff, $ff, $ff, $ff; $03-$06 SOURCE0-3
	.byte $ff, $ff, $ff, $ff; $07-$0a SOURCE4-7
	.byte CART_BANK_MACROS	; $0b MACROS
	.byte $ff		; $0c UDGEDIT/HELP
	.byte CART_BANK_LINKER	; $0d LINKER
	.byte CART_BANK_CONSOLE	; $0e CONSOLE
	.byte CART_BANK_CTX	; $0f BUFF (copy buffer shares the CTX bank)
	.byte CART_BANK_LABELS	; $10 SYMBOLS
	.byte CART_BANK_LABELS	; $11 SYMBOL_NAMES
	.byte $ff		; $12 SYMVIEW
	.byte CART_BANK_CONSOLE	; $13 MONITOR
	.byte CART_BANK_CTX	; $14 CTX
	.byte $ff		; $15 LOG
	.byte CART_BANK_DBGUI	; $16 DBGUI
	.byte CART_BANK_FILEDIR	; $17 FILEDIR
	.byte CART_BANK_ASM	; $18 ASM
	.byte CART_BANK_VSCREEN	; $19 VSCREEN
	.byte CART_BANK_EXPR	; $1a EXPR/FP
	.byte CART_BANK_LABELS	; $1b paged symbol metadata
	.byte CART_BANK_SID	; $1c SID loader/player
	.byte CART_BANK_ERRLOG	; $1d annotations and jump history
	.byte CART_BANK_UNDO	; $1e undo journal

;*******************************************************************************
.BSS
copy_limit: .byte 0
; COPY SRC/DST
; These 24-bit addresses are used by __ram_copy
.export __ram_src
__ram_src = reu::move_src
.export __ram_dst
__ram_dst = reu::move_dst

;*******************************************************************************
.CODE

;*******************************************************************************
; INIT
; Initializes the execution context state
.export __ram_init
.proc __ram_init
	lda #$34
	sta __ram_mem01
	sta $01
	lda #$ff
	sta cur_rombank
	rts
.endproc

;*******************************************************************************
; SET CTX
; Activates the execution context for the given cartridge ROM bank:
; maps the bank at $8000 ($01=$37) or, for resident code ($ff), banks the
; window out ($01=$34)
; IN:
;  - .A: the cartridge ROM bank to activate ($ff = resident)
.proc set_ctx
	sta cur_rombank
	bmi @main
	ldx #$37
	stx $01		; expose I/O (and the cartridge ROM)
	sta $de00	; select the target bank
	stx __ram_mem01
	rts
@main:	lda #$34
	sta __ram_mem01
	sta $01
	rts
.endproc

;*******************************************************************************
; GET BYTE
; Returns the value of the byte at the given address
; IN:
;   - .XY: the address to get the value of
; OUT:
;   - .A: the value for the given address in the MAIN bank
; CLOBBERS:
;   - .A, .Y, r0-r1
.export __ram_get_byte
.proc __ram_get_byte
@addr=zp::banktmp
	stxy @addr
	ldy #$00
	lda (@addr),y
	rts
.endproc

;*******************************************************************************
; CALL
; Performs a JSR to the target address.
; For the C64, the "bank" represents where the data for the target procedure
; lives (not the code itself).
; IN:
;  - zp::bank:        the bank of the procedure to call
;  - zp::bankjmpaddr: the procedure address
;  - zp::banktmp:     the destination bank address
.export	__ram_call
.proc __ram_call
@a=zp::banktmp+1
@x=zp::banktmp+2
@bank=zp::banktmp
	stx @x
	sta @a

	jsr inline::setup

	lda #$4c
	sta zp::bankjmpaddr	; write the JMP instruction

	; "push" the current bank
	lda reu::reuaddr+2
	ldx zp::banksp
	inc zp::banksp
	sta reubankstack,x
	lda cur_rombank
	sta rombankstack,x

	jsr inline::getarg_b	; get bank byte
	sta reu::reuaddr+2	; set REU MSB to the target bank
	jsr inline::getarg_w	; get procedure address
	stx zp::bankjmpvec
	sta zp::bankjmpvec+1

	jsr inline::setup_done

	; activate the target's ROM bank only after the inline arguments have
	; been read: the caller (e.g. a jump table) may live in memory that is
	; not visible once the context switches
	ldx reu::reuaddr+2
	lda codebanks,x
	jsr set_ctx

	lda @a			; restore .A
	ldx @x			; restore .X
	jsr zp::bankjmpaddr	; call the target routine
	php
	sta @a			; save .A
	stx @x			; save .X

	dec zp::banksp
	ldx zp::banksp
	lda reubankstack,x	; get the caller's bank
	sta reu::reuaddr+2	; restore bank
	lda rombankstack,x	; restore the caller's execution context
	jsr set_ctx

	lda @a			; restore .A
	ldx @x			; restore .X
	plp
	rts
.endproc

;*******************************************************************************
; COPY LINE MAIN
; Copies RAM within the C64's internal RAM
; This is called by __ram_copy_line when the bank is "MAIN"
.proc copy_line_main
	ldy #$00
:	cpy copy_limit
	bcs @last		; at the limit: classify without storing
	lda (zp::bankaddr0),y
	sta (zp::bankaddr1),y
	beq @done
	cmp #$0d
	beq @done
	iny
	bne :-			; branch always (.Y < MAX_LINE_LEN)

@last:	; MAX_LINE_LEN characters were copied; the line only lost something if
	; it doesn't end right here
	lda (zp::bankaddr0),y
	beq @done
	cmp #$0d
	beq @done
	sec			; the line was truncated
	rts
@done:	clc
	rts
.endproc

;*******************************************************************************
; COPY LINE
; Copies up to MAX_LINE_LEN bytes from zp::bankaddr0 to zp::bankaddr1 stopping
; at the first $0d or $00
; IN:
;  - .A:            the bank to perform the copy within
;  - zp::bankaddr0: the source address to copy from
;  - zp::bankaddr1: the destination address to copy to (in C64 RAM)
; OUT:
;  - .Y: the number of bytes copied
;  - .A: the last byte copied
;  - .C: set if the source line was longer than MAX_LINE_LEN (truncated)
.export	__ram_copy_line
.export __ram_copy_row
.proc __ram_copy_row
	ldx #LINESIZE
	bne copy_line_bounded
.endproc
.proc __ram_copy_line
	ldx #MAX_LINE_LEN
.endproc
.proc copy_line_bounded
@src=zp::bankaddr0
@dst=zp::bankaddr1
	stx copy_limit
	cmp #FINAL_BANK_MAIN
	beq copy_line_main
	sta reu::reuaddr+2

	ldy #$00
:	cpy copy_limit
	bcs @last		; at the limit: classify without storing
	jsr reu::loadb_off
	.byte @src
	sta (@dst),y
	beq @done
	cmp #$0d
	beq @done
	iny
	bne :-			; branch always (.Y < MAX_LINE_LEN)

@last:	; MAX_LINE_LEN characters were copied; the line only lost something if
	; it doesn't end right here
	jsr reu::loadb_off
	.byte @src
	beq @done
	cmp #$0d
	beq @done
	sec			; the line was truncated
	rts
@done:	clc
	rts
.endproc

;*******************************************************************************
; STORE_BYTE
; stores the byte given in zp::bankval to address .YX in bank .A
; Because the return address is adjusted, should only be called (JSR)
; e.g.
;	jsr ram::store_byte
;	.word addr
; IN:
;  - .A:          the bank to store to
;  - *+3:         the address to store to
;  - zp::bankval: the byte to write
; CLOBBERS:
;  - .A
.export	__ram_store_byte
.proc __ram_store_byte
@dst=zp::banktmp
	sta @val
	pla
	clc
	adc #$02	; update return address past argument(s)
	sta @ret
	pla
	adc #$00
	sta @ret+1

	ldy #$00
@val=*+1
	lda #$00
	sta (@dst),y
	ldy @dst+1

@ret=*+1
	jmp $f00d	; return
.endproc

;*******************************************************************************
; STORE_BYTE_REL
; stores the byte given in zp::bankval to the address in .XA in bank .A
; IN:
;  - .XY:            the base address
;  - .A:             the bank to store to
;  - zp::bankoffset: the offset from the base address
;  - zp::bankval:    the byte to write
.export	__ram_bank_store_rel
.proc __ram_bank_store_rel
	; TODO:
	rts
.endproc

;*******************************************************************************
; LOAD BYTE
; Returns the byte in bank .A at address .YX
; IN:
;  - .XY: the address to read from
;  - .A:  the bank to read from
; OUT:
;  - .A: the byte that was read
.export	__ram_load_byte
__ram_load_byte = reu::load1

;*******************************************************************************
; LOAD BYTE OFF
; Returns the byte in bank .A at address .YX plus a given offset
; IN:
;  - .XY: the address to read from
;  - .A: the bank to read from
;  - zp::bankval: the offset to read from
; OUT:
;  - .A: the byte that was read
;  - .Y: contains the offset (same that was given as zp::bankval)
.export	__ram_load_byte_off
.proc __ram_load_byte_off
@tmp=zp::banktmp
	pha
	stx @tmp
	lda zp::bankval
	clc
	adc @tmp
	bcc :+
	iny
:	tax

	pla
	jmp reu::load1
.endproc

;*******************************************************************************
; COPY BANKED
; Entrypoint to store from the C64 to the destination bank
; IN:
;  - .XY: the number of bytes to copy
;  - r2:  the source address
;  - r4:  the destination address
;  - r7:  the destination bank
.export __ram_copy_banked
__ram_copy_banked:
	stxy reu::txlen
	lda r7
	sta reu::reuaddr+2
	ldxy r4
	stxy reu::reuaddr
	ldxy r2
	stxy reu::c64addr
	jmp reu::store

;*******************************************************************************
; MEMCPY
; Copies data from ram::src to ram::dst
; The number of bytes is given in .XY
; This routine assumes that IF the memory overlaps, that it will do so from
; the TOP. (dst > src)
; NOTE: ram::src and ram::dst are 24 bit addresses.  The MSB is the bank.
;  - ram::src: the address of the data to copy
;  - ram::dst: the address to copy to
;  - .XY: the number of bytes to copy
.export __ram_memcpy
.proc __ram_memcpy
	stxy reu::txlen
	jmp reu::move
.endproc
