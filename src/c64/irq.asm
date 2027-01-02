;*******************************************************************************
; IRQ.ASM
; This file contains the C64 specific IRQ handler, primarily responsible for
; handling key input
;
;-------------------------------------------------------------------------------
; Keyboard scanner (SCAN, NEXT KEY, KEY IN ROW, KEY FOUND, NO ACTIVITY,
; CONTROL PORT and KEYTABLE) adapted from "Keyboard IO Routine" V2.5 by
; TWW/CTR
;*******************************************************************************

.include "../beep.inc"
.include "../macros.inc"
.include "../keycodes.inc"
.include "../zeropage.inc"
.include "markers.inc"
.include "sidplay.inc"

.import __ram_mem01

.segment "IRQ"

;*******************************************************************************
; IRQ OFF
.export __irq_off
.proc __irq_off
	sei
	ldx $01
	lda #$36
	sta $01
	lda $d01a
	and #$fe
	sta $d01a		; config_irq acknowledges before enabling it again
	stx $01
	rts
.endproc

;*******************************************************************************
; IRQ ON
; Installs the editor IRQ and enables its video-frame keyboard scan.
.export __irq_on
.proc __irq_on
	sei

	lda #$34		; make all RAM available
	sta $01

	ldxy #sys_update
	stxy $0314		; software vector
	ldxy #hw_irq_handler
	stxy $fffe		; hardware vector

	lda #$36
	sta $01
	jsr __sid_config_irq

	; restore the caller's memory context (this may be called from banked
	; code on the cart build, e.g. via scr::unblank)
	lda __ram_mem01
	sta $01

	cli
	rts
.endproc

.segment "KEYDECODE"


;*******************************************************************************
; CONSTANTS
MAX_ROLLOVER = 3	; max keys held at once before the scan is rejected
REPEAT_DELAY = 16	; frames a key is held before it starts repeating
REPEAT_RATE  = 1	; min frames between key repeats

KERNAL_KEYTABS = $eb79	; KERNAL decode table addresses (normal/SHIFT/C=/CTRL)

;*******************************************************************************
; KEYSCAN
; Runs the beeper, then scans the keyboard and appends any new or repeating
; key to the KERNAL keyboard buffer ($0277/$c6)
.proc keyscan
	jsr beep::update

	jsr scan
	bcs @reset		; no valid input: restart the repeat delay
	sty $028d		; modifier flags (KERNAL SHFLAG format)

	cmp #$ff		; new key?
	beq @held

	; new key(s): arm the repeat delay and decode each queued key
@new:	sta rptkey
	ldx #REPEAT_DELAY
	stx rptcnt
	tay
	jsr keydecode
	jsr next_key
	cmp #$ff
	bne @new
	rts

	; check if the repeat key is still being held
@held:	lda rptkey
	bmi @done		; no repeat key
	ldx #MAX_ROLLOVER-1
:	cmp bufold,x
	beq @tick
	dex
	bpl :-
	rts

	; count down to the next repeat
@tick:	ldx rptcnt
	dex
	beq @due
	stx rptcnt
	rts

@due:	ldx $c6
	bne @done
	ldx #REPEAT_RATE
	stx rptcnt
	tay

	; apply KERNAL repeat policy ($80: all, $40: none, else edit keys only)
	bit $028a
	bmi @rpt
	bvs @done
	ldx #num_rptkeys-1
:	cmp rptkeys,x
	beq @rpt
	dex
	bpl :-
@done:	rts

@rpt:	jmp keydecode

@reset:	lda #REPEAT_DELAY
	sta rptcnt
	rts
.endproc

;*******************************************************************************
; KEYDECODE
; Decodes a key with the current modifiers (including the CTRL shortcuts and
; C= + function (music) keys) and appends it to the KERNAL keyboard buffer
; IN:
;  - .Y:    KERNAL matrix index of the key
;  - $028d: modifier flags (KERNAL SHFLAG format)
.proc keydecode
	lda $028d
	and #$04		; CTRL held?
	beq @commodore

	tya
	ldx #ctrl_count-1
@find:	cmp ctrlkeys,x
	beq @ctrl
	dex
	bpl @find
	rts			; unassigned CTRL chords produce no input

@ctrl:	lda ctrlcodes,x
	bne @buffer		; branch always

@commodore:
	lda $028d
	cmp #$02		; C= held without SHIFT?
	bne @normal
	cpy #$3c		; SPACE
	bne :+
	lda #K_COMPLETE
	bne @buffer		; branch always

:	tya
	sec
	sbc #$04		; f1/f3/f5 have consecutive matrix indexes
	cmp #$03
	bcs @normal
	adc #K_SID_VIEW		; carry clear: $ec/$ed/$ee
	bne @buffer		; branch always
.assert K_SID_TOGGLE = K_SID_VIEW+1, error, "SID key order"
.assert K_SID_RESTART = K_SID_VIEW+2, error, "SID key order"

	; select KERNAL decode table for the modifiers (SHIFT+C= uses CTRL's)
@normal:
	lda $028d
	asl
	tax
	lda KERNAL_KEYTABS,x
	sta zp::keytab
	lda KERNAL_KEYTABS+1,x
	sta zp::keytab+1
	lda (zp::keytab),y
	cmp #$ff		; no character for this key?
	beq @done

	; append the character if the keyboard buffer isn't full
@buffer:
	ldx $c6
	cpx $0289
	bcs @done
	sta $0277,x
	inc $c6
@done:	rts
.endproc

;*******************************************************************************
; NO ACTIVITY
; Exit for SCAN when no key is pressed: resets bufold
; IN:
;  - .X: $ff
; OUT:
;  - .C: set
;  - .A: $01
.proc no_activity
	stx bufold
	stx bufold+1
	stx bufold+2
	sec
	lda #$01
	rts
.endproc

;*******************************************************************************
; CONTROL PORT
; Exit for SCAN when control port 1 is active.  bufold is kept to verify input
; after the control port activity ceases
; OUT:
;  - .C: set
;  - .A: $02
.proc control_port
	sec
	lda #$02
	rts
.endproc

;*******************************************************************************
; SCAN
; Scans the keyboard matrix and returns the next newly pressed key.
; Up to 3 keys may be held at once (if they don't ghost).  New keys found in
; the same scan are queued in scan order; NEXT KEY returns the rest of them
; OUT:
;  - .C: set if there is no valid input
;  - .A: if .C set: error code
;          $01: no keyboard activity
;          $02: control port 1 activity
;          $03: too many keys held (shadowing/ghosting)
;        if .C clear: KERNAL matrix index of new key or $ff if none
;  - .Y: if .C clear: modifier flags (KERNAL SHFLAG format)
.proc scan
	; configure data direction registers
	ldx #$ff
	stx $dc02		; port A: output
	ldy #$00
	sty $dc03		; port B: input

	; check for activity on any row
	sty $dc00		; connect all keyboard rows
	cpx $dc01
	beq no_activity

	; check for control port 1 activity
	stx $dc00		; disconnect all keyboard rows
	cpx $dc01		; only control port activity is visible
	bne control_port

	; scan keyboard matrix (row 0 goes to scanresult+7)
	lda #%11111110
	sta $dc00
	ldy $dc01
	sty scanresult+7
	sec
.repeat 7, i
	rol
	sta $dc00
	ldy $dc01
	sty scanresult+6-i
.endrepeat

	; check for control port 1 activity again
	stx $dc00		; disconnect all keyboard rows
	cpx $dc01		; only control port activity is visible
	bne control_port

	; reset current read buffer
	stx bufnew
	stx bufnew+1
	stx bufnew+2

	; set max keys allowed before ignoring result
	lda #MAX_ROLLOVER
	sta keyqty

	; get modifier flags: CTRL (bit 2), C= (bit 1), either SHIFT (bit 0)
	ldy #$00
	lda scanresult+0
	and #%00000100		; CTRL
	bne :+
	ldy #$04
:	lda scanresult+0
	and #%00100000		; C=
	bne :+
	iny
	iny
:	lda scanresult+1
	asl
	asl
	asl			; R-SHIFT to bit 7
	and scanresult+6	; L-SHIFT in bit 7
	bmi :+
	iny
:	sty modflags

	; find pressed keys in each row
	ldx #$00
	lda scanresult+7
	cmp #$ff
	beq :+
	jsr key_in_row
:
.repeat 7, i
	ldx #(i+1)*8
	lda scanresult+6-i
	cmp #$ff
	beq :+
	jsr key_in_row
:
.endrepeat

	; put any new key (not in old scan) into buffer
	ldx #MAX_ROLLOVER-1
@new:	lda bufnew,x
	cmp #$ff
	beq @exist		; empty slot or modifier
	cmp bufold
	beq @exist
	cmp bufold+1
	beq @exist
	cmp bufold+2
	beq @exist

	; new key detected
	inc bufqty
	ldy bufqty
	sta buffer,y
@exist:	dex
	bpl @new

	jsr next_key
	clc

	; copy bufnew to bufold
	ldx bufnew
	stx bufold
	ldx bufnew+1
	stx bufold+1
	ldx bufnew+2
	stx bufold+2
	ldy modflags
	rts
.endproc

;*******************************************************************************
; NEXT KEY
; Removes the oldest key from the new key buffer
; OUT:
;  - .A: KERNAL matrix index of the key or $ff if buffer is empty
.proc next_key
	ldy bufqty
	bmi @empty

	; return oldest buffered key and shift buffer
	dec bufqty
	lda buffer
	ldx buffer+1
	stx buffer
	ldx buffer+2
	stx buffer+1
	rts

@empty:	lda #$ff		; no new key
	rts
.endproc

;*******************************************************************************
; KEY IN ROW
; Adds each pressed key in a matrix row to bufnew
; IN:
;  - .A: row scan result (0 bits are pressed keys)
;  - .X: keytable index of the row's first key
.proc key_in_row
	asl
	bcs :+
	jsr key_found
:
.repeat 7
	inx
	asl
	bcs :+
	jsr key_found
:
.endrepeat
	rts
.endproc

;*******************************************************************************
; KEY FOUND
; Adds a pressed key to bufnew.  If more than MAX_ROLLOVER keys are found,
; returns from SCAN with the overflow error
; IN:
;  - .A: remaining row scan bits
;  - .X: keytable index of the key
; OUT:
;  - .A: remaining row scan bits
.proc key_found
	pha
	dec keyqty
	bmi @overflow
	ldy keyqty
	lda keytable,x
	sta bufnew,y
	pla
	rts

	; drop saved .A and KEY_FOUND/KEY_IN_ROW returns and return from SCAN
@overflow:
	pla
	pla
	pla
	pla
	pla
	lda #$03
	sec
	rts
.endproc

;*******************************************************************************
; KEYTABLE
; KERNAL matrix index for each key in scan order (row 0-7, bit 7-0)
; Modifiers are $ff (they are returned as flags)
keytable:
	.byte $07,$06,$05,$04,$03,$02,$01,$00	; DOWN F5 F3 F1 F7 RIGHT RET DEL
	.byte $ff,$0e,$0d,$0c,$0b,$0a,$09,$08	; L-SHIFT E S Z 4 A W 3
	.byte $17,$16,$15,$14,$13,$12,$11,$10	; X T F C 6 D R 5
	.byte $1f,$1e,$1d,$1c,$1b,$1a,$19,$18	; V U H B 8 G Y 7
	.byte $27,$26,$25,$24,$23,$22,$21,$20	; N O K M 0 J I 9
	.byte $2f,$2e,$2d,$2c,$2b,$2a,$29,$28	; , @ : . - L P +
	.byte $37,$36,$35,$ff,$33,$32,$31,$30	; / ^ = R-SHIFT HOME ; * £
	.byte $3f,$3e,$ff,$3c,$3b,$ff,$39,$38	; STOP Q C= SPACE 2 CTRL <- 1

;*******************************************************************************
; REPEAT KEYS
; Matrix indexes of the keys that repeat under the default KERNAL policy
rptkeys:
	.byte $00,$02,$07,$3c			; DEL RIGHT DOWN SPACE
num_rptkeys=*-rptkeys

;*******************************************************************************
; SCAN STATE
scanresult: .res 8	; raw matrix rows (row 0 at +7)
bufnew:     .byte $ff,$ff,$ff	; keys held in the current scan
bufold:     .byte $ff,$ff,$ff	; keys held in the previous scan
buffer:     .byte $ff,$ff,$ff	; new keys waiting to be returned
bufqty:     .byte $ff	; index of last key in buffer ($ff = empty)
keyqty:     .byte 0	; keys left before the rollover limit
modflags:   .byte 0	; modifier flags for this scan
rptkey:     .byte $ff	; matrix index of the repeating key ($ff = none)
rptcnt:     .byte 0	; frames until the next repeat

;*******************************************************************************
; CTRL KEYS
; C64 matrix indexes and codes
ctrlkeys:
	.byte $38,$3b,$08,$0b,$10,$13,$18,$1b	; 1 2 3 4 5 6 7 8
	.byte $1d,$2a,$22,$25,$21		; H L J K I
	.byte $32,$2d,$28,$2b			; ; : + -
	.byte $11				; R
ctrl_count=*-ctrlkeys
ctrlcodes:
	.byte K_GOTO_BUFF1,K_GOTO_BUFF2,K_GOTO_BUFF3,K_GOTO_BUFF4
	.byte K_GOTO_BUFF5,K_GOTO_BUFF6,K_GOTO_BUFF7,K_GOTO_BUFF8
	.byte K_PREV_BUFF,K_NEXT_BUFF,K_WIN_DOWN,K_WIN_UP,$09
	.byte K_NEXT_BANNER,K_PREV_BANNER,K_NEXT_PAL,K_PREV_PAL
	.byte K_REDO
.assert * - ctrlcodes = ctrl_count, error, "CTRL key table size"
.segment "IRQ"

;*******************************************************************************
.proc hw_irq_handler
	pha
	txa
	pha
	tya
	pha
	tsx
	lda $104,x
	and #$10		; BRK?
	beq sys_update		; if not -> continue

@brk:	jmp *
.endproc

;*******************************************************************************
; SYS_UPDATE
; Handles the side border marker raster events, scans the keyboard each frame
; and services the two SID timing sources.
; It is relocated to a place where it may be called from any bank
.proc sys_update
	lda $01
	pha

	lda #$36	; make KERNAL ($e000-$ffff) available
	sta $01

	; service music player (if active)
	cld
	lda $d019
	and $d01a
	lsr
	bcc @cia
	lda #1
	sta $d019

	; handle side border markers
	jsr markers::irq
	bcc @cia

	; scan once per frame, including frames without a playing tune
	lda zp::keytab
	pha
	lda zp::keytab+1
	pha
	jsr keyscan
	pla
	sta zp::keytab+1
	pla
	sta zp::keytab
	ldx #SID_FRAME_TICK
	jsr __sid_dispatch

@cia:	lda $dc0d		; acknowledge all CIA sources once
	lsr
	bcc @done
	jsr __sid_cia_tick

@done:
	; keep VIC in bank 0 (screen @ $0400 / charset @ $1800)
	lda $dd00
	ora #$03
	sta $dd00

	pla
	sta $01

	pla
	tay
	pla
	tax
	pla
	rti
.endproc
