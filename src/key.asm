.include "ram.inc"
.include "idle.inc"
.include "errors.inc"
.include "edit.inc"
.include "runtime.inc"
.include "keycodes.inc"
.include "macros.inc"
.include "zeropage.inc"

;*******************************************************************************
; CONSTANTS
CURSOR_LR_MASK = 2

.DATA
.export __key_raw
__key_raw: .byte 0	; untransformed raw key value read

.export __key_restore_pending
__key_restore_pending: .byte 0

.segment "IRQ"

;*******************************************************************************
; KEY RESTORE NMI
; Flags that the editor should retore itself and close all windows
.export __key_restore_nmi
.proc __key_restore_nmi
	pha
	lda #$01
	sta __key_restore_pending
	sta edit::sigint
.ifdef vic20
	bit $9111	; acknowledge CA1 so another RESTORE can fire
.endif
	pla
	rti
.endproc

.CODE

;*******************************************************************************
; GETCH
; Gets a key from the keyboard and returns it
; OUT:
;  - .A: the key code of the pressed key or 0 if no key is pressed
;  - .Z: set if no key is pressed
.export __key_getch
.proc __key_getch
	jsr run::install_restore

	lda __key_restore_pending
	beq :+
	lda #K_QUIT	; force abort prompts before RESTORE is handled
	sta __key_raw
	rts

:	lda $c6		; get keyboard buffer length
	beq @ret	; if buffer empty, return

.ifdef vic20
	jsr $e5cf
	ldx $028b	; get repeat timer
	cpx #$04	; check if repeat was just reinitialized (to 4)
	bne :+
	; KERNAL resets repeat count to 4, lower it for faster repeat
	ldx #$01
	stx $028b
:
.else
	; disable IRQ to prevent appending while the FIFO is shifted
	php
	sei

	ldy $0277
	ldx #$00
:	lda $0277+1,x
	sta $0277,x
	inx
	cpx $c6
	bne :-
	dec $c6		; dec keyboard buffer index
	plp
	tya		; get key
.endif

	sta __key_raw
	ldx #@num_translate
@transloop:
	cmp @to_translate-1,x
	bne :+
	lda @translated-1,x
	bne @cont	; branch always
:	dex
	bne @transloop

@cont:	cmp #$41
	bcc @done
	cmp #$5a+1
	bcs :+
	eor #$20	; if alpha, EOR $20
	;clc
	rts		; rts with .C clear

:	cmp #$c1
	bcc @done
	cmp #$da+1
	bcs @done
	eor #$80	; if control code, EOR $80

@done:	cmp #$00
@ret:	rts

; these tables live in DATA (not RODATA): getch may run from a banked context
; on the cart build, where RODATA is unreadable
.PUSHSEG
.DATA
; these characters are translated to their corresponding character in
; @translated
;
@to_translate:
	.byte $dd	; SHIFT Minus
	.byte $ba	; SHIFT @
	.byte $a9	; Shift-£
	.byte $c0	; Shift *
	.byte $94	; SHIFT DEL (INS)
	.byte $8d	; SHIFT RETURN
	.byte $83	; SHIFT RUN/STOP
.ifdef soft4x8
	.byte $5f	; Arrow left
	;.byte $xx	; Shift left-arrow TODO: ?
.endif
@translated:
	.byte 95	; _
	.byte 123	; {
	.byte 124	; |
	.byte 125	; }
	.byte $14	; DEL
	.byte $0d	; RETURN
	.byte K_QUIT	; RUN/STOP
.ifdef soft4x8
	.byte 96	; `
	;.byte 126	; ~
.endif
@num_translate=*-@translated
.POPSEG
.endproc

;*******************************************************************************
; GET UI
; Reads UI input and advances symbol updates on empty keyboard polls
; OUT:
;   - .A: UI key, or zero if no key was read
;   - .Z: set if no key was read
.export __key_getui
.proc __key_getui
	JUMP FINAL_BANK_SYMBOLS, idle::ui_poll
.endproc

;*******************************************************************************
; WAIT UI
; Waits for a key, handling RESTORE as needed
.export __key_waitui
.proc __key_waitui
:	jsr __key_getui
	beq :-
	rts
.endproc

;*******************************************************************************
; WAITCH
; Waits for a keypress and returns the key that was pressed.
; OUT:
;   - .A: the key that was pressed
.export __key_waitch
.proc __key_waitch
:	jsr __key_getch
	beq :-
	rts
.endproc

;*******************************************************************************
; FLUSH
; Empties the keyboard buffer
.export __key_flush
.proc __key_flush
	lda #$00
	sta $c6		; keyboard buffer length
	rts
.endproc

;*******************************************************************************
; GETHEX
; Gets a key from the keyboard, and returns its value ONLY
; if it is a hex value, a DELETE, a RETURN, or a QUIT (<-)
; Lowercase hex is converted to uppercase
; OUT:
;  - .A: the key pressed (if valid)
.export __key_gethex
.proc __key_gethex
	jsr __key_getch
	cmp #K_DEL	; allow delete
	beq :+
	cmp #K_RETURN
	beq :+
	cmp #K_QUIT
	beq :+
	jsr __key_ishex
	bcs :+
	lda #$00	; don't accept non-hex characters
	rts

:	cmp #$46+1
	bcc @done
	eor #$20	; convert to upper-case
@done:	rts
.endproc

;*******************************************************************************
; ISHEX
; Returns .C set if the given key is 0-9 or A-F
; IN:
;  - .A: the key to check if is hex
; OUT:
;  - .C: set if the given key is 0-9, a-f, or A-F
.export __key_ishex
.proc __key_ishex
	cmp #'0'
	bcc @done
	cmp #$66+1	; 'f'+1
	bcs @nothex
	cmp #$61	; 'a'
	bcs @done
	cmp #$46+1	; 'F' + 1
	bcs @nothex
	cmp #$41	; 'A'
	bcs @done
	cmp #'9'+1
	bcs @nothex
@ishex:	sec
	rts
@nothex:
	clc
@done:	rts
.endproc

;*******************************************************************************
; ISDEC
; Returns .C set if the given key is 0-9
; IN:
;  - .A: the key to check if is hex
; OUT:
;  - .C: set if the given key is 0-9
.export __key_isdec
.proc __key_isdec
	cmp #'9'+1
	bcs @notdec
	cmp #'0'
	rts
@notdec:
	clc
	rts
.endproc

;*******************************************************************************
; IS PRINTING
; Returns with .C set if the given character is printable
; IN:
;  - .A: the character to check for printability
; OUT:
;  - .C: set if the character is not printable
.export __key_is_printing
.proc __key_is_printing
	cmp #$09
	beq @yes
	cmp #' '
	bcc @no
	cmp #$7f
	bcs @done
@yes:	RETURN_OK
@no:	sec
@done:	rts
.endproc

;*******************************************************************************
; ISUP
; Checks if the given key is UP or 'k'
; IN:
;  - .A: the key value
; OUT:
;  - .Z: set if the given key is UP or 'k'
.export __key_isup
.proc __key_isup
	cmp #$6b	; 'k'
	beq :+
	cmp #K_UP
:	rts
.endproc

;*******************************************************************************
; ISDOWN
; Checks if the given key is DOWN or 'j'
; IN:
;  - .A: the key value
; OUT:
;  - .Z: set if the given key is DOWN or 'j'
.export __key_isdown
.proc __key_isdown
	cmp #$6a	; 'j'
	beq :+
	cmp #K_DOWN
:	rts
.endproc

;*******************************************************************************
; ISLEFT
; Checks if the given key is LEFT or 'h'
; IN:
;  - .A: the key value
; OUT:
;  - .Z: set if the given key is LEFT or 'h'
.export __key_isleft
.proc __key_isleft
	cmp #K_LEFT
	beq :+
	cmp #$68	; 'h'
:	rts
.endproc

;*******************************************************************************
; ISRIGHT
; Checks if the given key is RIGHT or 'l'
; IN:
;  - .A: the key value
; OUT:
;  - .Z: set if the given key is RIGHT or 'l'
.export __key_isright
.proc __key_isright
	cmp #K_RIGHT
	beq :+
	cmp #$6c	; 'l'
:	rts
.endproc
