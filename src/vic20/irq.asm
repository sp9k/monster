.include "expansion.inc"
.include "prefs.inc"
.include "settings.inc"
.include "../beep.inc"
.include "../breakpoints.inc"
.include "../edit.inc"
.include "../key.inc"
.include "../keycodes.inc"
.include "../layout.inc"
.include "../macros.inc"
.include "../memory.inc"
.include "../util.inc"
.include "../zeropage.inc"

.import __idle_quiet
.macpack longbranch

;*******************************************************************************
; CONSTANTS

.ifdef PAL
LINES           = 312
CYCLES_PER_LINE = 71
.ifdef soft4x8
IRQ_START_LINE  = $1b
.else
IRQ_START_LINE  = $1d
.endif
.else ;NTSC
LINES           = 261
CYCLES_PER_LINE = 65
.ifdef soft4x8
IRQ_START_LINE  = $0e
.else
IRQ_START_LINE  = $10
.endif
.endif

; timer value for stable raster interrupt
TIMER_VALUE     = LINES * CYCLES_PER_LINE - 2
CYCLES_PER_ROW  = 8 * (CYCLES_PER_LINE - 2) - 25

;*******************************************************************************
; There is only room for 1 custom char in the memory map.
; We will redefine it at runtime between: empty (all 0's) and a breakpoint
; character, like this:
;   **
;  ****
;  ****
;   **
NUM_COLS    = 20
SCREEN_ROWS = 24
DYNAMIC_CHAR_ADDR     = $10f0
DYNAMIC_CHAR_ADDR_BOT = $1000

;*******************************************************************************
.segment "SHAREBSS"
rowcnt:    .byte 0
savebank:  .byte 0
savebank2: .byte 0

.segment "IRQ"

;*******************************************************************************
; NMI HANDLER
; Increments the SIGINT flag, which some code may check to determine if it
; should halt execution
.export __nmi_sigint
.proc __nmi_sigint
	inc edit::sigint
	rti
.endproc

;*******************************************************************************
; SYS_UPDATE
; This is the main IRQ for this program. It handles updating the beeper.
; It is relocated to a place where it may be called from any bank
.proc sys_update
	; kill 14 cycles
	pha
	pla
	pha
	pla
	jsr stable_handler	; 6 (20) / (6 - ultimem)
	jmp $eb15
.endproc

;*******************************************************************************
; ROW INTERRUPT
.proc row_interrupt
	; kill 14 cycles
	pha
	pla
	pha
	pla
	jsr row_handler
	jmp $eb15
.endproc

;*******************************************************************************
; NMI SIGINT
; Increments the SIGINT flag, which some code may check to determine if it
; should halt execution
.export __nmi_default
.proc __nmi_default
	inc edit::sigint
	rti
.endproc

;*******************************************************************************
; STABLE_HANDLER
.export stable_handler
.proc stable_handler
	cld
	sec
.ifdef PAL
	lda #$44
.else
	; base phase value minus all instructions
	; executed in handler before this
	lda #$15-4-3-2-4-6
.endif
	sbc $9124
	cmp #$0a
	bcc @s0
	jmp @keyboard		; late frame: still service input

@s0:	sta @s1+1
@s1:	bcc @s1
	lda #$a9
	lda #$a9
	lda #$a9
	lda #$a9
	lda #$a5
	nop

.ifdef soft4x8
	; clear the character area for the breakpoint
	lda #$55
	sta $10f0
	sta $10f1
	sta $10f2
	sta $10f3
	sta $10f4
	sta $10f5
	sta $10f6
	sta $10f7
	sta $10f8
	sta $10f9
	sta $10fa
	sta $10fb
	sta $10fc
	sta $10fd
	sta $10fe
	sta $10ff

	; restore screen row 0 (repurposed for breakpoint rendering at bottom of
	; display)
	lda #$0f
	sta $1000
	lda #$10
	sta $1001
	lda #$1c
	sta $1002
	lda #$28
	sta $1003
	lda #$34
	sta $1004
	lda #$40
	sta $1005
	lda #$4c
	sta $1006
	lda #$58
	sta $1007
	lda #$64
	sta $1008
	lda #$70
	sta $1009
	lda #$7c
	sta $100a
.endif

	; set up sub-interrupt that executes every character row to draw
	; breakpoints on any line that has one
	; we only do this when at least one row has color to save cycles in the
	; average case (no color)
	lda mem::coloron
	beq @cont
	lda #$80|$20|$c0
	sta $912e		; enable T2 interrupts
	ldxy #row_interrupt
	stxy $0314
.ifdef soft4x8
	ldxy #105
.else
	ldxy #240
.endif
	stx $9128
	sty $9129
	cli
	lda #$00

@cont:	sta rowcnt		; rowcnt = 0
.ifdef soft4x8
	lda #$88
	sta $100b
	lda #$94
	sta $100c
	lda #$a0
	sta $100d
	lda #$ac
	sta $100e
	lda #$b8
	sta $100f

	; Keep the last row's leftmost (breakpoint) cell blank (char $0f)
	; unless per-row color is active.
	ldx #$0f
	lda mem::coloron
	beq :+
	ldx #$00
:	stx $10e7
.endif

@keyboard:
	lda __idle_quiet
	beq :+
	dec __idle_quiet
:
	; save the scanner's zero-page pointer
	lda $f5
	pha
        lda $f6
	pha

	jsr $eb1e               ; scan keyboard (a TAB may be entered with
				; CTRL+I; see keydecode)

.ifdef hard8x8
	jsr blink_update	; advance the gutter breakpoint/highlight blink
.endif

	pla
	sta $f6
	pla
        sta $f5
	jmp beep::update
.endproc

.ifdef hard8x8
;*******************************************************************************
; BLINK UPDATE
; Updates the blink timer for overlapping gutter cells. If a row contains both
; a highlight and a breakpoint, periodically swaps between the two.
.proc blink_update
@cell=r5
	lda mem::blink_active
	beq @done

	; check if blinking row is still BOTH a breakpoint and the current
	; highlight line; stop blinking it if it's not
	ldx mem::blink_row
	lda mem::highlight_rows,x
	beq @stop			; no highlight anymore -> stop blinking
	lda mem::breakpoint_rows,x
	bne @update

@stop:	lda #$00
	sta mem::blink_active
	rts

@update:
	dec mem::blink_cnt
	bne @done

	lda #60			; toggle ~once per second (60 Hz)
	sta mem::blink_cnt
	lda mem::blink_phase	; flip the phase too
	eor #$01
	sta mem::blink_phase

	lda mem::blink_cell
	sta @cell
	lda mem::blink_cell+1
	sta @cell+1

	ldy #$00
	lda (@cell),y		; toggle the glyph between breakpoint and marker
	eor mem::blink_dchar
	sta (@cell),y
	lda @cell
	clc
	adc #$7c		; color cell = glyph cell + $7c00 (COLMEM offset)
	sta @cell
	bcc :+
	inc @cell+1
:	lda (@cell),y		; toggle the color to match
	eor mem::blink_dclr
	sta (@cell),y
@done:	rts
.endproc
.endif

;*******************************************************************************
; KEYDECODE
; Custom keyboard decode logic, installed at the KERNAL's decode-logic
; vector ($028f) and called by its keyscan ($eb1e).
; Uses a custom CTRL decode table.
.export __irq_keydecode
.proc __irq_keydecode
	lda $028d	; get the modifier flags
	cmp #$04	; CTRL takes precedence over other modifiers
	bcs @ctrl
	cmp #$02
	bne @normal
	ldy $cb
	cpy #$20	; SPACE
	bne @normal
	lda #K_COMPLETE
	jmp $eb78	; KERNAL repeat handling with decoded key in .A
@normal:	jmp $ebdc	; stock decode logic

@ctrl:	; set custom decode table for CTRL
	lda #<ctrltab
	sta $f5
	lda #>ctrltab
	sta $f6
	jmp $eb74	; continue keyscan with new table installed
.endproc

;*******************************************************************************
; CTRLTAB
; CTRL keyboard decode table to allow use of CTRL+{key} bindings.
; maps buffer, window, and comment banner navigation keys
ctrltab:
	.byte K_GOTO_BUFF1,K_GOTO_BUFF3,K_GOTO_BUFF5,K_GOTO_BUFF7
	.byte $ff,K_NEXT_PAL,$ff,$ff		; 9 + pound DEL
	.byte $ff,$ff,K_REDO,$ff,$09,$ff,$ff,$ff	; larrow W R Y I(TAB) P * RETURN
	.byte $ff,$ff,$ff,$ff,K_WIN_DOWN,K_NEXT_BUFF ; CTRL A D G J L
	.byte K_NEXT_BANNER,$ff			; ; CRSR-R
	.byte $ff,$ff,$ff,$ff,$ff,$ff,$ff,$ff	; STOP SHIFT X V N , / CRSR-D
	.byte $ff,$ff,$ff,$ff,$ff,$ff,$ff,$ff	; SPACE Z C B M . SHIFT F1
	.byte $ff,$ff,$ff,K_PREV_BUFF		; C= S F H
	.byte K_WIN_UP,K_PREV_BANNER,$ff,$ff	; K : = F3
	.byte $ff,$ff,$ff,$ff,$ff,$ff,$ff,$ff	; Q E T U O @ uarrow F5
	.byte K_GOTO_BUFF2,K_GOTO_BUFF4,K_GOTO_BUFF6,K_GOTO_BUFF8
	.byte $ff,K_PREV_PAL,$ff,$ff		; 0 - HOME F7
	.byte $ff				; no key
.assert * - ctrltab = 65, error, "ctrltab must be 65 bytes"

;*******************************************************************************
; ROW HANDLER
; Handles the sub-interrupt responsible for drawing breakpoints
; For correct timing, the branches in this routine should not cross a page
.export row_handler
.proc row_handler
	cld
	sec

	;lda #$4+3+4+2+4+6+2+2+8+$10+24
	lda #$be

	sbc $9128	; add signed overflow value from timer
	cmp #$0a
	bcc @s0

	; out of range; give up on this row
	jmp @main

@s0:	sta @s1+1
@s1:	bcc @s1
	lda #$a9
	lda #$a9
	lda #$a9
	lda #$a9
	lda #$a5
	nop

@done:	; reload timer
	ldxy #CYCLES_PER_ROW-52-10
	stxy $9128

	; set the color for the next row
	ldx rowcnt
	lda mem::rowcolors,x
	sta $900f

.ifdef soft4x8
@handle_brkpts:
	ldy #$03
	cpx #SCREEN_HEIGHT-2
	bcs @botrows

	;----------------------------------------------------------------------
	; copy either the empty character (no breakpoint)
	; or the breakpoint character data if there is one
	lda mem::breakpoint_rows,x
	beq @empty
	cmp #BREAKPOINT_ENABLED+1
	bne @breakpoint_inactive

@breakpoint_active:
	lda @breakpoint_char,y
	sta DYNAMIC_CHAR_ADDR+$02,y
	lda @breakpoint_char,y
	sta DYNAMIC_CHAR_ADDR+$02+8,y
	dey
	bpl @breakpoint_active
	jmi @nextrow			; branch always

@breakpoint_inactive:
	lda @breakpoint_off_char,y
	sta DYNAMIC_CHAR_ADDR+$02,y
	lda @breakpoint_off_char,y
	sta DYNAMIC_CHAR_ADDR+$02+8,y
	dey
	bpl @breakpoint_inactive
	jmi @nextrow			; branch always

@empty:
	lda @empty_char,y
	sta DYNAMIC_CHAR_ADDR+$02,y
	lda @empty_char,y
	sta DYNAMIC_CHAR_ADDR+$02+8,y
	dey
	bpl @empty
	bmi @nextrow			; branch always

@botrows:
	lda mem::breakpoint_rows,x
	beq @empty_last

@breakpoint_last:
	lda @breakpoint_char,y
	sta DYNAMIC_CHAR_ADDR_BOT+$02,y
	lda @breakpoint_char,y
	sta DYNAMIC_CHAR_ADDR_BOT+$02+8,y
	dey
	bpl @breakpoint_last
	bmi @nextrow			; branch always
@empty_last:
	lda @empty_char,y
	sta DYNAMIC_CHAR_ADDR_BOT+$02,y
	lda @empty_char,y
	sta DYNAMIC_CHAR_ADDR_BOT+$02+8,y
	dey
	bpl @empty_last

@nextrow:
	cpx #SCREEN_HEIGHT-3
	bne :+

@dly:	dex
	bne @dly

	; wait til we've drawn all of the $10f0 chars and then restore the
	; values for $10f0
;------------------------------------------------------------------------------
; before the last row is drawn, we need to restore the screen codes for the
; bitmap (characters: $10f0-$10fa) - 60 cycles total
@restore_screen:
	lda #$7b
	sta $10f0
	lda #$87
	sta $10f1
	lda #$93
	sta $10f2
	lda #$9f
	sta $10f3
	lda #$ab
	sta $10f4
	lda #$b7
	sta $10f5
	lda #$c3
	sta $10f6
	lda #$cf
	sta $10f7
	lda #$db
	sta $10f8
	lda #$e7
	sta $10f9
	lda #$f3
	sta $10fa
	lda #$ff
	sta $10fb

:	cpx #$04
	bne :+

	;----------------------------------------------------------------------
	; on row 4: clear character 0
	; we will use this for breakpoints on row 11 (the last screen row)
	lda #$55
	sta DYNAMIC_CHAR_ADDR_BOT+$00
	sta DYNAMIC_CHAR_ADDR_BOT+$01
	sta DYNAMIC_CHAR_ADDR_BOT+$02
	sta DYNAMIC_CHAR_ADDR_BOT+$03
	sta DYNAMIC_CHAR_ADDR_BOT+$04
	sta DYNAMIC_CHAR_ADDR_BOT+$05
	sta DYNAMIC_CHAR_ADDR_BOT+$06
	sta DYNAMIC_CHAR_ADDR_BOT+$07
	sta DYNAMIC_CHAR_ADDR_BOT+$08
	sta DYNAMIC_CHAR_ADDR_BOT+$09
	sta DYNAMIC_CHAR_ADDR_BOT+$0a
	sta DYNAMIC_CHAR_ADDR_BOT+$0b
	sta DYNAMIC_CHAR_ADDR_BOT+$0c
	sta DYNAMIC_CHAR_ADDR_BOT+$0d
	sta DYNAMIC_CHAR_ADDR_BOT+$0e
	sta DYNAMIC_CHAR_ADDR_BOT+$0f
:
.endif	; soft4x8
	cpx #SCREEN_HEIGHT-1
	inc rowcnt
	bcc @ret

@main: ; reinstall main IRQ handler
	lda #$00
	sta rowcnt
	ldxy #sys_update
	stxy $0314
	lda #$00|$20		; disable T2 interrupts
	sta $912e
@ret:	rts

;-------------------------------------------------------------------------------
; BREAKPOINT CHARACTER SET
; both halves of each marker use the same four pixel rows
@breakpoint_char:	.byte $75,$fd,$fd,$75
@breakpoint_off_char:	.byte $75,$cd,$cd,$75
@empty_char:		.byte $55,$55,$55,$55
.endproc

.CODE

;*******************************************************************************
; IRQ OFF
; Disables all VIA generated interrupts and replaces the IRQ ($0314) with the
; a no-op handler.
; NOTE: interrupts are still enabled upon return (only the sources are disabled)
; CLOBBERS:
;  - .A
;  - $0314-$0315
;  - $912e, $911e
; Preserves .X, .Y, and the .C flag
.export __irq_off
.proc __irq_off
	sei

	; install dummy handler for when KERNAL enables IRQ's
	; bit $9124; pla; tay; pla; tax; pla; rti
	lda #<$eb15
	sta $0314
	lda #>$eb15
	sta $0314+1

	lda prefs::normal_color
	sta $900f

	; disable all interrupts
	lda #$00|$7f
	sta $911e
	sta $912e

	cli
	rts
.endproc

;*******************************************************************************
; BRK HANDLER
.proc brk_handler
	lda #FINAL_BANK_MAIN
	SELECT_BANK_A
	jmp @brk

.PUSHSEG
.RODATA
@brk:	lda #$f0
	sta $9005

	lda #$18
	sta $9000
	lda #$40
	sta $9001

	lda #$2e
	sta $9003

	lda #20|$80
	sta $9002

	lda #$66|$08
	sta $900f

	ldx #$00
:	lda #$20
	sta $1e00,x
	sta $1f00,x
	lda #1
	sta $9600,x
	dex
	bne :-

	lda #$3a	; :
	sta $1e00
	lda #$28	; (
	sta $1e01

	; show BRK address on stack
	tsx
	lda $102,x
	jsr util::hextostr
	sty $1e00+20
	stx $1e00+21
	tsx
	lda $101,x
	jsr util::hextostr
	sty $1e00+22
	stx $1e00+23

	; show address of last procedure
	tsx
	lda $104,x
	jsr util::hextostr
	sty $1e00+(20*2)
	stx $1e00+(20*2)+1
	tsx
	lda $103,x
	jsr util::hextostr
	sty $1e00+(20*2)+2
	stx $1e00+(20*2)+3

	jmp *
.POPSEG
.endproc

;*******************************************************************************
; IRQ ON
; Syncs to the configured scanline and sets up an IRQ that will trigger whenever
; that location is reached.
.export __irq_on
.proc __irq_on
        sei
	ldxy #sys_update
	stxy $0314

	ldxy #brk_handler
	stxy $0316

	ldy #IRQ_START_LINE

	lda #<TIMER_VALUE
	sta $9124
@i0:	cpy $9004
	bne @i0
	iny
	iny
@i1:	cpy $9004
	bne @i1
	jsr @i6
	iny
	cpy $9004
	beq @i2
	nop
	nop
@i2:	jsr @i6
	nop
	iny
	cpy $9004
	beq @i3
	bit $24
@i3:	jsr @i6
	nop
	iny
	cpy $9004
	bne @i4
@i4:
.ifdef PAL
	ldx #$03
.else
	ldx #$06
.endif
@i5:	dex
	bne @i5

.ifndef PAL
	nop
	nop
.endif
	lda #>TIMER_VALUE
	sta $9125

	; enable T2 interrupts
	lda #$80|$40
	sta $912e

	lda #$00
	cmp $9004
	bne *-3

	cli
	rts

@i6:
.ifdef PAL
	ldx #$19	; delay
.else
	ldx #$17	; delay
.endif
@i7:	dex
	bne @i7
	nop
	rts
.endproc
