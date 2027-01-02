;*******************************************************************************
; MARKERS.ASM
; This file contains the code to render breakpoints and the debugger line.
; Both of these effects are achieved with raster effects (side-border sprites
; and a background register change respectively).
;*******************************************************************************

.include "../edit.inc"
.include "../memory.inc"
.include "../zeropage.inc"
MARKERS_IMPL = 1
.include "markers.inc"

;*******************************************************************************
; CONSTANTS
.ifdef PAL
CYCLES_PER_LINE = 63
ULSET = 5		; cycles to delay underline start
ULEND = 16		; cycles from next row check to underline restore
.else
CYCLES_PER_LINE = 65
ULSET = 7
ULEND = 21
.endif
VLINE  = CYCLES_PER_LINE-5	; CPU cycles per line - 1 sprite DMA
GAPLEN = 3*CYCLES_PER_LINE-58	; CPU cycles from a row's last $d016 write to the next's

D016_40 = $c8		; 40 columns
D016_38 = $c0		; 38 columns

SPRITE_PTRS = $0400+$3f8

NUM_ROWS   = 23		; # of text rows that may contain a marker
TOP0       = 51		; raster line of row 0's first pixel line
FRAME_LINE = 238	; raster line of the frame event
MOVE_LINE0 = 103	; raster line of the 1st sprite move
MOVE_LINE1 = 163	; raster line of the 2nd sprite move

SPR1_Y0 = 42		; sprite 1 Y positions (one per 80 raster lines)
SPR1_Y1 = 122
SPR1_Y2 = 202
SPR2_Y0 = 82		; sprite 2 Y positions
SPR2_Y1 = 162

BRK_COLOR = $02		; breakpoint active color
OFF_COLOR = $0b		; breakpoint inactive color
PC_COLOR  = $07		; current line underline color

IRQ_LEAD   = 13		; lines from a run's IRQ to its first row

MAX_RUNS   = 8		; most runs of marked rows (separated by >= 2 rows)
MAX_EVENTS = MAX_RUNS+3

;*******************************************************************************
; EVENTS
EV_FRAME = $00
EV_MOVE  = $01
EV_RUN   = $02

;*******************************************************************************
; DELAY
; Emits instructions to delay the given number of cycles
; IN:
;  - n: number of cycles (0 or >= 2)
.macro DELAY n
.if (n) = 1 .or (n) < 0
	.error "bad delay"
.endif
.if ((n) .mod 2) = 1
	bit $00
	.repeat ((n)-3)/2
	nop
	.endrepeat
.else
	.repeat (n)/2
	nop
	.endrepeat
.endif
.endmacro

;*******************************************************************************
; BRANCH
; Emits a branch and asserts that it doesn't cross a page
; IN:
;  - op:     branch instruction
;  - target: branch target
.macro BRANCH op, target
	op target
	.assert >* = >(target), error, "branch crosses page"
.endmacro

;*******************************************************************************
.segment "MARKERVARS"
.export __markers_suspend
__markers_suspend: .byte 0, 0	; MARKERS_* flags (any !0 hides markers)

.segment "MARKER_SPRITE"
sprite: .res 63			; sprite image shared by sprites 1 and 2

.segment "MARKERS"

;*******************************************************************************
; ROW TABLES
; Tables read by the timed code (must not cross a page)

;*******************************************************************************
; TOP
; This table contains the first raster line of each row
toptab:
.repeat ::NUM_ROWS, i
	.byte TOP0+8*i
.endrepeat

;*******************************************************************************
; !0 for rows whose timed lines include both sprites (both do DMA there)
bothspr:
.repeat ::NUM_ROWS, i
	.byte (i=4) .or (i=9) .or (i=14) .or (i=19)
.endrepeat

;*******************************************************************************
; sprite 1 Y position after each row (written on the row's 7th line)
y1tab:
.repeat ::NUM_ROWS, i
	.if TOP0+8*i+6 < SPR1_Y1
	.byte SPR1_Y1
	.elseif TOP0+8*i+6 < SPR1_Y2
	.byte SPR1_Y2
	.else
	.byte SPR1_Y0
	.endif
.endrepeat

;*******************************************************************************
; sprite 2 Y position after each row (written on the row's 7th line)
y2tab:
.repeat ::NUM_ROWS, i
	.if TOP0+8*i+6 < SPR2_Y0
	.byte SPR2_Y0
	.elseif TOP0+8*i+6 < SPR2_Y1
	.byte SPR2_Y1
	.else
	.byte SPR2_Y0
	.endif
.endrepeat

;*******************************************************************************
; each row's sprite and underline colors
sc: .res NUM_ROWS
ul: .res NUM_ROWS

.assert >bothspr = >(bothspr+NUM_ROWS-1), error, "bothspr crosses page"
.assert >y1tab = >(y1tab+NUM_ROWS-1), error, "y1tab crosses page"
.assert >y2tab = >(y2tab+NUM_ROWS-1), error, "y2tab crosses page"
.assert >sc = >(sc+NUM_ROWS-1), error, "sc crosses page"
.assert >ul = >(ul+NUM_ROWS-1), error, "ul crosses page"
.assert (sprite .mod 64) = 0, error, "marker sprite isn't 64 byte aligned"

;*******************************************************************************
; STAB
; Syncs to the raster on the line before a run's first row and opens the side
; border on the run's rows
; IN:
;  - .X: raster line to sync to (3 lines before the line before the run)
;  - .Y: D016_40
stab:
@w:	cpx $d012
	BRANCH bne, @w

	; remove the poll loop's jitter, one line per step
	DELAY VLINE-12
	inx
	cpx $d012
	BRANCH beq, @l1
	nop
	bit $00
@l1:	DELAY VLINE-11
	inx
	cpx $d012
	BRANCH beq, @l2
	bit $00
@l2:	DELAY VLINE-10
	inx
	cpx $d012
	BRANCH beq, @l3
	nop

	; set the first row's colors
@l3:	ldx first
	DELAY 16
	lda sc,x
	sta $d028
	sta $d029
	DELAY 3*CYCLES_PER_LINE-86

	; correct for overlapping sprites (2 extra cycles on each of 2 lines)
	lda bothspr,x
	BRANCH bne, @o
	nop
	bit $00
@o:	DELAY 28
	jmp rowwin

;*******************************************************************************
; ROW WINDOW
; Opens the side border on the 6 lines of a row starting with its 2nd line,
; then repositions the sprites and sets the colors for the next row
; IN:
;  - .X: row
;  - .Y: D016_40
rowwin:	lda #D016_38
	sta $d016
.repeat 5
	DELAY 8			; only reads during the sprite DMA
	sty $d016
	DELAY VLINE-18
	lda #D016_38
	sta $d016
.endrepeat

	; set the row's underline color on its last line, then move the sprites
	; to their next position (if they're done)
	lda ul,x		; only reads during the sprite DMA
	DELAY 4+ULSET
	sta $d021
	lda y1tab,x
	sta $d003
	sty $d016
	lda y2tab,x
	sta $d005

	; next row
	inx
	cpx endrow
	BRANCH bne, @cont

	; restore the background color after the run's last line
	DELAY ULEND-ULSET
	lda lbg
	sta $d021
	rts

	; restore the background color before the next row's first line
@cont:	DELAY ULEND-ULSET-1
	lda lbg
	sta $d021

	; only reads through the badline and sprite DMA, then set the colors
	DELAY GAPLEN-83-ULEND
	lda sc,x
	sta $d028
	sta $d029

	; correct for overlapping sprites (2 extra cycles on each of 2 lines)
	lda bothspr,x
	BRANCH bne, @o
	nop
	bit $00
@o:	DELAY 3
	jmp rowwin

;*******************************************************************************
; INIT
; Builds the marker sprite image and enables the markers
.export __markers_init
.proc __markers_init
	ldx #$00
	ldy #$00
@l0:	lda pattern,y
	sta sprite,x
	iny
	cpy #12
	bcc :+
	ldy #$00
:	inx
	cpx #63
	bcc @l0

	lda #$00
	sta __markers_suspend+MARKERS_UDG
	sta __markers_suspend+MARKERS_TRACE

	; force the next frame to build its events
	lda #$ff
	sta lnrows
	rts
.endproc

;*******************************************************************************
; IRQ
; Handles the marker raster events that are due.
; The frame event builds the next frame's events
; OUT:
;  - .C: set if the frame event was handled
.export __markers_irq
.proc __markers_irq
	; while suspended, skip to the frame event
	lda __markers_suspend+MARKERS_UDG
	ora __markers_suspend+MARKERS_TRACE
	beq @next
	ldx evidx
	lda evtype,x
	beq @frame
	lda nev
	sta evidx
	lda #FRAME_LINE
	sta $d012
	clc
	rts

@next:	ldx evidx
	lda evtype,x
	beq @frame
	cmp #EV_RUN
	beq @run
	jsr move
	jmp @adv
@run:	jsr run

	; arm the next event or handle it now if its line has been reached
@adv:	inc evidx
	ldx evidx
	lda evline,x
	sta $d012
	cmp $d012
	beq @next
	bcc @next
	clc
	rts

@frame:	jsr build
	sec
	rts
.endproc

;*******************************************************************************
; MOVE
; Moves the sprites to their positions below the current raster line
.proc move
	lda $d012
	cmp #SPR1_Y1
	bcs :+
	lda #SPR1_Y1
	sta $d003
	lda #SPR2_Y1
	sta $d005
	rts
:	cmp #SPR1_Y2
	bcs :+
	lda #SPR1_Y2
	sta $d003
:	rts
.endproc

;*******************************************************************************
; RUN
; Displays the markers for the current event's run of rows
; Does nothing if the raster is already too far down to sync to it
.proc run
	ldx evidx
	lda evend,x
	sta endrow
	lda evfirst,x
	sta first
	tax

	; check that there's time to sync before the run
	lda toptab,x
	sec
	sbc #$06
	tax
	cpx $d012
	bcc @abort
	beq @abort

	inx
	ldy #D016_40
	jmp stab
@abort:	rts
.endproc

;*******************************************************************************
; BUILD
; Sets the colors of the rows whose marks changed and, if any did, builds the
; event list for the next frame.  Then arms the first event and sets up the
; sprites
.proc build
	lda #$00
	sta evidx
	sta dirty

	; get the number of rows that may be marked
	lda zp::editor_height
	cmp #NUM_ROWS
	bcc :+
	lda #NUM_ROWS
:	sta nrows

	; get the row of the current line mark
	ldx #$ff
	lda edit::highlight_en
	beq :+
	ldx edit::highlight_row
:	stx hlrow

	; recolor all rows if the suspend flags, row count or background changed
	lda __markers_suspend+MARKERS_UDG
	ora __markers_suspend+MARKERS_TRACE
	cmp lsusp
	bne @all
	lda nrows
	cmp lnrows
	bne @all
	lda $d021
	cmp lbg
	beq @arrow
@all:	jsr recolor

	; move the current line's underline if its row changed
@arrow:	lda hlrow
	cmp lhlrow
	beq @rows
	inc dirty
	ldx lhlrow
	cpx #NUM_ROWS
	bcs :+
	lda lbg
	sta ul,x
:	ldx hlrow
	stx lhlrow
	cpx #NUM_ROWS
	bcs @rows
	lda #PC_COLOR
	sta ul,x

	; recolor the rows whose breakpoint state changed
@rows:
.repeat ::NUM_ROWS, i
	lda mem::breakpoint_rows+i
	cmp lbprows+i
	beq :+
	ldx #i
	jsr setrow
:
.endrepeat

	; reuse the last frame's events if no mark changed
	lda dirty
	bne @new
	ldy nev
	jmp @arm

@new:	lda #$00
	sta nruns
	tay

	lda __markers_suspend+MARKERS_UDG
	ora __markers_suspend+MARKERS_TRACE
	beq @runs
@tdone:	jmp @frm

	; add the move events after the last run
@runsdone:
	lda nruns
	beq @tdone
@tail:	lda nextmv
	cmp #$ff
	beq @tdone
	cmp prevend
	bcc :+
	beq :+
	jsr addmove
:	jsr nextmove
	jmp @tail

	; find the runs of marked rows (runs absorb 1 row gaps) and add each run
	; to the event list after the move events before it
@runs:	lda #MOVE_LINE0
	sta nextmv
	lda #$00
	sta prevend
	ldx #$00
@scan:	cpx nrows
	bcs @runsdone
	lda mem::breakpoint_rows,x
	bne @start
	cpx hlrow
	beq @start
	inx
	bne @scan		; branch always

@start:	stx first
@ext:	inx
	cpx nrows
	bcs @end
	lda mem::breakpoint_rows,x
	bne @ext
	cpx hlrow
	beq @ext

	; extend the run over a 1 row gap if the row after it is marked
	inx
	cpx nrows
	bcs @end1
	lda mem::breakpoint_rows,x
	bne @ext
	cpx hlrow
	beq @ext
@end1:	dex

	; get the raster lines spanned by the run [first, .X)
@end:	stx rend
	lda toptab-1,x
	clc
	adc #10
	sta spanhi
	ldx first
	lda toptab,x
	sec
	sbc #IRQ_LEAD
	sta rline
	;sec
	sbc #$02
	sta spanlo

	; add the move events before the run (drop those it spans)
@mv:	lda nextmv
	cmp spanlo
	bcs @cov
	cmp prevend
	bcc @drop
	beq @drop
	jsr addmove
@drop:	jsr nextmove
	jmp @mv
@cov:	cmp spanhi
	bcc @drop
	beq @drop

	; add the run
	lda rline
	sta evline,y
	lda #EV_RUN
	sta evtype,y
	lda first
	sta evfirst,y
	lda rend
	sta evend,y
	iny
	inc nruns
	lda spanhi
	sta prevend
	ldx rend
	jmp @scan

	; end the list with the frame event
@frm:	lda #FRAME_LINE
	sta evline,y
	lda #EV_FRAME
	sta evtype,y
	sty nev

	; arm the first event
@arm:	lda evline
	sta $d012

	lda __markers_suspend+MARKERS_UDG
	ora __markers_suspend+MARKERS_TRACE
	bne @done

	; set up the sprites
	lda #<(sprite/64)
	sta SPRITE_PTRS+1
	sta SPRITE_PTRS+2
	lda #$00
	sta $d002
	sta $d004
	sta $d010
	sta $d01b
	sta $d01c
	sta $d01d
	lda #SPR1_Y0
	sta $d003
	lda #SPR2_Y0
	sta $d005
	lda #$06
	sta $d017
	ldx nruns
	beq :+
	ldx #$06
:	stx $d015
@done:	rts
.endproc

;*******************************************************************************
; SET ROW
; Records a row's breakpoint state and sets its sprite color for it
; IN:
;  - .A: breakpoint state
;  - .X: row
.proc setrow
	sta lbprows,x
	and #$03
	tay
	lda bpcol,y
	sta sc,x
	inc dirty
	rts
.endproc

;*******************************************************************************
; RECOLOR
; Records the suspend flags, row count, current line and background color,
; builds the breakpoint color table, sets each row's underline and clears
; each row's recorded breakpoint state so that every row's color is set
.proc recolor
	lda __markers_suspend+MARKERS_UDG
	ora __markers_suspend+MARKERS_TRACE
	sta lsusp
	lda nrows
	sta lnrows
	lda hlrow
	sta lhlrow

	; build the sprite color for each breakpoint state
	lda $d021
	sta lbg
	sta bpcol+0
	lda #OFF_COLOR
	sta bpcol+1
	sta bpcol+3
	lda #BRK_COLOR
	sta bpcol+2

	; clear every row's underline and recorded breakpoint state
	ldx #NUM_ROWS-1
@l0:	lda lbg
	sta ul,x
	lda #$ff
	sta lbprows,x
	dex
	bpl @l0

	; underline the current line
	ldx hlrow
	cpx #NUM_ROWS
	bcs @done
	lda #PC_COLOR
	sta ul,x
@done:	rts
.endproc

;*******************************************************************************
; NEXT MOVE
; Advances to the next move event
; OUT:
;  - .A: the next move event's raster line ($ff if there are no more)
.proc nextmove
	lda nextmv
	cmp #MOVE_LINE0
	bne @none
	lda #MOVE_LINE1
	sta nextmv
	rts
@none:	lda #$ff
	sta nextmv
	rts
.endproc

;*******************************************************************************
; ADD MOVE
; Adds a move event to the event list
; IN:
;  - .A: the event's raster line
;  - .Y: event index
; OUT:
;  - .Y: next event index
.proc addmove
	sta evline,y
	lda #EV_MOVE
	sta evtype,y
	iny
	rts
.endproc

;*******************************************************************************
; image rows for one text row (each is doubled by Y expansion): a breakpoint
; circle
pattern:
	.byte $00,$00,$00
	.byte $03,$c0,$00
	.byte $07,$e0,$00
	.byte $03,$c0,$00

;*******************************************************************************
; EVENT LIST
evline:  .res MAX_EVENTS	; raster line of each event
evtype:  .res MAX_EVENTS	; EV_* type of each event
evfirst: .res MAX_EVENTS	; first row of each run event
evend:   .res MAX_EVENTS	; row after the last of each run event
evidx:   .byte 0		; index of the next event
nev:     .byte 0		; index of the frame event

;*******************************************************************************
; BUILD STATE
first:   .byte 0		; first row of the current run
rend:    .byte 0		; row after the last of the run being added
rline:   .byte 0		; raster line of the run being added's IRQ
nruns:   .byte 0		; number of runs
endrow:  .byte 0		; row after the last of the current run
nrows:   .byte 0		; number of rows that may be marked
hlrow:   .byte 0		; row of the current line mark ($ff if none)
dirty:   .byte 0		; !0 if a mark changed this frame
nextmv:  .byte 0		; raster line of the next move event to add
prevend: .byte 0		; last raster line of the previous run
spanlo:  .byte 0		; first raster line of the current run
spanhi:  .byte 0		; last raster line of the current run

;*******************************************************************************
; BUILD INPUTS
; inputs the current event list was built from
lsusp:   .byte 0		; suspend flags
lnrows:  .byte 0		; number of rows that may be marked ($ff: unset)
lhlrow:  .byte 0		; row of the current line mark
lbg:     .byte 0		; background color
lbprows: .res NUM_ROWS		; each row's breakpoint state ($ff: unset)

; sprite color for each breakpoint state (BREAKPOINT_* value)
bpcol:   .res 4
