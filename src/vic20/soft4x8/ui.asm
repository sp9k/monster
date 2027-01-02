.include "../prefs.inc"
.include "layout.inc"
.include "../settings.inc"
.include "../../asmflags.inc"
.include "../../debug.inc"
.include "../../debuginfo.inc"
.include "../../flags.inc"
.include "../../format.inc"
.include "../../labels.inc"
.include "../../macros.inc"
.include "../../memory.inc"
.include "../../sim6502.inc"
.include "../../source.inc"
.include "../../string.inc"
.include "../../strings.inc"
.include "../../text.inc"
.include "../../util.inc"
.include "../../watches.inc"
.include "../../vmem.inc"
.include "../../zeropage.inc"

COLMEM_ADDR=$9400
STATUS_COL=0		; start column for status line

.CODE

;*******************************************************************************
; UPDATE STATUSLINE
; Updates mem::statusline with new information (cursor pos, etc.)
; SIDE-EFFECTS:
;  - mem::statusline: contains the new status info
.export __ui_update_statusline
.proc __ui_update_statusline
@filename=zp::text
@tmp=zp::text
@leftend=zp::text+2
@buffnamed=zp::text+3
@columnstart = STATUS_COL+3
@linestart   = STATUS_COL+6
@sizestart   = STATUS_COL+13
@modestart   = STATUS_COL
@fmtstart    = STATUS_COL+1
	lda #' '
	ldx #39
@clr:	sta mem::statusline,x
	dex
	bpl @clr

	lda text::statusfmt
	beq @srcx
@scrx:	lda zp::curx
	skw
@srcx:	lda zp::srcx
	jsr util::todec8

	; display the column
	ldy #$00
	sty @buffnamed
	cpx #'0'
	beq :+
	stx mem::statusline+@columnstart
	iny
:	sta mem::statusline+@columnstart,y

	lda #','
	sta mem::statusline+@columnstart+1,y

	; display current line
	lda text::statusfmt
	beq @fmt_default

@fmtxy:	lda zp::cury
	jsr util::todec8

	; display the row
	ldy #$00
	cpx #'0'
	beq :+
	stx mem::statusline+@linestart
	iny
:	sta mem::statusline+@linestart,y
	jmp @mode

@fmt_default:
	ldxy src::line
	jsr util::todec
	ldx #$00
@l0:	lda mem::spare,x
	beq :+
	sta mem::statusline+@linestart,x
	inx
	bne @l0

:	lda #'/'
	sta mem::statusline+@linestart,x

	stx @tmp

	; display total lines
	ldxy src::lines
	jsr util::todec

	ldx @tmp
	ldy #$00
@l1:	lda mem::spare,y
	beq @mode
	sta mem::statusline+@linestart+1,x
	iny
	inx
	bne @l1

@mode:	; add the editor mode
	lda text::statusmode
	sta mem::statusline+@modestart

	lda fmt::enable
	beq :+
	lda #'f'+$20
	skw
:	lda #' '
	sta mem::statusline+@fmtstart

	ldy #$00
@copyinfo:
	lda mem::statusinfo,y
	beq @copy_filename
	sta mem::statusline+@linestart+2,x
	iny
	inx
	cpx #38
	bcc @copyinfo

@copy_filename:
	; filename
	lda src::activebuff
	jsr src::filename
	stxy @filename
	php			; save .C (does buffer have name)

	jsr str::len
	tay
	beq @drive
	ldx #39
	dey
:	lda (@filename),y
	sta mem::statusline,x
	dex
	dey
	bpl :-

; display a '*' if the file is dirty
	plp
	bcs @index		; if buffer unnamed, never display '*'
	jsr src::isdirty
	beq @index
	lda #'*'
	sta mem::statusline,x

@index: ; display the buffer index
	lda src::activebuff
	clc
	adc #'1'
	dex
	sta mem::statusline,x

; display the drive name followed by a colon to the left of the filename
@drive:	lda #':'
	sta mem::statusline-1,x

	stx @tmp
	lda zp::device
	jsr util::todec8
	ldy @tmp
	sta mem::statusline-2,y
	cpx #'0'
	beq :+
	txa
	dey
	sta mem::statusline-2,y
:	lda #'#'
	sta mem::statusline-3,y
@done:	rts
.endproc

;*******************************************************************************
; cycles in a raster line (used to derive LINE, CYC, and HPOS from the
; simulator's per-frame raster position, sim::raster)
.ifdef PAL
CYCLES_PER_LINE = 71
.else ; NTSC
CYCLES_PER_LINE = 65
.endif

; timer register offsets within the sim::via1/via2 shadow blocks
VIA_T1CL = $4		; T1 counter lo
VIA_T1CH = $5		; T1 counter hi
VIA_T2CL = $8		; T2 counter lo
VIA_T2CH = $9		; T2 counter hi

;*******************************************************************************
; MACHINE STATE
; Returns a line of data about the current state of the electron gun. This
; includes the vertical position (LINE), the cycle within the line (CYC) and
; the horizontal pixel position (HPOS = 4*CYC).
; Also displays the current VIA timer values (V1 for VIA #1 and V2 for VIA #2).
; OUT:
;   - mem::linebuffer: line of text containing VIC specific data
;     matches the format "LINE CYC HPOS  V1T1 V1T2 V2T1 V2T2"
.export __ui_machine_state
.proc __ui_machine_state
@buff=mem::linebuffer2
@val=r0			; 16-bit scratch (raster line / HPOS)
@cyc=r7			; cycle within the current raster line (survives div24_16)
	ldy #39
	lda #' '
:	sta @buff,y
	dey
	bpl :-

	; if the stopwatch is invalid (e.g. after a GO), the raster position is
	; unknown; show ??? for LINE, CYC, and HPOS
	lda dbg::sw_valid
	bne @line
	lda #'?'
	sta @buff		; LINE[0]
	sta @buff+9+3		; HPOS[3]
	ldx #3-1
:	sta @buff+1,x		; LINE[1:3]
	sta @buff+5,x		; CYC
	sta @buff+9,x		; HPOS
	dex
	bpl :-
	bmi @vias		; branch always

@line:	; LINE = raster / CYCLES_PER_LINE ; CYC = raster % CYCLES_PER_LINE.
	; The simulator wraps __sim_raster at each frame boundary (handling NTSC
	; interlace), so LINE is already < the frame's line count -- no % needed.
	lda sim::raster
	sta r0
	lda sim::raster+1
	sta r1
	lda #0
	sta r2
	lda #<CYCLES_PER_LINE
	sta r3
	lda #>CYCLES_PER_LINE
	sta r4
	jsr util::div24_16	; r0-r2 = LINE, r5 = CYC (< CYCLES_PER_LINE)
	lda r5
	sta @cyc		; save CYC (todec preserves the r-registers)

	; write the LINE number
	ldx r0
	ldy r1
	jsr util::todec
	ldy #0			; column 0
	jsr @put

	; write CYC
	ldx @cyc
	ldy #0			; hi byte = 0 (CYC < CYCLES_PER_LINE)
	jsr util::todec
	ldy #5			; column 5
	jsr @put

	; HPOS = 4 * CYC
	lda @cyc
	sta @val
	lda #0
	sta @val+1
	asl @val
	rol @val+1
	asl @val
	rol @val+1
	ldxy @val
	jsr util::todec
	ldy #9			; column 9
	jsr @put

	; VIA #1 timer 1
@vias:	ldx sim::via1+VIA_T1CL
	ldy sim::via1+VIA_T1CH
	jsr util::todec
	ldy #15			; column 15
	jsr @put

	; VIA #1 timer 2
	ldx sim::via1+VIA_T2CL
	ldy sim::via1+VIA_T2CH
	jsr util::todec
	ldy #21			; column 21
	jsr @put

	; VIA #2 timer 1
	ldx sim::via2+VIA_T1CL
	ldy sim::via2+VIA_T1CH
	jsr util::todec
	ldy #27			; column 27
	jsr @put

	; VIA #2 timer 2
	ldx sim::via2+VIA_T2CL
	ldy sim::via2+VIA_T2CH
	jsr util::todec
	ldy #33			; column 33
	jsr @put

	ldxy #@buff
	rts

;-------------------------------------------------------------------------------
; copy the 0-terminated decimal string in mem::spare to @buff at the column
; given in .Y
@put:	ldx #$00
:	lda mem::spare,x
	beq @putdone
	sta @buff,y
	inx
	iny
	bne :-
@putdone:
	rts
.endproc

;*******************************************************************************
; REGS CONTENTS
; Returns a line containing the contents of the registers
; OUT:
;    - mem::linebuffer: a line of text containing the values for each register
;      matches the format: PC  A  X  Y  SP NV-BDIZC ADDR
.export __ui_regs_contents
.proc __ui_regs_contents
@tmp=zp::disasm+6
@flag=zp::disasm+7
@buff=mem::linebuffer2
	ldy #39
	lda #' '
:	sta @buff,y
	dey
	bpl :-

	; draw .Y
	lda sim::reg_y
	jsr util::hextostr
	sty @buff+11
	stx @buff+12

	; draw .X
	lda sim::reg_x
	jsr util::hextostr
	sty @buff+8
	stx @buff+9

	; draw .A
	lda sim::reg_a
	jsr util::hextostr
	sty @buff+5
	stx @buff+6

	; draw .P (status)
	lda sim::reg_p
	sta @tmp
	lda #$80		; start with N; bit 5 is skipped below
	sta @flag
	ldx #$00

@getstatus:
	and @tmp
	bne :+
	lda #'0'
	skw
:	lda #'1'
	sta @buff+17,x
:	lsr @flag
	inx
	cpx #2
	beq :-
	lda @flag
	bne @getstatus

@getsp:
	lda sim::reg_sp
	jsr util::hextostr
	sty @buff+14
	stx @buff+15

@getaddr:
	lda sim::pc+1
	jsr util::hextostr
	sty @buff
	stx @buff+1

	lda sim::pc
	jsr util::hextostr
	sty @buff+2
	stx @buff+3

; if registers were affected, highlight them (GUI only)
	lda __debug_interface
	bne @colordone

	ldx prefs::text_color
	lda sim::affected
	and #OP_REG_A
	beq :+
	ldx prefs::reg_changed_color
:	stx COLMEM_ADDR+(21*$b)+3
	stx COLMEM_ADDR+(21*$b)+4

	ldx prefs::text_color
	lda sim::affected
	and #OP_REG_X
	beq :+
	ldx prefs::reg_changed_color
:	stx COLMEM_ADDR+(21*$b)+5

	ldx prefs::text_color
	lda sim::affected
	and #OP_REG_Y
	beq :+
	ldx prefs::reg_changed_color
:	stx COLMEM_ADDR+(21*$b)+6
	stx COLMEM_ADDR+(21*$b)+7

	ldx prefs::text_color
	lda sim::affected
	and #OP_STACK
	beq :+
	ldx prefs::reg_changed_color
:	stx COLMEM_ADDR+(21*$b)+8

	; if memory was WRITTEN to, highlight it as well
	ldx prefs::text_color
	lda sim::affected
	and #OP_STORE
	beq :+
	ldx prefs::reg_changed_color
:	stx COLMEM_ADDR+(22*$b)+13
	stx COLMEM_ADDR+(22*$b)+14

@colordone:
; if memory was loaded or stored, show the effective address
@memaddr:
	lda sim::affected
	and #OP_LOAD|OP_STORE
	bne :+
	lda #'-'
	sta @buff+26
	sta @buff+27
	sta @buff+28
	sta @buff+29
	bne @clk

:	lda sim::effective_addr+1
	jsr util::hextostr
	sty @buff+26
	stx @buff+27
	lda sim::effective_addr
	jsr util::hextostr
	sty @buff+28
	stx @buff+29

@clk:	lda dbg::sw_valid
	bne :+
	; if stopwatch is invalid, show ???
	lda #'?'
	sta @buff+36
	sta @buff+37
	sta @buff+38
	bne @print

:	ldx sim::stopwatch
	ldy sim::stopwatch+1
	lda sim::stopwatch+2
	jsr util::todec24

	; set the last character of the stopwatch always
	lda $100+7
	sta @buff+32+7

	; ignore leading zeroes
	ldx #$00
:	inx
	cpx #$07
	beq @print
	lda $100,x
	cmp #'0'
	beq :-

@cpyclk:
	lda $100,x
	sta @buff+32,x
	cpx #$07
	inx
	bcc @cpyclk

@print:	lda #$00
	sta @buff+40
	ldxy #@buff
	rts
.endproc

;*******************************************************************************
; RENDER BREAKPOINT
; Returns the rendered string for the given breakpoint.
; This is displayed in both the TUI and GUI breakpoint viewer
; IN:
;  - .A: the breakpoint to get the string for
; OUT:
;  - .XY: the rendered string for that watch
;  - .C:  set if there is no breakpoint for the given ID
.export __ui_render_breakpoint
.proc __ui_render_breakpoint
@offset=zp::tmp14
@format_str=zp::tmp15
@namebuff=lbl::namebuffer
	sta @offset
	tax

	cpx dbg::numbreakpoints
	bcs @datadone

	; push the address of the breakpoint
	ldy dbg::breakpointshi,x
	lda dbg::breakpointslo,x
	pha
	tax
	tya
	pha

	; get/push the symbol name for this address (if there is one)
	jsr lbl::by_addr
	bcc @getname
@noname:
	lda #>strings::question_marks
	pha
	lda #<strings::question_marks
	pha
	jmp @lineno

@getname:
	lda #>@namebuff
	pha
	sta r0+1
	lda #<@namebuff
	pha
	sta r0
	jsr lbl::getname

@lineno:
	ldx @offset
	; check if there is a file ID for this breakpoint
	lda dbg::breakpoint_fileids,x
	cmp #$ff
	bne :+

	ldxy #strings::breakpoints_line_noname
	stxy @format_str
	jmp @print

:	; get the line number and file name
	lda dbg::breakpoint_lineslo,x
	pha
	lda dbg::breakpoint_lineshi,x
	pha

	lda dbg::breakpoint_fileids,x
	jsr dbgi::get_filename
	tya
	pha
	txa
	pha

	ldxy #strings::breakpoints_line
	stxy @format_str

@print:
	; display a symbol if the breakpoint is active
	ldx @offset
	ldy #BREAKPOINT_OFF_CHAR
	lda dbg::breakpoint_flags,x
	beq :+
	dey				; ldy #BREAKPOINT_CHAR
:	tya
	ldy #$00
	sta (@format_str),y

	; push the breakpoint ID
	lda @offset
	pha

	; print the breakpoint info
	ldxy @format_str
	jsr text::render

@datadone:
	rts
.endproc

;*******************************************************************************
; RENDER WATCH
; Returns the rendered string for the given watch.
; This is displayed in both the TUI and GUI watch viewer
; IN:
;  - .A: the watch to get the string for
; OUT:
;  - .XY: the rendered string for that watch
.export __ui_render_watch
.proc __ui_render_watch
@id=r2		; id of the watch to get
@range=r3	; if !0, start != stop (watch is a range)
@start=r4	; start address
@stop=r6	; stop address (same as start if NOT range)
@val=r8		; value of watch (if NOT range)
@prev=r9	; previous value of watch (if NOT range)
	sta @id
	jsr watch::getdata
	tax			; save flags

	; Push the mode string; X keeps the dirty flags for the row below.
	and #WATCH_LOAD|WATCH_STORE
	tay
	lda @modehi,y
	pha
	lda @modelo,y
	pha
	lda #$00
	sta @range

	lda @start
	cmp @stop
	beq :+
	inc @range		; flag that start != stop

:	lda @start+1
	cmp @stop+1
	beq :+
	inc @range		; flag that start != stop

:	; print the watch info
	lda @range		; is it a range of addresses?
	beq @valline		; not a range, continue

; if the stat address != stop address, print start and stop
@rangeline:
	; push the stop address
	lda @stop
	pha
	lda @stop+1
	pha

	; push the start address
	lda @start
	pha
	lda @start+1
	pha

	; push SPACE if not dirty or '!' if dirty
	ldy #' '
	txa				; get flags
	and #WATCH_DIRTY		; dirty?
	beq :+				; if NOT dirty, don't push previous value
	ldy #'!'			; dirty
:	tya
	pha

	; if start addr != stop addr, print the address range
	ldx #<strings::watches_range_line
	ldy #>strings::watches_range_line
	bne @getdatadone

; if the start address == stop address, just print the one address and its val
@valline:
	; push current value of the watch
	lda @val
	pha

	txa				; get flags

	; is this watch dirty?
	ldxy #strings::watches_line	; default to "clean" string
	and #WATCH_DIRTY		; dirty?
	beq :+				; if NOT dirty, don't push previous value

	; dirty, push previous value
	lda @prev
	pha				; push previous value if dirty
	ldxy #strings::watches_changed_line

:	; push the address
	lda @start
	pha
	lda @start+1
	pha

@getdatadone:
	; push the ID of the watch
	lda @id
	pha
	jsr text::render
	rts

@none:  .byte "-",0
@load:  .byte "load",0
@store: .byte "store",0
@both:  .byte "load/store",0
@modelo: .lobytes @none, @load, @store, @both
@modehi: .hibytes @none, @load, @store, @both
.endproc

;*******************************************************************************
; MEMLINE
; Returns a line containing 8 bytes of the contents of the given address
; along with a text rendering of those 8 bytes.
; IN:
;   - ra: the address to get the memory rendering of
; OUT:
;   - mem::spare: the rendered memory data
;   - .XY:        the rendered memory data
BYTES_TO_DISPLAY=8
.export __ui_memline
.proc __ui_memline
@src=ra
@col=rc
	stxy @src

	; initialize line to empty (all spaces)
	lda #' '
	ldx #40-1
:	sta mem::spare,x
	dex
	bpl :-

@l0:	; draw the address of this line
	lda @src+1
	jsr util::hextostr
	sty mem::spare
	stx mem::spare+1
	lda @src
	jsr util::hextostr
	sty mem::spare+2
	stx mem::spare+3
	lda #':'
	sta mem::spare+4

	ldx #$00
@l1:	stx @col

	; get a byte to display
	ldy #$00
	ldxy @src
	jsr vmem::load
	pha			; save the byte

	incw @src		; update @src to the next byte

@val2ch:
	; get the character representation of the byte
	cmp #$20
	bcc :+
	cmp #$80
	bcc @cont
:	lda #'.'		; use '.' for undisplayable chars

@cont:	ldx @col
	sta mem::spare+31,x	; write the character representation
	pla			; get the byte we're rendering
	jsr util::hextostr	; convert to hex characters
	txa			; get LSB char
	pha			; and save temporarily
	lda @col		; get col*3 (column to draw byte)
	asl
	adc @col
	tax
	pla			; restore LSB char to render
	sta mem::spare+8,x	; store to text buffer
	tya			; get MSB
	sta mem::spare+7,x	; store to text buffer
	ldx @col
	inx
	cpx #BYTES_TO_DISPLAY	; have we drawn all columns?
	bcc @l1			; repeat until we have

	ldxy #mem::spare
	rts
.endproc
