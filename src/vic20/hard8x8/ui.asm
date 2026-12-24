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

.import __screen_draw_msg

.CODE

;*******************************************************************************
; REGS CONTENTS
; Returns a line containing the contents of the registers
; OUT: mem::linebuffer: a line of text containing the values for each tegister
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
	bne @colordone		; if monitor is active, skip color

	ldx prefs::text_color
	lda sim::affected
	and #OP_REG_A
	beq :+
	ldx prefs::reg_changed_color
:	stx COLMEM_ADDR+(PHYS_COLS*(REGISTERS_LINE+1))+CONTENT_COL+5
	stx COLMEM_ADDR+(PHYS_COLS*(REGISTERS_LINE+1))+CONTENT_COL+6

	ldx prefs::text_color
	lda sim::affected
	and #OP_REG_X
	beq :+
	ldx prefs::reg_changed_color
:	stx COLMEM_ADDR+(PHYS_COLS*(REGISTERS_LINE+1))+CONTENT_COL+8
	stx COLMEM_ADDR+(PHYS_COLS*(REGISTERS_LINE+1))+CONTENT_COL+9

	ldx prefs::text_color
	lda sim::affected
	and #OP_REG_Y
	beq :+
	ldx prefs::reg_changed_color
:	stx COLMEM_ADDR+(PHYS_COLS*(REGISTERS_LINE+1))+CONTENT_COL+11
	stx COLMEM_ADDR+(PHYS_COLS*(REGISTERS_LINE+1))+CONTENT_COL+12

	ldx prefs::text_color
	lda sim::affected
	and #OP_STACK
	beq :+
	ldx prefs::reg_changed_color
:	stx COLMEM_ADDR+(PHYS_COLS*(REGISTERS_LINE+1))+CONTENT_COL+14
	stx COLMEM_ADDR+(PHYS_COLS*(REGISTERS_LINE+1))+CONTENT_COL+15

	; if memory was WRITTEN to, highlight it as well
	ldx prefs::text_color
	lda sim::affected
	and #OP_STORE
	beq :+
	ldx prefs::reg_changed_color
:	stx COLMEM_ADDR+(PHYS_COLS*(REGISTERS_LINE+3))+CONTENT_COL+9
	stx COLMEM_ADDR+(PHYS_COLS*(REGISTERS_LINE+3))+CONTENT_COL+10
	stx COLMEM_ADDR+(PHYS_COLS*(REGISTERS_LINE+3))+CONTENT_COL+11
	stx COLMEM_ADDR+(PHYS_COLS*(REGISTERS_LINE+3))+CONTENT_COL+12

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
	sta @buff+31+7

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
	sta @buff+31,x
	cpx #$07
	inx
	bcc @cpyclk

@print:	lda #$00
	sta @buff+40
	ldxy #@buff
	rts
.endproc

;*******************************************************************************
; UPDATE STATUSLINE
; Updates mem::statusline with new information (cursor pos, etc.) and draws
; the pending status message (mem::statusinfo) on the message row.
; The status line is laid out as:
;   MFK CC,LLLLL     #DD:*FILENAME
; (M=mode, F=format flag, K=buffered key, C=column, L=line, D=device)
.export __ui_update_statusline
.proc __ui_update_statusline
@filename=zp::text
@leftend=zp::text+2
@len=zp::text+3
@devtens=zp::text+4
@devones=zp::text+5
@modestart=STATUS_COL
@fmtstart=STATUS_COL+1
@columnstart=STATUS_COL+4
@linestart=STATUS_COL+7
	lda #' '
	ldx #SCREEN_WIDTH
@clr:	sta mem::statusline,x
	dex
	bpl @clr

	; display the column (right aligned against the ',')
	lda zp::curx
	jsr util::todec8
	cpx #'0'
	beq :+
	stx mem::statusline+@columnstart
:	sta mem::statusline+@columnstart+1
	lda #','
	sta mem::statusline+@columnstart+2

	; display current line (or cursor row if statusfmt is set)
	ldxy src::line
	lda text::statusfmt
	beq :+
	ldx zp::cury
	ldy #$00
:	jsr util::todec
	ldx #$00
@l0:	lda mem::spare,x
	beq :+
	sta mem::statusline+@linestart,x
	inx
	bne @l0

	; leave a space between the line number and the drive/filename
:	txa
	clc
	adc #@linestart+1
	sta @leftend

	; add the editor mode
	lda text::statusmode
	sta mem::statusline+@modestart

	lda fmt::enable
	beq :+
	lda #'f'
	sta mem::statusline+@fmtstart

:	; get filename and the device number
	lda src::activebuff
	jsr src::filename
	stxy @filename
	jsr str::len
	sta @len
	lda zp::device
	jsr util::todec8
	stx @devtens
	sta @devones

	; get room left for the filename: width - left_part - strlen("#D:*")
	lda #SCREEN_WIDTH-4
	sec
	sbc @leftend
	cpx #'0'
	beq :+
	sbc #$01		; 2-digit device takes 1 more column
:	cmp @len
	bcs @copy_filename
	sta @len		; clip filename to the room left

@copy_filename:
	; filename (right aligned)
	ldx #SCREEN_WIDTH-1
	ldy @len
	beq @dirty
	dey
:	lda (@filename),y
	sta mem::statusline,x
	dex
	dey
	bpl :-

; display a '*' if the file is dirty
@dirty:	stx @leftend
	jsr src::isdirty
	beq @drive
	lda #'*'
	ldx @leftend
	sta mem::statusline,x

; display drive number followed by a colon to the left of the filename
@drive:	ldx @leftend
	lda #':'
	sta mem::statusline-1,x
	lda @devones
	sta mem::statusline-2,x
	lda @devtens
	cmp #'0'
	beq :+
	sta mem::statusline-3,x
	dex
:	lda #'#'
	sta mem::statusline-3,x

	; show the status message on its own row
	ldxy #mem::statusinfo
	jmp __screen_draw_msg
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
@namebuff=mem::spare+40
	sta @offset
	tax

	cpx dbg::numbreakpoints
	bcs @datadone

@lineno:
	ldx @offset
	; check if there is a file ID for this breakpoint
	lda dbg::breakpoint_fileids,x
	cmp #$ff
	bne :+

	; push the address of the breakpoint
	ldy dbg::breakpointshi,x
	lda dbg::breakpointslo,x
	pha
	tax
	tya
	pha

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

@print: ; display a symbol if the breakpoint is active
	ldx @offset
	ldy #$20			; breakpoint OFF
	lda dbg::breakpoint_flags,x
	beq :+
	ldy #$2a			; breakpoint ON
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

	; Push the trailing mode characters in reverse order for text::render.
	; X keeps the flags for the existing dirty/range formatting below.
	and #WATCH_STORE
	beq :+
	lda #'s'
	bne :++
:	lda #'-'
:	pha
	txa
	and #WATCH_LOAD
	beq :+
	lda #'l'
	bne :++
:	lda #'-'
:	pha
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
	txa			; get flags
	and #WATCH_DIRTY	; dirty?
	beq :+			; if NOT dirty, don't push previous value
	ldy #'!'		; dirty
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
.endproc

;*******************************************************************************
; MEMLINE
; Returns a line containing 8 bytes of the contents of the given address
; along with a text rendering of those 8 bytes.
; IN:
;   - .XY: the address to get the memory rendering of
; OUT:
;   - mem::spare: the rendered memory data
;   - .XY:        the rendered memory data
BYTES_TO_DISPLAY=4
.export __ui_memline
.proc __ui_memline
@src=ra
@col=rc
	stxy @src

	; initialize line to empty (all spaces)
	lda #' '
	ldx #SCREEN_WIDTH-1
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
:	lda #'.'	; use '.' for undisplayable chars

@cont:	ldx @col
	sta mem::spare+17,x	; write the character representation
	pla			; get the byte we're rendering
	jsr util::hextostr	; convert to hex characters
	txa			; get LSB char
	pha			; and save temporarily
	lda @col		; get col*3 (column to draw byte)
	asl
	adc @col
	tax
	pla			; restore LSB char to render
	sta mem::spare+6,x	; store to text buffer
	tya			; get MSB
	sta mem::spare+5,x	; store to text buffer
	ldx @col
	inx
	cpx #BYTES_TO_DISPLAY	; have we drawn all columns?
	bcc @l1			; repeat until we have

	ldx #<mem::spare
	ldy #>mem::spare
	rts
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
; Builds the machine-state view as four ready-to-print rows in mem::linebuffer2
; (at offsets ROW0..ROW3).
;     line XXXXX cyc XX
;     hpos XXXX
;     v1 t1 XXXXX t2 XXXXX
;     v2 t1 XXXXX t2 XXXXX
; LINE is the raster line, CYC the cycle within that line, HPOS the horizontal
; pixel position (4*CYC) and vN tM VIA #N's timer #M.
; OUT:
;   - mem::linebuffer2: the four rows, each SCREEN_WIDTH+... columns wide
.export __ui_machine_state
.proc __ui_machine_state
; row offsets within the buffer
ROW0=0
ROW1=22
ROW2=44
ROW3=66
@buff=mem::linebuffer2
@val=r0			; 16-bit scratch (raster line / HPOS)
@cyc=r7			; cycle within the current raster line (survives div24_16)
	; store templates (labels + spaces for the value slots)
	ldx #(ROW3+22)-1
:	lda @templates,x
	sta @buff,x
	dex
	bpl :-

	; clear any stale register-changed highlight color in the view's rows
	lda prefs::text_color
	ldy #SCREEN_WIDTH-1
@clrcol:
	sta COLMEM_ADDR+(PHYS_COLS*REGISTERS_LINE)+CONTENT_COL,y
	sta COLMEM_ADDR+(PHYS_COLS*(REGISTERS_LINE+1))+CONTENT_COL,y
	sta COLMEM_ADDR+(PHYS_COLS*(REGISTERS_LINE+2))+CONTENT_COL,y
	sta COLMEM_ADDR+(PHYS_COLS*(REGISTERS_LINE+3))+CONTENT_COL,y
	dey
	bpl @clrcol

	; if the stopwatch is invalid (e.g. after a GO), the raster position is
	; unknown; show ? for LINE, CYC, and HPOS
	lda dbg::sw_valid
	bne @line
	lda #'?'
	sta @buff+ROW0+5	; LINE
	sta @buff+ROW0+15	; CYC
	sta @buff+ROW1+5	; HPOS
	jmp @vias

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
	ldy #ROW0+5
	jsr @put

	; write CYC
	ldx @cyc
	ldy #0			; hi byte = 0 (CYC < CYCLES_PER_LINE)
	jsr util::todec
	ldy #ROW0+15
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
	ldy #ROW1+5
	jsr @put

	; VIA #1 timer 1
@vias:	ldx sim::via1+VIA_T1CL
	ldy sim::via1+VIA_T1CH
	jsr util::todec
	ldy #ROW2+6
	jsr @put

	; VIA #1 timer 2
	ldx sim::via1+VIA_T2CL
	ldy sim::via1+VIA_T2CH
	jsr util::todec
	ldy #ROW2+15
	jsr @put

	; VIA #2 timer 1
	ldx sim::via2+VIA_T1CL
	ldy sim::via2+VIA_T1CH
	jsr util::todec
	ldy #ROW3+6
	jsr @put

	; VIA #2 timer 2
	ldx sim::via2+VIA_T2CL
	ldy sim::via2+VIA_T2CH
	jsr util::todec
	ldy #ROW3+15
	jsr @put

	ldxy #@buff
	rts

;-------------------------------------------------------------------------------
; copy the 0-terminated decimal string in mem::spare to @buff at the offset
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

;-------------------------------------------------------------------------------
; row templates: labels in place, spaces where the values are poked in.
; each row is exactly 22 (LINESIZE) columns wide.
@templates:
; row 0: "line" + LINE @5 + "cyc" + CYC @15
.byte "line"
.res 7, ' '
.byte "cyc"
.res 8, ' '

; row 1: "hpos" + HPOS @5
.byte "hpos"
.res 18, ' '

; row 2: "v1 t1" + V1T1 @6 + "t2" + V1T2 @15
.byte "v1 t1"
.res 7, ' '
.byte "t2"
.res 8, ' '

; row 3: "v2 t1" + V2T1 @6 + "t2" + V2T2 @15
.byte "v2 t1"
.res 7, ' '
.byte "t2"
.res 8, ' '
.endproc
