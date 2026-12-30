;*******************************************************************************
; MONITORCMD.ASM
; This file contains the code for handling commands in the monitor (TUI)
; interface.
;*******************************************************************************

.include "asm.inc"
.include "asmflags.inc"
.include "image.inc"
.include "kernal.inc"
.macpack longbranch
.include "breakpoints.inc"
.include "ctx.inc"
.include "config.inc"
.include "monitor.inc"
.include "monitorcmd.inc"
.include "object.inc"
.include "cursor.inc"
.include "debug.inc"
.include "debuginfo.inc"
.include "drivemem.inc"
.include "drvdbg.inc"
.include "edit.inc"
.include "errlog.inc"
.include "errors.inc"
.include "expr.inc"
.include "file.inc"
.include "fp.inc"
.include "flags.inc"
.include "labels.inc"
.include "layout.inc"
.include "line.inc"
.include "macro.inc"
.include "macros.inc"
.include "memory.inc"
.include "memview.inc"
.include "runtime.inc"
.include "screen.inc"
.include "sim6502.inc"
.include "string.inc"
.include "strings.inc"
.include "text.inc"
.include "ui.inc"
.include "util.inc"
.include "vmem.inc"
.include "watches.inc"
.include "target.inc"
.include "zeropage.inc"

.include "ram.inc"

.ifdef vic20
.include "vic20/flash.inc"
.endif

MEM_FORMAT_DEFAULT = $00
MEM_FORMAT_FLOAT   = $01

.segment "CONSOLE_VARS"

.export __dbgcmd_default_addr
__dbgcmd_default_addr: .res 3	; default start address for command

; buffer for the byte lists parsed by parse_exprs (used by f and h)
MAX_EXPR_LIST = 32
exprlist: .res MAX_EXPR_LIST

.export __dbgcmd_memory_mode
__dbgcmd_memory_mode:

memory_mode: .byte MON_MODE_VIRTUAL
default_addr: .byte $00	; flag that default range size is being used
addr_hi:      .byte $00	; high bytes for monitor address arguments
stop_hi:      .byte $00
target_hi:    .byte $00
count_hi:     .byte $00
access_hi:    .byte $00	; high byte for vmem_load / vmem_store
mem_limit:    .res 3	; exclusive end of the selected address space

assembly_pc:              .word 0
assembly_invocation_num:  .word 0
assembly_context:         .byte 0

row_bytes:      .byte $00	; bytes per memory display row
memformat_type: .byte MEM_FORMAT_DEFAULT
labels_off:     .byte 0		; !0 if disassembly doesn't show label lines

;*******************************************************************************
; INCADDR
; Increments a monitor address consisting of a low word and a separate high byte.
.macro incaddr addr, high
.local @done
	incw addr
	bne @done
	inc high
@done:
.endmacro

;*******************************************************************************
; DECADDR
; decrements a monitor address consisting of a low word and a separate high byte
.macro decaddr addr, high
.local @word
	lda addr
	ora addr+1
	bne @word
	dec high
@word:	decw addr
.endmacro

;*******************************************************************************
; CMPADDR
; Compares two monitor addresses, returning the same flags as CMPW.
.macro cmpaddr addr, high, other, otherhigh
.local @done
	lda high
	cmp otherhigh
	bne @done
	ldxy addr
	cmpw other
@done:
.endmacro

BANKED_SEG "CONSOLE", FINAL_BANK_MONITOR

;*******************************************************************************
; DBGCMD RUN
; Handles the given debug command input. The given string is parsed and handled.
; This can be used to add/remove watches, breakpoints, etc.
; IN:
;  - .XY: the command to handle
; OUT:
;  - .C: set if the command wasn't understood or couldn't be executed
.export __dbgcmd_run
.proc __dbgcmd_run
@cnt=r0
	stxy zp::line

	ldy #$00
	ldx #$00
	sty @cnt
	sty mon::rows_printed	; init count of rows output

	; discard drive memory read by the previous command
	CALL FINAL_BANK_DRIVEMEM, drivemem::reset
	ldy #$00
	ldx #$00

	; '@' sends the rest of the line to the drive's command channel
	lda (zp::line),y
	cmp #'@'
	jeq dos

	; eat whitespace to get to the command
@l0:	lda (zp::line),y
	beq @cmdfound
	jsr is_whitespace
	beq @cmdfound

	; check if command matches one in the command list
	cmp #$61		; fold command letters, preserve punctuation
	bcc @l1
	and #$df
@l1:	cmp commands,x
	bne @next
	iny
	inx
	bne @l0

@next:	; command didn't match, move .X to index of next one to check
	ldy #$00
:	lda commands,x
	inx
	cmp #$00
	bne :-

	inc @cnt
	lda @cnt
	cmp #num_commands
	bne @l0
@err:	RETURN_ERR ERR_INVALID_COMMAND

@cmdfound:
	lda commands,x	; check if end of command
	bne @next	; if not 0, we're not actually done checking commands

	tya
	clc
	adc zp::line
	sta zp::line
	bcc :+
	inc zp::line+1

:	jsr process_ws
@run:	ldx @cnt

	; in DRIVE mode, drvdbg handles the first NUM_DRIVE_CMDS commands
	lda memory_mode
	cmp #MON_MODE_DRIVE
	bne @host
	cpx #NUM_DRIVE_CMDS
	txa			; .A = DRV_CMD_* ID
	jcc drive_cmd

@host:	lda commandslo,x
	sta zp::jmpvec
	lda commandshi,x
	sta zp::jmpvec+1
	jmp (zp::jmpvec)
.endproc

;*******************************************************************************
; ADD WATCH LOAD
; wal <expression> [, expression]
; Prompts for a start address and (optional) stop address and adds a watch
; at that location
; The set watch will only trigger when the watched value is read from
; IN:
;  - .XY: the parameters for the command
.proc add_watch_load
	lda #WATCH_LOAD
	bne add_watch_mode	; branch always
.endproc

;*******************************************************************************
; ADD WATCH STORE
; was <expression> [, expression]
; Prompts for a start address and (optional) stop address and adds a watch
; at that location
; The set watch will only trigger when the watched value is written to
; IN:
;  - .XY: the parameters for the command
.proc add_watch_store
	lda #WATCH_STORE
	bne add_watch_mode	; branch always
.endproc

;*******************************************************************************
; ADD WATCH
; wa <expression> [, expression]
; Prompts for a start address and (optional) stop address and adds a watch
; at that location
; IN:
;  - .XY: the parameters for the command
.proc add_watch
	lda #WATCH_LOAD|WATCH_STORE
	; fall through to add_watch_mode
.endproc

;*******************************************************************************
; ADD WATCH MODE
; Common handler for the watch commands
; IN:
;  - .A:  the watch mode (WATCH_LOAD and/or WATCH_STORE)
;  - .XY: the parameters for the command
.proc add_watch_mode
@addr=zp::debuggertmp
@num=zp::debuggertmp+2
	pha					; save the watch mode

	; evaluate the expression to get start address
	jsr eval
	bcs @err
	stxy @addr
	stxy r0

	jsr eat_whitespace
	ldy #$00
	lda (zp::line),y
	beq @set				; no second argument
	cmp #','				; skip the separator (if any)
	bne :+
	incw zp::line
	jsr eat_whitespace

:	; evaluate the 2nd expression (if any) to get stop address
	jsr eval
	bcs @err
	stxy r0

@set:	lda watch::num
	sta @num
	ldxy @addr
	pla					; restore the watch mode
	CALLMAIN watch::add		; add the watch
	bcc :+
	RETURN_ERR ERR_TOO_MANY_WATCHES
:	; watch::add succeeds without adding when the exact range exists.
	lda watch::num
	cmp @num
	bne :+
	RETURN_ERR ERR_WATCH_EXISTS
:	RETURN_OK

@err:	tax					; save error code
	pla					; clean up saved watch mode
	txa					; restore error code
	sec
	rts
.endproc

;*******************************************************************************
; LIST WATCHES
; w
; Lists all active watches
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc list_watches
@cnt=zp::tmp13
@num=zp::tmp14
	lda #$00
	sta @cnt

	CALLMAIN watch::getdata
	stx @num
	cpx #$00
	beq @done

@loop:	lda @cnt
	jsr @print
	bcs @ret
	inc @cnt
	lda @cnt
	cmp @num
	bcc @loop
@done:	RETURN_OK
@ret:	rts

@print:	CALLMAIN ui::render_watch
	jmp mon::puts
.endproc

;*******************************************************************************
; REMOVE WATCH
; wr <id>
; Deletes the watch with the given ID. The ID's can be found by listing watches
; with the w command or going to the watch viewer.
; IN:
;   - zp::line: hexadecimal ID text
; OUT:
;   - .A: error code on invalid ID text
;   - .C: set on invalid ID text
.proc remove_watch
	jsr parse_id
	bcs @done
	txa
	CALLMAIN watch::remove
	clc
@done:	rts
.endproc

;*******************************************************************************
; LIST BREAKPOINTS
; b
; List all breakpoints
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc list_breakpoints
@cnt=zp::debuggertmp
@num=zp::debuggertmp+1
	lda #$00
	sta @cnt

	lda dbg::numbreakpoints
	sta @num
	beq @done

@loop:	lda @cnt
	jsr @print
	bcs @ret
	inc @cnt
	lda @cnt
	cmp @num
	bcc @loop
@done:	RETURN_OK
@ret:	rts

@print:	CALLMAIN ui::render_breakpoint
	jmp mon::puts
.endproc

;*******************************************************************************
; ADD BREAK ADDR
; ba <expr>
; Adds a breakpoint at the given address/expression
; IN:
;  - .XY: the parameters for the command
.proc add_break_addr
@addr=zp::debuggertmp
@line=zp::debuggertmp+2
	; evaluate the expression to get break address
	jsr eval
	bcs @done

	stxy @addr

	; get the line/file for the given address
	CALLMAIN dbgi::addr2line
	bcs @skip_line
	pha			; save file id
	stxy @line
	CALLMAIN dbg::setbrkatline
	bcc :+
	pla			; clean up saved file id
	RETURN_ERR ERR_TOO_MANY_BREAKPOINTS

:	lda @addr
	sta r0
	lda @addr+1
	sta r0+1
	pla			; restore file id
	ldxy @line
	CALLMAIN dbg::brksetaddr
	RETURN_OK

@skip_line:
	; no line number for the address requested
	ldxy @addr
	CALLMAIN dbg::setbrkataddr
	bcc @done				; ok
	RETURN_ERR ERR_TOO_MANY_BREAKPOINTS
@done:	rts
.endproc

;*******************************************************************************
; ADD BREAK LINE
; bl file <expr>
; Adds a breakpoint at the given line/expression
; IN:
;   - zp::line: filename and line expression
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc add_break_line
@fileid=zp::debuggertmp
@line=zp::debuggertmp+1
@addr=zp::debuggertmp+3
	; copy the filename so the command is repeatable
	ldy #$00
@name:	lda (zp::line),y
	beq @named
	jsr is_whitespace
	beq @named
	cpy #MAX_BUFFER_NAME_LEN
	bcc :+
	RETURN_ERR ERR_FILENAME_TOO_LONG

:	sta mem::filename,y
	iny
	bne @name
@named:
	cpy #$00
	bne :+
	RETURN_ERR ERR_NO_FILENAME

:	lda #$00
	sta mem::filename,y
	tya
	clc
	adc zp::line
	sta zp::line
	bcc :+
	inc zp::line+1
:	ldxy #mem::filename
	CALLMAIN dbgi::getfileid
	bcc :+
	RETURN_ERR ERR_FILE_NOT_FOUND
:	sta @fileid
	jsr process_ws
	jsr eval
	bcs @ret
	stxy @line

	; in DRIVE mode, the line's drive address gets a drive breakpoint
	lda memory_mode
	cmp #MON_MODE_DRIVE
	bne @host
	lda @fileid
	CALL FINAL_BANK_DEBUG, dbgi::line2addr_drive
	bcs @ret
	JUMP FINAL_BANK_DRVDBG, drvdbg::add_bp

@host:	; resolve the line to its address
	lda @fileid
	CALLMAIN dbgi::line2addr
	bcs @ret
	stxy @addr
	ldxy @line
	lda @fileid
	CALLMAIN dbg::setbrkatline
	bcc :+
	RETURN_ERR ERR_TOO_MANY_BREAKPOINTS

:	ldxy @addr
	stxy r0
	ldxy @line
	lda @fileid
	CALLMAIN dbg::brksetaddr
	clc
@ret:	rts
.endproc

;*******************************************************************************
; REMOVE BREAK
; br <id>
; Deletes the breakpoint with the given ID. The IDs can be found by listing
; breakpoints (b) or going to the breakpoint viewer
; IN:
;   - zp::line: hexadecimal ID text
; OUT:
;   - .A: error code on invalid ID text
;   - .C: set on invalid ID text
.proc remove_break
	jsr parse_id
	bcs @done

	; .X is the ID to remove
	CALLMAIN dbg::removebreakpointbyid
	clc
@done:	rts
.endproc

;*******************************************************************************
; PARSE ID
; Parses a hexadecimal ID; may have an optional '$' prefix
; IN:
;   - zp::line: ID text
; OUT:
;   - .X: parsed ID
;   - .A: error code on failure
;   - .C: set on error
.proc parse_id
@id=r0
@digits=r1
@digit=r2
	jsr eat_whitespace
	lda #$00
	sta @id
	sta @digits
	lda (zp::line),y
	cmp #'$'
	bne @next
	incw zp::line

@next:	lda (zp::line),y
	beq @end
	jsr is_whitespace
	beq @end
	CALLMAIN util::chtohex
	bcs @bad
	sta @digit
	lda @id
	and #$f0
	beq :+
	RETURN_ERR ERR_OVERSIZED_OPERAND

:	lda @id
	asl
	asl
	asl
	asl
	ora @digit
	sta @id
	inc @digits
	incw zp::line
	jmp @next

@end:	lda @digits
	bne :+
	RETURN_ERR ERR_VALUE_EXPECTED

:	jsr eat_whitespace
	lda (zp::line),y
	bne @bad
	ldx @id
	RETURN_OK

@bad:	RETURN_ERR ERR_UNEXPECTED_CHAR
.endproc

;*******************************************************************************
; POKE
; p <address> <value>
; Sets the given address to the provided value
; IN:
;  - .XY: the parameters for the command
.proc poke
@addr=zp::debuggertmp
	jsr eval_address
	bcs @ret
	stxy @addr
	lda expr::value+2
	sta access_hi

	jsr eat_whitespace

	; get the byte value
	jsr eval
	bcs @ret
	cmp #$02
	bcc :+
	RETURN_ERR ERR_OVERSIZED_OPERAND

:	txa
	ldxy @addr
	jsr vmem_store
@ret:	rts
.endproc

;*******************************************************************************
; FILL
; f <start> <stop> a [, b, c, ...]
; Fills the range between the two addresses/expressions with the given fill
; list.  The given list is repeated in memory from the start address until the
; stop address is reached
; IN:
;  - .XY: the parameters for the command
.proc fill
@start   = zp::debuggertmp
@stop    = zp::debuggertmp+2
@listlen = zp::debuggertmp+4
@list    = exprlist
@i       = zp::debuggertmp+5
	jsr get_range
	bcs @ret

	jsr parse_exprs		; parse the list of values to fill
	bcs @ret
	lda #$00
	sta @i
	beq @chk		; branch to check if start == stop on 1st iter
@fill:	lda addr_hi
	sta access_hi
	lda mon::int
	bne @done		; SIGINT, quit
	ldx @i
	lda @list,x
	ldxy @start
	jsr vmem_store
	bcs @ret
	ldx @i
	inx
	cpx @listlen
	bcc :+
	ldx #$00
:	stx @i
	incaddr @start, addr_hi
@chk:	cmpaddr @start, addr_hi, @stop, stop_hi
	bne @fill
@done:	clc		; OK
@ret:	rts
.endproc

;*******************************************************************************
; PARSE EXPRS
; Parses as many expressions as the contents of the line contain and joins them
; into a list of bytes.
; Returns the list
; IN:
;  - zp::line: the line to parse
; OUT:
;  - .A:               the number of values extracted
;  - .C:               set if an error occurred during parsing
;  - zp::debuggertmp+4 the length of the byte array created
;  - exprlist:         the list of values that were read
.proc parse_exprs
@listlen = zp::debuggertmp+4
@list    = exprlist
	lda #$00
	sta @listlen

@l0:	lda @listlen
	cmp #MAX_EXPR_LIST-1	; room for (up to) 2 more bytes?
	bcc :+
	RETURN_ERR ERR_LINE_TOO_LONG

:	jsr eval
	bcs @ret

	cmp #$02		; was expression 2 bytes?
	tya
	ldy @listlen
	bcc :+			; if < 2 bytes, only store LSB
	sta @list+1,y		; store MSB of the expression as a fill val
	inc @listlen
:	txa			; store LSB of expression as fill val
	sta @list,y
	inc @listlen
	jsr eat_whitespace
	lda (zp::line),y
	beq @ok
	cmp #','
	bne @l0

	incw zp::line		; if comma found, get another value
	jsr eat_whitespace
	jmp @l0

@ok:	clc			; OK
@ret:	rts
.endproc

;*******************************************************************************
; DOS
; @ [command]
; Sends the command (if given) to the drive's command channel and prints the
; drive's status, wrapped to the width of the monitor
; IN:
;   - zp::line: the '@' that begins the command
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc dos
@pos=zp::debuggertmp
@end=zp::debuggertmp+1
	incw zp::line		; skip '@'
	jsr eat_whitespace
	jsr mon::begin_io
	ldxy zp::line
	CALL FINAL_BANK_DRIVEMEM, drivemem::dos
	bcs @ret

	ldx #$00
@row:	stx @pos

	; find the end of the row (end of status or LINESIZE characters)
	ldy #LINESIZE
:	lda mem::linebuffer,x
	beq @last
	inx
	dey
	bne :-
	lda mem::linebuffer,x
	beq @last

	; terminate the row, print it, and restore the character after it
	stx @end
	pha
	lda #$00
	sta mem::linebuffer,x
	jsr @last
	ldx @end
	pla
	sta mem::linebuffer,x
	bcc @row
@ret:	rts

@last:	ldx @pos
	ldy #>mem::linebuffer	; line buffer is page-aligned
	jmp mon::puts
.endproc

;*******************************************************************************
; PRINT WORD
; Prints the given 16 bit value to the console in hex
; IN:
;  - .XY: the value to print
.proc print_word
@buff=zp::debuggertmp
	tya
	pha
	txa
	jsr hextostr
	stx @buff+4
	sty @buff+3
	pla
	jsr hextostr
	stx @buff+2
	sty @buff+1
	lda #'$'
	sta @buff
	lda #$00
	sta @buff+5		; 0 terminate the buffer
	ldxy #@buff
	jmp mon::puts
.endproc

;*******************************************************************************
; ? <expression>: show a numeric value without interpreting it as an address.
; IN:
;   - zp::line: expression text
; OUT:
;   - .C: set and .A: error code on evaluation or output failure
.proc evaluate_value
	CALL FINAL_BANK_EXPR, expr::eval_wide
	bcs @ret
	lda expr::kind
	cmp #VAL_FLOAT
	bne @integer
	CALL FINAL_BANK_EXPR, expr::float_format
	bcs @ret
	ldxy #expr::floatstr
	jmp mon::puts
@integer:
	lda expr::value+2
	bne @wide
	jsr is_extended_mode
	beq @wide
	ldxy expr::value
	jmp print_word

@wide:	jmp print_value
@ret:	rts
.endproc

;*******************************************************************************
; COMPARE
; c <expr> <expr> <expr>
; Compares the given number of bytes at the two given memory addresses and
; displays any disparities.
; Example:
;  `c $100 $200 $5`
; Will show the differences between the 5 bytes in [$100, $105) and [$200, $205)
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc compare
@block0 = zp::debuggertmp
@block1 = zp::debuggertmp+2
@num = zp::debuggertmp+4
@tmp = zp::debuggertmp+6
	; get the start of one of the blocks to compare
	jsr eval_address
	stxy @block0
	jcs @done
	lda expr::value+2
	sta addr_hi
	jsr process_ws

	; get the start of the other block to compare
	jsr eval_address
	stxy @block1
	jcs @done
	lda expr::value+2
	sta target_hi
	jsr process_ws

	; get the number of bytes to compare
	jsr eval_address
	bcs @done
	stxy @num
	lda expr::value+2
	sta count_hi
	jsr check_compare
	bcs @done
	txa
	ora @num+1
	ora count_hi
	beq @done		; if comparing 0 bytes, we're done

@l0:	lda mon::int
	bne @ok		; SIGINT, quit
	lda addr_hi
	sta access_hi
	ldxy @block0
	jsr vmem_load	; get a byte from block 0
	bcs @done
	sta @tmp
	lda target_hi
	sta access_hi
	ldxy @block1
	jsr vmem_load	; get a byte from block 1
	bcs @done
	cmp @tmp
	beq @next

	; display the address that had a mismatch
	jsr @display_item
	bcs @done

@next:	incaddr @block0, addr_hi
	incaddr @block1, target_hi
	lda @num
	ora @num+1
	bne :+
	dec count_hi
:	decw @num
	lda @num
	ora @num+1	; decw only sets .Z for the LSB; test all 24 bits
	ora count_hi
	bne @l0
@ok:	clc
@done:	rts

;-------------------------------------------------------------------------------
@display_item:
	; push the value from the other block
	pha

	; push the value from the first block
	lda @tmp
	pha

	; push the address in the other block
	lda @block1
	pha
	lda @block1+1
	pha
	jsr is_extended_mode
	bne :+
	lda target_hi
	pha
:

	; push the address in the first block
	lda @block0
	pha
	lda @block0+1
	pha
	jsr is_extended_mode
	bne :+
	lda addr_hi
	pha
:

	ldxy #@compare_msg
	jsr is_extended_mode
	bne @render

	; copy the image format to shared RAM for the text renderer
	ldx #@compare_image_end-@compare_image_msg-1
:	lda @compare_image_msg,x
	sta mem::spare,x
	dex
	bpl :-
	ldxy #mem::spare
@render:
	RENDER_STR
	jmp mon::puts

;-------------------------------------------------------------------------------
@compare_image_msg: .byte ESCAPE_BYTE, ESCAPE_VALUE, " ", ESCAPE_BYTE
                    .byte ESCAPE_VALUE, " $", ESCAPE_BYTE, " $", ESCAPE_BYTE, 0
@compare_image_end:
.PUSHSEG
.RODATA
@compare_msg: .byte ESCAPE_VALUE, " ", ESCAPE_VALUE, " $", ESCAPE_BYTE
              .byte " $", ESCAPE_BYTE, 0
.POPSEG
.endproc

;*******************************************************************************
; GOTO
; Sets the program counter to the given value (or the current PC if none is
; given) and runs the program.  In drive mode, drvdbg handles this command
; Example:
;  `g $1234`
; IN:
;   - zp::line: the address expression (optional)
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc goto
	lda (zp::line),y
	beq :+				; if no argument given, skip setting PC

	; set the PC to the provided value
	jsr eval
	bcs @done			; if invalid address, break
	stxy sim::pc
:	CALLMAIN run::go

@done:	rts
.endproc

;*******************************************************************************
; DRIVE CMD
; Evaluates the (optional) argument of a command that debugs the drive's
; program and passes the command to drvdbg.  If the program stopped, the
; instruction it stopped at is shown
; IN:
;   - .A:       command's DRV_CMD_* ID
;   - zp::line: command's argument (optional)
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc drive_cmd
@val=zp::debuggertmp
	pha
	ldy #$00
	lda (zp::line),y
	beq @noarg

	pla
	pha
	cmp #DRV_CMD_DEBUG
	bne @eval

	; "debug page [page]" shows or sets the RAM debugger's page
	ldx #word_page-words
	jsr skip_word
	bcs @word
	pla
	lda #DRV_CMD_PAGE
	pha
	lda (zp::line),y
	beq @noarg
	bne @eval		; branch always

	; other "debug" arguments are words: pass the address of their text
@word:	ldxy zp::line
	pla
	ora #DRV_CMD_ARG
	bne @call		; branch always

	; evaluate the argument and make sure nothing follows it
@eval:	jsr eval
	bcs @pop
	stxy @val
	jsr eat_whitespace
	lda (zp::line),y
	bne @bad
	ldxy @val
	pla
	ora #DRV_CMD_ARG
	bne @call		; branch always

@noarg:	pla
@call:	CALL FINAL_BANK_DRVDBG, drvdbg::command
	bcs @ret
	ora #$00
	beq @ret		; .C clear

	; follow the PC in the source view
	stxy __dbgcmd_default_addr
	jsr mon::update_drive_view
	bcs @ret

	; show the instruction at the PC (now the default address)
	lda #$00
	sta __dbgcmd_default_addr+2
	lda #$01
	jmp disasm_n

@bad:	lda #ERR_UNEXPECTED_CHAR
	sec
@pop:	tax
	pla
	txa
@ret:	rts
.endproc

;*******************************************************************************
; SKIP WORD
; Checks if the text at zp::line begins with the given word (in any case)
; and, if so, moves zp::line past it and the whitespace that follows it
; IN:
;   - .X:       offset of the 0-terminated word in words
;   - zp::line: the text to check
; OUT:
;   - zp::line: the text after the word and its whitespace (if it matched)
;   - .Y:       0
;   - .C:       set if the text doesn't begin with the word
.proc skip_word
	ldy #$00
@l0:	lda words,x
	beq @end
	lda (zp::line),y
	cmp #$61		; fold lowercase letters to uppercase
	bcc :+
	and #$df
:	cmp words,x
	bne @no
	inx
	iny
	bne @l0

	; the word must end the text or be followed by whitespace
@end:	lda (zp::line),y
	beq @yes
	jsr is_whitespace
	bne @no

	; move past the word and the whitespace after it
@yes:	tya
	clc
	adc zp::line
	sta zp::line
	bcc :+
	inc zp::line+1
:	clc
	jmp eat_whitespace

@no:	ldy #$00
	sec
	rts
.endproc

;*******************************************************************************
; WORDS
; Words matched by SKIP WORD
words:
word_page: .byte "page",0
word_on:   .byte "on",0
word_off:  .byte "off",0

;*******************************************************************************
; LABEL LINES
; labels [on|off]
; Shows whether disassembly shows label lines, or turns them on or off
; IN:
;   - zp::line: "on", "off", or nothing
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc label_lines
@buf=mem::linebuffer2
	ldy #$00
	lda (zp::line),y
	beq @show

	; get the new setting (0: on, 1: off)
	ldx #word_on-words
	jsr skip_word
	ldx #$00
	bcc @set
	ldx #word_off-words
	jsr skip_word
	bcs @bad
	ldx #$01

@set:	lda (zp::line),y
	bne @bad		; nothing may follow the word
	stx labels_off
	RETURN_OK
@bad:	RETURN_ERR ERR_UNEXPECTED_CHAR

	; copy "labels on" or "labels off" to RAM and print it
@show:	ldx #$00
	lda labels_off
	beq :+
	ldx #@off-@on
:	ldy #$00
@l0:	lda @on,x
	sta @buf,y
	inx
	iny
	cmp #$00
	bne @l0
	ldxy #@buf
	jmp mon::puts

@on:	.byte "labels on",0
@off:	.byte "labels off",0
.endproc

;*******************************************************************************
; SHOW LABEL
; Shows "<label>:" if a label is at the given address and label lines are on
; ("labels on").  In DRIVE mode, only labels defined in drive code (inside
; .DRIVE blocks) are shown; in VIRTUAL mode, only labels defined outside of it
; IN:
;   - .XY: the address
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc show_label
@id=zp::debuggertmp+4
@addr=zp::debuggertmp+6
@name=lbl::namebuffer
	lda labels_off
	bne @none		; label lines are turned off
	lda memory_mode
	cmp #MON_MODE_EXTENDED
	beq @none
	iszero lbl::num
	beq @none		; no symbols
	stxy @addr

	; check each label at the address (n on the stack) for one in the
	; mode's code
	lda #$00
@l0:	pha
	ldxy @addr
	CALLMAIN lbl::by_addr_nth
	bcs @pop		; no more labels at exactly this address
	stxy @id
	CALLMAIN lbl::get_line
	CALL FINAL_BANK_DEBUG, dbgi::drive_has_line
	pla
	tax
	lda memory_mode
	bcs @host
	cmp #MON_MODE_DRIVE	; drive code's labels are shown in DRIVE mode
	beq @show
	bne @next		; branch always
@host:	cmp #MON_MODE_VIRTUAL	; host code's labels are shown in VIRTUAL mode
	beq @show
@next:	inx
	txa
	bne @l0
	beq @none		; branch always

	; "<label>:"
@show:	ldxy #@name
	stxy r0
	ldxy @id
	CALLMAIN lbl::getname
	lda #':'
	sta @name,y
	lda #$00
	sta @name+1,y
	ldxy #@name
	jmp mon::puts

@pop:	pla
@none:	clc
	rts
.endproc

;*******************************************************************************
; DRIVE ONLY
; Handles a command that only exists in DRIVE mode
; OUT:
;   - .A: error code
;   - .C: set
.proc drive_only
	RETURN_ERR ERR_INVALID_COMMAND
.endproc

;*******************************************************************************
; MOVE
; copies [start, end) to destination, preserving bytes when the ranges overlap
; IN:
;   - zp::line: start, exclusive end and destination expressions
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc move
@start = zp::debuggertmp
@end = zp::debuggertmp+2
@target = zp::debuggertmp+4
	jsr get_range
	jcs @ret

	; validate destination and retain its exclusive end in expr::value
	jsr eval_address
	stxy @target
	jcs @ret
	lda expr::value+2
	sta target_hi
	jsr check_move
	jcs @ret

	cmpaddr @start, addr_hi, @end, stop_hi
	jeq @done

	; copy backward when source < destination < end
	cmpaddr @start, addr_hi, @target, target_hi
	bcs @forward
	cmpaddr @target, target_hi, @end, stop_hi
	bcs @forward

	ldxy expr::value
	stxy @target
	lda expr::value+2
	sta target_hi
@backward:
	lda mon::int
	bne @done
	decaddr @end, stop_hi
	decaddr @target, target_hi
	lda stop_hi
	ldxy @end
	jsr @copy
	bcs @ret
	cmpaddr @start, addr_hi, @end, stop_hi
	bne @backward
	beq @done

@forward:
	lda mon::int
	bne @done
	lda addr_hi
	ldxy @start
	jsr @copy
	bcs @ret
	incaddr @target, target_hi
	incaddr @start, addr_hi
	cmpaddr @start, addr_hi, @end, stop_hi
	bne @forward
@done:	clc
@ret:	rts

;-------------------------------------------------------------------------------
; copy the byte at .A:.XY to the current destination
@copy:	sta access_hi
	jsr vmem_load
	bcs @ret
	pha
	lda target_hi
	sta access_hi
	pla
	ldxy @target
	jmp vmem_store
.endproc

;*******************************************************************************
; HUNT
; h <addr> <val1> <val2> ...
; Hunts for the given value(s) starting at the given address.  Does not wrap
; past $FFFF.
; Example:
;  `h $1000 1 2 3`
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc hunt
@start   = zp::debuggertmp
@i       = zp::debuggertmp+2
@listlen = zp::debuggertmp+4
@list    = exprlist
	; get the start address
	jsr eval_address
	stxy @start
	bcs @ret
	lda expr::value+2
	sta addr_hi
	jsr eat_whitespace

	jsr parse_exprs		; get the values to hunt for
	bcs @ret		; propagate parse errors

	lda #$00
	sta @i
@l0:	cmpaddr @start, addr_hi, mem_limit, mem_limit+2
	jcs @done
	lda mon::int
	bne @done		; SIGINT, quit
	lda addr_hi
	sta access_hi
	ldxy @start
	jsr vmem_load
	bcs @ret
	ldx @i
	cmp @list,x
	beq @match

	; mismatch: rewind so the search restarts one byte after the
	; position where the partial match began
	lda @start
	sec
	sbc @i
	sta @start
	lda @start+1
	sbc #$00
	sta @start+1
	lda addr_hi
	sbc #$00
	sta addr_hi
	lda #$00
	sta @i
	beq @next		; branch always

@match:	inc @i
	; if i >= listlen, we found all the values we were looking for
	lda @i
	cmp @listlen
	bcs @found

@next:	; start++
	incaddr @start, addr_hi
	jmp @l0
@ret:	rts

@found:	; subtract @listlen-1 to get HUNT address
	lda @start
	; sec
	sbc @listlen
	tax
	lda @start+1
	sbc #$00
	tay
	lda addr_hi
	sbc #$00
	sta access_hi
	inx
	bne :+
	iny
	bne :+
	inc access_hi
:	jsr is_extended_mode
	bne @word
	lda access_hi
	jmp print_long
@word:	jmp print_word	; print the address where we found the value

@done:	RETURN_OK
.endproc

;*******************************************************************************
; REGISTERS
; Displays the current contents of the registers.
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.export __dbgcmd_regs
.proc __dbgcmd_regs
	ldxy #strings::debug_registers
	RENDER_STR
	jsr mon::puts
	bcs @ret

	CALLMAIN ui::regs_contents
.ifdef hard8x8
	; break register contents line before the flags
	lda #$00
	sta mem::linebuffer2+16
.endif

	RENDER_STR
	jsr mon::puts
	bcs @ret

.ifdef hard8x8
	ldxy #strings::debug_registers2
	RENDER_STR
	jsr mon::puts
	bcs @ret

	CALLMAIN ui::regs_contents
	txa
	clc
	adc #17
	tax
	bcc :+
	iny
:	jsr mon::puts
	bcs @ret
.endif

	ldxy sim::pc
	lda memory_mode
	bne :+
	stxy __dbgcmd_default_addr
	lda #$00
	sta __dbgcmd_default_addr+2
:	RETURN_OK
@ret:	rts
.endproc

;*******************************************************************************
; DISASM
; Disassembles from the given expression
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc disasm
	; default stop address is start address + $10
	lda #$10
	; fall through to disasm_n
.endproc

;*******************************************************************************
; DISASM N
; Disassembles from the given expression, or the given number of bytes
; from the default address if no expression is given
; IN:
;   - .A:       the default number of bytes to disassemble
;   - zp::line: the address range (optional)
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc disasm_n
@addr=zp::debuggertmp
@stopaddr=zp::debuggertmp+2
@buff=mem::spare+40
	tax
	jsr is_extended_mode
	bne :+
	RETURN_ERR ERR_INVALID_COMMAND
:	txa
	jsr get_range_or_default
	jcs @ret

@l0:	cmpaddr @addr, addr_hi, @stopaddr, stop_hi
	bcs @done
	lda #$01
	jsr check_stop
	bcs @done

	lda mon::int
	bne @done			; SIGINT, quit
	ldxy @addr
	jsr show_label
	bcs @ret
	jsr load_instruction
	bcs @ret
	ldxy #@buff
	stxy r0
	ldxy @addr
	stxy ra
	lda #$00			; disassemble to string
	CALL FINAL_BANK_ASM, asm::disassemble_op
	bcc @ok

	; if invalid, just draw a literal byte value
	jsr @drawbyte
	jmp @next

@ok:	jsr @drawline
@next:	bcs @ret
	cmpaddr @addr, addr_hi, @stopaddr, stop_hi
	bcc @l0

@done:	lda addr_hi
	beq :+
	; stop at the end of virtual memory if the instruction crossed it
	lda #$00
	sta @addr
	sta @addr+1
:	ldxy @addr
	stxy __dbgcmd_default_addr
	lda addr_hi
	sta __dbgcmd_default_addr+2
	clc
@ret:	rts

;-------------------------------------------------------------------------------
@drawbyte:
	; unknown instruction
	lda asm::opcode
	pha

	; if outputting to file, don't render addresses
	lda mon::outfile
	beq @db_with_addr
	incaddr @addr, addr_hi		; move past the byte we rendered
	ldxy #@byte_msg_no_addr
	RENDER_STR
	jmp mon::puts

;-------------------------------------------------------------------------------
@db_with_addr:
	; push the address
	lda @addr
	pha
	lda @addr+1
	pha

	incaddr @addr, addr_hi
	ldxy #@byte_msg
	RENDER_STR
	jmp mon::puts

;-------------------------------------------------------------------------------
@drawline:
	tax		; save instruction size

	; if outputting to file, don't render addresses
	lda mon::outfile
	beq @with_addr

	; update the address pointer
	txa		; get size of instruction
	clc
	adc @addr
	sta @addr
	bcc :+
	inc @addr+1
	bne :+
	inc addr_hi

:	ldxy #@buff
	RENDER_STR
	jmp mon::puts	; if address rendering is off, just print

;-------------------------------------------------------------------------------
@with_addr:
	; push the disassembled string
	lda #>@buff
	pha
	lda #<@buff
	pha

	; push the address
	lda @addr
	pha
	lda @addr+1
	pha

	; update the address pointer
	txa		; get size of instruction
	clc
	adc @addr
	sta @addr
	bcc :+
	inc @addr+1
	bne :+
	inc addr_hi

:	ldxy #@disasm_msg
	RENDER_STR
	jmp mon::puts

;-------------------------------------------------------------------------------
.PUSHSEG
.RODATA
@byte_msg:
	.byte "$", ESCAPE_VALUE, " .db $", ESCAPE_BYTE, 0
@byte_msg_no_addr:
	.byte ".db $", ESCAPE_BYTE, 0
@disasm_msg:
	.byte "$", ESCAPE_VALUE, " ", ESCAPE_STRING,0	; <address> <instruction>
.POPSEG
.endproc

;*******************************************************************************
; ASSEMBLE
; assembles instructions, interactive blocks, or a quoted source file
; IN:
;   - zp::line: address expression and instruction or quoted filename
; OUT:
;   - .A: error code on failure
;   - .C: set on failure
.proc assemble
	jsr is_extended_mode
	bne :+
	RETURN_ERR ERR_INVALID_COMMAND
:
@addr=zp::debuggertmp
	; get the address to assemble at
	jsr eval
	jcs @ret		; return if address is invalid expression
	stxy @addr

	jsr process_ws
	lda (zp::line),y
	bne :+
	RETURN_OK		; if no instruction provided, we're done

:	cmp #'"'
	bne @getop
	ldxy @addr
	jmp assemble_file

@getop:	jsr reset_assembly_state
	lda memory_mode		; MON_MODE_VIRTUAL or MON_MODE_DRIVE
	sta asm::to_drive
	lda #$01
	sta edit::assembly_quiet

	CALL FINAL_BANK_CTX, ctx::reset_assembly
	ldxy @addr
	CALLMAIN asm::setpc

@line:	jsr assemble_input
	jcs @done

@nexti:	; prepopulate input buffer with ".A <next address> "
	lda #'$'
	sta mem::linebuffer
	lda #$61			; 'a'
	sta mem::linebuffer+1
	lda #' '
	sta mem::linebuffer+2
	lda #'$'
	sta mem::linebuffer+3
	lda zp::asmresult+1
	jsr hextostr
	sty mem::linebuffer+4
	stx mem::linebuffer+5
	lda zp::asmresult
	jsr hextostr
	sty mem::linebuffer+6
	stx mem::linebuffer+7
	lda #' '
	sta mem::linebuffer+8
	lda #$00
	sta mem::linebuffer+9

	jsr mon::inputrow	; buffer row -> screen row
	sta zp::cury

	ldx #$09
	stx zp::curx
	ldy #$00
	CALLMAIN cur::setmin

	ldxy #mon::getch
	lda #$01
	sta zp::verify
	CALLMAIN edit::gets
	bcc :+
	clc			; cancellation discards unfinished capture
	jmp @done

:	ldxy #mem::linebuffer
	jsr __monitor_puts
	bcs @done
	ldxy #mem::linebuffer+3
	stxy zp::line
	jsr eval
	bcs @done
	stxy @addr

	lda ctx::active			; is a context active?
	beq @address			; if no, continue for direct assembly

	; we're in a context, make sure user did not specify a new assembly
	; address
	cmpw zp::asmresult
	beq @address			; no new address -> continue

	; user specified a new address within a context block -> err
	lda #ERR_INVALID_COMMAND
	sec
	bcs @done			; branch always

@address:
	ldxy @addr
	CALLMAIN asm::setpc
	jsr process_ws
	lda (zp::line),y
	jne @line			; if more input, assemble it
	clc
	lda ctx::active
	beq @done			; context is closed -> done
	lda #ERR_UNCLOSED_CTX
	sec

@done:	php
	pha
	CALL FINAL_BANK_CTX, ctx::reset_assembly
	jsr reset_assembly_state
	pla
	plp
@ret:	rts
.endproc

;*******************************************************************************
; RESET ASSEMBLY STATE
; Reinitializes assembly default state used for monitor commands.
.proc reset_assembly_state
	lda #$00
	sta edit::assembly_quiet
	sta asm::to_drive
	sta asm::mode
	sta zp::gendebuginfo
	lda #SEG_ABS
	sta asm::segment
	lda #TYPE_ABS
	sta asm::segtype
	lda #$02
	sta zp::pass
	lda #$01
	sta zp::verify
	JUMP FINAL_BANK_EXPR, expr::end_on_ws
.endproc

;*******************************************************************************
; ASSEMBLE INPUT
; Assembles the input line or runs both passes of a completed assembly unit
; IN:
;   - zp::line: source text in shared RAM
;   - zp::asmresult: assembly address
; OUT:
;   - .A: error code on failure
;   - .C: set on failure
;   - zp::asmresult: next assembly address
.proc assemble_input
	; copy input to the linebuffer for assembly
	ldy #$00
@copy:	lda (zp::line),y
	sta mem::linebuffer,y
	beq @begin
	iny
	bne @copy

@begin:
	CALLMAIN scr::blank
	ldxy zp::asmresult
	stxy assembly_pc

	lda ctx::active
	sta assembly_context

	; save current invocation value
	CALL FINAL_BANK_MACROS, mac::get_invocation_num
	stxy assembly_invocation_num

	; set assembly state
	lda #$00
	sta zp::verify
	CALL FINAL_BANK_EXPR, expr::end_on_ws
	lda #$01
	sta zp::pass
	lda #(ASM_CTRL_MONITOR_DIRECTIVES|ASM_CTRL_SIZE_ONLY)
	sta asm::control_flags
	lda assembly_context
	cmp #$01
	bne @tokenize
	lda zp::ctx+repctx::type
	cmp #CTX_REPEAT
	bne @tokenize
	; retain this context if the input closes it
	lda asm::control_flags
	ora #ASM_CTRL_NOEXPAND_REPEAT
	sta asm::control_flags

@tokenize:
	jsr assembly_tokenize
	bcs @done

	lda ctx::active		; is context active?
	beq @ordinary		; if not, assemble normally
	lda ctx::open		; is context open?
	bne @ok			; if so, the body is still being captured

	; .endrep retained the outer context for both complete passes
	lda #(ASM_CTRL_MONITOR_DIRECTIVES|ASM_CTRL_SIZE_ONLY)
	sta asm::control_flags
	CALLMAIN asm::replay_repeat
	bcs @rep_done
	jsr assembly_pass2		; setup pass 2
	CALLMAIN asm::replay_repeat	; assemble the .REP block
@rep_done:
	php
	pha
	CALLMAIN asm::release_repeat
	pla
	plp
	jmp @done

@ordinary:
	lda assembly_context
	bne @ok			; .endmac installed its definition once

	jsr assembly_pass2	; setup for second assembly pass
	jsr assembly_tokenize	; perform the second pass
	skb
@ok:	clc
@done:	php
	pha

	CALLMAIN scr::unblank
	lda #$01
	CALL FINAL_BANK_EXPR, expr::end_on_ws

	pla
	plp
	rts
.endproc

;*******************************************************************************
; ASSEMBLY PASS2
; Restores the start address for assembly (e.g. $1000 for "a $1000" and updates
; state for the second pass.
.proc assembly_pass2
	ldxy assembly_invocation_num
	CALL FINAL_BANK_MACROS, mac::set_invocation_num
	ldxy assembly_pc
	CALLMAIN asm::setpc
	lda #$02
	sta zp::pass
	lda #ASM_CTRL_MONITOR_DIRECTIVES
	sta asm::control_flags
	rts
.endproc

;*******************************************************************************
; ASSEMBLY TOKENIZE
; Assembles the given input line for the current pass
; IN:
;   - mem::linebuffer: source text
; OUT:
;   - .A: result type or error code
;   - .C: set on failure
.proc assembly_tokenize
	lda #FINAL_BANK_MAIN
	ldxy #mem::linebuffer
	JUMPMAIN asm::tokenize
.endproc

;*******************************************************************************
; PARSE FILENAME
; Copies the quoted filename at zp::line to mem::filename.  The rest of the
; line must be empty or a comment
; IN:
;   - zp::line: opening quote of the filename
; OUT:
;   - mem::filename: the 0-terminated filename
;   - .A:            error code on failure
;   - .C:            set on error
.proc parse_filename
	ldy #$01		; skip the opening quote

	; read the filename
@name:	lda (zp::line),y
	beq @syntax
	cmp #'"'
	beq @cont
	cpy #MAX_BUFFER_NAME_LEN+1
	bcc :+
	RETURN_ERR ERR_FILENAME_TOO_LONG
:	sta mem::filename-1,y
	iny
	bne @name

@cont:	cpy #$01
	bne :+
	RETURN_ERR ERR_NO_FILENAME

:	lda #$00
	sta mem::filename-1,y	; terminate filename

	; move zp::line past filename
	iny
	tya
	clc
	adc zp::line
	sta zp::line
	bcc :+
	inc zp::line+1

:	; make sure rest of line is empty or comment
	jsr eat_whitespace
	lda (zp::line),y
	beq @ok
	cmp #';'
	beq @ok
@syntax:
	RETURN_ERR ERR_SYNTAX_ERROR
@ok:	RETURN_OK
.endproc

;*******************************************************************************
; ASSEMBLE FILE
; Runs both assembly passes on the contents of the given file, starting at the
; provided address
; IN:
;   - .XY:      base assembly address
;   - zp::line: quoted filename to assemble
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc assemble_file
@addr=zp::debuggertmp
	stxy @addr
	jsr parse_filename
	bcc @asm
	rts

;-------------------------------------------------------------------------------
@asm:	lda memory_mode		; MON_MODE_VIRTUAL or MON_MODE_DRIVE
	sta asm::to_drive
	lda #$01
	sta edit::assembly_quiet
	lda #$00
	sta asm::mode
	sta zp::gendebuginfo
	CALLMAIN run::install_sigint
	CALLMAIN scr::blank

	; make sure file exists
	ldxy #mem::filename
	CALLMAIN file::exists
	bcc :+
	lda #ERR_FAILED_OPEN_INCLUDE
	;sec
	jmp @finish

:	CALLMAIN errlog::reset

	; record debug info for the file (as a unit of its own)
	inc zp::gendebuginfo

	lda #$01		; pass #1
@pass:	CALLMAIN asm::startpass

	; in DRIVE mode, record debug info in the drive's address space
	lda memory_mode
	cmp #MON_MODE_DRIVE
	bne :+
	CALL FINAL_BANK_DEBUG, dbgi::drive_space

:	ldxy @addr
	CALLMAIN asm::setpc

	; use absolute segment (SEG_DRIVE in debug info for DRIVE mode)
	lda #TYPE_ABS
	sta asm::segtype
	lda #SEG_ABS
	sta asm::segment
	CALLMAIN dbgi::set_seg_id

	; in pass 2, begin a debug-info unit for the file
	lda zp::pass
	cmp #$02
	bne @inc
	lda dbgi::file		; save active debug file ID
	pha
	ldxy #mem::filename
	CALLMAIN dbgi::setfile	; .A = global file ID (added if new)
	tax
	pla
	sta dbgi::file		; restore active debug file ID
	txa
	bcs @failed
	ldx #$00		; flags (end_unit sets UNIT_DRIVE)
	CALL FINAL_BANK_DEBUG, dbgi::begin_unit
	bcs @failed

	; assemble the file via the "include" directive handler
@inc:	ldxy #mem::filename
	CALLMAIN asm::include
	bcs @failed
	lda edit::sigint	; check if assembly was interrupted
	bne @cancel		; if so, abort
	lda errlog::asmerrors
	beq :+
	lda #ERR_SYNTAX_ERROR
	bne @failed		; branch always

:	CALLMAIN asm::endpass
	bcs @failed

	lda zp::pass
	cmp #$02
	beq @ok			; if both passes done, continue
	lda #$02		; set pass # to 2
	jmp @pass		; assemble second pass

;-------------------------------------------------------------------------------
@ok:	ldxy zp::asmresult
	stxy __dbgcmd_default_addr
	lda #$00
	sta __dbgcmd_default_addr+2
	clc
	bcc @finish

@cancel:
	lda #$00
@failed:
	; discard unfinished contexts before accepting another monitor command
	pha
	lda #$02
	CALLMAIN asm::startpass
	pla
	cmp #$01		; cancellation returns success without an error
@finish:
	php
	pha

	; end final debug info block (left open on success or failure)
	lda zp::gendebuginfo
	beq :+
	ldxy zp::virtualpc
	CALLMAIN dbgi::endblock

	; close the file's debug-info unit (if one was begun)
:	CALL FINAL_BANK_DEBUG, dbgi::end_unit

	CALLMAIN scr::unblank

	lda #$00
	sta edit::sigint
	jsr reset_assembly_state

	jsr mon::install_nmi	; reinstall monitor NMI handler
	pla
	plp
	rts
.endproc

;*******************************************************************************
; SHOWFLOAT
; Displays memory (as with the MEMORY command), but renders 5 bytes per row
; and displays their corresponding CBM float rendering instead of ASCII
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc showfloat
	lda #FP_SIZE
	sta row_bytes
	lda #MEM_FORMAT_FLOAT
	sta memformat_type
	lda #8*FP_SIZE
	jmp ::showmem::range
.endproc

;*******************************************************************************
; SHOWMEM
; Shows the contents of memory at the target of the given expression
; e.g.
;  `>M $1000 $1020`
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc showmem
	lda #MEM_FORMAT_DEFAULT
	sta memformat_type
	ldx memory_mode
	lda row_widths,x
	sta row_bytes

	lda #8*8		; default to 8 lines (64 bytes)
range:
@addr=zp::debuggertmp
@stop=zp::debuggertmp+2
	jsr get_range_or_default
	jcs @ret

@l0:	cmpaddr @addr, addr_hi, @stop, stop_hi
	bcs @done
	lda #$01
.if ::LINESIZE = 22
	ldx memformat_type
	cpx #MEM_FORMAT_FLOAT
	bne :+
	lda #$02		; signal that next value needs 2 rows to print
:
.endif
	jsr check_stop
	bcs @done
	lda mon::int
	bne @done		; SIGINT, quit
	ldxy @addr
	lda memformat_type
	cmp #MEM_FORMAT_FLOAT	; render line as FLOAT?
	bne :+			; no -> continue for default rendering

	; render the row with CBM float conversion
	jsr float_memline
	bcs @ret
	jmp @print
:
	lda memory_mode
	bne @image
	CALLMAIN ui::memline
	lda #$00
	sta mem::spare+SCREEN_WIDTH	; terminate the fixed-width memory row
	jmp @print
@image:	jsr render_memline
	bcs @ret
@print:	jsr mon::puts
	bcc :+
	ldx mon::outfile		; were we redirecting output?
	bne @ret			; if so, an error occurred there -> exit

:	; move to address for next row
	lda @addr
	clc
	adc row_bytes
	sta @addr
	bcc :+
	inc @addr+1
	bne :+
	inc addr_hi
:	jmp @l0
@done:	lda memory_mode
	beq @virtual
	cmpaddr @addr, addr_hi, @stop, stop_hi
	bcc @save

	ldxy @stop
	stxy @addr
	lda stop_hi
	sta addr_hi
	jmp @save

@virtual:
	; stop at the end of virtual memory if the last row crossed it
	lda addr_hi
	beq @save
	lda #$00
	sta @addr
	sta @addr+1
@save:	ldxy @addr
	stxy __dbgcmd_default_addr
	lda addr_hi
	sta __dbgcmd_default_addr+2
	clc			; OK
@ret:	rts
.endproc

;*******************************************************************************
; QUIT
; Returns to VIRTUAL mode if another mode is selected.  Otherwise quits the
; debugger, returning to the editor
; IN:
;   - zp::line: the command's arguments (must be empty)
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc quit
	; leave EXTENDED/DRIVE mode
	lda memory_mode
	jne enter_virtual

	; quit the debugger
	;lda #$00
	sta dbg::interface
	inc mon::quit		; send QUIT signal
	rts
.endproc

;*******************************************************************************
; STEP
; Steps to the next instruction
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc step
	CALLMAIN dbg::step
	jsr mon::update_pc_view		; follow the PC in the source view
	; print the registers
	jsr __dbgcmd_regs
	bcs @done
	jmp put_instruction
@done:	rts
.endproc

;*******************************************************************************
; STEP_OVER
; Steps over the next instruction.  Subroutines (JSR) are treated as one
; instruction
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc step_over
	CALLMAIN dbg::step_over
	jsr mon::update_pc_view		; follow the PC in the source view
	jsr __dbgcmd_regs
	bcs @done
	jmp put_instruction
@done:	rts
.endproc

;*******************************************************************************
; TRACE
; Starts TRACE'ing the program.
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc trace
	CALLMAIN dbg::trace
	jsr __dbgcmd_regs
	bcs @done
	jmp put_instruction
@done:	rts
.endproc

;*******************************************************************************
; GO
; Continues program execution at the current PC
.proc go
	JUMPMAIN run::go
.endproc

;*******************************************************************************
; BACKTRACE
; Prints the call (JSR) stack (with symbols if possible).
; This is based on the contents of the stack, so any data on the stack may
; result in a bad rendering.
; An optional offset from the stack pointer can be given to adjust the
; stack's start location
; .e.g.
;  `>BT 8`
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc backtrace
@sp=zp::debuggertmp
@offset=zp::debuggertmp+2
@lbl=zp::debuggertmp+2
@addr=zp::debuggertmp+4
@namebuff=lbl::namebuffer
	; check if an offset was given
	ldy #$00
	lda (zp::line),y
	tax
	beq @cont			; no offset specified, continue

	; get the offset
	jsr eval
	bcs @done			; invalid offset expression
	cpy #$01
	bcc :+
@err:	RETURN_ERR ERR_OVERSIZED_OPERAND	; offset must be <$80
:	cpx #$80
	bcs @err

@cont:	stx @offset
	lda sim::reg_sp
	sec			; +1
	adc @offset
	bcs @ok			; start is past $01ff -> nothing to trace
	sta @sp
	lda #>$0100		; MSB of stack base
	sta @sp+1

@l0:	lda mon::int
	bne @done		; SIGINT, quit
	jsr @draw_item		; draw the stack contents for this offset
	bcs @done
	inc @sp			; move to next procedure in the stack
	beq @ok
	inc @sp
	bne @l0
@ok:	clc
@done:	rts

;-------------------------------------------------------------------------------
@draw_item:
	; get the address of the procedure call
	ldxy @sp				; LSB of stack address
	CALLMAIN vmem::load
	sec
	sbc #$02
	php
	sta @addr
	ldxy @sp
	inx					; MSB of stack address
	CALLMAIN vmem::load
	plp
	sbc #$00
	sta @addr+1

	; if there are no symbols, we can't symbolize the frame
	iszero lbl::num
	beq @nosym

	; get the symbol name for this address (if there is one)
	ldxy @addr
	CALLMAIN lbl::by_addr
	cmpw #$ffff
	beq @nosym
	stxy @lbl		; save the id of the label

	; subtract the address we found from the address we were looking for
	CALLMAIN lbl::getaddr
	stxy r0
	ldxy @addr
	sub16 r0
	txa
	pha
	tya
	pha

@label:	lda #>@namebuff
	pha
	sta r0+1
	lda #<@namebuff
	pha
	sta r0
	ldxy @lbl
	CALLMAIN lbl::getname

@push_addr:
	; push the address of the procedure call
	lda @addr
	pha					; push LSB
	lda @addr+1
	pha

	; push the stack pointer
	lda @sp
	pha

	ldxy #@backtrace_msg
	RENDER_STR		; render the message (consumes the pushed args)
	jmp mon::puts

@nosym:	; no symbols exist; push placeholders for the name and offset
	lda #$00
	pha			; offset LSB
	pha			; offset MSB
	lda #>strings::question_marks
	pha
	lda #<strings::question_marks
	pha
	jmp @push_addr

;-------------------------------------------------------------------------------
.PUSHSEG
.RODATA
@backtrace_msg:
	; <stack address> <address> <symbol>+<offset>
	.byte "$", ESCAPE_BYTE, " $", ESCAPE_VALUE, " "
	.byte ESCAPE_STRING, "+$", ESCAPE_VALUE,0
.POPSEG
.endproc

;*******************************************************************************
; STEP OUT
; Continues execution til the current subroutine returns with an RTS
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc step_out
	CALLMAIN dbg::step_out
	jsr mon::update_pc_view		; follow the PC in the source view
	jsr __dbgcmd_regs
	bcs @done
	jmp put_instruction
@done:	rts
.endproc

;*******************************************************************************
; SAVEMEM
; Saves the given memory range to the specified file
; e.g.
;  `>S $1000 $2000 FILE.PRG`
; IN:
;   - zp::line: start address, exclusive end address and filename
; OUT:
;   - .C: set on error, with the error code in .A
.proc savemem
@startaddr=zp::debuggertmp
@stopaddr=zp::debuggertmp+2
@nonempty=zp::debuggertmp+4
	jsr get_range
	bcs @done
	cmpaddr @startaddr, addr_hi, @stopaddr, stop_hi
	bcs @empty

	lda #$01
	bne @range
@empty:	lda #$00
@range:	sta @nonempty

	CALLMAIN scr::blank

	; open the output file for writing
	ldxy zp::line
	CALLMAIN file::open_w
	bcs @err
	pha

	; save the given memory range
	ldx @nonempty
	beq @close
	ldxy @startaddr
	jsr save_range
	bcs @saverr

	; close the file
@close:	pla
	CALLMAIN file::close
	CALLMAIN file::geterr
	bcs @err
	jsr @err				; restore IRQ
	RETURN_OK

@saverr:
	sta @startaddr				; save error code
	pla					; get the file handle
	CALLMAIN file::close			; close the file we opened
	lda @startaddr				; restore error code

@err:	pha					; save error code
	CALLMAIN scr::unblank
	pla
	sec
@done:	rts
.endproc

;*******************************************************************************
; DUMP
; Outputs a dump of the given memory range in a format that can be assembled
; (as .db statements)
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc dump
@addr=zp::debuggertmp
@stop=zp::debuggertmp+2
@cnt=zp::debuggertmp+4
@line=zp::debuggertmp+5
@buff=mem::spare+40
	lda #8*8			; default size of range
	jsr get_range_or_default
	jcs @done

@l0:	cmpaddr @addr, addr_hi, @stop, stop_hi
	jcs @ok
	lda #$01
	jsr check_stop
	jcs @ok

	lda mon::int
	jne @ok				; SIGINT, save continuation address
	ldxy #@buff+4
	stxy @line

	lda #'.'
	sta @buff
	lda #'d'
	sta @buff+1
	lda #'b'
	sta @buff+2
	lda #' '
	sta @buff+3

.if .defined(vic20) .and .defined(hard8x8)
	lda #$04
.else
	lda #$08
.endif
	sta @cnt

@l1:	cmpaddr @addr, addr_hi, @stop, stop_hi
	bcs @cont

	ldy #$00
	lda #'$'
	sta (@line),y

	lda addr_hi
	sta access_hi
	ldxy @addr
	jsr vmem_load
	bcs @done
	jsr hextostr
	tya
	ldy #$01
	sta (@line),y
	iny
	txa
	sta (@line),y
	iny
	lda #','
	sta (@line),y

	incaddr @addr, addr_hi		; on to the next byte

	lda @line
	clc
	adc #$04
	sta @line
	bcc :+
	inc @line+1
:	dec @cnt
	bne @l1

@cont:	decw @line	; delete the last ','
	lda #$00
	tay
	sta (@line),y	; terminate buffer

	ldxy #@buff
	jsr mon::puts
	bcs @done

	cmpaddr @addr, addr_hi, @stop, stop_hi ; @l1 already advanced past row
	bcs :+
	jmp @l0			; next row
:
@ok:	ldxy @addr
	stxy __dbgcmd_default_addr
	lda addr_hi
	sta __dbgcmd_default_addr+2
	clc			; ok
@done:	rts
.endproc

;*******************************************************************************
; NEW
; Reinitializes BASIC in "virtual" (user) memory
.proc new
	lda memory_mode
	beq :+
	RETURN_ERR ERR_INVALID_COMMAND
:
	CALLMAIN run::clr
	RETURN_OK
.endproc

;*******************************************************************************
; CLEAR
; Clears the terminal
.proc clear
	jsr mon::clear
	RETURN_OK
.endproc

;*******************************************************************************
; GET RANGE OR DEFAULT
; Evaluate one-two arguments representing an address range and stores the
; results.
; If no end to the range is provided, returns the start address + the given
; default range size
; IN:
;   - .A: the default size of the range
; OUT:
;   - .C:                set if a (valid) range was not given
;   - zp::debuggertmp:   the start of the range
;   - zp::debuggertmp+2: the end of the range
;   - addr_hi:           high byte of the start address
;   - stop_hi:           high byte of the end address
;   - default_addr:      nonzero if the range size was defaulted
.proc get_range_or_default
@start = zp::debuggertmp
@stop  = zp::debuggertmp+2
@size  = zp::debuggertmp+4
	sta @size
	jsr memory_ready
	jcs @ret

	ldy #$00
	sty default_addr
	lda (zp::line),y
	bne :+

	; line is empty use default start address
	ldxy __dbgcmd_default_addr
	stxy @start
	lda __dbgcmd_default_addr+2
	sta addr_hi
	jmp @default		; jump ahead to compute default stop address

:	; get the start address
	jsr eval_address
	stxy @start
	jcs @ret
	lda expr::value+2
	sta addr_hi

	; are we at the end of the line?
	jsr eat_whitespace
	ldy #$00
	lda (zp::line),y
	bne @cont

@default:
	inc default_addr
	lda @size
	clc
	adc @start
	sta @stop
	sta __dbgcmd_default_addr
	lda @start+1
	adc #$00
	sta @stop+1
	sta __dbgcmd_default_addr+1
	lda addr_hi
	adc #$00
	sta stop_hi
	cmpaddr @stop, stop_hi, mem_limit, mem_limit+2
	bcc :+

	ldxy mem_limit
	stxy @stop
	stxy __dbgcmd_default_addr
	lda mem_limit+2
	sta stop_hi

:	lda stop_hi
	sta __dbgcmd_default_addr+2
	jsr eat_whitespace
	RETURN_OK

@cont:	; get the stop address
	jsr eat_whitespace
	jsr eval_address
	bcs @ret
	stxy @stop
	stxy __dbgcmd_default_addr

	lda expr::value+2
	sta stop_hi
	sta __dbgcmd_default_addr+2
	jsr check_range
	bcs @ret

	jsr eat_whitespace
	clc			; ok
@ret:	rts
.endproc

;*******************************************************************************
; GET RANGE
; Evaluate two arguments representing an address range and stores the results
; OUT:
;   - .C:                set if a (valid) range was not given
;   - zp::debuggertmp:   the start of the range
;   - zp::debuggertmp+2: the end of the range
;   - addr_hi:           high byte of the start
;   - stop_hi:           high byte of the end
.proc get_range
@start=zp::debuggertmp
@stop=zp::debuggertmp+2
	; get the start address
	jsr eval_address
	stxy @start
	bcs @ret
	lda expr::value+2
	sta addr_hi

	; get the stop address
	jsr eat_whitespace
	jsr eval_address
	stxy @stop
	bcs @ret

	lda expr::value+2
	sta stop_hi
	jsr check_range
	bcs @ret

	jsr eat_whitespace
	clc
@ret:	rts
.endproc

;*******************************************************************************
; IS_WHITESPACE
; Checks if the given character is a whitespace character
; IN:
;  - .A: the character to test
; OUT:
;  - .Z: set if if the character in .A is whitespace
.export is_whitespace
.proc is_whitespace
	cmp #$0d	; newline
	beq :+
	cmp #$09	; TAB
	beq :+
	cmp #' '
:	rts
.endproc

;*******************************************************************************
; EAT_WHITESPACE
; Updates zp::line to point past any whitespace.
.proc eat_whitespace
	php
	ldy #$00
@l0:	lda (zp::line),y
	beq @done
	jsr is_whitespace
	bne @done
	incw zp::line
	bne @l0			; branch always

@done:	plp
	rts
.endproc

;*******************************************************************************
; INLINE HELPERS
inline_proc hextostr, util::hextostr

;*******************************************************************************
; PUT INSTRUCTION
; Prints the instruction at the .PC
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc put_instruction
	; disassemble the instruction that we're at now
	ldx sim::pc
	ldy sim::pc+1
	lda #<$100
	sta r0
	lda #>$100
	sta r0+1
	lda #$00		; disassemble to string
	CALLMAIN asm::disassemble

	; print the disassembled instruction of ??? if we couldn't disassemble
	bcc :+
	ldxy #strings::question_marks
	jmp mon::puts_main
:	ldxy #$100
	jmp mon::puts
.endproc

;*******************************************************************************
; SHOW FILES
; Shows all files loaded in the debug info
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc show_files
@cnt=zp::debuggertmp
	lda #$00
	sta @cnt
	cmp dbgi::numfiles
	beq @done
:	lda @cnt
	CALL FINAL_BANK_MAIN, dbgi::get_filename
	bcs @ret
	jsr mon::puts
	bcs @ret
	inc @cnt
	lda @cnt
	cmp dbgi::numfiles
	bne :-
@done:	RETURN_OK
@ret:	rts
.endproc

;*******************************************************************************
; LIST UNITS
; units
; Lists each unit of debug info with its index, file, address range, and
; whether it is the main unit and/or has drive blocks
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc list_units
@cnt=zp::debuggertmp
@col=zp::debuggertmp+1
@flags=zp::debuggertmp+2
@file=zp::debuggertmp+3
@start=zp::debuggertmp+4
@stop=zp::debuggertmp+6
@ustart=r0
@ustop=r2
@src=r0
@buff=mem::spare
	lda #$00
	sta @cnt
	sta @col

@unit:	lda @cnt
	CALL FINAL_BANK_DEBUG, dbgi::get_unit
	jcs @done		; no more units
	sta @file
	stx @flags
	ldxy @ustart
	stxy @start
	ldxy @ustop
	stxy @stop

	; index of the unit
	lda @cnt
	jsr hextostr
	txa
	jsr @putc
	lda #' '
	jsr @putc

	; name of the unit's top-level file
	lda @file
	CALL FINAL_BANK_MAIN, dbgi::get_filename
	bcs @pad
	stxy @src
	ldy #$00
@name:	lda (@src),y
	beq @pad
	jsr @putc
	iny
	bne @name

@pad:
.if ::LINESIZE = 22
	; print the name on its own row and the range below it
	jsr @puts
	bcs @ret
.else
	; pad the name to a fixed-width column
	lda #' '
	jsr @putc
	lda @col
	cmp #2+MAX_BUFFER_NAME_LEN
	bcc @pad
.endif

	; address range ($start-$stop)
	lda #'$'
	jsr @putc
	lda @start+1
	jsr @puthex
	lda @start
	jsr @puthex
	lda #'-'
	jsr @putc
	lda #'$'
	jsr @putc
	lda @stop+1
	jsr @puthex
	lda @stop
	jsr @puthex

	; tag main unit
	lda @flags
	and #UNIT_MAIN
	beq :+
	ldxy #@main
	jsr @putstr

:	; tag unit with drive blocks
	lda @flags
	and #UNIT_DRIVE
	beq :+
	ldxy #@drive
	jsr @putstr

:	jsr @puts
	bcs @ret
	inc @cnt
	jmp @unit

@done:	RETURN_OK
@ret:	rts

;-------------------------------------------------------------------------------
; append .A to the line (dropped past LINESIZE); clobbers .X
@putc:	ldx @col
	cpx #LINESIZE
	bcs :+
	sta @buff,x
	inc @col
:	rts

;-------------------------------------------------------------------------------
; append .A as 2 hex digits to the line
@puthex:
	jsr hextostr
	txa
	pha
	tya
	jsr @putc
	pla
	jmp @putc

;-------------------------------------------------------------------------------
; append the 0-terminated string at .XY to the line
@putstr:
	stxy @src
	ldy #$00
:	lda (@src),y
	beq :+
	jsr @putc
	iny
	bne :-
:	rts

;-------------------------------------------------------------------------------
; print the line and start a new one
@puts:	ldx @col
	lda #$00
	sta @buff,x
	sta @col
	ldxy #@buff
	jmp mon::puts

@main:	.byte " main",0
@drive:	.byte " drive",0
.endproc

;*******************************************************************************
; UNLOAD
; unload <index | "filename">
; Removes the debug info of the unit with the given (hex) index or top-level
; file
; IN:
;   - zp::line: the unit's index or quoted filename
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc unload
	jsr eat_whitespace
	lda (zp::line),y
	cmp #'"'
	beq @name

	; unload by index
	jsr parse_id
	bcs @ret
	txa
	JUMP FINAL_BANK_DEBUG, dbgi::unload_unit

@name:	jsr parse_filename
	bcs @ret

	; look up file's ID (without adding it to the file table)
	ldxy #mem::filename
	CALLMAIN dbgi::getfileid
	bcs @unknown

	; unload the unit for the file
	CALL FINAL_BANK_DEBUG, dbgi::find_unit
	bcs @unknown
	JUMP FINAL_BANK_DEBUG, dbgi::unload_unit

@unknown:
	RETURN_ERR ERR_UNKNOWN_UNIT
@ret:	rts
.endproc

;*******************************************************************************
; EVAL
; evaluates a fully resolved monitor argument using checked word arithmetic
; IN:
;   - zp::line: expression text
; OUT:
;   - .A:       size in bytes on success, or error code on failure
;   - .XY:      evaluated word
;   - .C:       set on error
;   - zp::line: updated to point beyond the parsed expression
.proc eval
MAX_RESULT_BYTES = $02
@result=r0
	; save state used by expression parser that we need to override
	lda zp::verify
	pha
	lda zp::pass
	pha
	lda expr::syntax_only
	pha
	lda asm::mode
	pha

	; temporarily force pass-2 non-verify for evaluation
	lda #$00
	sta zp::verify
	sta expr::syntax_only
	sta asm::mode
	lda #$02
	sta zp::pass		; eval as in pass 2 (require resolved symbols)

	CALLMAIN expr::eval
	sta @result

	; restore saved assembly state
	pla
	sta asm::mode
	pla
	sta expr::syntax_only
	pla
	sta zp::pass
	pla
	sta zp::verify
	lda @result
	bcs @ret

	; require fully resolved result (kind == 0)
	lda expr::kind
	beq :+
	RETURN_ERR ERR_UNRESOLVABLE_LABEL
:	lda @result
	cmp #MAX_RESULT_BYTES+1
	bcc @ret
	RETURN_ERR ERR_OVERSIZED_OPERAND
@ret:	rts
.endproc

;*******************************************************************************
; IS EXTENDED MODE
; Checks if the monitor is in extended mode.  This is the only mode that uses
; 24-bit addresses
; OUT:
;   - .Z: set if the monitor is in extended mode
.proc is_extended_mode
	lda memory_mode
	cmp #MON_MODE_EXTENDED
	rts
.endproc

;*******************************************************************************
; LOAD INSTRUCTION
; Reads the bytes of the instruction at the given address for disassembly
; IN:
;   - zp::debuggertmp: address of the instruction
; OUT:
;   - asm::opcode:         the opcode
;   - asm::disasm_opcode:  the opcode
;   - asm::disasm_operand: the 2 bytes following the opcode
;   - .A:                  error code on failure
;   - .C:                  set on error
.proc load_instruction
@addr=zp::debuggertmp
	lda #$00
	sta access_hi
	ldxy @addr
	jsr vmem_load
	bcs @ret
	sta asm::opcode

	lda #$01
	jsr @load_offset
	bcs @ret
	pha
	lda #$02
	jsr @load_offset
	sta asm::disasm_operand+1
	pla
	bcs @err
	sta asm::disasm_operand
	lda asm::opcode
	sta asm::disasm_opcode
	rts

@err:	lda asm::disasm_operand+1	; restore error code
@ret:	rts

;-------------------------------------------------------------------------------
; load the byte at @addr + .A (wraps at the end of the address space)
@load_offset:
	ldy @addr+1
	clc
	adc @addr
	tax
	bcc :+
	iny
:	jmp vmem_load
.endproc

;*******************************************************************************
; VMEM_LOAD
; Reads a byte from the memory space for the selected mode
; IN:
;  - .XY:       low word of the address
;  - access_hi: high byte of the address
; OUT:
;  - .A: byte read, or error code on failure
;  - .C: set on error
.proc vmem_load
	jsr is_extended_mode
	beq @image
	lda access_hi
	bne @bad
	lda memory_mode
	bne @drive
	CALLMAIN vmem::load
	RETURN_OK

@drive:	; only blank the screen if the serial bus is needed
	CALL FINAL_BANK_DRIVEMEM, drivemem::peek
	bcs :+
	rts
:	jsr mon::begin_io
	JUMP FINAL_BANK_DRIVEMEM, drivemem::load

@image:	stxy image::cursor
	lda access_hi
	sta image::cursor+2
	JUMP FINAL_BANK_LINKER_AUX, image::load
@bad:	RETURN_ERR ERR_FILE_TOO_BIG
.endproc

;*******************************************************************************
; VMEM STORE
; Writes a byte to the memory space for the selected mode
; IN:
;  - .A:        byte to store
;  - .XY:       low word of the address
;  - access_hi: high byte of the address
; OUT:
;  - .A: error code on failure
;  - .C: set on error
.proc vmem_store
	pha
	jsr is_extended_mode
	beq @image
	lda access_hi
	bne @bad
	lda memory_mode
	bne @drive
	pla
	CALLMAIN vmem::store
	RETURN_OK

@drive:	jsr mon::begin_io
	pla
	JUMP FINAL_BANK_DRIVEMEM, drivemem::store

@image:	stxy image::cursor
	lda access_hi
	sta image::cursor+2
	pla
	CALL FINAL_BANK_LINKER_AUX, image::store
	bcs @ret

	; include patches below the original image start in subsequent saves
	cmpaddr image::cursor, image::cursor+2, image::start, image::start+2
	bcs @ok
	ldxy image::cursor
	stxy image::start
	lda image::cursor+2
	sta image::start+2
@ok:	clc
@ret:	rts
@bad:	pla
	RETURN_ERR ERR_FILE_TOO_BIG
.endproc

;*******************************************************************************
; PROCESS_WS
; Calls "line::process_ws" in the MAIN bank
.proc process_ws
	JUMPMAIN line::process_ws
.endproc

;*******************************************************************************
; UPDATE
; Checks the disk for a Monster binary file and opens the flasher confirmation
; if found.
; OUT:
;   - .C: set if no update file was found
.ifdef vic20
.proc flash_update
	ldy #$00
	lda (zp::line),y
	beq :+

	RETURN_ERR ERR_INVALID_COMMAND
:	JUMP FINAL_BANK_FLASH, flash::launch
.endproc
.endif

;*******************************************************************************
; ENTER EXTENDED
; Selects the extended address space (the linked image)
; IN:
;   - zp::line: the command's arguments (must be empty)
; OUT:
;   - .A: error code on failure
;   - .C: set if there is no linked image or arguments were given
.proc enter_extended
	lda image::mode
	cmp #IMAGE_MODE_READY
	beq :+
	RETURN_ERR ERR_NO_LINKED_IMAGE

:	lda #MON_MODE_EXTENDED
	jmp set_mode
.endproc

;*******************************************************************************
; ENTER DRIVE
; Selects the disk drive's memory as the address space.  If a device number
; is given, that drive is accessed.  Otherwise the selected device is used
; IN:
;   - zp::line: the command's arguments (optional device number)
; OUT:
;   - .A: error code on failure
;   - .C: set if the argument is invalid
.proc enter_drive
MIN_DRIVE = 8
MAX_DRIVE = 30
	; no argument: access whatever device is selected (zp::device)
	ldy #$00
	lda (zp::line),y
	beq @set

	; evaluate the device number and make sure it's in range
	jsr eval
	bcs @ret
	cpy #$00
	bne @range
	cpx #MIN_DRIVE
	bcc @range
	cpx #MAX_DRIVE+1
	bcs @range

	; make sure nothing follows the device number
	txa
	pha
	jsr eat_whitespace
	pla
	tax
	lda (zp::line),y
	bne @bad
	txa

@set:	sta drivemem::device
	lda #MON_MODE_DRIVE
	jmp set_mode

@range:	RETURN_ERR ERR_BRANCH_OUT_OF_RANGE
@bad:	RETURN_ERR ERR_INVALID_COMMAND
@ret:	rts
.endproc

;*******************************************************************************
; ENTER VIRTUAL
; Selects the simulated machine's memory as the address space
; IN:
;   - zp::line: the command's arguments (must be empty)
; OUT:
;   - .A: error code on failure
;   - .C: set if arguments were given
.proc enter_virtual
	lda #MON_MODE_VIRTUAL

	; fall through to set_mode
.endproc

;*******************************************************************************
; SET MODE
; Selects the given address space and resets the default address
; IN:
;   - .A:       the MON_MODE_* to select
;   - zp::line: the command's arguments (must be empty)
; OUT:
;   - .A: error code on failure
;   - .C: set if arguments were given
.proc set_mode
	ldy #$00
	tax
	lda (zp::line),y
	beq :+
	RETURN_ERR ERR_INVALID_COMMAND

:	stx memory_mode
	sta __dbgcmd_default_addr
	sta __dbgcmd_default_addr+1
	sta __dbgcmd_default_addr+2
	RETURN_OK
.endproc

;*******************************************************************************
; EVAL ADDRESS
; Evaluates an address in the selected memory space.
; IN:
;   - zp::line: expression to evaluate
; OUT:
;   - .XY:           low word
;   - expr::value+2: high byte
;   - .C:            set if the expression is invalid or exceeds the space's capacity
.proc eval_address
	jsr memory_ready
	bcs @ret
	jsr eat_whitespace
	CALL FINAL_BANK_EXPR, expr::eval_wide
	bcs @ret
	lda expr::kind
	beq :+
	RETURN_ERR ERR_INVALID_EXPRESSION

:	jsr check_limit
	ldxy expr::value
@ret:	rts
.endproc

;*******************************************************************************
; MEMORY READY
; Gets the capacity of the selected memory space.
; IN:
;   - memory_mode: selected space
; OUT:
;   - mem_limit: exclusive address limit
;   - .C:        set if extended mode has no completed image
.proc memory_ready
	lda #$00
	sta mem_limit
	sta mem_limit+1
	lda #$01
	sta mem_limit+2
	jsr is_extended_mode
	bne @ok
	lda image::mode
	cmp #IMAGE_MODE_READY
	beq :+
	RETURN_ERR ERR_NO_LINKED_IMAGE

:	lda #<image::capacity
	sta mem_limit
	lda #>image::capacity
	sta mem_limit+1
	lda #.bankbyte(image::capacity)
	sta mem_limit+2
@ok:	RETURN_OK
.endproc

;*******************************************************************************
; CHECK LIMIT
; Checks an address or exclusive endpoint against the selected capacity.
; IN:
;   - expr::value: address
;   - mem_limit: exclusive limit
; OUT:
;   - .C: set if the address exceeds the limit
.proc check_limit
	cmpaddr mem_limit, mem_limit+2, expr::value, expr::value+2
	bcs @ok
	RETURN_ERR ERR_FILE_TOO_BIG
@ok:	RETURN_OK
.endproc

;*******************************************************************************
; CHECK RANGE
; Checks that a memory range's end is not before its start.
; IN:
;   - zp::debuggertmp:   low word of the start
;   - addr_hi:           high byte of the start
;   - zp::debuggertmp+2: low word of the exclusive end
;   - stop_hi: high byte of the exclusive end
; OUT:
;   - .C: set if the range is reversed
.proc check_range
	cmpaddr zp::debuggertmp+2, stop_hi, zp::debuggertmp, addr_hi
	bcs @ok
	RETURN_ERR ERR_SEGMENT_OUT_OF_RANGE
@ok:	RETURN_OK
.endproc

;*******************************************************************************
; CHECK MOVE
; Checks that a move fits at its destination before copying bytes.
; IN:
;   - zp::debuggertmp:     low word of the start
;   - addr_hi:             high byte of the start
;   - zp::debuggertmp+2:   low word of the exclusive end
;   - stop_hi:             high byte of the exclusive end
;   - zp::debuggertmp+4:   low word of the destination
;   - target_hi:           high byte of the destination
; OUT:
;   - .C: set if the destination range exceeds capacity
.proc check_move
@len=r0
	sec
	lda zp::debuggertmp+2
	sbc zp::debuggertmp
	sta @len

	lda zp::debuggertmp+3
	sbc zp::debuggertmp+1
	sta @len+1
	lda stop_hi
	sbc addr_hi
	sta @len+2
	clc
	lda zp::debuggertmp+4
	adc @len
	sta expr::value

	lda zp::debuggertmp+5
	adc @len+1
	sta expr::value+1
	lda target_hi
	adc @len+2
	sta expr::value+2
	bcc :+
	RETURN_ERR ERR_FILE_TOO_BIG
:	jmp check_limit
.endproc

;*******************************************************************************
; CHECK COMPARE
; Checks that both comparison ranges fit before reading bytes.
; IN:
;   - zp::debuggertmp:   low word of the first address
;   - addr_hi:           high byte of the first address
;   - zp::debuggertmp+2: low word of the second address
;   - target_hi:         high byte of the second address
;   - zp::debuggertmp+4: low word of the byte count
;   - count_hi:          high byte of the byte count
; OUT:
;   - .XY: low word of the count
;   - .C: set if either range exceeds capacity
.proc check_compare
	lda addr_hi
	ldx #$00
	jsr @block
	bcs @ret

	lda target_hi
	ldx #$02
	jsr @block
@ret:	ldxy zp::debuggertmp+4
	rts

@block:	pha
	clc
	lda zp::debuggertmp,x
	adc zp::debuggertmp+4
	sta expr::value
	lda zp::debuggertmp+1,x
	adc zp::debuggertmp+5
	sta expr::value+1
	pla
	adc count_hi
	sta expr::value+2
	bcc :+
	RETURN_ERR ERR_FILE_TOO_BIG
:	jmp check_limit
.endproc

;*******************************************************************************
; SAVE RANGE
; Writes bytes from the selected memory space to an open output file.
; IN:
;   - .A: file handle
;   - zp::debuggertmp:   low word of the start
;   - addr_hi:           high byte of the start
;   - zp::debuggertmp+2: low word of the exclusive end
;   - stop_hi:           high byte of the exclusive end
; OUT:
;   - .C: set on file or memory error
.proc save_range
@addr=zp::debuggertmp
@stop=zp::debuggertmp+2
	tax
	jsr krn::chkout
	bcs @err
@l0:	jsr krn::readst
	cmp #$00
	bne @err
	lda mon::int
	bne @done		; cancellation closes the partial output file
	cmpaddr @addr, addr_hi, @stop, stop_hi
	bcs @done

	lda addr_hi
	sta access_hi
	ldxy @addr
	jsr vmem_load
	bcs @ret
	jsr krn::chrout

	incaddr @addr, addr_hi
	jmp @l0

@err:	RETURN_ERR ERR_IO_ERROR
@done:	clc
@ret:	rts
.endproc

;*******************************************************************************
; PRINT LONG
; Prints the given 24-bit value to the console in hex.
; IN:
;   - .A:  high byte
;   - .XY: low word
; OUT:
;   - .C: set on output error
.proc print_long
@buff=zp::debuggertmp
	pha
	tya
	pha
	txa
	jsr hextostr
	stx @buff+6
	sty @buff+5
	pla
	jsr hextostr

	stx @buff+4
	sty @buff+3
	pla
	jsr hextostr
	stx @buff+2
	sty @buff+1

	lda #'$'
	sta @buff
	lda #$00
	sta @buff+7

	ldxy #@buff
	jmp mon::puts
.endproc

;*******************************************************************************
; PRINT VALUE
; Prints the full expression result.
; IN:
;   - expr::value: 24-bit result
; OUT:
;   - .C: set on output error
.proc print_value
	ldxy expr::value
	lda expr::value+2
	jmp print_long
.endproc

;*******************************************************************************
; FLOAT MEMLINE
; Renders up to 5 bytes
; 22-column displays print the bytes before returning the numeric value
; IN:
;   - .XY:               low word of the address to render
;   - addr_hi:           high byte of the address to render
;   - zp::debuggertmp+2: low word of the exclusive end
;   - stop_hi:           high byte of the exclusive end
; OUT:
;   - .XY: rendered text
;   - .A:  error code on failure
;   - .C:  set on error
.proc float_memline
@src=ra
@col=rc
@stop=zp::debuggertmp+2
.if ::LINESIZE = 22
@text_start=8+FP_SIZE*2
.else
@text_start=8+FP_SIZE*3
.endif
	stxy @src
	lda addr_hi
	sta access_hi

	; clear the byte columns and terminate the row
	lda #' '
	ldx #@text_start-1
:	sta mem::spare,x
	dex
	bpl :-
	lda #$00
	sta mem::spare+@text_start

;-------------------------------------------------------------------------------
; render the address (24-bit)
	lda addr_hi
	jsr hextostr
	sty mem::spare
	stx mem::spare+1

	; write MSB byte of address
	lda @src+1
	jsr hextostr
	sty mem::spare+2
	stx mem::spare+3

	; write LSB byte of address
	lda @src
	jsr hextostr
	sty mem::spare+4
	stx mem::spare+5

	lda #':'
	sta mem::spare+6

;-------------------------------------------------------------------------------
; render the hex value of the float and copy it to the expr float buffer
	ldx #$00
@byte:	stx @col
	cmpaddr @src, access_hi, @stop, stop_hi
	bcs @done

	ldxy @src
	jsr vmem_load
	bcs @ret

	; store the byte to the expression's buffer for later rendering
	ldx @col
	sta expr::floatval,x

	jsr hextostr
	txa
	pha
	lda @col
	asl
.if ::LINESIZE <> 22
	adc @col
.endif
	tax
	pla
	sta mem::spare+9,x
	tya
	sta mem::spare+8,x

	incaddr @src, access_hi
	ldx @col
	inx
	cpx #FP_SIZE
	bcc @byte

;-------------------------------------------------------------------------------
; render the 5-byte float value
	CALL FINAL_BANK_EXPR, expr::float_format
	bcs @ret
.if ::LINESIZE = 22
	jsr memline_ptr
	jsr mon::puts
	bcc :+
	ldx mon::outfile		; screen drawing leaves carry unspecified
	bne @ret

:	ldxy #expr::floatstr
	RETURN_OK
.else

;-------------------------------------------------------------------------------
; copy the formatted float to the end of the buffer
	ldx #$00
@copy:	lda expr::floatstr,x
	sta mem::spare+@text_start,x
	inx
	cmp #$00
	bne @copy
.endif

@done:	jsr memline_ptr
	clc
@ret:	rts
.endproc

;*******************************************************************************
; MEMLINE PTR
; Returns the first visible character of a row with a 24-bit address
; OUT:
;   - .XY: rendered text; begins at the low word unless in extended mode
.proc memline_ptr
	ldxy #mem::spare
	lda memory_mode
	cmp #MON_MODE_EXTENDED
	beq :+
	ldxy #mem::spare+2	; don't show MSB of 24-bit address
:	rts
.endproc

;*******************************************************************************
; RENDER MEMLINE
; Returns a line containing bytes of the selected memory space along with their
; text rendering.
; IN:
;   - .XY:               low word of the address to render
;   - addr_hi:           high byte of the address to render
;   - zp::debuggertmp+2: low word of the exclusive end
;   - stop_hi:           high byte of the exclusive end
;   - row_bytes:         number of bytes to render
; OUT:
;   - .XY: rendered text in mem::spare
;   - .C:  set on memory error
.proc render_memline
@src=ra
@col=rc
@stop=zp::debuggertmp+2
	stxy @src
	lda addr_hi
	sta access_hi

	; initialize line to empty (all spaces)
	lda #' '
	ldx #MEMLINE_MAX-1
:	sta mem::spare,x
	dex
	bpl :-

	; terminate the line; each byte uses 4 chars (2 digits, space, text)
	lda row_bytes
	asl
	asl
	tax
	lda #$00
	sta mem::spare+8,x

@l0:	; draw the address of this line
	lda access_hi
	jsr hextostr
	sty mem::spare
	stx mem::spare+1
	lda @src+1
	jsr hextostr
	sty mem::spare+2
	stx mem::spare+3
	lda @src
	jsr hextostr
	sty mem::spare+4
	stx mem::spare+5
	lda #':'
	sta mem::spare+6

	ldx #$00
@l1:	stx @col
	cmpaddr @src, access_hi, @stop, stop_hi
	bcs @done

	; get a byte to display
	ldxy @src
	jsr vmem_load
	bcs @ret
	pha			; save the byte

	incaddr @src, access_hi	; update @src to the next byte

@val2ch:
	; get the character representation of the byte
	cmp #$20
	bcc :+
	cmp #$80
	bcc @cont
:	lda #'.'		; use '.' for undisplayable chars

@cont:	pha			; save the character
	lda row_bytes		; text begins after 3 characters per byte
	asl
	adc row_bytes
	adc @col
	tax
	pla
	sta mem::spare+8,x	; write the character representation
	pla			; get the byte we're rendering
	jsr hextostr		; convert to hex characters
	txa			; get LSB char
	pha			; and save temporarily
	lda @col		; get col*3 (column to draw byte)
	asl
	adc @col
	tax
	pla			; restore LSB char to render
	sta mem::spare+9,x	; store to text buffer
	tya			; get MSB
	sta mem::spare+8,x	; store to text buffer
	ldx @col
	inx
	cpx row_bytes		; have we drawn all columns?
	bcc @l1			; repeat until we have

@done:	jsr memline_ptr
	clc
@ret:	rts
.endproc

;*******************************************************************************
; CHECK STOP
; If the user is using the default stop range, checks if the number of rows
; output exceeds one screenful (which is also used as the max when using the
; default range).
; IN:
;   - .A: rows needed for next logical "row"
; OUT:
;   - .C: set if we should stop output
.proc check_stop
@tmp=r0
	tax
	lda default_addr
	beq @no
	lda mon::outfile
	bne @no

	txa
	clc
	adc mon::rows_printed
	bcs @yes
	tax
	jsr mon::winheight
	sta @tmp
	txa
	cmp @tmp
	rts

@yes:	sec
	rts

@no:	RETURN_OK
.endproc

;*******************************************************************************
; bytes displayed per row for each MON_MODE_* (virtual, extended, drive)
.if .defined(vic20) .and .defined(hard8x8)
MAX_ROW_BYTES = $04
row_widths: .byte $04, $03, MAX_ROW_BYTES
.else
MAX_ROW_BYTES = $08
row_widths: .byte $08, $04, MAX_ROW_BYTES
.endif
MEMLINE_MAX = 8+MAX_ROW_BYTES*4

;*******************************************************************************
; COMMANDS
commands:
; commands handled by drvdbg in DRIVE mode (in DRV_CMD_* order)
.byte "g",0	   ; goto given expression/address
.byte "r",0	   ; shows the contents of the registers
.byte "z",0	   ; step to the next instruction
.byte "n",0	   ; step over the next instruction
.byte "zo",0	   ; step out of current subroutine
.byte "b",0	   ; list breakpoints
.byte "ba",0	   ; breakpoint add by addr
.byte "br",0	   ; breakpoint remove
.byte "verify",0   ; compare drive memory with the built drive code
.byte "debug",0	   ; show/set drive debugging mode or page (drive mode)
.byte "t",0	   ; start TRACE'ing
; commands below this are handled the same in every mode
.byte "ex",0	   ; select extended (linked image) memory
.byte "drive",0	   ; select disk drive memory
.byte "clear",0    ; clear the terminal
.byte "wa",0	   ; watch add
.byte "wal",0	   ; watch add load
.byte "was",0	   ; watch add store
.byte "wr",0	   ; watch remove
.byte "w",0	   ; list watches
.byte "bl",0	   ; breakpoint add by line
.byte "f",0	   ; fill memory in the given address range with the given data
.byte "dump",0	   ; dumps the given address range
.byte "move",0	   ; move memory from the given address range to the target address
.byte "new",0	   ; reinitializes BASIC
.byte "c",0	   ; compare the memory in the two given ranges
.byte "h",0	   ; hunts the given address range for the given data
.byte "d",0	   ; disassembles from the given address
.byte "a",0	   ; assembles the given instruction given address
.byte "m",0	   ; show contents of memory at the given address
.byte "x",0	   ; quit the debugger
.byte "g",0	   ; go (continue program execution)
.byte "bt",0	   ; backtrace
.byte "p",0	   ; poke a single byte to the given address
.byte "s",0	   ; save memory
.byte "files",0	   ; shows all files that are loaded in debug-info
.byte "?",0	   ; evaluate an integer or floating point expression
.byte "mf",0	   ; show memory as five-byte CBM floats
.byte "units",0	   ; list the units of debug info
.byte "unload",0   ; remove a unit of debug info
.byte "labels",0   ; show/turn label lines in disassembly on or off
.ifdef vic20
.byte "update",0   ; leave Monster and run the updater
.endif

.linecont +
.define command_vectors goto, __dbgcmd_regs, step, step_over, step_out, \
	list_breakpoints, add_break_addr, remove_break, drive_only, \
	drive_only, trace, \
	enter_extended, enter_drive, clear, \
	add_watch, add_watch_load, add_watch_store, remove_watch, \
	list_watches, add_break_line, fill, dump, move, new, compare, hunt, \
	disasm, assemble, showmem, quit, go, backtrace, poke, savemem, \
	show_files, evaluate_value, showfloat, list_units, unload, label_lines
.linecont -
commandslo: .lobytes command_vectors
.ifdef vic20
	.lobytes flash_update
.endif
commandshi: .hibytes command_vectors
.ifdef vic20
	.hibytes flash_update
.endif
num_commands=*-commandshi
