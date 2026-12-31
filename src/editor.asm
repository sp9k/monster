;*******************************************************************************
; EDITOR.ASM
; This file contains the code for the editor, which, in normal operation, is
; the main loop of this program.  From the editor, the user can assemble code,
; debug it, load/save files, view symbols, etc.
; Most of the README is dedicated to the instructions on operating the editor.
;*******************************************************************************

.include "alert.inc"
.include "asm.inc"
.include "beep.inc"
.include "breakpoints.inc"
.include "codes.inc"
.include "config.inc"
.include "discovery.inc"
.include "undo.inc"
.include "viewport.inc"
.include "copybuff.inc"
.include "ctx.inc"
.include "cursor.inc"
.include "debug.inc"
.include "debuginfo.inc"
.include "build.inc"
.include "directory.inc"
.include "draw.inc"
.include "drivecfg.inc"
.include "expr.inc"
.include "errors.inc"
.include "errlog.inc"
.include "file.inc"
.include "format.inc"
.include "gui.inc"
.include "guis.inc"
.include "help.inc"
.include "idle.inc"
.include "io.inc"
.include "kernal.inc"
.include "key.inc"
.include "keycodes.inc"
.include "layout.inc"
.include "labels.inc"
.include "linebuffer.inc"
.include "linker.inc"
.include "limits.inc"
.include "log.inc"
.include "jumplist.inc"
.include "macro.inc"
.include "macros.inc"
.include "memcfg.inc"
.include "memory.inc"
.include "memview.inc"
.include "monitor.inc"
.include "object.inc"
.include "prefs.inc"
.include "ram.inc"
.include "completion.inc"
.include "image.inc"
.include "runtime.inc"
.include "screen.inc"
.include "sim6502.inc"
.include "settings.inc"
.include "source.inc"
.include "string.inc"
.include "strings.inc"
.include "symview.inc"
.include "target.inc"
.include "text.inc"
.include "ui.inc"
.include "util.inc"
.include "vmem.inc"
.include "udgedit.inc"
.include "watches.inc"
.include "zeropage.inc"

.import sync_x

.macpack longbranch

.ifdef vic20
.ifdef soft4x8
.include "vic20/soft4x8/bitmap.inc"
.endif
CUR_BANK .set FINAL_BANK_MAIN
.endif

.ifdef c64
.include "c64/c64.inc"
.include "c64/sidplay.inc"
.endif

;*******************************************************************************
; CONSTANTS
MODE_COMMAND     = 1
MODE_INSERT      = 2
MODE_VISUAL      = 3
MODE_VISUAL_LINE = 4

START_MODE = MODE_COMMAND

VISUAL      = 1
VISUAL_LINE = 2

;*******************************************************************************
; ZEROPAGE
height = zp::editor_height	; height of the text-editor (shrinks when
				; displaying error, showing debugger, etc.)
mode   = zp::editor_mode	; editor mode (COMMAND, INSERT)

;*******************************************************************************
; magic value for highlight_row when mark isn't visible
HL_NONE = $ff

.export __edit_height
__edit_height = height

;*******************************************************************************
.segment "SHAREBSS"

.export __edit_debugging
__edit_debugging:
debugging: .byte 0	; if !0, debugger is active

.export __edit_sigint
__edit_sigint: .byte 0		; cancel flag for long running commands

.export __edit_base
__edit_base: .word 0	; base source row on screen DURING ASSEMBLY ONLY

.export __edit_assembly_quiet
__edit_assembly_quiet: .byte 0	; suppress assembly status (used by monitor)

;*******************************************************************************
.BSS

readonly:  .byte 0	; if !0 no edits are allowed to be made via the editor

.ifdef vic20
.PUSHSEG
.segment "SHAREBSS2"
.endif
visual_start_line:	.word 0	; the line # a selection began at
.export __edit_visual_line = visual_start_line

visual_start_pos:       .word 0 ; source cursor for visual selection
.ifdef vic20
.POPSEG
.endif
visual_start_x:		.byte 0	; the x-position a selection began at
.export __edit_visual_x = visual_start_x

selection_type:    	.byte 0 ; the type of selection (VISUAL_LINE or VISUAL)

overwrite: .byte 0	; for SAVE commands, if !0, overwrite existing file

.export __edit_binary_flag
__edit_binary_flag: .byte 0	; flag used by some commands

cmdreps:      .byte 0		; number of times to REPEAT current command
bufferedkeys: .byte 0		; number of keys "buffered" for current command

progress_count: .byte 0

.export __edit_highlight_en
.export __edit_highlight_line

; highlight variables
__edit_highlight_en: .byte 0	; highlight flag: if !0 highlight highlight_line

__edit_highlight_line:	.word 0 	; the line we are highlighting
.export __edit_highlight_file = highlight_file
highlight_file:   	.byte 0		; debug file ID of the highlighted line

; screen row the highlight mark is currently displayed on (HL_NONE not visible)
highlight_row:		.byte 0

; the status row is where the text status is displayed.
; It is also where the program accepts commands (see get_command)
.export __edit_statusrow
__edit_statusrow:
status_row: .byte 0

autoindent: .byte 0		; auto-indent enable flag (0=don't auto-indent)

forcenewl: .byte 0		; nonzero if linedone may leave an invalid line

getsvec: .word 0		; key handler for gets

.CODE

;*******************************************************************************
; ENTRY POINTS
.export __edit_init
.export __edit_run
.export __edit_handle_key
.export __edit_render_row
.export __edit_gets
.export __edit_clear
.export __edit_resize
.export __edit_refresh
.export __edit_set_breakpoint
.export __edit_load
.export __edit_open
.export __edit_gotoline
.export __edit_goto_buffer = goto_buffer
.export __edit_src2screen
.export __edit_sethighlight
.export __edit_hl_redraw
.export __edit_highlight_row = highlight_row
.export __edit_current_file
.export __edit_refreshline
.export __edit_redrawline

.ifdef c64
__edit_init:           JUMP FINAL_BANK_EDIT, edit_init
__edit_run:            JUMP FINAL_BANK_EDIT, edit_run
__edit_handle_key:     JUMP FINAL_BANK_EDIT, edit_handlekey
__edit_render_row:     JUMP FINAL_BANK_EDIT, edit_render_row
__edit_gets:           JUMP FINAL_BANK_EDIT, edit_gets
__edit_clear:          JUMP FINAL_BANK_EDIT, edit_clear
__edit_resize:         JUMP FINAL_BANK_EDIT, edit_resize
__edit_refresh:        JUMP FINAL_BANK_EDIT, edit_refresh
__edit_set_breakpoint: JUMP FINAL_BANK_EDIT, edit_set_breakpoint
__edit_load:           JUMP FINAL_BANK_EDIT, edit_load
__edit_gotoline:       JUMP FINAL_BANK_EDIT, edit_gotoline
__edit_src2screen:     JUMP FINAL_BANK_EDIT, edit_src2screen
__edit_sethighlight:   JUMP FINAL_BANK_EDIT, edit_sethighlight
__edit_hl_redraw:     JUMP FINAL_BANK_EDIT, hl_redraw
__edit_current_file:   JUMP FINAL_BANK_EDIT, edit_current_file
__edit_refreshline:    JUMP FINAL_BANK_EDIT, edit_refreshline
__edit_redrawline:     JUMP FINAL_BANK_EDIT, print_current_line

;*******************************************************************************
; MAIN-context vectors for the gui:: handlers dispatched from the banked
; command table
guienter:      JUMPMAIN gui::enter
guigrow:       JUMPMAIN gui::grow
guishrink:     JUMPMAIN gui::shrink
guitogglehide: JUMPMAIN gui::togglehide
guidismissall: JUMPMAIN gui::dismissall

; MAIN-only editor code shares RAM beneath cartridge and BASIC ROM with GUICODE
; EDITCODE keeps cross-context routines and data in visible RAM
BANKED_SEG "EDITMAIN", FINAL_BANK_EDIT

.else
__edit_init            = edit_init
__edit_run             = edit_run
__edit_handle_key      = edit_handlekey
__edit_render_row      = edit_render_row
__edit_gets            = edit_gets
__edit_clear           = edit_clear
__edit_resize          = edit_resize
__edit_refresh         = edit_refresh
__edit_set_breakpoint  = edit_set_breakpoint
__edit_load            = edit_load
__edit_gotoline        = edit_gotoline
__edit_src2screen      = edit_src2screen
__edit_sethighlight    = edit_sethighlight
__edit_hl_redraw       = hl_redraw
__edit_current_file    = edit_current_file
__edit_refreshline     = edit_refreshline
__edit_redrawline      = print_current_line

guienter      = gui::enter
guigrow       = gui::grow
guishrink     = gui::shrink
guitogglehide = gui::togglehide
guidismissall = gui::dismissall
.endif

;*******************************************************************************
; INIT
; Initializes the editor state
.proc edit_init
	lda #HL_NONE
	sta highlight_row	; no highlight mark is on the display yet

	jsr scr::blank
	ldx #$ff
	txs			; reset hardware stack

	inx			; ldx #$00
	stx zp::banksp		; reset "far" (bank byte) stack
	stx zp::gendebuginfo
	stx mode		; reset mode to COMMAND

	jsr errlog::reset
	jsr enter_command

	; rewind source and get the first line's contents in textbuffer
	jsr src::rewind
	jsr editor_getline

	; move cursor to first character on line
	lda #$00
	sta asm::mode
	sta zp::cury
	sta text::statusfmt
	jsr gotoindex

	; reset assembly state
	jsr asm::reset
	jsr scr::unblank

	; fall through to edit_run
.endproc

;*******************************************************************************
; RUN
; Runs the main loop for the editor
.proc edit_run
	ldx #$ff
	txs
	inx			; .X=0
	stx zp::banksp
	stx debugging

	inx			; ldx #$01
	stx zp::verify		; don't assemble code (just check syntax)
	stx fmt::enable		; enable formatting
	stx autoindent		; enable auto-indent

	; restore the blinking editor cursor
	lda #CUR_NORMAL
	sta cur::mode

	jsr edit		; initialize size/mode/etc.
	jsr refresh

	jsr text::update
	jsr draw_status_bar

	jsr use_replace_cursor
	jsr enter_command

main:	CALL FINAL_BANK_SYMBOLS, idle::poll
	beq @done
	cmp #K_RETURN
	bne :+
	lda key::raw		; check if RETURN or SHIFT+RETURN (force newl)

:	jsr is_visual
	beq :+			; leave cursor on if in VISUAL/VISUAL_LINE mode
	pha
	jsr cur::off
	pla

:	jsr edit_handlekey
@done:	jsr text::update
	bne main	; branch always (continue main loop)
.endproc

;*******************************************************************************
; HANDLE_KEY
; Handles a keypress within the editor
; IN:
;  - .A: the key that was pressed (as from key::getch)
; OUT:
;  - .C: set if the key resulted in no action in the editor
.proc edit_handlekey
	jsr errlog::before_key
	jsr is_visual
	beq @cmd		; handle keys in VISUAL mode like COMMAND

	cpx #MODE_COMMAND
	bne @ins
@cmd:	jsr onkey_cmd
	jmp @done
@ins:	jsr onkey

@done:
	jsr viewport::follow
	jsr errlog::after_key
	jsr text::update	; update status in case something was changed
	jsr is_visual
	beq :+
	jsr cur::on

:	; fall through to draw_status_bar
.endproc

;*******************************************************************************
; DRAW STATUS BAR
; Draws the row of status data
.proc draw_status_bar
@draw:	; redraw status row
	ldx status_row
	lda mem::rowcolors,x
	cmp gprefs::reverse_color
	beq :+
	lda #COLOR_RVS
	jsr draw::hline
:	lda status_row
	jmp text::status
.endproc

;*******************************************************************************
; LINE NAVIGATED
; Clear previous message, then draw error (if any) on the destination line
; Called when a line is navigated to
.proc line_navigated
	jsr clear_message
	jsr errlog::get_current		; .C clear if an error is on this line
	bcs @done
	jsr err::get			; .A=code -> .XY=message
	jsr text::info
@done:	RETURN_OK
.endproc

;*******************************************************************************
; MONITOR WIN
; Opens (or re-activates) the monitor as a window at the bottom of the
; screen, leaving the editor visible above it.
.proc monitor_win
	ldxy #mon::window
	CALLMAIN gui::open

	jsr refresh_line
	jmp draw_status_bar
.endproc

;*******************************************************************************
; MAXIMIZE WIN
; Maximizes (or restores) the active window and gives it focus
.proc maximize_win
	CALLMAIN gui::maximize
	JUMPMAIN gui::enter
.endproc

;*******************************************************************************
; REVEAL ROW
; Renders a revealed source row when a GUI window changes size to uncover it.
; IN:
;  - .A: the row to render
.export __edit_reveal_row = edit_reveal_row
.proc edit_reveal_row
	jsr is_visual
	bne edit_render_row	; ordinary rows need no selection bank call
	sec
	bcs ::edit_render_row::start
.endproc

;*******************************************************************************
; RENDER ROW
; Renders the source line that belongs at the given screen row without
; affecting the cursor, linebuffer, or source position. Rows past the end
; of the source are cleared.
; Used by the monitor to render rows that are revealed when its window
; shrinks below the size it had when the screen was last saved.
; IN:
;  - .A: the row to render
.proc edit_render_row
	clc
start:	php			; preserve whether to restore the selection
	pha			; save row
	jsr text::savebuff	; save linebuffer
	jsr src::pushp		; save source position
	jsr src::home		; move to the start of the current line

	; move to the line that belongs at the given row
	pla
	pha
	sec
	sbc zp::cury
	bcs @down

	; the row is above the cursor's row; move up (cury - row) lines
	eor #$ff
	adc #$01		; .A = cury - row (.C is clear)
	tax
	ldy #$00
	jsr src::upn
	jmp @read

@down:	; the row is at/below the cursor's row; move down (row - cury) lines
	tax
	ldy #$00
	jsr src::downn
	bcs @clr		; source ended before the target row

@read:	jsr editor_getline		; leaves the source on the drawn row
	pla			; restore the row
	pha
	jsr print_line
	pla
	plp
	bcc @done
	jsr viewport::reveal_selection
	jmp @done

@clr:	pla			; restore the row
	plp
	jsr clear_row

@done:	jsr src::popgoto	; restore the source position
	jmp text::restorebuff	; and the linebuffer
.endproc

;*******************************************************************************
; COMMAND_DEBUG
; Starts the debugger at the address specified by the given label.
; If no label is given (a 0-length string is given) then begins debugging at
; the program's origin.
; IN:
;  - .XY: the label name or address to start debugging at
.proc command_debug
	lda debugging
	bne @ret		; if already debugging, don't do anything

	jsr src::anydirty
	beq :+			; if no dirty buffers, continue
	jsr prompt_saveall	; ask user if they want to save buffers
	bcc :+
@ret:	rts

:	jsr enter_command
	inc debugging
	jsr close_windows	; close any open windows (also resizes)
	inc readonly		; enable read-only mode

	ldxy asm::origin
	JUMPMAIN dbg::start	; start debugging at address in .XY
.endproc

;*******************************************************************************
; COMMAND ASSEMBLE FILE
; :a <filename>
; Assembles the given filename
; IN:
;  - .XY: the filename of the file to assemble
.proc command_assemble_file
@name=r0
@filename=mem::filename
	; copy filename ($100 and zp::editortmp are clobbered by save prompt)
	stxy @name

	ldy #$00
@l0:	lda (@name),y
	sta @filename,y
	beq @cont
	iny
	cpy #16			; max filename len in CBM DOS
	bne @l0
	lda #$00
	sta @filename,y		; terminate

@cont:	jsr prompt_saveall
	bcc :+
	rts			; aborted

:	ldxy #@filename
	lda #$01
	sta zp::pass
	jsr assembly_info

	jsr clear_errors	; close errlog (if open)

	; clear debug info and open the main unit
	CALL FINAL_BANK_DEBUG, dbgi::init_main
	jsr errlog::reset	; assembly starts fresh, including dismissed errors
	jsr run::install_sigint	; reset SIGINT flag

	jsr init_log		; create a (new) log file
	jsr asm::reset

	lda #$01
	sta zp::gendebuginfo	; enable debug info
	jsr asm::startpass

	; do the first pass of assembly
	ldxy #@filename
	jsr asm::include	; assemble the file (pass 1)
	bcs @logerr

	CALLMAIN obj::close_section	; close final OBJ section
	lda __edit_sigint
	bne @done

	; make sure all .IF/.MAC/.REP blocks were closed
	jsr asm::endpass
	bcc @p1chk
	jsr errlog::log		; log the unclosed-block error

@p1chk:	; if there were any errors after pass 1, abort
	lda errlog::asmerrors
	bne @done

	; do the second assembly pass
	jsr log_pass2
	lda #$02
	jsr asm::startpass
	ldxy #@filename
	jsr asm::include	; assemble the file (pass 2)
	bcs @logerr

	ldxy zp::virtualpc		; end addr (seg-relative in OBJ mode)
	CALLMAIN dbgi::endblock		; end the final block
	CALLMAIN obj::close_section	; close final OBJ section
@done:	CALL FINAL_BANK_DEBUG, dbgi::end_unit	; close main debug-info unit
	jmp display_result

@logerr:
	jsr errlog::log
	jmp @done
.endproc

;*******************************************************************************
; COMMAND_LINK
; Opens the "LINK" file from disk, parses it, and links all object files
; on the same disk
.proc command_link
	JUMP FINAL_BANK_LINKER_AUX, link_command
.endproc

.PUSHSEG
.CODE
;*******************************************************************************
; COMMAND MAKE
; Dispatches to the manifest build command
; IN:
;   - None
; OUT:
;   - None
.proc command_build
	JUMP FINAL_BANK_LINKER_AUX, build_command
.endproc
.POPSEG

.PUSHSEG
BANKED_SEG "LINKER_AUX", FINAL_BANK_LINKER_AUX
.ifdef vic20
CUR_BANK .set FINAL_BANK_LINKER_AUX
.endif

;*******************************************************************************
; BUILD COMMAND
; Saves edited sources, builds the manifest's objects, and links them in order
; IN:
;   - None
; OUT:
;   - None
.proc build_command
	CALL FINAL_BANK_EDIT, prompt_saveall
	bcs @ret
	CALL FINAL_BANK_EDIT, clear_errors
	CALLMAIN log::new
	bcs @error

	CALLMAIN scr::blank

	; build all the objects
	ldxy #@filename
	jsr build::objects
	bcs @result

	; check BUILDONLY flag
	lda build::options
	and #build::ONLY_OBJECTS
	bne @result			; if "BUILD ONLY" set -> skip link

	; link all the objects
	ldxy #strings::linking
	CALL FINAL_BANK_EDIT, blank
	jsr build::link
	bcs @result

	; if image can be loaded from result, do so now
	lda image::mapped
	bne @result
	jsr image::load_program

;-------------------------------------------------------------------------------
@result:
	php
	pha
	CALLMAIN log::close
	CALL FINAL_BANK_EDIT, unblank
	pla
	plp
	bcc @done
	cmp #$00		; cancellation has no error dialog
	beq @cancel

@error: JUMP FINAL_BANK_EDIT, report_errcode
@done:	ldxy #strings::done
	JUMP FINAL_BANK_EDIT, print_info
@cancel:
	ldxy #strings::aborted
	JUMP FINAL_BANK_EDIT, print_info
@ret:	rts

;-------------------------------------------------------------------------------
@filename: .byte "build",0
.endproc

;*******************************************************************************
; LINK COMMAND
; Links the selected objects, then loads a completed CPU-addressed image.
; IN:
;   - LINK and object files on the selected disk
; OUT:
;   - None
.proc link_command
@resultend=r0
@maxfiles=r2
@file=r8
@linkbuffer=mem::spare
	CALL FINAL_BANK_LINKER, link::init

	; display "linking..."
	ldxy #strings::linking
	CALL FINAL_BANK_EDIT, blank

	; create a new log and write "linking..." to it
	CALLMAIN log::new
	ldxy #strings::linking
	CALLMAIN log::out

	; link in the order defined in the BUILD file if one exists
	jsr build::find_manifest
	bcc @manifest
	cmp #ERR_FILE_NOT_FOUND
	bne @err				; unknown error

	; parse the LINK file to setup the linking context
	CALL FINAL_BANK_LINKER, link::parse
	bcs @err				; error

	; get all object files on disk
	ldxy #link::objfiles_end		; end addr of destination buff
	stxy @resultend
	lda #MAX_OBJS
	sta @maxfiles			; max number of filenames
	lda #$4f				; 'O'
	ldxy #link::objfiles
	CALLMAIN dir::get_objects
	bcs @err

	; link all object files that were found
	CALL FINAL_BANK_LINKER, link::link
	bcs @err
	bcc @image

@manifest:
	jsr build::link
	bcs @err

	; check layout of image
@image:
	lda image::mapped
	bne @done		; explicit offset done

	; no explicit offset given, load the linked image to vmem
	CALL FINAL_BANK_LINKER_AUX, image::load_program
	bcs @err

@done:	CALLMAIN log::close
	JUMP FINAL_BANK_EDIT, unblank

@err:	pha			; save the error
	CALL FINAL_BANK_EDIT, unblank
	pla
	JUMP FINAL_BANK_EDIT, report_errcode
.endproc
.POPSEG
SET_CUR_BANK FINAL_BANK_EDIT
.ifdef vic20
CUR_BANK .set FINAL_BANK_EDIT
.endif

;*******************************************************************************
; COMMAND ASM TO OBJ
; Assembles the entire source of the active source buffer to an object file
; of the given name
.proc command_asm_obj
@filename=zp::editortmp
@fileid=zp::editortmp
@savename=mem::filename
	; the LOG buffer is not a source file; refuse to assemble it
	lda src::activebuff
	cmp #LOG_BUFFER
	bne @notlog

	lda #ERR_CANNOT_ASSEMBLE_LOG
	jmp report_errcode

@notlog:
	lda #$01
	sta zp::gendebuginfo	; enable debug info

	; save the filename
	stxy @filename
	ldy #$00
@l0:	lda (@filename),y
	sta @savename,y
	beq :+
	iny
	cpy #16		; max filename len in CBM DOS
	bne @l0

:	; assemble obj file to the vmem address $0000
	ldx #$00
	stx zp::asmresult
	stx zp::asmresult+1

	inx			; .X=1
	stx asm::mode		; assemble to object

	ldxy #strings::dumping
	jsr blank

	jsr file::init_drive

	; OPEN
	ldxy #@savename		; restore filename
	jsr file::open_w	; OPEN the output filename
	bcs @erropen		; no file to close (@fileid aliases @filename)
	sta @fileid
	tax
	jsr krn::chkout		; CHKOUT, file in .X is output

	; SAVE
	CALL FINAL_BANK_LINKER, obj::dump	; dump the object code
	bcs @errdump

	; CLOSE
	lda @fileid
	jsr file::close

@done:	dec asm::mode		; switch back to DIRECT assembly mode
	jmp unblank

;-------------------------------------------------------------------------------
@errdump:
	pha			; save the error
	lda @fileid
	jsr file::close
	pla			; restore err
@erropen:			; no file to close
	pha
	dec asm::mode		; switch back to DIRECT assembly mode
	jsr unblank
	pla
	jmp report_errcode
.endproc

;*******************************************************************************
; ASSEMBLE BUFFER PASS
; Assembly loop for assembling one pass
; OUT:
;   - .C: set on cancellation, fatal error, or error limit exceeded
.proc assemble_buffer_pass
@loop:	lda __edit_sigint
	bne @abort
	jsr src::currline
	stxy asm::linenum
	jsr src::readline_cont

	ldxy #mem::linebuffer
	lda #FINAL_BANK_MAIN
	jsr asm::tokenize
	bcc @next
	jsr errlog::log
	bcs @done		; fatal error or error limit

@next:	jsr src::end
	bne @loop
	lda __edit_sigint	; also catch an interrupt on the final line
	bne @abort
	clc
@done:	rts

@abort:	sec
	rts
.endproc

;*******************************************************************************
; COMMAND_ASM
; Assembles the entire source of the active source buffer
; OUT:
;   - .C: set if assembly failed
.proc command_asmdbg
	jsr prompt_saveall
	bcc :+
	rts

:	jsr src::currline	; .XY = the line the cursor is on
	txa
	sec
	sbc zp::cury
	sta __edit_base
	tya
	sbc #$00
	sta __edit_base+1

	jsr clear_errors	; close errlog (if open)

	; the LOG buffer is not a source file; refuse to assemble it
	lda src::activebuff
	cmp #LOG_BUFFER
	bne @notlog
	lda #ERR_CANNOT_ASSEMBLE_LOG
	jmp report_errcode

@notlog:
	; ensure that the buffer we are assembling has a name
	lda src::activebuff
	jsr src::filename
	bcc :+
	lda #ERR_UNNAMED_BUFFER
	jmp report_typein_error

:	jsr init_log		; create a (new) log file

	lda #$01
	sta zp::gendebuginfo	; enable debug info
	sta asm::mode		; and object code relocation generation

	jsr src::current_filename
	lda #$01
	sta zp::pass
	jsr assembly_info

	jsr run::install_sigint	; reset SIGINT flag

	; clear debug info and open the main unit
	CALL FINAL_BANK_DEBUG, dbgi::init_main
	jsr errlog::reset	; assembly starts fresh, including dismissed errors

	; save the current source position and rewind it for assembly
	jsr text::savebuff
	jsr src::pushp
	jsr src::rewind

	; log file we are assembling
	jsr src::current_filename
	jsr log::out

	; get active filename (r0 = name)
	jsr src::current_filename
	bcc :+
	jsr errlog::log
	jmp @done		; can't get buffer name is fatal, go to end
:	CALLMAIN dbgi::setfile

;-------------------------------------------------------------------------------
; Pass 1
; do a pass on the source to simply get labels and basic debug info
; (# of lines and # of segments/file)
@pass1: lda #$01
	jsr asm::startpass

	jsr assemble_buffer_pass
	bcs @done

	; make sure all .IF/.MAC/.REP blocks were closed
	jsr asm::endpass
	bcc @p1chk
	jsr errlog::log		; log the unclosed-block error

@p1chk:	; if there were any errors after pass 1, abort
	lda errlog::asmerrors
	bne @done

	CALLMAIN obj::close_section	; close final OBJ section

;-------------------------------------------------------------------------------
; Pass 2
; now we have defined labels and enough debug info to generate both the
; program binary and the full debug info (if enabled)
@pass2: jsr log_pass2

	; log file we are assembling (again)
	jsr src::current_filename
	jsr log::out

	; set the initial file for debugging
	; sections are closed by the .SEG directive
	; need to manually close the last one
	ldxy #$01
	stxy asm::linenum
	stxy dbgi::srcline

	; get active filename (r0 = name)
	jsr src::current_filename
	bcc :+
	jsr errlog::log
	jmp @done		; can't get buffer name is fatal, go to end
:	CALLMAIN dbgi::setfile

@cont:	jsr src::rewind
	lda #$02
	jsr asm::startpass
	jsr __edit_assembly_file

	jsr assemble_buffer_pass

@done:	ldxy zp::virtualpc	; block addresses are in virtualpc-space
	CALLMAIN dbgi::endblock	; end the final debug info block
	CALL FINAL_BANK_DEBUG, dbgi::end_unit	; close main debug-info unit
	CALLMAIN obj::close_section	; close final OBJ section

	jsr src::popgoto
	jsr text::restorebuff	; restore the linebuffer
	jsr sync_cur		; resync cursor

	jsr log_asm_result

	; fall through to display_result
.endproc

;*******************************************************************************
; DISPLAY RESULT
; Displays the result of the assembly. Prints an error if one occurred or
; the size of the assembled program if not.
; IN:
;   - zp::asmresult: pointer to the end of the program
; OUT:
;   - .C: set on error
.proc display_result
	jsr clear_message
	lda #$01
	sta zp::verify		; re-enable verify

	lda errlog::asmerrors
	beq @printresult

@err:	jsr unblank
	lda errlog::numerrs
	beq :+
	jsr errlog::activate

:	jsr line_navigated	; publish the new assembly result at the cursor

	jsr log::close
	sec			; assembly failed
	rts

@printresult:
	lda __edit_sigint	; was assembly aborted? (SIGINT)
	beq :+
	ldxy #strings::aborted
	jmp @print

:	; get the size of the assembled program and print it
	ldxy #strings::done
	lda asm::has_output	; did this program assemble > 0 bytes?
	beq @print 		; if not, print a simple "done"

	jsr program_size
	txa
	pha
	tya
	pha

	ldxy #strings::null
	bcc :+
	ldxy #@full
:	tya
	pha
	txa
	pha

	lda asm::top
	pha
	lda asm::top+1
	pha

	lda asm::origin
	pha
	lda asm::origin+1
	pha

@success:
	; write object state to log
	CALL FINAL_BANK_LINKER, obj::log_state
	CALLMAIN lbl::index	; index labels for debugging, etc.

	ldxy #@success_msg

@print:
	txa
	pha
	tya
	pha
	jsr unblank
	pla
	tay
	pla
	tax
	RENDER_STR		; .XY = rendered string
	jsr alert::show		; display result in a popup modal
	jsr log::close
	RETURN_OK

;-------------------------------------------------------------------------------
.PUSHSEG
.RODATA
@success_msg: .byte "ok $", $fe, "-$", $fe, " (", ESCAPE_STRING, $fe, " bytes)", $00
@full:	.byte "1", $00
.POPSEG
.endproc

;*******************************************************************************
; PROGRAM SIZE
; Calculates the initialized program size
; OUT:
;   - .XY: byte count, $0000 for a full 64 KiB program
;   - .C:  set if entire 64KB range is occupied
.proc program_size
	lda asm::top
	sec
	sbc asm::origin
	tax
	lda asm::top+1
	sbc asm::origin+1
	tay
	inx
	bne @done
	iny
	bne @done
	sec		; full
	rts

@done:	clc		; not full
	rts
.endproc

;*******************************************************************************
; PROMPT SAVE ALL
; Asks the user if they would like to save all modified buffers and does so
; if they confirm
; OUT:
;   - .C: set if command should be aborted
.proc prompt_saveall
	jsr src::anydirty
	beq @done		; no dirty buffers

	; ask the user if they want to save any modified buffers
	ldxy #strings::saveall
	lda #STATUS_ROW
	CALLMAIN text::print

	jsr key::flush		; don't let a typed-ahead key answer this
@getch:	jsr key::waitch
	cmp #K_QUIT
	bne :+			; exit? (abort)
	rts			; return with .C set

:	and #$df		; accept either case ('y' or 'Y')
	cmp #$59		; 'y'?
	beq @saveall		; save all dirty buffers
	cmp #$4e		; 'n'?
	bne @getch

@done:	RETURN_OK

@saveall:
	; these buffers are being written back to the files they were loaded
	; from; replace them instead of failing with a FILE EXISTS error
	lda #$01
	sta overwrite
	jmp command_saveall
.endproc

;*******************************************************************************
; COMMAND SAVE ALL
; Save all open buffers that have been modified since they were last saved.
; OUT:
;   - .C: set on error
.proc command_saveall
.endproc
;*******************************************************************************
; SAVE ALL
; Saves dirty buffers, asking for names for unnamed sources
; OUT:
;  - .C: set on cancellation or save failure
.proc saveall
.ifdef vic20
	JUMP FINAL_BANK_LINKER_AUX, saveall_banked
.else
	jmp saveall_banked
.endif
.endproc

.PUSHSEG
.ifdef vic20
BANKED_SEG "LINKER_AUX", FINAL_BANK_LINKER_AUX
CUR_BANK .set FINAL_BANK_LINKER_AUX
.else
BANKED_SEG "EDITMAIN", FINAL_BANK_EDIT
.endif

;*******************************************************************************
; SAVE ALL BANKED
; Visits dirty sources and restores the original view after completion
; OUT:
;  - .C: set on cancellation or save failure
.proc saveall_banked
	lda src::numbuffers
	bne :+
	RETURN_OK

:	CALLMAIN src::pushp
	bcs @ret

	CALLMAIN src::pushp
	php
	CALLMAIN src::popp
	plp
	bcs @ret
	lda src::activebuff
	pha
	lda #$00
@loop:	pha			; keep iteration state across editor calls
	CALLMAIN src::getflags
	and #FLAG_DIRTY
	beq @next
	pla
	pha
	CALLMAIN src::setbuff
	CALLMAIN src::current_filename
	bcs @unnamed
	CALL FINAL_BANK_EDIT, command_save
	bcc @next
	pla
	;sec
	bcs @restore

@unnamed:
	CALL FINAL_BANK_EDIT, buffer_selected
	CALL FINAL_BANK_EDIT, refresh_buffers
	jsr saveall_unnamed
	bcc @next

	; leave the cancelled or failed unnamed source visible
	pla
	pla
	CALLMAIN src::popp
	CALL FINAL_BANK_EDIT, refresh_buffers
	sec
	rts

@next:	pla
	clc
	adc #$01
	cmp src::numbuffers
	bcc @loop			; repeat for all buffers
	clc				; done (ok)
@restore:
	pla
	php
	CALLMAIN src::forceset
	CALLMAIN src::popgoto
	CALL FINAL_BANK_EDIT, refresh_buffers
	plp
@ret:	rts
.endproc

;*******************************************************************************
; SAVE ALL PROMPT
; Copies the prompt for the given ID into shared input memory (for SAVE ALL)
; IN:
;  - .X: offset into the prompt table
; OUT:
;  - .XY: address of the copied prompt
.proc saveall_prompt
	ldy #$00
@copy:	lda prompts,x
	sta $0100,y
	inx
	iny
	cmp #$00
	bne @copy
	ldxy #$0100
	rts

;-------------------------------------------------------------------------------
prompts:
choice = * - prompts
	.byte "[0] save (y/n)",0
name = * - prompts
	.byte "name",0
exists = * - prompts
	.byte "file exists",0
.endproc

;*******************************************************************************
; SAVE ALL UNNAMED
; Offers save, skip, or cancel for the visible unnamed source
; OUT:
;  - .C: set on cancellation or save failure
.proc saveall_unnamed
@choice:
	ldx #saveall_prompt::choice
	jsr saveall_prompt
	lda src::activebuff
	clc
	adc #'1'		; get buffer to save's ID
	sta $0101		; write it to the prompt

	; draw before waiting; text::info only queues a status message
	lda #STATUS_ROW
	CALLMAIN text::print
	CALLMAIN key::flush

@key:	CALLMAIN key::waitch
	cmp #K_QUIT
	bne :+
	;sec
	rts

:	and #$df
	cmp #$4e		; 'n'
	beq @skip
	cmp #$59		; 'y'
	bne @key

	ldx #saveall_prompt::name
	jsr saveall_prompt
	CALL FINAL_BANK_EDIT, readinput
	bcs @cancel
	CALLMAIN src::check_name
	bcs @invalid
	ldy #$00
	lda (zp::str0),y
	beq @empty

	; require a literal name, without DOS options or overwrite syntax
@char:	lda (zp::str0),y
	beq @valid
	cmp #'@'
	beq @syntax
	cmp #':'
	beq @syntax
	cmp #','
	beq @syntax
	cmp #'*'
	beq @syntax
	cmp #'?'
	beq @syntax
	iny
	bne @char

@valid: ldxy zp::str0
	CALL FINAL_BANK_EDIT, check_buffer_name
	bcs @invalid
	CALLMAIN src::name
	CALLMAIN src::current_filename
	CALLMAIN file::exists
	bcc @exists
	cmp #ERR_FILE_NOT_FOUND
	bne @driveerr

	CALLMAIN src::current_filename
	CALL FINAL_BANK_EDIT, save_new_source
	bcs @failed
	CALLMAIN src::current_filename
	CALL FINAL_BANK_DEBUG, dbgi::name_source
@skip:	RETURN_OK
@cancel:
	sec
	rts

@empty:	lda #ERR_NO_FILENAME
	skw
@syntax:
	lda #ERR_SYNTAX_ERROR
@invalid:
	CALL FINAL_BANK_EDIT, report_errcode
	jmp @choice

@exists:
	jsr saveall_clear_name
	ldx #saveall_prompt::exists
	jsr saveall_prompt
	CALL FINAL_BANK_EDIT, report_error
	jmp @choice
@driveerr:
	CALL FINAL_BANK_EDIT, report_drive_error
@failed:
	jsr saveall_clear_name
	sec
	rts
.endproc

;*******************************************************************************
; SAVE ALL CLEAR NAME
; Restores an unnamed source after a rejected or failed save
.proc saveall_clear_name
	lda #$00
	sta $0100
	ldxy #$0100
	JUMP FINAL_BANK_MAIN, src::name
.endproc
.POPSEG
SET_CUR_BANK FINAL_BANK_EDIT
.ifdef vic20
CUR_BANK .set FINAL_BANK_EDIT
.endif

;*******************************************************************************
; SAVE NEW SOURCE
; Writes the active source without renaming or scratching an existing file
; IN:
;  - .XY: validated filename in the source name slot
; OUT:
;  - .C: set on save failure
.proc save_new_source
@file=r8
	stxy @file
	ldxy #strings::saving
	jsr blank
	ldxy @file
	jsr save_source
	jmp ::command_save::write_result
.endproc

.PUSHSEG
.ifdef vic20
.CODE
.else
.segment "EDITMAIN"
.endif
;*******************************************************************************
; SAVE SOURCE
; Writes the active source and checks the final drive status
; IN:
;  - .XY: the filename to write
; OUT:
;  - .C: set on failure
;  - .A: error code on failure
;  - r8: the original filename pointer
.proc save_source
@file=r8
	stxy @file
	tya
	pha
	txa
	pha

	jsr src::pushp
	bcs @ret
	ldxy @file
	jsr file::open_w
	bcs @openerr
	sta @file
	jsr src::rewind
	lda @file
	jsr file::savesrc

	php
	pha
	jsr src::popgoto
	lda @file
	jsr file::close
	jsr krn::clrchn
	pla
	plp
	bcs @ret
	jsr file::geterr

@ret:	tay
	pla
	sta @file
	pla
	sta @file+1
	tya
	rts

@openerr:
	php
	pha
	jsr src::popgoto
	pla
	plp
	jmp @ret
.endproc
.POPSEG

;*******************************************************************************
; GETS
; Accepts user input at the current cursor position and returns the input
; after the user presses RETURN
; IN:
;  - .XY: callback to a function to accept/validate input (e.g. key::getch)
; OUT:
;  - .XY: 	      address of the string that was read
;  - .A:              length of the string that was read
;  - .C:              set if no input was given (e.g. <-)
.proc edit_gets
@result_offset=r8
@len=r9
	stxy getsvec

	; save insert mode etc.
	lda zp::editor_mode
	pha
	lda text::insertmode	; save current insertion mode
	pha

	lda #MODE_INSERT
	sta zp::editor_mode
	jsr use_insert_cursor

	ldx zp::curx
	stx @result_offset	; offset to the user-input in line buffer
	lda #$00
	sta mem::linebuffer,x

	jmp @redraw
@getloop:
	jsr text::update

@getk:	jsr @callgets		; call key-get func
	cmp #$00
	beq @getloop

	pha
	jsr cur::off
	pla

	cmp #$09		; TAB
	beq @getloop		; don't allow tabs in gets
	cmp #K_LEFT
	bne :+
@left:	ldx #$ff
	ldy #$00
	jsr cur::move
	jmp @redraw
:	cmp #K_RIGHT
	bne :+

@right:	ldx zp::curx
	lda mem::linebuffer,x
	beq @redraw
	jsr cur::right
	jmp @redraw

:	cmp #$80		; > $80 -> not printable
	bcs @getloop
	cmp #K_RETURN
	beq @done
	cmp #K_QUIT		; (done)
	beq @exit
	cmp #K_DEL
	beq :+			; let DELETE through
	jsr key::isprinting
	bcs @getloop		; don't print if not printable
:	jsr text::putch
@redraw:
	jsr draw_active_line
	jsr cur::on
	jmp @getloop

@done:	clc			; clear carry for success
	lda #$00
	sta mem::linebuffer,x	; terminate buffer
@exit:				; carry is implicitly set by CMP for ==
	php			; save success state
	jsr cur::off		; turn off the cursor

	; move the read text into $100
	ldx @result_offset
@saveres:
	lda mem::linebuffer,x
	sta $100,x
	beq :+
	inx
	bne @saveres

:	stx @len		; store the length of the string
	jsr cur::off

	; get address of the result ($1xx)
	ldx @result_offset
	ldy #$01

	plp			; get success state
	pla
	sta text::insertmode	; restore insert mode
	pla
	sta zp::editor_mode	; restore editor mode
	lda @len
	rts

@callgets:
	jmp (getsvec)
.endproc

;*******************************************************************************
; GO BASIC
; Resumes the debugged program or enters BASIC with an editor return NMI
.proc go_basic
	JUMPMAIN __debug_go_basic
.endproc

;*******************************************************************************
; MEM CONFIG
; Opens the memory and drive configuration window
.proc mem_config
	JUMPMAIN drivecfg::edit
.endproc

;*******************************************************************************
; READINPUT
; Reads command input and returns it (0-terminated) in mem::linebuffer
; a prompt may be given in the address XY. If XY is 0, a ':' will be
; used
; IN:
;  - .XY: a prompt to display or $0000 for no prompt
; OUT:
;  - .XY: address to the buffer that was read
;  - .C: set if no input was read (the user pressed <-)
.proc readinput
@prompt        = zp::editortmp
@result_offset = zp::editortmp+2
	stxy @prompt
	jsr cur::off
	jsr text::savebuff
	jsr text::clrline

	pushcur			; save the cursor state

	ldy #$00
	iszero @prompt
	beq @terminate_prompt

	; read the user prompt into the linebuffer
:	lda (@prompt),y
	beq @terminate_prompt
	sta mem::linebuffer,y
	iny
	bne :-			; branch always

@terminate_prompt:
	;lda #$00
	sta mem::linebuffer+1,y	; 0-terminate prompt
	lda #':'
	sta mem::linebuffer,y
	iny
	sty cur::minx
	sty zp::curx

	lda status_row
	sta zp::cury
	jsr text::drawline	; clear line & display prompt
	ldxy #key::getch	; key-input callback
	jsr edit_gets		; read the user input
	php			; save success state
	stx @result_offset	; save LSB of the result address ($01xx)

	lda #LINESIZE
	sta cur::maxx		; restore cursor x limit

	jsr text::restorebuff
	ldx @result_offset	; set .X to LSB of buffer
	ldy #$00
	sty cur::minx		; reset minx
	iny			; set .Y to 1 (MSB of result)

	plp			; get success state
	popcur			; restore cursor

	rts
.endproc

;*******************************************************************************
; ONKEY_CMD
; Handles a keypress from the user in COMMAND mode
.proc onkey_cmd
	jsr handle_universal_keys
	bcs @done

	ldx #$01
	stx cmdreps		; init reps to 1
@getreps:
	cmp #K_QUIT
	beq @done

	; check if a number is given (to repeat the following commands)
	jsr key::isdec
	bcc @check_cmds
	cmp #'0'
	beq @check_cmds		; don't handle 0
	jsr buffer_key		; add digit to the input buffer
	sec
	sbc #'0'
	sta cmdreps

	jsr key::waitch		; get another key for the command to do cmdreps times

@check_cmds:
	ldy #numcommands-1
:	cmp commands,y
	beq @found
	dey
	bpl :-
	rts			; no key found

@found:	; if we're in RO mode, make sure command can be run
	lda readonly
	beq :+			; not in RO mode -> continue to run command

	; if in RO mode, and command is an RW one, just return
	cpy #num_rw_commands
	bcc @done

:	lda command_vecs_lo,y
	sta zp::jmpvec
	lda command_vecs_hi,y
	sta zp::jmpvec+1

:	jsr @dorep
	dec cmdreps
	bne :-
@done:	rts

; repeat the command for the number of reps the user requested
@dorep: jmp (zp::jmpvec)
.endproc

;*******************************************************************************
; ENTER_INSERT
; Enters INSERT mode
.proc enter_insert
	lda #MODE_INSERT
	cmp mode
	beq @done

	; if leaving VISUAL mode, clear the selection highlight
	jsr is_visual
	bne @novis
	lda #CUR_NORMAL
	sta cur::mode
	jsr refresh		; unhighlight the selection

@novis:	lda #MODE_INSERT
	sta mode
	jsr use_insert_cursor
	lda #'i'
	sta text::statusmode
	jsr sync_cur
@done:	rts
.endproc

;*******************************************************************************
; LEAVE INSERT
; Completes the current line, then returns to COMMAND mode.
.proc leave_insert
	lda mode
	cmp #MODE_INSERT
	bne @done

	lda fmt::enable
	beq @done
	jsr check_current_line	; validate/format line

@done:	jmp enter_command
.endproc

;*******************************************************************************
; CANCEL
; If not in COMMAND mode, just enters command mode
; If already in command mode: clears auxiliary views (if any active), errors,
; etc.
; Calling this from within a command handler (e.g. command_asm) will do the
; latter as the editor is guaranteed to already be in COMMAND mode.
cancel = enter_command

;*******************************************************************************
; CLOSE WINDOWS
; Closes all open windows and restores the editor to occupy the full screen
.proc close_windows
	CALLMAIN gui::closeall		; close any open windows
	; fall through to reset_size
.endproc

;*******************************************************************************
; RESET SIZE
; Resets the display to the largest size
.proc reset_size
	lda debugging
	beq :+

	ldx #DEBUG_MESSAGE_LINE
	lda dbg::extended_state		; is debugger showing extended state?
	beq @dbgrows			; if not, use normal base for status row
	ldx #DEBUG_MESSAGE_LINE_EXT	; if os, use base for extended display
@dbgrows:
	stx status_row
	dex
	stx height
	stx gui::baserow	; windows sit above the debug info rows
	jmp refresh

:	lda #STATUS_ROW
	sta status_row
	lda #EDITOR_HEIGHT
	sta height
	lda #STATUS_ROW-1
	sta gui::baserow	; windows sit above the status row
	jmp refresh
.endproc

;*******************************************************************************
; COMMAND YANK
; In SELECT mode, copies the selected text to the copy buffer. If not in SELECT
; mode, does nothing
.proc command_yank
	jsr yank
	bcc @done
	cmp #$00		; was there anything to yank?
	beq @done		; if selection was just empty, no error to report
	jsr report_typein_error

@done:	; fall through to enter_command
.endproc

;*******************************************************************************
; ENTER_COMMAND
; Enters COMMAND mode
.export __edit_enter_command = enter_command
.export __edit_visual_pos    = visual_start_pos
.proc enter_command
	lda mode
	cmp #MODE_COMMAND
	clc
	beq @ret

	lda #CUR_NORMAL
	sta cur::mode

	jsr is_visual
	bne @left

	jsr refresh	; unhighlight selection (if we were in VISUAL mode)

; entering command mode moves us one character to the left
@left:	; if we're on a TAB, move cursor to the end of it
	lda mode
	cmp #MODE_INSERT
	bne :+

	; if we were in INSERT mode, we need to move the cursor back one char
	jsr src::left

:	lda #MODE_COMMAND
	sta mode

@done:  lda #'c'
	sta text::statusmode
	jsr use_replace_cursor	; set cursor to the "REPLACE" one
	jsr sync_cur
	clc			; OK

@ret:	rts			; <- enter_visual
.endproc

;*******************************************************************************
; ENTER VISUAL
; Enters VISUAL mode
.proc enter_visual
	jsr is_visual
	beq :-			; -> RTS (already in VISUAL mode)

	jsr cur::off		; replace the blinking cursor with a cached highlight

	lda #MODE_VISUAL
	sta mode
	lda #CUR_SELECT
	sta cur::mode
	jsr use_replace_cursor	; set cursor to the "REPLACE" one
	jsr cur::on

	; save current editor position
	jsr src::currline
	stxy visual_start_line

	; save PHYSICAL cursor position where selection began
	lda zp::curx
	sta visual_start_x

	lda #'v'
	sta text::statusmode

	; save current source position
	jsr src::pos
	stxy visual_start_pos
:	rts				; <- enter_visual_line
.endproc

;*******************************************************************************
; ENTER VISUAL LINE
; Enters VISUAL_LINE mode
.proc enter_visual_line
	jsr is_visual
	beq :-				; already in VISUAL mode

	jsr enter_visual		; set the usual VISUAL mode state
	jsr cur::off
	lda #MODE_VISUAL_LINE
	sta mode
	jsr use_replace_cursor	; set cursor to the "REPLACE" one

	jsr home			; go to column 0

	; LINE selection always begins at column 0
	lda #$00
	sta visual_start_x

	; save current source position
	jsr src::pos
	stxy visual_start_pos

	lda #'l'
	sta text::statusmode

	jmp rvs_current_line
.endproc

;*******************************************************************************
; REPLACE
.proc replace
	lda #MODE_INSERT
	sta mode
	jsr use_replace_cursor	; set cursor to the "REPLACE" one
	lda #CUR_NORMAL
	sta cur::mode
	lda #'r'
	sta text::statusmode
:	rts			; <- replace_char
.endproc

;*******************************************************************************
; REPLACE_CHAR
.proc replace_char
	jsr key::waitch		; get the character to replace with
	jsr key::isprinting
	bcs :-			; do nothing if not printable
	jsr insert
	jmp ccleft
.endproc

;*******************************************************************************
; INSERT_START
; moves cursor to the first non-whitespace character of the line and enters
; INSERT mode
.proc insert_start
	jsr enter_insert

	; fall through to home_col
.endproc

;*******************************************************************************
; HOME COL
; Moves cursor to the first non-whitespace character on the line
.proc home_col
	jsr home
@l1:	jsr src::after_cursor
	jsr util::is_whitespace
	bne @done
	jsr ccright
	bcc @l1
@done:	rts
.endproc

;*******************************************************************************
; APPEND_CHAR
; Moves the cursor after the current character and enters INSERT mode
.proc append_char
	jsr enter_insert
	jsr src::before_newl
	beq @done
	jsr src::right
@done:	jmp sync_cur
.endproc

;*******************************************************************************
; END_OF_WORD
; Moves the cursor to the end of the current "word"
.proc endofword
	jsr advance_whitespace
@l0:	jsr ccright
	bcs @done
	jsr src::after_cursor
	jsr util::isalphanum
	bcc @l0
	jsr ccleft	; move back to the last char
@done:	rts
.endproc

;*******************************************************************************
; APPEND_TO_LINE
; Moves the cursor to the end of the line and enters INSERT mode
.proc append_to_line
	jsr enter_insert
	; fall through to end_of_line
.endproc

;*******************************************************************************
; END_OF_LINE
; Moves the cursor to the end of the current line
.proc end_of_line
@l0:	jsr src_right
	bcc @l0
	jmp sync_cur
.endproc

;*******************************************************************************
; PREV EMPTY LINE
; Moves the cursor to the last empty line. Empty lines are used as logical
; separators
.proc prev_empty_line
	jsr src::pushp
@l0:	jsr src::up
	bcs goto_src_pos
	jsr src::after_cursor
	cmp #$0d
	bne @l0
	beq goto_src_pos	; branch always
.endproc

;*******************************************************************************
; NEXT EMPTY LINE
; Moves the cursor to the next empty line. Empty lines are used as logical
; separators
.proc next_empty_line
	jsr src::pushp
@l0:	jsr src::down
	bcs goto_src_pos
	jsr src::after_cursor
	cmp #$0d
	bne @l0
	; fall through to goto_src_pos
.endproc

;*******************************************************************************
; GOTO SRC POS
; Restores the last pushed source position and moves the cursor to the line
; and column the source was at before restoring
.proc goto_src_pos
@line=r8
@col=rd
	jsr src::currline
	stxy @line
	lda zp::srcx
	sta @col

	jsr src::popgoto
	jsr jumps::begin
	ldxy @line
	lda @col
	jsr goto_line_col
	jmp jumps::commit
.endproc

;*******************************************************************************
; MATCH BRACKET
; Moves the cursor to the corresponding matching bracket from the one under the
; cursor. This is either the  '(', ')', or '[', and ']' pair
.proc match_bracket
@depth=ra
@open=rb
@close=rc
@fwd=re
	jsr src::after_cursor
	ldy #$03

	; check if cursor is on a bracket
:	cmp @brackets,y
	beq @init
	dey
	bpl :-
	rts			; not on a bracket

@init:	; get the bracket that pairs with the one under the cursor
	sta @open
	tya
	eor #$02
	tay
	lda @brackets,y
	sta @close
	tya
	and #$02
	sta @fwd		; nonzero if pair is a closer (scan forward)

	lda #$01
	sta @depth
	jsr src::pushp

; seek forward until the bracket's nesting depth reaches 0
@l0:	lda @fwd
	bne @next
	jsr src::prev
	bcs @notfound
	bcc @chk		; branch always
@next:	jsr src::next
@chk:	jsr src::after_cursor
	bcs @notfound
	cmp @open
	bne :+
	inc @depth
:	cmp @close
	bne @l0
	dec @depth
	bne @l0

	jsr sync_x
	jmp goto_src_pos

@notfound:
	jsr src::popgoto
	jmp beep::short

; opening bracket followed by their matching closing bracket in same order
@brackets: .byte "([)]"
.endproc

;*******************************************************************************
; BEGINWORD
; Moves to the beginning of the current "word" if the cursor is in the middle
; of one or the previous "word" if the cursor is between "words" or at the
; beginning of one.
.proc beginword
	jsr retreat_whitespace
@l0:	jsr ccleft
	bcs @done
	jsr src::atcursor
	jsr util::isalphanum
	bcc @l0
@done:	rts
.endproc

;*******************************************************************************
; NEWL
; Inserts a newline at the current cursor position
; The indentation flag is ignored (line will not be indented)
.proc newl
	lda #errlog::SPLIT_LINE
	; fall through
.endproc

;*******************************************************************************
; INSERT NEWLINE
; IN:
;  - .A: flag whether this splits a line or opens a blank line above/below it
; OUT:
;  - .C: set if insertion failed
.proc insert_newline
	pha
	jsr is_readonly
	bne @insert
	pla
	jmp begin_next_line

@insert:
	pla
	jsr errlog::insertion_mode
	lda #$0d
	jsr src::insert
	php
	pha
	lda #errlog::SPLIT_LINE
	jsr errlog::insertion_mode
	pla
	plp
	bcc @scroll
	jmp edit_failed

@scroll:
	jsr scroll_line
	RETURN_OK
.endproc

;*******************************************************************************
; BEGIN_NEXT_LINE
.proc begin_next_line
	jsr ccdown
	jmp home
.endproc

;*******************************************************************************
; DELETE TO BEGIN (d0)
; Deletes everything from the current cursor position to the beginning of the
; line
.proc delete_to_begin
	jsr text::bufferon
	jsr enter_insert
:	jsr src::start
	beq @done
	jsr src::atcursor
	cmp #$0d
	beq @done
	jsr backspace
	jmp :-
@done:	jsr text::bufferoff
	jsr draw_active_line
	jmp enter_command
.endproc

;*******************************************************************************
; DELETE LINE (dd)
; Deletes the entire contents of the line that the cursor is on and scrolls
; everything below it up.
.proc delete_line
	; delete the contents of the current line
	jsr src::lineend	; go to end of line
	jsr buff::clear		; clear copy buffer

@l0:	jsr src::atcursor
	cmp #$0d
	beq @moveup
	jsr src::backspace
	bcs @sof		; break if at start of source buffer
	jsr buff::putch		; put character that was deleted into copy buff
	jmp @l0

@sof:	; at start of the buffer, DELETE the newline (connecting the NEXT line)
	lda #errlog::DELETE_ABOVE
	jsr errlog::delete_linebreak
	jmp @cont

@moveup:
	; BACKSPACE to delete the newline character connecting the PREVIOUS line
	lda #errlog::DELETE_BELOW
	jsr errlog::delete_linebreak
	jsr src::down
	bcc @cont

	; end of buffer: clear the line we deleted
	lda zp::cury
	jsr hl_rowgone		; clearing the row takes any mark on it
	jsr scr::clrline
	dec zp::cury		; and don't leave cursor on same line (that line
	                        ; is gone now)
@cont:	inc zp::cury
	jsr bumpup
	jsr refresh_line	; refresh linebuffer with new line's contents

	; move cursor to first column on the new line
	; src::home matters when the last line was deleted: the source cursor
	; is left at the END of the previous line in that case
	jsr src::home
	jsr gotoindex0

	lda #MODE_VISUAL_LINE
	sta selection_type	; set copy mode to LINE
	jsr print_current_line
	jsr errlog::refresh
	JUMPMAIN gui::refresh
.endproc

;*******************************************************************************
; CHANGE LINE
; Deletes everything from the current character under the cursor to the end of
; the line and enters insert mode.
.proc change_line
	jsr delete_to_end
	jmp append_char
.endproc

;*******************************************************************************
; SUB CHAR
; Deletes the character under the cursor and enters insert mode.
.proc sub_char
	jsr delete_char
	jmp enter_insert
.endproc

;*******************************************************************************
; SUB LINE
; Deletes the contents of the line that the cursor is on and enters insert mode.
.proc sub_line
	jsr home
	jsr delete_to_end
	jmp enter_insert
.endproc

;*******************************************************************************
; DELETE CHAR
; Deletes the character under the cursor
.proc delete_char
	jsr clear_char_copy
	jsr delch
	bcc @ok
	rts

@ok:	jmp redraw_to_end_of_line
.endproc

;*******************************************************************************
; DELETE TO END
; Deletes everything from the character under the cursor to the end of the line
.proc delete_to_end
	jsr clear_char_copy
@l0:	jsr delch
	bcc @l0
	jsr src::after_cursor
	jsr buff::reverse
	jmp redraw_to_end_of_line
.endproc

;*******************************************************************************
; DELETE WORD
; This is a subcommand of the 'd' (delete) command.
; The behavior depends on the character under the cursor.
; If starting on:
; 1. Whitespace: deletes until the next non-whitepspace char
; 2. An alphanumeric character: deletes til the first NON-alphanumeric char
; 3. A non-alphanumeric character: deletes til the first alphanumeric char (or
;    whitespace)
.proc delete_word
	jsr clear_char_copy

	; if we're on an alphanum char, end on the first non-alphanum char
	; if we're NOT on an alphanum char, end on the first alphanum char
	jsr src::after_cursor
	jsr util::is_whitespace
	beq @whitespace
	jsr util::isalphanum
	bcc @alphanum

@nonalphanum:
	jsr src::after_cursor
	jsr util::is_whitespace
	beq @done
	jsr util::isalphanum
	bcc @done
	jsr delch
	bcc @nonalphanum
	bcs @done

@whitespace:
	jsr src::after_cursor
	jsr util::is_whitespace
	bne @done
	jsr delch
	bcc @whitespace
	bcs @done

@alphanum:
	jsr src::after_cursor
	jsr util::is_whitespace
	beq @done
	jsr util::isalphanum
	bcs @done
	jsr delch
	bcc @alphanum

@done:  jsr buff::reverse
	jmp redraw_to_end_of_line
.endproc

;*******************************************************************************
; CLEAR CHAR COPY
; Clears the clipboard and selects VISUAL (character) paste mode.
.proc clear_char_copy
	lda #MODE_VISUAL
	sta selection_type
	jmp buff::clear
.endproc

;*******************************************************************************
; PASTE BELOW
; Pastes the contents of the copy buffer to the line below the cursor
.proc paste_below
	lda selection_type
	cmp #MODE_VISUAL_LINE
	beq :+
	jsr buff::len
	txa
	bne :+
	tya
	bne :+
	RETURN_OK

:	jsr exit_visual

	lda selection_type
	cmp #MODE_VISUAL
	beq @vis

@line:	jsr open_line_below_noindent
	bcs @failed
	jmp paste_buff

@vis:	; visual, move to next character and paste there
	jsr append_char
	jmp paste_buff

@failed:
	jsr enter_command
	sec
	rts
.endproc

;*******************************************************************************
; PASTE ABOVE
; Pastes the contents of the copy buffer to the line above the cursor
.proc paste_above
	lda selection_type
	cmp #MODE_VISUAL_LINE
	beq :+
	jsr buff::len
	txa
	bne :+
	tya
	bne :+
	RETURN_OK

:	jsr exit_visual

	lda selection_type
	cmp #MODE_VISUAL
	beq @vis

@line:	jsr open_line_above_noindent
	bcs @failed
	jmp paste_buff
@ret:	rts

@vis:	; visual mode, just paste
	jsr enter_insert
	jsr paste_buff
	bcs @ret
	jsr buff::lines_copied
	bcs @ret
@leftsync:
	jsr src::left
	jmp sync_cur		; re-sync physical cursor after src::left

@failed:
	jsr enter_command
	sec
	rts
.endproc

;*******************************************************************************
; VALIDATE PASTE
; Checks if the paste can be completed at the cursor's current position
; OUT:
;  - .C: set if the cursor cannot be completed based on the current cursor pos
.proc validate_paste
@splitindex=re
@posttext=$100
	lda selection_type
	cmp #MODE_VISUAL
	beq @validate

	; if pasting from visual LINE mode, we won't be affecting any existing
	; lines- return OK
	RETURN_OK

@validate:
	; we must consider 2 cases:
	; 1) if there's no newline in our paste:
	;      then [ pretext | paste | posttext ]
	;    must all fit in one line
	; 2) if there is a newline:
	;       then [pretext | paste[0] ] and [ paste[n] | posttext ]
	;    must all fit in one line (where paste[0] is the first line of
	;    our copy buffer and paste[n] is the last)

	; first, get the index we are "splitting" at
	jsr text::char_index
	sty @splitindex

	; save the part of the line after the split, we call this "posttext"
	ldx @splitindex		; get index of text to save
	ldy #$00
:	lda mem::linebuffer,x
	sta @posttext,y
	beq @copydone
	inx
	iny
	bne :-

@copydone:
	jsr text::savebuff
	jsr buff::push

	; populate mem::linebuffer with [ pretext | paste[0] ], we will need
	; this to validate both cases
	lda @splitindex
	clc
	adc #<mem::linebuffer
	tax
	lda #>mem::linebuffer
	adc #$00
	tay
	jsr buff::getline	; append paste[0] to the linebuffer
	bcc :+
	clc
	bcc @done		; buffer is empty (paste is NOP)

:	jsr text::rendered_line_len	; check length of [pretext | paste[0]]
	bcs @done			; oversized -> return

	; is there a newline in the lines we're pasting?
	jsr buff::lines_copied
	bcs @case2		; if there is a newline, continue to case 2

@case1:	; validate case 1: build [ pretext | paste[0] | posttext ] and make
	; sure it is not oversized
	; since we already have [ pretext | paste[0] ] in the linebuffer, just
	; append posttext to the linebuffer and check it
	jsr text::linelen
	ldy #$00
:	lda @posttext,y
	sta mem::linebuffer,x
	beq @checklen
	iny
	inx
	bne :-
	beq @checklen		; should be unreachable

@case2:	; validate case 2: build [ pretext | paste[0] ] and
	; [ posttext | paste[n]] and make sure it is not oversized
	; we've already validated [ pretext | paste[0] ],
	; make sure [paste[n] | posttext] isn't too big
	ldxy #mem::linebuffer
	jsr buff::lastline
	bcc @cont
	clc
	bcc @done		; last line empty -> return OK

	; copy posttext to the end of the linebuffer
@cont:	ldx #$00
:	lda @posttext,x
	sta mem::linebuffer,y
	beq @checklen
	inx
	iny
	bne :-

@checklen:
	; get the line length- .C will be set if oversized
	jsr text::rendered_line_len
@done:	php
	jsr text::restorebuff
	jsr buff::pop
	plp
	rts
.endproc

;*******************************************************************************
; PASTE BUFF
; Inserts the contents of the buffer at the current cursor position and returns
; to command mode
; OUT:
;   - .C: set if the paste could not be completed (e.g. no room)
.proc paste_buff
	jsr validate_paste
	bcc @paste

	jsr beep::short
	jsr enter_command
	sec
	rts

@paste:	jsr buff::push
	jsr src::pushp

	; insert pasted lines
@line:	ldxy #mem::linebuffer
	jsr buff::getline
	bcs @complete
	jsr paste_insertline
	bcs @failed
	jmp @line

@complete:
	lda selection_type
	cmp #MODE_VISUAL_LINE
	beq @origin
	jsr buff::lines_copied
	bcs @origin

	jsr src::popp
	jsr src_right
	jmp @redraw

;-------------------------------------------------------------------------------
@origin:
	jsr src::popgoto
@redraw:
	jsr buff::pop
	jsr refresh_line
	jsr enter_command
	jsr refresh_below
	RETURN_OK

;-------------------------------------------------------------------------------
@failed:
	jsr @origin
	lda #ERR_BUFFER_FULL
	jmp edit_failed
.endproc

;*******************************************************************************
; PASTE INSERTLINE
; Inserts a clipboard line and its optional newline. Removes the incomplete
; line if the source buffer fills up.
; IN:
;  - r9: address of the line
;  - .A: $0d if the line ends with a newline, otherwise zero
; OUT:
;  - .C: set if the source buffer is full
.proc paste_insertline
	pha
	ldxy r9
	jsr src::insertline
	bcc @newline
	pla
	jmp @undo

@newline:
	pla
	cmp #$0d
	bne @ok
	tya
	pha
	lda #$0d
	jsr src::insert
	pla
	tay
	bcs @undo
@ok:	RETURN_OK

@undo:	tya
	beq @failed
	pha
	jsr src::backspace
	pla
	tay
	dey
	jmp @undo

@failed:
	sec
	rts
.endproc

;*******************************************************************************
; COMMAND_MOVE_SCR
; Accepts another key and moves the screen around depending on what that key is:
;  - l: pan VIEW_SCROLL_STEP columns toward the right of the source
;  - h: pan VIEW_SCROLL_STEP columns toward the left of the source
.proc command_move_scr
	jmp viewport::command
.endproc

;*******************************************************************************
; YANK
; In SELECT mode, copies the selected text to the copy buffer. If not in SELECT
; mode, does nothing
; Leaves the source cursor at the beginning of the selection
; OUT:
;  - .C:		set if selection was not able to be yanked
;  - zp::editortmp+1:	address of the beginning of the selection
;  - zp::editortmp+3:	address of the end of the selection
.proc yank
@cur      = zp::editortmp+1
@end      = zp::editortmp+3
@moveback = zp::editortmp+5	; flag to move to beginning of selection
	jsr is_visual
	beq @yank_selection

; if not in visual mode, prompt for another key
@prompt:
	lda #$79		; #'y'
	jsr buffer_key
	jsr key::waitch
	cmp #$79	; if yy was entered, yank current line
	beq :+
	RETURN_OK

:	; clear the current contents of the copy buffer
	jsr buff::clear

	; go to the end of the line and copy everything to the start of it
	jsr src::pushp		; save source position to restore when done
	jsr src::lineend

;--------------------------------------
; yy (yank line)
@yankline:
	lda #MODE_VISUAL_LINE
	sta selection_type
	jsr src::left
	bcs @yydone
	jsr buff::putch
	bcc @yankline
@yydone:
	jsr src::popgoto	; restore source position (cursor is unmoved)
	RETURN_OK

;--------------------------------------
; visual mode, copy the selected text
@yank_selection:
	; get the bounds of the text we're copying
	jsr src::pushp
	jsr get_selection_bounds
	bcc @doyank			; if something is selected, continue

	; nothing was selected; restore the cursor and return .C set with
	; no error code (.A=0) so callers know not to delete/paste anything
	jsr @restoresrc
	lda #$00
	sec
	rts

@doyank:
	jsr buff::clear			; clear current contents of copy buffer

	; set the selection type so we know how to handle the eventual paste
	lda mode
	sta selection_type

	; a LINE selection of an empty line has end < start: nothing to copy
	; (the copy buffer is left empty and delete will remove just the line)
	jsr src::pos
	txa			; positions wrap at 64K: compare signed
	cmp @cur
	tya
	sbc @cur+1
	bmi @restoresrc

@copy:	jsr src::atcursor	; get next char to copy
	cmp #$00		; EOF?
	bne :+			; if !EOF -> continue
	lda #$0d		; use newline char for EOF marker
:	jsr buff::putch		; add the character to the copy buffer
	bcc @next		; continue (if buffer didn't overflow)

	; copy selection is too large, return an error
	jsr @restoresrc
	RETURN_ERR ERR_COPY_TOO_BIG

@next:	jsr src::pos
	cmpw @cur		; are we back at the START of the selection yet?
	beq @restoresrc		; if so, we're done copying
	jsr src::prev		; if not, move to previous char
	bcc @copy		; and repeat til done

@restoresrc:
	jsr src::popgoto	; restore source cursor
	lda @moveback		; do we need to move to top of selection?
	beq @done		; if end was also the top, no

@movetostart:
	; move back to the line the selection began on
	ldxy visual_start_line
	jsr edit_gotoline

	; restore the source column where selection began
	ldxy visual_start_pos
	jsr src::goto

@done:	lda mode
	cmp #MODE_VISUAL_LINE
	bne :+
	jsr src::home		; VISUAL LINE, move to column 0
:	jmp enter_command	; done YANKing, return to COMMAND mode
.endproc

;*******************************************************************************
; GET SELECTION BOUNDS
; Returns the start and stop source positions for the current selection
; Leaves the source buffer cursor at the end of the selection
;
; OUT:
;  - .C:              set if nothing is selected
;  - zp::editortmp+1: the beginning of the selection
;  - zp::editortmp+3: the end position
;  - zp::editortmp+5: flag to move back to start of selection (if start was
;                     above current location)
.proc get_selection_bounds
@cur=zp::editortmp+1
@end=zp::editortmp+3
@moveback=zp::editortmp+5	; flag to move to beginning of selection
	lda #$00
	sta @moveback

	jsr src::pos		; get the current source position
	stxy @cur
	ldxy visual_start_pos	; get the source position we started at
	stxy @end

	lda mode
	cmp #MODE_VISUAL_LINE
	beq @compare

	cmpw @cur
	bne @compare

	; equal endpoints select one character, unless the cursor is at EOF
	jsr src::end
	bne @compare
	sec
	rts

@compare:
	ldxy @end
	txa		; positions wrap at 64K: compare signed
	cmp @cur
	tya
	sbc @cur+1
	bpl @cont	; end >= cur, don't swap

	; end < cur; swap them
	lda @cur
	sta @end
	lda @cur+1
	sta @end+1
	stxy @cur
	inc @moveback	; flag that we don't need to move source cursor

@cont:	lda mode
	cmp #MODE_VISUAL_LINE	; are we selecting in LINE mode?
	bne @ok

@line:	ldxy @cur
	jsr src::goto

	jsr src::home	; if cursor is not at start of line, move it there
	jsr src::pos
	stxy @cur
	incw @cur	; copy range begins after the line's start position

	ldxy @end
	jsr src::goto
	jsr src::lineend	; if selecting the whole line, go to end of it
	jsr src::pos
	stxy @end
	RETURN_OK

@ok:	incw @cur
	; Update end pointer:
	; the source pos ends on the character BEFORE the one we want to copy
	incw @end
	ldxy @end
	jsr src::goto	; go to the end of the selection to copy
	clc		; ok
@done:	rts
.endproc

;*******************************************************************************
; COMMENT OUT
; Prompts for a key and generates a banner comment above/below based on that
; input.
.proc comment_out
	jsr key::waitch	; get a key to decide what to comment out

	cmp #$3b	; if another comment, generate a banner
	bne @check_ban_up
	jsr text::linelen

	dex
	bpl @ban_down	; if line is not empty open line and add banner to it
@ban_cur:
	jsr enter_insert
	jsr comment_banner
	jmp newl

@ban_down:
	jsr open_line_below_noindent
	jsr comment_banner
	jmp ccup

@check_ban_up:
	cmp #$5d	; SHIFT + ; (generate banner above)
	bne @done
	jsr open_line_above_noindent
	jsr comment_banner
	jmp ccdown

@done:	rts
.endproc

;*******************************************************************************
; COMMENT BANNER
; Draws LINESIZE ';'s at the current cursor position
.proc comment_banner
	jsr text::bufferon
	ldx #LINESIZE
:	lda #';'
	jsr insert
	dex
	bne :-

	jsr draw_active_line
	jmp text::bufferoff
.endproc

;*******************************************************************************
; WORD ADVANCE
; Advances the cursor/source to the next word
.proc word_advance
	jsr src::end
	beq @done
@l0:	jsr ccright
	bcs @done
	jsr src::after_cursor
	jsr util::isseparator
	bne @l0

	jsr advance_whitespace
@done:	rts
.endproc

;*******************************************************************************
; RETREAT WHITESPACE
; Moves the cursor backwards over any whitespace
.proc retreat_whitespace
@l0:	jsr ccleft
	bcs @done
	jsr src::atcursor
	jsr util::is_whitespace
	beq @l0
@done:	rts
.endproc

;*******************************************************************************
; ADVANCE WHITESPACE
; Moves the cursor over whitespace
.proc advance_whitespace
@l0:	jsr ccright		; move after separator
	bcs @done
	jsr src::after_cursor
	jsr util::is_whitespace
	beq @l0
@done:	rts
.endproc

;*******************************************************************************
; GOTO_START
; Accepts another key and, if it is 'g', moves to the start of the buffer.
.proc goto_start
	lda #$67		; #'g'
	jsr buffer_key
	jsr key::waitch
	cmp #$64		; 'd' (goto definition)
	beq @gotodef
	cmp #$67		; get second 'g' to confirm movement
	bne @ret

@top:	ldxy #1
	jmp jump_line

;-------------------------------------------------------------------------------
@gotodef:
	jmp discover::go
@ret:	rts

.endproc

;*******************************************************************************
; JOIN LINE
; Joins the contents of the line below the current one with the current line
; For example if the cursor is on the line 'a' in the diagram below
;   [  a   ][$0d]
;   [     b    ]
; The result, after calling this procedure will be a single line like this:
;   [  a   ][     b    ]
; If the rendered length of the joined line would exceed MAX_LINE_LEN,
; this operation does nothing
.proc join_line
	jsr make_joined_line
	bcs :-			; can't join -> rts

	jsr print_current_line	; redraw the join and its errors
	inc zp::cury
	jsr bumpup

	jsr src::before_newl
	bne @sync		; not at end of the line -> position is valid
	jsr src::left		; brought up line was empty, back up a character
@sync:	jmp sync_cur
.endproc

;*******************************************************************************
; MAKE JOINED LINE
; Joins the contents of the line below the current one with the current line
; For example if the cursor is on the line 'a' in the diagram below
;   [  a   ][$0d]
;   [     b    ]
; The result, after calling this procedure will be a single line like this:
;   [  a   ][     b    ]
; If the rendered length of the joined line would exceed MAX_LINE_LEN,
; this operation does nothing
.proc make_joined_line
	jsr exit_visual
	jmp viewport::join
.endproc

;*******************************************************************************
; OPEN LINE ABOVE NO INDENT
; Opens a line above the cursor without indenting
.proc open_line_above_noindent
	lda autoindent
	pha
	lda #$00
	sta autoindent		; temporarily overwrite autoindent flag
	jsr open_line_above
	pla
	sta autoindent		; restore autoindent flag
	rts
.endproc

;*******************************************************************************
.proc open_line_above
	jsr enter_insert
	jsr home
	jsr src::after_cursor
	pha

	lda #errlog::BLANK_ABOVE
	jsr insert_newline
	bcc :+
	pla			; discard the indentation hint on failure
	rts

:	jsr print_current_line	; restore mapped errors on the line
	jsr ccup		; go up

	pla			; did line start with TAB?
	cmp #$09
	bne @done

	; indent if auto-indent is enabled
	ldx autoindent
	beq @done
	jsr insert
@done:	RETURN_OK
.endproc

;*******************************************************************************
; OPEN_LINE_BELOW_NO_INDENT
; See OPEN_LINE_BELOW.  This entry point will not indent regardless of the
; contents of the current line
.proc open_line_below_noindent
	lda autoindent
	pha
	lda #$00
	sta autoindent		; temporarily overwrite autoindent flag
	jsr open_line_below
	pla
	sta autoindent		; restore autoindent flag
	rts
.endproc

;*******************************************************************************
; OPEN_LINE_BELOW
; Creates a new empty line below the current one. This entry point will indent
; based on the contents of the current line.  If it starts with a TAB, the new
; line will begin with a TAB.
.proc open_line_below
	jsr enter_insert
	jsr end_of_line		; move to end of current line
	lda #errlog::BLANK_BELOW
	jmp insert_newline
.endproc

;*******************************************************************************
; VIEW SYMBOLS
; Enters the symbol viewer
view_symbols = symview::open

;*******************************************************************************
; VIEW MACROS
; Enters the macro viewer
.proc view_macros
	lda mac::num
	bne :+
	ldxy #strings::nomacros
	jmp report_error
:	JUMP FINAL_BANK_MACROS, mac::view
.endproc

;*******************************************************************************
; SHOW LOG
; Sets the current buffer to the special LOG buffer
; If the LOG is already active, switches back to the buffer that the user was
; on when they activated the LOG.
.proc show_log
	lda log::written
	bne :+
	ldxy #strings::nolog
	jmp report_error

:	lda #LOG_BUFFER
	cmp src::activebuff	; is log already open?
	bne @open

	; switch back to the buffer we were on when the log opened
	lda @buffsave
	bpl @set		; restore that buffer (and its saved cursor)

@open:	ldx src::activebuff
	stx @buffsave
	lda #LOG_BUFFER
	jsr src::forceset
	; open the log at its first line (it's left at the bottom after writing)
	jsr src::rewind
	lda #$00
	sta zp::curx
	sta zp::cury
	jmp @refresh

@set:	jsr src::forceset
@refresh:
	jsr buffer_selected
	jsr line_navigated
	jmp refresh
.PUSHSEG
.BSS
@buffsave: .byte 0
.POPSEG
.endproc

;*******************************************************************************
; HANDLE_UNIVERSAL_KEYS
; Handles keys that behave the same regardless of which mode the editor is in
; IN:
;  - .A: the key to handle
; OUT:
;  - .C: set if the key was handled or clear if the caller must handle it
.export __edit_universal_key
__edit_universal_key:
.proc handle_universal_keys
	ldx #@num_special_keys-1
@l0:	cmp @specialkeys,x
	beq @special
	dex
	bpl @l0

@normal:
	RETURN_OK	; not a universal key code; return to be handled

@special:
	; check if the command is valid within a GUI window and if a GUI window
	; is open
	cpx #@num_editor_only_keys
	bcs @run			; key is valid in GUI -> always run
	ldy gui::infocus
	bne @normal			; if in a GUI, this key is not supported

@run:	lda @specialvecslo,x
	sta zp::jmpvec
	lda @specialvecshi,x
	sta zp::jmpvec+1
	jsr zp::jmpaddr
	sec		; key was handled
	rts

;-------------------------------------------------------------------------------
.PUSHSEG
.segment "EDITCODE"	; read from the banked context
@specialkeys:
	.byte K_LEFT		; left
	.byte K_RIGHT		; right
	.byte K_UP		; up arrow
	.byte K_DOWN		; down
	.byte K_HOME		; HOME
	.byte K_ASM_DEBUG	; assemble
	.byte K_DEBUG		; debug
	.byte K_SWAP_WINS	; C= + w (focus windows)
	.byte K_LIST_SYMBOLS	; list symbols
	.byte K_VIEW_MACROS	; open macro viewer
	.byte K_VIEW_LOG	; open LOG
	.byte K_LINK            ; link program
	.byte K_BUILD		; build and link BUILD
	.byte K_CLOSE_BUFF	; close buffer
	.byte K_NEW_BUFF	; new buffer
	.byte K_SET_BREAKPOINT	; set breakpoint
	.byte K_JUMPBACK	; jump back
	.byte K_JUMPFORWARD	; jump forward

	.byte K_GOTO_BUFF1	; go-to buffer 1
	.byte K_GOTO_BUFF2	; go-to buffer 2
	.byte K_GOTO_BUFF3	; go-to buffer 3
	.byte K_GOTO_BUFF4	; go-to buffer 4
	.byte K_GOTO_BUFF5	; go-to buffer 5
	.byte K_GOTO_BUFF6	; go-to buffer 6
	.byte K_GOTO_BUFF7	; go-to buffer 7
	.byte K_GOTO_BUFF8 	; go-to buffer 8

	.byte K_NEXT_BUFF	; CTRL + l next buffer
	.byte K_PREV_BUFF	; CTRL + h previous buffer
	.byte K_UDG_EDIT	; C= + U activate udg editor
	.byte K_QUIT		; RUN/STOP (return to COMMAND mode)
	.byte K_GO_BASIC	; F1 (enter BASIC)
	.byte K_MEM_CONFIG	; F2 (edit memory configuration)

	.byte K_DISMISS_ERR
	.byte K_FORCE_NEWLINE
	.byte K_CHECK_LINE
	.byte K_WIN_GROW	; C= + k (grow the active window)
	.byte K_WIN_SHRINK	; C= + j (shrink the active window)
	.byte K_WIN_MAXIMIZE	; C= + z (maximize/restore the active window)
	.byte K_NEXT_ERR	; C= + e (next error)
	.byte K_WIN_HIDE	; C= + h (toggle rendering of the windows)
	.byte K_RESTORE	; RESTORE (close all windows)
	.byte K_NEXT_BANNER	; CTRL + ; (next comment banner)
	.byte K_PREV_BANNER	; CTRL + : (previous comment banner)

;-------------------------------------------------------------------------------
; commands below this point also work while a GUI window has focus
@num_editor_only_keys=*-@specialkeys

	.byte K_REFRESH		; refresh
	.byte K_NEXT_PAL
	.byte K_PREV_PAL
	.byte K_TOGGLE_FMT
	.byte K_VIS_WHITESPACE  ; C=-v toggle visual tabs
	.byte K_NEXT_DRIVE	; C= + + (next drive)
	.byte K_PREV_DRIVE	; C= + - (previous drive)

; these commands open a GUI window
	.byte K_SHOW_BUFFERS	; show buffers
	.byte K_MEMVIEW		; mem viewer/editor (same as while debugging)
	.byte K_BRKVIEW		; breakpoint viewer/editor (same as while debugging)
	.byte K_WATCHVIEW	; watch viewer/editor (same as while debugging)
	.byte K_MONITOR_WIN	; enter console in a window
.ifdef c64
; music keys (c64 only)
	.byte K_SID_VIEW	; C= + F1 (music browser)
	.byte K_SID_TOGGLE	; C= + F3 (pause/resume music)
	.byte K_SID_RESTART	; C= + F5 (restart music)
.endif
@num_special_keys=*-@specialkeys
.linecont +
.define specialvecs ccleft, ccright, ccup, ccdown, \
	home, \
	command_asmdbg, command_debug, \
	guienter, \
	view_symbols, view_macros, jump_log, command_link, command_build, \
	close_buffer, new_buffer, set_breakpoint, jumpback, jumpforward, \
	buffer1, buffer2, buffer3, buffer4, buffer5, buffer6, buffer7, buffer8,\
	next_buffer, prev_buffer, udgedit, leave_insert, go_basic, \
	mem_config, \
	dismiss_error, force_newline, check_current_line, \
	guigrow, guishrink, maximize_win, next_err, \
	guitogglehide, guidismissall, next_banner, prev_banner, \
	refresh, next_palette, prev_palette, toggle_autoformat, \
	toggle_vis_ws, next_drive, prev_drive, \
	show_buffers, view::edit, brkpt::edit, watch::edit, monitor_win
.linecont -

@specialvecslo: .lobytes specialvecs
.ifdef c64
	.lobytes sidview, __sid_toggle, sidrestart
.endif
@specialvecshi: .hibytes specialvecs
.ifdef c64
	.hibytes sidview, __sid_toggle, sidrestart
.endif
.POPSEG
.endproc

;*******************************************************************************
; NEXT PALETTE
.proc next_palette
	jsr gprefs::next_pal
	jmp refresh_palette
.endproc

;*******************************************************************************
; PREV PALETTE
.proc prev_palette
	jsr gprefs::prev_pal
	; fall through to refresh_palette
.endproc

;*******************************************************************************
; REFRESH PALETTE
; Redraws the screen after switching palettes
.proc refresh_palette
	jsr refresh_buffers
	lda debugging
	beq @done
	JUMPMAIN dbg::refresh
@done:	rts
.endproc

;*******************************************************************************
.proc dismiss_error
	jsr errlog::dismiss
	jmp line_navigated
.endproc

;*******************************************************************************
; CHECK CURRENT LINE
; Checks and formats the current line without inserting a newline.
; Temporarily enables formatting regardless of the automatic setting.
; IN:
;  - mem::linebuffer: the current source line
; OUT:
;  - source cursor: follows the same text after formatting
.proc check_current_line
	jsr is_readonly
	beq @done
	lda zp::verify
	beq @done
	lda src::activebuff
	cmp #MAX_SOURCES
	bcs @done
	jsr errlog::undismiss
	jsr clear_message
	lda fmt::enable
	pha
	lda #1
	sta fmt::enable
	jsr fmt_line
	pla
	bcs @error
	bne @restore

	; finish an explicit check before turning automatic diagnostics off
	CALL FINAL_BANK_MACROS, discover::refresh
	lda #$00
@restore:
	sta fmt::enable
	jsr line_navigated
	jmp errlog::refresh
@error:	sta fmt::enable
	jmp errlog::show
@done:	rts
.endproc

;*******************************************************************************
; FORCE NEWLINE
; Begins a newline (like linedone) ALWAYS (unlike linedone, which first
; validates the contents of the line being completed.
.proc force_newline
	lda #$01
	jmp linedone
.endproc

;*******************************************************************************
.proc last_line
@l0:	jsr ccdown
	bcs @done
	lda zp::cury
	cmp height
	bcc @l0
@done:	jmp home
.endproc

;*******************************************************************************
.proc home_line
	jsr src::start	; at start of file?
	beq home	; if so, we're done

@l0:	lda zp::cury	; top row?
	beq home
	jsr ccup	; move UP until cursor is at top row
	bcc @l0

	; fall through to home
.endproc

;*******************************************************************************
; HOME
; Moves the cursor to start of the current line
.proc home
@l0:	jsr ccleft
	bcc @l0
	rts
.endproc

;*******************************************************************************
; CLEAR
; Clears the screen as well as any relevant state
.proc edit_clear
	lda #CUR_OFF
	sta cur::status
	jmp scr::clr
.endproc

;*******************************************************************************
; DELETE
; Handles the delete key.
; In VISUAL mode, this deletes the selection
; In COMMAND mode, prompts for another key and deletes characters depending on
; the following command ('w' for word, 'd' for line, etc.)
.proc delete
	jsr is_visual
	bne @cont

;-------------------------------------------------------------------------------
; VISUAL mode; delete the selection
@delvis:
	jsr yank			; yank the selection
	bcs @notfound			; quit if error occurred or no selection

	jsr buff::len
	lda selection_type
	cmp #MODE_VISUAL_LINE
	bne :+
	inx
	bne :+
	iny
:	lda #$00
	rol			; save the linewise flag
	jsr viewport::delete_range
	bcs @notfound
	jsr refresh_line	; reload linebuffer with the line we landed on
	jsr sync_cur		; resync physical cursor with the source cursor
	jmp refresh		; done, refresh to clear deleted text

;-------------------------------------------------------------------------------
; get a key to decide what to delete
@cont:	jsr key::waitch
	ldx #@numcmds-1
:	cmp @subcmds,x
	beq @found
	dex
	bpl :-
@notfound:
	rts

@found:	lda @subcmdslo,x
	sta zp::jmpvec
	lda @subcmdshi,x
	sta zp::jmpvec+1

	jsr clear_char_copy	; clear the copy buffer
	jmp (zp::jmpvec)	; execute the delete command

.PUSHSEG
.CODE			; read from the banked context
@subcmds:
.byte $77	; w delete word
.byte $64	; d delete line
.byte $24	; $ (end of line)
.byte $30	; 0 (beginning of line)
@numcmds=*-@subcmds

.define subcmds delete_word, delete_line, delete_to_end, delete_to_begin
@subcmdshi: .hibytes subcmds
@subcmdslo: .lobytes subcmds
.POPSEG
.endproc

;*******************************************************************************
; NEW BUFFER
; Creates a new buffer and sets it as the new active buffer
; or returns an error if one could not be made
; OUT:
;  - .C: set if a buffer could not be made
.proc new_buffer
	jsr jumps::begin
	jsr src::new
	bcs @error
	jsr home_refresh
	jmp jumps::commit
@error:
	jmp beep::short		; too many open buffers
.endproc

;*******************************************************************************
; RESIZE
; Resizes the editor to the given number of rows. The cursor is moved to be
; within the new size if it would be out of bounds.
; IN:
;  - .A: the new size of the editor in rows.
.proc edit_resize
	cmp height	; is the new height bigger or smaller?
	sta height
	bne :+

	; same size, just refresh the line (in case we're resizing from 0 rows)
	jmp  print_current_line

:	bcs refresh	; new size is bigger, redraw screen

; new screen size is smaller: move the cursor up until it is in range.
@smaller:
@l0:	lda zp::cury
	cmp height
	bcc @done	; cursor is in new height's range
	beq @done	; the last row (height) is a valid position
	jsr ccup
	bcc @l0		; loop until cursor is on screen
@done:	rts
.endproc

;*******************************************************************************
; BUFFER SELECTED
; Ends any visual selection and fits the cursor to the editor window
.proc buffer_selected
	jsr is_visual
	bne @done

	lda #MODE_COMMAND
	sta mode
	lda #CUR_NORMAL
	sta cur::mode
	lda #'c'
	sta text::statusmode

@done:	; fall through to clamp_cursor
.endproc

;*******************************************************************************
; CLAMP CURSOR
; Moves the cursor onto a row that exists in the editor based on its
; current height
.proc clamp_cursor
	lda zp::cury
	cmp height
	bcc @done	; cursor is in the editor's range
	beq @done	; the last row (height) is a valid position
	lda height
	sta zp::cury
@done:	rts
.endproc

;*******************************************************************************
; CLOSE_BUFFER
; Frees the current source buffer and moves to the previous buffer (if there
; is one) or a new source.
.proc close_buffer
	lda src::activebuff
	cmp #LOG_BUFFER
	bne :+

	; if we're on the special LOG buffer, toggle it off
	jmp jump_log

:	jsr buffer_fileid	; get debug file ID for the buffer
	bcs @close		; unnamed buffer; it can't have breakpoints
	jsr brkpt::delinbuff

@close:	jsr buffer_selected
	lda src::activebuff
	jsr src::close
	bcs :+
	jsr clamp_cursor	; the buffer we moved to may be off-screen
	jmp refresh_buffers

:	; if there was no buffer to switch to, reset cursor and clear screen
	; (create a new empty buffer)
	; fall through to home_refresh
.endproc

;*******************************************************************************
; CLEAR
; Moves back to the origin locatin (0,0) and refreshes the screen (clears it)
.proc home_refresh
	jsr buffer_selected
	lda #$00
	sta zp::curx
	sta zp::cury

	; fall through to refresh_buffers
.endproc

;*******************************************************************************
; REFRESH BUFFERS
; Redraws both the GUI (if any) and the editor
.proc refresh_buffers
	CALLMAIN gui::refresh
	jmp refresh
.endproc

;*******************************************************************************
; EXIT VISUAL
; If in visual mode, clears highlights from visual mode (if any)
.proc exit_visual
	lda mode
	cmp #MODE_VISUAL
	bcs :+			; anything below MODE_VISUAL is not visual mode
	rts

:	lda #MODE_COMMAND
	sta mode

	; fall through to refresh
.endproc

;*******************************************************************************
; REFRESH
; Redraws the screen
edit_refresh:
.proc refresh
	clc
start:	bit height
	bpl :+
	rts			; editor hidden

:	lda zp::cury
	pha			; save cursor Y-coord
	php			; preserve the redraw range

	jsr src::pushp

	jsr src::home
	jsr editor_getline		; get the contents of current line
	jsr text::savebuff	; save the line buffer

	plp
	bcs @highlight		; if partial refresh -> start at the current row

	ldx zp::cury		; get # of rows to go up in source
	ldy #$00
	sty zp::cury		; go to top row
	jsr src::upn		; move source to top line on screen

@highlight:
	lda highlight_row
	cmp zp::cury
	bcc @l0
	jsr hl_erase

	; redraw the visible lines
@l0:	jsr src::readline	; read line into text buffer
	php
	bcs :+

	jsr src::prev	; print_line expects source and zp::cury to be synced

:	jsr print_current_line	; draw text, color, and annotations
	plp			; restore EOF flag
	bcs @clr		; if EOF, clear rest of lines

	jsr src::next		; move past the $0d again
	inc zp::cury
	lda zp::cury
	cmp height
	bcc @l0
	beq @l0

@clr:	; clear the rest of the lines (including highlights)
	inc zp::cury
	jsr clear_rows

@done:	ldx status_row
	lda #COLOR_RVS
	jsr draw::hline		; re-init status row's color
	lda #$01
	sta mem::coloron	; enable color

	; restore source position
	jsr src::popgoto
	pla
	sta zp::cury		; restore .Y position
	lda #CUR_OFF
	sta cur::status
	jmp text::restorebuff	; restore current line data
.endproc

;*******************************************************************************
; REFRESH BELOW
; Redraws the current source row and all rows below it.
; IN:
;  - zp::cury: first row to redraw
.proc refresh_below
	sec
	bcs ::refresh::start
.endproc

;*******************************************************************************
; PRINT CURRENT LINE
; Prints the contents of the linebuffer at the cursor's current y-coordinate
.proc print_current_line
	lda zp::cury

	; fall through to print_line
.endproc

;*******************************************************************************
; PRINT LINE
; Prints the line buffer at the given y-position and handles
; highlighting/coloring (if applicable).
; IN:
;  - .A: the row to print the linebuffer to
.proc print_line
	pha				; save the row being drawn
	jsr draw_src_line

	lda __edit_highlight_en
	beq @done

	; check if the line that was drawn is the highlighted one
	jsr edit_current_file		; .A = file ID, .XY = current line #
	bcs @done			; no file ID -> not a match
	cmp highlight_file
	bne @done			; different file -> not the highlight
	cmpw __edit_highlight_line	; compare .XY to the highlighted line #
	bne @done

	; highlight was destroyed- redraw it
	pla
	jmp hl_redraw

@done:	pla
.ifdef hard8x8
	cmp highlight_row
	bne :+
	jmp hl_erase		; clear gutter column that was drawn
:	rts
.else
	jmp hl_rowgone		; the text redraw already erased the underline
.endif
.endproc

;*******************************************************************************
; SET BREAKPOINT
; Creates a breakpoint at the cursor's current file/line number or removes it
; if one already exists
edit_set_breakpoint:
.proc set_breakpoint
@addr=zp::editortmp
	jsr edit_current_file	; get the debug file ID and line #
	bcc :+

@noname:
	lda #ERR_UNNAMED_BUFFER
	jmp report_typein_error

:	jsr brkpt::getbyline	; is there already a breakpoint?
	bcs @set		; if not, add one

@remove:
	jsr dbg::removebreakpointbyid
	lda #COLOR_NORMAL
	bne @done		; branch always

@set:	jsr edit_current_file	; get the debug file ID and line #
	jsr dbg::setbrkatline	; create the breakpoint

	; if possible try to map the address to the breakpoint
	jsr edit_current_file
	CALLMAIN dbgi::line2addr

	; if we can't get the address, but we are not debugging, that's
	; fine, but we will need to reassemble before it takes affect
	bcs @done

	stxy r0			; r0 = address to map to
	jsr edit_current_file	; get the debug file ID and line #
	jsr dbg::brksetaddr

@done:	jsr print_current_line	; redraw annotations with the text
	JUMPMAIN gui::refresh
.endproc

;*******************************************************************************
; NEXT_BUFFER
; Moves to the source buffer before the active one. If we are already at the
; first buffer, does nothing
.proc next_buffer
	ldx src::activebuff
	inx

	bpl change_buff		; branch always
.endproc

;*******************************************************************************
; PREV_BUFFER
; Moves to the source buffer after the active one. If we are already at the
; last buffer, does nothing
.proc prev_buffer
	ldx src::activebuff
	dex

	; fall through to change_buff
.endproc

;*******************************************************************************
; CHANGE BUFF
; Attempts to set the buffer and, if successful, refreshes the screen
; IN:
;   -. X: the buffer to select
.proc change_buff
	txa
	jmp jump_buffer
::goto_buffer:
	jsr src::setbuff
	bcs @done
	jsr buffer_selected	; the buffer may have been left off-screen
	jsr line_navigated
	jsr refresh
	clc
@done:	rts
.endproc

.PUSHSEG
BANKED_CODE "EDITMAIN"
;*******************************************************************************
; UDG_EDIT
; Activates the UDG character editor module
.proc udgedit
@cnt=zp::editortmp
@save=zp::editortmp+1
@result=r7
@udg=r8			; written to by udg::edit
	lda readonly
	beq :+
	rts
:	pushcur
	jsr scr::save
	inc text::statusfmt

	CALL FINAL_BANK_UDGEDIT, udg::edit
	sta @result

	dec text::statusfmt
	jsr scr::restore
	popcur
	lda @result
	beq @ret	; no UDG created
	lsr		; check if result was 1 (new udg created)
	bcc @update	; if not, must be 2 (udg updated)

; new UDG was created, open a new line and write out its data
@new:	jsr open_line_below_noindent
	jmp @write

; UDG was updated, rewrite the line with its new data
@update:
	jsr home
	jsr delete_to_end

@write: ; write .udg to the source buffer
	jsr text::bufferon

	; write ".db "
	ldx #4
:	lda @db_text-1,x
	jsr insert
	dex
	bne :-

	; convert the binary to hex and write the UDG
	lda #$00
	sta @cnt

@l0:	lda #'$'
	jsr src::insert

	ldx @cnt
	lda @udg,x
	jsr util::hextostr
	stx @save
	tya
	jsr src::insert
	lda @save
	jsr src::insert

	inc @cnt
	lda @cnt
	cmp #$08
	beq @done
	lda #','
	jsr src::insert
	jmp @l0

@done:	jsr text::bufferoff
	jsr refresh_line
	jsr draw_active_line
	jmp sync_cur
@ret:	rts

@db_text:
	.byte " bd."	; ".db " (backwards)
.endproc
.POPSEG

;*******************************************************************************
; BUFFER NAVIGATION HANDLERS
buffer1: lda #$00
	 skw
buffer2: lda #$01
	 skw
buffer3: lda #$02
	 skw
buffer4: lda #$03
	 skw
buffer5: lda #$04
	 skw
buffer6: lda #$05
	 skw
buffer7: lda #$06
	 skw
buffer8: lda #$07
	jmp jump_buffer

;*******************************************************************************
; SHOW_BUFFERS
; Displays the filenames and their respective ID's for every open buffer.
; Then prompts the user for a selection via the standard GUI.  This window
; is closed upon exiting or selecting a buffer
.proc show_buffers
	ldxy #@menu
	JUMPMAIN gui::open

;-------------------------------------------------------------------------------
.PUSHSEG
.RODATA
@menu:
.byte GUI_BUFFERS	; id for this GUI
.byte GUI_CLASS_LIST
.byte 8			; initial height
.byte 1			; min height
.byte 12		; max height
.word strings::buffers	; title
.word @getkey		; key handler
.word @getdata		; get line handler
.word src::numbuffers	; num ptr

;-------------------------------------------------------------------------------
@getdata:
@offset=r9
	sta @offset
	; push the buffer's name (for printing)
	jsr src::filename
	tya
	pha
	txa
	pha

	; display a '*' before filename if the buffer is dirty
	lda @offset
	jsr src::getflags
	ldx #' '
	and #FLAG_DIRTY
	beq :+
	ldx #'*'
:	txa
	pha

@id:	lda @offset
	clc
	adc #$01	; display buffer ID as 1-based
	pha

	; check if the buffer this row is for contains breakpoints
	lda @offset
	CALL FINAL_BANK_EDIT, buffer_fileid	; get file ID for buffer

	bcs @nobrk		; unnamed buffer -> can't have breakpoints
	jsr brkpt::anyinbuff
	bcc @nobrk		; no breakpoints in this buffer
	lda #BREAKPOINT_CHAR
	bne @brk		; branch always
@nobrk:	lda #' '
@brk:	pha

	; print the buffer name at its corresponding row
	ldxy #@buffer_line
	jsr text::render
	rts

@buffer_line:  .byte ESCAPE_CHAR, ESCAPE_BYTE," :",ESCAPE_CHAR, ESCAPE_STRING, 0

;-------------------------------------------------------------------------------
@getkey:
	cmp #K_RETURN
	bne :+
	txa
	bpl @gotobuff

:	cmp #'1'
	bcc @done
	cmp #'8'+1
	bcs :+
	sec
	sbc #'1'
@gotobuff:
	; this handler runs in the MAIN context (called by the window manager)
	CALL FINAL_BANK_EDIT, jump_buffer

	; update saved cursor to new position in opened buffer
	; move up as needed
	lda zp::curx
	sta gui::cursave_x
	lda zp::cury
	sta gui::cursave_y

	lda #GUI_RET_QUIT
	sec			; flag to exit GUI
	rts

:	clc			; flag to get more keys
@done:	rts
.endproc
.POPSEG

;*******************************************************************************
; COMMAND RENAME
; :r <filename>
; Renames the current source buffer to the given name. Does NOT save the
; file, only the buffer.
; IN:
;  - .XY: the command parameter (the name to give to the buffer)
; OUT:
;  - .C: set on error
;  - .A: the error code (on error)
.proc command_rename
	jsr rename_buffer
	bcs @done
	JUMPMAIN gui::refresh
@done:	rts
.endproc

;*******************************************************************************
; CHECK BUFFER NAME
; Validates a proposed name without changing source or debug metadata
; IN:
;  - .XY: the name to assign to the buffer
; OUT:
;  - .C:  set on error
;  - .A:  error code (if .C is set), 0 for no new name, 1 for new name
;  - .XY: the proposed name on success
;  - .Z:  set if the name already belongs to the active buffer
.proc check_buffer_name
@file=zp::editortmp
	jsr src::check_name
	bcs @ret
	stxy @file
	jsr src::buffer_by_name
	bcs @debug
	cmp src::activebuff
	bne @duplicate

	ldxy @file
	lda #$00		; 0 (buffer not renamed)
	RETURN_OK

@debug:	ldxy @file
	CALLMAIN dbgi::getfileid
	bcc @duplicate
	ldxy @file
	lda #$01		; !0 (buffer renamed)
	clc
@ret:	rts
@duplicate:
	RETURN_ERR ERR_BUFFER_NAME_EXISTS
.endproc

;*******************************************************************************
; RENAME BUFFER
; Renames the current source buffer to the given name. Does NOT save the
; file, only the buffer.
; IN:
;  - .XY: the name to give to the buffer
; OUT:
;  - .C: set on error (.A: the error code)
.proc rename_buffer
@file=zp::editortmp
	jsr check_buffer_name
	bcs @err
	beq @err		; new name same as old -> done

@ok:	; now get the ID of the buffer we are renaming
	jsr src::current_filename ; check if there is already a name
	bcs @new		; no existing ID, continue with generated one

	; update the active debug-info mapping to support renaming files
	; without requiring a full reassembly
	CALLMAIN dbgi::getfileid	; get the ID to update from its mapped name
	bcs @new		; old name isn't mapped; create a new mapping
	ldxy @file		; restore NEW file name
	CALLMAIN dbgi::rename_file	; rename the debug info entry for the old ID
	bcs @err
	jmp @setname

@new:	ldxy @file		; restore NEW file name
	CALL FINAL_BANK_DEBUG, dbgi::name_source
	bcs @err

@setname:
	ldxy @file		; restore NEW file name
	jmp src::name		; rename to the "source" name to string in .XY
@err:	rts
.endproc

;*******************************************************************************
; GET COMMAND
; Prompts the user for a command and executes it (if valid).
.proc get_command
@cmdbuff=$100
@arg=r0
	ldxy #$0000
	stx overwrite		; clear OVERWRITE flag (for SAVEs)
	stx __edit_binary_flag	; clear binary flag

	jsr readinput
	bcs @done

; read the command (the first character)
	lda @cmdbuff+1
	ldx #@num_ex_commands-1

@l0:	cmp @ex_commands,x
	beq @found
	dex
	bpl @l0
	ldxy #(@cmdbuff+1)
	jmp command_gotoline	; if command isn't found try GOTOLINE

; set the jump vector for the appropriate command
@found:
	lda @exvecslo,x
	sta zp::jmpvec
	lda @exvecshi,x
	sta zp::jmpvec+1

	ldx #$01

	lda @cmdbuff+2
	cmp #$62		; check binary ('b') flag (also used by DEBUG)
	bne @chk_overwrite
	inc __edit_binary_flag	; set binary flag
	inx			; move past 'b'

; check the overwrite flag ('@') for SAVE commands.
@chk_overwrite:
	; eat whitespace
	lda @cmdbuff+1,x
	jsr util::is_whitespace
	bne :+
	inx
	bne @chk_overwrite	; branch always
:	cmp #'@'
	bne @parsearg
	lda #$01
	sta overwrite		; set OVERWRITE flag
	inx			; move past '@'

	; handle CBM DOS' "@:" and "@0:" too
	lda @cmdbuff+1,x
	cmp #'0'
	bcc @chk_colon
	cmp #'9'+1
	bcs @chk_colon
	inx			; move past the drive #
	lda @cmdbuff+1,x
@chk_colon:
	cmp #':'
	bne @parsearg
	inx			; move past ':'

; get the argument for the command and send it along to the vector
@parsearg:
:	lda @cmdbuff+1,x
	inx
	cmp #' '
	beq :-
	ldy #>@cmdbuff

	; clear the existing status/error/etc
	jsr text::clrinfo

	; run the command
	jmp (zp::jmpvec)
@done:  rts			; no input

.PUSHSEG
.CODE			; read from the banked context
@ex_commands:
	.byte $65	; e - open file
	.byte $72	; r - rename
	.byte $73	; s - save file
	.byte $53	; S - save all files
	.byte $78	; x - scratch file
	.byte $61	; a - assemble file
	.byte $42	; B - create .BIN
	.byte $50	; P - create .PRG
	.byte $44	; D - create .D (debug)
	.byte $4c	; L - load .D (debug)
	.byte $49	; I - load linked image into simulated memory
	.byte $6f	; o - create .OBJ file
@num_ex_commands=*-@ex_commands

.linecont +
.define ex_command_vecs __edit_open, command_rename, command_save, \
	command_saveall, command_scratch, command_assemble_file, \
	command_savebin, command_saveprg, command_savedbg, command_loaddbg, \
	command_loadimage, command_asm_obj
.linecont -
@exvecslo: .lobytes ex_command_vecs
@exvecshi: .hibytes ex_command_vecs

.POPSEG
.endproc

;*******************************************************************************
; EDIT
; Configures the cursor/screen/etc. for editing
.proc edit
	jsr viewport::init
.ifdef vic20
	lda #$7f
	sta $911e		; disable CA1 (RESTORE key) interrupts
.endif

	jsr use_insert_cursor
	jsr reset_size

	ldx #$00
	stx readonly
	ldy #EDITOR_ROW_START
	jsr cur::setmin
	ldx #LINESIZE
	ldy #STATUS_ROW
	sty status_row
	jmp cur::setmax
.endproc

;*******************************************************************************
; COMMAND LOADDBG
; :L <filename>
; Loads the given DEBUG file (program binary, global symbol table, and debug
; information)
; IN:
;   - .XY: the argument to the command (filename)
; OUT:
;   - None
.proc command_loaddbg
@file=zp::editortmp
	stxy @file

	ldxy #strings::loading
	jsr blank

	ldxy @file
	jsr file::exists
	bcc @open

@err:	jsr unblank
	jmp report_drive_error

@open:	ldxy @file
	jsr file::open_r	; open the file
	bcs @err

	sta @file
	tax
	jsr krn::chkin		; CHKIN, file in .X is input

	CALL FINAL_BANK_LINKER_AUX, load_debug_binary
	bcs @errclose

	; read the symbol table
	CALLMAIN lbl::load
	bcs @errclose

	; read the debug information
	lda #$00				; no relocation
	CALL FINAL_BANK_DEBUG, dbgi::load
	bcc @remap

	; discard symbols whose file IDs could not be loaded
	pha			; file IDs still refer to the failed debug load
	CALLMAIN lbl::clr
	pla
	jmp @errclose

@remap:	CALLMAIN lbl::remapfiles
	bcc @done

	; failed to load the debug info; close the file and report the error
@errclose:
	pha			; save the error code
	lda @file
	jsr file::close
	jsr unblank
	pla			; restore the error code
	jmp report_typein_error

@done:	lda @file
	jsr file::close

@ret:	jmp unblank
.endproc

;*******************************************************************************
; COMMAND LOAD IMAGE
; :I
; Loads the completed CPU-addressed linked image into simulated memory.
; IN:
;   - A completed linked image with no explicit OFFSET mapping
; OUT:
;   - None
.proc command_loadimage
	ldxy #strings::loading
	jsr blank
	CALL FINAL_BANK_LINKER_AUX, image::load_program
	bcs @err
	jmp unblank
@err:	pha
	jsr unblank
	pla
	jmp report_errcode
.endproc

;*******************************************************************************
; LOAD DEBUG BINARY
; Reads the debug-file header and initialized bytes, setting inclusive bounds.
; A zero size in the header denotes a full 64 KiB program.
; IN:
;   - The debug file is open and selected as the input channel
; OUT:
;   - .C: set on error, with the error code in .A
.PUSHSEG
BANKED_SEG "LINKER_AUX", FINAL_BANK_LINKER_AUX
.proc load_debug_binary
@addr=zp::editortmp+1
	lda #IMAGE_MODE_NONE
	sta image::mode
.ifdef ultimem
	CALLMAIN undo::release
.endif
	sta asm::has_output

	; read the start address of the program
	jsr krn::chrin		; read LSB
	sta asm::origin
	sta @addr
	jsr krn::chrin		; read MSB
	sta asm::origin+1
	sta @addr+1

	; read the size of the program and calculate the "top" address
	jsr krn::chrin		; size LSB
	clc
	adc asm::origin
	sta asm::top
	php
	jsr krn::chrin		; size MSB
	plp
	adc asm::origin+1
	sta asm::top+1
	bcc :+
	ora asm::top
	bne @trunc
:	decw asm::top		; inclusive last byte (0 means 64 KiB)
	ldxy asm::top
	cmpw asm::origin
	bcc @trunc

	; read the CODE (binary data)
:	jsr krn::readst
	bne @trunc		; EOF/error before all data was read
	jsr krn::chrin
	ldxy @addr
	jsr vmem::store
	ldxy @addr
	cmpw asm::top
	beq @loaded
	incw @addr
	jmp :-

@loaded:
	lda #$01
	sta asm::has_output

	RETURN_OK

@trunc:	RETURN_ERR ERR_IO_ERROR
.endproc
.POPSEG
SET_CUR_BANK FINAL_BANK_EDIT

;*******************************************************************************
; IMAGE ERROR
; Reports that the program image cannot be saved in the requested format
; IN:
;  - None
; OUT:
;  - None
.proc image_error
	lda #ERR_INVALID_COMMAND
	jmp report_errcode
.endproc

;*******************************************************************************
; SAVE D
; :D <filename>
; Stores the program binary, the global symbol table, and debug information
; as a .D (debug) file to <filename>.
; IN:
;   - .XY: the argument to the command (filename)
; OUT:
;   - None
.proc command_savedbg
	CALL FINAL_BANK_LINKER_AUX, image::check_program
	bcc :+
	jmp image_error
:	lda asm::has_output
	bne :+
	lda #ERR_NO_ORIGIN
	jmp report_errcode
:
@file=zp::editortmp
	stxy @file

	ldxy #strings::saving
	jsr blank

	ldxy @file
	jsr file::open_w	; open the output filename
	bcc :+

@err:	jsr unblank
	jmp report_drive_error

:	sta @file
	tax
	jsr krn::chkout		; CHKOUT, file in .X is output

	; write the start address of the program
	lda asm::origin
	jsr krn::chrout
	lda asm::origin+1
	jsr krn::chrout

	jsr program_size
	tya
	pha
	txa
	jsr krn::chrout
	pla
	jsr krn::chrout

	; write the CODE (binary data)
	lda @file
	CALL FINAL_BANK_LINKER_AUX, image::save
	bcs @symbolerr

	; write the symbol table
	CALL FINAL_BANK_SYMBOLS, lbl::dump_program
	bcs @symbolerr

	; write the debug information
	CALL FINAL_BANK_DEBUG, dbgi::dump_prepared

@done:	lda @file
	jsr file::close
	jsr file::geterr	; check drive status, including disk full
	bcc :+
	jmp @err
:	jmp unblank			; <- command_saveprg

@symbolerr:
	pha
	lda @file
	jsr file::close
	jsr unblank
	pla
	jmp report_typein_error
.endproc

;*******************************************************************************
; SAVE PRG
; :P <filename>
; Stores the assembled program as a .PRG file to <filename>. This is the
; 2 byte load address (asm::origin) followed by the raw program binary
; Does nothing if no program has not been successfully assembled.
; IN:
;   - .XY: the argument to the command (filename)
; OUT:
;   - None
.proc command_saveprg
	CALL FINAL_BANK_LINKER_AUX, image::check_program
	bcc flat
	jmp image_error
flat:
@file=r4
	stxy @file
	ldxy #strings::saving
	jsr blank
	ldxy @file
	jsr file::open_w	; open the output filename
	bcs ::write_asm::error

	sta @file

	; write the .PRG header
	tax
	jsr krn::chkout		; CHKOUT, file in .X is output
	lda asm::origin
	jsr krn::chrout
	lda asm::origin+1
	jsr krn::chrout

	jmp write_asm		; write the assembled program
.endproc

;*******************************************************************************
; SAVE BIN
; :B <filename>
; Stores the assembled program as raw binary to <filename>
; Does nothing if no program has not been successfully assembled.
; IN:
;   - .XY: the argument to the command (filename)
; OUT:
;   - None
.proc command_savebin
	lda image::mode
	cmp #IMAGE_MODE_BUILDING
	bne :+
	jmp image_error
:
@file=r4
	stxy @file
	ldxy #strings::saving
	jsr blank

	ldxy @file
	jsr file::open_w	; open the output filename
	bcs ::write_asm::error
	sta @file
	; fall through
.endproc

;*******************************************************************************
; WRITE_ASM
; Writes the assembled program or banked image and closes the output file
; IN:
;   - r4: the file handle to write out
; OUT:
;   - None
.proc write_asm
@file=r4
	; write the assembled program
	lda @file
	CALL FINAL_BANK_LINKER_AUX, image::save
	php			; save the save status
	lda @file
	jsr file::close
	plp
	bcs @err
	jsr file::geterr	; check drive status, including disk full
	bcc @done
@err:	jsr unblank
	jmp report_drive_error
@done:	jmp unblank
error = @err
.endproc

;*******************************************************************************
; COMMAND SAVE
; :s[@] <filename>
; Saves the active source buffer to the given filename.  If the overwrite
; flag ('@') is given, e.g. "s@ file.txt", then the existing file is
; overwritten if it exists
; If no filename is given, then the buffer name is used as the filename
; IN:
;   - .XY: the filename of the file to save
; OUT:
;  - .C: set if the save failed
.proc command_save
@file=r8
	stxy @file

	ldxy #strings::saving
	jsr blank

	ldy #$00
	lda (@file),y		; check whether a filename was supplied
	bne @rename		; >0: filename was given

	; get active filename (r0 = name)
	jsr src::current_filename
	bcc :+

	; err no filename
	lda #ERR_NO_FILENAME
	jmp @nameerr

:	stxy @file
@rename:
	ldxy @file
	jsr check_buffer_name
	bcs @nameerr
	lda overwrite
	beq @open		; if overwrite flag isn't set, continue
@scratch:
	ldxy @file
	jsr file::scratch	; (try to) delete the existing file
	bcs @err		; DOS reports no matching file as successful scratch

	; commit the new name only after the disk write succeeds
@open:	ldxy @file
	jsr save_source
	bcs @err
	ldxy @file
	jsr rename_buffer
	bcs @nameerr

;-------------------------------------------------------------------------------
; WRITE RESULT
; entrypoint for saving new buffer
@write_result:
	bcs @err
@ok:	lda #$00
	jsr src::setflags	; clear flags on the source buffer
	jsr unblank
	CALLMAIN gui::refresh	; the buffer is no longer DIRTY; update BUFFERS
	ldxy #strings::saved	; confirm that the file was written
	jsr text::info
	RETURN_OK

@nameerr:
	pha
	jsr unblank
	pla
	jmp report_buffer_error

@err:	pha
	jsr unblank
	pla
	jsr report_drive_error
	jsr key::getch
	sec
	rts

write_result = @write_result
.endproc

;*******************************************************************************
; COMMAND SCRATCH
; :x <filename>
; Deletes the given file
; IN:
;  - .XY: the filename of the file to delete
.proc command_scratch
@file=r8
	stxy @file

	ldxy #strings::deleting
	jsr blank

	ldxy @file
	jsr file::exists
	bcs @err

	ldxy @file
	jsr file::scratch
@err:	jsr unblank
	jmp report_drive_error
.endproc

;*******************************************************************************
; LOAD
; Loads or navigates to an already loaded buffer of the given name.
; IN:
;  - .XY: the filename to load
; OUT:
;  - .C: set if file could not be loaded into a buffer
.proc edit_load
@handle=r8
@file=r9
	stxy @file
	jsr src::check_name
	bcc :+
	jmp report_buffer_error

	; check if the file is already open in one of our buffers
:	jsr src::buffer_by_name
	bcs @notfound

@switch_buff:
; buffer already loaded, switch to it
	cmp src::activebuff
	beq @ok			; buffer already active; quit

	jsr goto_buffer		; restore cursor and redraw the selected buffer
	RETURN_OK

@notfound:
; buffer doesn't exist in any RAM bank, load from disk
	lda src::numbuffers
	cmp #MAX_SOURCES	; LOG is stored separately
	bcc :+
	lda #ERR_TOO_MANY_BUFFERS
	jmp report_buffer_error

	; display loading...
:	ldxy #strings::loading
	jsr blank

	ldxy @file
	jsr file::exists
	bcs @err

	; load the file
	ldxy @file
	jsr file::open_r
	bcs @err		; failed to load file
	sta @handle
	lda src::activebuff
	pha			; original buffer, including LOG
	jsr src::new
	bcs @allocerr

	; name the new buffer and read its source
	ldxy @file
	jsr src::name		; establish the filename before discovery
	lda @handle
	pha			; discovery uses r8 during the read
	jsr file::loadsrc	; load to SOURCE buff
	pla			; restore file handle
	php			; save load status
	jsr file::close		; close the file
	jsr src::rewind		; loading leaves the cursor in the last segment
	plp			; restore load status
	bcs @rollback
	pla			; discard original buffer ID

	jsr buffer_selected
	jsr unblank

	lda #$00
	sta zp::curx
	sta zp::cury		; reset cursor
	jsr src::setflags	; clear flags on the source buffer

	jsr refresh_buffers
	jsr text::clrinfo
	jsr cancel
@ok:	RETURN_OK

@rollback:
	jsr src::close
	pla
	jsr src::forceset	; restore original source/cursor pos
@err:	jsr unblank
	jsr report_drive_error
	sec
	rts

@allocerr:
	pla			; original buffer is still active
	lda @handle
	jsr file::close		; release the handle without loading any text
	jsr unblank
	lda #ERR_BUFFER_FULL
	; fall through to report_buffer_error
.endproc

;*******************************************************************************
; REPORT BUFFER ERROR
; Displays a buffer operation error and returns it to the caller
; IN:
;  - .A: error code
; OUT:
;  - .A: error code
;  - .C: set
.proc report_buffer_error
	pha
	jsr report_typein_error
	pla
	sec
	rts
.endproc

;*******************************************************************************
; FMT LINE
; Attempts to compile the line entered in (mem::linebuffer)
; If successful, formats the source according to the type of the assembled line
; (instruction, label, etc.) and creates a line/address mapping.
; OUT:
;   - .A: indent hint. next line should be:
;         0 = not altered
;         1 = indented
;         2 = start with a ';'
;   - .C: set if the line was not formatted (assembly failed)
;   - .A: error code when .C is set
.proc fmt_line
	jsr errlog::check_line
	bcc @fmt

	; Keep the existing status message/beep for an explicit line check.
	pha			; save the error for linedone's rollback
	jsr report_typein_error
	jsr print_current_line
	pla
	sec
	rts

; format the line based on the line's contents (in .A from tokenize)
@fmt:	ldx fmt::enable
	beq @done
	ldx autoindent
	beq @done		; if indent disabled, skip

	jsr fmt::line
	jsr sync_cur

	ldx #$01		; indent on
	lda mem::linebuffer
	cmp #';'		; comment?
	bne @done
	inx			; 2 (hint for ';')

@done:	txa
	pha			; save indent hint

	jsr print_current_line

	; update label locations if formatting changed the line
	lda errlog::editpending	; formatting may have edited the definition
	beq :+
	CALL FINAL_BANK_SYMBOLS, discover::finish_line
	lda #$00
	sta errlog::editpending
:	pla			; restore indent hint
	clc
	rts
.endproc

;*******************************************************************************
; LINEDONE
; Inserts a newline ($0d) and attempts to compile the line entered in
; (mem::linebuffer).
; If successful, formats the source according to the type of the assembled line
; (instruction, label, etc.) and creates a line/address mapping.
; IN:
;  - .A: nonzero to begin a new line even when validation fails
.proc linedone
@buffer=r0
	sta forcenewl
	jsr clear_message
	jsr is_readonly
	bne :+
	jmp begin_next_line	; if READONLY, just go down a line

:	lda forcenewl
	jsr errlog::newline	; create a newline and sync errors/breakpoints
	bcc :+
	jmp edit_failed

	; terminate the displayed prefix at the split
:	lda #$00
	jsr text::putch

	lda zp::curx
	bne @fmt
	pha			; @ column 0: indent hint is OFF (.A is 0)
	beq @fmt_done		; skip tokenization (branch always)

@fmt:	jsr src::up
	jsr fmt_line
	pha			; save indent hint (fmt::line's hint)
	php			; save fmt_line's result

	; record labels on an invalid line when the newline is forced
	bcc @next
	lda forcenewl
	beq @next
	CALL FINAL_BANK_SYMBOLS, discover::finish_line
@next:	jsr src::down
	plp
	bcc @fmt_done
	lda forcenewl
	beq @err		; not forced -> reject the line

	pla			; discard the validation result
	jsr scroll_line
	lda autoindent
	jsr start_next_line
	jmp errlog::show

@err:	; invalid line, back up and return
	jsr beep::short
	jsr errlog::cancel_newline ; delete the newline that was added
	jsr refresh_line	; reload the unsplit text at the restored cursor

	; Joining invalidates the temporary mapped error. Restore the prefix's
	; result without checking the suffix that the user has not finished.
	lda src::activebuff
	sta @buffer
	ldxy src::line
	pla
	jsr errlog::set_live
	jsr print_current_line
	jsr sync_cur
	jmp errlog::show

@fmt_done:
	jsr scroll_line
	pla			; restore the indent hint

	; fall through to start_next_line
.endproc

;*******************************************************************************
; START NEXT LINE
; Begins a new line based on the given indentation hint
; IN:
;   - .A: indent hint; 1=next line should be indented, 0=not
.proc start_next_line
	pha			; save indent flag

	; redraw the cleared status line.
	jsr ui::update_statusline

	; indent the new line
	pla
	beq @indentdone		; skip indent if flag is disabled
	cmp #$02		; 2=start line with comment
	bne @start_with_tab

@start_with_comment:
	lda #';'
	bne @putch

@start_with_tab:
	jsr src::after_cursor
	cmp #$09
	bne @insert_tab
	; Reuse the TAB, move both cursors after it
	jsr src::right
	jsr cur::right
	jmp @indentdone

@insert_tab:
	lda #$09		; TAB

@putch: jsr text::putch
	bcs @indentdone
	jsr src::insert
	bcc @indentdone
	jsr edit_failed

@indentdone:
	jsr print_current_line
	jmp errlog::refresh
.endproc

;*******************************************************************************
; REDRAW_TO_END_OF_LINE
; Redraws the line starting at the cursor's x position to the next $0d in the
; source
.proc redraw_to_end_of_line
	jsr refresh_line
	jsr draw_active_line
	jmp sync_cur
.endproc

;*******************************************************************************
; SCROLL LINE
; Updates the cursor and scrolls lines below the one we're on
; The linebuffer is also updated to contain the contents of the new line
; IN:
;   - zp::cury: row to draw the line at
.proc scroll_line
	; scroll lines below cursor position
	ldy zp::cury
	cpy height
	bcc @scrolld

@scrollu:
	; if we're at the bottom, scroll whole screen up
	ldx #EDITOR_ROW_START
	lda height
	jsr scrollup

	dec zp::cury
	bne @setcur		; branch always

@scrolld:
	iny
	tya
	cpy height
	bcs @setcur
	ldx height
	jsr scrolldown

@setcur:
	jsr editor_getline
	lda mem::linebuffer
	cmp #$09		; TAB
	bne @setx
	ldx #TAB_WIDTH
	lda mode
	cmp #MODE_INSERT
	beq @setx
	dex
	skw
@setx:	ldx #$00
	ldy zp::cury
	iny

	jsr cur::setpos

@clrnew:
	; clear the newly opened line
	lda zp::cury
	jmp clear_row
.endproc

;*******************************************************************************
; CLEAR ROW
; Clears the given row: its characters, its color (and gutter), and its
; breakpoint marker
; IN:
;  - .A: the row to clear
.proc clear_row
	jsr viewport::clear
	jsr hl_rowgone			; clearing the row takes any mark on it
	pha
	tax
	lda #$00
	sta mem::breakpoint_rows,x	; clear the breakpoint render flag
	jsr draw::resetline		; reset the color (and/or gutter)
	pla
	jmp scr::clrline		; clear the row
.endproc

;*******************************************************************************
; CLEAR ROWS
; Clears every row from the cursor's row to the last row of the editor
; window.  Does nothing if the cursor is already below the last row.
; IN:
;   - zp::cury: first row to clear
; OUT:
;   - zp::cury: last row that was cleared + 1
.proc clear_rows
@l0:	lda zp::cury
	cmp height
	beq @clr
	bcs @done		; below the editor window -> nothing to clear
@clr:	jsr clear_row
	inc zp::cury
	bne @l0			; branch always
@done:	rts
.endproc

;*******************************************************************************
; editing and navigation run in the MAIN context
.ifdef c64
.segment "EDITMAIN"
.else
.segment "EDITCODE"
.endif

clear_message = text::clrinfo

;*******************************************************************************
; ONKEY
; Handles a keypress from the user in INSERT mode
; IN:
;  - .A: the key that was pressed
.proc onkey
	.if ::RAW_QUOTES
	jsr is_quoted_gfx
	bcc insert		; graphics key inside quotes -> insert raw
	.endif

	cmp #K_COMPLETE
	bne :+
	JUMP COMPLETION_BANK, __completion_open
:	jsr handle_universal_keys
	bcc insert
	rts
.endproc

;*******************************************************************************
; INSERT
; Adds a character at the cursor position.  Depending on the insertion mode,
; either REPLACEs or INSERTs the character. The source buffer and text buffer
; are both affected.
; IN:
;   - .A: the character to insert into the text buffer
; PRESERVED:
;   - .X
.proc insert
	tay			; save the character
	txa
	pha			; save .X
	tya			; restore the character
	cmp #$14		; handle DEL
	bne :+
	jsr ccdel
	jmp @done

:	cmp #$0d
	bne :+
	lda #$00		; require a valid line on RETURN
	jsr linedone
	jmp @done

:	jsr key::isprinting
	.if ::RAW_QUOTES
	bcc :+
	jsr is_quoted_gfx
	bcs @done		; non-printing
	bcc @write		; graphics char inside quotes (branch always)
	.else
	bcs @done		; non-printing
	.endif

:	cmp #' '
	bne @write
	lda autoindent
	beq @space
	jsr fmt::word_space
	bcc @space
	jsr sync_cur
	jsr print_current_line
@space:	lda #' '

@write:
	; validate the rendered edit before actually changing source
	pha
	jsr text::putch
	pla
	bcs @done
	ldx text::insertmode
	beq @replace
	jsr src::insert
	jmp @result
@replace:
	jsr src::replace
@result:
	bcc @done
	jsr edit_failed

@done:	pla			; restore .X
	tax
	rts
.endproc

.if RAW_QUOTES
;*******************************************************************************
; IS QUOTED GFX
; Checks if the character to input is a "graphic" character and if a single or
; double quote is active at the cursor location. If it is, the character, which
; otherwise would be interpreted as a command, will be allowed to be entered
; raw (e.g. C= + d).
; IN:
;  - .A: the key to check
; OUT:
;  - .A: the key (preserved)
;  - .C: clear if the key is a graphics char inside an open quote
.proc is_quoted_gfx
@quote=r3
@stop=r4
	cmp #QUOTE_GFX_START
	bcc @no
	cmp #QUOTE_GFX_END
	bcs @no

	pha
	jsr text::char_index
	sty @stop

	; scan up to cursor, tracking which quote (if any) is open
	lda #$00
	sta @quote
	ldy #$ff
@l0:	iny
	cpy @stop
	beq @done
	lda mem::linebuffer,y
	ldx @quote
	bne @inq

	; outside quotes: open on ' or "
	cmp #'"'
	beq @open
	cmp #$27		; '
	bne @l0
@open:	sta @quote
	bcs @l0			; branch always (.C set by matching CMP)

	; inside quotes: close on matching quote
@inq:	cmp @quote
	bne @l0
	lda #$00
	sta @quote
	beq @l0			; branch always

@done:	pla
	ldx @quote
	beq @no
	RETURN_OK
@no:	sec
	rts
.endproc
.endif


;*******************************************************************************
; EDIT FAILED
; Restores the current line and reports an edit error.
; IN:
;  - .A: the error code
; OUT:
;  - .C: set
.pushseg
.ifdef c64
.segment "EDITMAIN"
.endif
.proc edit_failed
	pha
	jsr refresh_line
	jsr sync_cur
	jsr print_current_line
	pla
	jsr report_typein_error
	sec
	rts
.endproc
.popseg

;*******************************************************************************
; CCUP
; Handles the up cursor key
; OUT:
;   - .C: set if the cursor could not be moved
.pushseg
.CODE
.proc ccup
	jsr move_up
	bcs :+
	jmp line_navigated
:	rts
.endproc
.popseg

;*******************************************************************************
; MOVE UP
; moves to the previous source line and restores the cursor column
; IN:
;  - zp::curx: column to restore on the destination line
; OUT:
;  - .C: set if the cursor could not be moved
.proc move_up
@xend=r9
@ch=ra
@index=ra
	; are we already on the first line of the buffer?
	jsr src::currline
	tya			; is MSB of line 0?
	bne :+			; if not, not on line 1
	dex			; is .X 1?
	bne :+			; not first line -> continue

	; already on first line, return
	sec
	rts			; return, can't move up

:	jsr src::atcursor
	sta @ch

	lda zp::curx
	sta @xend

	lda mode
	cmp #MODE_VISUAL_LINE
	bne @chkvis
	; if we're below the start line, redraw the current line (deselect)
	jsr cmp_vis_start
	beq @up
	bcc @up
	jsr draw_active_line
	jmp @up

@chkvis:
	; if we are in VISUAL mode, highlight to the beginning of the line
	cmp #MODE_VISUAL
	bne @up

	jsr cmp_vis_start
	beq @sameline
@diffline:
	ldx zp::curx
	ldy #$00
	beq @rvs0		; branch always

@sameline:
	; vis start line == current line, reverse based on cursor's column
	; relative to the visual start column
	ldx visual_start_x
	cpx zp::curx
	bcs :+

	; curx > visual_start_x
	ldy visual_start_x
	ldx zp::curx
	inx			; (already toggled curx off)
	lda zp::cury
	jsr scr::rvsline_part	; deselect section right of visual_start_x
	ldx visual_start_x
	inx
	ldy #$00
	beq @rvs0		; reverse 0 to (viusal_start_x-1)

:	ldy #$00
	ldx zp::curx		; reverse 0 to curx
@rvs0:	lda zp::cury
	cpx #$00
	beq @viscur
	jsr scr::rvsline_part

@viscur:
	; handle cursor state for VISUAL mode
	jsr cmp_vis_start
	bcc @up
	beq @up
@toggle:
	jsr cur::toggle	; if we're deselecting, toggle cursor off

@up:	jsr src::home
	jsr src::start
	bne @cont

	; couldn't move up, we're now at the start of the buffer
	lda @ch
	cmp #$0d
	beq @cont	; if we crossed a newline, continue
	jsr editor_getline	; get the contents of the line we're on now

	ldx #$00
	stx zp::cury		; row 0
	lda mem::linebuffer
	cmp #$09		; TAB
	bne :+
	jsr src::next
	jsr sync_cur
	sec
	rts		; done

@cont:	jsr src::up
	jsr editor_getline	; read the line we're moving to into linebuffer

	ldx #$00
	stx zp::curx

@checkscroll:
	ldy zp::cury		; is cursor at row 0?
	beq @scroll		; if it is, scroll the screen down
	dec zp::cury		; if not, decrement it
	bpl @redraw

@scroll:
	lda #EDITOR_ROW_START
	ldx height
	jsr scrolldown		; cursor wasn't moved, scroll
@redraw:
	jsr viewport::navigate

	; if in VISUAL_LINE mode, just rvs the line and return
	lda mode
	cmp #MODE_VISUAL_LINE
	bne @movex
	jsr rvs_current_line
	RETURN_OK

@movex:	; find the destination source index and its rendered column
	lda @xend
	jsr text::char_index_a
	sty @index
	tya
	jsr text::index2cursor
	cpx @xend
	bcs @restore

	; advance past a tab whose insert cursor is before the target column
	inc @index

@restore:
	lda zp::srcx
	cmp @index
	bcs @synced
	jsr src_right
	bcc @restore

@synced:
	jsr sync_cur

:
; fallthrough to ccup_highlight
.endproc

;*******************************************************************************
; CCUP HIGHLIGHT
; Highlights the line that the cursor is on if the editor is in VISUAL mode
; This is called after the ccup logic
; the logic defining what to highlight is as follows:
;  if we are SELECTING (current line < visual-start-line):
;    hightlight from [cur-x, end-of-line]
;  if DESELECTING (visual-start-line < current line):
;    highlight from [0, cur-x]
;  if cur line == start line:
;    highlight from [cur-x, visual-start-x]
;
; If the editor is not in visual mode, this routine does nothing
.proc ccup_highlight
@togglecur=r7
	lda mode
	cmp #MODE_VISUAL
	bne @done

	lda #$00
	sta @togglecur

	jsr cmp_vis_start
	bcc @sel
	beq @eq

@desel:	; highlight (deselct) from [0, cur-x]
	ldy #$00
	ldx zp::curx
	beq @toggle
	inc @togglecur
	bpl @rvs		; branch always

@sel:	; highlight from [cur-x, end-of-line]
	jsr text::rendered_line_len
	ldy zp::curx
	bpl @rvs		; branch always

@eq:	; highlight between cur-x and visual-start-x
	ldy zp::curx
	cpy visual_start_x
	beq @toggle
	bcc :+

	; swap .X and .Y
	ldx zp::curx
	ldy visual_start_x
	inc @togglecur
	bne @rvs

:	ldx visual_start_x
	inx

@rvs:	lda zp::cury
	jsr scr::rvsline_part	; reverse line part from column .Y to .X
	lda @togglecur
	beq @done

@toggle:
	jsr cur::toggle
@done:	RETURN_OK
.endproc

;*******************************************************************************
; SRC RIGHT
; Calls the appropriate src::right procedure based on the current editor mode
.proc src_right
	lda mode
	cmp #MODE_INSERT
	beq :+
	jmp src::right_rep
:	jmp src::right
.endproc

;*******************************************************************************
; DELCH
; Delete the character under the cursor
; If the character can not be deleted does nothing and returns .C set.
; Will not cross line boundaries
; OUT:
;  - .C: set if no character could be deleted.
.proc delch
	jsr src::before_newl
	beq @nodel
	jsr src::delete
	bcc @ok

@nodel:	jsr src::left
	sec
	rts			; can't delete anything -> exit

@ok:	; buffer the character that was deleted
	pha			; save the deleted char
	jsr sync_cur
	pla			; restore deleted char
	jsr buff::putch
	RETURN_OK
.endproc

;*******************************************************************************
; CLEAR ERRORS
; Clears all errors in the log and onscreen
.proc clear_errors
	jsr errlog::clear	; empty the log BEFORE any redraw
	jsr scr::clrrowcolors
	jmp close_windows	; close errlog (if open) and refresh
.endproc

;*******************************************************************************
; CCLEFT
; Handles the left cursor key
; OUT:
;  - .C: set if cursor could not be moved
.proc ccleft
@tabidx   = r4
@deselect = r5
	lda zp::curx
	beq @nomove

	lda mode
	cmp #MODE_VISUAL_LINE
	bne @move		; do nothing on LEFT if in VISUAL_LINE mode
@nomove:
	sec
	rts

@move:	jsr src::atcursor
	ldy mode
	cpy #MODE_INSERT
	beq :+

	jsr src::after_cursor
:	pha
	jsr src::left
	bcc @ok			; if we successfully moved left, continue
	pla
	rts

@ok:	; check if we're in VISUAL mode
	lda mode
	cmp #MODE_VISUAL
	bne @movecur
	lda #$00
	sta @deselect

	; if (cur-line > visual_start_line) we are DESELECTING: unhighlight
	jsr cmp_vis_start
	beq @eq
	bcc @movecur		; not deselecting, continue
@desel: lda #$01		; set deselect flag
	bne :+			; continue to deselect
@eq:	lda zp::curx
	cmp visual_start_x
	beq @movecur
	lda #$00
	adc #$00		; .A = 1 : (curx > visual_start_x) ? 0
:	sta @deselect		; set deselect flag (TRUE if curx > start_x)
	beq @movecur		; if not deselecting, continue
	jsr cur::toggle		; turn off (deselect) old cursor position

@movecur:
	pla			; get character we moved over
	cmp #$09
	bne @curl

; handle TAB (repeat the MOVE LEFT logic til we're at the prev TAB col
; OR the previous character
@tab:	lda @deselect
	pha

	lda #$00
	sta @deselect		; temporarily disable deselect

	; get the index in the buffer the cursor is currently on
	dec zp::curx
	jsr text::char_index
	sty @tabidx
	inc zp::curx

@tabl:	jsr @curl
	dec zp::curx
	jsr text::char_index
	inc zp::curx
	cpy @tabidx
	beq @tabl		; repeat until the char index changes

	pla
	sta @deselect		; restore deselect flag
	ldx mode
	cpx #MODE_INSERT
	beq :+
	; if in REPLACE, move left of the TAB character
	jsr text::char_index
	cmp #$09		; are we still on a TAB char?
	bne :+
	jsr @curl		; move off it if so
:	RETURN_OK

@curl:  dec zp::curx
	lda mode
	cmp #MODE_VISUAL
	bne :+
	lda @deselect
	bne :+
	jsr cur::toggle		; toggle cursor
:	RETURN_OK
.endproc

;*******************************************************************************
; CCRIGHT
; Handles the right cursor key
; OUT:
;  - .C: set if cursor could not be moved
.proc ccright
@tabcnt=r4
@deselect=r5
	lda mode
	cmp #MODE_VISUAL_LINE
	beq @ret	; do nothing on RIGHT if in VISUAL_LINE mode

	jsr src_right
	bcs @done	; can't move right

@ok:	; turn off the old cursor if we're unhighlighting
	jsr src::atcursor
	ldy mode
	cpy #MODE_INSERT
	beq :+
	jsr src::after_cursor
	cmp #$09
	bne @curr
	jsr @curr		; if we're moving to a TAB, fool tabr_dist
	lda #$09

:	cmp #$09		; did we move over a TAB?
	bne @curr

	; handle TAB (repeat the MOVE RIGHT logic til we're at the TAB next col)
	jsr text::tabr_dist
	sta @tabcnt
	ldy zp::editor_mode
	cpy #MODE_INSERT
	beq :+
	dec @tabcnt
	beq @retok
:	jsr @curr
	dec @tabcnt
	bne :-
@retok:	clc
@ret:	rts

@curr:	lda #$00
	sta @deselect

	lda mode
	cmp #MODE_VISUAL
	bne @movecur

	jsr cmp_vis_start
	beq @eq
	bcs @movecur
@desel:	lda #$01
	bne :+

@eq:	lda visual_start_x
	cmp zp::curx
	beq @movecur
	lda #$00
	adc #$00
:	sta @deselect
	beq @movecur
	jsr cur::toggle

@movecur:
	inc zp::curx
	lda mode
	cmp #MODE_VISUAL
	bne :+
	lda @deselect
	bne :+
	jsr cur::toggle
:	clc
@done:	rts
.endproc

;*******************************************************************************
; RVS CURRENT LINE
; Reverses from column 0 to the end of the line (text::rendered_line_len) at
; the current cursor Y position
.proc rvs_current_line
	jsr text::rendered_line_len
	cpx #$00
	bne :+
	inx			; line empty, reverse column 0
:	ldy #$00
	lda zp::cury
	jmp scr::rvsline_part
.endproc

;*******************************************************************************
; CCDOWN
; Handles the down cursor key
; OUT:
;  - .C: clear if the cursor was moved DOWN or screen scrolled
.pushseg
.CODE
.proc ccdown
	jsr move_down
	bcs :+
	jmp line_navigated
:	rts
.endproc
.popseg

;*******************************************************************************
; MOVE DOWN
; moves to the next source line and restores the cursor column
; IN:
;  - zp::curx: column to restore on the destination line
; OUT:
;  - .C: set if the cursor could not be moved
.proc move_down
@xend=r9
@selecting=ra
@linelen=rb
	jsr src::on_last_line
	bne :+
	jsr end_of_line
	sec			; cursor wasn't moved DOWN
	rts

:	lda zp::curx
	sta @xend

	lda mode
	cmp #MODE_VISUAL_LINE
	bne @chkvis

	; if we're above the start line, redraw the current line (deselect)
	jsr cmp_vis_start
	bcs @cont
	jsr print_current_line
	jmp @cont

@chkvis:
	cmp #MODE_VISUAL	; in VISUAL mode?
	bne @cont		; if not, no need to deal with (de)highlighting

	jsr text::rendered_line_len
	stx @linelen

	jsr cmp_vis_start
	beq @sameline

@diffline:
	ldx @linelen
	ldy zp::curx
	bcc @rvs0	; if we're above the start line, continue
	iny
	cpy @linelen
	beq @viscur	; if at end of the line, nothing to reverse
	bne @rvs0	; else reverse [curx, linelen]

@sameline:
	; vis start line == current line, reverse based on cursor's column
	; relative to the visual start column
	ldx @linelen
	ldy zp::curx		; reverse curx to end of line
	cpy visual_start_x
	bcs @rvs0		; if cursor is to the right of start-x, skip

	ldx visual_start_x
	lda zp::cury
	jsr scr::rvsline_part	; reverse OFF the part before visual_start_x

	; and reverse ON the part after visual_start_x
	ldy visual_start_x
	iny
	ldx @linelen

@rvs0:	lda zp::cury
	cpx #$00		; is line empty?
	beq @viscur		; if line is empty, nothing to reverse
	jsr scr::rvsline_part

	lda zp::curx
	sta @xend

@viscur:
	; handle cursor state for VISUAL mode
	jsr cmp_vis_start
	bne @cont
	lda zp::curx
	cmp visual_start_x
	bcc @cont
@toggle:
	jsr cur::toggle	; if we're deselecting, toggle cursor off

@cont:	jsr src::down
	bcc @down

	; can't move down, move cursor to end of line
	jsr text::rendered_line_len
	dex
	stx zp::curx
	jsr src::left
	sec		; cursor could not be moved down
	rts

@down:	jsr editor_getline	; get the data for this in linebuffer
	inc zp::cury	; move row down
	lda #$00
	sta zp::curx

	lda zp::cury
	cmp height
	beq @redraw
	bcc @redraw	; no need to scroll

@scroll:
	jsr scrollup_whole_screen	; cursor wasn't moved, scroll
	lda height
	sta zp::cury
@redraw:
	jsr viewport::navigate

	; if in VISUAL_LINE mode, just rvs the line and return
	lda mode
	cmp #MODE_VISUAL_LINE
	bne @movex
	jsr rvs_current_line
	RETURN_OK

@movex:	lda zp::curx
	cmp @xend
	bcs @end
	jsr src_right
	bcs @end

	; expand the character just crossed using its known source index
	ldx zp::srcx
	lda mem::linebuffer-1,x
	cmp #$09
	bne @char
	jsr advance_tab
@char:	inc zp::curx
	bne @movex

@end:	; if we ended on a TAB, advance to next tab col
	jsr src::after_cursor
	cmp #$09		; did we end on a TAB?
	bne ccdown_highlight	; if not, continue
	lda mode
	cmp #MODE_INSERT
	beq ccdown_highlight
	jsr advance_tab

; fall through to ccdown_highlight
.endproc

;*******************************************************************************
; CCDOWN HIGHLIGHT
; Highlights the line that the cursor is on if the editor is in VISUAL mode
; This is called after the ccdown logic
; the logic defining what to highlight is as follows:
;  if we are SELECTING (current line > visual-start-line):
;    hightlight from [0, cur-x}
;  if DESELECTING (visual-start-line > current line):
;    highlight from [cur-x, end-of-line]
;  if cur line == start line:
;    highlight from [cur-x, visual-start-x]
;
; If the editor is not in visual mode, this routine does nothing
.proc ccdown_highlight
	; Both directions toggle the same span on the destination line. Only
	; whether that span is being selected or deselected differs.
	jmp ccup_highlight
.endproc


;*******************************************************************************
; CCDEL
; Handles the DEL key
.proc ccdel
	jsr src::start
	beq @done		; nothing to delete

	lda mode
	cmp #MODE_COMMAND	; handle COMMAND mode like REPLACE
	beq @del_rep

	jsr is_readonly
	beq @del_rep		; handle DEL in r/o mode the same as REPLACE
	lda text::insertmode	; INSERT or REPLACE?
	bne backspace		; if INSERT, continue to backspace

; command or replace mode
@del_rep:
	; if we're replacing (or in r/o mode), just move left if we can
	jsr ccleft
	bcc @done

	; at start of line: move to end of previous line
	jsr ccup
	bcs @done
	jmp end_of_line

@done:	rts
.endproc

;*******************************************************************************
; BACKSPACE
; Deletes the previous character in the source and moves the cursor as needed.
; If this command would effectively join two lines that would be too large
; for the screen, it does nothing (similar to the JOIN LINE command)
; OUT:
;  - mem::linebuffer: the new rendering of the line
;  - zp::curx: updated
;  - zp::cury: updated
.proc backspace
	lda zp::curx
	beq @prevline		; if cursor is at column 0, append current line
				; to the previous one
	jsr src::atcursor
	cmp #$0d
	beq @prevline

	jsr src::backspace
	bcs @done		; can't delete -> return

	lda #$14		; delete from the text buffer
	jsr text::putch
	bcs @done
	jsr sync_cur
	jmp print_current_line	; redraw line

@prevline:
	jsr src::prev		; move BEFORE the newline
	bcs @done
	jsr make_joined_line
	bcc @join

	; join failed; restore original line and source cursor
	jsr src::next
	jsr refresh_line
	sec
	rts

@join:	jsr bumpup
	jsr print_current_line	; redraw the join and its errors
	jmp sync_cur

@done:	rts
.endproc

;*******************************************************************************
; BUMP UP
; Bumps the screen up 1 row starting at zp::cury, erasing the contents of that
; row in the process
.proc bumpup
	ldx zp::cury
	beq @noscroll	; if cursor is at row 0, nothing to scroll

	; move the cursor
	dec zp::cury

	; scroll everything up from below the line we are bumping up to
	cpx height
	bcs @noscroll	; if cursor is at end of screen, nothing to scroll
	lda height
	jsr scrollup

@noscroll:
	; go to the bottom row and read the line that was moved up
	jsr src::pushp		; save current source pos
	lda height
	sec
	sbc zp::cury
	tax
	ldy #$00
	jsr src::downn		; move to the line that we're bringing up
	bcs @clr		; no new line to get -> erase the bottom row

	jsr src::home
	jsr editor_getline
	lda height
	jsr print_line		; restore annotations on the revealed line
	jmp @done

@clr:	; there is no line to scroll in; the bottom row still holds the stale
	; copy of the line that was scrolled up out of it
	lda height
	jsr clear_row

@done:	jsr src::popgoto	; restore source position
	jmp refresh_line	; restore buffer
.endproc

;*******************************************************************************
; SCROLLUP_WHOLE_SCREEN
; Scrolls the entire editor display (EDITOR_ROW_START to height) up
.proc scrollup_whole_screen
	ldx #EDITOR_ROW_START
	lda height

	; fall through to scrollup
.endproc

;*******************************************************************************
; SCROLLUP
; scrolls everything in the given range of rows and highlights the row that
; is scrolled in (if highlight is enabled)
; IN:
;  - .X: the row to start scrolling at
;  - .A: the row to stop scrolling at
.proc scrollup
	ldy #$01

	; fall through to scrollupn
.endproc

;*******************************************************************************
; SCROLLUPN
; scrolls everything in the given range of rows up by the given number of rows
; and highlights the row that is scrolled in (if highlight is enabled)
; IN:
;  - .X: the row to start scrolling at
;  - .A: the row to stop scrolling at
;  - .Y: the number of rows to scroll by
.proc scrollupn
@start=r1
@stop=r2
@num=r3
	stx @start
	sta @stop
	sty @num
	; scroll everything up from below the line we deleted
	jsr text::scrollupn
	jsr viewport::scroll_up

	; follow the highlight mark to the row it was scrolled to
	lda highlight_row
	sec
	sbc @num
	jsr hl_scrolled

	; shift colors up by the same amount
	ldx @start
	ldy @stop
	lda @num
	jsr draw::scrollcolorsu

.ifdef hard8x8
	; redraw the hard gutter for the newly scrolled screen
	jmp scr::draw_gutter
.else
	rts
.endif
.endproc

;*******************************************************************************
; COMMAND_GOTOLINE
; Converts the given string to a line number and navigates to it (if possible)
; IN:
;   - .XY: the string containing the line number to navigate to
.proc command_gotoline
	jsr atoi
	bcs @done
	jmp jump_line
@done:	rts
.endproc

;*******************************************************************************
; DRAW SRC LINE
; Draws the linebuffer to the given row and updates the color based on
; properties of the current source line
; IN:
;  - .A: the row to draw the text at
.proc draw_src_line
	pha			; save the row

	; if there's a breakpoint on this line, draw it
.ifdef ultimem
	jsr brkpt::get_current
.else
	jsr edit_current_file
	bcs @nobrk		; no file ID -> nothing is mapped to this line
	jsr brkpt::getbyline
.endif
	bcs @nobrk
	adc #$01		; 1 = inactive, 2 = active
	tay
	bne @row		; branch always (1 or 2)

@nobrk:	ldy #$00
@row:	pla			; restore the row
	tax
	pha			; save row to draw
	tya
	sta mem::breakpoint_rows,x

	; if there's an error on this line, color the row
	jsr errlog::get_current
	pla
	tax				; .X = row
	pha				; keep the row on the stack
	bcs @noerr			; no error on this line
	lda #COLOR_ERROR
	jsr draw::hline			; color the row (+gutter for hard8x8)
	jmp @drawtext

@noerr:	jsr draw::resetline		; reset color (and/or gutter)

@drawtext:
	pla				; restore the row
	jmp text::drawline
.endproc


;*******************************************************************************
; NEXT DRIVE
.proc next_drive
	lda zp::device
	cmp #$0f
	bcs __edit_refresh_status
	inc zp::device

	; fall through to __edit_refresh_status
.endproc

;*******************************************************************************
; REFRESH STATUS
; Redraws the status row with current editor information.
.export __edit_refresh_status
.proc __edit_refresh_status
	jsr ui::update_statusline
	jmp draw_status_bar
.endproc

;*******************************************************************************
; PREV DRIVE
.proc prev_drive
	lda zp::device
	cmp #$09
	bcc __edit_refresh_status
	dec zp::device
	jmp __edit_refresh_status
.endproc

;*******************************************************************************
; flag parameters for FIND's search direction/behavior
FIND_BWD      = $00	; search backward
FIND_FWD      = $01	; search forward
FIND_NEXTLINE = $80	; search forward on the line AFTER the current one

;*******************************************************************************
; PREV BANNER
; Navigates to the previous comment banner (";;;")
.proc prev_banner
	lda #FIND_BWD

	skw
	; fall through to NEXT BANNER (skip next_banner's flags)
.endproc

;*******************************************************************************
; NEXT BANNER
; Navigates to the next comment banner (";;;")
.proc next_banner
	lda #FIND_FWD|FIND_NEXTLINE	; don't match the line we're already on

	; search for banner and move to start of its line
	ldxy #banner_marker
	jsr find
	bcs :+
	jmp home
:	rts
.endproc

.pushseg
.CODE
banner_marker: .byte ";;;",0
.popseg

;*******************************************************************************
; COMMAND_FIND
; Gets a string from the user and searches (forward) for it in the source file
.proc command_find
@str=r0
	ldxy #@prompt_find
	jsr readinput
	bcc :+
	rts			; no input; abort

:	; make sure input is < max search length
	stxy @str
	ldy #$00
@validate:
	lda (@str),y
	beq @copy
	iny
	cpy #MAX_SEARCH_LEN+1
	bcc @validate
	jmp beep::short		; input too long

@copy:	ldy #$00
:	lda (@str),y
	sta mem::findbuff,y
	beq @cont
	iny
	bne :-

@cont:	; fall through to find_next

.PUSHSEG
.segment "EDITCODE"	; dereferenced by readinput in the banked context
@prompt_find: .byte "find",0
.POPSEG
.endproc

;*******************************************************************************
; FIND NEXT
; Navigates to the next match for the last FIND command
.proc find_next
	lda #FIND_FWD	; flag search FORWARD

	skw
	; fall through to FIND (skip find_prev)
.endproc

;*******************************************************************************
; FIND PREV
; Navigates to the previous match for the last FIND command
.proc find_prev
	lda #FIND_BWD	; flag search BACKWARD

	; search for the last FIND command's text
	ldxy #mem::findbuff
	; fall through to FIND
.endproc

;*******************************************************************************
; FIND
; Searches for the text given in .YX and moves the cursor to it if it's
; found
; IN:
;  - .XY: the text to find (0-terminated)
;  - .A:  the FIND_ flags to search with
; OUT:
;  - .C: set if no match was found (the cursor is left where it was)
.proc find
@string=zp::str0
@seekptr=zp::str2
@target=r8
@len=ra
@cnt=rd
@forward=re
@searchbuff=$120	; buffer of bytes to search
	sta @forward
	stxy @string

	jsr str::len
	sta @len
	bne :+
	sec
	rts		; if 0-length string, don't search

:	ldxy #strings::null
	jsr blank		; free up CPU for seeking

	jsr run::install_sigint	; reset SIGINT flag
	jsr src::pushp		; save source position

	; if we were asked to start search after current line, move to end of it
	bit @forward
	bpl :+
	jsr src::lineend

	; set the index to begin storing characters at:
	; 0 if searching forward, MAX_SEARCH_LEN-1 if searching backward
:	lda @forward
	bne :+
	lda #MAX_SEARCH_LEN-1
	skw
:	lda #$00
	sta @cnt

	jsr src::next	; start search AFTER character we're on

; fill the search buffer (MAX_SEARCH_LEN bytes)
@l0:	lda @forward
	bne :+
	jsr src::prev	; backward
	jsr src::start	; are we at start of source?
	jmp @l0next

:	jsr src::next	; forward
	jsr src::end	; are we at end of source?

@l0next:
	bne :+			; if not at start/end of source, continue
	lda #$00		; at start/end of source, terminate buffer
:	ldy @cnt
	sta @searchbuff,y	; copy char to search buffer

	lda @forward
	bne @searchfwd

@searchbwd:
	dec @cnt		; have we filled buffer?
	bpl @l0			; repeat til we have

	; seekptr = searchbuff + MAX_SEARCH_LEN - len
	lda #<(@searchbuff+MAX_SEARCH_LEN-1)
	sec
	sbc @len
	tax
	sta @seekptr
	ldy #>(@searchbuff+MAX_SEARCH_LEN-1)
	sty @seekptr+1
	bne @seekloop		; enter the main seek loop (branch always)

@searchfwd:
	inc @cnt
	cpy #MAX_SEARCH_LEN-1
	bne @l0

	; seekptr = searchbuff
	ldxy #@searchbuff
	stxy @seekptr

; see if the text we're looking for is in the buffer
@seekloop:
	; check if we should abort the search (user triggered SIGINT)
	lda __edit_sigint
	bne @abort

	jsr str::comparez
	beq @found

; if no match, shift the buffer, load a new byte, and try again
@next:	lda @forward
	bne @shiftleft

@shiftright:
	ldx #MAX_SEARCH_LEN-2
:	lda @searchbuff,x
	beq @notfound
	sta @searchbuff+1,x
	dex
	bpl :-

	; read a new byte to the left of the buffer
	lda #$00
	jsr src::start		; are we out of chars?
	beq :+			; if so, just store a 0 to the buffer
	jsr src::prev
:	sta @searchbuff
	jmp @seekloop		; not start of buff, continue (branch always)

@shiftleft:
	lda @searchbuff+1
	beq @notfound	  ; if buffer starts with 0 (EOF), we're done
	ldx #$00
:	lda @searchbuff+1,x
	sta @searchbuff,x
	inx
	cpx #MAX_SEARCH_LEN-1
	bcc :-

	; get a new byte (use 0 if EOF)
	lda #$00
	jsr src::end
	beq :+
	jsr src::next
:	sta @searchbuff+MAX_SEARCH_LEN-1
	jmp @seekloop		; not EOF, keep seeking (branch always)

@notfound:
	jsr beep::short
@abort:	jsr src::popgoto
	jsr unblank
	sec
	rts

@found:	jsr src::currline	; get the line we're moving to
	stxy @target

	lda @forward
	bne @fixforward

@fixbackward:
; for every newline in the buffer BEFORE the text we're looking for
; increment our target line
	lda #MAX_SEARCH_LEN-1
	sec
	sbc @len
	tay
:	lda @searchbuff,y
	beq :+
	cmp #$0d
	bne :+
	incw @target
:	dey
	bne :--

	; move source up to 1st matching character by advancing
	; (MAX_SEARCH_LEN-len) bytes
	lda #MAX_SEARCH_LEN-1
	sec
	sbc @len
	sta @cnt
:	ldx @cnt
	lda @searchbuff,x
	beq :+
	jsr src::next	; go up to word
:	dec @cnt
	bpl :--
	jsr src::prev	; TODO: why is this needed
	jsr src::prev
	jmp @srcfixed

@fixforward:
; for every newline in the buffer AFTER the text we're looking for
; decrement 1 from our target line
	ldy @len
	dey
@l2:	lda @searchbuff,y
	cmp #$0d
	bne :+
	decw @target
:	iny
	cpy #MAX_SEARCH_LEN
	bne @l2

	; move source back to 1st matching character by retreating
	; MAX_SEARCH_LEN bytes
	lda #MAX_SEARCH_LEN-1
	sta @cnt
:	ldx @cnt
	lda @searchbuff,x
	beq :+
	jsr src::prev	; go back MAX_SEARCH_LEN bytes (back to start of buffer)
:	dec @cnt
	bpl :--

@srcfixed:
	; source cursor is now at the start of the matched word, get its column
	jsr sync_x
	lda zp::srcx
	sta @cnt

	; move to the line containing the search word
	jsr src::popgoto	; restore old source position
	jsr jumps::begin	; add a jump point
	jsr unblank
	ldxy @target
	lda @cnt
	jsr goto_line_col	; go to the matched line and column
	jmp jumps::commit
.endproc

;*******************************************************************************
; GOTO END
; Goes to the the last line in the buffer
.proc goto_end
	ldxy #$ffff
	jmp jump_line
.endproc

;*******************************************************************************
; NEXT_ERR
; Navigates the cursor to the next error from the error log
.proc next_err
	jsr errlog::next
	bne edit_gotoline
	rts
.endproc

;*******************************************************************************
; GOTOLINE
; Sets the editor to the line in .YX and refreshes the screen.
; IN:
;  - .XY: the line number to go to
.proc edit_gotoline
	jsr move_to_line
	jmp line_navigated
.endproc

.proc move_to_line
@target=r6
@diff=r6		; lines to move up or down
@seekforward=r8		; 0=backwards 1=forwards
@rowsave=rb
@tmp=rc
@cnt=rc
	; clamp target to the total # of lines
	cmpw src::lines
	bcc :+
	ldxy src::lines
:	stxy @target
	iszero @target
	bne :+
	ldxy #1
	stxy @target	; clamp target to line 1

:	cmpw src::line	; is the target forward or backward?
	bne :+
	rts		; already on target line

:	lda #$00
	rol
	sta @seekforward
	beq @beginbackward

; get the number of lines to move forwards
@beginforward:
	lda @target
	sec
	sbc src::line
	sta @diff
	tax
	lda @target+1
	sbc src::line+1
	sta @diff+1
	bne @long

@maybeshort:
	; if cury + (target-src) < height, the target is on the current
	; screen
	lda zp::cury
	clc
	adc @diff
	bcs @long	; if carry is set, must be long
	cmp height
	bcc @short
	bcs @long

; get the number of lines to move backwards
@beginbackward:
	lda src::line
	sec
	sbc @target
	sta @diff
	lda src::line+1
	sbc @target+1
	sta @diff+1
	bne @long

	lda zp::cury	; is (cury - diff) > 0? (is the line on screen?)
	sec
	sbc @diff
	bcc @long

@short:	lda @seekforward
	bne @shortdown

; move up and move cursor
@shortup:
	jsr ccup
	dec @diff
	bne @shortup
	rts

@shortdown:
	jsr ccdown
	dec @diff
	bne @shortdown
	rts

@long:  ; get first line of source buffer to render
	; (target +/- (EDITOR_HEIGHT - cury))
	jsr src::home

	; is the target within 1 screen?
	lda @diff+1
	bne @longlong
	lda @diff
	cmp height
	bcs @longlong

	lda @seekforward
	beq @shortlongbwd
@shortlongfwd:
	; scroll up by (diff - (height-cury)) characters
	lda height
	sec
	sbc zp::cury
	sta @tmp
	lda @diff
	sec
	sbc @tmp
	tay
	sty @tmp
	lda height
	ldx #$00
	jsr scrollupn		; scroll text/colors/breakpoints/gutter
	lda zp::cury
	sec
	sbc @tmp
	bpl @longmove_cont	; branch always

@shortlongbwd:
	; scroll down by (diff - cury) characters
	lda @diff
	sec
	sbc zp::cury
	pha
	tay
	lda #$00
	ldx height
	jsr scrolldownn

	pla
	clc
	adc zp::cury
	bpl @longmove_cont	; branch always

@longlong:
	lda @diff
	sec
	sbc height
	tax
	lda @diff+1
	sbc #$00
	tay

	bpl @movesrc
	; (diff - EDITOR_HEIGHT) < 0, need to move in the opposite direction
	stxy @diff
	lda #$00
	sec
	sbc @diff
	tax
	ldy #$00		; hi byte is 0, can't be < -EDITOR_HEIGHT
	lda @seekforward
	beq :+
	jsr src::upn		; move up before we render downward
	jmp @longf_cont
:	jsr src::downn		; move down before we we render upward
	jmp @longb_cont

; move up or down through the source to get to the start line that we'll
; redraw from
@movesrc:
	lda @seekforward
	beq @longb

@longf:	jsr src::downn	; go to the first line to render
@longf_cont:
	lda #EDITOR_ROW_START
	jmp @longmove_cont

@longb:	jsr src::upn	; go to the first line to render
@longb_cont:
	lda height

@longmove_cont:
	sta zp::cury
@l0: 	jsr editor_getline
	jsr print_current_line
	jsr is_visual
	bne @visdone

	; if we are on the selection that the line began at,
	; only reverse the section of the line that is highlighted
	jsr cmp_vis_start
	bne @noteq

@eq:	lda @seekforward
	beq :+
; forward: reverse from (visual_start_x, end)
	jsr text::rendered_line_len
	ldy visual_start_x
	bpl @rvspart			; branch always

; backward: reverse from (0, visual_start_x+1)
:	ldy #$00
	ldx visual_start_x
@rvspart:
	lda zp::cury
	jsr scr::rvsline_part
	jmp @visdone			; continue

@noteq:	; only reverse if we are below (forward selection) or behind (backward
	; selection) the visual start-line
	lda @seekforward
	beq :+

; highlight forward
	; are we below the start line?
	bcc @visdone			; not below start line, don't highlight
	bcs @rvs0

:	; are we above the start line?
	bcs @visdone			; not above start line, don't highlight
@rvs0:	jsr rvs_current_line

@visdone:
	lda @seekforward
	bne @rowdown

@rowup: lda zp::cury
	beq @updone
	dec zp::cury
	jsr src::up
	bcc @l0

	; draw the last row (src::up will return .C=1 for it)
	jsr editor_getline
	lda #$00
	jsr print_line

@updone:
	jsr is_visual
	bne @renderdone

	; reverse from [curx, line-end)
	jsr text::rendered_line_len
	pha
	lda #$00
	jsr text::index2cursor
	stx @tmp
	pla
	cmp @tmp
	beq @renderdone
	ldx @tmp
	inx		; TODO: why do we need this?
	ldy #$00
	beq @rvs2

@rowdown:
	inc zp::cury
	jsr src::down
	bcs @clrextra
	ldx zp::cury
	cpx height
	bcc @l0

	jsr editor_getline
	jsr print_current_line

@downdone:
	jsr is_visual
	bne @renderdone

	cpx #MODE_VISUAL
	beq @vis
@visline:
	; if VISUAL LINE, reverse the entire line
	jsr rvs_current_line
	jmp @renderdone

@vis:	; reverse the line according to the current VISUAL mode
	lda mem::linebuffer
	ldx #$00
	cmp #$09		; TAB
	bne @rvs
	jsr src::right
	ldx #TAB_WIDTH+1
@rvs:	ldy #$00
	lda zp::cury
@rvs2:	jsr scr::rvsline_part
	jmp @renderdone

; if we ran out of source but we're not at the end of the screen,
; clear whatever rows are left
@clrextra:
	jsr text::clrline
	lda zp::cury
	sta @rowsave

	; clear rows [cury, height] inclusive
	jsr clear_rows

	lda @rowsave
	sta zp::cury

@renderdone:
	jmp sync_cur		; re-sync cursor column
.endproc

.segment "EDITCODE"

;*******************************************************************************
; UPDATE PROGRESS
; Called per instruction during assembly and as work advances during linking
.export __edit_update_progress
.proc __edit_update_progress
.if .defined(vic20) .and .defined(soft4x8)
@bm=r0
	; if verifying or in monitor, don't show visual progress
	lda zp::verify
	ora __edit_assembly_quiet
	bne @done

	jsr get_progress_addr
	ldy progress_count
	lda (@bm),y
	eor #$ff
	sta (@bm),y
	iny
	tya
	and #$07
	sta progress_count
@done:
.else
.endif
	rts
.endproc

;*******************************************************************************
; GET PROGRESS ADDR
; Returns the address of the progress character cell
; OUT:
;   - r0: address of the cell to use for the progress indicator
.if .defined(vic20) .and .defined(soft4x8)
.proc get_progress_addr
@bm=r0
	lda status_row
	asl
	asl
	asl
	;clc
	adc bm::columnslo
	sta @bm
	lda bm::columnshi
	sta @bm+1
	rts
.endproc
.endif

;*******************************************************************************
; SCROLLDOWN
; Scrolls everything in the given range of rows by 1 and highlights the row that
; is scrolled in (if highlight is enabled)
; IN:
;  - .A: the row to start scrolling at
;  - .X: the row to stop scrolling at
.proc scrolldown
	ldy #$01

	; fall through to scrolldownn
.endproc

;*******************************************************************************
; SCROLLDOWNN
; scrolls everything in the given range of rows by the given number of rows
; and highlights the row that is scrolled in (if highlight is enabled)
; IN:
;  - .A: the row to start scrolling at
;  - .X: the row to stop scrolling at
;  - .Y: number of rows to scroll
.proc scrolldownn
@start = r1
@stop  = r2
@num   = r3
	stx @stop
	sta @start
	sty @num
	jsr text::scrolldownn
	jsr viewport::scroll_down

	; follow the highlight mark to the row it was scrolled to
	lda highlight_row
	clc
	adc @num
	jsr hl_scrolled

	; shift colors down by 1
	ldx @start
	ldy @stop
	lda @num
	jsr draw::scrollcolorsd

.ifdef hard8x8
	; redraw the hard gutter for the newly scrolled screen
	jmp scr::draw_gutter
.else
	rts
.endif
.endproc

;*******************************************************************************
; REPORT DRIVE ERROR
; Reports the error that was last read from the drive (iec::readerr)
.proc report_drive_error
	ldxy #mem::drive_err
	lda mem::drive_err
	bne :+				; if drive gave us a message, report it
	ldxy #strings::drive_error	; if it didn't, report a generic error
:	jmp report_error
.endproc

;*******************************************************************************
; REPORT ERROR
; Reports a general error in an alert and waits for the user to acknowledge it
; IN:
;   - .XY: address of string to report
report_error = alert::show

;*******************************************************************************
; REPORT ERRCODE
; Reports the given error in an alert and waits for the user to acknowledge it
; IN:
;   - .A: the code of the error to report
.proc report_errcode
	jsr err::get
	RENDER_STR
	jmp alert::show
.endproc

;*******************************************************************************
; REPORT TYPEIN ERROR
; Reports just the error message for the given error.
; This is used for giving the user realtime errors as they are typing in their
; program
; IN:
;  - .A: the error code
.export __edit_typein_error = report_typein_error
.proc report_typein_error
	jsr err::get
	jsr text::info
	jmp beep::short
.endproc

;*******************************************************************************
; LOG ASM RESULT
; Logs information about the assembly after it is complete.
.proc log_asm_result
@i=zp::editortmp
	jsr log::banner
	ldxy #strings::done
	jsr log::out
	ldxy #strings::newl
	jsr log::out
	jsr log::banner

	ldxy #@files
	jsr print_log_banner

	lda #$00
	sta @i
:	cmp dbgi::numfiles
	beq @done
	CALLMAIN dbgi::get_filename
	jsr log::out
	inc @i
	lda @i
	bne :-
@done:	rts

;-------------------------------------------------------------------------------
; format string; rendered from the MAIN context (RENDER_STR)
.PUSHSEG
.RODATA
@files:
.ifdef hard8x8
.byte ESCAPE_SPACING,8
.else
.byte ESCAPE_SPACING,16
.endif
.byte "files",0
.POPSEG
.endproc

;*******************************************************************************
; SRC2SCREEN
; Takes the given source line number and returns its row position on the screen.
; IN:
;  - .XY: the line number to get the screen row of
; OUT:
;  - .A: the row that the line number resides on
;  - .C: set if the line number is not on screen
.proc edit_src2screen
@top=zp::editortmp
	; find the first source line displayed in the window
	lda src::line
	sec
	sbc zp::cury
	sta @top
	lda src::line+1
	sbc #$00
	sta @top+1

	; subtract the first line and reject rows outside the source window
	txa
	sec
	sbc @top
	tax
	tya
	sbc @top+1
	bne @done
	bcc @done
	txa
	cmp height
	bne @ret
	clc
@ret:	rts

@done:	sec			; line off screen
	rts
.endproc

;*******************************************************************************
; SYNC CUR
; Syncs the physical cursor with the source one
.export sync_cur
.export __edit_sync_cur = sync_cur
.proc sync_cur
	lda zp::srcx
	jsr gotoindex
	RETURN_OK
.endproc

;*******************************************************************************
; SET REPLACE CURSOR
; Sets the cursor to display to 'REPLACE' (used in a variety of modes).
; This cursor doesn't just affect how the cursor looks, it also affects where
; the cursor sits on a TAB character.  In REPLACE mode, the cursor sits at the
; end of the TAB character
.proc use_replace_cursor
	lda #TEXT_REPLACE
	skw			; skip the LDA #TEXT_INSERT
.endproc

;*******************************************************************************
; USE INSERT CURSOR
; Sets the cursor to display to 'INSERT' (used in INSERT mode).
.proc use_insert_cursor
	lda #TEXT_INSERT
	sta text::insertmode
	rts
.endproc

;*******************************************************************************
; LOAD SID
; Loads the given SID filename
; IN:
;   - .XY: filename of the .(P)SID file to load
.ifdef c64
.export __edit_load_sid
.proc __edit_load_sid
@file=r9
	stxy @file
	ldxy #strings::loading
	jsr blank
	ldxy @file
	jsr __sid_load

	php
	pha
	jsr unblank
	jsr ui::update_statusline
	jsr draw_status_bar
	pla
	plp
	cli
	rts
.endproc

;*******************************************************************************
; SID VIEW
; Loads the directory viewer with a filter for SID files
.proc sidview
	jsr scr::savebuf
	jsr scr::blank
	jsr __dir_sid
	bcc :+
	jmp report_errcode
:	rts
.endproc

;*******************************************************************************
; SID RESTART
; Restarts the active SID file's playback
.proc sidrestart
	jsr __sid_restart
	bcc :+
	jmp report_errcode
:	rts
.endproc
.endif

;*******************************************************************************
; DIR VIEW
; Opens the directory viewer
.proc dirview
	jsr scr::savebuf

	; re-highlight status row (clobbered by savebuf)
	jsr draw_status_bar

	jsr scr::blank
	jsr dir::view
	bcc :+
	jmp report_drive_error
:	rts
.endproc

.PUSHSEG
.ifdef c64
.segment "EDITMAIN"
.endif
;*******************************************************************************
; JUMP BUFFER
; Records a successful buffer selection in navigation history
; IN:
;  - .A: buffer to select
; OUT:
;  - .C: set if the buffer is unavailable
.proc jump_buffer
	pha
	jsr jumps::begin
	pla
	jsr goto_buffer
	bcs @done
	jmp jumps::commit
@done:	rts
.endproc

;*******************************************************************************
; JUMP LOG
; Records navigation into or out of the log buffer
.proc jump_log
	jsr jumps::begin
	jsr show_log
	jmp jumps::commit
.endproc

;*******************************************************************************
; JUMP LINE
; Records a line navigation only when it changes the current position
; IN:
;  - .XY: destination line
.proc jump_line
	jsr jumps::begin
	jsr edit_gotoline
	jmp jumps::commit
.endproc

;*******************************************************************************
; OPEN
; Loads the given file.
; IN:
;  - .XY: filename to open
; OUT:
;  - .C: set if opening failed
.proc __edit_open
	jsr jumps::begin
	jsr edit_load
	bcs @done
	jmp jumps::commit
@done:	rts
.endproc

;*******************************************************************************
; JUMP FORWARD
; Returns to the next position in navigation history
.proc jumpforward
	jsr jumps::forward
	bcc jump_to
	rts
.endproc

;*******************************************************************************
; JUMP BACK
; Returns to the previous position in navigation history
.export jumpback
.proc jumpback
	jsr jumps::back
	bcc jump_to
	rts
.endproc

;*******************************************************************************
; JUMP TO
; Activates a history destination and restores its line and byte column
; IN:
;  - .A:  destination buffer
;  - .XY: destination line
;  - r0:  destination column (clamped to the current line length)
.proc jump_to
@column=r0
@buffer=r3
	sta @buffer
	lda @column
	pha
	txa
	pha
	tya
	pha

	lda @buffer
	cmp #LOG_BUFFER
	bne @set
	cmp src::activebuff
	beq @set
	jsr show_log
	jmp @position
@set:	jsr src::forceset
	jsr buffer_selected
	jsr refresh

@position:
	pla
	tay
	pla
	tax
	pla
	; fall through to goto_line_col
.endproc

;*******************************************************************************
; GOTO LINE COL
; Moves the cursor to the given line and character column
; IN:
;  - .XY: destination line
;  - .A:  destination column (clamped to the line length)
.proc goto_line_col
@remaining=zp::editortmp
	pha
	jsr edit_gotoline
	jsr src::home
	pla
	sta @remaining
	beq @sync
@right:	jsr src::right
	bcs @sync
	dec @remaining
	bne @right
@sync:	jmp sync_cur
.endproc
.POPSEG

;*******************************************************************************
; GOTO INDEX 0
; Moves the cursor's x-coordinate to the index of the first character
; in the linebuffer
.proc gotoindex0
	lda #$00

	; fall through to gotoindex
.endproc

;*******************************************************************************
; GOTO INDEX
; Moves the cursor's x-coordinate to the index of the given character
; IN:
;   - .A: the index of the character in the linebuffer to move the cursor to
.proc gotoindex
	jsr text::index2cursor
	stx zp::curx
	rts
.endproc

;*******************************************************************************
; ADVANCE TAB
; Advances the cursor to the next tab stop
.proc advance_tab
	jsr text::tabr_dist
	clc
	adc zp::curx
	sta zp::curx
	dec zp::curx
	rts
.endproc

;*******************************************************************************
; DRAW ACTIVE LINE
; Draws the contents of the linebuffer at the current cury position
.proc draw_active_line
	lda zp::cury
	jmp text::drawline
.endproc

;*******************************************************************************
; IS READONLY
; Returns .Z set if the buffer should not allow edits (true if readonly has
; been explictly enabled or if we are in a VISUAL editing mode)
; OUT:
;   - .Z: set if the editor is currently in readonly mode
.proc is_readonly
	ldx readonly
	beq is_visual	; not in readonly mode, check VISUAL (treat as RO)
@ro:	ldx #$00	; set .Z
	rts
.endproc

;*******************************************************************************
; CMP VIS START
; Checks if the source cursor is on the line that the visual selection began
; on.  Assumes that we are in VISUAL/(LINE) mode
; OUT:
;   - .Z: set if the source cursor is on the line the selection began at
;   - .C: set if the source cursor is on a line >= to line selection began at
.proc cmp_vis_start
	jsr src::currline
	cmpw visual_start_line
	rts
.endproc

;*******************************************************************************
; IS VISUAL
; Returns .Z set if the current mode is VISUAL or VISUAL_LINE
; OUT:
;  - .X: the current editor mode
;  - .Z: set if current mode is VISUAL or VISUAL_LINE
.proc is_visual
	ldx mode
	cpx #MODE_VISUAL
	beq :+
	cpx #MODE_VISUAL_LINE
:	rts
.endproc

;*******************************************************************************
; SET_HIGHLIGHT
; Sets the line to highlight and enables line-highlight
; IN:
;  - .XY: the line to highlight
.proc edit_sethighlight
	stxy __edit_highlight_line
	jsr hl_erase			; clear highlight marker

	jsr edit_current_file		; .A = current buffer's file ID
	bcc @setfile
	lda #$ff			; no file ID; use invalid id
@setfile:
	sta highlight_file

	lda #$01
	sta __edit_highlight_en		; flag highlight as ON

	; display the mark on the row the line occupies
	ldxy __edit_highlight_line
	jsr edit_src2screen
	bcc hl_mark			; .A = that row
	rts
.endproc

;*******************************************************************************
; HL MARK
; Moves the highlight mark to the given row
; IN:
;  - .A: row to display the mark on
.proc hl_mark
	cmp highlight_row
	beq @done		; the mark is already on this row
	pha
	jsr hl_erase		; take it off the row it's on now
	pla
	sta highlight_row
	jmp draw::rvs_underline
@done:	rts
.endproc

;*******************************************************************************
; HL REDRAW
; Redraws the highlight row on the newly redrawn row containing the highlight
; IN:
;  - .A: the row that was redrawn (the caller already checked that it displays
;                                 the highlighted line)
.proc hl_redraw
.ifndef hard8x8
	jsr hl_rowgone		; redraw clobbered the highlight
.endif
	jmp hl_mark		; (text mode draws the mark in the gutter, not the row)
.endproc

;*******************************************************************************
; HL ROWGONE
; Clears the highlight mark if it was on the given row, whose contents have
; just been destroyed by a redraw or clear.
; IN:
;  - .A: the row whose contents were destroyed
; OUT:
;  - .A: unchanged
.proc hl_rowgone
	cmp highlight_row
	bne @done
	ldx #HL_NONE
	stx highlight_row
@done:	rts
.endproc

;*******************************************************************************
; HL SCROLLED
; Updates the row the highlight mark is displayed on after the rows in
; [@start, @stop] were scrolled.  The mark is displayed in the contents of the
; row it is on, which the scroll moves (draw::scrollcolors carries the hard8x8
; gutter marker along with them), so only the recorded row changes here.
; Does nothing if the mark is not on a row that moved, and drops the mark if
; its row was scrolled out of the range.
; IN:
;  - .A: the row the mark moved to (its row -/+ the number of rows scrolled)
;  - r1: first row in the scroll range
;  - r2: last row in the scroll range
;  - r3: number of rows scrolled
.proc hl_scrolled
@start=r1
@stop=r2
@num=r3
	; HL_NONE ($ff) is > every row, so undisplayed mark fails this check
	ldx highlight_row
	cpx @start
	bcc @done		; above the scrolled rows: it didn't move

	cpx @stop
	beq @inside
	bcs @done		; below the scrolled rows: it didn't move

@inside:
	pha
	lda @stop
	sec
	sbc @start
	cmp @num
	pla
	bcc @off
	cmp @start
	bcc @off		; scrolled off the top of the range
	cmp @stop
	beq @set
	bcc @set
@off:	lda #HL_NONE		; its row was scrolled away
@set:	sta highlight_row
@done:	rts
.endproc

;*******************************************************************************
; HL ERASE
; Clears the highlight mark off the row it is displayed on (if any).
.proc hl_erase
	lda highlight_row
	cmp #HL_NONE
	beq @done		; the mark isn't on the display
	ldx #HL_NONE
	stx highlight_row
.ifdef hard8x8
	txa
.endif
	jmp draw::rvs_underline	; toggle the mark back off its row
@done:	rts
.endproc

;*******************************************************************************
; START PROGRESS
; Enables progress display during assembly and linking
.proc start_progress
.if .defined(vic20) .and .defined(soft4x8)
@bm=r0
	jsr get_progress_addr
	lda #$00
	ldy #$07
:	sta (@bm),y
	dey
	bpl :-
	sta progress_count
.endif
	rts
.endproc

;*******************************************************************************
; BLANK
; Blanks the screen and displays a message about what is happening during
; the blanking
; IN:
;   - .XY: string to display while screen is blanked
.proc blank
	jsr print_info
	jmp scr::blank
.endproc

;*******************************************************************************
; UNBLANK
; Restores the default screen
unblank = scr::unblank

;*******************************************************************************
; ASSEMBLY FILE
; Refreshes assembly status when entering or returning from an include.
.export __edit_assembly_file
.proc __edit_assembly_file
	lda __edit_assembly_quiet
	bne assembly_info_done
	lda dbgi::file
	CALLMAIN dbgi::get_filename
	bcs assembly_info_done

	; fall through with the filename
.endproc

;*******************************************************************************
; ASSEMBLY INFO
; Displays the current pass and filename being assembled
; IN:
;   - zp::pass: pass # (1 or 2)
;   - .XY:      filename
.proc assembly_info
	tya
	pha
	txa
	pha
	lda zp::pass
	ora #'0'
	pha
	ldxy #strings::assembling
	jsr print_info
	jsr scr::blank
	jmp start_progress
::assembly_info_done:
	rts
.endproc

;*******************************************************************************
; LINKING FILE
; Displays the current linker pass and object filename
; IN:
;   - .A:  pass # (1 or 2)
;   - .XY: filename
.export __edit_linking_file
.proc __edit_linking_file
	sta r0
	tya
	pha
	txa
	pha
	lda r0
	ora #'0'
	pha
	ldxy #strings::linking_file
	jsr print_info
	; Status rendering touches the glyph borrowed by the blanked gutter.
	jsr scr::blank
	jmp start_progress
.endproc

;*******************************************************************************
; PRINT_INFO
; Updates the status line with the given info message and refreshses the status
.proc print_info
	lda status_row
	JUMPMAIN text::print
.endproc

;*******************************************************************************
; BUFFER FILE ID
; Returns the debug file ID that the given source buffer's name is mapped to.
; IN:
;  - .A: the buffer to get the debug file ID of
; OUT:
;  - .A: the debug file ID of the buffer
;  - .C: set if the buffer is unnamed or its name isn't mapped to an ID
.proc buffer_fileid
	JUMP FINAL_BANK_DEBUG, dbgi::buffer_fileid
.endproc

;*******************************************************************************
; CURRENT FILE ID
; Returns the debug file ID of the active source buffer as well as the current
; line we are on in that buffer
; OUT:
;  - .A:  the debug file ID of the current file
;  - .XY: the current line in the file
;  - .C: set if there is no debug file ID for the active buffer
.proc edit_current_file
	lda src::activebuff
	jsr buffer_fileid
	jmp src::currline	; preserves the file lookup carry
.endproc

;*******************************************************************************
; INIT LOG
; Opens a new log file and prints "pass 1"
; filename
; IN:
;   - .XY: the filename to print
.proc init_log
@name=r0
	jsr log::new
	bcc :+
	rts
:	jsr log::banner
	ldxy #strings::pass1
	jmp print_log_banner
.endproc

;*******************************************************************************
; LOG PASS 2
; Prints a banner to separate pass 1 logs and then "PASS 2" to the log file
.proc log_pass2
	jsr log::banner
	ldxy #strings::pass2
::print_log_banner:
	RENDER_STR
	jsr log::out
	jmp log::banner
.endproc

;*******************************************************************************
; TOGGLE AUTOFORMAT
; Toggles auto-formatting enable/disable
.proc toggle_autoformat
	lda #$01
	eor fmt::enable
	sta fmt::enable
	rts
.endproc

;*******************************************************************************
; BUFFER KEY
; Adds the given character to the input "buffer" display
; This is used for, for example, numbers, 'y', and other keys that are not
; immediately handled
.proc buffer_key
	pha
	jsr text::clrinfo
	jsr ui::update_statusline
	pla
	pha
	sta mem::statusline+KEYBUFFER_COL
	jsr draw_status_bar
	inc bufferedkeys
	pla
	rts
.endproc

;*******************************************************************************
; REFRESH LINE
; Reloads the linebuffer with its correct contents from the source buffer
.pushseg
.CODE
edit_refreshline:
.proc refresh_line
	jsr src::pushp
	jsr src::home
	jsr editor_getline
	jmp src::popgoto
.endproc
.popseg

;*******************************************************************************
; TOGGLE VIS WS
; Toggles visual TABs.
.proc toggle_vis_ws
	lda text::show_ws
	eor #$01
	sta text::show_ws
	jmp refresh
.endproc

;*******************************************************************************
; COMMANDS
; Table of commands and their corresponding handler vectors
commands:
; these commands are only handled while in RW mode (NOT in the debugger)
rw_commands:
	.byte $49		; I (insert start of line)
	.byte $69		; i (insert)
	.byte $72		; r (replace char)
	.byte $52		; R (replace mode)
	.byte $41		; A (append to line/insert)
	.byte $61		; a (append to character)
	.byte $43		; C (change line)
	.byte $64		; d (delete)
	.byte $44		; D (delete to end)
	.byte $70		; p (paste below)
	.byte $50		; P (paste above)
	.byte $78		; x (erase char)
	.byte $4f		; O (Open line above cursor)
	.byte $6f		; o (Open line below cursor)
	.byte $4a		; J (join line)
	.byte $3b		; ; (comment out)
	.byte $76		; v (enter visual mode)
	.byte $56		; V (enter visual line mode)
	.byte $79		; y (yank)
	.byte $73		; s (substitute char)
	.byte $53		; S (substitute line)
	.byte K_UNDO		; u (undo)
	.byte K_REDO		; CTRL + r (redo)
; commands below this work while in "readonly" mode (debugger)
num_rw_commands=*-rw_commands

;-------------------------------------------------------------------------------
; these commands are handled in RO/RW modes
ro_commands:
	.byte K_DIR		; - (show directory)
	.byte $68		; h (left)
	.byte $6c		; l (right)
	.byte $6b		; k (up)
	.byte $6a		; j (down)
	.byte $65		; e (end of word)
	.byte $62		; b (beginning of word)
	.byte $77		; w (word advance)
	.byte $30		; 0 (column 0)
	.byte $4c		; L (last line)
	.byte $48		; H (home [first] line)
	.byte $14		; DEL (back)
	.byte $20		; SPACE (right)
	.byte $47		; G (goto end)
	.byte $67		; g (goto start)
	.byte K_FIND_NEXT	; n (go to next search result)
	.byte K_FIND_PREV	; N (go to previous search result)
	.byte $24		; $ (end of line)
	.byte $5b		; [ (previous empty line)
	.byte $5d		; ] (next empty line)
	.byte $25		; % (matching bracket)
	.byte $0d		; RETURN (go to start of next line)
	.byte $7a		; z (move screen prefix)
	.byte K_FIND		; / (find)
	.byte K_GETCMD		; get command
	.byte K_HELP		; ? (help)
numcommands=*-commands

;-------------------------------------------------------------------------------
; command tables for COMMAND mode key commands
.linecont +
.define cmd_vecs \
	insert_start, enter_insert, replace_char, replace, \
	append_to_line, append_char, change_line, delete, delete_to_end, \
	paste_below, paste_above, delete_char, \
	open_line_above, open_line_below, join_line, comment_out, \
	enter_visual, enter_visual_line, command_yank, sub_char, sub_line, \
	undo::undo, undo::redo, \
	dirview, ccleft, ccright, ccup, ccdown, endofword, \
	beginword, word_advance, home_col, last_line, \
	home_line, ccdel, ccright, goto_end, goto_start, find_next, find_prev, \
	end_of_line, prev_empty_line, next_empty_line, match_bracket, \
	begin_next_line, \
	command_move_scr, \
	command_find, get_command, help::show
.linecont -

command_vecs_lo: .lobytes cmd_vecs
command_vecs_hi: .hibytes cmd_vecs

; Source reads for the editor include the offscreen columns.
editor_getline = src::get
