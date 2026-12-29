;*******************************************************************************
; DEBUG.ASM
; This file contains the debugger code, which is the main loop while debugging
; and assembled program.
;*******************************************************************************

.include "alert.inc"
.include "asm.inc"
.include "asmflags.inc"
.include "breakpoints.inc"
.include "monitor.inc"
.include "cursor.inc"
.include "debuginfo.inc"
.include "draw.inc"
.include "edit.inc"
.include "errors.inc"
.include "file.inc"
.include "flags.inc"
.include "format.inc"
.include "gui.inc"
.include "labels.inc"
.include "irq.inc"
.include "key.inc"
.include "keycodes.inc"
.include "layout.inc"
.include "limits.inc"
.include "macros.inc"
.include "memory.inc"
.include "memview.inc"
.include "screen.inc"
.include "settings.inc"
.include "sim6502.inc"
.include "source.inc"
.include "string.inc"
.include "strings.inc"
.include "target.inc"
.include "text.inc"
.include "util.inc"
.include "watches.inc"
.include "ui.inc"
.include "vmem.inc"
.include "zeropage.inc"

.include "ram.inc"
.include "runtime.inc"

.ifdef vic20
	.include "vic20/fastcopy.inc"
CUR_BANK .set FINAL_BANK_MAIN
.endif

.import __DEBUGGER_LOAD__
.import __DEBUGGER_SIZE__

.import stop_tracing		; flag to halt a trace command
.import PROGRAM_STACK_START	; initial stack offset for user program.

;*******************************************************************************
; layout constants for the register view
REG_PC_OFFSET = 0
REG_A_OFFSET  = 5
REG_X_OFFSET  = 8
REG_Y_OFFSET  = 11
REG_SP_OFFSET = 14

;*******************************************************************************
; ACTION constants
; These tell us what command the user last executed when we return to the
; debugger via a BRK or NMI
ACTION_STEP           = 1	; action for STEP command
ACTION_STEP_OVER      = 2	; action for STEP OVER command
ACTION_GO_START       = 4	; action for first instruction of GO command
ACTION_GO             = 5	; action for subsequent GO instructions
ACTION_TRACE_START    = 6
ACTION_TRACE          = 7	; action for TRACE command
ACTION_STEP_OUT_START = 8
ACTION_STEP_OUT       = 9	; action for STEP OUT command (must be last)

;*******************************************************************************
; IFACE (interface) constants
; These are the valid values for dbg::interface. This value determines the
; interface that is entered in the debug breakpoint handler
DEBUG_IFACE_GUI  = 0	; GUI interface (returns to visual debugger)
DEBUG_IFACE_TEXT = 1	; text interface (returns to TUI)

;*******************************************************************************
debugtmp = zp::debuggertmp	; scratchpad

;*******************************************************************************
.ifdef ultimem
.segment "SIMRAM_INTERNAL"
.else
.segment "VSYSRAM"
.endif
; $00-$200 is stored in the main BSS segment for faster access by the simulator
.export prog00
prog00:	.res $400	; $00-$0400

; backup for low RAM when the user's values (prog00) are swapped in

.ifdef ultimem
.segment "SIMDBG_00"
.endif
dbg00:  .res $400	; $00-$400

;*******************************************************************************
; Program state variables

.segment "SHAREBSS"

.export __debug_interface
__debug_interface: .byte DEBUG_IFACE_GUI

.BSS

;*******************************************************************************
; previous values for registers etc.
.export __debug_sw_valid
__debug_sw_valid: .byte 0	; if !0, stopwatch is valid

breakpoints_active: .byte 0	; if !0 breakpoints are installed

; storage for the user NMI and BRK vectors in cases where they
; are replaced with special debug ones
.PUSHSEG
.segment "BSS_NOINIT"
.export progvecs
progvecs: .res DBGVECS_SIZE

.export __debug_user_program_active
__debug_user_program_active: .byte 0
.POPSEG

.export __debug_extended_state
show_extended_state:
__debug_extended_state: .byte 0	; if !0, debugger shows extra machine state

lineset: .byte 0		; not zero if we know the line number we're on

; set if interrupt was triggered by BRK
.export __debug_is_brk
__debug_is_brk: .byte 0

step_out_depth: .byte 0 ; # of RTS's to wait for when "stepping out"

.segment "SHAREBSS"
;*******************************************************************************
; ENABLE EXPANSION
; This flag controls how BASIC is initialized with the NEW command. Setting it
; to 0 will initialize BASIC as if a 8+K expansion is installed.
; When this flag is !0, NEW will initialize BASIC as if no expanision is
; installed
.export __debug_enable_expansion
__debug_enable_expansion: .byte 0

.export __debug_numbreakpoints
__debug_numbreakpoints: .byte 0

;*******************************************************************************
; BREAKPOINTS
.export __debug_breakpointslo
.export __debug_breakpointshi
.export __debug_breakpoint_lineslo
.export __debug_breakpoint_lineshi
.export __debug_breakpoint_fileids

;*******************************************************************************
; The following tables must be stored together and
; NUM_BREAKPOINT_TABLES must be set to the number of them
; We iteratively modify the values within these tables
NUM_BREAKPOINT_TABLES=7
.export __debug_breakpoint_data = breakpoint_data
breakpoint_data:
__debug_breakpointslo:
breakpointslo:              .res MAX_BREAKPOINTS	; LSB's of the break points
__debug_breakpointshi:
breakpointshi:              .res MAX_BREAKPOINTS	; MSB's of the break points
__debug_breakpoint_lineslo: .res MAX_BREAKPOINTS	; breakpoint line # (LSB)
__debug_breakpoint_lineshi: .res MAX_BREAKPOINTS	; breakpoint line # (MSB)
__debug_breakpoint_fileids: .res MAX_BREAKPOINTS	; breakpoint file ID's

.export __debug_breakpoint_flags
__debug_breakpoint_flags:
breakpoint_flags: .res MAX_BREAKPOINTS ; active state of breakpoints
breaksave:        .res MAX_BREAKPOINTS ; backup of instructions under the BRKs
.export __debug_breakpoint_bytes = *-breakpoint_data

.CODE
;*******************************************************************************
; MAIN-bank entry points for the cold UI/logic
.export __debug_gotoaddr
.export __debug_gotolabel
.export __debug_load_file
.export __debug_update_pc_view
.export __debug_update_line_view
.export __debug_setbrkatline
.export __debug_setbrkataddr
.export __debug_brksetaddr
.export __debug_remove_breakpoint
.export __debug_removebreakpointbyid

.ifdef c64
__debug_gotoaddr:             JUMP FINAL_BANK_DBGUI, gotoaddr
__debug_gotolabel:            JUMP FINAL_BANK_DBGUI, gotolabel
__debug_load_file:            JUMP FINAL_BANK_DBGUI, loadfile
__debug_update_pc_view:       JUMP FINAL_BANK_DBGUI, update_pc_view
__debug_update_line_view:     JUMP FINAL_BANK_DBGUI, update_line_view
__debug_setbrkatline:         JUMP FINAL_BANK_DBGUI, setbrkatline
__debug_setbrkataddr:         JUMP FINAL_BANK_DBGUI, setbrkataddr
__debug_brksetaddr:           JUMP FINAL_BANK_DBGUI, brksetaddr
__debug_remove_breakpoint:    JUMP FINAL_BANK_DBGUI, remove_breakpoint
__debug_removebreakpointbyid: JUMP FINAL_BANK_DBGUI, removebreakpointbyid
edit_state_vec:               JUMP FINAL_BANK_DBGUI, edit_state
showstate_vec:                JUMP FINAL_BANK_DBGUI, showstate
safety_check_vec:             JUMP FINAL_BANK_DBGUI, safety_check
.else
__debug_gotoaddr             = gotoaddr
__debug_gotolabel            = gotolabel
__debug_load_file            = loadfile
__debug_update_pc_view       = update_pc_view
__debug_update_line_view     = update_line_view
__debug_setbrkatline         = setbrkatline
__debug_setbrkataddr         = setbrkataddr
__debug_brksetaddr           = brksetaddr
__debug_remove_breakpoint    = remove_breakpoint
__debug_removebreakpointbyid = removebreakpointbyid
edit_state_vec               = edit_state
showstate_vec                = showstate
safety_check_vec             = safety_check
.endif

.ifdef ultimem
.segment "DEBUGGER"
.endif

;*******************************************************************************
; REFRESH
; Redraws debugger state with the raster IRQ disabled
.export __debug_refresh
.proc __debug_refresh
	jsr scr::blank
	jsr showstate_vec
	jmp scr::unblank
.endproc

;*******************************************************************************
unblank = scr::unblank
blank   = scr::blank

;*******************************************************************************
; START
; Begins debugging at the given address
; Execution will continue until a BRK instruction occurs at which point the
; debugger will take over and allow for interactive debugging from the user.
; in:
;  - .XY: the address to begin debugging at
.export __debug_start
.proc __debug_start
	lda #CUR_SELECT
	sta cur::mode

	stxy sim::pc		; set the simulator's initial PC value

	; init state
	ldx #$00
	stx watch::num		; clear watches
	stx breakpoints_active	; flag that breakpoints are not installed
	stx __debug_interface	; set interface to GUI
	stx fmt::enable
	stx show_extended_state

	dex			; .X = $ff
	txs			; initialize stack to $1ff

	; clear any existing colors in the debugger UI area
	ldx #DEBUG_MESSAGE_LINE_EXT
@resetrow:
	txa
	pha
	jsr draw::resetline
	pla
	tax
	inx
	cpx #SCREEN_HEIGHT
	bcc @resetrow

	; highlight message row and bottom row (register values)
	ldx #DEBUG_MESSAGE_LINE
	jsr draw::hiline

	jsr reset_stopwatch

	jsr sim::init		; init VIA shadows/timer emulation state

	jsr run::init

	jsr init_breakpoints

	; initialize the user program stack
	lda #<PROGRAM_STACK_START
	sta sim::reg_sp

.ifdef hard8x8
	ldx #REGISTERS_LINE
	jsr draw::hiline
	ldx #REGISTERS_LINE+2
	jsr draw::hiline
.else
	ldx #REGISTERS_LINE+1
	jsr draw::hiline
.endif

	jmp return_to_debugger		; enter the debugger
.endproc

;*******************************************************************************
; INIT BREAKPOINTS
; Initializes breakpoints by looking up the address at their source position
; and mapping them to it.
.proc init_breakpoints
@cnt=zp::tmp10
	ldx __debug_numbreakpoints
	beq @done
	stx @cnt

@l0:	; get the file id and line of the breakpoint
	ldx @cnt
	lda __debug_breakpoint_fileids-1,x
	pha
	ldy __debug_breakpoint_lineshi-1,x
	lda __debug_breakpoint_lineslo-1,x
	tax
	pla
	jsr dbgi::line2addr	; get address of breakpoint
	bcc :+
	ldxy #$ffff		; can't resolve line; flag with invalid address

:	; store the address for the breakpoint
	txa
	ldx @cnt
	sta __debug_breakpointslo-1,x
	tya
	sta __debug_breakpointshi-1,x

	dec @cnt
	bne @l0

@done:	rts
.endproc

;*******************************************************************************
; INSTALL_BREAKPOINTS
; Install all breakpoints from "breakpoints" EXCEPT for those at the current
; PC. This is to prevent a loop of breakpoints being repeatedly set and
; immediately hit. For a breakpoint to be effective, it must be set at least
; one instruction from the current PC.
.proc install_breakpoints
@brkaddr=r0
@cnt=r2
	ldx __debug_numbreakpoints
	beq @done
	dex
	stx @cnt

	inc breakpoints_active

@installbrks:
	ldx @cnt
	lda breakpoint_flags,x
	and #BREAKPOINT_ENABLED
	beq @next

	lda breakpointslo,x
	sta @brkaddr
	lda breakpointshi,x
	sta @brkaddr+1
	cmp #$ff		; unresolved address (see init_breakpoints)?
	beq @next		; if so, don't install

	; get the opcode to save before we overwrite it with a BRK
	ldxy @brkaddr
	jsr vmem::load
	ldx @cnt
	sta breaksave,x		; save the instruction under the new BRK

	; write the BRK to its address
	ldxy @brkaddr
	lda #$00		; BRK
	jsr vmem::store

@next:	dec @cnt
	bpl @installbrks
@done:	rts
.endproc

;*******************************************************************************
; UNINSTALL_BREAKPOINTS
; Restores the source code by removing all breakpoints installed by the
; debugger
.proc uninstall_breakpoints
@addr=r0
@cnt=r2
	lda #$00
	sta breakpoints_active

	ldx __debug_numbreakpoints
	beq @done
	stx @cnt

@uninstall:
	ldx @cnt
	lda breakpoint_flags-1,x
	and #BREAKPOINT_ENABLED	; if breakpoint is disabled, skip
	beq @next

	lda breakpointslo-1,x
	sta @addr
	lda breakpointshi-1,x
	sta @addr+1
	cmp #$ff		; unresolved address (never installed)?
	beq @next		; if so, skip it

	; restore the opcode we replaced with a BRK
	lda breaksave-1,x
	ldxy @addr
	jsr vmem::store
@next:	dec @cnt
	bne @uninstall
@done:	rts
.endproc

;*******************************************************************************
; DEBUG REENTER
; Reenters the debugger.
; This is the entrypoint that the platform specific runtime returns to when
; execution is halted by a BRK or other interruption outside of the single-step
; or trace flows.
; It saves the user program's state and other sensitive memory areas that are
; needed by the debugger for display etc, then it restores the debugger's state
; and finally transfers control to the debugger
.export __debug_reenter
.proc __debug_reenter
	SAVE_IO

	; save the registers pushed by the KERNAL interrupt handler ($FF72)
	pla
	sta sim::reg_y
	pla
	sta sim::reg_x
	pla
	sta sim::reg_a

	pla
	sta sim::reg_p
	and #$10		; mask BRK flag
	sta __debug_is_brk

	pla
	sta sim::pc
	pla
	sta sim::pc+1

	; disable anything that could steal control
	TRACE_OFF

	; undo any I/O reconfiguration done by the user program; the keyboard
	; and serial bus need the KERNAL's setup (SAVE_IO has already captured
	; the user's values)
	RESTORE_IO

	tsx
	stx sim::reg_sp

	; clear decimal in case user set it
	cld

	lda __debug_is_brk		; was interrupt triggered a BRK?
	beq @restore_debugger		; if not, skip PC decrement

@notnmi:
	; BRK pushes PC + 2, subtract 2 from PC
	sec
	lda sim::pc
	sbc #$02
	sta sim::pc
	bcs @restore_debugger
	dec sim::pc+1

@restore_debugger:
	sei

	; reinit the debugger's SP
	ldx #$ff
	txs

	; save the user's zeropage and restore the debugger's
	ldxy #@save_done	; need to pass return address
	jmp __debug_save_user_zp

@save_done:
	ldxy #@restore_debug_done
	jmp __debug_restore_debug_low

@restore_debug_done:
	jsr __debug_restore_debug_zp

	; save program state and swap the debugger state in
	jsr __debug_swap_out
        jsr unblank		; reinstall the main IRQ

	lda breakpoints_active
	beq return_to_debugger
	jsr uninstall_breakpoints

	; fall through to return_to_debugger
.endproc

;*******************************************************************************
; RETURN TO DEBUGGER
; Entrypoint to the debugger
.export return_to_debugger
.proc return_to_debugger
	ldx #$00
	stx zp::banksp

	lda #MODE_COMMAND
	sta zp::editor_mode

; we're done updating state, check which interface we should transfer
; execution to
@enter_iface:
	lda #$00
	sta lineset		; flag that line # is (yet) unknown
	lda __debug_interface
	beq @iface_gui		; if interface is GUI, continue

@debugloop_tui:
	; make sure the monitor window is open and update the source view
	; above it
	lda mon::windowed
	bne :+
	ldxy #mon::window
	jsr gui::select
:	CALL FINAL_BANK_MONITOR, mon::update_pc_view

	; hand the editor's cursor (synced to the PC by update_pc_view) to
	; the window manager; the live cursor may still be a window row
	lda gui::cursave_x
	sta zp::curx
	lda gui::cursave_y
	sta zp::cury

	jsr showstate_vec	; show regs/BRK message below the window
	jsr gui::enter		; give focus to the active window

	; focus returned to the editor; if the monitor didn't already switch
	; the interface (quit command), return to the GUI interface
	lda #$00
	sta __debug_interface
	jmp @enter_iface

@iface_gui:
	; restore the debug view's layout (windows stay open; the window
	; manager keeps the editor sized above them)
	jsr set_layout
	ldx gui::active_type
	bne :+
	sta zp::editor_height	; no windows open

:	jsr gui::refresh	; redraw any open windows

@showbrk:
	; set color for the message row
	ldx edit::status_row
	jsr draw::hiline

	; get the address before the BRK and go to it
	jsr cur::off
	ldxy sim::pc
	jsr __debug_gotoaddr
	bcs @print		; if we failed to get line #, continue
	jsr edit::sethighlight
	inc lineset

@print:	jsr showstate_vec	; show regs/BRK message
	jsr cur::on

; main (graphical) debug loop
@debugloop:
	cli
	lda __debug_interface
	bne @debugloop_tui

@debugloop_gui:
	jsr text::update
	jsr key::waitui

	pha
	jsr cur::off
	pla

	ldx zp::editor_mode
	cpx #MODE_INSERT
	beq @nocmd		; in INSERT mode, propagate all keys to editor

 ; check if the key has a debugger command associated with it
	ldx #num_commands-1
@getcmd:
	cmp commands,x
	beq @runcmd
	dex
	bpl @getcmd

; check if the key should be ignored (not sent to be handled by the editor)
	ldx #num_disabled_commands-1
@chkdisabled:
	cmp disabled_commands,x
	beq @debugloop		; if key is marked as disabled, ignore it
	dex
	bpl @chkdisabled

; propagate the key to the editor
@nocmd:	jsr edit::handlekey
	jmp @debugloop

@runcmd:
	lda #$4c		; JMP
	sta zp::jmpaddr
	lda command_vectorslo,x	; vector LSB
	sta zp::jmpvec
	lda command_vectorshi,x	; vector MSB
	sta zp::jmpvec+1

	jsr zp::jmpaddr		; call the command
	jmp @enter_iface
.endproc

;*******************************************************************************
; GOTO PC
; Navigates the editor to the line that corresponds to the address where the
; debugger is currently at in the user program.
.proc goto_pc
	ldxy sim::pc
	jmp __debug_gotoaddr
.endproc

;*******************************************************************************
; GO BASIC
; Resumes debugging or enters BASIC with an editor return NMI
.export __debug_go_basic
.proc __debug_go_basic
	lda edit::debugging
	bne __debug_go

	; select editor interface for the return from BASIC handler
	sta __debug_interface
	jmp run::go_basic
.endproc

;*******************************************************************************
; GO
; Runs the user program until the next breakpoint or an NMI occurs
.export __debug_go
.proc __debug_go
	; run one step to get over breakpoint (if we're on one)
	jsr step
	bcs @done	; failed to execute next instruction -> rts

	jsr install_breakpoints

	lda #$00
	sta __debug_sw_valid
	jmp run::go
@done:	rts
.endproc

;*******************************************************************************
; JUMP
; Runs the user program at the line the cursor is currently on
.proc jump
	jsr edit::currentfile	; get current line # (.XY) and file ID (.A)
	bcs @done		; no file ID: nothing is mapped to this buffer
	jsr dbgi::line2addr
	bcs @done		; couldn't resolve address -> RTS
	stxy sim::pc
	jsr __debug_gotoaddr
	jmp edit::sethighlight
@done:	rts
.endproc

;*******************************************************************************
; STEP OUT LIMITED
; Steps out if the stack is not already at its minimum value
.export __debug_stepout_limited
.proc __debug_stepout_limited
	; don't step out if stack is already at its base
	lda sim::reg_sp
	cmp #<PROGRAM_STACK_START
	bcc __debug_step_out
	rts
.endproc

;*******************************************************************************
; STEP OUT
; Runs the user program until the next RTS is executed
; OUT:
;   - .C: set if we should stop tracing (e.g. if a watch was activated)
.export __debug_step_out
.proc __debug_step_out
	jsr blank

	lda #$00
	sta step_out_depth
	jsr bsp::install_tracer

	jsr print_tracing
@trace: lda stop_tracing
	bne @done
	jsr step		; run one STEP
	bcs @done		; stop tracing if STEP OUT says we should

	TRACE_ON		; enable tracing to catch user interrupt

	lda sim::op		; get opcode we just ran
	cmp #$20		; did we run a JSR?
	bne :+
	inc step_out_depth	; if we called another subroutine, inc depth
:	cmp #$60		; did we RTS?
	beq @dec_depth
	cmp #$40		; or RTI?
	bne @trace		; if not loop
	lda sim::rti_irq	; RTI from a simulated IRQ/NMI?
	bne @trace		; if so, it doesn't end a subroutine

@dec_depth:
	dec step_out_depth
	bpl @trace		; continue trace until depth is negative
	clc			; ok

@done:	jsr bsp::uninstall_tracer	; give the NMI back to whoever had it
	jsr clear_tracing
	jmp reenable_irq
.endproc

;*******************************************************************************
; TRACE
; Puts the debugger into TRACE mode and traces until interrupted (breakpoint
; or user interrupt)
.export __debug_trace
.proc __debug_trace
	; run one step (get over breakpoint if there is one)
	jsr step
	bcc :+
	rts

:	jsr blank
	jsr bsp::install_tracer
	jsr install_breakpoints
.ifdef ultimem
	; swap user's memory in so that it is visible during the trace
	jsr bsp::save_debug_state	; save the debugger's visible state
	jsr bsp::restore_prog_visual	; make the user program's state visible
.endif

@trace: ; step until a watch/breakpoint triggers or the user interrupts the
	; trace
	TRACE_ON		; enable tracing to catch user interrupt
	jsr sim::trace
	php
	jsr trace_done		; swap the user's memory back out
	plp
	bcc @done		; user interrupt -> continue
	jsr safety_check_vec	; check if JAM, BRK, etc. occurred

@done: ; refresh watch values so any that changed are marked dirty ('!')
	jsr bsp::uninstall_tracer	; give the NMI back to whoever had it
	jsr watch::update

	jmp uninstall_breakpoints
.endproc

;*******************************************************************************
; QUIT
; Prompts the user for confirmation to quit then exits the debugger upon
; receiving it
.proc quit
	ldxy #strings::debug_stop_debugging
	lda edit::status_row
	jsr text::print

	jsr key::flush		; don't let a typed-ahead key answer this
:	jsr key::waitch

	; 'N' or QUIT: return back to debugger, 'Y': exit debugger
	; accept either case for 'y'/'n'
	and #$df
	cmp #$4e		; N
	beq @abort
	cmp #K_QUIT
	beq @abort		; don't quit
	cmp #$59		; Y
	bne :-

@quit:	lda #$00		; clear BRK flag
	sta edit::highlight_en	; disable highlighting
	pha			; push 0 status
	plp			; clear flags (.P)

	jsr scr::clrcolor

	jmp edit::run		; re-enter the editor
@abort:	rts
.endproc

;*******************************************************************************
; SET LAYOUT
; Configure the layout of the status row and base row for GUI windows based
; on if the extended register state view is enabled or disabled.
; OUT:
;  - .A: editor's height if no windows are open
.proc set_layout
	ldx #DEBUG_MESSAGE_LINE
	lda show_extended_state
	beq :+
	ldx #DEBUG_MESSAGE_LINE_EXT
:	stx edit::status_row
	dex
	stx gui::baserow	; set GUI base row to (status_row - 1)
	txa			; .A = editor's height if no windows open
	rts
.endproc

;*******************************************************************************
; TOGGLE EXTENDED INFO
; Toggles the display of additional information (e.g. current raster line)
.proc toggle_extended_info
	lda show_extended_state
	eor #$01
	sta show_extended_state
.ifdef hard8x8
	; the machine-state view reuses the register rows, no resize needed
	rts
.else
	beq @disable

	ldx #DEBUG_MESSAGE_LINE
	skw
@disable:
	ldx #DEBUG_MESSAGE_LINE_EXT

	; clear highlight the message row left behind
	jsr draw::resetline

	jsr set_layout
	ldx gui::active_type
	beq @nogui
	jmp gui::refresh	; GUI is open, let GUI manager handle refresh
@nogui:	jmp edit::resize	; .A = the editor's new height
.endif
.endproc

;*******************************************************************************
; EDIT SOURCE
; Closes all windows and reenables (almost) fullscreen editing
.proc edit_source
	jmp gui::dismissall
.endproc

;*******************************************************************************
; EDIT MEM
; Transfers control to the memory viewer/editor until the user exits it
.proc edit_mem
	jsr showstate_vec	; restore the state
	jmp view::edit
.endproc

;*******************************************************************************
; EDIT BREAKPOINTS
; Transfers control to the breakpoint viewer/editor until the user exits it
.proc edit_breakpoints
	jsr showstate_vec	; restore the state
	jmp brkpt::edit
.endproc

;*******************************************************************************
; EDIT WATCHES
; Transfers control to the watch viewer/editor until the user exits it
.export __debug_edit_watches
.proc __debug_edit_watches
	jsr showstate_vec	; restore the state
	jmp watch::edit
.endproc

;*******************************************************************************
; SWAP USER MEM
; Command that swaps in the user program memory, waits for a keypress, and
; returns with the debugger's memory swapped back in
.export __debug_swap_user_mem
.proc __debug_swap_user_mem
	jsr blank

.if .defined(vic20)
	; configure screen to 0x0 chars to hide artifacts during screen swap
	lda #$00
	sta $9002
	sta $9003
.endif

	; bring in the visible state from the user program
	jsr bsp::save_debug_visual
	jsr bsp::restore_prog_visual

	; wait for a key to swap the state back
.if .defined(vic20)
:	jsr $eb1e
	lda $c6
	beq :-
	lda #$00
	sta $c6		; clear keyboard buffer
.elseif .defined(c64)
	IO_BEGIN
	jsr @release
:	jsr $ea87
	lda $c6
	beq :-

	jsr @release
	IO_DONE
.endif

	; restore debugger state
	jsr bsp::restore_debug_visual
	jmp unblank

;-------------------------------------------------------------------------------
.ifdef c64
@release:
	jsr $ea87
	lda #$00
	sta $c6
	lda $cb		; SCNKEY reports $40 when no key is down
	cmp #$40
	bne @release	; wait for no key to be present
	rts
.endif
.endproc

;*******************************************************************************
; PRINT TRACING
; Prints the "tracing" info
.proc print_tracing
	ldxy #strings::tracing
	lda __debug_interface
	beq @gui
	JUMP FINAL_BANK_MONITOR, mon::puts_main

@gui:	ldxy #strings::tracing_stop
	stxy alert::prompt
	ldxy #strings::tracing_msg
	jmp alert::open
.endproc

;*******************************************************************************
; CLEAR TRACING
; Closes the "tracing" alert (GUI only)
.proc clear_tracing
	lda __debug_interface
	bne @done
	php
	jsr alert::close
	plp
@done:	rts
.endproc

;*******************************************************************************
; STEP OVER
; Runs the next instruction from the .PC and returns to the debug prompt.
; Unlike STEP, if the next instruction is a JSR, execution will continue
; at the line after the subroutine (after the subroutine has run)
.export __debug_step_over
.proc __debug_step_over
	jsr step		; run one STEP
	bcs @done
	lda sim::op		; get opcode we just ran
	cmp #$20		; did we run a JSR?
	bne @done		; not a JSR -> done
	jmp __debug_step_out	; entered a subroutine: STEP OUT (via trace)
@done:	rts
.endproc

;*******************************************************************************
; REENABLE IRQ
; Reenables the IRQ
; Flags are preserved (except .I, which is cleared)
.proc reenable_irq
	php
	jsr sim::flush_vias	; sync VIA shadows to vmem so views see them
	jsr unblank
	plp
	cli
	rts
.endproc

;*******************************************************************************
; STEP
; Runs the next instruction from the .PC and returns to the debug prompt.
; This works by inserting a BRK instruction after
; the current instruction and RUNning.
; OUT:
;   - .C: set if we should stop tracing (e.g. if a watch was activated)
.export __debug_step
__debug_step:
.proc step
@cnt=r0
;-------------------------------------------------------------------------------
; update watch values and mark them as no longer dirty
	ldx watch::num
	beq @step

	stx @cnt
@l0:	lda watch::flags-1,x
	and #WATCH_DIRTY
	beq :+

	; watch was dirty, store its value as the previous one
	stx @cnt
	lda watch::los-1,x
	ldy watch::his-1,x
	tax
	jsr vmem::load
	ldx @cnt
	sta watch::prevs-1,x

:	lda #$ff^WATCH_DIRTY
	and watch::flags-1,x
	sta watch::flags-1,x
	dex
	bne @l0

;-------------------------------------------------------------------------------
; perform the step
@step:
	jsr sim::step		; execute the STEP
.ifdef c64
	php
	jsr sim::flush_vias
	plp
.endif
	bcc @done		; if ok, continue

	jsr clear_tracing
	jmp safety_check_vec	; display the error and flag traces to stop

@done:	RETURN_OK		; return to the debugger
.endproc

;*******************************************************************************
; SWAPIN
; This routine is called _before_ returning from the BRK interrupt and executing
; the user program.
.export __debug_swap_in
.proc __debug_swap_in
	; swap entire user RAM in (needed if we don't know what memory will
	; be changed before next BRK)
	jsr bsp::save_debug_state
	jmp bsp::restore_prog_state
.endproc

;*******************************************************************************
; TRACE DONE
; If a TRACE is active (the user's visible state was swapped in via
; __debug_trace), saves the program's (possibly updated) visible state and
; restores the debugger's.
.ifdef ultimem
.proc trace_done
	pha
	lda sim::tracing
	beq @done		; no trace active; nothing to swap out

	txa
	pha
	tya
	pha

	jsr bsp::save_prog_visual	; save the program's (updated) screen
	jsr bsp::restore_debug_state	; restore the debugger's screen
	jsr unblank			; restore the debugger's IRQ
	lda #$00
	sta sim::tracing

	pla
	tay
	pla
	tax
@done:	pla
	rts
.endproc
.else
.proc trace_done
	rts
.endproc
.endif

;*******************************************************************************
; SWAPOUT
; Swaps *out* the user memory that needs to be saved in order to restore the
; debug state.
.export __debug_swap_out
.proc __debug_swap_out
	; save the program state before we restore the debugger's
	; NOTE: c64 already saves program state (necessarily)
.ifndef c64
	jsr bsp::save_prog_state
	jmp bsp::restore_debug_state		; restore debugger state
.else
	jsr bsp::save_prog_visual
	jmp bsp::restore_debug_visual
.endif
.endproc

;*******************************************************************************
; RESET STOPWATCH
; Resets the stopwatch
.proc reset_stopwatch
	ldx #$03		; 3 bytes (24-bit stopwatch)
	stx __debug_sw_valid	; stopwatch is valid
	lda #$00
:	sta sim::stopwatch-1,x
	dex
	bne :-

	; C64's hardware clock is independent of stopwatch resets
.ifndef c64
	sta sim::raster
	sta sim::raster+1
.endif
	rts
.endproc

;*******************************************************************************
; ACTIVATE MONITOR WIN
; Activates the monitor as a window at its last height, leaving the source
; view visible above it
.proc activate_monitor_win
	jsr bsp::save_debug_state
	ldxy #mon::window
	jmp gui::open
.endproc

;*******************************************************************************
; SAVE USER ZP
; Saves the state of the user's zeropage
; IN:
;  - .XY: the resturn address (the stack s clobbered by this procedure)
.export __debug_save_user_zp
.proc __debug_save_user_zp
@ret=mem::sparevec
	stxy @ret

.ifdef ultimem
@BLK5_OFFSET=$a000-$2000
	; bank in the area containing prog00
	lda #SIMRAM_00_BANK
	sta $9ffe
	lda #$d5
	sta $9ff2

	; save BRK/NMI vectors
	ldx #DBGVECS_SIZE-1
:	lda prog00+DBGVECS+@BLK5_OFFSET,x
	sta progvecs,x
	dex
	bpl :-

	ldx #$00
:	lda $00,x
	sta prog00+@BLK5_OFFSET,x
	lda $100,x
	sta prog00+$100+@BLK5_OFFSET,x
	lda $200,x
	sta prog00+$200+@BLK5_OFFSET,x
	lda $300,x
	sta prog00+$300+@BLK5_OFFSET,x
	dex
	bne :-

	; restore BRK/NMI vector in virtual memory
	ldx #DBGVECS_SIZE-1
:	lda progvecs,x
	sta prog00+DBGVECS+@BLK5_OFFSET,x
	dex
	bpl :-
	jmp reset_blk5_and_ret

.else
	; save BRK/NMI vectors
	ldx #DBGVECS_SIZE-1
:	lda prog00+DBGVECS,x
	sta progvecs,x
	dex
	bpl :-

	ldx #$00
@copy:
.ifdef c64
	; The BRK/NMI handler already captured the user's processor ports.
	cpx #$02
	bcc @hi
.endif
	lda $00,x
	sta prog00,x
@hi:	lda $100,x
	sta prog00+$100,x
	lda $200,x
	sta prog00+$200,x
	lda $300,x
	sta prog00+$300,x
	dex
	bne @copy

	; restore BRK/NMI vector in virtual memory
	ldx #DBGVECS_SIZE-1
:	lda progvecs,x
	sta prog00+DBGVECS,x
	dex
	bpl :-
	jmp (@ret)
.endif
.endproc

.ifdef ultimem
;*******************************************************************************
; RESET BLK5 AND RET (ULTIMEM ONLY)
; Resets the BLK5 configuration to its default
.proc reset_blk5_and_ret
@ret=mem::sparevec
	; reset BLK5 RAM area
	lda #$04
	sta $9ffe
	lda #$55
	sta $9ff2
	jmp (@ret)
.endproc
.endif

;*******************************************************************************
; RESTORE USER ZP
; Restores the state of the user's zeropage
; IN:
;  - .XY: the resturn address (the stack s clobbered by this procedure)
.export __debug_restore_user_zp
.proc __debug_restore_user_zp
@ret=mem::sparevec
	stxy @ret

	lda #$01
	sta __debug_user_program_active

.ifdef ultimem
@BLK5_OFFSET=$a000-$2000
	; bank in the area containing prog00
	lda #SIMRAM_00_BANK
	sta $9ffe
	lda #$d5
	sta $9ff2

	ldx #$00
:	lda prog00+@BLK5_OFFSET,x
	sta $00,x
	lda prog00+$100+@BLK5_OFFSET,x
	sta $100,x
	lda prog00+$200+@BLK5_OFFSET,x
	sta $200,x
	lda prog00+$300+@BLK5_OFFSET,x
	sta $300,x
	dex
	bne :-

	; reset BLK5 RAM area
	beq reset_blk5_and_ret

.else
	ldx #$00
@l0:	lda prog00,x
.ifdef c64
	; don't write $00/$01: storing the user's $01 switches the memory
	; map mid-loop and the remaining reads hit I/O instead of prog00.
	; The trampoline applies the user's $00/$01 (c64/runtime.asm)
	cpx #$02
	bcc @hi
.endif
	sta $00,x
@hi:	lda prog00+$100,x
	sta $100,x
	lda prog00+$200,x
	sta $200,x
	lda prog00+$300,x
	sta $300,x
	dex
	bne @l0
	jmp (@ret)
.endif
.endproc

;*******************************************************************************
; RESTORE DEBUG ZP
; Restores the $00-$100 values forthe debugger
.export __debug_restore_debug_zp
.proc __debug_restore_debug_zp
.ifdef ultimem
	; bank in the area containing dbg00
	lda #SIMDBG_BANK
	sta $9ffe
	lda #$d5
	sta $9ff2
.endif
	ldx #$00
:	lda dbg00,x
	sta $00,x
	dex
	bne :-

	lda #$00
	sta __debug_user_program_active

.ifdef ultimem
	; reset BLK5 RAM area
	lda #$04
	sta $9ffe
	lda #$55
	sta $9ff2
.endif
	rts
.endproc

;*******************************************************************************
; RESTORE DEBUG LOW
; Restores the state of the debugger's "low" memory
; IN:
;   - .XY: the return address (stack can't be used)
.export __debug_restore_debug_low
.proc __debug_restore_debug_low
@ret=mem::sparevec
.ifdef ultimem
	; bank in the area containing prog00
	lda #SIMDBG_BANK
	sta $9ffe
	lda #$d5
	sta $9ff2
.endif
	stxy @ret

	ldx #$00
:	lda dbg00+$100,x
	sta $100,x
	lda dbg00+$200,x
	sta $200,x
	dex
	bne :-

	; copy around the NMI vector
	ldx #$100-$1a
:	lda dbg00+$31a-1,x
	sta $31a-1,x
	dex
	bne :-

	ldx #$18-1
:	lda dbg00+$300,x
	sta $300,x
	dex
	bpl :-
.ifdef ultimem
	jmp reset_blk5_and_ret
.else
	jmp (@ret)
.endif

.endproc

;*******************************************************************************
; SAVE DEBUG ZP
; Saves the state of the debugger's zeropage
; IN:
;   - .XY: the return address (stack can't be used)
.export __debug_save_debug_zp
.proc __debug_save_debug_zp
@zp=dbg00
@ret=mem::sparevec
.ifdef ultimem
	; bank in the area containing prog00
	lda #SIMDBG_BANK
	sta $9ffe
	lda #$d5
	sta $9ff2
.endif

	stxy @ret
	ldx #$00
@l0:	lda $00,x
	sta @zp,x
	lda $100,x
	sta @zp+$100,x
	lda $200,x
	sta @zp+$200,x
	lda $300,x
	sta @zp+$300,x
	dex
	bne @l0

.ifdef ultimem
	jmp reset_blk5_and_ret
.else
	jmp (@ret)
.endif
.endproc

;*******************************************************************************
; BANKED DEBUG UI
; Cold UI/logic; on the c64 cart build this runs from its own ROM bank 12
.segment "DBGUI"

;*******************************************************************************
; LOAD_FILE
; Loads the file (in the editor) for the given filename
; IN:
;  - .A: the file (as returned from dbgi::addr2line)
; OUT:
;  - .C: set if the file couldn't be opened
.proc loadfile
	CALL FINAL_BANK_DEBUG, dbgi::scratch_buffer
	bcs @named
	txa
	JUMPMAIN edit::gotobuffer

	; open the source file for a named buffer
@named:
	CALLMAIN dbgi::get_filename
	bcc :+
	rts
:	JUMPMAIN edit::load
.endproc

;*******************************************************************************
; GOTOADDR
; Navigates the editor to the file/line associated with the give address
; IN:
;  - .XY: the address to "goto"
; OUT:
;  - .C:  set on failure (no line/file could be matched with given address)
;  - .XY: the line that was navigated to
.proc gotoaddr
	CALLMAIN dbgi::addr2line	; get the line #
	bcc goto_file_line	; target found
	rts			; error
.endproc

;*******************************************************************************
; GOTO LABEL
; Navigates to the symbol's definition, including constants with no code address.
; IN:
;  - .XY: the symbol ID
; OUT:
;  - .C: set if the definition has no source location or the file can't be opened
;  - .XY: the line that was navigated to
.proc gotolabel
	CALLMAIN lbl::get_line
	; Source lines are one-based; zero means no definition location.
	cpx #$00
	bne goto_file_line
	cpy #$00
	bne goto_file_line
	sec
	rts
.endproc

;*******************************************************************************
; GOTO FILE LINE
; Navigates the editor to the given line of the given file.  Enter at STORED
; when dbgi::file and LINE have already been set
; IN:
;  - .A:  the file ID
;  - .XY: the line number
; OUT:
;  - .C:  set on failure (the file couldn't be loaded)
;  - .XY: the line that was navigated to
.proc goto_file_line
line=debugtmp+2
	sta dbgi::file
	stxy line

stored:	lda dbgi::file
	jsr loadfile		; load file (if not already)
	bcs @done		; error

	ldxy line
	CALLMAIN edit::gotoline
	ldxy line
	clc			; ok
@done:	rts
.endproc

;*******************************************************************************
; UPDATE PC VIEW
; If the monitor window is open, updates the source view above it to show
; (and highlight) the line that maps to the current PC.
; Called when stepping/resuming from the monitor so that the source view
; follows the code being debugged, as it does in the GUI interface.
.proc update_pc_view
	jsr source_hidden
	beq @done		; no source view to update

	ldxy sim::pc
	CALLMAIN dbgi::addr2line	; get the PC's file and line
	bcc update_line_view	; show the line (the next proc)
@done:	rts
.endproc

;*******************************************************************************
; UPDATE LINE VIEW
; If the monitor window is open, updates the source view above it to show
; (and highlight) the given line
; IN:
;  - .A:  the file ID of the line
;  - .XY: the line number
.proc update_line_view
	sta dbgi::file
	stxy goto_file_line::line
	jsr source_hidden
	beq @done		; no source view to update

	; highlight the selected line
	jsr cur::off
	jsr goto_file_line::stored
	bcs @done		; the file couldn't be loaded
	CALLMAIN edit::sethighlight
	inc lineset
@done:	rts
.endproc

;*******************************************************************************
; SOURCE HIDDEN
; Checks if there is no source view above the monitor window
; OUT:
;  - .Z: set if the monitor window isn't open or covers the source view
.proc source_hidden
	lda mon::windowed
	beq @done		; monitor window not open

	lda zp::editor_height
	eor #$ff		; if $ff, window is covering the source view
@done:	rts
.endproc

;*******************************************************************************
; SETBRKATLINE
; Sets a breakpoint at the given line.  If there's already a breakpoint there
; or there are not enough remaining breakpoints free, does nothing.
; IN:
;  - .XY: the line number to set the breakpoint at
;  - .A:  the file ID to set the breakpoint in
; OUT:
;  - .C: set if there are too many breakpoints to add a new one
;  - .A: the ID of the breakpoint that was added
.proc setbrkatline
@line=r0
	pha				; save file ID
	stxy @line

	; does the breakpoint already exist?
	jsr brkpt::getbyline		; get breakpoint # in .X
	bcs :+				; if no existing breakpoint, continue
	pla				; clean up saved file ID
	clc				; there's already a breakpoint here
	rts

:	; store the line #
	ldx __debug_numbreakpoints
	pla				; restore file ID
	cpx #MAX_BREAKPOINTS
	bcs @done			; too many breakpoints

	sta __debug_breakpoint_fileids,x
	lda @line
	sta __debug_breakpoint_lineslo,x
	lda @line+1
	sta __debug_breakpoint_lineshi,x
	lda #BREAKPOINT_ENABLED
	sta breakpoint_flags,x

	lda __debug_numbreakpoints
	inc __debug_numbreakpoints
	clc
@done:	rts
.endproc

;*******************************************************************************
; SETBRKATADDR
; Sets a breakpoint at the given address.
; This can be used while debugging to set breakpoints at addresses directly,
; even if they don't correspond to a line or file
; IN:
;  - .XY: the address to set the breakpoint at
; OUT:
;  - .C: set if there are too many breakpoints to add a new one
.proc setbrkataddr
	lda __debug_numbreakpoints
	cmp #MAX_BREAKPOINTS
	bcs @done			; too many breakpoints

	txa
	ldx __debug_numbreakpoints
	sta breakpointslo,x
	tya
	sta breakpointshi,x

	lda #BREAKPOINT_ENABLED
	sta breakpoint_flags,x

	; set file ID to $ff
	lda #$ff
	sta __debug_breakpoint_fileids,x

	inc __debug_numbreakpoints
	clc
@done:	rts
.endproc

;*******************************************************************************
; BRKSETADDR
; Replaces the address for the given (existing) breakpoint.
; If no matching breakpoint is found, does nothing
; IN:
;   - .XY: the line # of the breakpoint to set the address for
;   - .A:  the file ID for the breakpoint to set
;   - @addr: the address to store for the breakpoint
; OUT:
;   - .C: set if there is no breakpoint at the given line/file
.proc brksetaddr
@addr=r0
	jsr brkpt::getbyline	; get breakpoint # in .X
	bcs @done		; no match

@found:	; store address
	lda @addr
	sta breakpointslo,x
	lda @addr+1
	sta breakpointshi,x
@done:	rts
.endproc

;*******************************************************************************
; REMOVEBREAKPOINT
; Removes a breakpoint at the address in .XY
; IN:
;  - .XY: the address of the breakpoint to remove
; OUT:
;  - .C: set if breakpoint doesn't exist
.proc remove_breakpoint
	jsr get_breakpoint
	bcs :+			; no breakpoint to remove -> rts

	tax
	; fall through to removebreakpointbyid
.endproc

;*******************************************************************************
; REMOVEBREAKPOINTBYID
; Removes the ID with the given handle.
; IN:
;  - .X: the breakpoint to remove
; OUT:
;  - .C: set if no breakpoint was removed
.proc removebreakpointbyid
@addr=debugtmp
@data=debugtmp+2
@id=debugtmp+4
	cpx __debug_numbreakpoints
	bcs :+				; no breakpoint of given ID

	stx @id
	ldxy #breakpoint_data
	stxy @data

	ldx #NUM_BREAKPOINT_TABLES

	; shift breakpoints down
@l0:	ldy @id
	iny
@l1:	lda (@data),y
	dey
	sta (@data),y
	iny
	iny
	cpy __debug_numbreakpoints
	bcc @l1

	lda @data
	; sec
	adc #MAX_BREAKPOINTS-1
	sta @data
	bcc @next
	inc @data+1

@next:	dex
	bne @l0
	dec __debug_numbreakpoints
@done:	clc
:	rts
.endproc

;*******************************************************************************
; GET BREAKPOINT
; Returns the ID (index) of the breakpoint corresponding to the given address
; IN:
;  - .XY: the address of the breakpoint to get the ID of
; OUT:
;  - .C: set if no breakpoint is found
;  - .A: the id of the breakpoint
.proc get_breakpoint
@addr=r0
	stxy @addr
	ldx __debug_numbreakpoints
	beq @notfound
	dex			; last valid index is numbreakpoints-1
@l0:	lda @addr
	cmp breakpointslo,x
	bne @next
	lda @addr+1
	cmp breakpointshi,x
	beq @found
@next:	dex
	bpl @l0

@notfound:
	ldxy @addr
	sec
	rts		; not found

@found: txa
	RETURN_OK
.endproc

;*******************************************************************************
; SAFETY CHECK
; Checks if the CPU will be jammed after executing the next instruction or if
; a critical memory location will be clobbered.
.proc safety_check
	lda sim::at_brk
	beq :+
	; if at breakpoint, just exit as normal
	sec
	rts

:	; is the next instruction a JAM?
	lda sim::jammed
	bne jam_detected

	; does the next instruction write to memory?
	lda sim::vital_addr_clobbered
	beq @chkillegal

	; an important memory location will be clobbered, print error
	lda sim::effective_addr
	pha
	lda sim::effective_addr+1
	pha
	ldx #<strings::vital_addr_clobber
	ldy #>strings::vital_addr_clobber
	bne print_msg

@chkillegal:
	lda sim::illegal	; did we hit an undocumented opcode?
	bne illegal_detected

@watch:	jmp watch_triggered	; if nothing else, watch must have triggered
.endproc

;*******************************************************************************
; JAM DETECTED
; This procedure is called when STEP (via step, trace, etc.) encounters a JAM
; instruction
.proc jam_detected
	ldx #<strings::jam_detected
	ldy #>strings::jam_detected
	bne print_msg			; branch always
.endproc

;*******************************************************************************
; ILLEGAL DETECTED
; Prints a message that an illegal opcode was detected and waits for
; user input
.proc illegal_detected
	; illegal instruction detected, give a warning
	ldx #<strings::illegal_detected
	ldy #>strings::illegal_detected
	bne print_msg			 ; branch always
.endproc

;*******************************************************************************
; WATCH TRIGGERED
; This procedure is called when STEP (via step, trace, etc.) reads/writes to a
; memory location that is being watched
.proc watch_triggered
@dst=r0			; destination argument for asm::disassemble
.ifdef ultimem
	jsr trace_done		; if user memory is swapped in, swap it out
.endif
	; disassemble the instruction that did the access (into $0100)
	lda #$00
	sta @dst
	lda #$01
	sta @dst+1
	ldxy sim::prev_pc
	lda #$00			; disassemble to string
	CALLMAIN asm::disassemble
	ldxy #$0100
	bcc :+
	ldxy #strings::question_marks	; couldn't disassemble

:	tya
	pha				; instruction string (hi)
	txa
	pha				; instruction string (lo)

	; push "load" or "store" based on the type of access
	ldxy #@load
	lda sim::affected
	and #OP_STORE
	beq :+
	ldxy #@store
:	tya
	pha
	txa
	pha

	; push the value that was loaded/stored
	lda sim::effective_val
	pha

	; push the address that was accessed
	lda sim::effective_addr
	pha
	lda sim::effective_addr+1
	pha

	; "watch @ $<address>=<value> <load/store> <instruction>"
	ldxy #strings::watch_triggered

	; fall through to print_msg

; these strings are only dereferenced by text::render (from the MAIN bank),
; so they must live in memory the MAIN bank can see
.PUSHSEG
.RODATA
.ifdef hard8x8
@load:	.byte "r",0
@store:	.byte "w",0
.else
@load:	.byte "load",0
@store:	.byte "store",0
.endif
.POPSEG
.endproc

;*******************************************************************************
; PRINT MSG
; Prints a message for the TUI or GUI (whichever is active)
; IN:
;   - .XY: the message to print
; OUT:
;   - .C: set (flags routines that autorun to stop so user can see message)
.proc print_msg
@msg = debugtmp+4
	stxy @msg		; save format string
.ifdef ultimem
	jsr trace_done		; if user memory is swapped in, swap it out
.endif
	lda __debug_interface
	bne @render		; TUI: nothing redraws before the message is used

	jsr unblank		; blanked screen means no keyboard IRQ

	; map the illegal/JAM etc. to its line (if we can- unlikely)
	jsr cur::off
	ldxy sim::pc
	jsr gotoaddr
	bcs :+
	CALLMAIN edit::sethighlight
	inc lineset
:
	jsr scr::clrcolor

@render:
	ldxy @msg		; restore format string
	RENDER_STR
	lda __debug_interface
	beq @gui

@tui:	CALL FINAL_BANK_MONITOR, mon::puts
	sec
	rts

@gui:	; record the message in the monitor as well so it is visible there too
	CALL FINAL_BANK_MONITOR, mon::log

	ldxy #mem::linebuffer2	; the rendered message (text::render output)
	CALLMAIN alert::show	; tell the user, and wait for them to acknowledge
	sec
	rts
.endproc

;*******************************************************************************
; EDIT STATE
; Moves the cursor to the registers area and allows the user to modify
; their values with hex input
.proc edit_state
	pushcur
	lda #$00
	sta zp::curx
	lda #REGISTERS_LINE+1
	sta zp::cury

	jsr showstate		; fill linebuffer with register state

@edit:	jsr cur::on
	jsr key::waitch
	pha
	jsr cur::off
	pla

	jsr key::isleft
	beq @back
	cmp #K_DEL
	bne @ret
@back:	lda zp::curx
	beq @edit		; can't move LEFT
	dec zp::curx
	ldx #@numoffsets-1
@prevx:	cmp @offsets,x		; was cursor at start of offset?
	bcc @prev		; if cursor is < offset, check prev offset
	bne @ok			; if it was NOT at offset start, it is now
	lda @offsets-1,x
	adc #$00		; +1
	sta zp::curx
	jmp @refresh
@prev:	dex
	bpl @prevx
	bmi @edit

@ret:	cmp #K_RETURN
	beq @updatevals
@quit:	cmp #K_QUIT
	beq @exit
@right:	jsr key::isright
	beq @fwd

@hex:	jsr key::ishex
	bcc @refresh

	ldx zp::curx
	sta mem::linebuffer2,x

@fwd:   lda zp::curx
	cmp #REG_SP_OFFSET+1	; check offset
	bcs @refresh		; if already at last column, don't advance
	inc zp::curx		; bump up curx
	ldx #$00
; align x-position to either a value in @offsets or a value in @offests+1
@nextx:	cmp @offsets,x		; was X at the start of the offset?
	beq @refresh		; if so, incrementing it by 1 was sufficient
	bcs @next		; if X
@ok:	lda @offsets,x		; if @offsets,x <= curx, set curx to it
	sta zp::curx
	jmp @refresh
@next:	inx
	cpx #@numoffsets
	bne @nextx

@refresh:
	lda #REGISTERS_LINE+1
	ldxy #mem::linebuffer2
	CALLMAIN text::print
	jmp @edit

;--------------------------------------
; parse the linebuffer2 and update all registers
@updatevals:
@val=r0
	ldxy #mem::linebuffer2
	stxy @val

	ldx #@numoffsets-1
@l0:	ldy @offsets,x
	lda (@val),y
	jsr util::chtohex	; get MSB
	asl
	asl
	asl
	asl
	sta sim::register_state,x

	iny
	lda (@val),y		; get LSB
	jsr util::chtohex
	ora sim::register_state,x
	sta sim::register_state,x

	dex
	bpl @l0

	; swap PC LSB and MSB
	ldx sim::pc
	lda sim::pc+1
	sta sim::pc
	stx sim::pc+1

@exit:	popcur
	rts

;--------------------------------------
; read by the banked code above (abs,x), so this table stays in-bank
@offsets:
.byte REG_PC_OFFSET, REG_PC_OFFSET+2, REG_A_OFFSET, REG_X_OFFSET, REG_Y_OFFSET
.byte REG_SP_OFFSET
@numoffsets=*-@offsets
.endproc

;*******************************************************************************
; SHOWSTATE
; Shows the current debug state (registers and BRK line)
.proc showstate
.ifdef hard8x8
	jsr scr::draw_gutter	; refresh the text-mode breakpoint gutter
.endif
	jsr showbrk

	; fall through to showregs
.endproc

;*******************************************************************************
; SHOWREGS
; prints the contents of the registers in the format
;   PC  A  X  Y  SP NV-BDIZC ADDR
;  f59c 02 02 00 f7 00100000 1003
.proc showregs
.ifdef hard8x8
	; on the narrow screen the machine-state view replaces the register view
	; (they share the same rows), display whichever is selected
	lda show_extended_state
	bne show_machine_state
.endif
	; display the register names
	ldxy #strings::debug_registers
	lda #REGISTERS_LINE
	CALLMAIN text::print

	jsr ui::regs_contents

.ifndef hard8x8
	lda #REGISTERS_LINE+1
	CALLMAIN text::print

	; on wide screens the machine state is shown in addition to the registers
	lda show_extended_state
	bne show_machine_state
.else
	lda #$00
	sta mem::linebuffer2+16	; break the register contents line
	lda #REGISTERS_LINE+1
	CALLMAIN text::print

	ldxy #strings::debug_registers2
	lda #REGISTERS_LINE+2
	CALLMAIN text::print

	jsr ui::regs_contents
	ldxy #mem::linebuffer2+17
	lda #REGISTERS_LINE+3
	CALLMAIN text::print

	; (re-)highlight the register header rows; the machine-state view clears
	; these when it uses the same rows
	ldx #REGISTERS_LINE
	jsr draw::hiline
	ldx #REGISTERS_LINE+2
	jsr draw::hiline
.endif
	rts
.endproc

;*******************************************************************************
; SHOW MACHINE STATE
; prints auxiliary (platform specific) state of the machine
.proc show_machine_state
.ifdef hard8x8
	; clear the register "header" highlight
	ldx #REGISTERS_LINE
	jsr draw::resetline
	ldx #REGISTERS_LINE+2
	jsr draw::resetline

	; draw the machine state (line/cyc/VIA's/...)
	jsr ui::machine_state
	ldxy #mem::linebuffer2+0	; "line/cyc" row
	lda #REGISTERS_LINE
	CALLMAIN text::print
	ldxy #mem::linebuffer2+22	; "hpos" row
	lda #REGISTERS_LINE+1
	CALLMAIN text::print
	ldxy #mem::linebuffer2+44	; "v1" row
	lda #REGISTERS_LINE+2
	CALLMAIN text::print
	ldxy #mem::linebuffer2+66	; "v2" row
	lda #REGISTERS_LINE+3
	CALLMAIN text::print
	rts
.else
	ldxy #strings::machine_state
	lda #REGISTERS_LINE-2
	CALLMAIN text::print

	jsr ui::machine_state
	lda #REGISTERS_LINE-1
	CALLMAIN text::print
	rts
.endif
.endproc

;*******************************************************************************
; SHOWBRK
; Display the BRK line number or address
.proc showbrk
@dst=r0			; destination argument for asm::disassemble
	lda lineset		; is the line # known?
	bne @showline		; if so, show it

@showaddr:
	; push the address we will disassemble into
	lda #$01
	sta @dst+1
	pha

	lda #$00
	sta @dst
	pha

	; we couldn't find the line #; display 6ke address of the BRK

	ldxy sim::pc
	lda #$00		; disassemble to string
	CALLMAIN asm::disassemble
	bcc :+

	; couldn't disassemble (illegal opcode?), just get the hex value for
	; the byte
	ldxy sim::pc
	jsr vmem::load
	jsr util::hextostr
	sty $100
	stx $101
	lda #$00
	sta $102

:	lda sim::pc
	pha
	lda sim::pc+1
	pha
	ldxy #strings::debug_brk_addr
	jmp @print

@showline:
	; display the BRK message
	lda edit::highlight_line	; push line #
	pha
	lda edit::highlight_line+1
	pha

	lda dbgi::file
	CALLMAIN dbgi::get_filename
	tya
	pha
	txa
	pha

	ldxy #strings::debug_brk_line
@print:	RENDER_STR		; render the message (consumes the pushed args)
	lda edit::status_row
	CALLMAIN text::print	; break in line <line #>
	rts
.endproc

.RODATA
;*******************************************************************************
; COMMANDS
; This table contains the keys used to invoke the corresponding command
; within the debugger
commands:
	.byte K_QUIT_DEBUGGER
	.byte K_STEP
	.byte K_STEPOVER
	.byte K_GO
	.byte K_JUMP
	.byte K_STEPOUT
	.byte K_STEPOUT_LIMITED
	.byte K_TRACE
	.byte K_RESTORE
	.byte K_MEMVIEW
	.byte K_BRKVIEW
	.byte K_WATCHVIEW
	.byte K_SWAP_USERMEM
	.byte K_RESET_STOPWATCH
	.byte K_EDIT_STATE
	.byte K_GOTO_BREAK
	.byte K_MONITOR_WIN
	.byte K_TOGGLE_INFO
num_commands=*-commands

.linecont +
.define command_vectors quit, __debug_step, __debug_step_over, \
	__debug_go, jump, __debug_stepout_limited, __debug_step_out, \
	__debug_trace, edit_source, edit_mem, edit_breakpoints, \
	__debug_edit_watches, __debug_swap_user_mem, reset_stopwatch, \
	edit_state_vec, goto_pc, activate_monitor_win, \
	toggle_extended_info
.linecont -
command_vectorslo: .lobytes command_vectors
command_vectorshi: .hibytes command_vectors

;*******************************************************************************
; DISABLED COMMANDS
; the following commands are NOT propagated to the editor. they become a nop
; when handled by the debugger
disabled_commands:
	.byte K_CLOSE_BUFF
	.byte K_ASM_DEBUG
	.byte K_BUILD
	.byte K_LINK
	.byte K_REFRESH
	.byte $76		; v (enter visual)
	.byte $56		; V (enter visual line)
num_disabled_commands=*-disabled_commands
