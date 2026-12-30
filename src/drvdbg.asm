;*******************************************************************************
; DRVDBG.ASM
; This file contains the host side of the drive debugger.  A small stub is
; uploaded to the drive's RAM; user code runs through it and is stopped
; (breakpoints/steps) and resumed by it, with its registers and stack saved
; in the stub between runs.
;
; To stop the program, the stub saves its state and returns to the DOS from
; the M-E that started it.  The drive answers memory commands while the
; program is stopped.  Resuming is another M-E.
;
; The stub is only used while debugging is on ("debug on").  Otherwise "g"
; runs the program with a plain M-E and nothing is written to the drive.
;
; The stub never patches the program.  Steps are simulated on the host
; (sim::drive_step), with the drive's memory read and written through the
; DOS; an instruction that accesses the drive's I/O is copied to the stub's
; scratch area and run there instead.  "g" runs the program in the drive
; until it returns, without stopping at breakpoints.  "t", "n", and "zo"
; simulate the program and stop at breakpoints.
;
; OneROM builds add a second backend, the drive ROM monitor of the debug DOS
; image, which "debug on" uses when the drive has it (see onerom/drvdbg.asm).
; The procedures it replaces start with an ON_ROM hook.
;*******************************************************************************

DRVDBG_IMPL = 1

.include "breakpoints.inc"
.include "config.inc"
.include "debug.inc"
.include "debuginfo.inc"
.include "drivemem.inc"
.include "drvdbg.inc"
.include "drvdbgstate.inc"
.include "errors.inc"
.include "macros.inc"
.include "vmem.inc"
.include "memory.inc"
.include "monitor.inc"
.include "onerom/onerom.inc"
.include "ram.inc"
.include "sim6502.inc"
.include "source.inc"
.include "target.inc"
.include "util.inc"
.include "zeropage.inc"

.macpack longbranch

.assert FINAL_BANK_DRIVEMEM = FINAL_BANK_DRVDBG, error, "drivemem bank"

;*******************************************************************************
; CONSTANTS
STUB_SIG0 = $4d			; signature at start of the stub's page
STUB_SIG1 = $c4

SAVE_SIZE  = 64			; bytes of user stack the stub can save
SAVE_START = $100-SAVE_SIZE	; offset of the save area in the stub's page

DEFAULT_PAGE = $03		; stub page used until the user picks one
MIN_PAGE     = $03		; lowest page ($00-$02: zp/stack/cmds)
MAX_PAGE     = $1f		; highest page (1581 RAM ends at $1fff)
MAX_PAGE_2K  = $07		; highest page on the 1541/1571 (2K of RAM)

CHUNK       = 32		; bytes uploaded per M-W
REGS_LEN    = 25		; length of the full register line

STATE_MAGIC = $a55b
FRAG_MAGIC  = $5aa5

MAX_FRAGS        = 8		; drive code fragments that can be verified
FRAG_SIZE        = 6		; drive address, host address, length
FRAG_HEADER_SIZE = 3		; magic and count
MAX_DIFFS        = 16		; differences shown before verify gives up
MAX_SAVED        = 8		; pages of drive code saved around a file load

RESERVE_SA   = $0e		; secondary address of the "#n" channel
MAX_RES_PAGE = $07		; highest page that is a DOS buffer (#4)

; VIA registers swapped between the program and the DOS at every resume and
; stop (1541/1570/1571 only).  VIA1's registers repeat every 16 bytes up to
; $1bff, so its last copy at VIA_BASE is followed by VIA2 at $1c00
VIA_BASE  = $1bf0		; base address of the swapped VIA registers
VIA1_IER  = $180e
NUM_VIA   = 6			; VIA registers swapped

; VIA1 (serial bus) registers, as offsets from VIA_BASE
V1_PB     = $00
V1_DDRB   = $02
V1_PCR    = $0c
V1_IER    = $0e

; VIA2 port B (motor and LED) and PCR (CB2 selects disk head read or write
; mode), as offsets from VIA_BASE
V2_PB     = $10
V2_PCR    = $1c

; VIA2 port B bits not swapped: stepper phase, write protect, density, SYNC
PB2_KEEP  = $f3

.assert .sizeof(State) <= 128, error, "drive debugger state too big"

;*******************************************************************************
; SHARED PROCEDURES
; Local names of the procedures shared with the ROM monitor backend (see
; drvdbgstate.inc)
begin_io        = __drvdbg_begin_io
commit          = __drvdbg_commit
fetch           = __drvdbg_fetch
find_breakpoint = __drvdbg_find_bp
insn_len        = __drvdbg_insn_len
pc_at_patch     = __drvdbg_pc_at_patch
read_xfer       = __drvdbg_read_xfer
report          = __drvdbg_report
sync_source_bps = __drvdbg_sync_source_bps
write_xfer      = __drvdbg_write_xfer
go_cont         = __drvdbg_go_cont

.segment "DRVDBG_VARS"

;*******************************************************************************
; STATE
; Persistent copy of the drive debugger's state
state: .res .sizeof(State)

;*******************************************************************************
; FRAGMENTS
; Where the drive code (.DRIVE blocks) assembled by the last build is stored in
; the host's memory.  A table header (magic and count) followed by MAX_FRAGS
; entries of: drive address, host address, and length
frag_hdr:  .res FRAG_HEADER_SIZE
frag_tab:  .res MAX_FRAGS*FRAG_SIZE

;*******************************************************************************
; SAVED
; Copy of the drive's pages of drive code while the source view loads a file
; (see SAVE CODE)
saved: .res MAX_SAVED*256

BANKED_SEG "DRVDBG", FINAL_BANK_DRVDBG

;*******************************************************************************
; RELOC
; Assembles an instruction whose operand is an absolute address in the stub's
; page and records the offset of its high byte for relocation
.macro RELOC insn
	insn
	.ident(.sprintf("stub_reloc%d", ::num_relocs)) = *-1
	::num_relocs .set ::num_relocs+1
.endmacro

num_relocs .set 0

;*******************************************************************************
; STUB IMAGE
; The drive-side debug stub, assembled for offset 0 of its page
stub_image:
.org $0000
s_sig:     .byte STUB_SIG0, STUB_SIG1
s_state:   .byte ST_STOPPED
s_pc:      .word 0
s_a:       .byte 0
s_x:       .byte 0
s_y:       .byte 0
s_p:       .byte 0
s_depth:   .byte 0
s_launch:  .byte 0

; scratch area: instruction being stepped (padded with NOPs), then a trap
s_scratch: .byte OP_NOP, OP_NOP, OP_NOP
	RELOC {jsr s_stop}

; VIA setup (in s_vregs order): the program's while it is stopped, the DOS's
; while the program runs.  The stopped program's VIA2 PCR always selects read
; mode
s_via:     .res NUM_VIA

;*******************************************************************************
; RESUME
; Restores the saved stack and registers and continues the program at s_pc.
; Every M-E sent by the host executes this
s_resume:
	php
	sei
	RELOC {jsr s_swap}	; swap in program's VIA setup
	tsx
	RELOC {stx a:s_launch}

	; copy the saved stack back below the DOS's frame
	ldy #$00
rs_l0:	RELOC {cpy a:s_depth}
	beq rs_dn
	RELOC {lda a:SAVE_START,y}
	sta $0100,x
	dex
	iny
	bne rs_l0

rs_dn:	txs
	RELOC {lda a:s_pc+1}
	pha
	RELOC {lda a:s_pc}
	pha
	RELOC {lda a:s_p}
	pha
	RELOC {lda a:s_a}
	RELOC {ldx a:s_x}
	RELOC {ldy a:s_y}
	rti

;*******************************************************************************
; STOP
; Reached by the JSR after the scratch area (an I/O instruction ran) or at
; s_exit (the program returned from its top level).  Saves the program's
; registers and stack and returns to the DOS
s_stop:	php
	cld
	RELOC {sta a:s_a}
	RELOC {stx a:s_x}
	RELOC {sty a:s_y}
	pla
	RELOC {sta a:s_p}

	; save JSR's return address (host subtracts 2 to get the PC)
	pla
	RELOC {sta a:s_pc}
	pla
	RELOC {sta a:s_pc+1}

	; save SP (host converts it to the stack depth)
	tsx
	RELOC {stx a:s_depth}

	; copy the program's stack (top-down) to the save area, up to its size
	; (the host reports a bigger stack as an overflow)
	RELOC {ldx a:s_launch}
	ldy #$00
sv_l0:	RELOC {cpx a:s_depth}
	beq sv_ret
	lda $0100,x
	RELOC {sta a:SAVE_START,y}
	dex
	iny
	cpy #SAVE_SIZE
	bne sv_l0

sv_ret:	RELOC {ldx a:s_launch}
	txs
	sei
	RELOC {jsr s_swap}	; swap in DOS's VIA setup
	plp
	rts

;*******************************************************************************
; EXIT
; Reached when the program returns from its top level.  Stops the program
; with its PC at s_exit, which the host reports as the program exiting
s_exit:	RELOC {jsr s_stop}

;*******************************************************************************
; SWAP
; Exchanges VIA1's serial bus setup, VIA2's PCR, and VIA2's motor and LED
; bits with s_via.  The host
; replaces the first instruction with an RTS for a 1581 (which has no VIAs)
s_swap:
	; save interrupt enables and disable all VIA1 interrupts
	lda VIA1_IER
	pha
	lda #$7f
	sta VIA1_IER

	; write saved value to each register, except bits in its s_vkeep mask,
	; and save the register's old value
	ldx #NUM_VIA-1
sw_l0:	RELOC {ldy a:s_vregs,x}
	lda VIA_BASE,y
	pha
	RELOC {eor a:s_via,x}
	RELOC {and a:s_vkeep,x}
	RELOC {eor a:s_via,x}
	sta VIA_BASE,y
	pla
	RELOC {sta a:s_via,x}
	dex
	bpl sw_l0

	pla
	RELOC {sta a:s_via}	; save IER as read before clearing it
	rts

; offsets from VIA_BASE of the registers swapped (IER first)
s_vregs: .byte V1_IER, V1_PCR, V1_DDRB, V1_PB, V2_PCR, V2_PB

; bits of each register in s_vregs that keep their current value
s_vkeep: .byte $00, $00, $00, $00, $00, PB2_KEEP
s_end:
.reloc

STUB_LEN = s_end
.assert STUB_LEN <= SAVE_START, error, "stub overlaps its save area"
.assert xfer+STUB_LEN <= work, error, "stub doesn't fit the transfer buffer"

;*******************************************************************************
; RELOCS
; Offsets of the stub's bytes that hold its page
relocs:
.repeat num_relocs, i
	.byte .ident(.sprintf("stub_reloc%d", i))
.endrepeat

;*******************************************************************************
; COMMAND
; Handles a monitor command in DRIVE mode
; IN:
;   - .A:  command ID (DRV_CMD_*), OR'd with DRV_CMD_ARG if an argument was
;          given
;   - .XY: the argument's value (if given)
; OUT:
;   - .A:  error code on failure, else !0 if the instruction at .XY should be
;          shown
;   - .XY: drive program's PC (if .A is !0)
;   - .C:  set on error
.export __drvdbg_command
.proc __drvdbg_command
	jsr load_state
	sta w_cmd
	stxy w_arg
	and #<~DRV_CMD_ARG
	cmp #num_commands
	bcs @bad
	tax
	jsr @run
	jmp save_state

	; push the command's address-1 and "return" to it
@run:	lda commandshi,x
	pha
	lda commandslo,x
	pha
	rts

@bad:	lda #ERR_INVALID_COMMAND
	;sec
	jmp save_state
.endproc

;*******************************************************************************
; ADD FRAG
; Records where a fragment of drive code is stored in the host's memory.  A
; fragment at the same drive address replaces the old one; fragments that
; don't fit are dropped
; IN:
;   - r0: the drive address of the code
;   - r2: the host address of the code
;   - r4: the length of the code
.export __drvdbg_add_frag
.proc __drvdbg_add_frag
@frag=r0
@hdr=r6
@ptr=r9
@start=rb
@i=rd
	jsr load_frag_hdr

	; look for a fragment at the same drive address
	lda #$00
	sta @i
	ldxy #frag_tab
	stxy @ptr
@l0:	lda @i
	cmp @hdr+2
	bcs @new
	LOADBLK @ptr, @start, 2
	lda @start
	cmp @frag
	bne :+
	lda @start+1
	cmp @frag+1
	beq @store
:	lda @ptr
	clc
	adc #FRAG_SIZE
	sta @ptr
	bcc :+
	inc @ptr+1
:	inc @i
	bne @l0			; branch always

@new:	cmp #MAX_FRAGS
	bcs @done		; table is full
	inc @hdr+2
@store:	STOREBLK @frag, @ptr, FRAG_SIZE
	jmp store_frag_hdr
@done:	rts
.endproc

;*******************************************************************************
; CLEAR FRAGS
; Removes all the drive code fragments
.export __drvdbg_clear_frags
.proc __drvdbg_clear_frags
@hdr=r6
	lda #$00
	sta @hdr+2
	; fall through to store_frag_hdr
.endproc

;*******************************************************************************
; STORE FRAG HEADER
; Stores the fragment table's header with a valid magic number
; IN:
;   - r6: the header (its count at r6+2)
.proc store_frag_hdr
@hdr=r6
@ptr=r9
	lda #<FRAG_MAGIC
	sta @hdr
	lda #>FRAG_MAGIC
	sta @hdr+1
	ldxy #frag_hdr
	stxy @ptr
	STOREBLK @hdr, @ptr, FRAG_HEADER_SIZE
	rts
.endproc

;*******************************************************************************
; LOAD FRAG HEADER
; Loads the fragment table's header.  The table is empty if it has never been
; initialized
; OUT:
;   - r6: the header (its count at r6+2)
.proc load_frag_hdr
@hdr=r6
@ptr=r9
	ldxy #frag_hdr
	stxy @ptr
	LOADBLK @ptr, @hdr, FRAG_HEADER_SIZE
	lda @hdr
	cmp #<FRAG_MAGIC
	bne @init
	lda @hdr+1
	cmp #>FRAG_MAGIC
	beq @done
@init:	lda #$00
	sta @hdr+2
@done:	rts
.endproc

;*******************************************************************************
; ADD BP
; Adds a drive breakpoint
; IN:
;   - .XY: the address in the drive's memory
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.export __drvdbg_add_bp
.proc __drvdbg_add_bp
	jsr load_state
	jsr add_breakpoint
	jmp save_state
.endproc

;*******************************************************************************
; REMOVE BP
; Removes the drive breakpoint at the given address
; IN:
;   - .XY: the address in the drive's memory
; OUT:
;   - .A: error code on failure
;   - .C: set if there is no breakpoint at the address
.export __drvdbg_remove_bp
.proc __drvdbg_remove_bp
	jsr load_state
	jsr remove_breakpoint
	jmp save_state
.endproc

;*******************************************************************************
; GET PC
; Returns the PC of the stopped drive program
; OUT:
;   - .XY: the drive program's PC
;   - .A:  error code on failure
;   - .C:  set if no program is stopped
.export __drvdbg_get_pc
.proc __drvdbg_get_pc
	jsr load_state
	jsr require_stopped
	bcs @done
	ldxy w_pc
@done:	jmp save_state
.endproc

;*******************************************************************************
; LOAD STATE
; Loads the persistent state into the work area, initializing it if needed,
; and "forgets" the state if the device being accessed has changed
; PRESERVES:
;   - .A, .X, .Y
.proc load_state
@ptr=r0
	pha
	txa
	pha
	tya
	pha

	ldxy #state
	stxy @ptr
	LOADBLK @ptr, work, .sizeof(State)

	; initialize the state if it has never been used
	lda w_magic
	cmp #<STATE_MAGIC
	bne @init
	lda w_magic+1
	cmp #>STATE_MAGIC
	beq @device

@init:	ldx #.sizeof(State)-1
	lda #$00
:	sta work,x
	dex
	bpl :-
	lda #<STATE_MAGIC
	sta w_magic
	lda #>STATE_MAGIC
	sta w_magic+1
	lda #DEFAULT_PAGE
	sta w_page

@device:
	; clear temporary breakpoint unless an interrupted run installed it
	lda w_bpflag+TEMP_BP
	bmi :+
	lda #$00
	sta w_bpflag+TEMP_BP

:	; forget everything about another device's program
	jsr get_device
	cmp w_device
	beq @done
	pha
	jsr release_old
	pla
	sta w_device
	jsr forget
.ifdef onerom
	; the new device's ROM monitor must be selected again with "debug on"
	lda w_debug
	cmp #DBG_ROM
	bne @done
	lda #DBG_OFF
	sta w_debug
.endif

@done:	pla
	tay
	pla
	tax
	pla
	rts
.endproc

;*******************************************************************************
; SAVE STATE
; Stores the work area back to the persistent state and returns from the
; command
; PRESERVES:
;   - .A, .X, .Y, .C
.proc save_state
	php
	pha
	txa
	pha
	tya
	pha

	jsr sync_reserve
	jsr commit

	pla
	tay
	pla
	tax
	pla
	plp
	rts
.endproc

;*******************************************************************************
; COMMIT
; Stores the work area to the persistent state
.export __drvdbg_commit
.proc __drvdbg_commit
@ptr=r0
	ldxy #state
	stxy @ptr
	STOREBLK work, @ptr, .sizeof(State)
	rts
.endproc

;*******************************************************************************
; FORGET
; Clears the breakpoints and the state of any loaded stub or stopped program
.proc forget
	ldx #State::cmd-State::loaded-1
	lda #$00
:	sta w_loaded,x
	dex
	bpl :-
	rts
.endproc

;*******************************************************************************
; GET DEVICE
; Returns the device number of the drive being accessed
; OUT:
;   - .A: the device number
.proc get_device
	lda drivemem::device
	bne :+
	lda zp::device
:	rts
.endproc

;*******************************************************************************
; REQUIRE STOPPED
; Checks that a program is stopped in the drive
; OUT:
;   - .A: error code on failure
;   - .C: set if no program is stopped
.proc require_stopped
	lda w_stopped
	beq @err
	RETURN_OK
@err:	lda w_running
	beq :+
	RETURN_ERR ERR_DRIVE_BUSY
:	lda w_debug
	beq @off
	RETURN_ERR ERR_NO_ACTIVE_PROGRAM
@off:	RETURN_ERR ERR_DRIVE_DEBUG_OFF
.endproc

;*******************************************************************************
; CMD GO
; g [address]
; Starts the program at the given address, or continues the stopped program
; OUT:
;   - .A:  error code on failure, else !0 if the stop should be shown
;   - .XY: the PC (if a stop should be shown)
;   - .C:  set on error
.proc cmd_go
	lda w_cmd
	bmi @launch
	ON_ROM onerom::dbg_cont
	lda w_running
	bne @wait
	jmp go_cont

	; wait again for the running program, then verify the stub's signature
@wait:	jsr begin_io
	lda #$01
	sta w_waited
	jsr wait_poll
	jmp report

@launch:
	lda w_debug
	bne @debug

	; debugging off: run the program with a plain M-E
	jsr begin_io
	ldxy w_arg
	jsr drivemem::exec
	bcs @ret

	; mark bus busy: the next drive access polls until the program returns
	lda #$01
	sta drivemem::busy
	lda #$00
	;clc
	rts

@debug:	jsr start
	bcs @ret

	; stop at a breakpoint on the first instruction (ROM monitor only)
	lda w_debug
	cmp #DBG_ROM
	bne @cont
	jsr pc_at_patch
	bcs @cont
	lda #ST_STOPPED
	jmp report

@cont:	jsr cont
	jmp report
@ret:	rts
.endproc

;*******************************************************************************
; START
; Readies a new program, stopped at its first instruction with its registers
; cleared
; IN:
;   - w_arg: the program's start address
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc start
	jsr launch
	bcs @ret

	; set PC to start address and clear the registers
	ldxy w_arg
	stxy w_pc
	lda #$00
	sta w_ra
	sta w_rx
	sta w_ry
	sta w_rp

	; program is now stopped at its first instruction
	lda #$01
	sta w_stopped

	jsr sync_source_bps
	clc
@ret:	rts
.endproc

;*******************************************************************************
; CMD TRACE
; t [address]
; Simulates the stopped program, or a new one started at the given address,
; until it reaches a breakpoint or its exit, or RESTORE is pressed
; OUT:
;   - .A:  error code on failure, else !0 if the stop should be shown
;   - .XY: the PC (if a stop should be shown)
;   - .C:  set on error
.proc cmd_trace
	lda w_cmd
	bmi @start
	jsr prep
	bcs @ret
	jsr trace
	jmp report

@start:	lda w_debug
	beq @off
	jsr start
	bcs @ret

	; stop immediately at a breakpoint on the first instruction
	jsr pc_at_patch
	bcs @trace
	lda #ST_STOPPED
	jmp report

@trace:	jsr trace
	jmp report
@off:	RETURN_ERR ERR_DRIVE_DEBUG_OFF
@ret:	rts
.endproc

;*******************************************************************************
; GO CONT
; Continues the stopped program and shows the result
; OUT:
;   - .A:  error code on failure, else !0 if the stop should be shown
;   - .XY: the PC (if a stop should be shown)
;   - .C:  set on error
.export __drvdbg_go_cont
.proc __drvdbg_go_cont
	jsr prep
	bcs @ret
	jsr cont
	jmp report
@ret:	rts
.endproc

;*******************************************************************************
; LAUNCH
; Readies the drive to start a new program, which replaces the stopped one
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc launch
	ON_ROM onerom::dbg_launch

	; fail if a program is still running in the drive
	jsr begin_io
	jsr drivemem::poll
	bcs @ret

	lda #$00
	sta w_running
	sta w_stopped
	sta w_bpflag+TEMP_BP
	jsr ensure_stub
	bcs @ret

	; push return address of the stub's exit onto the program's saved stack
	lda #<(s_exit-1)
	sta xfer+1
	lda w_page
	sta xfer
	ldxy #xfer
	stxy r0
	lda #$02
	sta w_depth
	ldx #SAVE_START
	ldy w_page
	jsr drivemem::write
	bcs @ret

	; copy the DOS's VIA setup to the program's saved VIA setup
	ldx #NUM_VIA-1
@l0:	stx w_t0
	lda stub_image+s_vregs,x
	clc
	adc #<VIA_BASE
	tax
	lda #>VIA_BASE
	adc #$00
	tay
	jsr drivemem::load
	bcs @ret
	ldx w_t0
	sta xfer,x
	dex
	bpl @l0
	ldx #<s_via
	ldy w_page
	lda #NUM_VIA
	jsr write_xfer
	bcs @ret

	; run the stub to its exit once to store the DOS's SP in s_launch
	lda #<s_exit
	sta w_pc
	lda w_page
	sta w_pc+1
	jmp resume_now
@ret:	rts
.endproc

;*******************************************************************************
; CMD REGS
; r
; Shows the registers of the stopped program
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc cmd_regs
	jsr require_stopped
	bcs @ret
	jsr print_regs
	bcs @ret
	lda #$00
@ret:	rts
.endproc

;*******************************************************************************
; CMD STEP
; z
; Steps the stopped program by one instruction
; OUT:
;   - .A:  error code on failure, else !0 if the stop should be shown
;   - .XY: the PC (if a stop should be shown)
;   - .C:  set on error
.proc cmd_step
	jsr prep
	bcs @ret
	jsr step
	jmp report
@ret:	rts
.endproc

;*******************************************************************************
; CMD NEXT
; n
; Steps the stopped program by one instruction, running subroutines (JSR) as
; a single instruction: the subroutine is simulated until it returns
; OUT:
;   - .A:  error code on failure, else !0 if the stop should be shown
;   - .XY: the PC (if a stop should be shown)
;   - .C:  set on error
.proc cmd_next
	jsr prep
	bcs @ret
	ON_ROM onerom::dbg_next
	jsr fetch
	bcs @ret
	lda xfer
	cmp #OP_JSR
	beq @jsr
	jsr step
	jmp report

@jsr:	; simulate until the PC after the JSR at the same depth
	lda w_pc
	;sec
	adc #$02		; PC + 3
	sta w_tpc
	lda w_pc+1
	adc #$00
	sta w_tpc+1
	lda w_depth
	sta w_tdepth
	jsr sim_until
	jmp report
@ret:	rts
.endproc

;*******************************************************************************
; CMD OUT
; zo
; Runs the stopped program until it returns from the current subroutine:
; the program is simulated until the return address with the stack depth
; after the RTS
; OUT:
;   - .A:  error code on failure, else !0 if the stop should be shown
;   - .XY: the PC (if a stop should be shown)
;   - .C:  set on error
.proc cmd_out
	jsr prep
	bcs @ret
	ON_ROM onerom::dbg_out

	; get the return address from the top of the stack image
	jsr read_ret
	bcs @ret
	stxy w_tpc
	lda w_depth
	sec
	sbc #$02
	sta w_tdepth
	jsr sim_until
	jmp report
@ret:	rts
.endproc

;*******************************************************************************
; CMD LIST
; b
; Lists the drive breakpoints
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc cmd_list
@buf=mem::linebuffer2
	ldx #$00
@l0:	stx w_t0
	lda w_bpflag,x
	beq @next

	; "<id> $<address>"
	txa
	ora #'0'
	sta @buf
	lda #' '
	sta @buf+1
	lda #'$'
	sta @buf+2
	ldx #$03
	ldy w_t0
	lda w_bphi,y
	jsr hex
	ldy w_t0
	lda w_bplo,y
	jsr hex
	lda #$00
	sta @buf+7
	jsr put_buf
	bcs @ret

@next:	ldx w_t0
	inx
	cpx #MAX_BREAKPOINTS
	bcc @l0
	lda #$00
	clc
@ret:	rts
.endproc

;*******************************************************************************
; CMD ADD
; ba address
; Adds a drive breakpoint
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc cmd_add
	lda w_cmd
	bmi :+
	RETURN_ERR ERR_VALUE_EXPECTED
:	ldxy w_arg
	jsr add_breakpoint
	bcs @ret
	lda #$00
@ret:	rts
.endproc

;*******************************************************************************
; CMD REMOVE
; br id/address
; Removes a drive breakpoint by its ID (0-7) or address
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc cmd_remove
	lda w_cmd
	bmi :+
	RETURN_ERR ERR_VALUE_EXPECTED

:	; small values are IDs
	ldxy w_arg
	tya
	bne remove_breakpoint
	cpx #MAX_BREAKPOINTS
	bcs remove_breakpoint
	lda w_bpflag,x
	bne @id
	RETURN_ERR ERR_NO_SUCH_BREAKPOINT

	; remove the breakpoint with the ID by its address
@id:	ldy w_bphi,x
	lda w_bplo,x
	tax
	; fall through to remove_breakpoint
.endproc

;*******************************************************************************
; REMOVE BREAKPOINT
; Removes the breakpoint (0-7) at the given address
; IN:
;   - .XY: the address in the drive's memory
; OUT:
;   - .A: error code on failure
;   - .C: set if there is no breakpoint at the address
.proc remove_breakpoint
	jsr find_breakpoint
	bcc :+
	RETURN_ERR ERR_NO_SUCH_BREAKPOINT
:	lda #$00
	sta w_bpflag,x
	;clc
	rts
.endproc

;*******************************************************************************
; CMD PAGE
; debug page [page]
; Shows or sets the page of drive RAM that the stub is uploaded to
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc cmd_page
@buf=mem::linebuffer2
	lda w_cmd
	bmi @set

	; "debug page $<page>"
	ldx #@prefix_len-1
:	lda @prefix,x
	sta @buf,x
	dex
	bpl :-
	ldx #@prefix_len
	lda w_page
	jsr hex
	lda #$00
	sta @buf+@prefix_len+2
	jsr put_buf
	bcs @ret
	lda #$00
	rts

@set:	lda w_running
	bne @busy
	lda w_arg+1
	bne @range
	lda w_arg
	cmp #MIN_PAGE
	bcc @range
	cmp #MAX_PAGE+1
	bcs @range
	jsr check_page
	bcs @ret

	; set page and abandon the stub and the stub's stopped program
	lda w_arg
	sta w_page
	lda #$00
	sta w_loaded
	lda w_debug
	cmp #DBG_ROM
	beq @ok			; ROM monitor's program doesn't use the page
	lda #$00
	sta w_stopped
@ok:	lda #$00
	clc
@ret:	rts
@range:	RETURN_ERR ERR_OUT_OF_RANGE
@busy:	RETURN_ERR ERR_DRIVE_BUSY

@prefix: .byte "debug page $"
@prefix_len = *-@prefix
.endproc

;*******************************************************************************
; CMD DEBUG
; debug [on|off]
; Shows the drive debugging mode, or sets it: "on" uses the drive ROM monitor
; of the debug DOS image if the drive has it (OneROM builds), else uploads the
; RAM stub.  Changing the mode abandons any stopped program
; IN:
;   - w_arg: the address of the argument's text (if given)
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc cmd_debug
@txt=r0
	lda w_cmd
	bmi @set

	; "debug " followed by the mode's name
	ldx w_debug
	lda mode_names,x
	clc
	adc #<str_debug
	tax
	lda #>str_debug
	adc #$00
	tay
	jsr print
	bcc @ok
	rts

@set:	ldxy w_arg
	stxy @txt

	; match the argument against the modes
	ldy #num_modes-1
@l1:	sty w_t0
	ldx mode_words,y
	jsr match_word
	beq @found
	ldy w_t0
	dey
	bpl @l1
	RETURN_ERR ERR_UNEXPECTED_CHAR

	; save mode (w_t0) across debug_off
@found:	lda w_t0
	pha
	jsr debug_off
	bcc :+
	tax
	pla
	txa
	rts

:	pla			; index in mode_words (0: off, 1: on)
	beq @ok			; off
.ifdef onerom
	; use the ROM monitor if the drive has it
	jsr onerom::dbg_select
	bcc @ok
.endif

	; upload the stub
	lda #DBG_STUB
	sta w_debug
	jsr ensure_stub
	bcc @ok
	pha
	lda #DBG_OFF
	sta w_debug
	pla
	;sec
	rts

@ok:	lda #$00
	clc
	rts
.endproc

;*******************************************************************************
; DEBUG OFF
; Turns drive debugging off, abandoning any stopped program and taking out
; any patches left by an interrupted run
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc debug_off
	jsr begin_io
	jsr abandon
	bcs @ret
	lda #DBG_OFF
	sta w_debug
	sta w_stopped
	sta w_running
	sta w_bpflag+TEMP_BP
	clc
@ret:	rts
.endproc

;*******************************************************************************
; ABANDON
; Abandons any stopped program.  The ROM monitor returns it to the DOS; the
; stub has nothing to undo
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc abandon
	ON_ROM onerom::dbg_abandon
	clc
	rts
.endproc

;*******************************************************************************
; MATCH WORD
; Checks if the text at r0 is the given word from str_debug, ignoring case and
; trailing whitespace
; IN:
;   - .X: offset of the 0-terminated word in str_debug
;   - r0: the text to match
; OUT:
;   - .Z: set if the text matches the word
.proc match_word
@txt=r0
	ldy #$00
@l0:	lda (@txt),y
	beq @end
	cmp #' '
	beq @end
	cmp #$61		; fold lowercase letters to uppercase
	bcc :+
	and #$df
:	cmp str_debug,x
	bne @ret
	inx
	iny
	bne @l0

	; fail unless the word also ends here
@end:	lda str_debug,x
	bne @ret

	; only whitespace may follow
@l1:	lda (@txt),y
	beq @ret
	iny
	cmp #' '
	beq @l1
@ret:	rts
.endproc

;*******************************************************************************
; ADD BREAKPOINT
; Adds a breakpoint.  Fails for an address in the drive's ROM when using the
; ROM monitor
; IN:
;   - .XY: the address in the drive's memory
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc add_breakpoint
	stxy w_t2
	lda w_debug
	cmp #DBG_ROM
	bne :+
	cpy #ROM_PAGE
	bcs @rom

	; adding an existing breakpoint does nothing
:	jsr find_breakpoint
	bcc @ok

	; use the first free slot
	ldx #$00
@l0:	lda w_bpflag,x
	beq @add
	inx
	cpx #MAX_BREAKPOINTS
	bcc @l0
	RETURN_ERR ERR_TOO_MANY_BREAKPOINTS

@add:	lda w_t2
	sta w_bplo,x
	lda w_t2+1
	sta w_bphi,x
	lda #BP_USED
	sta w_bpflag,x
@ok:	RETURN_OK
@rom:	RETURN_ERR ERR_BREAKPOINT_IN_ROM
.endproc

;*******************************************************************************
; SYNC SOURCE BPS
; Replaces the breakpoints taken from the editor's (file/line) breakpoints
; with the enabled ones whose lines are in the drive's address space
.export __drvdbg_sync_source_bps
.proc __drvdbg_sync_source_bps
	; remove the breakpoints added by the last sync
	ldx #MAX_BREAKPOINTS-1
@l0:	lda w_bpflag,x
	and #BP_SOURCE
	beq :+
	lda #$00
	sta w_bpflag,x
:	dex
	bpl @l0

	; add a breakpoint for each enabled line that is drive code
	ldx dbg::numbreakpoints
@l1:	dex
	bmi @done
	stx w_t0
	lda dbg::breakpoint_flags,x
	and #BREAKPOINT_ENABLED
	beq @next
	lda dbg::breakpoint_fileids,x
	cmp #$ff
	beq @next		; set by address, not by line
	ldy dbg::breakpoint_lineshi,x
	pha
	lda dbg::breakpoint_lineslo,x
	tax
	pla
	CALL FINAL_BANK_DEBUG, dbgi::line2addr_drive
	bcs @next		; not drive code

	; keep a breakpoint that is already at the address
	jsr find_breakpoint
	bcc @next
	ldxy w_t4
	jsr add_breakpoint
	bcs @next		; in ROM or table is full
	lda #BP_USED|BP_SOURCE
	sta w_bpflag,x

@next:	ldx w_t0
	bpl @l1			; branch always
@done:	rts
.endproc

;*******************************************************************************
; CMD VERIFY
; verify
; Compares the drive's memory with the drive code (.DRIVE blocks) of the last
; build, as stored in the host's memory, and lists the bytes that differ as
; "$<drive address> <drive's value> <assembled value>"
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc cmd_verify
@ptr=r4
@hdr=r6
	jsr load_frag_hdr
	lda @hdr+2
	jeq @none
	sta w_vcount

	jsr begin_io
	lda #$00
	sta w_vfrag
	sta w_vdiffs

	; load the next fragment
@frag:	lda w_vfrag
	cmp w_vcount
	jcs @end
	asl
	adc w_vfrag		; *3
	asl			; *6 (FRAG_SIZE)
	adc #<frag_tab
	sta @ptr
	lda #>frag_tab
	adc #$00
	sta @ptr+1
	LOADBLK @ptr, w_vdrive, FRAG_SIZE
	inc w_vfrag

	; read up to CHUNK bytes, stopping at the end of the drive page
@chunk:	lda w_vleft
	ora w_vleft+1
	beq @frag
	lda #CHUNK
	ldx w_vleft+1
	bne :+			; 256 or more bytes left
	cmp w_vleft
	bcc :+			; more than CHUNK bytes left
	lda w_vleft
:	sta w_vn
	lda #$00
	sec
	sbc w_vdrive		; bytes left in the page (0 means 256)
	beq :+
	cmp w_vn
	bcs :+
	sta w_vn
:	ldxy w_vdrive
	lda w_vn
	jsr read_xfer
	bcs @ret
	lda #$00
	sta w_vj

	; compare each byte with the host's copy
@byte:	ldxy w_vhost
	CALLMAIN vmem::load
	ldx w_vj
	cmp xfer,x
	beq @next
	jsr show_diff
	bcs @ret
	inc w_vdiffs
	lda w_vdiffs
	cmp #MAX_DIFFS
	bcs @many

@next:	incw w_vdrive
	incw w_vhost
	decw w_vleft
	inc w_vj
	lda w_vj
	cmp w_vn
	bcc @byte
	jmp @chunk

@end:	lda w_vdiffs
	bne @ok
	ldxy #str_vok
	bne @print		; branch always
@many:	ldxy #str_vmany
	bne @print		; branch always
@none:	ldxy #str_vnone
@print:	jsr print
	bcs @ret
@ok:	lda #$00
	clc
@ret:	rts
.endproc

;*******************************************************************************
; SAVE CODE
; Saves the drive pages that hold drive code (.DRIVE blocks) to the host ONLY IF
; the source view will load the given file from disk while a program is
; stopped.  A file load takes the DOS's free buffers, which may hold the code.
; RESTORE CODE writes the pages back
; IN:
;   - .A: file ID of the line the source view will show
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.export __drvdbg_save_code
.proc __drvdbg_save_code
@mask=r4
	jsr load_state
	pha
	jsr clear_smask

	; check if the program is stopped
	lda w_stopped
	beq @none		; not stopped -> DOS won't respond, quit
	lda w_debug
	cmp #DBG_STUB
	bne @none

	; if the editor is hidden, don't bother loading source (it's not visible)
	lda mon::windowed	; monitor maximized?
	beq @none		; yes -> done
	lda zp::editor_height
	cmp #$ff		; hidden?
	beq @none		; yes -> done

	; check if the file is already loaded
	pla
	CALL FINAL_BANK_DEBUG, dbgi::scratch_buffer
	bcc @ok
	CALLMAIN dbgi::get_filename
	bcs @ok				; file has no name: nothing is loaded
	CALLMAIN src::buffer_by_name
	bcc @ok

	; get the pages of drive code, except the zp, stack, and command pages
	CALL FINAL_BANK_DEBUG, dbgi::drive_pages
	lda @mask
	and #<~((1<<MIN_PAGE)-1)
	sta w_smask
	lda @mask+1
	sta w_smask+1
	lda @mask+2
	sta w_smask+2
	lda @mask+3
	sta w_smask+3

	; read the pages into the save area
	clc
	jsr xfer_pages
	bcc @done

	; nothing is restored if the pages couldn't all be saved
	pha
	jsr clear_smask
	pla
	sec
	bcs @done		; branch always

@none:	pla
@ok:	clc
@done:	jmp save_state
.endproc

;*******************************************************************************
; RESTORE CODE
; Writes the pages saved by SAVE CODE back to the drive
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.export __drvdbg_restore_code
.proc __drvdbg_restore_code
	jsr load_state
	sec
	jsr xfer_pages
	php
	pha
	jsr clear_smask
	pla
	plp
	jmp save_state
.endproc

;*******************************************************************************
; CLEAR SMASK
; Clears the mask of saved pages
.proc clear_smask
	lda #$00
	sta w_smask
	sta w_smask+1
	sta w_smask+2
	sta w_smask+3
	rts
.endproc

;*******************************************************************************
; XFER PAGES
; Copies the pages in w_smask (up to MAX_SAVED, lowest first) between the
; drive and the save area
; IN:
;   - .C:      clear to read the pages from the drive, set to write them back
;   - w_smask: the pages to copy
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc xfer_pages
@ptr=r6
	ror w_sdir
	jsr begin_io
	lda #MAX_SAVED
	sta w_sleft
	ldxy #saved
	stxy w_t2
	lda #$00
	sta w_spage

	; check if the page's bit is set in the mask
@page:	lda w_spage
	and #$07
	tax
	lda w_spage
	lsr
	lsr
	lsr
	tay
	lda w_smask,y
	and BIT_MASKS,x
	beq @nextpage
	lda w_sleft
	beq @done		; save area is full
	dec w_sleft
	lda #$00
	sta w_soff

	; copy the page a chunk at a time
@chunk:	bit w_sdir
	bmi @write

	; drive -> save area
	ldx w_soff
	ldy w_spage
	lda #CHUNK
	jsr read_xfer
	bcs @ret
	ldxy w_t2
	stxy @ptr
	STOREBLK xfer, @ptr, CHUNK
	jmp @next

	; save area -> drive
@write:	ldxy w_t2
	stxy @ptr
	LOADBLK @ptr, xfer, CHUNK
	ldx w_soff
	ldy w_spage
	lda #CHUNK
	jsr write_xfer
	bcs @ret

	; advance to the next chunk of the page and of the save area
@next:	lda w_t2
	clc
	adc #CHUNK
	sta w_t2
	bcc :+
	inc w_t2+1
:	lda w_soff
	clc
	adc #CHUNK
	sta w_soff
	bne @chunk

@nextpage:
	inc w_spage
	lda w_spage
	cmp #MAX_PAGE+1
	bcs @done
	jmp @page

@done:	clc
@ret:	rts
.endproc

;*******************************************************************************
; SHOW DIFF
; Shows a byte that differs from the drive code's assembled value as
; "$<drive address> <drive's value> <assembled value>"
; IN:
;   - .A: the assembled value
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc show_diff
@buf=mem::linebuffer2
	pha
	lda #'$'
	sta @buf
	ldx #$01
	lda w_vdrive+1
	jsr hex
	lda w_vdrive
	jsr hex
	lda #' '
	sta @buf+5
	inx
	ldy w_vj
	lda xfer,y
	jsr hex
	lda #' '
	sta @buf+8
	inx
	pla
	jsr hex
	lda #$00
	sta @buf+11
	jmp put_buf
.endproc

;*******************************************************************************
; SYNC RESERVE
; Reserves the stub's DOS buffer with a "#n" direct-access channel while a
; program is stopped and releases it otherwise.  Only pages $03-$07
; (buffers 0-4) are reserved.  A running program keeps the reservation
.proc sync_reserve
	lda w_running
	bne @done
	lda w_stopped
	beq @want
	lda w_debug
	cmp #DBG_STUB
	bne @none		; no reservation unless debugging with the stub
	lda w_page
	cmp #MAX_RES_PAGE+1
	bcc @want
@none:	lda #$00
@want:	cmp w_reserve
	beq @done

	pha
	jsr begin_io
	jsr release
	pla
	bcs @done		; old channel is still open
	beq @done		; no reservation wanted
	pha

	; open "#<buffer>": buffer n is at page $03+n
	;clc
	adc #'0'-MIN_PAGE
	sta xfer+1
	lda #'#'
	sta xfer
	lda #$00
	sta xfer+2
	ldxy #xfer
	lda #$f0|RESERVE_SA
	jsr drivemem::channel

	; record the reservation only if the channel opened
	pla
	bcs @done
	sta w_reserve
@done:	rts
.endproc

;*******************************************************************************
; RELEASE OLD
; Releases the "#n" channel (if any) on the device the state belonged to
; before the device changed.  The reservation is dropped from the state even
; if the old device fails to close the channel
.proc release_old
	lda w_reserve
	beq @done
	jsr begin_io
	lda drivemem::device
	pha
	lda w_device
	sta drivemem::device
	jsr release
	pla
	sta drivemem::device

	; new device has no reservation
	lda #$00
	sta w_reserve
@done:	rts
.endproc

;*******************************************************************************
; RELEASE
; Closes the "#n" channel that reserves the stub's DOS buffer (if any)
; OUT:
;   - .C: set if the channel could not be closed
.proc release
	lda w_reserve
	beq @ok
	lda #$e0|RESERVE_SA
	jsr drivemem::channel
	bcs @done		; close failed: keep w_reserve
	lda #$00
	sta w_reserve
@ok:	clc
@done:	rts
.endproc

;*******************************************************************************
; PC AT PATCH
; Finds the patch (a breakpoint or the temporary breakpoint) at the PC
; OUT:
;   - .X: index of the patch
;   - .C: set if the PC is not at a patch
.export __drvdbg_pc_at_patch
.proc __drvdbg_pc_at_patch
	ldxy w_pc
	lda #NUM_PATCHES-1
	bne find_patch		; branch always
.endproc

;*******************************************************************************
; FIND BREAKPOINT
; Finds the breakpoint (0-7) at the given address
; IN:
;   - .XY: the address in the drive's memory
; OUT:
;   - .X: the ID of the breakpoint
;   - .C: set if there is no breakpoint at the address
.export __drvdbg_find_bp
.proc __drvdbg_find_bp
	lda #MAX_BREAKPOINTS-1
	; fall through to find_patch
.endproc

;*******************************************************************************
; FIND PATCH
; Finds the patch at the given address, searching down from the given index
; IN:
;   - .A:  index of the first patch to check
;   - .XY: the address in the drive's memory
; OUT:
;   - .X: index of the patch
;   - .C: set if there is no patch at the address
.proc find_patch
	stxy w_t4
	tax
@l0:	lda w_bpflag,x
	beq @next
	lda w_bplo,x
	cmp w_t4
	bne @next
	lda w_bphi,x
	cmp w_t4+1
	beq @found
@next:	dex
	bpl @l0
	sec
	rts
@found:	clc
	rts
.endproc

;*******************************************************************************
; CONT
; Continues the stopped program in the drive until it returns.  Breakpoints
; don't stop it
; OUT:
;   - .A: ST_STOPPED or ST_EXITED, or error code on failure
;   - .C: set on error
.proc cont
	ON_ROM onerom::dbg_run
	jmp resume
.endproc

;*******************************************************************************
; TRACE
; Simulates the stopped program until it reaches a breakpoint or its exit, or
; RESTORE is pressed
; OUT:
;   - .A: ST_STOPPED or ST_EXITED, or error code on failure
;   - .C: set on error
.proc trace
	ON_ROM onerom::dbg_trace
	lda #$ff		; no target
	sta w_tdepth
	; fall through to sim_until
.endproc

;*******************************************************************************
; SIM UNTIL
; Simulates the program until it reaches the target PC with the target stack
; depth, a breakpoint (including the editor's current drive breakpoints), or
; its exit, or RESTORE is pressed
; IN:
;   - w_tpc:    the PC to stop at
;   - w_tdepth: the stack depth to stop at ($ff: none)
; OUT:
;   - .A: ST_STOPPED or ST_EXITED, or error code on failure
;   - .C: set on error
.proc sim_until
	jsr sync_source_bps

@l0:	jsr step
	bcs @ret
	cmp #ST_EXITED
	beq @exit

	; back at the target?
	ldxy w_pc
	cpx w_tpc
	bne @bp
	cpy w_tpc+1
	bne @bp
	lda w_depth
	cmp w_tdepth
	beq @stop

@bp:	jsr find_breakpoint
	bcc @stop
	lda mon::int
	beq @l0

@stop:	lda #ST_STOPPED
@exit:	clc
@ret:	rts
.endproc

;*******************************************************************************
; MOVED
; Finishes a step: the program has exited if it reached the stub's exit
; OUT:
;   - .A: ST_STOPPED or ST_EXITED
;   - .C: clear
.proc moved
	lda #ST_STOPPED
	ldx w_pc+1
	cpx w_page
	bne @ret
	ldx w_pc
	cpx #<s_exit
	bne @ret
	ldx #$00
	stx w_stopped
	lda #ST_EXITED
@ret:	clc
	rts
.endproc

;*******************************************************************************
; STEP
; Executes the instruction at the stopped program's PC.  It is simulated (see
; sim::drive_step); an instruction that accesses the drive's I/O is run in
; the stub's scratch area instead
; OUT:
;   - .A: ST_STOPPED or ST_EXITED, or error code on failure
;   - .C: set on error
.proc step
	ON_ROM onerom::dbg_step

	; the simulator's registers are PC, .A, .X, .Y, SP, and P
	ldx #State::ry-State::pc
:	lda w_pc,x
	sta sim_regs,x
	dex
	bpl :-
	lda w_launch
	sec
	sbc w_depth
	sta sim_regs+5
	lda w_rp
	sta sim_regs+6

	ldxy #sim_regs
	CALL FINAL_BANK_SIM, sim::drive_step
	bcs @fail

	; fail if the SP is outside the save area
	lda w_launch
	sec
	sbc sim_regs+5
	cmp #SAVE_SIZE+1
	bcs stack_err
	sta w_depth

	ldx #State::ry-State::pc
:	lda sim_regs,x
	sta w_pc,x
	dex
	bpl :-
	lda sim_regs+6
	sta w_rp
	jmp moved

	; I/O: run the instruction in the drive
@fail:	cmp #SIM_IO
	bne @err
	jsr fetch
	bcs @ret
	lda xfer
	cmp #OP_JMPI
	bne step_native		; run natively unless JMP (ind)
	RETURN_ERR ERR_ILLEGAL_OPCODE

@err:	cmp #$01		; .C set unless .A = 0 (BRK or JAM)
	bcs @ret
	lda #ERR_ILLEGAL_OPCODE
	sec
@ret:	rts
.endproc

;*******************************************************************************
; STACK ERR
; Returns the error for a stack position outside the save area
; IN:
;   - .A: the position (launch SP - SP)
; OUT:
;   - .A: ERR_STACK_UNDERFLOW (above the launch SP) or ERR_DRIVE_STACK_OVERFLOW
;   - .C: set
.proc stack_err
	cmp #$80
	bcs @under
	RETURN_ERR ERR_DRIVE_STACK_OVERFLOW
@under:	RETURN_ERR ERR_STACK_UNDERFLOW
.endproc

;*******************************************************************************
; SIM LOAD
; Reads a byte of drive memory for the simulator (see sim::drive_step)
; IN:
;   - .XY: the address in the drive's memory
; OUT:
;   - .A: the byte, or SIM_IO (an I/O address) or error code
;   - .C: set if the byte was not read
.export __drvdbg_sim_load
.proc __drvdbg_sim_load
	ON_ROM onerom::dbg_sim_load
	jsr sim_where
	bcs @ret
	jmp drivemem::load
@ret:	rts
.endproc

;*******************************************************************************
; SIM STORE
; Writes a byte of drive memory for the simulator (see sim::drive_step)
; IN:
;   - .A:  the byte to write
;   - .XY: the address in the drive's memory
; OUT:
;   - .A: SIM_IO (an I/O address) or error code on failure
;   - .C: set if the byte was not written
.export __drvdbg_sim_store
.proc __drvdbg_sim_store
	pha
	ON_ROM onerom::dbg_sim_store
	jsr sim_where
	bcs @err
	pla
	jmp drivemem::store

@err:	tax
	pla
	txa
	rts
.endproc

;*******************************************************************************
; SIM WHERE
; Maps an address of drive memory for the simulator.  While the program is
; stopped, its stack ($0100 + launch SP and below) is in the stub's save area
; IN:
;   - .XY: the address in the drive's memory
; OUT:
;   - .XY: the address to access
;   - .A:  SIM_IO or error code (if the address can't be accessed)
;   - .C:  set if the address can't be accessed
.proc sim_where
	cpy #IO_LO
	bcc @mem
	cpy #IO_HI
	bcs @mem
	lda #SIM_IO
	sec
	rts

@mem:	cpy #$01
	bne @ok

	; the stack: save area index = launch SP - address
	stx w_t1
	lda w_launch
	sec
	sbc w_t1
	cmp #SAVE_SIZE
	bcs stack_err
	adc #SAVE_START		; .C is clear
	tax
	ldy w_page
@ok:	clc
	rts
.endproc

;*******************************************************************************
; STEP NATIVE
; Runs the instruction in xfer from the stub's scratch area
; OUT:
;   - .A: ST_STOPPED, or error code on failure
;   - .C: set on error
.proc step_native
	jsr insn_len
	sta w_t1

	; copy the instruction to the scratch area, padded with NOP's
	ldx #$00
@l0:	lda #OP_NOP
	cpx w_t1
	bcs :+
	lda xfer,x
:	sta w_scratch,x
	inx
	cpx #$03
	bcc @l0

	; save PC of the instruction in w_t2 and the PC after it in w_t4
	ldxy w_pc
	stxy w_t2
	lda w_pc
	clc
	adc w_t1
	sta w_t4
	lda w_pc+1
	adc #$00
	sta w_t4+1

	; run the scratch area; it traps back to the stub
	lda #<s_scratch
	sta w_pc
	lda w_page
	sta w_pc+1
	jsr resume_now
	bcs @fail

	ldxy w_t4
	stxy w_pc
	lda #ST_STOPPED
	rts

	; a program that is still stopped stays at the instruction
@fail:	ldx w_stopped
	beq @ret
	ldx w_t2
	stx w_pc
	ldx w_t2+1
	stx w_pc+1
@ret:	rts
.endproc

;*******************************************************************************
; INSN LEN
; Returns the length of the instruction in xfer (not one that changes the PC)
; OUT:
;   - .A: the length of the instruction
.export __drvdbg_insn_len
.proc __drvdbg_insn_len
	lda xfer
	lsr
	lsr
	and #$07
	sta w_t1
	lda xfer
	and #$03
	asl
	asl
	asl
	ora w_t1
	tax
	lda lengths,x
	rts
.endproc

;*******************************************************************************
; READ RET
; Reads the address an RTS would return to from the top of the stack image
; OUT:
;   - .XY: the return address
;   - .A:  error code on failure
;   - .C:  set on error
.proc read_ret
	lda w_depth
	cmp #$02
	bcc @under

	; save area: [depth-2] = address hi, [depth-1] = address lo
	;sec
	adc #SAVE_START-3	; SAVE_START + depth - 2
	tax
	ldy w_page
	lda #$02
	jsr read_xfer
	bcs @ret

	; the RTS returns to the address + 1
	ldx xfer+1
	ldy xfer
	inx
	bne @ok
	iny
@ok:	clc
@ret:	rts
@under:	RETURN_ERR ERR_STACK_UNDERFLOW
.endproc

;*******************************************************************************
; READ XFER
; Reads a block of drive memory into xfer
; IN:
;   - .XY: the address in the drive's memory
;   - .A:  the number of bytes to read
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.export __drvdbg_read_xfer
.proc __drvdbg_read_xfer
	pha
	lda #<xfer
	sta r0
	lda #>xfer
	sta r0+1
	pla
	jmp drivemem::read
.endproc

;*******************************************************************************
; FETCH
; Reads the 3 bytes at the stopped program's PC into xfer
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.export __drvdbg_fetch
.proc __drvdbg_fetch
	ldxy w_pc
	; fall through to read3
.endproc

;*******************************************************************************
; READ3
; Reads 3 bytes of drive memory into xfer a byte at a time (through the
; drive memory cache)
; IN:
;   - .XY: the address in the drive's memory
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc read3
	stxy w_t4
	ldx #$02
@l0:	stx w_t1
	txa
	clc
	adc w_t4
	tax
	lda w_t4+1
	adc #$00
	tay
	jsr drivemem::load
	bcs @ret
	ldx w_t1
	sta xfer,x
	dex
	bpl @l0
@ret:	rts
.endproc

;*******************************************************************************
; WRITE XFER
; Writes the start of xfer to drive memory
; IN:
;   - .XY: the address in the drive's memory
;   - .A:  the number of bytes to write
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.export __drvdbg_write_xfer
.proc __drvdbg_write_xfer
	pha
	lda #<xfer
	sta r0
	lda #>xfer
	sta r0+1
	pla
	jmp drivemem::write
.endproc

;*******************************************************************************
; RESUME
; Runs the program from the registers in the work area until the stub
; returns to DOS, then reads back its state (see WAIT STOP).  The program
; keeps its stopped state if its registers couldn't be written
; OUT:
;   - .A: ST_STOPPED, ST_EXITED, or ST_RUNNING (interrupted), or error code
;   - .C: set on error
.proc resume
	; mark program as not stopped
	lda w_stopped
	pha
	lda #$00
	sta w_stopped
	jsr commit

	; write PC, registers, depth, and the scratch area
	ldxy #w_pc
	stxy r0
	ldx #<s_pc
	ldy w_page
	lda #State::scratch+3-State::pc
	jsr drivemem::write
	tax
	pla
	bcc @exec

	; restore stopped state and return the error
	sta w_stopped
	txa
	rts

@exec:	ldx #<s_resume
	ldy w_page
	jsr drivemem::exec
	bcs @ret

	; mark bus busy and program running
	lda #$01
	sta drivemem::busy
	sta w_running
	jmp wait_stop
@ret:	rts
.endproc

;*******************************************************************************
; RESUME NOW
; Runs code that returns to the DOS at once (see RESUME) and waits for it to
; return.  RESTORE doesn't end the wait
; OUT:
;   - .A: ST_STOPPED or ST_EXITED, or error code on failure
;   - .C: set on error
.proc resume_now
	jsr resume
@l0:	bcs @ret
	cmp #ST_RUNNING
	bne @ok
	jsr wait_poll
	jmp @l0
@ok:	clc
@ret:	rts
.endproc

;*******************************************************************************
; WAIT STOP
; Waits for the running program to return to the DOS (stop or exit), then
; reads back its state.  RESTORE ends the wait with the program running.  A
; drive reset while waiting loses the program (ERR_DEBUGGER_NOT_INSTALLED)
; OUT:
;   - .A: ST_STOPPED, ST_EXITED, or ST_RUNNING (interrupted), or error code
;   - .C: set on error
.proc wait_stop
	lda #$00
	sta w_waited

	; fall through to wait_poll
.endproc

;*******************************************************************************
; WAIT POLL
; Waits for the running program like WAIT STOP.  Afterwards, verifies the
; stub's signature if w_waited is !0 or the first poll failed
; IN:
;   - w_waited: !0 if the drive may have been reset since the program started
; OUT:
;   - .A: ST_STOPPED, ST_EXITED, or ST_RUNNING (interrupted), or error code
;   - .C: set on error
.proc wait_poll
	; poll until the program returns to the DOS or RESTORE is pressed
@l0:	jsr drivemem::poll
	bcc @check
	inc w_waited
	lda mon::int
	beq @l0
	lda #ST_RUNNING
	clc
	rts

@check:	; after a long wait, check that the stub is still in drive memory
	lda w_waited
	beq @read
	jsr ensure_stub
	bcs @ret

@read:	lda #$00
	sta w_running
	ldxy #w_rstate
	stxy r0
	ldx #<s_state
	ldy w_page
	lda #State::launch+1-State::rstate
	jsr drivemem::read
	bcs @ret

	; the stub reports the SP: depth = launch SP - SP
	lda w_launch
	sec
	sbc w_depth
	sta w_depth
	cmp #SAVE_SIZE+1
	bcs @overflow

	; PC = return address of the JSR to s_stop - 2
	lda w_pc
	sec
	sbc #$02
	sta w_pc
	bcs :+
	dec w_pc+1

	; a stop at s_exit means the program returned from its top level
:	ldxy w_pc
	jsr is_exit
	lda #ST_EXITED
	bcs @ok
	lda #ST_STOPPED
	sta w_stopped
@ok:	clc
@ret:	rts
@overflow:
	RETURN_ERR ERR_DRIVE_STACK_OVERFLOW
.endproc

;*******************************************************************************
; IS EXIT
; Checks if an address is where a program returning from its top level goes
; (the stub's exit)
; IN:
;   - .XY: the address in the drive's memory
; OUT:
;   - .XY: unchanged
;   - .C:  set if the address is the exit
.proc is_exit
	cpy w_page
	bne @no
	cpx #<s_exit
	beq @yes
@no:	clc
	rts
@yes:	sec
	rts
.endproc

;*******************************************************************************
; BEGIN IO
; Prepares the serial bus for drive access (see mon::begin_io)
.export __drvdbg_begin_io
.proc __drvdbg_begin_io
	JUMP FINAL_BANK_MONITOR, mon::begin_io
.endproc

;*******************************************************************************
; PREP
; Checks that a program is stopped and makes sure the stub is in the drive's
; memory
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc prep
	jsr require_stopped
	bcs @ret
	ON_ROM onerom::dbg_prep
	jmp ensure_stub
@ret:	rts
.endproc

;*******************************************************************************
; ENSURE STUB
; Makes sure the stub is in the drive's memory, uploading it if needed
; OUT:
;   - .A: error code on failure
;   - .C: set on error (the stub was lost while a program was stopped or
;         running)
.proc ensure_stub
	jsr begin_io

	; check for the stub's signature
	lda w_loaded
	cmp w_page
	bne @lost
	jsr check_sig
	bcs @ret
	beq @ret		; .C clear

@lost:	; stub signature is missing
	jsr upload
	bcs @ret
	lda w_stopped
	ora w_running
	beq @ret
	lda #$00
	sta w_stopped
	sta w_running
	RETURN_ERR ERR_DEBUGGER_NOT_INSTALLED
@ret:	rts
.endproc

;*******************************************************************************
; UPLOAD
; Relocates the stub to its page and writes it to the drive's memory.  The
; signature is written last and read back
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc upload
	lda w_page
	jsr check_page
	bcc @copy
	rts

@copy:	ldx #$00
:	lda stub_image,x
	sta xfer,x
	inx
	cpx #STUB_LEN
	bne :-

	; set the high byte of each reference to the page ($00 as assembled)
	lda w_page
	ldx #num_relocs-1
:	ldy relocs,x
	sta xfer,y
	dex
	bpl :-

	; replace s_swap with an RTS on a 1581
	jsr is_1581
	bcs @ret
	bne :+
	lda #OP_RTS
	sta xfer+s_swap
:

	; write everything after the signature in chunks
	lda #<s_state
	sta w_t1
@l0:	lda w_t1
	clc
	adc #<xfer
	sta r0
	lda #>xfer
	adc #$00
	sta r0+1
	lda #STUB_LEN
	sec
	sbc w_t1
	cmp #CHUNK
	bcc :+
	lda #CHUNK
:	sta w_t0
	ldx w_t1
	ldy w_page
	jsr drivemem::write
	bcs @ret
	lda w_t0
	;clc
	adc w_t1
	sta w_t1
	cmp #STUB_LEN
	bcc @l0

	; write the signature
	ldxy #xfer
	stxy r0
	ldx #<s_sig
	ldy w_page
	lda #$02
	jsr drivemem::write
	bcs @ret

	; fail if the signature doesn't read back
	jsr check_sig
	bcs @ret
	bne @bad
	lda w_page
	sta w_loaded
	;clc
@ret:	rts
@bad:	RETURN_ERR ERR_DEBUGGER_NOT_INSTALLED
.endproc

;*******************************************************************************
; CHECK SIG
; Checks for the stub's signature at the start of its page
; OUT:
;   - .A: error code on failure
;   - .C: set on error
;   - .Z: set if the signature is in the page (if .C is clear)
.proc check_sig
	ldx #<s_sig
	ldy w_page
	lda #$02
	jsr read_xfer
	bcs @ret
	lda xfer
	eor #STUB_SIG0
	bne @ret
	lda xfer+1
	eor #STUB_SIG1
@ret:	rts
.endproc

;*******************************************************************************
; CHECK PAGE
; Checks that a page can hold the stub: pages above MAX_PAGE_2K are RAM only
; on the 1581
; IN:
;   - .A: the page
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc check_page
	cmp #MAX_PAGE_2K+1
	bcc @ok
	jsr begin_io
	jsr is_1581
	bcs @ret
	bne @range
@ok:	clc
@ret:	rts
@range:	RETURN_ERR ERR_OUT_OF_RANGE
.endproc

;*******************************************************************************
; IS 1581
; Checks if the drive is a 1581 (its reset vector is below $c000)
; OUT:
;   - .A: error code on failure
;   - .C: set on error
;   - .Z: set if the drive is a 1581 (if .C is clear)
.proc is_1581
	ldxy #$fffd
	jsr drivemem::load
	bcs @ret
	and #$40
@ret:	rts
.endproc

;*******************************************************************************
; REPORT
; Shows the result of running or stepping the program.  An error is returned
; as is
; IN:
;   - .A: ST_STOPPED, ST_EXITED, or ST_RUNNING, or error code
;   - .C: set if .A is an error code
; OUT:
;   - .A:  error code on failure, else !0 if the stop should be shown
;   - .XY: the PC (if a stop should be shown)
;   - .C:  set on error
.export __drvdbg_report
.proc __drvdbg_report
	bcs @ret
	ldxy #str_running
	cmp #ST_RUNNING
	beq @msg
	cmp #ST_EXITED
	bne @stop
	ldxy #str_exited
@msg:	jsr print
	bcs @ret
	lda #$00
	rts

@stop:	jsr print_regs
	bcs @ret
	ldxy w_pc
	lda #$01
@ret:	rts
.endproc

;*******************************************************************************
; PRINT REGS
; Prints the stopped program's registers
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc print_regs
@buf=mem::linebuffer2+$30
	ldx #REGS_LEN-1
	lda #' '
:	sta @buf,x
	dex
	bpl :-
	lda #$00
	sta @buf+REGS_LEN

	; "pppp aa xx yy ss nv-bdizc"
	ldx #$30
	lda w_pc+1
	jsr hex
	lda w_pc
	jsr hex
	inx
	lda w_ra
	jsr hex
	inx
	lda w_rx
	jsr hex
	inx
	lda w_ry
	jsr hex

	; SP = launch SP - depth
	inx
	lda w_launch
	sec
	sbc w_depth
	jsr hex

	; flags (bit 5 is not shown)
	lda w_rp
	sta w_t1
	ldx #$00
@l0:	asl w_t1
	lda #'0'
	adc #$00
	cpx #$02
	beq :+
	sta @buf+17,x
:	inx
	cpx #$08
	bcc @l0

.if ::LINESIZE < ::REGS_LEN
	; print as 4 lines: register header, registers, flag header, flags
	ldxy #str_regs
	lda #16
	jsr print_part
	bcs @ret
	lda #$00
	sta @buf+16
	ldxy #@buf
	CALL FINAL_BANK_MONITOR, mon::puts
	bcs @ret
	ldxy #str_regs+17
	lda #8
	jsr print_part
	bcs @ret
	ldxy #@buf+17
	JUMP FINAL_BANK_MONITOR, mon::puts
.else
	ldxy #str_regs
	jsr print
	bcs @ret
	ldxy #@buf
	JUMP FINAL_BANK_MONITOR, mon::puts
.endif
@ret:	rts
.endproc

;*******************************************************************************
; HEX
; Writes the hex representation of a byte to mem::linebuffer2
; IN:
;   - .A: the byte
;   - .X: offset in mem::linebuffer2 to write to
; OUT:
;   - .X: offset after the 2 characters written
.proc hex
	stx w_t2
	jsr hextostr
	tya
	ldy w_t2
	sta mem::linebuffer2,y
	txa
	sta mem::linebuffer2+1,y
	iny
	iny
	tya
	tax
	rts
.endproc

inline_proc hextostr, util::hextostr

;*******************************************************************************
; PRINT
; Prints a string from this bank
; IN:
;   - .XY: the 0-terminated string
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc print
	lda #LINESIZE
	; fall through to print_part
.endproc

;*******************************************************************************
; PRINT PART
; Prints up to .A characters of a string from this bank
; IN:
;   - .XY: the 0-terminated string
;   - .A:  the most characters to print
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc print_part
@src=r0
	stxy @src
	sta w_t1
	ldy #$00
@l0:	cpy w_t1
	bcs @done
	lda (@src),y
	beq @done
	sta mem::linebuffer2,y
	iny
	bne @l0

@done:	lda #$00
	sta mem::linebuffer2,y

	; fall through to put_buf
.endproc

;*******************************************************************************
; PUT BUF
; Prints the line in mem::linebuffer2
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc put_buf
	ldxy #mem::linebuffer2
	JUMP FINAL_BANK_MONITOR, mon::puts
.endproc

;*******************************************************************************
str_regs:   .byte " pc  a  x  y  sp nv-bdizc",0
str_exited: .byte "program exited",0
str_vok:    .byte "verify ok",0
str_vnone:  .byte "no drive code to verify",0
str_vmany:  .byte "too many differences",0
str_running: .byte "program running",0
str_debug:
str_d_off:  .byte "debug "
str_off:    .byte "off",0
str_d_ram:  .byte "debug "
str_ram:    .byte "ram",0
.ifdef onerom
str_d_rom:  .byte "debug "
str_rom:    .byte "rom",0
.endif
str_on:     .byte "on",0

;*******************************************************************************
; MODE NAMES
; Offsets in str_debug of "debug <mode>", by DBG_* mode
mode_names: .byte str_d_off-str_debug, str_d_ram-str_debug
.ifdef onerom
	    .byte str_d_rom-str_debug
.endif

;*******************************************************************************
; MODE WORDS
; Offsets in str_debug of the arguments to "debug" ("off" first)
mode_words: .byte str_off-str_debug, str_on-str_debug
num_modes = *-mode_words

;*******************************************************************************
; LENGTHS
; Instruction lengths by opcode bits 1-0 (row) and 4-2 (column).  Entries
; for opcodes that change the PC (BRK, JSR, RTI, RTS, JMP, branches) and
; JAMs are unused
lengths:
.byte 2, 2, 1, 3, 2, 2, 1, 3	; xxxxxx00
.byte 2, 2, 2, 3, 2, 2, 3, 3	; xxxxxx01
.byte 2, 2, 1, 3, 1, 2, 1, 3	; xxxxxx10
.byte 2, 2, 2, 3, 2, 2, 3, 3	; xxxxxx11

;*******************************************************************************
; COMMANDS
; Addresses (minus 1) of the command handlers, by command ID
.linecont +
.define command_vectors cmd_go-1, cmd_regs-1, cmd_step-1, cmd_next-1, \
	cmd_out-1, cmd_list-1, cmd_add-1, cmd_remove-1, cmd_verify-1, \
	cmd_debug-1, cmd_trace-1, cmd_page-1
.linecont -
commandslo: .lobytes command_vectors
commandshi: .hibytes command_vectors
num_commands = *-commandshi
.assert num_commands = DRV_CMD_PAGE+1, error, "see DRV_CMD_* in drvdbg.inc"
