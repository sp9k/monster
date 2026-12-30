;*******************************************************************************
; DRVDBGSTATE.INC
; The drive debugger's state and the constants used in the default drive
; debugger (drvdbg.asm) and the optional OneROM debugger (onerom/drvdbg.asm).
; Private to the drive debugger: other modules use drvdbg.inc.  Needs
; memory.inc
;*******************************************************************************

.ifndef DRVDBGSTATE_INC
DRVDBGSTATE_INC = 1

;*******************************************************************************
; CONSTANTS
; program states
ST_RUNNING  = $00
ST_STOPPED  = $01
ST_EXITED   = $02

MAX_BREAKPOINTS = 8
TEMP_BP         = MAX_BREAKPOINTS	; n/zo breakpoint (ROM monitor only)
NUM_PATCHES     = MAX_BREAKPOINTS+1

; debugging modes (State::debug)
DBG_OFF  = $00
DBG_STUB = $01			; debugger in drive RAM
DBG_ROM  = $02			; drive ROM monitor (OneROM builds only)

ROM_PAGE = $80			; first page of drive ROM (15xx drives)
IO_LO    = $18			; I/O (and unmapped) pages: $1800-$7fff
IO_HI    = $80			; first page past I/O

; breakpoint flags (State::bpflag)
BP_USED      = $01
BP_SOURCE    = $02		; taken from an editor (file/line) breakpoint
BP_INSTALLED = $80		; BRK planted in drive (ROM monitor only)

OP_BRK   = $00
OP_JSR   = $20
OP_RTS   = $60
OP_JMPI  = $6c
OP_NOP   = $ea

.ifdef onerom
.include "onerom/dbgstate.inc"
.endif

;*******************************************************************************
; STATE
; Everything the debugger keeps between commands.  The persistent copy lives
; in DRVDBG_VARS (not always addressable); a command works on a copy in the
; "work" scratch area
.struct State
	magic   .word
	page    .byte		; page to install debugger to
	device  .byte		; device the state belongs to
	reserve .byte		; page reserved with a "#n" channel (0=none)
	debug   .byte		; DBG_* debugging mode
	; everything after this is cleared when the device changes
	loaded  .byte		; page the debugger is uploaded to (0=none)
	stopped .byte		; !0 if a program is stopped
	running .byte		; !0 if a program runs natively after RESTORE
.ifdef onerom
	rom     .tag RomState	; ROM monitor backend (see onerom/drvdbg.asm)
.endif

	; mirror of the debugger's state in drive (offsets $02-$0d of its page)
	rstate  .byte		; ST_* state of the program
	pc      .word
	ra      .byte		; A
	rx      .byte		; X
	ry      .byte		; Y
	rp      .byte		; P
	depth   .byte		; bytes of the program's stack in the save area
	launch  .byte		; DOS's SP when the debugger was entered
	scratch .res 3		; I/O instruction to run natively

	; breakpoints 0-7, then the temporary breakpoint (ROM monitor only)
	bplo    .res ::NUM_PATCHES
	bphi    .res ::NUM_PATCHES
	bpflag  .res ::NUM_PATCHES

	; transient values (not meaningful between commands)
	cmd     .byte
	arg     .word
	tpc     .word		; PC to simulate until
	tdepth  .byte		; stack depth to simulate until ($ff: none)
	waited  .byte		; !0 if the drive didn't answer the first poll
	t0      .byte
	t1      .byte
	t2      .word
	t4      .word

	; verify: the fragment being compared (FRAG_SIZE bytes, in Frag order)
	vdrive  .word		; drive address of the next byte
	vhost   .word		; host address of the next byte
	vleft   .word		; bytes left to compare
	vcount  .byte		; fragments in the table
	vfrag   .byte		; index of the fragment
	vn      .byte		; bytes in the chunk read from the drive
	vj      .byte		; index of the next byte in the chunk
	vdiffs  .byte		; differences found

	; drive code saved around a file load (see drvdbg::save_code)
	smask   .dword		; saved pages (bits as in dbgi::drive_pages)
	sdir    .byte		; bit 7 set: write saved pages back to drive
	spage   .byte		; page being transferred
	soff    .byte		; offset of the chunk in the page
	sleft   .byte		; pages that can still be transferred
.endstruct

; scratch RAM visible to the debugger's bank (see mem::spare)
work = mem::spare+$380		; working copy of the state
xfer = mem::spare+$200		; transfer buffer for drive (256 bytes)
sim_regs = work-7		; simulator's registers (PC, A, X, Y, SP, P)

w_magic   = work+State::magic
w_page    = work+State::page
w_device  = work+State::device
w_reserve = work+State::reserve
w_debug   = work+State::debug
w_loaded  = work+State::loaded
w_stopped = work+State::stopped
w_running = work+State::running
w_rstate  = work+State::rstate
w_pc      = work+State::pc
w_ra      = work+State::ra
w_rx      = work+State::rx
w_ry      = work+State::ry
w_rp      = work+State::rp
w_depth   = work+State::depth
w_launch  = work+State::launch
w_scratch = work+State::scratch
w_bplo    = work+State::bplo
w_bphi    = work+State::bphi
w_bpflag  = work+State::bpflag
w_cmd     = work+State::cmd
w_arg     = work+State::arg
w_tpc     = work+State::tpc
w_tdepth  = work+State::tdepth
w_waited  = work+State::waited
w_t0      = work+State::t0
w_t1      = work+State::t1
w_t2      = work+State::t2
w_t4      = work+State::t4
w_vdrive  = work+State::vdrive
w_vhost   = work+State::vhost
w_vleft   = work+State::vleft
w_vcount  = work+State::vcount
w_vfrag   = work+State::vfrag
w_vn      = work+State::vn
w_vj      = work+State::vj
w_vdiffs  = work+State::vdiffs
w_smask   = work+State::smask
w_sdir    = work+State::sdir
w_spage   = work+State::spage
w_soff    = work+State::soff
w_sleft   = work+State::sleft

;*******************************************************************************
; SHARED PROCEDURES
; Procedures of drvdbg.asm that the ROM monitor backend also uses.  They
; reside in FINAL_BANK_DRVDBG (the backend's bank)
.ifndef DRVDBG_IMPL
.import __drvdbg_begin_io
.import __drvdbg_commit
.import __drvdbg_fetch
.import __drvdbg_go_cont
.import __drvdbg_find_bp
.import __drvdbg_insn_len
.import __drvdbg_pc_at_patch
.import __drvdbg_read_xfer
.import __drvdbg_report
.import __drvdbg_sync_source_bps
.import __drvdbg_write_xfer
.endif

.scope dd
	begin_io         = __drvdbg_begin_io
	commit           = __drvdbg_commit
	fetch            = __drvdbg_fetch
	go_cont          = __drvdbg_go_cont
	find_bp          = __drvdbg_find_bp
	insn_len         = __drvdbg_insn_len
	pc_at_patch      = __drvdbg_pc_at_patch
	read_xfer        = __drvdbg_read_xfer
	report           = __drvdbg_report
	sync_source_bps  = __drvdbg_sync_source_bps
	write_xfer       = __drvdbg_write_xfer
.endscope

.endif
