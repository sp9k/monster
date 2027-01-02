;*******************************************************************************
; BSP.ASM
; This file contains C64-specific helpers for things like debugging/tracing
;*******************************************************************************

.include "markers.inc"
.include "sidplay.inc"
.include "chips.inc"
.include "../macros.inc"
.include "../sim6502.inc"
.include "nmi.inc"
.include "reu.inc"

.export stop_tracing

.DATA
; Stop tracing state/NMI
; This NMI is installed programatically and catches the RESTORE key as a
; signal to stop a trace
; These values must be between PRORGAM_STACK_START and $100
STOP_TRACING_NMI = PROGRAM_STACK_START+1
stop_tracing     = STOP_TRACING_NMI+4	; sizeof(inc stop_tracing)+sizeof(rti)

.export PROGRAM_STACK_START
PROGRAM_STACK_START = $1e0

.segment "SHAREBSS"
; the NMI vector that install_tracer took over, put back by uninstall_tracer
saved_nmi: .res 2

.CODE

;*******************************************************************************
; INSTALL TRACER
; Installs a routine to catch
.export __bsp_install_tracer
.proc __bsp_install_tracer
	jsr __sid_stop

	; remember whose NMI handler we are displacing.  Read it from $0318,
	; not $fffa: writes to $fffa always land in RAM but reads there see
	; the KERNAL ROM whenever it is banked in.  install writes both
	; vectors from the same value, so $0318 is the reliable copy
	lda $0318
	sta saved_nmi
	lda $0319
	sta saved_nmi+1

	; disable NMIs
	jsr nmi::disable
	lda #$7f
	sta $dc0e

	lda #$00
	sta stop_tracing

	; write the following ISR:
	;	inc stop_tracing
	;	rti
	lda #$ee		; INC abs
	sta STOP_TRACING_NMI
	lda #<stop_tracing
	sta STOP_TRACING_NMI+1
	lda #>stop_tracing
	sta STOP_TRACING_NMI+2
	lda #$40		; RTI
	sta STOP_TRACING_NMI+3
	ldxy #STOP_TRACING_NMI
	stxy $fffa
	stxy $0318

	rts
.endproc

;*******************************************************************************
; UNINSTALL TRACER
; Puts back the NMI handler that install_tracer displaced.  This MUST be
; called when a trace ends: the trace NMI is only meaningful while tracing,
; and leaving it installed silently breaks the caller's own RESTORE handling
; for the rest of the session.
; Preserves .A and the flags so it can be called on a trace's exit path
.export __bsp_uninstall_tracer
.proc __bsp_uninstall_tracer
	php
	pha
	lda saved_nmi
	sta $fffa
	sta $0318
	lda saved_nmi+1
	sta $fffb
	sta $0319
	pla
	plp
	rts
.endproc

;*******************************************************************************
; RESTORE DEBUG STATE
; Restores the RAM saved by SAVE DEBUG RAM and the debugger's visible state
.export __bsp_restore_debug_state
.proc __bsp_restore_debug_state
	jsr setup_debug_ram
	jsr reu::load_delayed
	jmp __bsp_restore_debug_visual
.endproc

;*******************************************************************************
; SAVE DEBUG STATE
; Saves the debugger's visible state (screen, VIC-II registers and color)
.export __bsp_save_debug_state
__bsp_save_debug_state = __bsp_save_debug_visual

;*******************************************************************************
; SAVE DEBUG RAM
; Saves all of Monster's RAM ($0800-$ffff) and the debugger's visible state
; for a native run of the user program
.export __bsp_save_debug_ram
.proc __bsp_save_debug_ram
	jsr __sid_stop
	jsr setup_debug_ram
	jsr reu::store_delayed
	jmp __bsp_save_debug_visual
.endproc

;*******************************************************************************
; SETUP DEBUG RAM
; Sets the REU transfer registers for Monster's RAM backup ($0800-$ffff)
.proc setup_debug_ram
	ldxy #$0800
	stxy reu::c64addr
	stxy reu::reuaddr
	lda #^REU_BACKUP_ADDR
	sta reu::reuaddr+2
	ldxy #$10000-$800
	stxy reu::txlen
	rts
.endproc

;*******************************************************************************
; RESTORE PROG STATE
.export __bsp_restore_prog_state
.proc __bsp_restore_prog_state
	; just restore everything
	; TODO: don't be lazy
	ldxy #$0800
	stxy reu::c64addr
	stxy reu::reuaddr
	lda #^REU_VMEM_ADDR
	sta reu::reuaddr+2

	ldxy #$10000-$800
	stxy reu::txlen
	jsr reu::load_delayed
	jmp __bsp_restore_prog_visual
.endproc

;*******************************************************************************
; SAVE DEBUG VISUAL
.export __bsp_save_debug_visual
.proc __bsp_save_debug_visual
	; save the screen
	ldxy #$0400
	stxy reu::c64addr
	stxy reu::reuaddr
	stxy reu::txlen
	lda #^REU_BACKUP_ADDR
	sta reu::reuaddr+2
	jsr reu::store

	; save the VIC-II registers and color memory
	ldxy #$d000
	stxy reu::c64addr
	stxy reu::reuaddr
	lda #^REU_BACKUP_IO
	sta reu::reuaddr+2
	ldxy #$be8
	stxy reu::txlen
	jmp reu::store
.endproc

;*******************************************************************************
; RESTORE DEBUG VISUAL
.export __bsp_restore_debug_visual
.proc __bsp_restore_debug_visual
	; show side border markers again
	lda #$00
	sta markers::suspend+MARKERS_TRACE

	; load the screen
	ldxy #$0400
	stxy reu::c64addr
	stxy reu::reuaddr
	stxy reu::txlen
	lda #^REU_BACKUP_ADDR
	sta reu::reuaddr+2
	jsr reu::load

	lda #^REU_BACKUP_IO
	jmp restore_visual_io
.endproc

;*******************************************************************************
; SAVE PROG VISUAL
.export __bsp_save_prog_visual
.proc __bsp_save_prog_visual
	jsr __chips_invalidate
	ldxy #$0400
	stxy reu::c64addr
	stxy reu::reuaddr
	lda #^REU_VMEM_ADDR
	sta reu::reuaddr+2
	ldxy #$400
	stxy reu::txlen
	jsr reu::store

	; save the VIC-II registers and color memory
	ldxy #$d000
	stxy reu::c64addr
	stxy reu::reuaddr
	lda #^REU_VMEM_IO
	sta reu::reuaddr+2
	ldxy #$be8
	stxy reu::txlen
	jsr reu::store
	jmp __chips_capture
.endproc

;*******************************************************************************
; RESTORE PROG VISUAL
.export __bsp_restore_prog_visual
.proc __bsp_restore_prog_visual
	; hide side border markers
	lda #$01
	sta markers::suspend+MARKERS_TRACE

	; load the character data for the screen
	ldxy #$0400
	stxy reu::c64addr
	stxy reu::reuaddr
	lda #^REU_VMEM_ADDR
	sta reu::reuaddr+2
	ldxy #$0400
	stxy reu::txlen
	jsr reu::load

	lda #^REU_VMEM_IO
	jmp restore_visual_io
.endproc

;*******************************************************************************
; trace helpers run only in the MAIN context, stored beneath KERNAL
.segment "DEBUGGER"

;*******************************************************************************
; TRACE SHOW
; Saves the debugger's visible state and replaces it with the user program's
; (screen, VIC-II registers and color memory) for the duration of a trace
.export __bsp_trace_show
.proc __bsp_trace_show
	jsr __chips_flush	; sync simulated VIC-II registers to the REU copy
	jsr __bsp_save_debug_visual
	jmp __bsp_restore_prog_visual
.endproc

;*******************************************************************************
; TRACE STORE
; Mirrors a simulated store to real hardware while tracing so that the
; user program's screen RAM ($0400-$07ff), VIC-II registers and color memory
; are updated too
; IN:
;  - .XY: the virtual address stored to
;  - .A:  the byte stored
; OUT:
;  - .A: the byte stored
;  - .X: unaffected
;  - .Y: unaffected
.export __bsp_trace_store
.proc __bsp_trace_store
	sta @val
	lda sim::tracing
	beq @done

	stx @dst
	sty @dst+1
	cpy #>$0400
	bcc @done
	cpy #>$0800
	bcc @store		; screen RAM
	cpy #>$d000
	bcc @done
	bne @color

	; VIC-II registers ($d000-$d02e), except IRQ flag/enable
	cpx #$2f
	bcs @done
	cpx #$19
	beq @done
	cpx #$1a
	beq @done
	bne @io

@color:	cpy #>$d800
	bcc @done
	cpy #>$dc00
	bcs @done

	; check that the user's I/O is mapped
@io:	ldy #>$d000
	jsr __chips_mapped
	ldy @dst+1
	bcc @done

	; bank in I/O, keeping RAM beneath KERNAL visible
@store:	php
	sei
	lda $01
	pha
	lda #$35
	sta $01
	lda @val
@dst=*+1
	sta $ffff
	pla
	sta $01
	plp

@done:	lda @val
	rts

@val:	.byte 0
.endproc

.CODE

;*******************************************************************************
; RESTORE VISUAL IO
; Restores the virtual VIC-II I/O range+colormap ($d000-$d040) and ($d400-$dbe8)
.proc restore_visual_io
	sta reu::reuaddr+2
	ldxy #$d000
	stxy reu::c64addr
	stxy reu::reuaddr
	ldxy #$40
	stxy reu::txlen
	jsr reu::load

	; restore $d400-$dbe8
	ldxy #$d400
	stxy reu::c64addr
	stxy reu::reuaddr
	ldxy #$7e8
	stxy reu::txlen
	jmp reu::load
.endproc

;*******************************************************************************
; SAVE PROG STATE
; Saves memory clobbered by the debugger (screen, I/O registers and color)
.export __bsp_save_prog_state
.proc __bsp_save_prog_state
	ldxy #$0800
	stxy reu::c64addr
	stxy reu::reuaddr
	lda #^REU_VMEM_ADDR
	sta reu::reuaddr+2

	ldxy #$10000-$800
	stxy reu::txlen
	jsr reu::store_delayed

	jmp __bsp_save_prog_visual
.endproc
