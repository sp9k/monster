;*******************************************************************************
; UDGEDIT.ASM
; soft4x8 canvas support for the UDG editor (see udgedit.asm).
; The canvas is drawn directly into the bitmap, so no setup is needed.
;*******************************************************************************

.segment "UDGEDIT"

;*******************************************************************************
; MODE ON
; Prepares the UDG editor's canvas area for display
.export __udg_mode_on
.proc __udg_mode_on
	rts
.endproc

;*******************************************************************************
; MODE OFF
; Restores the display after the UDG editor exits
.export __udg_mode_off
__udg_mode_off = __udg_mode_on
