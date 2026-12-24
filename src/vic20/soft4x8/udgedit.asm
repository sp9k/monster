;*******************************************************************************
; UDGEDIT.ASM
; soft4x8 canvas support for the UDG editor (see vic20/udgedit.asm).
; The canvas is drawn directly into the bitmap, so no setup is needed.
;*******************************************************************************

.segment "UDGEDIT"

;*******************************************************************************
; CANVAS ON
; Prepares the UDG editor's canvas area for display
.export __udg_canvas_on
.proc __udg_canvas_on
	rts
.endproc

;*******************************************************************************
; CANVAS OFF
; Restores the display after the UDG editor exits
.export __udg_canvas_off
__udg_canvas_off = __udg_canvas_on
