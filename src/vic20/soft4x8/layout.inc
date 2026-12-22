SCREEN_HEIGHT = 24
COLOR_ROWS = SCREEN_HEIGHT	; rows the raster IRQ sets the color of
.define SCREEN_WIDTH 40

ERROR_ROW = 21
STATUS_ROW = 23
STATUSINFO_LEN = 20	; size of mem::statusinfo (incl. terminator)

EDITOR_ROW_START = 0
EDITOR_HEIGHT = STATUS_ROW - EDITOR_ROW_START - 1

DRAW_DRIVE_ERR = 1
DRIVE_ERR_COL  = 14
KEYBUFFER_COL  = 14

;*******************************************************************************
; DEBUG LAYOUT
REGISTERS_LINE = 22
DEBUG_MESSAGE_LINE = 21

DEBUG_MESSAGE_LINE_EXT = DEBUG_MESSAGE_LINE-2

MEMVIEW_START = 15
MEMVIEW_STOP = DEBUG_MESSAGE_LINE

BRKVIEW_START = 15
BRKVIEW_STOP = DEBUG_MESSAGE_LINE-1

WATCHVIEW_START = 15
WATCHVIEW_STOP = DEBUG_MESSAGE_LINE-1

DEBUG_INFO_START_ROW = MEMVIEW_START
DEBUG_INFO_STOP_ROW = 23

; character(s) that identify DRIVE mode in the monitor prompt
; floppy disk glyph (left and right halves)
.define DRIVE_PROMPT 141,142

; character(s) that identify EXTENDED mode in the monitor prompt
; stylized "Ex" glyph (left and right halves)
.define EXTENDED_PROMPT 143,144
