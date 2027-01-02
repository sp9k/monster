SCREEN_WIDTH = 40
SCREEN_HEIGHT = 25
COLOR_ROWS = SCREEN_HEIGHT	; rows the raster IRQ sets the color of

ERROR_ROW = SCREEN_HEIGHT-2
STATUS_ROW = SCREEN_HEIGHT-1
STATUSINFO_LEN = 20	; size of mem::statusinfo (incl. terminator)
STATUS_COL = 0

EDITOR_ROW_START = 0
EDITOR_HEIGHT = STATUS_ROW - EDITOR_ROW_START - 1

; set to insert graphics keys raw (not as commands) inside open quotes
RAW_QUOTES      = 0

; PETSCII graphics keys (start, end exclusive) inserted raw inside quotes
; (none)
QUOTE_GFX_START = $00
QUOTE_GFX_END   = $00

DRAW_DRIVE_ERR = 1
DRIVE_ERR_COL  = 14
KEYBUFFER_COL  = 14

; DEBUG LAYOUT
REGISTERS_LINE = SCREEN_HEIGHT-2
DEBUG_MESSAGE_LINE = REGISTERS_LINE-1

DEBUG_MESSAGE_LINE_EXT = DEBUG_MESSAGE_LINE-2

MEMVIEW_START = 16
MEMVIEW_STOP = DEBUG_MESSAGE_LINE

BRKVIEW_START = 16
BRKVIEW_STOP = DEBUG_MESSAGE_LINE-1

WATCHVIEW_START = 16
WATCHVIEW_STOP = DEBUG_MESSAGE_LINE-1

DEBUG_INFO_START_ROW = MEMVIEW_START
DEBUG_INFO_STOP_ROW = SCREEN_HEIGHT-1

; character(s) that identify DRIVE mode in the monitor prompt
; character set is in ROM; use a letter
.define DRIVE_PROMPT 'd'

; character(s) that identify EXTENDED mode in the monitor prompt
.define EXTENDED_PROMPT 'e'

BREAKPOINT_CHAR     = '*'
BREAKPOINT_OFF_CHAR = '-'
CH_R_ARROW          = '>'

;*******************************************************************************
; UDG EDITOR CANVAS
; geometry of the shadow bitmap the UDG editor draws its canvas into
; (displayed by c64/udgedit.asm as a 2x2 block of multicolor sprites)
.global __udg_shadow
UDG_ROW        = 7		; screen row of the canvas's top-left corner
UDG_COL        = 17		; screen column of the canvas's top-left corner
UDG_BITMAP     = __udg_shadow	; address of shadow bitmap column 0
UDG_COL_STRIDE = 34		; bytes per 8-pixel wide shadow bitmap column
UDG_CANVAS_X   = 8		; canvas start column (in pixels)
UDG_CANVAS_Y   = 1		; canvas start row (in pixels)
