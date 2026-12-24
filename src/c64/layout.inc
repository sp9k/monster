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
