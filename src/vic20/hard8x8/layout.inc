SCREEN_WIDTH = 22
SCREEN_HEIGHT = 23

; Physical screen geometry; the GUTTER is reserved for breakpoints
GUTTER_COL  = 0
CONTENT_COL = 1
PHYS_COLS   = SCREEN_WIDTH + 1		; 23 = gutter + 22 content columns

ERROR_ROW = 20
STATUS_ROW = 22
STATUSINFO_LEN = 23	; size of mem::statusinfo: full 22-col message
STATUS_COL = 0

MSG_ROW    = SCREEN_HEIGHT
PHYS_ROWS  = SCREEN_HEIGHT + 1
COLOR_ROWS = PHYS_ROWS		; rows the raster IRQ sets the color of

EDITOR_ROW_START = 0
EDITOR_HEIGHT = STATUS_ROW - EDITOR_ROW_START - 1

; set to insert graphics keys raw (not as commands) inside open quotes
RAW_QUOTES      = 1

; PETSCII graphics keys (start, end exclusive) inserted raw inside quotes
QUOTE_GFX_START = $a0
QUOTE_GFX_END   = $e0

;*******************************************************************************
; UDG EDITOR
; Constants for the UDG editor bitmap configuration
UDG_CHARSET    = $1000		; RAM character set (2K) used by the UDG editor
UDG_ROW        = 7		; screen row of the canvas block
UDG_COL        = 7		; content column of the canvas block
UDG_CELLS_W    = 6		; canvas block width (in cells)
UDG_CELLS_H    = 6		; canvas block height (in cells)
UDG_CELLS      = UDG_CELLS_W*UDG_CELLS_H
UDG_FIRST_CHAR = $100-UDG_CELLS	; character of the block's top-left cell

UDG_BITMAP     = UDG_CHARSET+UDG_FIRST_CHAR*8	; address of block column 0
UDG_COL_STRIDE = UDG_CELLS_H*8	; bytes per 8-pixel wide block column
UDG_CANVAS_X   = 8		; canvas start column (in pixels)
UDG_CANVAS_Y   = 8		; canvas start row (in pixels)

; color cells (8x8) covering the canvas block
UDG_MC_STRIDE = PHYS_COLS	; color RAM bytes per row
UDG_MC_ADDR   = $9400+UDG_ROW*PHYS_COLS+CONTENT_COL+UDG_COL
UDG_MC_ROWS   = UDG_CELLS_H
UDG_MC_COLS   = UDG_CELLS_W

DRAW_DRIVE_ERR = 1
DRIVE_ERR_COL  = 14
KEYBUFFER_COL  = 2

; DEBUG LAYOUT
REGISTERS_LINE = 19
DEBUG_MESSAGE_LINE = REGISTERS_LINE-1

DEBUG_MESSAGE_LINE_EXT = DEBUG_MESSAGE_LINE

MEMVIEW_START = 12
MEMVIEW_STOP = DEBUG_MESSAGE_LINE

BRKVIEW_START = 12
BRKVIEW_STOP = DEBUG_MESSAGE_LINE-1

WATCHVIEW_START = 12
WATCHVIEW_STOP = DEBUG_MESSAGE_LINE-1

DEBUG_INFO_START_ROW = MEMVIEW_START
DEBUG_INFO_STOP_ROW = 22

; character(s) that identify DRIVE mode in the monitor prompt
; character set is in ROM; use a letter
.define DRIVE_PROMPT 'd'

; character(s) that identify EXTENDED mode in the monitor prompt
.define EXTENDED_PROMPT 'e'

BREAKPOINT_CHAR     = '*'
BREAKPOINT_OFF_CHAR = ' '
CH_R_ARROW          = '>'
