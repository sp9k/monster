SCREEN_HEIGHT = 24
COLOR_ROWS = SCREEN_HEIGHT	; rows the raster IRQ sets the color of
.define SCREEN_WIDTH 40

ERROR_ROW = 21
STATUS_ROW = 23
STATUSINFO_LEN = 20	; size of mem::statusinfo (incl. terminator)

EDITOR_ROW_START = 0
EDITOR_HEIGHT = STATUS_ROW - EDITOR_ROW_START - 1

; set to insert graphics keys raw (not as commands) inside open quotes
RAW_QUOTES      = 0

; PETSCII graphics keys (start, end exclusive) inserted raw inside quotes
; (none: the 4x8 font has no graphics glyphs)
QUOTE_GFX_START = $00
QUOTE_GFX_END   = $00

;*******************************************************************************
; UDG EDITOR CANVAS
; geometry of the bitmap the UDG editor draws its canvas into
UDG_BITMAP     = $1100		; address of bitmap column 0 (BITMAP_ADDR)
UDG_COL_STRIDE = $c0		; bytes per 8-pixel wide bitmap column
UDG_CANVAS_X   = 8*8		; canvas start column (in pixels)
UDG_CANVAS_Y   = 64		; canvas start row (in pixels)

; color cells (8x16) covering the canvas and its border
UDG_MC_STRIDE = (160+8)/8	; color RAM bytes per row
UDG_MC_ADDR   = $9400+((UDG_CANVAS_Y-1)/16)*UDG_MC_STRIDE+(UDG_CANVAS_X/8)-1
UDG_MC_ROWS   = 4
UDG_MC_COLS   = 7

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

BREAKPOINT_CHAR     = 133
BREAKPOINT_OFF_CHAR = 134
CH_R_ARROW          = 135
