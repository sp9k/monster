; BASIC V2 math entry points
BASIC_ROM_BASE = $c000
BASIC_ROM_COS  = $e261

; mask of each bit 0-7 ($01, $02, ... $80): character ROM glyph $4e (diagonal)
BIT_MASKS = $8270

.import __vic20_init

.include "debug.inc"
.include "expansion.inc"

.scope vic20
	init = __vic20_init
.endscope

.macro OSPROC fn
.proc fn
.endmacro

.macro ENDOSPROC fn
.endproc
.endmacro
