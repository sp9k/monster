; BASIC V2 math entry points
BASIC_ROM_BASE = $c000
BASIC_ROM_COS  = $e261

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
