;*******************************************************************************
; SERIALBUS.INC
; Serial bus line macros for the C64.  ATN, CLK, and DATA are driven
; (inverted) and read through CIA2 port A, which also holds the VIC bank
; bits.  The _LO macros pull a line low (assert it), the _HI macros release it
;*******************************************************************************

BUS_PRA = $dd00			; bit 3-5 = ATN/CLK/DATA out, bit 7 = DATA in

BUS_ATN_OUT  = $08
BUS_CLK_OUT  = $10
BUS_DATA_OUT = $20
BUS_DATA_IN  = $80

.macro BUS_ATN_LO
	lda BUS_PRA
	ora #BUS_ATN_OUT
	sta BUS_PRA
.endmacro

.macro BUS_ATN_HI
	lda BUS_PRA
	and #<~BUS_ATN_OUT
	sta BUS_PRA
.endmacro

.macro BUS_CLK_LO
	lda BUS_PRA
	ora #BUS_CLK_OUT
	sta BUS_PRA
.endmacro

.macro BUS_CLK_HI
	lda BUS_PRA
	and #<~BUS_CLK_OUT
	sta BUS_PRA
.endmacro

.macro BUS_DATA_HI
	lda BUS_PRA
	and #<~BUS_DATA_OUT
	sta BUS_PRA
.endmacro

; .Z is set if DATA is held low
.macro BUS_READ_DATA
	lda BUS_PRA
	and #BUS_DATA_IN
.endmacro
