;*******************************************************************************
; SERIALBUS.INC
; Serial bus line macros for the VIC-20.  ATN is driven by VIA1 port A, CLK
; and DATA by VIA2's CA2 and CB2 (all inverted); CLK and DATA are read from
; VIA1 port A.  The _LO macros pull a line low (assert it), the _HI macros
; release it
;*******************************************************************************

BUS_OUT  = $911f		; bit 7 = ATN out
BUS_PCR  = $912c		; CA2 = CLK out, CB2 = DATA out
BUS_IN   = $911f		; bit 0 = CLK in, bit 1 = DATA in

BUS_ATN_OUT  = $80
BUS_CLK_OUT  = $02
BUS_DATA_OUT = $20
BUS_DATA_IN  = $02

.macro BUS_ATN_LO
	lda BUS_OUT
	ora #BUS_ATN_OUT
	sta BUS_OUT
.endmacro

.macro BUS_ATN_HI
	lda BUS_OUT
	and #<~BUS_ATN_OUT
	sta BUS_OUT
.endmacro

.macro BUS_CLK_LO
	lda BUS_PCR
	ora #BUS_CLK_OUT
	sta BUS_PCR
.endmacro

.macro BUS_CLK_HI
	lda BUS_PCR
	and #<~BUS_CLK_OUT
	sta BUS_PCR
.endmacro

.macro BUS_DATA_HI
	lda BUS_PCR
	and #<~BUS_DATA_OUT
	sta BUS_PCR
.endmacro

; .Z is set if DATA is held low
.macro BUS_READ_DATA
	lda BUS_IN
	and #BUS_DATA_IN
.endmacro
