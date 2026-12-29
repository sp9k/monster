;*******************************************************************************
; SERIALBUS.INC
; Macros that drive and read the serial bus's lines directly (see the
; platform's serialbus.inc)
;*******************************************************************************

.ifndef SERIALBUS_INC
SERIALBUS_INC = 1

.ifdef vic20
.include "vic20/serialbus.inc"
.endif

.ifdef c64
.include "c64/serialbus.inc"
.endif

.endif
