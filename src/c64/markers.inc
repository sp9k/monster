.ifndef MARKERS_INC
MARKERS_INC = 1

;*******************************************************************************
; markers::suspend flags (offsets): if any is !0 the markers are hidden
MARKERS_UDG   = 0	; UDG editor owns the sprites
MARKERS_TRACE = 1	; user program's VIC-II state is displayed

.ifndef MARKERS_IMPL
.import __markers_init
.import __markers_irq
.import __markers_suspend
.endif

.scope markers
	init    = __markers_init
	irq     = __markers_irq
	suspend = __markers_suspend
.endscope

.endif
