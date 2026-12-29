.ifndef DRIVEMEM_INC
DRIVEMEM_INC = 1

.import __drivemem_busy
.import __drivemem_channel
.import __drivemem_device
.import __drivemem_dos
.import __drivemem_exec
.import __drivemem_load
.import __drivemem_peek
.import __drivemem_poll
.import __drivemem_read
.import __drivemem_reset
.import __drivemem_store
.import __drivemem_write

; procedures reside in FINAL_BANK_DRIVEMEM
.scope drivemem
	busy    = __drivemem_busy
	channel = __drivemem_channel
	device = __drivemem_device
	dos    = __drivemem_dos
	exec   = __drivemem_exec
	load  = __drivemem_load
	peek  = __drivemem_peek
	poll  = __drivemem_poll
	read  = __drivemem_read
	reset = __drivemem_reset
	store = __drivemem_store
	write = __drivemem_write
.endscope

.endif
