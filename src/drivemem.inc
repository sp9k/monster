.ifndef DRIVEMEM_INC
DRIVEMEM_INC = 1

.import __drivemem_device
.import __drivemem_dos
.import __drivemem_exec
.import __drivemem_load
.import __drivemem_peek
.import __drivemem_reset
.import __drivemem_store

; procedures reside in FINAL_BANK_DRIVEMEM
.scope drivemem
	device = __drivemem_device
	dos    = __drivemem_dos
	exec   = __drivemem_exec
	load  = __drivemem_load
	peek  = __drivemem_peek
	reset = __drivemem_reset
	store = __drivemem_store
.endscope

.endif
