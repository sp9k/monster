.ifndef DRVDBG_INC
DRVDBG_INC = 1

.ifndef DRVDBG_IMPL
.import __drvdbg_add_bp
.import __drvdbg_add_frag
.import __drvdbg_clear_frags
.import __drvdbg_command
.import __drvdbg_get_pc
.import __drvdbg_remove_bp
.import __drvdbg_restore_code
.import __drvdbg_save_code
.import __drvdbg_sim_load
.import __drvdbg_sim_store
.endif

;*******************************************************************************
; DRIVE COMMANDS
; IDs of the monitor commands handled by drvdbg::command in DRIVE mode.
; These are also the indices of the commands in the monitor's command table
DRV_CMD_GO     = $00	; g [address]
DRV_CMD_REGS   = $01	; r
DRV_CMD_STEP   = $02	; z
DRV_CMD_NEXT   = $03	; n
DRV_CMD_OUT    = $04	; zo
DRV_CMD_LIST   = $05	; b
DRV_CMD_ADD    = $06	; ba address
DRV_CMD_REMOVE = $07	; br id/address
DRV_CMD_VERIFY = $08	; verify
DRV_CMD_DEBUG  = $09	; debug [on|off]
DRV_CMD_TRACE  = $0a	; t [address]
NUM_DRIVE_CMDS = $0b

; ID of "debug page [page]", which the monitor passes instead of
; DRV_CMD_DEBUG when the argument begins with "page"
DRV_CMD_PAGE   = $0b

DRV_CMD_ARG    = $80	; OR'd with the ID when an argument was given
			; (DRV_CMD_DEBUG gets the argument's text address)

; procedures reside in FINAL_BANK_DRVDBG
.scope drvdbg
	add_bp       = __drvdbg_add_bp
	add_frag     = __drvdbg_add_frag
	clear_frags  = __drvdbg_clear_frags
	command      = __drvdbg_command
	get_pc       = __drvdbg_get_pc
	remove_bp    = __drvdbg_remove_bp
	restore_code = __drvdbg_restore_code
	save_code    = __drvdbg_save_code
	sim_load     = __drvdbg_sim_load
	sim_store    = __drvdbg_sim_store
.endscope

.endif
