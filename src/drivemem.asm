;*******************************************************************************
; DRIVEMEM.ASM
; This file contains procedures to access the memory of the disk drive's
; computer using the Commodore DOS memory commands: M-R (read) and M-W (write).
;
; Reads are done in small blocks, which are cached until the next call to
; drivemem::reset.  Interrupts that interfere with the serial bus must be
; disabled (see scr::blank) before calling any procedure that uses the bus.
;*******************************************************************************

.include "config.inc"
.include "errors.inc"
.include "kernal.inc"
.include "macros.inc"
.include "memory.inc"
.include "ram.inc"
.include "zeropage.inc"

;*******************************************************************************
; CONSTANTS
BLOCK_SIZE = 32			; bytes per cached block (power of 2)
NUM_BLOCKS = 2			; blocks are used alternately
CACHE_SIZE = BLOCK_SIZE*NUM_BLOCKS

CMD_CHANNEL = $6f		; secondary address for command channel (15)
CMD_BUFFER  = $0200		; address of command buffer in drive's RAM

FIRST_SERIAL = $04		; lowest device number on the serial bus

MAX_DOS_CMD = 40		; longest command that fits the drive's buffer
MAX_STATUS  = MAX_LINE_LEN	; longest status line kept

.segment "DRIVE_VARS"
;*******************************************************************************
; COMMAND
; Buffer for the DOS command: "M-" <op> <address> <count> <last>
command:   .res 7
cmd_op     = command+2		; 'R', 'W', or 'E'
cmd_addr   = command+3
cmd_count  = command+5
cmd_last   = command+6		; byte to write (M-W) or terminator (M-R)
CMD_LEN    = 7
EXEC_LEN   = 5			; length of "M-E" <address>
cmd_len:   .byte 0		; number of bytes of command to send

;*******************************************************************************
address:   .word 0		; address requested by caller
index:     .byte 0		; offset in data to store the next received byte
remaining: .byte 0		; number of bytes left to receive

block_lo:  .res NUM_BLOCKS	; base addresses of the cached blocks
block_hi:  .res NUM_BLOCKS
valid:     .res NUM_BLOCKS	; !0 if the corresponding block is cached
current:   .byte 0		; block that was most recently filled

; channel state to restore after accessing the drive
save_status: .byte 0
save_input:  .byte 0
save_output: .byte 0
save_file:   .byte 0

;*******************************************************************************
; DEVICE
; Device number of the drive to access (0 selects zp::device)
.export __drivemem_device
__drivemem_device: .byte 0

data:	.res CACHE_SIZE		; contents of the cached blocks
single:	.byte 0			; uncached byte; must follow data

BANKED_SEG "DRIVEMEM", FINAL_BANK_DRIVEMEM

;*******************************************************************************
; RESET
; Discards all cached drive memory
.export __drivemem_reset
.proc __drivemem_reset
	lda #$00
	sta valid
	sta valid+1
	rts
.endproc

;*******************************************************************************
; PEEK
; Reads a byte of drive memory if it is cached.  Does not use the serial bus.
; IN:
;   - .XY: the address in the drive's memory
; OUT:
;   - .A:  the byte that was read
;   - .XY: the address in the drive's memory
;   - .C:  set if the address is not cached
.export __drivemem_peek
.proc __drivemem_peek
	jsr find
	bcs @done
	lda data,x
@done:	ldxy address
	rts
.endproc

;*******************************************************************************
; LOAD
; Reads a byte of drive memory
; IN:
;   - .XY: the address in the drive's memory
; OUT:
;   - .A: the byte that was read or error code
;   - .C: set on error
.export __drivemem_load
.proc __drivemem_load
	jsr __drivemem_peek
	bcc @ret

	; is address in the same block as a chip's registers?
	stxy cmd_addr
	cpx #BLOCK_SIZE
	bcs @block
	tya
	ldx #num_io_pages-1
:	cmp io_pages,x
	beq @io
	dex
	bpl :-

@block:	; replace the block that was filled least recently
	lda current
	eor #$01
	and #NUM_BLOCKS-1
	sta current
	tax
	lda #$00
	sta valid,x

	; read the whole block that contains the address
	lda cmd_addr+1
	sta block_hi,x
	lda cmd_addr
	and #<~(BLOCK_SIZE-1)
	sta cmd_addr
	sta block_lo,x
	lda block_offsets,x
	sta index
	lda #BLOCK_SIZE
	jsr receive
	bcs @ret

	; block is now cached
	ldx current
	inc valid,x
	ldxy address
	jmp __drivemem_peek

@io:	; registers may change when read; get only the one that was requested
	lda #CACHE_SIZE
	sta index
	lda #$01
	jsr receive
	bcs @ret
	lda single
@ret:	rts
.endproc

;*******************************************************************************
; STORE
; Writes a byte to drive memory
; IN:
;   - .A:  the byte to write
;   - .XY: the address in the drive's memory
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.export __drivemem_store
.proc __drivemem_store
	pha
	stxy cmd_addr
	jsr find
	bcs @write		; not cached

	; only update the cache if address is RAM on every drive
	cpy #>$0800
	bcs @discard
	pla
	pha
	sta data,x
	bcc @write		; branch always

@discard:
	jsr __drivemem_reset

@write:	jsr open
	lda #$01
	sta cmd_count
	pla
	tax
	lda #'w'
	jsr send
	jmp close
.endproc

;*******************************************************************************
; EXEC
; Executes code in the drive's memory with the DOS command M-E and discards
; the cache, since the code may change drive memory
; IN:
;   - .XY: the address in the drive's memory to execute
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.export __drivemem_exec
.proc __drivemem_exec
	stxy cmd_addr
	jsr __drivemem_reset
	jsr open
	ldx #EXEC_LEN
	lda #'e'
	jsr transmit
	jmp close
.endproc

;*******************************************************************************
; DOS
; Sends a command (if any) to the drive's command channel, then reads the
; drive's status into mem::linebuffer.  The cache is discarded, since the
; command may change the drive's state
; IN:
;   - .XY: the 0-terminated command (empty to only read the status)
; OUT:
;   - .A:              error code on failure
;   - .C:              set on error
;   - mem::linebuffer: the 0-terminated status (without the CR)
.export __drivemem_dos
.proc __drivemem_dos
@cmd=r0
@len=r2
	stxy @cmd
	jsr __drivemem_reset
	jsr open

	ldy #$00
	sty @len
	sty zp::io_status
	lda (@cmd),y
	beq @status		; no command, only read the status

	; send the command to the command channel
	jsr get_device
	jsr krn::listen
	lda zp::io_status
	bne @unlsn		; drive is not present
	lda #CMD_CHANNEL
	jsr krn::second

	ldy #$00
@send:	lda (@cmd),y
	beq @unlsn
	jsr krn::ciout
	iny
	cpy #MAX_DOS_CMD
	bcc @send

@unlsn:	jsr krn::unlsn
	lda zp::io_status
	bne @noresp

@status:
	; open the command channel for reading
	jsr get_device
	jsr krn::talk
	lda #CMD_CHANNEL
	jsr krn::tksa
	lda zp::io_status
	bne @untlk		; drive is not present

	; read the status until CR or EOI, keeping as much as fits
@read:	jsr krn::acptr
	cmp #$0d
	beq @eol
	ldx @len
	cpx #MAX_STATUS
	bcs :+
	sta mem::linebuffer,x
	inc @len
:	lda zp::io_status
	beq @read
	and #$bf		; EOI ends the status
	bne @ioerr

@eol:	jsr krn::untlk
	ldx @len
	lda #$00
	sta mem::linebuffer,x
	clc
	jmp close

@untlk:	jsr krn::untlk
@noresp:
	lda #ERR_DRIVE_DID_NOT_RESPOND
	sec
	jmp close

@ioerr:	jsr krn::untlk
	lda #ERR_IO_ERROR
	sec
	jmp close
.endproc

;*******************************************************************************
; FIND
; Looks up an address in the cache
; IN:
;   - .XY: the address in the drive's memory
; OUT:
;   - .X:      offset of the byte in data (if cached)
;   - .Y:      MSB of the address
;   - .C:      set if the address is not cached
;   - address: the address in the drive's memory
.proc find
	stxy address
	ldx #NUM_BLOCKS-1
@l0:	lda valid,x
	beq @next
	tya
	cmp block_hi,x
	bne @next
	lda address
	and #<~(BLOCK_SIZE-1)
	cmp block_lo,x
	beq @found
@next:	dex
	bpl @l0
	sec
	rts

@found:	lda address
	and #BLOCK_SIZE-1
	ora block_offsets,x
	tax
	clc
	rts
.endproc

;*******************************************************************************
; RECEIVE
; Reads a range of bytes from the drive.  The range must not cross a page
; IN:
;   - .A:       number of bytes to read
;   - cmd_addr: address of the first byte
;   - index:    offset in data to store the first byte to
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc receive
	sta cmd_count
	sta remaining
	jsr open

	; DOS strips a CR from the last 2 bytes of commands; end with one
	; so that it is not mistaken for the address or count
	ldx #$0d
	lda #'r'
	jsr send
	bcs @done

	; read the response
	jsr get_device
	jsr krn::talk
	lda #CMD_CHANNEL
	jsr krn::tksa
@l0:	jsr krn::acptr
	ldx index
	sta data,x
	inc index
	lda zp::io_status
	dec remaining
	beq @last
	cmp #$00
	beq @l0			; repeat until error, EOI, or all bytes are read
	bne @err		; branch always

@last:	and #$bf		; EOI is expected for the last byte
	bne @err
	jsr krn::untlk

	; The command channel still points to the memory that was read.
	; Send another command so that the drive's status can be read again.
	; This one replaces its own count with the same value.
	ldxy #CMD_BUFFER+5
	stxy cmd_addr
	ldx #$01
	stx cmd_count
	lda #'w'
	jsr send
@done:	jmp close

@err:	jsr krn::untlk
	lda #ERR_IO_ERROR
	sec
	bcs @done		; branch always
.endproc

;*******************************************************************************
; SEND
; Sends a memory command to the drive
; IN:
;   - .A:        the operation ('R' or 'W')
;   - .X:        last byte of the command
;   - cmd_addr:  address to access
;   - cmd_count: number of bytes to access
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc send
	stx cmd_last
	ldx #CMD_LEN

	; fall through to transmit
.endproc

;*******************************************************************************
; TRANSMIT
; Sends the first bytes of the memory command buffer to the drive
; IN:
;   - .A:        the operation ('R', 'W', or 'E')
;   - .X:        number of bytes of the command to send
;   - cmd_addr:  address to access
;   - cmd_count: number of bytes to access (M-R and M-W)
;   - cmd_last:  last byte of the command (M-R and M-W)
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc transmit
	sta cmd_op
	stx cmd_len
	lda #'m'
	sta command
	lda #'-'
	sta command+1

	ldy #$00
	sty zp::io_status
	jsr get_device
	jsr krn::listen
	lda zp::io_status
	bne @done		; drive is not present
	lda #CMD_CHANNEL
	jsr krn::second

	ldy #$00
@l0:	lda command,y
	jsr krn::ciout
	iny
	cpy cmd_len
	bcc @l0

@done:	jsr krn::unlsn
	lda zp::io_status
	bne @err
	RETURN_OK
@err:	RETURN_ERR ERR_DRIVE_DID_NOT_RESPOND
.endproc

;*******************************************************************************
; GET DEVICE
; Returns the device number of the drive to access
; OUT:
;   - .A: the device number
.proc get_device
	lda __drivemem_device
	bne :+
	lda zp::device
:	rts
.endproc

;*******************************************************************************
; OPEN
; Saves the active KERNAL channels and releases the serial bus
.proc open
	lda zp::io_status
	sta save_status
	lda zp::io_input_dev
	sta save_input
	lda zp::io_output_dev
	sta save_output
	lda zp::lfs
	sta save_file
	jmp krn::clrchn
.endproc

;*******************************************************************************
; CLOSE
; Restores the KERNAL channels that were active when OPEN was called
; IN:
;   - .A: value to preserve
;   - .C: flag to preserve
; OUT:
;   - .A: unchanged
;   - .C: unchanged
.proc close
	php
	pha

	lda save_input
	cmp #FIRST_SERIAL
	bcc :+
	ldx save_file
	jsr krn::chkin

:	lda save_output
	cmp #FIRST_SERIAL
	bcc :+
	ldx save_file
	jsr krn::chkout

:	lda save_status
	sta zp::io_status
	pla
	plp
	rts
.endproc

;*******************************************************************************
block_offsets:
.repeat NUM_BLOCKS, i
	.byte i*BLOCK_SIZE
.endrepeat

;*******************************************************************************
; IO PAGES
; Pages whose first block contains registers on the 1541 (VIAs at $1800 and
; $1C00), 1571 (also $2000 and $4000) and 1581 ($4000 and $6000)
io_pages:	.byte $18, $1c, $20, $40, $60
num_io_pages = *-io_pages
