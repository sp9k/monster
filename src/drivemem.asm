;*******************************************************************************
; DRIVEMEM.ASM
; This file contains procedures to access the memory of the disk drive's
; computer using the Commodore DOS memory commands: M-R (read) and M-W (write).
;
; Reads are done in small blocks, which are cached until the next call to
; drivemem::reset.  Interrupts that interfere with the serial bus must be
; disabled (see scr::blank) before calling any procedure that uses the bus.
;
; While a program runs in a drive (see BUSY), the drive holds DATA low after
; ATN and no device on the bus can complete a transaction.  Every procedure
; that uses the bus first probes it (see POLL) and fails with ERR_DRIVE_BUSY
; if DATA is still held.
;
; In OneROM builds, the ON_LINK hooks replace the DOS's memory commands with
; the drive ROM monitor's link while a program is stopped in the monitor (see
; onerom/drvlink.asm).
;*******************************************************************************

.include "config.inc"
.include "errors.inc"
.include "kernal.inc"
.include "macros.inc"
.include "memory.inc"
.include "onerom/onerom.inc"
.include "ram.inc"
.include "serialbus.inc"
.include "zeropage.inc"

;*******************************************************************************
; CONSTANTS
BLOCK_SIZE = 32			; bytes per cached block (power of 2)
NUM_BLOCKS = 2			; number of cached blocks
CACHE_SIZE = BLOCK_SIZE*NUM_BLOCKS

CMD_CHANNEL = $6f		; secondary address for command channel (15)
CMD_BUFFER  = $0200		; address of command buffer in drive's RAM

FIRST_SERIAL = $04		; lowest device number on the serial bus

MAX_DOS_CMD = 40		; longest command that fits the drive's buffer
MAX_WRITE   = 32		; most bytes written by one M-W command
MAX_STATUS  = MAX_LINE_LEN	; longest status line kept

ACK_WAIT    = $c0		; delay loops for devices to ack ATN (~1ms)
READY_WAIT  = $06		; outer loops to wait for listeners (~20ms)
SETTLE_WAIT = $02		; outer loops for the DOS to leave ATN mode

.segment "DRIVE_VARS"
;*******************************************************************************
; COMMAND
; Buffer for the DOS command: "M-" <op> <address> <count> <last>
command:   .res 7
cmd_op     = command+2		; 'R', 'W', or 'E'
cmd_addr   = command+3
cmd_count  = command+5

; the command's address and count, for the OneROM link (see onerom/drvlink.asm)
.export __drivemem_cmd_addr  := cmd_addr
.export __drivemem_cmd_count := cmd_count
cmd_last   = command+6		; byte to write (M-W) or terminator (M-R)
CMD_LEN    = 7
EXEC_LEN   = 5			; length of "M-E" <address>
cmd_len:   .byte 0		; number of bytes of command to send

;*******************************************************************************
address:   .word 0		; address requested by caller

; offset in data to store the next received byte (exported, with data, for
; the OneROM link)
.export __drivemem_index
__drivemem_index:
index:     .byte 0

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

;*******************************************************************************
; BUSY
; !0 while a program may be running in a drive.  The drive's DOS doesn't
; answer the bus until the program returns to it
.export __drivemem_busy
__drivemem_busy: .byte 0

.export __drivemem_data
__drivemem_data:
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

@io:	; read only the requested register into single (uncached)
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
	jsr __drivemem_poll
	bcs @busy
	ldxy cmd_addr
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

@write:	lda #$01
	sta cmd_count
	ON_LINK onerom::link_store
	jsr open
	pla
	tax
	lda #'w'
	jsr send
	jmp close

@busy:	tax
	pla
	txa
	rts			; .C is still set
.endproc

;*******************************************************************************
; READ
; Reads a block of drive memory into a buffer, bypassing (and discarding) the
; cache.  The block must not cross a page
; IN:
;   - .XY: the address in the drive's memory
;   - .A:  number of bytes to read (1-CACHE_SIZE)
;   - r0:  the buffer to read into
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.export __drivemem_read
.proc __drivemem_read
@dst=r0
	stxy cmd_addr
	pha
	jsr __drivemem_reset

	; read the block into the start of the cache's data
	lda #$00
	sta index
	pla
	pha
	jsr receive
	bcc @copy
	tay
	pla
	tya
	rts			; .C is still set

@copy:	; copy the block to the caller's buffer
	pla
	tay
@l0:	dey
	lda data,y
	sta (@dst),y
	tya
	bne @l0
	clc
	rts
.endproc

;*******************************************************************************
; WRITE
; Writes a block of bytes to drive memory with a single M-W command and
; discards the cache
; IN:
;   - .XY: the address in the drive's memory
;   - .A:  number of bytes to write (1-MAX_WRITE)
;   - r0:  the bytes to write
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.export __drivemem_write
.proc __drivemem_write
@src=r0
	stxy cmd_addr
	sta cmd_count
	jsr __drivemem_reset
	ON_LINK onerom::link_write
	jsr __drivemem_poll
	bcs @ret
	jsr open

	lda #'w'
	jsr begin_cmd
	bcs @done

	; send "M-W" <address> <count>
	ldy #$00
@hdr:	lda command,y
	jsr krn::ciout
	iny
	cpy #CMD_LEN-1
	bcc @hdr

	; send data followed by a CR for the DOS to strip
	ldy #$00
@data:	lda (@src),y
	jsr krn::ciout
	iny
	cpy cmd_count
	bcc @data
	lda #$0d
	jsr krn::ciout

@done:	jsr end_cmd
	jmp close
@ret:	rts
.endproc

;*******************************************************************************
; EXEC
; Executes code in the drive's memory with the DOS command M-E and discards
; the cache
; IN:
;   - .XY: the address in the drive's memory to execute
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.export __drivemem_exec
.proc __drivemem_exec
	stxy cmd_addr
	jsr __drivemem_reset
	ON_LINK onerom::link_busy
	jsr __drivemem_poll
	bcs @ret
	jsr open
	ldx #EXEC_LEN
	lda #'e'
	jsr transmit
	jmp close
@ret:	rts
.endproc

;*******************************************************************************
; DOS
; Sends a command (if any) to the drive's command channel, then reads the
; drive's status into mem::linebuffer and discards the cache.  Lowercase
; letters before the first ':' are converted to PETSCII capitals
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
@args=r3
	stxy @cmd
	jsr __drivemem_reset
	ON_LINK onerom::link_busy
	jsr __drivemem_poll
	bcc :+
	rts
:	jsr open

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
	sty @args
@send:	lda (@cmd),y
	beq @unlsn

	; send letters before the first ':' as PETSCII capitals (DOS command
	; letters); the rest (filenames, arguments) is sent as typed
	ldx @args
	bne @out
	cmp #':'
	bne :+
	inc @args		; past the command letters
	bne @out		; branch always
:	cmp #$61		; 'a'
	bcc @out
	cmp #$7a+1		; 'z'+1
	bcs @out
	eor #$20		; 'a'-'z' -> PETSCII 'A'-'Z'
@out:	jsr krn::ciout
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
; CHANNEL
; Opens or closes a channel of the drive directly on the serial bus, without
; an entry in the KERNAL's file table
; IN:
;   - .A:  $f0 (open) or $e0 (close) OR'd with the secondary address
;   - .XY: the 0-terminated name to open the channel with (unused by close)
; OUT:
;   - .C: set if the drive did not respond
.export __drivemem_channel
.proc __drivemem_channel
@name=r0
@sa=r2
	stxy @name
	sta @sa
	jsr __drivemem_reset
	ON_LINK onerom::link_busy
	jsr __drivemem_poll
	bcc :+
	rts
:	jsr open

	ldy #$00
	sty zp::io_status
	jsr get_device
	jsr krn::listen
	lda zp::io_status
	bne @unlsn		; drive is not present
	lda @sa
	jsr krn::second

	; only an open sends the name
	lda @sa
	cmp #$f0
	bcc @unlsn
	ldy #$00
@send:	lda (@name),y
	beq @unlsn
	jsr krn::ciout
	iny
	bne @send

@unlsn:	jsr krn::unlsn
	lda zp::io_status
	cmp #$01		; .C set if the bus reported an error
	jmp close
.endproc

;*******************************************************************************
; POLL
; Checks if the serial bus answers again after a program was started in a
; drive (see BUSY).  The bus is no longer busy once it answers
; OUT:
;   - .A: ERR_DRIVE_BUSY if the bus still stalls
;   - .C: set if the bus still stalls
.export __drivemem_poll
.proc __drivemem_poll
	lda __drivemem_busy
	beq @ok
	jsr probe
	bcs @busy
	lda #$00
	sta __drivemem_busy
@ok:	RETURN_OK
@busy:	RETURN_ERR ERR_DRIVE_BUSY
.endproc

;*******************************************************************************
; PROBE
; Checks if every device on the serial bus is ready to listen.  Asserts ATN as
; a LISTEN does, then waits a limited time for the devices to release DATA
; (ready for the command byte) before releasing the bus without sending it.
; Fails if DATA stays low (held by a drive whose DOS isn't running)
; OUT:
;   - .C: set if a device didn't get ready
.proc probe
	php
	sei

	; assert ATN and CLK (byte not ready) with DATA released
	BUS_DATA_HI
	BUS_CLK_LO
	BUS_ATN_LO

	; devices must acknowledge ATN by pulling DATA low
	ldx #ACK_WAIT
:	dex
	bne :-
	BUS_READ_DATA
	bne @fail		; no device acknowledged

	; ready to send: wait for every listener to release DATA
	BUS_CLK_HI
	ldy #READY_WAIT
@l0:	ldx #$00
@l1:	BUS_READ_DATA
	bne @ready
	dex
	bne @l1
	dey
	bne @l0

@fail:	BUS_CLK_HI
	BUS_ATN_HI
	plp
	sec
	rts

@ready:	; release ATN and let the DOS leave its ATN handler
	BUS_ATN_HI
	ldy #SETTLE_WAIT
@l2:	dex
	bne @l2
	dey
	bne @l2
	plp
	clc
	rts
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
	ON_LINK onerom::link_receive
	jsr __drivemem_poll
	bcs @ret
	jsr open

	; send "M-R" <address> <count> CR (DOS strips the trailing CR)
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
	dec cmd_count
	beq @last
	cmp #$00
	beq @l0			; repeat until error, EOI, or all bytes are read
	bne @err		; branch always

@last:	and #$bf		; EOI is expected for the last byte
	bne @err
	jsr krn::untlk

	; send an M-W that rewrites its own count byte with the same value
	; to point the command channel back at the drive's status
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
@ret:	rts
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
	stx cmd_len
	jsr begin_cmd
	bcs @done

	ldy #$00
@l0:	lda command,y
	jsr krn::ciout
	iny
	cpy cmd_len
	bcc @l0

@done:	jmp end_cmd
.endproc

;*******************************************************************************
; BEGIN CMD
; Prepares the memory command buffer and opens the command channel for
; listening.  END CMD must be called afterwards, even on error
; IN:
;   - .A: the operation ('R', 'W', or 'E')
; OUT:
;   - .C: set if the drive is not present
.proc begin_cmd
	sta cmd_op
	lda #'m'
	sta command
	lda #'-'
	sta command+1

	ldy #$00
	sty zp::io_status
	jsr get_device
	jsr krn::listen
	lda zp::io_status
	bne @err		; drive is not present
	lda #CMD_CHANNEL
	jsr krn::second
	clc
	rts
@err:	sec
	rts
.endproc

;*******************************************************************************
; END CMD
; Releases the command channel opened by BEGIN CMD
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc end_cmd
	jsr krn::unlsn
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
