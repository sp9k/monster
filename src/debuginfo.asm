;*******************************************************************************
; DEBUGINFO.ASM
; This file contains definitions for procedures to store debug info for
; assembled programs.  This info is the map of file and line-number to address.
; Refer to docs/debug-info.md for more information about the format of the
; debug information
;*******************************************************************************
.import __src_file_cache_tag
.import __working_depth
.include "source.inc"
.include "strings.inc"
.include "errors.inc"
.include "expr.inc"
.include "kernal.inc"
.include "labels.inc"
.include "symbolpagesconst.inc"
.include "linker.inc"
.include "macros.inc"
.include "object.inc"
.include "string.inc"
.include "ram.inc"
.include "target.inc"
.include "zeropage.inc"
.include "limits.inc"
.include "asm.inc"
.include "asmflags.inc"
.include "codes.inc"
.include "drvdbg.inc"
.include "line.inc"
.macpack longbranch

; Debug info constants
MAX_BLOCKS = 256

MAX_FILENAME_LEN = 16

BLOCK_START_ADDR     = 0    	; offset in block header for base address
BLOCK_STOP_ADDR      = 2    	; offset in block header for stop address
BLOCK_LINE_BASE      = 4	; offset in block header for base line
BLOCK_LINE_COUNT     = 6	; offset in block header for line count
BLOCK_FILE_ID        = 8	; offset in block header to file id
BLOCK_SEGMENT_ID     = 9	; offset in block header for SEGMENT id
BLOCK_LINE_PROG      = 10	; offset to address of the line program data
BLOCK_PROG_STOP_ADDR = 12	; offset to address of end of line program

DATA_FILE = 0	; offset of FILE ID in debug info
DATA_LINE = 1	; offset of line number in debug info
DATA_ADDR = 3	; offset of line address in debug info

; Opcodes for extended instructions
OP_SET_ADDR     = $01
; FREE          = $02
; FREE          = $03
OP_ADVANCE_LINE = $04
OP_ADVANCE_ADDR = $05
OP_SET_PC       = $06

SIZEOF_BLOCK_HEADER     = 14
SIZEOF_BLOCK_HEADER_OBJ = 10	; .O header doesn't contain line prog start/stop

; debug-info unit constants (same values as in debuginfo.inc)
MAX_UNITS    = 16
UNIT_MAIN    = $01	; unit 0 from a full assembly/link/load
UNIT_DRIVE   = $02	; unit has at least one SEG_DRIVE block
UNIT_NO_FILE = $ff	; begin_unit: take file ID from unit's first block

;*******************************************************************************
; Debug info pointers
; active line data, these represent the HEAD state of the line program
; state machine
addr    = zp::debug		; address of next line/addr to store
srcline = zp::debug+2		; address of current source line
line    = zp::debug+4		; address of current line program instruction
block   = zp::debug+6		; address of current block pointer

; the offsets of these state variables correspond to the offsets
; of the BLOCK_ constants. e.g. BLOCK_START_ADDR -> blockstart
blockstate    = block+2		; base of block state
blockstart    = blockstate	; base of active block's address range
blockstop     = blockstate+2	; top of active block's address range
blocklinebase = blockstate+4 	; base of active block's line range
linestop      = blockstate+6	; number of lines in active block
file          = blockstate+8 	; current file id being worked on
seg_id        = blockstate+9 	; current file id being worked on
progstart     = blockstate+10	; address of start of line program for block
progstop      = blockstate+12	; address of end of line program

; scratchpad
debugtmp = block+16

.export __debug_file
.export __debug_src_line
__debug_file     = file		; the active file
__debug_src_line = srcline	; the line # stored by dbg::storeline

.segment "SHAREBSS"
; number of files that we have debug info for
.export __debug_numfiles
__debug_numfiles:
numfiles:   .byte 0

.export __debuginfo_top
__debuginfo_top:
freeptr:    .word 0	; pointer to next available address in debuginfo

.segment "DEBUGINFO"

;*******************************************************************************
; DEBUGINFO
; This large block of memory stores the line programs for each block.
; The location of each block is found by summing the sizes of each block before
; the block in question
.export debuginfo

debuginfo:
.ifdef vic20
.res $4800
.else
.res $6000
.endif
debuginfo_end:

; NOTE: on the cart build the entry thunks below live in RODATA (MAIN context),
; so CUR_BANK must stay at its resident default here; it is set to
; FINAL_BANK_DEBUG only where the banked implementation actually begins (below).
.segment "DEBUGINFO_CODE"

.export __debug_addr2line
.export __debug_end_block
.export __debug_line2addr
.export __debuginfo_init
.export __debuginfo_initonce
.export __debug_get_filename
.export __debug_new_block
.export __debug_rename_file
.export __debug_set_file
.export __debug_store_line

.export __debuginfo_set_seg_id
.export __debuginfo_get_fileid
.export __debug_prepare_files, __debug_dump_files, __debug_load_files
.export __debug_local_file, __debug_global_file
.export __debug_directive, __debug_startpass, __debug_endpass
.export __debug_drive_space
.export __debug_addr2line_drive, __debug_line2addr_drive
.export __debug_drive_has_line
.export __debug_drive_pages
.export __debug_begin_unit, __debug_end_unit, __debug_unload_unit
.export __debug_init_main
.export __debug_get_unit, __debug_find_unit

.RODATA

.macro DEBUGJUMP proc
	BANK_ENTRY debuginfo_table, "DEBUGINFO_CODE", proc
.endmacro
BANK_TABLE debuginfo_table, FINAL_BANK_DEBUG, "DEBUGINFO_CODE"
__debug_addr2line:        DEBUGJUMP addr2line
__debug_line2addr:        DEBUGJUMP line2addr
__debug_end_block:        DEBUGJUMP end_block
__debuginfo_init:         DEBUGJUMP init
__debuginfo_initonce:     DEBUGJUMP initonce
__debug_get_filename:     DEBUGJUMP get_filename
__debug_new_block:        DEBUGJUMP new_block
__debug_rename_file:      DEBUGJUMP rename_file
__debug_set_file:         DEBUGJUMP set_file
__debug_store_line:       DEBUGJUMP store_line
__debuginfo_get_fileid:   DEBUGJUMP get_fileid
__debuginfo_set_seg_id:   DEBUGJUMP set_seg_id

__debug_prepare_files = prepare_files
__debug_dump_files    = dump_files
__debug_load_files    = load_files
__debug_local_file    = local_objfile
__debug_global_file   = global_file
__debug_directive       = directive
__debug_startpass       = startpass
__debug_endpass         = endpass
__debug_drive_space     = drive_space
__debug_addr2line_drive = addr2line_drive
__debug_line2addr_drive = line2addr_drive
__debug_drive_has_line  = drive_has_line
__debug_drive_pages     = drive_pages
__debug_begin_unit      = begin_unit
__debug_init_main       = init_main
__debug_end_unit        = end_unit
__debug_unload_unit     = unload_unit
__debug_get_unit        = get_unit
__debug_find_unit       = find_unit

.segment "DEBUGINFO_VARS"

;*******************************************************************************
cached_id: .byte $00	; debug file ID for __src_file_cache_tag

;*******************************************************************************
; DRIVE SCOPE
; !0 if blocks are in the drive's address space (have the SEG_DRIVE tag)
; bit 0 is set between .DRIVE and .ENDDRIVE; bit 7 is set by DRIVE SPACE
drivescope: .byte 0

; .DRIVE (0) or .ENDDRIVE (1): the directive being executed
pending: .byte 0

; virtual and physical PCs at .DRIVE, used to resume the host's PC at .ENDDRIVE
drive_vpc: .word 0
drive_pc:  .word 0

; virtual PC for .DRIVE/.ENDDRIVE.  After .DRIVE, contains the drive address
; of the drive code until .ENDDRIVE
drive_newpc: .word 0

; bit 7 set if ADDR2LINE/LINE2ADDR sould search drive blocks
lookup_space: .byte 0
numblocks:  .byte 0	; number of blocks that we have debug info for
block_open: .byte 0	; if !0, we are creating a block, when this is set
			; creating a new block will first close the open one

;*******************************************************************************
; units: the blocks produced by one assembly (see debug-units-plan.md)
numunits:    .byte 0
unit_open:   .byte 0		; !0 between begin_unit and end_unit
unit_files:  .res MAX_UNITS	; top-level global file ID
unit_firsts: .res MAX_UNITS	; first block index
unit_counts: .res MAX_UNITS	; # of blocks
unit_flags:  .res MAX_UNITS	; UNIT_MAIN / UNIT_DRIVE

;*******************************************************************************
; FILENAMES
; Buffers for each filename. May be:
;  - a 0-terminated filename
;  - unnamed buffer from editor (buffer ID + 1 (!0))
;  - free (2 consecutive 0 bytes)
__debug_filenames:
filenames: .res MAX_FILES * MAX_FILENAME_LEN

; map of local (object file) file IDs to global file IDs (used during load)
filemap: .res MAX_FILES
numloadedfiles: .byte 0

; map of local (object file) file IDs to global file IDs used when DUMPing an
objfilemap:  .res MAX_FILES
numobjfiles: .byte 0

;*******************************************************************************
; BSS
.segment "DEBUGINFO_BSS"

; table of headers for each block
.export blockheaders
blockheaders: .res MAX_BLOCKS*SIZEOF_BLOCK_HEADER

BANKED_SEG "DEBUGINFO_CODE", FINAL_BANK_DEBUG	; banked implementation begins here

;*******************************************************************************
; INITONCE
; Clears state that should only be cleared on boot (the file table)
; The file table is NOT cleared by init: file IDs must remain stable across
; assemblies because they are stored externally (e.g. breakpoints)
.proc initonce
	lda #$00
	sta __working_depth
	sta __src_file_cache_tag
	sta numfiles	; clear the file table
	; fall through to init
.endproc

;*******************************************************************************
; INIT
; Clears the debug info state that is valid for a single assembled program
; This is the line table and line program information, which is regenerated
; from scratch each time a program is assembled
; The file table persists (see initonce); set_file reuses the existing ID
; when a filename is already stored, so IDs are stable across assemblies
.proc init
	; init the address for the next free line program location
	lda #<debuginfo
	sta freeptr
	lda #>debuginfo
	sta freeptr+1

	; init debugger state variables
	lda #$00
	sta numblocks
	sta block_open
	sta numunits
	sta unit_open
	JUMP FINAL_BANK_DRVDBG, drvdbg::clear_frags
.endproc

;*******************************************************************************
; NEW BLOCK
; Creates a new block of debug information
; Blocks are created any time the file is changed or the address is changed
; (as with a .ORG directive)
; e.g.
;   .org $1000  ; block 0
;   asl		; block 1
;   .inc "a"	; block 2 (everything in file "a")
;   asl		; block 3
;   .org $1200	; block 4
; IN:
;   - .XY:     the start address of the block
;   - srcline: the base line for the new block
;   - file:    the ID of the file for this block
;   - seg_id:  the SEGMENT id for the file
; OUT:
;   - addr: the base address for the new block
;   - line: the address of the line program for the new block
;   - .C: set if an error occurred
.proc new_block
	stxy addr		; init addr pointer

	lda block_open		; is there a block already open?
	beq @cont		; continue to create new block if not
	jsr end_block		; end the open block at new block's start addr

@cont:	; make sure there is room for another block header
	lda numblocks
	cmp #MAX_BLOCKS-1	; is the block table full?
	jcs @err		; if so -> error

	; make sure there is room for the empty program (2 byte terminator)
	ldxy freeptr
	cmpw #debuginfo_end-2
	beq :+
	jcs @err		; freeptr > end-2: out of memory

:	; get offset to block header (BLOCK_HEADER_SIZE * numblocks)
	lda numblocks
	jsr header_addr
	stxy block

	lda freeptr
	sta progstart
	sta line
	;clc
	adc #$02
	sta progstop

	lda freeptr+1
	sta progstart+1
	sta line+1
	adc #$00
	sta progstop+1

	lda addr
	sta blockstart
	lda addr+1
	sta blockstart+1

	; store the address that this block's line program will live at
	ldy #BLOCK_LINE_PROG
	lda line
	STOREB_Y block
	iny
	lda line+1
	STOREB_Y block

	; store the base address the block maps to
	ldy #BLOCK_START_ADDR
	lda addr
	STOREB_Y block
	iny
	lda addr+1
	STOREB_Y block

	; initialize the base line to the value of srcline
	ldy #BLOCK_LINE_BASE
	lda srcline
	STOREB_Y block
	sta blocklinebase
	sta linestop
	iny
	lda srcline+1
	STOREB_Y block
	sta blocklinebase+1
	sta linestop+1

	; store the file ID
	ldy #BLOCK_FILE_ID
	lda file
	STOREB_Y block

	; store the SEGMENT ID
	ldy #BLOCK_SEGMENT_ID
	lda seg_id
	STOREB_Y block

	; initialize the line count to 0
	ldy #BLOCK_LINE_COUNT
	lda #$00
	STOREB_Y block
	iny
	STOREB_Y block

	; initialize program to empty (2 $00 bytes)
	tay
	STOREB_Y line
	iny
	STOREB_Y line

	inc numblocks
	inc block_open	; flag that we are creating a new block
	RETURN_OK

@err:	RETURN_ERR ERR_OOM
.endproc

;*******************************************************************************
; END BLOCK
; Updates values that may have changed with calls to storeline
; This includes the end address and number of lines in the block
; This is called when we are done working on a given block.
; IN:
;   - .XY: the (exclusive) address to end the block at
.proc end_block
@numlines=debugtmp
	stxy blockstop	; set the end address for the block

	lda numblocks
	beq @done	; no blocks exist, nothing to "end"

	lda block_open	; is there an open block?
	beq @done	; if not, nothing to "end"

	; check if block was empty (start address == end address), if so, just
	; delete it
	lda blockstart
	cmp blockstop
	bne :+
	lda blockstart+1
	cmp blockstop+1
	bne :+

	; delete the block (decrement block count and reset freeptr)
	dec numblocks
	lda progstart
	sta freeptr
	lda progstart+1
	sta freeptr+1
	jmp @close

:	; write updated address end
	ldy #BLOCK_STOP_ADDR
	lda blockstop
	STOREB_Y block
	iny
	lda blockstop+1
	STOREB_Y block

	; compute number of lines and write updated value
	; numlines = (linestop - linebase) + 1
	; linestop is the highest line stored (see store_line); srcline can't
	; be used: the .INC handlers overwrite it before calling end_block
	lda linestop
	sec
	sbc blocklinebase
	sta @numlines
	lda linestop+1
	sbc blocklinebase+1
	sta @numlines+1
	incw @numlines

	ldy #BLOCK_LINE_COUNT
	lda @numlines
	STOREB_Y block
	iny
	lda @numlines+1
	STOREB_Y block

	; store new end of line program
	ldy #BLOCK_PROG_STOP_ADDR
	lda progstop
	STOREB_Y block	; write LSB of stop address to block header
	iny
	lda progstop+1
	STOREB_Y block	; write MSB of stop address to block header

	; check if progstop > freeptr and set freeptr to progstop if it is
	; TODO: won't this always be the case?
	cmp freeptr+1
	bcc @close	; progstop is < freeptr, this isn't the new free ptr
	bne @set_freetop

	; check the LSB
	lda progstop
	cmp freeptr
	bcc @close	; progstop < freeptr, don't set freeptr

@set_freetop:
	; freeptr is > progstop, set freeptr to progstop
	lda progstop+1
	sta freeptr+1
	lda progstop
	sta freeptr

@close: dec block_open	; flag that there is no open block

@done:	rts
.endproc

;*******************************************************************************
; STORE LINE
; Write an instruction to the active line program to map the given line to the
; given address within the active block.
; IN:
;  - .XY: line number
;  - r0:  address corresponding to the given line number
; OUT:
;  - .C: set if the debug info buffer is full
.proc store_line
@addr=r0
@line=r2
@dline=r4
@daddr=r6
@isize=r8
@tmp=debugtmp
	; make sure there is room for the largest possible instruction
	; sequence (2 extended instructions (8 bytes) + terminator (2 bytes))
	lda line
	clc
	adc #$0a
	sta @tmp
	lda line+1
	adc #$00
	cmp #>debuginfo_end
	bcc @ok			; line+10 < end of buffer -> continue
	bne @err		; line+10 > end of buffer -> error
	lda @tmp
	cmp #<debuginfo_end
	bcc @ok			; line+10 < end -> continue
	beq @ok			; line+10 == end -> still fits
@err:	RETURN_ERR ERR_OOM

@ok:	stxy @line

	; get the line and address delta for our new line (dline = new - prev)
	lda @line
	sec
	sbc srcline
	sta @dline
	lda @line+1
	sbc srcline+1
	sta @dline+1

	; set new srcline value to the line we're moving to
	stxy srcline

	ldy #$00
	sty @isize

	; get the relative address from the block's base address
	lda @addr
	sec
	sbc addr
	sta @daddr
	lda @addr+1
	sbc addr+1
	sta @daddr+1

	; check if address is encodable in basic instruction
	; both deltas must be in [$00, $0f] and at least one must be nonzero
	ora @dline+1
	bne @extended	; if either delta's MSB is !0, need extended

	lda @dline
	ora @daddr
	bne :+
	clc		; no line/addr change, no instruction needed
	rts
:	and #$f0	; if either's LSB is >= $10, need extended
	bne @extended

@basic:	; encode the instruction ((daddr << 4) | dline)
	lda @daddr
	asl
	asl
	asl
	asl
	ora @dline
	STOREB_Y line		; write the encoded instruction
	lda #$01		; advance 1 byte
	sta @isize
	bne @done

@extended:
	ldy #$00
@advanceaddr:
	lda @daddr
	ora @daddr+1
	beq @advanceline	; skip if addr delta is 0

	lda #$00		; extended instruction opcode byte 0
	STOREB_Y line

	iny
	lda #OP_ADVANCE_ADDR	; extended instruction opcode byte 1
	STOREB_Y line

	; get 16 bit signed offset for target address
	iny
	lda @daddr
	STOREB_Y line		; write LSB
	iny
	lda @daddr+1
	STOREB_Y line		; write MSB

	iny

	lda #$04		; advance 4 bytes
	sta @isize

@advanceline:
	lda @dline
	ora @dline+1
	beq @done		; no need for instruction if line delta is 0 - skip

	lda #$00		; extended instruction opcode byte 0
	STOREB_Y line

	; get 16 bit signed offset for target line
	iny
	lda #OP_ADVANCE_LINE	; extended instruction opcode byte 1
	STOREB_Y line

	iny
	lda @dline
	STOREB_Y line		; write LSB of line delta
	iny
	lda @dline+1
	STOREB_Y line		; write MSB of line delta

	lda #$04	; advance 4 bytes
	clc
	adc @isize
	sta @isize

@done:  ; update progstop
	lda @isize
	clc
	adc progstop
	sta progstop	; progstop += size of instruction
	bcc :+
	inc progstop+1

	; update line pointer by instruction size
:	lda @isize
	clc
	adc line
	sta line
	bcc :+
	inc line+1

:	; write new program terminator ($00 $00)
	lda #$00
	tay
	STOREB_Y line
	iny
	STOREB_Y line

	; if this line is > line top, set as new top
	ldxy srcline
	cmpw linestop
	bcc :+
	stxy linestop

:	; udpate addr
	lda addr
	clc
	adc @daddr
	sta addr
	lda addr+1
	adc @daddr+1
	sta addr+1
	clc		; ok (the add sets .C when the delta is negative)
	rts
.endproc

;*******************************************************************************
; ADDR2LINE DRIVE
; Like ADDR2LINE, but for an address in the drive's memory. Only searches
; blocks assembled inside .DRIVE (SEG_DRIVE).
; IN:
;  - .XY: the drive address to get the location of
; OUT:
;  - .A:  file-id of the address
;  - .XY: line number of the address
;  - .C:  set on error
.proc addr2line_drive
	sec
	skb			; skip the CLC of ADDR2LINE
.endproc

;*******************************************************************************
; ADDR2LINE
; returns the filename and address that correspond
; to the given address.  Only host blocks are searched (see ADDR2LINE DRIVE)
; IN:
;  - .XY: the address to get the location of
; OUT:
;  - .A:  file-id of the address
;  - .XY: line number of the address
;  - .C:  set on error
.proc addr2line
@addr         = r2
@cnt          = r4
@match_found  = r5
@matched_line = r6
	clc
	ror lookup_space	; .C -> bit 7: address space to search
	stxy @addr
	lda #$00
	sta @match_found
	lda numblocks
	sta @cnt

@next:	; load the next block (newest first) to search for the address in
	ldx @cnt
	bne :+
	RETURN_ERR ERR_LINE_NOT_FOUND	; no blocks left, address isn't mapped

:	dex
	stx @cnt
	txa
	jsr get_block_by_id

@checkspace:
	jsr in_space
	bne @next	; block is in the other address space

; is the address we're looking for in the range [blockstart, blockstop)?
@checkstop:
	lda @addr+1
	cmp blockstop+1
	bcc @checkstart
	beq :+
	bcs @next	; addr > blockstop, skip to next block
:	lda @addr
	cmp blockstop
	bcs @next	; if addr >= blockstop, skip to next block

@checkstart:
	lda @addr+1
	cmp blockstart+1
	bcc @next	; addr < blockstart, skip to the next block
	beq :+
	bcs @findline 	; blockstart <= addr < blockstop, find the line #
:	lda @addr
	cmp blockstart
	bcc @next	; addr < blockstart, skip to the next block

; run the line program until we find the line that is mapped to the given addr
@findline:
	lda addr
	cmp @addr
	bne @nextline
	lda addr+1
	cmp @addr+1
	bne @nextline

@found:	lda #$01
	sta @match_found	; flag that we found a matching line
	ldxy srcline
	stxy @matched_line	; save latest line that matches the target
	jmp @advance		; continue until the line no longer matches

@nextline:
	lda @match_found	; did a previous line match?
	bne @return_found	; if so, return it

@advance:
	jsr advance
	bcc @findline

	; ran out of lines in this block's program; if we had a match, return
	; it, otherwise continue searching the remaining blocks
	lda @match_found	; did a previous line match?
	beq @next		; if not, try the next block

@return_found:
	lda file		; and file
	ldxy @matched_line
	RETURN_OK
.endproc

;*******************************************************************************
; LINE2ADDR DRIVE
; Like LINE2ADDR, but only blocks assembled inside .DRIVE (SEG_DRIVE) are
; searched
; IN:
;  - .XY: the line to get the address of
;  - .A:  the file ID of the file containing the line
; OUT:
;  - .XY: the drive address of the given line
;  - .C:  set if the line is not mapped to a drive address
.proc line2addr_drive
	sec
	skb			; skip the CLC of LINE2ADDR
.endproc

;*******************************************************************************
; LINE2ADDR
; Returns the address of the given line.  Only host blocks are searched
; (see LINE2ADDR DRIVE)
; IN:
;  - .XY: the line to get the address of
;  - .A:  the file ID of the file containing the line
; OUT:
;  - .XY: the address of the given line
;  - .C:  set if no address is mapped to the current line
.proc line2addr
	clc
	pha
	lda #$00
space:	ror			; .C -> bit 7: address space to search
	sta lookup_space	; bit 6: only check the block's line range
@line=r2
@cnt=r4
@file=r5
	pla
	sta @file
	stxy @line
	lda numblocks
	sta @cnt

; find the newest block that contains the file and line we are looking for
@next:	ldx @cnt
	bne :+
	RETURN_ERR ERR_LINE_NOT_FOUND	; no blocks left, line isn't mapped

:	dex
	stx @cnt
	txa
	jsr get_block_by_id

; does the file ID match the file we're looking for?
@checkfile:
	lda file
	cmp @file
	bne @next	; if the file doesn't match, try the next block
	jsr in_space
	bne @next	; block is in the other address space

; is the line we're looking for in the range [blockstart, blockstop]?
@checkstop:
	lda @line+1
	cmp linestop+1
	bcc @checkstart
	beq :+
	bcs @next	; line > (linebase+numlines), skip to next block
:	lda @line
	cmp linestop
	beq @inrange	; line == (linebase+numlines), find the line #
	bcs @next

@checkstart:
	lda @line+1
	cmp blocklinebase+1
	bcc @next	; line < linebase, skip to the next block
	beq :+
	bcs @inrange	; linebase <= line < (linebase+numlines), find address
:	lda @line
	cmp blocklinebase
	bcc @next	; line < linebase, skip to the next block

@inrange:
	bit lookup_space
	bvs @found	; only checking the range

; run the line program for the block until we find a match for our line
@findaddr:
	lda srcline
	cmp @line
	bne @nextline

	lda srcline+1
	cmp @line+1
	bne @nextline

@found:	ldxy addr
	RETURN_OK

@nextline:
	jsr advance
	bcc @findaddr

	; the line isn't mapped in this block's program; continue searching
	; the remaining blocks
	bcs @next	; branch always
.endproc

;*******************************************************************************
; DRIVE HAS LINE
; Checks if the given line is inside the line range of a block assembled
; inside .DRIVE (SEG_DRIVE), even if no code is mapped to the line itself
; IN:
;  - .XY: the line to check
;  - .A:  the file ID of the file containing the line
; OUT:
;  - .C:  set if the line is not in drive code
.proc drive_has_line
	pha
	lda #$80
	sec			; .A becomes $c0: drive space, range only
	jmp line2addr::space
.endproc

;*******************************************************************************
; DRIVE PAGES
; Builds a mask of the drive RAM pages ($00-$1f) that hold the code of blocks
; assembled inside .DRIVE (SEG_DRIVE)
; OUT:
;  - r4-r7: bitfield of drive pages (bit 0 of r4 is page $00, bit 7 of r7 is $1f)
.proc drive_pages
@last=r0
@cnt=r2
@page=r3
@mask=r4
	lda #$00
	sta @mask
	sta @mask+1
	sta @mask+2
	sta @mask+3
	lda numblocks
	sta @cnt

@next:	ldx @cnt
	beq @done
	dex
	stx @cnt
	txa
	jsr get_block_by_id
	lda seg_id
	cmp #SEG_DRIVE
	bne @next

	; skip empty blocks (blockstop <= blockstart)
	lda blockstop
	sec
	sbc blockstart
	tax
	lda blockstop+1
	sbc blockstart+1
	bcc @next
	bne :+
	txa
	beq @next

:	; get page of the block's last byte (blockstop-1)
	lda blockstop
	cmp #$01
	lda blockstop+1
	sbc #$00
	sta @last
	lda blockstart+1
	sta @page

	; set the bit of each page from the first to the last
@mark:	lda @page
	cmp #$20
	bcs @next		; past the highest page in the mask
	and #$07
	tax
	lda @page
	lsr
	lsr
	lsr
	tay
	lda BIT_MASKS,x
	ora @mask,y
	sta @mask,y
	lda @page
	cmp @last
	beq @next
	inc @page
	bne @mark		; branch always

@done:	rts
.endproc

;*******************************************************************************
; BUFFER FILE ID
; Looks up the file ID for a named buffer and caches the result.
; IN:
;   - .A: source buffer ID
; OUT:
;   - .A: debug file ID, or $ff when unmapped
;   - .C: set for an unmapped buffer
.export __debug_buffer_fileid
.proc __debug_buffer_fileid
	jsr __debug_edit_fileid
	bit __src_file_cache_tag
	bpl @done
	lda #$ff
	sec
@done:	rts
.endproc

;*******************************************************************************
; DISCOVERY FILE ID
; Finds or assigns a file ID for the current source buffer
; IN:
;   - .A: current source buffer ID
; OUT:
;   - .A: file ID on success
;   - .C: set for an unavailable buffer or a full file table
.export __debug_discovery_fileid
.proc __debug_discovery_fileid
	cmp #MAX_SOURCES
	bcs @done
	jsr __debug_edit_fileid
	bcc @done

	; register the buffer name and restore the current debug file
	CALLMAIN src::current_filename
	bcs @scratch
	lda file
	pha
	jsr __debug_name_source
	tax
	pla
	sta file
	txa
	rts

	; claim an empty file slot for the unnamed buffer
@scratch:
	lda #$00
	jsr find_unnamed
	cmp #MAX_FILES
	bcs @done
	pha
	ldy #$00
	tya
	sta (zp::str0),y	; an unnamed owner has no disk filename
	iny
	ldx src::activebuff
	inx
	txa
	sta (zp::str0),y	; second byte identifies the live buffer
	pla
	sta cached_id
	jmp claim_file
@done:	rts
.endproc

;*******************************************************************************
; EDIT FILE ID
; Looks up the file ID already assigned to a buffer
; IN:
;   - .A: source buffer ID
; OUT:
;   - .A: file ID or $ff if unmapped
;   - .C: set if unmapped
.export __debug_edit_fileid
.proc __debug_edit_fileid
	tax
	inx
	txa
	eor __src_file_cache_tag
	and #$7f
	beq @cached

	; look up the file ID for the newly selected buffer
	stx __src_file_cache_tag
	dex
	txa
	CALLMAIN __src_get_filename
	bcc @named

	; bit seven keeps unnamed buffers out of filename-only lookups
	lda __src_file_cache_tag
	tay
	ora #$80
	sta __src_file_cache_tag
	tya
	jsr find_unnamed
	bcc @store
	bcs @missing
@named:	jsr get_fileid
	bcc @store
@missing:
	lda #$ff
@store:	sta cached_id
@cached:
	lda cached_id
	cmp #$ff
	rts
.endproc

;*******************************************************************************
; SCRATCH BUFFER
; Finds the open unnamed buffer with the given file ID
; IN:
;   - .A: file ID
; OUT:
;   - .A: original file ID
;   - .X: buffer ID if found
;   - .C: set if the file has no unnamed buffer
.export __debug_scratch_buffer
.proc __debug_scratch_buffer
	jsr get_filename_addr
	bcs @done
	stxy zp::str0
	pha

	; read the buffer number from a slot with an empty filename
	ldy #$00
	lda (zp::str0),y
	bne @named
	iny
	lda (zp::str0),y
	beq @named
	tax
	dex
	pla
	clc
	rts
@named:	pla
	sec
@done:	rts
.endproc

;*******************************************************************************
; CLOSE SOURCE
; Clears locations for a closed unnamed buffer and renumbers later buffers
; IN:
;   - src::activebuff: buffer being closed
.export __debug_close_source
.proc __debug_close_source
	lda #$00
	sta __src_file_cache_tag
@next:	cmp numfiles
	bcs @done
	jsr __debug_scratch_buffer
	bcs @advance
	cpx src::activebuff
	bcc @advance
	bne @shift

	; release the closed buffer's slot and clear its label locations
	pha
	tax
	lda #$00
	ldy #$01
	sta (zp::str0),y
	txa
	CALLMAIN lbl::invalidate_file
	jmp @resume

	; adjust the tag for each buffer after the closed one
@shift:	pha
	txa			; compacted buffer's new index plus one
	ldy #$01
	sta (zp::str0),y
@resume:
	pla
@advance:
	clc
	adc #$01
	bne @next
@done:	rts
.endproc

;*******************************************************************************
; NAME SOURCE
; Records the filename for a newly named buffer
; IN:
;   - .XY: filename in MAIN
;   - src::activebuff: buffer being named
; OUT:
;   - .A: file ID or error code
;   - .C: set on error
.export __debug_name_source
.proc __debug_name_source
	stxy zp::str2
	ldx src::activebuff
	inx
	txa
	jsr find_unnamed
	ldxy zp::str2
	bcs @new
	jsr rename_file
	bcs @done
	sta file
@done:	rts
@new:	jmp set_file
.endproc

;*******************************************************************************
; GET FILEID
; Returns the ID for the given file name by looking it up in the file table
; IN:
;  - .XY: the filename to return the id of
; OUT:
;  - .A: the file ID (or the ID the file would get if added - see set_name)
;  - .C: set if there was no match
.proc get_fileid
@other=zp::str0
@filename=zp::str2
@buff=$120
@cnt=debugtmp
	stxy @filename

	; copy the filename to compare to a temp buffer
	lda #FINAL_BANK_MAIN	; copy from MAIN bank
	stxy zp::bankaddr0	; copy from given address
	ldxy #@buff
	stxy zp::bankaddr1	; copy to temp buffer
	jsr ram::copyline	; copy the filename to a buffer in shared RAM
	lda @buff
	beq @notfound		; if string is 0-length, return with "not found" flag
	lda numfiles
	beq @notfound		; if no files are stored, return with not found

	lda #$00
	sta @cnt

; foreach file in the filetable, check if the name matches the one requested
@l0:	lda @cnt
	jsr get_filename_addr	; get the filename to compare
	stxy @other
	jsr strcompare		; @filename == @other?
	bne @next		; if not, try the next filename

@found: ldxy @filename		; restore .XY
	lda @cnt		; get the file ID
	RETURN_OK		; file found

@next:	inc @cnt
	lda @cnt
	cmp numfiles
	bne @l0

@notfound:
	lda #$00
	jsr find_unnamed	; return the ID a new file would receive
	ldxy @filename	; restore .XY
	sec		; not found
	rts
.endproc

;*******************************************************************************
; GET FILENAME ADDR
; Returns the address of the filename for the given file ID
; IN:
;  - .A: the file ID to get the filename of
; OUT:
;  - .XY: address of filename for the given file ID
;  - .C:  set if there is no filename for the given file (XY will STILL
;         point to the address the filename WOULD exist at)
.proc get_filename_addr
	pha
	lsr
	lsr
	lsr
	lsr
	tay			; .Y=MSB of (ID * 16)
	pla
	pha			; restore the file ID
	asl
	asl
	asl
	asl			; LSB of (ID * 16)

	clc
	adc #<filenames
	tax
	tya
	adc #>filenames
	tay

	pla			; restore the file ID
	cmp numfiles		; set .C if file ID is >= numfiles
	rts
.endproc

;*******************************************************************************
; GET FILENAME
; Copies the filename for the given ID to a scratch buffer and returns the
; address to it
; IN:
;  - .A: the file ID to get the filename of
; OUT:
;  - .XY: address of filename for the given file ID
;  - .C:  set if there is no filename for the given file (XY will STILL
;         point to the address the filename WOULD exist at)
.proc get_filename
@buff=$140
	jsr get_filename_addr
	bcs @done
	stxy zp::bankaddr0
	ldy #$00
	lda (zp::bankaddr0),y
	bne @named
	iny
	lda (zp::bankaddr0),y
	beq @missing
	ldxy #strings::noname
.ifdef vic20
	stxy zp::bankaddr0
	lda #FINAL_BANK_MAIN
	bne @copy
@named:	lda #FINAL_BANK_DEBUG
@copy:
	ldxy #@buff
	stxy zp::bankaddr1
	jsr ram::copyline	; copy the filename to a buffer in shared RAM
	ldxy #@buff
.else
	clc
	rts
@named:	ldxy zp::bankaddr0
.endif
	clc
@done:	rts
@missing:
	sec
	rts
.endproc

;*******************************************************************************
; IN SPACE
; Checks if the block loaded by GET BLOCK BY ID is in the address space that
; the current lookup searches (see lookup_space)
; OUT:
;   - .Z: set if the block is in the searched address space
.proc in_space
	lda seg_id
	cmp #SEG_DRIVE
	beq :+
	lda #$00
:	eor lookup_space	; drive block/lookup: bit 7 set
	and #$80
	rts
.endproc

;*******************************************************************************
; BEGIN UNIT
; Starts a new unit: the blocks created from here until END UNIT.  An open
; unit is ended first, and a non-MAIN unit for the same file is unloaded
; IN:
;   - .A: global file ID of the unit's top-level file (or UNIT_NO_FILE)
;   - .X: unit flags (UNIT_MAIN)
; OUT:
;   - .A: error code (if .C is set)
;   - .C: set if the unit table is full
.proc begin_unit
	pha			; save file ID
	txa
	pha			; save flags
	jsr end_unit		; close any open unit

	; unload a monitor unit assembled from the same file
	tsx
	lda $0102,x		; file ID
	cmp #UNIT_NO_FILE
	beq @add
	jsr find_unit
	bcs @add
	tax
	lda unit_flags,x
	and #UNIT_MAIN
	bne @add
	txa
	jsr unload_unit

@add:	pla			; restore flags
	ldx numunits
	cpx #MAX_UNITS
	bcs @full

	; add the entry for the new unit
	sta unit_flags,x
	pla
	sta unit_files,x
	lda numblocks
	sta unit_firsts,x
	lda #$00
	sta unit_counts,x
	inc numunits
	inc unit_open
	;clc
	rts

@full:	pla
	RETURN_ERR ERR_TOO_MANY_UNITS
.endproc

;*******************************************************************************
; INIT MAIN
; Clears all debug info and begins the main unit.  The unit's file ID is taken
; from its first block
; OUT:
;   - .A: error code on failure
;   - .C: set on error
.proc init_main
	jsr init
	lda #UNIT_NO_FILE
	ldx #UNIT_MAIN
	jmp begin_unit
.endproc

;*******************************************************************************
; CLOSE UNIT
; Ends the open unit (if any) so that the unit table is complete
; IN:
;   - .A: preserved
; OUT:
;   - .A: unchanged
.proc close_unit
	pha
	jsr end_unit
	pla
	rts
.endproc

;*******************************************************************************
; END UNIT
; Ends the open unit (if any).  Its block count is set, its file ID is taken
; from its first block if none was given, it is tagged UNIT_DRIVE if any of
; its blocks is SEG_DRIVE, and it is dropped if it has no blocks
.proc end_unit
@hdr=r8
@unit=ra
@i=rb
	lda unit_open
	beq @done
	lda #$00
	sta unit_open

	; end the final block if it was left open
	lda block_open
	beq :+
	ldxy zp::virtualpc
	jsr end_block

:	; count = numblocks - first (the open unit is the last one)
	ldx numunits
	dex
	stx @unit
	lda numblocks
	sec
	sbc unit_firsts,x
	sta unit_counts,x
	beq @drop

	lda unit_firsts,x
	sta @i
@l0:	lda @i
	jsr header_addr
	stxy @hdr
	ldx @unit

	; tag the unit DRIVE if the block is in the drive's address space
	ldy #BLOCK_SEGMENT_ID
	LOADB_Y @hdr
	cmp #SEG_DRIVE
	bne :+
	lda unit_flags,x
	ora #UNIT_DRIVE
	sta unit_flags,x

:	; take the unit's file ID from its first block if none was given
	lda unit_files,x
	cmp #UNIT_NO_FILE
	bne :+
	ldy #BLOCK_FILE_ID
	LOADB_Y @hdr
	sta unit_files,x

:	inc @i
	lda @i
	cmp numblocks
	bcc @l0
	rts

@drop:	dec numunits
@done:	rts
.endproc

;*******************************************************************************
; UNLOAD UNIT
; Removes a unit's blocks and line programs from the debug info.  The blocks
; and line programs after it are moved down to close the gap
; IN:
;   - .A: index of the unit to unload
; OUT:
;   - .A: error code (if .C is set)
;   - .C: set if there is no such unit
.proc unload_unit
@src=r0
@dst=r2
@stop=r4
@gap=r6
@hdr=r8
@cnt=ra
@unit=rb
@first=rc
@n=rd
	jsr close_unit
	cmp numunits
	bcc :+
	RETURN_ERR ERR_UNKNOWN_UNIT

:	sta @unit
	tax
	lda unit_counts,x
	sta @cnt
	lda unit_firsts,x
	sta @first

	; get start of the unit's line program (progstart of its first block)
	jsr header_addr
	stxy @hdr
	ldy #BLOCK_LINE_PROG+1
	jsr load_hdr_word
	stxy @dst

	; get end of the unit's line program (progstop of its last block)
	lda @first
	clc
	adc @cnt
	sbc #$00		; .C is clear: last = first + count - 1
	jsr header_addr
	stxy @hdr
	ldy #BLOCK_PROG_STOP_ADDR+1
	jsr load_hdr_word
	stxy @src

	; gap = progstop(last) - progstart(first)
	sub16 @dst
	stxy @gap

	; move line programs after the unit down by the gap; freeptr -= gap
	ldxy freeptr
	stxy @stop
	jsr move_down
	ldxy @dst
	stxy freeptr

	; move headers after the unit down by the unit's block count
	lda numblocks
	jsr header_addr
	stxy @stop
	lda @first
	jsr header_addr
	stxy @dst
	lda @first
	clc
	adc @cnt
	jsr header_addr
	stxy @src
	jsr move_down

	; numblocks -= count
	lda numblocks
	sec
	sbc @cnt
	sta numblocks

	; subtract gap from line program addresses of the moved headers
	;sec
	sbc @first		; number of moved headers
	beq @units
	sta @n
	lda @first
	jsr header_addr
	stxy @hdr
@fix:	ldy #BLOCK_LINE_PROG
@fixw:	LOADB_Y @hdr
	sec
	sbc @gap
	STOREB_Y @hdr
	iny
	LOADB_Y @hdr
	sbc @gap+1
	STOREB_Y @hdr
	iny
	cpy #BLOCK_PROG_STOP_ADDR+2
	bne @fixw
	jsr next_header
	dec @n
	bne @fix

@units:	; shift later units down one entry, moving their first blocks back
	ldx @unit
@shift:	inx
	cpx numunits
	bcs @shifted
	lda unit_files,x
	sta unit_files-1,x
	lda unit_counts,x
	sta unit_counts-1,x
	lda unit_flags,x
	sta unit_flags-1,x
	lda unit_firsts,x
	sec
	sbc @cnt
	sta unit_firsts-1,x
	bcs @shift		; branch always (no borrow)

@shifted:
	dec numunits

	; close any open block (its header may have moved)
	lda #$00
	sta block_open
	RETURN_OK
.endproc

;*******************************************************************************
; GET UNIT
; Returns the file, flags, and address range of the given unit
; IN:
;   - .A: index of the unit to get
; OUT:
;   - .A: the unit's global file ID
;   - .X: the unit's flags
;   - r0: lowest start address of the unit's blocks
;   - r2: highest stop address of the unit's blocks
;   - .C: set if there is no such unit
.proc get_unit
@start=r0
@stop=r2
@cnt=r6
@unit=r7
@hdr=r8
	jsr close_unit
	cmp numunits
	bcs @done
	sta @unit
	tax
	lda unit_counts,x
	sta @cnt
	lda unit_firsts,x
	jsr header_addr
	stxy @hdr

	; init range to empty ([$ffff, $0000])
	lda #$ff
	sta @start
	sta @start+1
	lda #$00
	sta @stop
	sta @stop+1

	lda @cnt
	beq @ret

	; start = min(start, block start)
@l0:	ldy #BLOCK_START_ADDR+1
	jsr load_hdr_word
	cmpw @start
	bcs :+
	stxy @start

:	; stop = max(stop, block stop)
	ldy #BLOCK_STOP_ADDR+1
	jsr load_hdr_word
	cmpw @stop
	bcc :+
	stxy @stop

:	jsr next_header
	dec @cnt
	bne @l0

@ret:	ldy @unit
	ldx unit_flags,y
	lda unit_files,y
	clc
@done:	rts
.endproc

;*******************************************************************************
; FIND UNIT
; Returns the newest unit for the given file
; IN:
;   - .A: global file ID of the unit's top-level file
; OUT:
;   - .A: index of the unit
;   - .C: set if no unit has the file ID
.proc find_unit
	jsr close_unit
	ldx numunits
@l0:	dex
	bmi @none
	cmp unit_files,x
	bne @l0
	txa
	RETURN_OK
@none:	sec
	rts
.endproc

;*******************************************************************************
; LOAD HEADER WORD
; Reads a word from the block header at r8
; IN:
;   - r8: address of the block header
;   - .Y: offset of the word's MSB
; OUT:
;   - .XY: the word that was read
.proc load_hdr_word
@hdr=r8
	LOADB_Y @hdr
	pha
	dey
	LOADB_Y @hdr
	tax
	pla
	tay
	rts
.endproc

;*******************************************************************************
; NEXT HEADER
; Advances the block header pointer to the next block's header
; IN:
;   - r8: address of the block header
; OUT:
;   - r8: address of the next block header
.proc next_header
@hdr=r8
	lda @hdr
	clc
	adc #SIZEOF_BLOCK_HEADER
	sta @hdr
	bcc :+
	inc @hdr+1
:	rts
.endproc

;*******************************************************************************
; MOVE DOWN
; Copies the debug info bytes in [r0, r4) down to r2 (r2 < r0)
; IN:
;   - r0: source address
;   - r2: destination address
;   - r4: end of the source (exclusive)
; OUT:
;   - r2: end of the copied bytes at the destination
.proc move_down
@src=r0
@dst=r2
@stop=r4
	ldy #$00

	; stop when src >= stop
@l0:	lda @src
	cmp @stop
	lda @src+1
	sbc @stop+1
	bcs @done

	LOADB_Y @src
	STOREB_Y @dst
	incw @src
	incw @dst
	bcc @l0			; branch always
@done:	rts
.endproc

;*******************************************************************************
; SET SEG ID
; Sets the active segment-id to the given ID.  Inside the drive address space
; (.DRIVE), SEG_ABS is replaced with SEG_DRIVE
; IN:
;   - .A: the SEGMENT id to set for the block
.proc set_seg_id
	cmp #SEG_ABS
	bne @set
	ldx drivescope
	beq @set
	lda #SEG_DRIVE
@set:	sta seg_id
	rts
.endproc

;*******************************************************************************
; DIRECTIVE
; Executes the .DRIVE or .ENDDRIVE directive, which starts or ends the drive
; address space.  .DRIVE takes an optional address that the code runs at in
; the drive (as with .RORG).  .ENDDRIVE moves the virtual PC back to the host
; address that follows the drive code
; IN:
;   - .A:       0 for .DRIVE, 1 for .ENDDRIVE
;   - zp::line: the directive's operand
; OUT:
;   - .A: ASM_DIRECTIVE or error code
;   - .C: set on error
.proc directive
@pc=drive_newpc
	sta pending
	cmp #$00
	bne @chkverify

	; .DRIVE: the PC is unchanged unless an address is given
	ldxy zp::virtualpc
	stxy @pc

	; evaluate .DRIVE's address (if given)
	ldy #$00
	lda (zp::line),y
	beq @chkverify
	cmp #';'
	beq @chkverify
	CALLMAIN expr::eval
	jcs @badaddr
	stxy @pc
	lda expr::kind
	cmp #VAL_ABS
	jne @notconst

@chkverify:
	lda zp::verify
	jne @done		; only validating, no side effects

	; both directives require an absolute (.ORG) context
	lda __asm_segmentid
	cmp #SEG_ABS
	jne @notabs

	lda pending
	bne @enddrive

	; .DRIVE: save host PCs and open drive address space
	lda drivescope
	lsr
	jcs @nested
	ldxy zp::virtualpc
	stxy drive_vpc
	ldxy zp::asmresult
	stxy drive_pc
	inc drivescope
	bne @setpc		; branch always

@enddrive:
	lda drivescope
	lsr
	bcc @nodrive
	dec drivescope
	jsr record_fragment

	; resume host PC: .DRIVE's PC + size of the drive code
	sec
	lda zp::asmresult
	sbc drive_pc
	tax
	lda zp::asmresult+1
	sbc drive_pc+1
	tay
	txa
	clc
	adc drive_vpc
	sta @pc
	tya
	adc drive_vpc+1
	sta @pc+1

@setpc:	; in pass 2, end the block at the old PC
	jsr is_gen_pass
	beq :+
	ldxy zp::virtualpc
	jsr end_block

:	ldxy @pc
	stxy zp::virtualpc

	; in pass 2, start a block in new address space at the new PC
	jsr is_gen_pass
	beq @done
	ldxy __asm_linenum
	stxy srcline
	lda #SEG_ABS
	jsr set_seg_id
	ldxy zp::virtualpc
	jsr new_block
	bcs @ret

@done:	lda #ASM_DIRECTIVE
	RETURN_OK

@notconst:
	lda #ERR_UNRESOLVABLE_LABEL	; forward reference
	ldx expr::segment
	beq @badaddr			; SEG_UNDEF
	lda #ERR_CANNOT_REDUCE		; relocatable value

@badaddr:
	; open the scope anyway so that .ENDDRIVE doesn't also fail
	ldx zp::verify
	bne @err
	pha
	lda drivescope
	lsr
	bcs :+			; already open
	inc drivescope
:	pla
@err:	sec
	rts
@notabs:
	RETURN_ERR ERR_DRIVE_NOT_ABSOLUTE
@nested:
	RETURN_ERR ERR_NESTED_DRIVE
@nodrive:
	RETURN_ERR ERR_ENDDRIVE_WITHOUT_DRIVE
@ret:	rts
.endproc

;*******************************************************************************
; RECORD FRAGMENT
; In pass 2, records where the drive code that .ENDDRIVE ends is stored in the
; host's memory, so that the drive's copy can be verified against it
; IN:
;   - drive_newpc: the drive address the code was assembled for (by .DRIVE)
.proc record_fragment
@frag=r0
	lda zp::pass
	cmp #$02
	bne @done

	; drive start, host start, length (asmresult - host start)
	ldxy drive_newpc
	stxy @frag
	ldxy drive_pc
	stxy @frag+2
	sec
	lda zp::asmresult
	sbc drive_pc
	sta @frag+4
	lda zp::asmresult+1
	sbc drive_pc+1
	sta @frag+5
	ora @frag+4
	beq @done		; no drive code

	CALL FINAL_BANK_DRVDBG, drvdbg::add_frag
@done:	rts
.endproc

;*******************************************************************************
; IS GEN PASS
; Checks if debug info is being generated (pass 2 with debug info enabled)
; OUT:
;   - .Z: clear if debug info is being generated
.proc is_gen_pass
	lda zp::gendebuginfo
	beq @done
	lda zp::pass
	cmp #$01
	beq @no
	lda #$01
@done:	rts
@no:	lda #$00
	rts
.endproc

;*******************************************************************************
; DRIVE SPACE
; Places every block of the current pass in the drive's address space, as if
; the whole program were inside .DRIVE (for assembling directly to the drive).
; NOTE: cleared by asm::startpass
.proc drive_space
	lda #$80
	ora drivescope
	sta drivescope
	rts
.endproc

;*******************************************************************************
; START PASS
; Resets the drive address space and the lexical scopes for a new pass
.proc startpass
	lda #$00
	sta drivescope
	JUMP FINAL_BANK_SYMBOLS, lbl::namespace_reset
.endproc

;*******************************************************************************
; END PASS
; Checks that the drive address space and all scopes were closed
; OUT:
;   - .A: error code (if .C is set)
;   - .C: set if a .DRIVE or scope was left unclosed
.proc endpass
	lda drivescope
	lsr
	bcc :+
	RETURN_ERR ERR_UNCLOSED_DRIVE
:	JUMP FINAL_BANK_SYMBOLS, lbl::namespace_check
.endproc

;*******************************************************************************
; SET FILE
; Sets the active file-id to the the ID for given filename.
; If no file-id exists for the provided filename, one is first created.
; The filename given is assumed to be in the main bank
; IN:
;   - .XY: the 0-terminated file to set as the current file
; OUT:
;   - .A: the ID of the file that was activated
;   - .C: set on error
.proc set_file
	jsr get_fileid	; get the file ID (if the file is already stored)
	bcc :+		; if an ID was found, no need to copy filename
	jsr set_name	; copy the filename and get its new ID
	bcs @done	; if we failed to name the file, return the error
:	sta file	; store the ID as the active file ID
	clc		; ok
@done:	rts
.endproc

;*******************************************************************************
; SET NAME
; Adds a new entry to the file table with the given filename
; IN:
;   - .A:  available ID returned by get_fileid
;   - .XY: the filename to add to the file table
; OUT:
;   - .A: the ID assigned to the new file
;   - .C: set if the file table is full or the filename is empty or too long
.proc set_name
	cmp #MAX_FILES
	bcc :+
	RETURN_ERR ERR_MAX_FILES_EXCEEDED
:	pha
	jsr write_name		; write the name to the new entry's slot
	bcc @claim
	tax
	pla
	txa
@err:	rts
@claim:	pla
	; fall through to claim_file
.endproc

;*******************************************************************************
; CLAIM FILE
; Increases the file count if this ID extends the table
; IN:
;   - .A: allocated file ID
; OUT:
;   - .A: allocated file ID
;   - .C: clear
.proc claim_file
	cmp numfiles
	bne @done
	inc numfiles
@done:	clc
	rts
.endproc

;*******************************************************************************
; FIND UNNAMED
; Finds a directory slot with an empty filename and the given buffer tag
; IN:
;   - .A: buffer number plus one, or zero for a released slot
; OUT:
;   - .A:       matching ID, or the next unused ID
;   - zp::str0: address of the slot
;   - .C:       set if there was no match
.proc find_unnamed
@tag = debugtmp
	sta @tag
	lda #$00
@next:
	jsr get_filename_addr
	stxy zp::str0
	tax
	bcs @end

	; match the empty filename and its buffer tag
	ldy #$00
	lda (zp::str0),y
	bne @used
	iny
	lda (zp::str0),y
	cmp @tag
	beq @found
@used:	inx
	txa
	bne @next
@found:	clc
@end:	txa
	rts
.endproc

;*******************************************************************************
; RENAME FILE
; Renames an existing entry in the file table to the given name.
; Unlike set_name, no new file ID is created; debug info that references the
; given ID (blocks, breakpoints, etc.) now maps to the new name.
; IN:
;   - .A:  the debug file ID of the entry to rename
;   - .XY: the new filename for the entry
; OUT:
;   - .A: the ID of the file that was renamed
;   - .C: set if the ID doesn't exist or the filename is empty or too long
.proc rename_file
	cmp numfiles		; does an entry exist for the given ID?
	bcs @invalid		; if not -> error
	pha			; save the file ID
	jsr write_name		; write the new name to the entry's slot
	bcs @err
	pla			; restore the file ID
	RETURN_OK

@err:	tax			; save the error code
	pla			; clean up the saved file ID
	txa			; restore the error code
	sec
	rts

@invalid:
	RETURN_ERR ERR_FILE_NOT_FOUND
.endproc

;*******************************************************************************
; WRITE NAME
; Writes the given filename to the file table slot for the given file ID
; IN:
;   - .A:  the file ID of the slot to write to
;   - .XY: the filename to write (must reside in the MAIN bank)
; OUT:
;   - .C: set if the filename is empty or too long
.proc write_name
.ifdef vic20
@filename = ram::src
@dst      = ram::dst
.else
@filename=r2
@dst=r4
.endif
	stxy @filename
	jsr get_filename_addr	; get the destination address for ID
	stxy @dst
	ldxy @filename		; restore filename
	CALLMAIN str::len

	; make sure the filename is not empty (an empty name terminates the
	; file list in dumped debug info)
	cmp #$00
	beq @invalid

	; make sure the filename (and terminating 0) fits in the file table
	cmp #MAX_FILENAME_LEN
	bcs @invalid

	ldx #$00
	stx __src_file_cache_tag	; debug names are about to change

.ifdef vic20
	; bytes to copy = strlen(@filename)+1
	tax
	inx
	ldy #$00
	lda #FINAL_BANK_DEBUG			; dest bank
	sta ram::dst+2
	lda #FINAL_BANK_MAIN			; source bank
	sta ram::src+2
	CALLMAIN ram::copy
.else
	tay			; .Y = index of terminating 0 (copy len..0)
:	lda (@filename),y
	sta (@dst),y
	dey
	bpl :-
.endif
	RETURN_OK

@invalid:
	RETURN_ERR ERR_FILENAME_TOO_LONG
.endproc

;*******************************************************************************
; HEADER ADDR
; Returns the address of the block header for the given ID
; IN:
;   - .A: the ID of the block to get
; OUT:
;   - .XY: the address of the requested header
; CLOBBERS:
;   - r0-r1, debugtmp
.proc header_addr
@id2=r0		; ID*2
@id4=debugtmp	; ID*4
	ldx #$00
	stx @id2+1

	; multiply block number by SIZEOF_BLOCK_HEADER (16-bit result)
	asl			; *2
	sta @id2
	rol @id2+1

	asl			; *4
	sta @id4
	lda @id2+1
	rol
	sta @id4+1

	lda @id4
	asl			; *8
	tax
	lda @id4+1
	rol
	tay			; .Y = MSB of ID*8
	txa			; .A = LSB of ID*8

	;clc
	adc @id4		; *12
	bcc :+
	iny			; carry into MSB
	clc
:	adc @id2		; *14
	bcc :+

	iny			; MSB++
	clc

:	; add the base address of the header table
	adc #<blockheaders
	tax			; .X = LSB of header address
	tya			; .Y = ID*8  (MSB)
	adc @id4+1		; .Y = ID*12 (MSB)
	adc @id2+1		; .Y = ID*14 (MSB)
	adc #>blockheaders
	tay			; .Y = MSB of header address
	rts
.endproc

;*******************************************************************************
;*******************************************************************************
; GET BLOCK BY ID
; Returns the start and stop addresses of a block by its ID.
; ID's are sequential, so to iterate over all blocks, you can call this
; routine with an incrementing counter over the range [0, numblocks)
; IN:
;  .A: the ID of the block to get
; OUT:
;  block:      the address of the block data
;  blockstart: the start address of the block
;  blockstop:  the stop address of the block
;  file:       the file ID used by the block
;  line:       the address of the line data for the block
;  numlines:   the number of lines in the block
;  srcline:    initialized to the first line in the block
;  .C:         set if the block doesn't exist, clear on success
.proc get_block_by_id
	cmp numblocks
	bcs @done	; return error

	; multiply block number by sizeof(blockdata)
	jsr header_addr
	stxy block

; copy the header state for the block:
; start addr, stop addr, base line, # lines, file id, program addr
	LOADBLK block, blockstate, SIZEOF_BLOCK_HEADER

	; initialize line/address values to the base for the block
	lda blockstart
	sta addr
	lda blockstart+1
	sta addr+1

	lda blocklinebase
	sta srcline
	lda blocklinebase+1
	sta srcline+1

	; initialize line program for the block
	lda progstart
	sta line
	lda progstart+1
	sta line+1

	; compute linestop by adding numlines to linebase and subtracting 1
	lda linestop		; numlines
	clc
	adc blocklinebase
	sta linestop
	lda linestop+1		; numlines+1
	adc blocklinebase+1
	sta linestop+1
	decw linestop

	clc	; OK
@done:	rts
.endproc

;*******************************************************************************
; ADVANCE
; Runs one command in the active line program
; Updates the line pointer to point to the next line in the active file.
; OUT:
;  - line: set to the location of the next line in the code
;  - addr: set to the line that's mapped to line
;  - .C:   set if there are no lines left in the active block (block)
.proc advance
	ldy #$00
	LOADB_Y line
	beq @extended_i	; if opcode is 0, this is an extended instruction

@basic_i:
	; decode the opcode; top 4 bits contain PC offset and bottom 4 line
	pha		; save instruction
	and #$0f	; get line offest and add it to the current line
	clc
	adc srcline
	sta srcline
	bcc :+
	inc srcline+1

:	pla		; restore instruction
	lsr		; get PC offset and add it to the current address
	lsr
	lsr
	lsr
	clc
	adc addr
	sta addr
	jcc @ok
	inc addr+1
	jcs @ok		; branch always

@extended_i:
	incw line	; move line program PC to byte 2 of opcode
	LOADB_Y line	; get byte 2 of opcode
	jeq @end	; if byte 2 is 0, we're at the end of the program

	incw line	; move to operand

	cmp #OP_SET_ADDR
	bne :+
@setaddr:
	LOADB_Y line
	sta addr
	incw line
	LOADB_Y line
	sta addr+1
	jmp @ok

:	cmp #OP_ADVANCE_LINE
	bne :+
@adv_line:
	LOADB_Y line		; LSB of amount to advance
	clc
	adc srcline		; + current line value (LSB)
	sta srcline
	incw line
	LOADB_Y line		; MSB of amount to advance
	adc srcline+1		; + current line (MSB)
	sta srcline+1
	jmp @ok

:	cmp #OP_ADVANCE_ADDR
	bne :+
@adv_addr:
	LOADB_Y line
	clc
	adc addr
	sta addr
	incw line
	LOADB_Y line
	adc addr+1
	sta addr+1
	jmp @ok

:	cmp #OP_SET_PC
	bne @end	; invalid opcode
@set_pc:
	LOADB_Y line
	sta addr
	incw line
	LOADB_Y line
	sta addr+1
@ok:	incw line
	RETURN_OK

@end:	sec		; flag end of porgram
	rts
.endproc

;*******************************************************************************
; COMPARE
; Compares the strings in (str0) to the buffer @ $120
; IN:
;  zp::str0: one of the strings to compare
;  $120:     the string to compare to
; OUT:
;  .Z: set if the strings are equal
.proc strcompare
@buff=$120
	ldy #$00
@l0:	lda (zp::str0),y
	cmp @buff,y		; compare it with the string in this bank
	bne @done		; not equal

@next:	cmp #$00		; are we at the terminating 0?
	beq @done		; if so, return
	iny			; next char
	bne @l0
	lda #$ff		; not equal
@done:	rts
.endproc

;*******************************************************************************
; PREPARE FILES
; Build the per-object file map: find the distinct GLOBAL file ids that this
; assembly's blocks reference and assign them 0-based LOCAL ids from both
; debug blocks and symbol definitions
; CLOBBERS:
;  - .A/.X/.Y
;  - r2, r6, r8
.proc prepare_files
	lda #$00
	beq prepare_file_map
.endproc

;*******************************************************************************
; PREPARE OBJECT FILES
; Maps source files referenced by debug blocks and resolved symbols
.export __debug_prepare_object_files
.proc __debug_prepare_object_files
	lda #$01
	; fall through to prepare_file_map
.endproc

;*******************************************************************************
; PREPARE FILE MAP
; Assigns local file IDs to the sources needed by a symbol dump.  Only the
; main unit's blocks are scanned
; IN:
;   - .A: zero for all live symbols or nonzero for resolved symbols
.proc prepare_file_map
@dbgi=r2
@cnt=r6
@symbol=r8
	pha
	lda #$00
	sta numobjfiles
	jsr main_blocks
	beq @symbols
	sta @cnt

	lda #$00
	jsr header_addr
	stxy @dbgi
@scanfile:
	ldy #BLOCK_FILE_ID
	LOADB_Y @dbgi		; .A = block's GLOBAL file id
	jsr map_objfile		; add it to objfilemap (if not already present)

	lda @dbgi		; advance to the next block header
	clc
	adc #SIZEOF_BLOCK_HEADER
	sta @dbgi
	bcc :+
	inc @dbgi+1
:	dec @cnt
	bne @scanfile

@symbols:
	; Constants may live in files with no executable debug blocks.
	ldxy #$0000
	stxy @symbol
@symbol_loop:
	ldxy @symbol
	cmpw lbl::num
	beq @done

	; skip unresolved symbols when building an object file map
	pla
	pha
	beq @location
	CALLMAIN lbl::getsegment
	bcs @next_symbol
	cmp #SEG_UNDEF
	beq @next_symbol
	ldxy @symbol
@location:
	CALLMAIN lbl::get_line
	cpx #$00
	bne @symbol_file
	cpy #$00
	beq @next_symbol

	; add only named source files to the saved map
@symbol_file:
	cmp numfiles
	bcs @next_symbol
	jsr __debug_scratch_buffer
	bcc @next_symbol
	jsr map_objfile
@next_symbol:
	incw @symbol
	jmp @symbol_loop
@done:	pla
	rts
.endproc

;*******************************************************************************
; WRITE FILES
; Write the prepared filename list in local-ID order, with an empty terminator.
; CLOBBERS:
;   - .A/.X/.Y
;   - r0, r6
.proc dump_files
@name=r0
@cnt=r6
;-------------------------------------------------------------------------------
; dump the filenames used by this object (in LOCAL-id order)
	lda #$00
	sta @cnt		; @cnt = local file id being written
	ldx numobjfiles
	beq @filesdone
@fnames:
	ldx @cnt
	lda objfilemap,x	; map local id -> global id
	jsr get_filename	; .XY = filename (0-terminated) in shared RAM
	stxy @name

	; write the filename (with terminating 0) to the object file
	ldy #$00
:	lda (@name),y
	jsr krn::chrout
	iny
	cmp #$00
	bne :-

	inc @cnt		; next local file id
	lda @cnt
	cmp numobjfiles
	bne @fnames

@filesdone:
	lda #$00
	jsr krn::chrout		; write 0 to terminate filename list

	RETURN_OK
.endproc

;*******************************************************************************
; DUMP
; Dumps the debug info in memory to the open file
.export __debuginfo_dump
.proc __debuginfo_dump
	jsr prepare_files
	; fall through to __debug_dump_prepared
.endproc

;*******************************************************************************
; DUMP PREPARED
; Writes debug information with the file map used by the symbol records.
; Only the main unit's blocks and line program are written
; IN:
;   - output channel: open destination file
; OUT:
;   - .C: set on error
.export __debug_dump_prepared
.proc __debug_dump_prepared
@name=r0
@dbgi=r2
@progstart=r4
@progend=r4		; end of main line program (after the headers)
@cnt=r6
	jsr dump_files

;-------------------------------------------------------------------------------
; dump the BLOCK headers
	; write the number of blocks in the main unit
	jsr main_blocks
	jsr krn::chrout

	; dump each header
	tax			; .X = number of main blocks
	jeq @done		; if no BLOCKS, we're done
	sta @cnt

	lda #$00
	jsr header_addr
	stxy @dbgi

;-------------------------------------------------------------------------------
; dump the header for the block
@dump_block_header:
	ldy #$00
@hloop:	cpy #BLOCK_FILE_ID
	beq @idtranslate
	LOADB_Y @dbgi
	jmp @hput

@idtranslate:
	; translate the byte from the header (global file ID) to the local ID
	LOADB_Y @dbgi		; .A = GLOBAL file id
	jsr local_objfile	; get object-LOCAL id

@hput:	jsr krn::chrout
	iny
	cpy #SIZEOF_BLOCK_HEADER_OBJ
	bne @hloop

	; calculate the size of the line program for the block
	; (progstop-progstart)

	;ldy #BLOCK_LINE_PROG
	LOADB_Y @dbgi
	sta @progstart
	iny
	LOADB_Y @dbgi
	sta @progstart+1
	iny
	LOADB_Y @dbgi
	sbc @progstart
	php
	jsr krn::chrout		; write the LSB of the size
	iny
	LOADB_Y @dbgi
	plp
	sbc @progstart+1
	jsr krn::chrout		; write the MSB of the size

	lda @dbgi
	clc
	adc #SIZEOF_BLOCK_HEADER
	sta @dbgi
	bcc :+
	inc @dbgi+1

:	dec @cnt
	bne @dump_block_header

;-------------------------------------------------------------------------------
; dump the line program data for the BLOCK
@progdata:
	; get end of main line program from its last block's header
	jsr main_blocks
	sec
	sbc #$01
	jsr header_addr
	stxy @dbgi
	ldy #BLOCK_PROG_STOP_ADDR
	LOADB_Y @dbgi
	sta @progend
	iny
	LOADB_Y @dbgi
	sta @progend+1

	; write all bytes between debuginfo and end of main line program
	lda #<debuginfo
	sta @dbgi
	lda #>debuginfo
	sta @dbgi+1
	bne @chk		; check if bot == top before looping

:	ldy #$00
	LOADB_Y @dbgi
	jsr krn::chrout
	incw @dbgi
@chk:	ldxy @dbgi
	cmpw @progend
	bne :-

@done:	RETURN_OK
.endproc

;*******************************************************************************
; MAIN BLOCKS
; Returns the number of blocks in the main unit (unit 0).  When there is no
; unit table, every block is implictly part of "main".
; OUT:
;   - .A: number of blocks in the main unit (0 if there is no main unit)
;   - .Z: set if the main unit has no blocks
.proc main_blocks
	lda numunits
	beq @all		; no units: every block is main's

	lda unit_flags
	and #UNIT_MAIN
	beq @done		; unit 0 isn't main: no main blocks

	; unit 0's count is final unless it is the open (newest) unit
	lda unit_open
	beq @closed
	ldx numunits
	dex
	bne @closed

	; unit 0 is open: count from its first block to the newest
	lda numblocks
	sec
	sbc unit_firsts
	rts

@closed:
	lda unit_counts
	rts

@all:	lda numblocks
@done:	rts
.endproc

;*******************************************************************************
; MAP OBJFILE
; Adds the given GLOBAL file id to the per-object file map (objfilemap) if it is
; not already present
; IN:
;   - .A: global file id
; CLOBBERS: .X
.proc map_objfile
	ldx numobjfiles
	beq @add		; empty map -> add as local id 0
	ldx #$00
:	cmp objfilemap,x
	beq @done		; already mapped -> nothing to do
	inx
	cpx numobjfiles
	bne :-

@add:	; not mapped, add to table
	cpx #MAX_FILES
	bcs @done		; table full (should not happen) -> ignore
	sta objfilemap,x
	inc numobjfiles

@done:	rts
.endproc

;*******************************************************************************
; LOCAL OBJFILE
; Returns the object-LOCAL file id for the given GLOBAL file id from objfilemap
; IN:
;   - .A: the global file id
; OUT:
;   - .A: the local file id (0 if not found; should not happen)
; CLOBBERS: .X (.Y is preserved)
.proc local_objfile
	ldx numobjfiles
	beq @missing
	ldx #$00
:	cmp objfilemap,x
	beq @found
	inx
	cpx numobjfiles
	bne :-
@missing:
	lda #$00
	rts
@found:	txa
	rts
.endproc

;*******************************************************************************
; DUMP SYMBOL FILE
; Writes the object-local file byte or an empty location for an unnamed buffer
; IN:
;   - .A: file ID and assembled flag
;   - .Y: file offset within the record
; OUT:
;   - .Y: offset of the last byte written
.export __debug_dump_symbol_file
.proc __debug_dump_symbol_file
	sty debugtmp
	pha
	and #LABEL_FILE_MASK
	jsr __debug_scratch_buffer
	ldy debugtmp
	bcc @unnamed

	; combine the local file ID with the assembled flag
	jsr local_objfile
	sta zp::label_fileid
	pla
	and #LABEL_ASSEMBLED
	ora zp::label_fileid
	jmp krn::chrout

	; write a zero file ID and line number for an unnamed buffer
@unnamed:
	pla
	and #LABEL_ASSEMBLED
	jsr krn::chrout
	iny
	lda #$00
	jsr krn::chrout
	iny
	lda #$00
	jmp krn::chrout
.endproc

;*******************************************************************************
; LOAD FILES
; Read a saved filename list and merge names into the session's file table.
; CLOBBERS:
;   - .A/.X/.Y
;   - $100-$12f
.proc load_files
@filename=$100
;-------------------------------------------------------------------------------
; load the file table and map ids to global ids
@load_files:
	lda #$00
	sta numloadedfiles
@mapfile:
	; read a filename into the filename buffer
	ldy #$00
:	jsr krn::readst
	bne @ioerr
	jsr krn::chrin
	sta @filename,y
	iny
	cmp #$00
	beq :+			; if 0, we're at the end of the filename
	cpy #MAX_FILENAME_LEN	; is there room for more chars?
	bcc :-			; keep reading if so
	RETURN_ERR ERR_FILENAME_TOO_LONG

:	cpy #$01		; was filename empty?
	beq @done	; if so, we're at end of list

	; generate the ID for the file
	ldxy #@filename
	jsr set_file
	jcs @ret		; return error (e.g. too many files)
	ldx numloadedfiles
	cpx #MAX_FILES		; is there room in the file map?
	bcc :+			; (guards against malformed file input)
	RETURN_ERR ERR_MAX_FILES_EXCEEDED
:	sta filemap,x
	inc numloadedfiles
	bne @mapfile

@done:	clc
@ret:	rts
@ioerr:	RETURN_ERR ERR_IO_ERROR
.endproc

;*******************************************************************************
; GLOBAL FILE
; Translate a saved file ID in .A to the session ID.
; OUT:
;   - .C: set if ID is outside the loaded table
.proc global_file
	cmp numloadedfiles
	bcs @badfile
	tax
	lda filemap,x
	clc
	rts
@badfile:	RETURN_ERR ERR_FILE_NOT_FOUND
.endproc

;*******************************************************************************
; LOAD
; Loads the debug info from file to the current debug info state.
; If the relocate flag is set (linking), the loaded BLOCKs are appended to
; the existing debug info and their addresses are offset by their SEGMENT
; base addresses.  Some link context is assumed to be set up for this:
;  - map of local (object context) segment id's to segment names
;  - map of global (linker context) segment names to id's
;  - map of global (linker context) base addresses for segments
; If the relocate flag is clear (absolute load), all existing debug info is
; replaced by the loaded debug info, which is recorded as the MAIN unit.
; The file table persists in both cases (see initonce); loaded filenames are
; merged into it.
; IN:
;   - .A: relocate flag: !0=relocate segments, 0=absolute load
; OUT:
;   - .C: set on error
.export __debuginfo_load
.proc __debuginfo_load
@header    = r0
@freeptr   = r0
@offset    = r2		; name lookups use r0/r1, leaving this pair intact
@block_i   = zp::tmp10
@nblocks   = zp::tmp11
@relocate  = zp::tmp12
@progstart = zp::tmp14
@filemap   = filemap
	sta @relocate
	cmp #$00
	bne @load		; if relocating (linking), append to existing
	jsr init		; absolute load: replace existing debug info

	; record the loaded blocks as the MAIN unit
	lda #UNIT_NO_FILE
	ldx #UNIT_MAIN
	jsr begin_unit
	jsr @load

	; close the unit
	php			; save result
	pha
	jsr end_unit
	pla			; restore result
	plp
	rts

@load:	ldxy freeptr
	stxy @progstart

	jsr load_files
	jcs @ret

;-------------------------------------------------------------------------------
; load the BLOCK data
@load_blocks:
	jsr krn::chrin		; read number of blocks in this file
	cmp #$00
	bne :+
	RETURN_OK		; no blocks

:	; append this file's blocks to any that are already loaded
	ldx numblocks
	stx @block_i		; start at the first free block index
	sta @nblocks		; save the number of blocks left to load
	clc
	adc numblocks		; new total = existing + count for this file
	jcs @toomany		; if more than 255 total blocks -> error
@load_block:
	; load the BLOCK header
	ldy #$00
:	jsr krn::chrin
	sta blockstate,y
	iny
	cpy #SIZEOF_BLOCK_HEADER_OBJ
	bne :-

	; load the line program size and compute its stop address based on
	; current freeptr
	lda freeptr
	sta progstart
	lda freeptr+1
	sta progstart+1

	jsr krn::chrin		; read size LSB
	clc
	adc freeptr
	sta progstop		; store stop address LSB (BLOCK_PROG_STOP_ADDR)
	php
	jsr krn::chrin		; read size MSB
	plp
	adc freeptr+1
	jcs @toomany		; if we wrapped past $ffff -> error
	sta progstop+1		; store stop address MSB

	; make sure the line program will fit in the debug info buffer
	ldxy progstop
	cmpw #debuginfo_end
	beq @commit		; == end of buffer: fits exactly
	jcs @toomany		; > end of buffer -> out of memory

@commit:
	; the program fits; commit the new freeptr
	lda progstop
	sta freeptr
	lda progstop+1
	sta freeptr+1

	; map the local (object file) file id to the global one
	; this is needed even for absolute loads: the file table persists, so
	; global file ids may not match the ids local to the loaded file
	ldx file
	cpx numloadedfiles	; is the local file id one that was loaded?
	jcs @badfile		; if not -> corrupt debug info
	lda @filemap,x
	sta file

	; check if we should do relocation (for linking)
	lda @relocate
	beq @relocate_done

	; if SEG_DRIVE ($fe) or SEG_ABS ($ff), no relocation will be applied
	lda seg_id
	cmp #SEG_DRIVE
	bcs @relocate_done

	; get the address of the object-local fragment we're dealing with
	CALL FINAL_BANK_LINKER, obj::fragment_run
	stxy @offset
	lda seg_id
	; look up global SEGMENT id and replace the LOCAL one with it
	CALL FINAL_BANK_LINKER, obj::get_segment_name_by_id
	bcc :+
	RETURN_ERR ERR_UNKNOWN_SEGMENT	; no name for this block's segment id
:	CALL FINAL_BANK_LINKER, link::segid_by_name
	bcc :+
	RETURN_ERR ERR_UNKNOWN_SEGMENT	; segment name not in the link config
:	sta seg_id

	; add the offset for the SEGMENT to the value from the header
	lda blockstart
	clc
	adc @offset
	sta blockstart
	lda blockstart+1
	adc @offset+1
	sta blockstart+1

	; also add the SEGMENT address base to the stop address
	lda blockstop
	clc
	adc @offset
	sta blockstop
	lda blockstop+1
	adc @offset+1
	sta blockstop+1

@relocate_done:
	; write the modified header to its stable location
	lda @block_i
	jsr header_addr
	stxy @header
	STOREBLK blockstate, @header, SIZEOF_BLOCK_HEADER

	; the header is written; the block may now be safely counted
	inc numblocks

@next_block:
	inc @block_i
	dec @nblocks		; any more blocks to load for this file?
	jne @load_block

	; where freeptr ended is the new top of the program
	ldxy freeptr
	stxy progstop

	; make sure the line program data fits in the debug info buffer
	cmpw #debuginfo_end
	beq @load_program	; progstop == end of buffer: fits exactly
	bcc @load_program	; progstop < end of buffer: fits
	RETURN_ERR ERR_OOM

;-------------------------------------------------------------------------------
; load the line program data for the BLOCKs
@load_program:
	ldxy @progstart
	stxy @freeptr
	cmpw progstop
	beq @done		; no line program data -> done

	ldy #$00
:	jsr krn::chrin		; load byte
	STOREB_Y @freeptr	; store it

	; check if we're at the end (@freeptr == progstop)
	; and if we're not, repeat til we are
	incw @freeptr
	lda @freeptr
	cmp progstop
	bne :-
	lda @freeptr+1
	cmp progstop+1
	bne :-

@done:	RETURN_OK

@toomany:
	RETURN_ERR ERR_OOM	; too many blocks / debug info too big
@badfile:
	RETURN_ERR ERR_FILE_NOT_FOUND	; block references an invalid file id
@ret:	rts		; return with error from set_file
.endproc
