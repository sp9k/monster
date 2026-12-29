;*******************************************************************************
; LABELS.ASM
; This file defines procedures for creating and retrieving labels.
;
; ------------------------------------------------------------------------------
; LABELS OVERVIEW
; The hash table resolves exact names. The alphabetical index contains the IDs
; of live labels and is updated as definitions change. The address index is
; rebuilt when sorted addresses are requested after a change.
;
; The buckets, scopes, and anonymous labels are stored in the SYMBOLS bank.
; Records, hash-chain nodes, indexes and names are stored in a separate
; contiguous pool of memory (see symbolpages.asm).
;
; ------------------------------------------------------------------------------
; ANONYMOUS LABELS OVERVIEW
; Anonymous labels are simpler than named ones.  They are stored as a
; sorted list of addresses.  Because they are so compact, it is preferable
; to use them when possible.
; The list is sorted on insertion, meaning it is a good idea to assemble from
; the lowest address.
;*******************************************************************************

;*******************************************************************************
; LABEL STRUCT
; The label structure uses the following layout
; 0 FLAGS
;   bitfield of metadata about symbol (1 byte)
;   bits:
;     0:   mode (0=zeropage, 1=absolute)
;     1-7: segment-id
; 1 HASH
;   precomputed hash value            (2 bytes)
; 3 ADDR
;   symbol address                    (2 bytes)
; 5 ID
;   symbol id                         (2 bytes)
; 7 NAME
;   word offset into name pool        (2 bytes)
; 9 FILE
;   bits 0-6: id of file containing label
;   bit 7: assembled value available (clear for source-only discovery)
; 10 LINE
;   line number of label definition   (2 bytes)
;*******************************************************************************

;*******************************************************************************
; field offsets for LABEL
LABEL_FLAGS = 0
LABEL_HASH  = 1
LABEL_ADDR  = 3
LABEL_ID    = 5
LABEL_NAME  = 7
LABEL_FILE  = 9
LABEL_LINE  = 10

;*******************************************************************************
; LIST NODE STRUCT
; Labels are stored in linked-lists that each bucket in the hash map points to.
; The structure of this list's nodes is:
; 0 ADDR
;   address to this symbol's definition
; 2 NEXT
;   pointer to next symbol (or $0000 if end of list)
;*******************************************************************************

;*******************************************************************************
; field offsets for LIST
LIST_LABEL  = 0
LIST_NEXT   = 2

;*******************************************************************************
.include "asm.inc"
.import __asm_do_label
.include "codes.inc"
.include "debuginfo.inc"
.import __discover_reset
.include "config.inc"
.include "errors.inc"
.include "key.inc"
.include "keycodes.inc"
.include "expr.inc"
.include "fp.inc"
.include "kernal.inc"
.include "limits.inc"
.include "object.inc"
.include "ram.inc"
.include "macros.inc"
.include "macro.inc"
.include "target.inc"
.include "string.inc"
.include "symbolpages.inc"
.include "working.inc"
.include "zeropage.inc"

.macpack longbranch

;*******************************************************************************
; ZEROPAGE
label   = zp::labels		; pointer to base label struct
; the following fields mirror the on-record layout (see LABEL_* offsets below):
; each is at label+2+LABEL_x, so a whole record loads in one block transfer
flags   = zp::labels+2		; FLAGS field for active symbol    (LABEL_FLAGS)
hash    = zp::labels+3		; precomputed hash value (2 bytes) (LABEL_HASH)
addr    = zp::labels+5		; ADDR field for active label      (LABEL_ADDR)
id      = zp::labels+7		; ID field for active label        (LABEL_ID)
name    = zp::labels+9		; pointer to NAME field for symbol (LABEL_NAME)
file_id = zp::labels+$b		; FILE field for active symbol     (LABEL_FILE)
lineno  = zp::labels+$c		; LINE field for active symbol     (LABEL_LINE)
list    = zp::labels+$e		; address to list of nodes for current bucket
listtop = zp::labels+$10	; address of free memory (next available list
bucket  = zp::labels+$12
temp    = zp::labels+$14	; temporary scratchpad

;*******************************************************************************
; CONSTANTS
ADD_NEW        = $00
ADD_REPLACE    = $01
ADD_DISCOVERED = $02

SCOPE_LEN  = 17		; legacy @-label/macro anchor (name + terminator)

; NOTE: BE CAREFUL CHANGING THIS
; BUCKETING LOGIC RELIES ON AN EXACT SIZE (BITS 8-11)
; INITIALIZATION ALSO RELIES ON PAGE ALIGNED SIZE (e.g. $1000)
NUM_BUCKETS = 2048	; number of buckets for the symbol hash map

MAX_SCOPES         = 4

SIZEOF_LABEL           = 12
SIZEOF_LABEL_LIST_NODE = 4

SEG_ABS = $ff
SEG_DRIVE = $fe	; debug-info blocks only (see labels.inc)
SEG_FLOAT = $7e
SEG_FLOAT_PACKED = $7d

;*******************************************************************************
.export __label_clr
.export __label_add
.export __label_find
.export __label_by_addr
.export __label_by_addr_nth
.export __label_by_id
.export __label_dump
.export __label_isvalid
.export __label_get_addr
.export __label_get_name
.export __label_get_line
.export __label_load
.export __label_is_local
.export __label_set
.export __label_address
.export __label_address_by_id
.export __label_setscope
.export __label_popscope
.export __label_addanon
.export __label_get_fanon
.export __label_get_banon
.export __label_index
.export __label_id_by_addr_index
.export __label_addrmode
.export __label_get_segment
.export __label_set_addr
.export __label_id_by_alpha_index

;*******************************************************************************
; Label JUMP table
.macro LBLJUMP proc
	BANK_ENTRY label_table, "LABELS", proc
.endmacro

.RODATA
BANK_TABLE label_table, FINAL_BANK_SYMBOLS, "LABELS"

__label_clr:               LBLJUMP clr
__label_add:               LBLJUMP add
__label_find:              LBLJUMP find
__label_by_addr:           LBLJUMP by_addr
__label_by_addr_nth:       LBLJUMP by_addr_nth
__label_by_id:             LBLJUMP by_id
__label_isvalid:           LBLJUMP is_valid
__label_get_name:          LBLJUMP get_name
__label_get_addr:          LBLJUMP getaddr
__label_is_local:          LBLJUMP is_local
__label_set:               LBLJUMP set
__label_address:           LBLJUMP address
__label_address_by_id:     LBLJUMP address_by_id
__label_setscope:          LBLJUMP set_scope
__label_popscope:          LBLJUMP pop_scope
__label_addanon:           LBLJUMP add_anon
__label_get_fanon:         LBLJUMP get_fanon
__label_get_banon:         LBLJUMP get_banon
__label_index:             LBLJUMP index
__label_id_by_addr_index:  LBLJUMP id_by_addr_index
__label_addrmode:          LBLJUMP addrmode
__label_get_segment:       LBLJUMP get_segment
__label_set_addr:          LBLJUMP setaddr
__label_dump:              LBLJUMP dump
__label_load:              LBLJUMP load
__label_id_by_alpha_index: LBLJUMP id_by_alpha_index
.ifdef c64
BANKED_CODE "EDITMAIN", FINAL_BANK_MAIN
.endif
__label_get_line:          LBLJUMP get_file_and_line
.export __label_remap_files
__label_remap_files:       LBLJUMP remap_files

.ifdef c64
BANKED_CODE "EDITMAIN", FINAL_BANK_MAIN
.else
.CODE
.endif
BANK_TABLE label_state_table, FINAL_BANK_SYMBOLS, "LABELS"
.export __label_discover, __label_find_value, __label_invalidate_file
__label_discover:          BANK_ENTRY label_state_table, "LABELS", discover
__label_find_value:        BANK_ENTRY label_state_table, "LABELS", find_value
__label_invalidate_file:   BANK_ENTRY label_state_table, "LABELS", invalidate_file

;*******************************************************************************
; paged address spaces
labels      = $0010
label_nodes = $0004
.assert MAX_LABELS = 4096, error, "paged indexes require 4096 symbols"
.assert MAX_FILES <= $80, error, "file IDs must fit below assembled bit"

label_addresses_sorted     = $2000
label_addresses_sorted_ids = label_addresses_sorted + MAX_LABELS*2
label_names_sorted         = label_addresses_sorted_ids + MAX_LABELS*2
label_names_sorted_ids     = label_names_sorted + MAX_LABELS*2

.ifdef vic20
ALPHA_BANK = FINAL_BANK_VIEWERS
.else
ALPHA_BANK = FINAL_BANK_DBGUI
.endif

.export labels, label_nodes, label_names_sorted

.segment "LABEL_BSS"
.export label_buckets
label_buckets: .res NUM_BUCKETS*2
scopes: .res SCOPE_LEN*MAX_SCOPES
MAX_NAMESPACES = $10
namespace_path:    .res MAX_LABEL_LEN+1
namespace_ends:    .res MAX_NAMESPACES
namespace_kinds:   .res MAX_NAMESPACES
namespace_anchors: .res MAX_NAMESPACES
located_lo:    .res MAX_FILES
located_hi:    .res MAX_FILES
addr_skip:     .byte 0	; exact matches left for BY ADDR NTH to skip
.export anon_addrs
anon_addrs: .res MAX_ANON*2
.assert * <= $4000, error, "symbol metadata must fit below the paging window"

.ifdef c64
.segment "DISCOVERY_VARS"
.endif
; One mutable range feeds the per-file queues in SYM_NODES. Each file owns
; its head and tail. Finished prefixes go back to the shared free list.
EDIT_BATCH_SIZE = $08
BUSY_RECORDS = $10	; show status for longer foreground symbol walks
edit_depth:       .byte $00
edit_file:        .byte $00
edit_prefix:      .word $0000
edit_end:         .word $0000
edit_delta:       .word $0000
edit_free:        .byte $00     ; recycled slot, negative if unused, $00 if full
edit_jobs:        .byte $00
; Preserve these four contiguous bytes when settling a different file.
work_file:        .byte $00
work_cursor:      .word $0000   ; next symbol ID in the descending file list
work_stop:        .byte $00     ; last slot in the batch, $00 between batches
edit_ready:       .res MAX_FILES/8
edit_slot_id:     .byte $00     ; reserved for the mutable range in edit_file
char_cache:       .res 3        ; file and line of the last character edit

;*******************************************************************************
; VARS (shared RAM)
.segment "SHAREBSS"
labelvars:
.export __label_num
__label_num: .word 0		; total number of labels

.export __label_numanon
__label_numanon:
numanon: .word 0		; total number of anonymous labels
.export __label_anon_cursor
__label_anon_cursor: .word 0	; next source-order anonymous label in object pass 2

scopesp:   .byte 0		; offset of next free scope (0 = no scope)
name_full: .byte 0		; all 128 KiB of name storage allocated
name_top:  .word 0		; word offset of the next free name-pool entry
address_index_dirty: .byte $00
labelvars_size=*-labelvars

.pushseg
.ifdef vic20
.segment "SHAREBSS2"
.endif
.export __label_indexed_count
__label_indexed_count: .word $0000
.ifdef vic20
.segment "LABEL_BSS"
.endif
dump_resolved: .byte $00	; omit unresolved symbols from program output
free_head: .word $0000		; first reusable ID, $ffff for an empty list
retired: .byte $00		; a source-only definition lost its location
.popseg

; Lexical scope state and lookup scratch are visible from every code bank.
.ifdef vic20
.segment "SHAREBSS2"
.else
.segment "BSS_NOINIT"
.endif
namespace_vars:
.export __label_namespace_depth
__label_namespace_depth:
namespace_depth:  .byte $00
namespace_len:    .byte $00
namespace_anchor: .byte $00
namespace_kind:   .byte $00
namespace_newlen: .byte $00
name_chars:       .byte $00
name_qualified:   .byte $00
name_len:         .byte $00
search_len:       .byte $00
search_depth:     .byte $00
search_parents:   .byte $00
namespace_vars_size = *-namespace_vars

.ifdef c64
.segment "DISCOVERY_VARS"
.endif
zero_id:    .word $0000    ; assembled integer at address zero, if any
value_only: .byte $00      ; select assembled values during scoped lookup

BANKED_SEG "LABELS", FINAL_BANK_SYMBOLS

;*******************************************************************************
; DISCOVERY LOAD / STORE
; Accesses a per-file counter in mapped VIC RAM or the C64 symbol REU bank.
; IN:
;   - .X: file ID
;   - .A: byte to store (STORE only)
; OUT:
;   - .A: loaded or stored byte
;   - .C: preserved
.macro DISCOVERY_LOAD table
.ifdef c64
	.if .xmatch(table, located_lo)
	jsr load_count::lo
	.else
	jsr load_count::hi
	.endif
.else
	lda table,x
.endif
.endmacro

.macro DISCOVERY_STORE table
.ifdef c64
	.if .xmatch(table, located_lo)
	jsr store_count::lo
	.else
	jsr store_count::hi
	.endif
.else
	sta table,x
.endif
.endmacro

.ifdef c64
;*******************************************************************************
; LOAD COUNT LO / HI
; Reads a byte of the per-file location count from the symbol REU bank.
; IN:
;   - .X: source file ID
; OUT:
;   - .A: count byte
;   - .C: preserved
.proc load_count
lo:	ldy #<located_lo
	sty temp
	ldy #>located_lo
	jmp count
hi:	ldy #<located_hi
	sty temp
	ldy #>located_hi
count:	sty temp+1
	txa
	tay
	LOADB_Y temp
	rts
.endproc

;*******************************************************************************
; STORE COUNT LO / HI
; Writes a byte of the per-file location count to the symbol REU bank.
; IN:
;   - .X: source file ID
;   - .A: count byte
; OUT:
;   - .C: preserved
.proc store_count
lo:	ldy #<located_lo
	sty temp
	ldy #>located_lo
	jmp count
hi:	ldy #<located_hi
	sty temp
	ldy #>located_hi
count:	sty temp+1
	pha
	txa
	tay
	pla
	STOREB_Y temp
	rts
.endproc
.endif

;*******************************************************************************
; READ NAME TOKEN
; Copies the symbol name and checks whether it contains a dot.
; IN:
;   - .XY: source name
; OUT:
;   - .XY: symbol name in sympage::scope_buffer
;   - .C:  set on error
;   - .A:  error code  (if error occurred)
.proc read_name_token
@src = temp
	stxy @src
	ldy #$00
	sty name_qualified
	ldx #$00

@scan:	lda (@src),y
	cmp #':'
	beq @colon
	cmp #';'
	beq @end
	jsr isseparator
	beq @end
	cmp #'.'
	bne @copy
	sta name_qualified

@copy:	sta sympage::scope_buffer,x
	inx
	beq @long
	iny
	bne @scan
@long:	RETURN_ERR ERR_LABEL_TOO_LONG

@colon: iny
	beq @long
	lda (@src),y
	cmp #':'
	beq @bad
	dey
@end:	cpx #$00
	beq @bad
	sty name_chars
	stx name_len
	lda #$00
	sta sympage::scope_buffer,x
	ldxy #sympage::scope_buffer
	RETURN_OK
@bad:	RETURN_ERR ERR_ILLEGAL_LABEL
.endproc

;*******************************************************************************
; PREFIX NAME
; Adds the scope prefix and checks the length of the full name.
; IN:
;   - .A: number of namespace_path bytes to prepend
;   - name_len: length of the name before adding the prefix
; OUT:
;   - .XY: qualified token in sympage::scope_buffer
;   - .C:  set on error
;   - .A:  ERR_LABEL_TOO_LONG on error
.proc prefix_name
@path = temp
	sta search_len
	clc
	adc name_len
	bcs @long
	cmp #MAX_LABEL_LEN+1
	bcs @long
	tax
	ldy name_len
@shift:
	lda sympage::scope_buffer,y
	sta sympage::scope_buffer,x
	dex
	dey
	cpy #$ff
	bne @shift
	ldxy #namespace_path
	stxy @path
	ldy #$00
@copy:	cpy search_len
	beq @done
	LOADB_Y @path
	sta sympage::scope_buffer,y
	iny
	bne @copy
@done:	ldxy #sympage::scope_buffer
	RETURN_OK
@long:	RETURN_ERR ERR_LABEL_TOO_LONG
.endproc

;*******************************************************************************
; DEFINITION NAME
; Resolves dotted names absolutely and bare names in their lexical or local
; scope.
; IN:
;   - .XY: source name
; OUT:
;   - .XY: fully qualified name
;   - search_parents: nonzero for ordinary lexical references
;   - .C: set and .A = error code on failure
.proc definition_name
	jsr is_local
	beq @ordinary
	lda namespace_depth
	beq @legacy
	lda scopesp
	cmp namespace_anchor
	bne @legacy
	lda #$00
	beq @prepare
@ordinary:
	lda #$01
@prepare:
	sta search_parents
	lda #$00
	sta search_len
	jsr read_name_token
	bcs @ret
	lda name_qualified
	beq @relative
	lda #$00
	sta search_parents
	ldxy #sympage::scope_buffer
	clc
	rts
@relative:
	lda namespace_len
@prefix:
	jmp prefix_name
@legacy:
	lda #$00
	sta search_parents
	sta search_len
	jmp prepend_scope
@ret:	rts
.endproc

;*******************************************************************************
; FIND
; Looks up dotted names at root and bare names through the enclosing namespaces.
; IN:
;   - .XY: source name, optionally qualified with dots
; OUT:
;   - .XY: symbol ID on success
;   - .C:  set and .A = error code if no matching symbol exists
.proc find
	lda #$00
	; fall through to lookup
.endproc

;*******************************************************************************
; LOOKUP
; Searches the current namespace and its parents for a matching symbol.
; IN:
;   - .A: nonzero to require an assembled value
;   - .XY: source name
; OUT:
;   - .XY: matching symbol ID on success
;   - .C: set on error
.proc lookup
@path = temp
	sta value_only
	jsr definition_name
	bcc @ready
	cmp #ERR_LABEL_TOO_LONG
	bne @error
	ldx search_parents
	beq @error
	ldx search_len
	beq @error

	; oversized candidate cannot exist, but an enclosing name still may
	lda namespace_depth
	sta search_depth
	jmp @parent

@ready: lda namespace_depth
	sta search_depth

	; look for the name in this scope and check whether it has a value
@try:	jsr find_exact
	bcs @fallback
	lda value_only
	beq @ret
	sty temp		; preserve the high byte of the symbol ID
	ldy #LABEL_FILE
	PAGE_LOAD label, SYM_RECORDS
	cmp #LABEL_ASSEMBLED
	ldy temp
	bcc @fallback
	clc
	rts

@fallback:
	lda search_parents
	beq @missing
	lda search_len
	beq @missing

	; remove this attempt's path before prepending the enclosing path
	tay
	ldx #$00
@strip: lda sympage::scope_buffer,y
	sta sympage::scope_buffer,x
	beq @parent
	inx
	iny
	bne @strip

@parent:
	ldx search_depth
	beq @too_long		; even the unqualified name was too long
	dec search_depth
	ldxy #namespace_ends
	stxy @path
	ldy search_depth
	LOADB_Y @path
	jsr prefix_name
	bcc @try
	bcs @parent
@ret:	rts
@missing:
	RETURN_ERR ERR_LABEL_UNDEFINED
@too_long:
	lda #ERR_LABEL_TOO_LONG
@error:	sec
	rts
.endproc

;*******************************************************************************
; SOURCE SCOPE
; Updates the legacy @-label anchor outside explicit lexical scopes.
; IN:
;   - .XY: source label name
; OUT:
;   - .C: set and .A = error code on failure
.export __label_source_scope
.proc __label_source_scope
	lda namespace_depth
	bne @done
	jsr is_local
	bne @done

	jsr pop_scope
	ldxy zp::line
	jmp set_scope

@done:	RETURN_OK
.endproc

;*******************************************************************************
; NAMESPACE RESET
; Returns to the root namespace at the start of an assembly pass.
; IN:
;   - None
; OUT:
;   - .C: clear
.export __label_namespace_reset
.proc __label_namespace_reset
	lda #$00
	ldx #namespace_vars_size
@clear:
	sta namespace_vars-1,x
	dex
	bne @clear
	sta scopesp
	RETURN_OK
.endproc

;*******************************************************************************
; NAMESPACE CHECK
; Checks that all lexical scope directives have been closed.
; IN:
;   - None
; OUT:
;   - .C: set and .A = ERR_NO_MATCHING_SCOPE for an unclosed scope
.export __label_namespace_check
.proc __label_namespace_check
	lda namespace_depth
	beq @done
	RETURN_ERR ERR_NO_MATCHING_SCOPE
@done:	RETURN_OK
.endproc

;*******************************************************************************
; NAMESPACE OPEN
; Opens a named scope or defines a procedure label and opens its scope.
; IN:
;   - .A: $00 for .SCOPE, $01 for .PROC
;   - zp::line: unqualified scope name and optional comment
; OUT:
;   - .A: ASM_DIRECTIVE on success, error code on failure
;   - .C: set on invalid input, stack overflow, or label-definition failure
.export __label_namespace_open
.proc __label_namespace_open
@path = temp
	sta namespace_kind
	; when checking a macro body line, accept .ident() as the name
	lda zp::verify
	beq @literal

	ldy #$00
	lda (zp::line),y
	cmp #'.'
	bne @literal
	CALL FINAL_BANK_MACROS, mac::verify_property
	jcs @bad

	cmp #$04		; .ident?
	jne @bad
	CALL FINAL_BANK_MACROS, mac::verify_name
	jcs @ret
	ldy #$00
	jmp @tail

@literal:
	ldxy zp::line
	jsr is_valid
	jcs @ret
	lda name_qualified
	bne @bad
	ldx #$00

@simple:
	lda sympage::scope_buffer,x
	beq @syntax
	cmp #'.'
	beq @bad
	cmp #'@'
	beq @bad
	inx
	bne @simple

@syntax:
	ldy name_chars
@tail:	lda (zp::line),y
	beq @valid
	cmp #';'
	beq @valid
	jsr iswhitespace
	bne @bad
	iny
	bne @tail
@bad:	RETURN_ERR ERR_UNEXPECTED_CHAR

@valid: lda zp::verify
	jne @done
	lda namespace_depth
	cmp #MAX_NAMESPACES
	jcs @full
	lda namespace_len
	clc
	adc name_len
	jcs @long
	cmp #MAX_LABEL_LEN+1
	jcs @long
	clc
	adc #$01
	jcs @long
	sta namespace_newlen

	lda namespace_kind
	beq @openpath
	CALL FINAL_BANK_ASM, __asm_do_label
	jcs @ret
	; Label lookup uses the shared name buffer; reconstruct the scope token.
	ldxy zp::line
	jsr read_name_token
	jcs @ret

@openpath:
	lda namespace_len
	jsr prefix_name
	jcs @ret

	ldxy #namespace_ends
	stxy @path
	ldy namespace_depth
	lda namespace_len
	STOREB_Y @path

	ldxy #namespace_kinds
	stxy @path
	ldy namespace_depth
	lda namespace_kind
	STOREB_Y @path

	ldxy #namespace_anchors
	stxy @path
	ldy namespace_depth
	lda namespace_anchor
	STOREB_Y @path

	lda scopesp
	sta namespace_anchor
	ldxy #namespace_path
	stxy @path
	ldy #$00

@copy:	lda sympage::scope_buffer,y
	beq @dot
	STOREB_Y @path
	iny
	bne @copy
@dot:	lda #'.'
	STOREB_Y @path
	lda namespace_newlen
	sta namespace_len
	inc namespace_depth

@done:	lda #ASM_DIRECTIVE
	RETURN_OK
@long:	RETURN_ERR ERR_LABEL_TOO_LONG
@full:	RETURN_ERR ERR_STACK_OVERFLOW
@ret:	rts
.endproc

;*******************************************************************************
; NAMESPACE CLOSE
; Closes a scope of the matching kind and restores the enclosing namespace.
; IN:
;   - .A: $00 for .ENDSCOPE, $01 for .ENDPROC
;   - zp::line: optional comment, no operands
; OUT:
;   - .A: ASM_DIRECTIVE on success, error code on failure
;   - .C: set for malformed, unmatched, or mismatched closing directives
.export __label_namespace_close
.proc __label_namespace_close
@path = temp
	sta namespace_kind
	ldy #$00
	lda (zp::line),y
	beq @valid
	cmp #';'
	bne @syntax

@valid: lda zp::verify
	bne @done
	lda mac::depth
	beq :+
	; a macro can't close a scope that was opened outside of it
	CALL FINAL_BANK_MACROS, mac::namespace_floor
	cmp namespace_depth
	bne :+
	tax
	beq @empty		; no scope is open at all
	bne @mismatch		; the open scope is outside of the macro

:	lda namespace_depth
	beq @empty
	ldxy #namespace_kinds
	stxy @path

	ldy namespace_depth
	dey
	LOADB_Y @path
	cmp namespace_kind
	bne @mismatch
	ldxy #namespace_ends
	stxy @path
	ldy namespace_depth
	dey
	LOADB_Y @path
	sta namespace_len
	ldxy #namespace_anchors
	stxy @path
	ldy namespace_depth
	dey
	LOADB_Y @path
	sta namespace_anchor
	dec namespace_depth

@done:	lda #ASM_DIRECTIVE
	RETURN_OK
@empty:
	RETURN_ERR ERR_NO_OPEN_SCOPE
@mismatch:
	RETURN_ERR ERR_NO_MATCHING_SCOPE
@syntax:
	RETURN_ERR ERR_UNEXPECTED_CHAR
.endproc

;*******************************************************************************
; NAMESPACE UNWIND
; Restores the parent namespace after a macro expansion.
; IN:
;   - .A: namespace depth at macro entry (<= current depth)
; OUT:
;   - namespace depth and active path restored
.export __label_namespace_unwind
.proc __label_namespace_unwind
@path = temp
	cmp namespace_depth
	beq @done
	sta namespace_depth
	ldxy #namespace_ends
	stxy @path

	ldy namespace_depth
	LOADB_Y @path
	sta namespace_len
	ldxy #namespace_anchors
	stxy @path

	ldy namespace_depth
	LOADB_Y @path
	sta namespace_anchor
@done:	rts
.endproc

;*******************************************************************************
; POP SCOPE
; Pops the current scope, returning to the next scope on the stack. If no other
; scope is open, returns to the "root" scope
.proc pop_scope
	lda scopesp
	beq @done	; nothing to POP -> exit
	sec
	sbc #SCOPE_LEN
	sta scopesp
@done:	rts
.endproc

;*******************************************************************************
; SET SCOPE
; Sets the current scope to the given scope.
; This affects local labels, which will be namespaced by prepending the scope.
; IN:
;  - .XY: the address of the scope string to set as the current scope
; OUT:
;   - .C: set on error
.proc set_scope
@scope  = temp
@scopes = temp+2
	; make sure there is room to push another scope
	lda scopesp
	cmp #MAX_SCOPES*SCOPE_LEN
	bcc :+
	;sec
	lda #ERR_STACK_OVERFLOW
	rts

:	; get @scope-scopesp so that @scope+scopesp points to the start of the
	; input string
	txa
	sec
	sbc scopesp
	sta @scope
	tya
	sbc #$00
	sta @scope+1

	ldxy #scopes
	stxy @scopes

	ldx #SCOPE_LEN-1
	ldy scopesp
:	lda (@scope),y		; (@scope-scopesp)+scopesp + Y
	cmp #'.'		; retain filename-stem scope behavior
	beq @done
	jsr isseparator
	beq @done
	STOREB_Y @scopes	; scopes+scopesp + Y
	iny
	dex
	bne :-
	; maxed out scope len; truncate (fall through to terminate)

@done:  lda #$00
	STOREB_Y @scopes	; terminate

	; scopesp += SCOPE_LEN
	lda scopesp
	clc
	adc #SCOPE_LEN
	sta scopesp
	RETURN_OK
.endproc

;*******************************************************************************
; PREPEND SCOPE
; Prepends the current scope to the label in .XY and returns a buffer containing
; the namespaced label.
; IN:
;  - .XY: the label to add the scope to
; OUT:
;  - .XY: pointer to the buffer containing the scope namespaced label
;  - .C: set if there is no open scope
.proc prepend_scope
@lbl = temp
@scopes = temp+2
@len = r0
@prefix = r1
	stxy @lbl
	lda scopesp
	beq @noscope
	ldxy #scopes
	stxy @scopes
	lda scopesp
	sec
	sbc #SCOPE_LEN
	tay
	ldx #0
@scope:	LOADB_Y @scopes
	beq @length
	sta sympage::scope_buffer,x
	inx
	iny
	bne @scope
@length:
	stx @prefix
	ldy #0
@scan:	lda (@lbl),y
	jsr isseparator
	beq @copy
	iny
	bne @scan
	RETURN_ERR ERR_LABEL_TOO_LONG
@copy:	sty @len
	tya
	clc
	adc @prefix
	bcs @long
	sta @prefix
	ldy #$00
	lda (@lbl),y
	cmp #'.'		; linker filenames are outside the source-name limit
	beq @copychars
	lda @prefix
	cmp #MAX_LABEL_LEN+1
	bcs @long
@copychars:
	ldy #0
@chars:	cpy @len
	beq @done
	lda (@lbl),y
	sta sympage::scope_buffer,x
	inx
	iny
	bne @chars
@done:	lda #0
	sta sympage::scope_buffer,x
	ldxy #sympage::scope_buffer
	RETURN_OK
@long:	RETURN_ERR ERR_LABEL_TOO_LONG
@noscope:
	RETURN_ERR ERR_NO_OPEN_SCOPE
.endproc

;*******************************************************************************
; CLR
; Removes all labels effectively resetting the label state
.proc clr
	jsr clear_edits
	jsr __label_namespace_reset
	CALL FINAL_BANK_EXPR, expr::fconst_clr
	ldx #MAX_FILES-1
	lda #$00
@files:	DISCOVERY_STORE located_lo
	DISCOVERY_STORE located_hi
	dex
	bpl @files
	jsr clear_file_heads
	jsr clear_buckets
	ldx #labelvars_size
:	sta labelvars-1,x
	dex
	bne :-

	; default to unavailable until assembly/object loading sets a location
	sta zp::label_fileid
	sta zp::label_lineno
	sta zp::label_lineno+1
	sta __label_indexed_count
	sta __label_indexed_count+1
	sta retired

	; init list free pointer to base of the node data array
	ldxy #label_nodes
	stxy listtop
	lda #$ff
	sta free_head
	sta free_head+1
	JUMP FINAL_BANK_DEBUG, __discover_reset
.endproc

;*******************************************************************************
; CLEAR BUCKETS
; Empties all symbol hash chains
.proc clear_buckets
@map = r0
	; clear the hash map (linked lists of LABEL nodes)
	ldxy #label_buckets
	stxy @map

	ldx #>(NUM_BUCKETS*2)	; number of pages to clear
	lda #$00
	tay
:	STOREB_Y @map
	dey
	bne :-
	inc @map+1
	dex
	bne :-
	rts
.endproc

;*******************************************************************************
; FIND
; Returns the label ID corresponding to the given label name and returns it.
; IN:
;  - .XY: the name of the label to look for
; OUT:
;  - .C:  set if label is not found
;  - .XY: the id of the label (if found)
__label_find_exact = find_exact
.export __label_find_exact
.proc find_exact
@label = temp
	stxy @label		; save name to look for

	lda __label_num
	bne @find
	lda __label_num+1
	bne @find
	RETURN_ERR ERR_LABEL_UNDEFINED ; no labels exist

@find:	; look for the symbol in the hash map
	ldxy @label
	jsr hash_name		; hash the symbol name
	jsr getlist		; and get the address of the list for the symbol
	ldxy @label		; load name of label to look for in list
	jsr find_in_list	; find our string (if it exists)
	bcs @done		; not found -> we're done

	; get the ID of the symbol
	ldy #LABEL_ID
	PAGE_LOAD label, SYM_RECORDS
	tax			; LSB in X
	iny
	PAGE_LOAD label, SYM_RECORDS
	tay			; MSB in Y

	;clc
@done:	rts
.endproc

;*******************************************************************************
; ADDRMODE
; Returns the "address mode" for the label of the given ID
; IN:
;   - .XY: the ID of the label to get the address mode for
; OUT:
;   - .A: the address mode (0=ZP, 1=ABS)
.proc addrmode
	jsr loadlabel
	lda flags
	and #$01		; mask bit 0 (mode)
	rts
.endproc

;*******************************************************************************
; SETADDR
; Overwrites the address, segment-id, and mode for the given label with the
; provided values
; IN:
;   - .XY:                 ID of the symbol to update the address of
;   - zp::label_value:     value to set the symbol's address to
;   - zp::label_segmentid: new value for label's SEGMENT ID
;   - zp::label_mode:      new value for label's MODE
.proc setaddr
	jsr loadlabel
	; fall through to write_addr
.endproc

;*******************************************************************************
; WRITE ADDR
; Records the assembled value and invalidates the address index.
; IN:
;   - id: symbol ID
;   - zp::label_value: new address
;   - zp::label_segmentid: segment
;   - zp::label_mode: addressing mode
.proc write_addr
	jsr live_record
	bne :+
	jsr insert_name
:	lda file_id
	ora #LABEL_ASSEMBLED
	sta file_id
	ldy #LABEL_FILE
	PAGE_STORE label, SYM_RECORDS
	; fall through to store_value
.endproc

;*******************************************************************************
; STORE VALUE
; Stores the value, segment and addressing mode and invalidates address order.
; IN:
;   - label: record offset
;   - zp::label_value: value to store
;   - zp::label_segmentid: segment ID
;   - zp::label_mode: addressing mode
; OUT:
;   - .C: clear
.proc store_value
	; overwrite the current MODE and SEGMENT
	; FLAGS = (SEG << 1) | MODE
	ldy #LABEL_FLAGS
	lda zp::label_segmentid
	asl
	ora zp::label_mode
	PAGE_STORE label, SYM_RECORDS

	; overwrite the current value for the label with zp::value
	ldy #LABEL_ADDR
	lda zp::label_value
	PAGE_STORE label, SYM_RECORDS
	iny
	lda zp::label_value+1
	PAGE_STORE label, SYM_RECORDS

	; rebuild address keys on the next address-index read
	lda #$01
	sta address_index_dirty
	RETURN_OK
.endproc

;*******************************************************************************
; SET
; Set adds the label, but doesn't produce an error if the label already exists
; IN:
;  - .XY: the name of the label to add
;  - zp::label_value: the value to assign to the given label name
; OUT:
;  - .C: set on error or clear if the label was successfully added
.proc set
	lda #ADD_REPLACE
	skw

	; fallthrough to ADD
.endproc

;*******************************************************************************
; ADD
; Adds a label to the internal label state.
; IN:
;  - .XY:             the name of the label to add
;  - zp::label_value: the value to assign to the given label name
; OUT:
;  - .C: set on error or clear if the label was successfully added
.proc add
	lda #ADD_NEW

	; fallthrough to ADDLABEL
.endproc

;*******************************************************************************
; ADDLABEL
; Adds a label to the internal label state.
; IN:
;  - .A:              ADD_NEW, ADD_REPLACE, or ADD_DISCOVERED
;  - .XY:             the name of the label to add
;  - zp::label_value: the value to assign to the given label name
;  - zp::label_mode:  the "mode" of the label to add (0=ZP, 1=ABS)
; OUT:
;  - .XY: the ID of the label added
;  - .C:  set on error or clear if the label was successfully added
.proc addlabel
@name   = r6
@operation = r9
	sta @operation

	; make sure the name is valid
	stxy @name
	jsr is_valid
	bcs @ret		; return err
	lda sympage::scope_buffer
	cmp #'.'		; linker-generated local name
	beq @length_ok
	lda name_len
	cmp #MAX_LABEL_LEN+1
	bcc @length_ok
	RETURN_ERR ERR_LABEL_TOO_LONG
@length_ok:

	; Definitions are checked in their own scope, without parent lookup.
	ldxy @name
	lda @operation
	cmp #ADD_DISCOVERED
	bne @scoped
	jsr read_name_token	; discovery supplies an already-qualified name
	jmp @lookup
@scoped:
	jsr definition_name
@lookup:
	bcs @ret
	stxy @name
	jsr find_exact
	bcs @insert		; label doesn't exist -> continue to add it

	; read the matched record after applying earlier edits to its destination
	lda zp::label_fileid
	jsr settle_file
	jsr read_label
	lda @operation
	cmp #ADD_DISCOVERED
	beq @discovered
	lda file_id
	bpl @overwrite		; assembly upgrades a discovered definition
	lda @operation
	bne @overwrite
	RETURN_ERR ERR_LABEL_ALREADY_DEFINED

;------------------------------------------------------------------------------
@discovered:
	lda file_id
	bpl @replace
	lda lineno
	ora lineno+1
	bne @existing		; keep a live assembled definition
@replace:
	; repeated loads refresh source-only metadata without assigning a value
	jsr set_location
@existing:
	ldxy id
	clc
	rts

;------------------------------------------------------------------------------
@overwrite:
	jsr write_addr
	jsr set_location		; an export replaces its import placeholder
	ldxy id
	clc			; ok
@ret:	rts

;------------------------------------------------------------------------------
@insert:
	jsr reserve_record
	bcs @ret
	stxy temp+2
	jsr loadlabel
	ldxy temp+2
	stxy id

	; write the symbol's data to the label structure
	; 1. write the hash value for the symbol
	ldxy @name
	jsr hash_name
	ldy #LABEL_HASH
	lda hash
	PAGE_STORE label, SYM_RECORDS		; store LSB of hash
	iny
	lda hash+1
	PAGE_STORE label, SYM_RECORDS		; store MSB of hash

	; 2. write the ID for the label (current number of labels)
	ldy #LABEL_ID
	lda id
	PAGE_STORE label, SYM_RECORDS		; store LSB of label's id
	iny
	lda id+1
	PAGE_STORE label, SYM_RECORDS		; store MSB of label's id

	; 3. set NAME for the label (string) and NAME field (pointer to it)
	ldxy @name
	stxy r0			; r0  = label name to set
	jsr set_name		; set name pointer + string

	; initialize the value fields before writing the file ID
	lda #$00
	sta lineno
	sta lineno+1
	lda @operation
	cmp #ADD_DISCOVERED
	bne @assembled
	lda #$00
	sta zp::label_value
	sta zp::label_value+1
	sta zp::label_mode
	sta zp::label_segmentid
	beq @value
@assembled:
	lda #LABEL_ASSEMBLED
@value:	sta file_id
	jsr store_value

	; 5. write the FILE and LINE number for the label
	jsr new_record_location

	; 6. append pointer to the node we just built to its bucket's list
	ldxy hash
	jsr getlist		; load relevant list from the label's hash
	jsr listappend		; append node to that list

	jsr live_record
	beq :+
	jsr insert_name
:
	; extend the symbol table only when the ID is new
	ldxy id
	cmpw __label_num
	bne @done
	incw __label_num

;------------------------------------------------------------------------------
@done:	ldxy id
	RETURN_OK
.endproc

;*******************************************************************************
; LIVE RECORD
; Tests whether a loaded symbol has an assembled value or a source location
; IN:
;   - file_id: file and assembled flag
;   - lineno: definition line
; OUT:
;   - .Z: set for an unused or retired record
.proc live_record
	lda file_id
	bmi @done
	lda lineno
	ora lineno+1
@done:	rts
.endproc

;*******************************************************************************
; RESERVE RECORD
; Reserves room for a symbol name and selects a new or recycled ID for it.
; IN:
;   - r6:               terminated name for the symbol
;   - zp::label_fileid: destination file
; OUT:
;   - .XY: available record ID on success
;   - .A:  error code on failure
;   - .C:  set on failure
.proc reserve_record
@name = r6
	lda zp::label_fileid
	cmp edit_file
	bne :+
	jsr enqueue_edit
:	lda zp::label_fileid
	cmp #MAX_FILES
	bcs @space_check
	jsr ready_bit
	beq @space_check
	lda zp::label_fileid
	jsr file_queue_head
	bne @space_check
	lda zp::label_fileid
	jsr settle_file
@space_check:
	jsr reset_edit_cache
	jsr @space
	bcc @select

	; apply queued edits and reclaim unused records if the table is full
	pha
	jsr flush_edits
	lda retired
	beq @full
	pla
	CALL FINAL_BANK_DEBUG, working::show
	jsr collect_records
	CALL FINAL_BANK_DEBUG, working::hide
	jsr @space
	bcs @done

	; take the next free ID or append a record
@select:
	ldxy free_head
	tya
	bmi @append
	lda zp::label_fileid
	jsr settle_file
	ldxy free_head
	jsr loadlabel
	ldxy addr
	stxy free_head
	ldxy id
	RETURN_OK

@append:
	ldxy __label_num
	clc
@done:	rts
@full:	pla
	sec
	rts

@space:	lda free_head+1
	bpl @names
	ldxy __label_num
	cmpw #MAX_LABELS
	bcc @names
	RETURN_ERR ERR_TOO_MANY_LABELS
@names:	lda name_full
	bne @oom
	lda name_top+1
	cmp #$ff
	bne @room
	ldy #$00
@size:	lda (@name),y
	beq @check
	iny
	bne @size
@oom:	RETURN_ERR ERR_OOM
@check:	jmp check_name_space
@room:	RETURN_OK
.endproc

;*******************************************************************************
; COLLECT RECORDS
; Rebuilds the file and hash lists and packs the names still in use
; IN:
;   - __label_num: physical record count
;   - name_top: end of allocated names in words
; OUT:
;   - __label_num: record count through the last live ID
;   - free_head: list of reusable IDs linked through their value fields
;   - name_top: first free name word
.proc collect_records
@scratch = r0
@slot = r4
@end = r6
@read = r8
@length = rb
	ldx #$0f
@save:	lda @scratch,x
	pha
	dex
	bpl @save

	; reset the file lists, hash buckets and free list
	jsr clear_file_heads
	jsr clear_buckets
	ldxy #label_nodes
	stxy listtop
	ldxy #$ffff
	stxy free_head
	; discard the retired suffix without allocating free-list nodes for it
@trim:	ldxy __label_num
	cmpw #$0000
	beq @start
	sub16 #$01
	stxy @slot
	jsr loadlabel
	jsr live_record
	bne @start
	ldxy @slot
	stxy __label_num
	jmp @trim

	; rebuild the file and hash links for each live symbol
@start:	ldxy #$0000
	stxy @slot
@record:
	ldxy @slot
	cmpw __label_num
	beq @names
	jsr loadlabel
	jsr live_record
	beq @free
	jsr link_file
	ldxy hash
	jsr getlist
	jsr listappend
	jmp @next

	; link the empty record to the previous free record
@free:	ldy #LABEL_ADDR
	lda free_head
	PAGE_STORE label, SYM_RECORDS
	iny
	lda free_head+1
	PAGE_STORE label, SYM_RECORDS
	ldxy @slot
	stxy free_head
@next:	incw @slot
	jmp @record

	; start reading and writing names at the front of the pool
@names:	ldxy name_top
	stxy @end
	ldxy #$0000
	stxy @read
	stxy name_top
	lda name_full
	stx name_full
	ora @end
	ora @end+1
	beq @finished
	lda __label_num
	ora __label_num+1
	beq @finished
@name:	ldy #$00
@read_name:
	PAGE_LOAD @read, SYM_NAMES
	sta sympage::name_buffer,y
	beq @find
	iny
	bne @read_name
@find:	sty @length
	ldxy #sympage::name_buffer
	jsr find_exact
	bcs @advance

	; only the currently owned allocation moves when a spelling recurs
	jsr read_label
	ldxy name
	cmpw @read
	bne @advance
	ldxy #sympage::name_buffer
	stxy @scratch
	jsr set_name

	; advance past the old name, rounded up to the next word
@advance:
	lda @length
	lsr
	sec
	adc @read
	sta @read
	bcc :+
	inc @read+1
:	ldxy @read
	cmpw @end
	bne @name
@finished:
	lda #$01
	sta address_index_dirty
	lsr
	sta retired
	ldx #$00
@restore:
	pla
	sta @scratch,x
	inx
	cpx #$10
	bcc @restore
	rts
.endproc

;*******************************************************************************
; ADD ANON
; Adds an anonymous label at the given address
; IN:
;  - .XY: the address to add an anonymous label at
; OUT:
;  - .C: set if there are too many anonymous labels to add another
.proc add_anon
@dst=r2
@addr=r6
@src=r8
	stxy @addr
	lda numanon+1
	cmp #>MAX_ANON
	bcc :+
	lda numanon
	cmp #<MAX_ANON
	bcc :+
	lda #ERR_TOO_MANY_LABELS
	;sec
	rts			; return err

:	lda numanon+1
	sta @src+1

	lda numanon
	asl			 ; *2
	rol @src+1
	adc #<anon_addrs
	sta @src
	lda #>anon_addrs
	adc @src+1
	sta @src+1

	lda asm::mode
	beq :+
	ldxy @src
	stxy @dst
	jmp @finish		; object labels retain source order across fragments
:
	jsr seek_anon
	stxy @dst
	cmpw @src
	beq @finish		; skip shift if this is the highest address

	; shift the labels at/above the insertion point up one entry
@shift:	; src -= 2 (next entry to move up)
	lda @src
	sec
	sbc #$02
	sta @src
	bcs :+
	dec @src+1

:	; src[2] = src[0]
	; src[3] = src[1]
	ldy #$00
	LOADB_Y @src	; LSB
	ldy #$02	; move up 2 bytes
	STOREB_Y @src
	dey
	LOADB_Y @src	; MSB
	ldy #$03	; move up 2 bytes
	STOREB_Y @src

	; loop until the entry at the insertion point has been shifted
	lda @src
	cmp @dst
	bne @shift
	lda @src+1
	cmp @dst+1
	bne @shift

@finish:
	; insert the address of the anonymous label we're adding
	lda @addr
	ldy #$00
	STOREB_Y @src
	lda @addr+1
	iny
	STOREB_Y @src

	incw numanon
	RETURN_OK
.endproc

;*******************************************************************************
; SEEK ANON
; Finds the address of the first anonymous label that has a greater address than
; or equal to the given address.
; If there is no anonymous label greater or equal to the address given,
; returns the address of the end of the anonymous labels
; (anon_addrs+(2*numanons))
; This procedure doesn't return the address represented by the anonymous label
; but rather where that label is actually stored.
; IN:
;  - .XY: the address to search for
; OUT:
;  - .XY: the address where the 1st anon label with a bigger address than the
;         one given is stored in the anon_addrs table
;  - .C: set if the given address is greater than all in the table
;        (if .XY represents an address outside the range of the table)
.proc seek_anon
@cnt=r0
@seek=r2
@addr=r4
	stxy @addr
	ldxy #anon_addrs

	lda numanon+1
	ora numanon
	beq @ret	; no anonymous labels defined -> return the base address

	stxy @seek
	lda #$00
	sta @cnt
	sta @cnt+1

	tay		; .Y = 0
@l0:	LOADB_Y @seek	; get LSB
	tax		; .X = LSB
	incw @seek
	LOADB_Y @seek	; get MSB
	incw @seek

	cmp @addr+1
	bcc @next	; if MSB is < our address, check next
	bne @found	; if > we're done
	cpx @addr	; MSB is =, check LSB
	bcs @found	; if LSB is >, we're done

@next:	incw @cnt
	lda @cnt+1
	cmp numanon+1
	bne @l0
	lda @cnt
	cmp numanon
	bne @l0		; loop til we've checked all anonymous labels

	; none found, get last address and return
	jsr @found
	sec		; given address is > all in table
	rts

@found:
	lda @cnt+1
	sta @seek+1
	lda @cnt
	asl
	rol @seek+1
	adc #<anon_addrs
	tax
	lda @seek+1
	adc #>anon_addrs
	sta @seek+1
	tay
	;clc
@ret:	rts
.endproc

;*******************************************************************************
; GET FANON
; Returns the address of the nth forward anonymous label relative to the given
; address. That is the nth anonymous label whose address is greater than
; the given address.
; IN:
;  - .XY: the address relative to the anonymous label to get
;  - .A:  how many anonymous labels forward to look
; OUT:
;  - .A:  the size of the address (or error code if none)
;  - .XY: the nth anonymous label whose address is > than the given address
;  - .C:  set if there is not an nth forward anonymous label
.proc get_fanon
@cnt=r0
@fcnt=r2
@addr=r4
@seek=r6
	sta @fcnt
	lda asm::mode
	beq @direct

	; assembling to object code
	lda @fcnt
	sec
	sbc #$01
	clc
	adc __label_anon_cursor
	tax
	lda __label_anon_cursor+1
	adc #$00
	tay
	jmp object_anon_value

@direct:
	stxy @addr

	ldxy #anon_addrs
	stxy @seek

	ldy numanon+1
	ldx numanon
	bne :+
	dey
	bmi @err		; no anonymous labels defined
:	dex
	stxy @cnt

@l0:	ldy #$01		; MSB
	LOADB_Y @seek
	cmp @addr+1
	beq @chklsb		; if =, check the LSB
	bcc @next		; MSB is < what we're looking for, try next
	bcs @f
@chklsb:
	dey		; .Y = 0
	LOADB_Y @seek	; check if our address is less than the seek one
	cmp @addr
	beq @next
	bcc @next

	; MSB is >= base and LSB is >= base address
@f:	dec @fcnt		; is this the nth label yet?
	jeq get_anon_retval	; if our count is 0, yes, end
	bne @next		; if count is not 0, continue

@next:	lda @seek
	clc
	adc #$02
	sta @seek
	bcc :+
	inc @seek+1

:	; loop until we run out of anonymous labels to search
	lda @cnt
	bne :+
	dec @cnt+1
	bmi @err	; count exhausted
	dec @cnt	; wrap LSB to $ff and continue
	jmp @l0
@err:	RETURN_ERR ERR_LABEL_UNDEFINED

:	dec @cnt
	jmp @l0
.endproc

;*******************************************************************************
; GET BANON
; Returns the address of the nth backward anonymous address relative to the
; given  address. That is the nth anonymous label whose address is less than
; the given address.
; IN:
;  - .XY: the address relative to the anonymous label to get
;  - .A:  how many anonymous labels backwards to look
; OUT:
;  - .XY: the nth anonymous label whose address is < than the given address
;  - .C: set if there is no backwards label matching the given address
.proc get_banon
@bcnt=r8
@addr=r4
@seek=r6
	sta @bcnt
	lda asm::mode
	beq @direct

	lda __label_anon_cursor
	sec
	sbc @bcnt
	tax
	lda __label_anon_cursor+1
	sbc #$00
	tay
	jmp object_anon_value

@direct:
	stxy @addr

	; get address to start looking backwards from
	jsr seek_anon
	bcc :+			; if found, skip ahead

	; if we ended after the end of the anonymous label list, move
	; to a valid location in it (to the last item)
	txa
	;sec
	sbc #$02
	tax
	tya
	sbc #$00
	tay

:	stxy @seek
	iszero numanon
	beq @err		; no anonymous labels defined

@l0:	ldy #$01		; MSB
	LOADB_Y @seek
	cmp @addr+1
	beq @chklsb		; if =, check the LSB
	bcs @next		; MSB is > what we're looking for, try next

	; MSB is >= base and LSB is >= base address
@b:	dec @bcnt		; is this the nth label yet?
	jeq get_anon_retval	; if our count is 0, yes, end
	bne @next		; if count is not 0, continue

@chklsb:
	dey			; .Y=0
	LOADB_Y @seek
	cmp @addr		; check if our address is less than the seek one
	beq @b			; if our address is <= this is a backward anon
	bcc @b

@next:	lda @seek
	sec
	sbc #$02
	sta @seek
	tax
	bcs :+
	dec @seek+1

:	; loop until we run out of anonymous labels to search
	ldy @seek+1
	cmpw #anon_addrs-2
	bne @l0

@err:	RETURN_ERR ERR_LABEL_UNDEFINED
.endproc

;*******************************************************************************
; ANON VALUE
; Resolve an anonymous label by source position, not address (for object code
; generation)
; IN:
;   - .XY: index of the anonymous label to find the address of
; OUT:
;   - .XY: the resolved address for the requested anonymous label
.proc object_anon_value
@index = r0
@entry = r6
	cmpw numanon
	bcs @missing
	stxy @index

	txa
	asl
	sta @entry
	tya
	rol
	sta @entry+1

	lda @entry
	clc
	adc #<anon_addrs
	sta @entry
	lda @entry+1
	adc #>anon_addrs
	sta @entry+1

	ldy #$00
	LOADB_Y @entry
	sta expr::value

	iny
	LOADB_Y @entry
	sta expr::value+1

	; get the fragment of the anonymous label
	ldxy @index
	CALL FINAL_BANK_LINKER, obj::anon_fragment
	sta expr::segment

	cmp #SEG_ABS
	beq @absolute
	lda #VAL_REL
	skw
@absolute:
	lda #VAL_ABS
	sta expr::kind

	lda #$00
	sta expr::postproc
	ldxy expr::value
	lda #$02
	clc
	rts

@missing:
	RETURN_ERR ERR_LABEL_UNDEFINED
.endproc

.proc get_anon_retval
@seek=r6
	ldy #$00
	LOADB_Y @seek		; get LSB of anonymous label address
	tax
	iny
	LOADB_Y @seek		; get the MSB of our anonymous label
	tay
	lda #$02		; always use 2 bytes for anon address size
	RETURN_OK
.endproc

;*******************************************************************************
; GET SEGMENT
; Returns the SEGMENT ID for the given label ID
; IN:
;  - .XY: the label ID to get the segment for
; OUT:
;   - .A: segment ID, or zero if unresolved
;   - .C: set for a discovery without a value
;   - .Z: set for an unresolved segment
.proc get_segment
	; load the symbol and mask the segment-id bits (1-7)
	jsr loadlabel
	bit file_id
	bpl @unknown
	lda flags
	cmp #$fe
	bcc @segment
	lda #SEG_ABS
	clc
	rts
@segment:
	lsr
	clc
	rts
@unknown:
	lda #$00
	sec
	rts
.endproc

;*******************************************************************************
; COUNT FLOATS
; Count float symbols in the current symbol table. This is a direct entry in
; FINAL_BANK_SYMBOLS.
; OUT:
;   - .XY = count
;   - .Z = set if zero
.export __label_count_floats
.proc __label_count_floats
@i=temp+2		; loadlabel uses temp+0..+1
@count=temp+4
	lda #$00
	sta @i
	sta @i+1
	sta @count
	sta @count+1
@loop:	ldxy @i
	cmpw __label_num
	beq @done
	jsr get_segment
	cmp #SEG_FLOAT
	bne :+
	incw @count
:	incw @i
	jmp @loop
@done:	ldxy @count
	txa
	ora @count+1
	clc
	rts
.endproc

;*******************************************************************************
; ADDRESS
; Returns the address of the label in (.YX)
; The address mode of the label is returned as well.
; IN:
;  - .XY: the address of the label name to get the address of
; OUT:
;  - .XY: the address of the label
;  - .C:  is set if no label was found, clear if it was
;  - .A:  the size (address mode) of the label
.proc address
	jsr find_value		; resolve the nearest assembled definition
	bcc address_by_id	; if found, get the address for the id
	rts			; not found; return with .C set
.endproc

;*******************************************************************************
; ADDRESS BY ID
; Returns the address of the label of the given ID
; Also returns the address mode.
; IN:
;  - .XY: the ID of the label to find the address/mode of
; OUT:
;  - .XY: the address of the label
;  - .A:  the size (address mode) of the label (0=ZP, 1=ABS)
.proc address_by_id
	jsr getaddr		; get address
	bcc :+
	lda #$ff		; unavailable value for the symbol viewer
	rts
:
	lda flags
	and #$01		; mask MODE bit
	rts
.endproc

;*******************************************************************************
; SET NAME
; Copies the name to the pool and stores its offset in the symbol record
; IN:
;   - label:    byte offset of the new record in SYM_RECORDS
;   - r0:       zero-terminated symbol name
;   - name_top: word offset of the next free name-pool entry
; OUT:
;   - name_top: advanced past the terminated name, rounded up to a word
.proc set_name
@name = r0
@dest = r2
	ldxy name_top
	stxy name
	stxy @dest
	ldy #LABEL_NAME
	txa
	PAGE_STORE label, SYM_RECORDS
	iny
	lda @dest+1
	PAGE_STORE label, SYM_RECORDS

	ldy #$00
@copy:
	lda (@name),y
	PAGE_STORE @dest, SYM_NAMES
	beq @done
	iny
	bne @copy
@done:
	; fall through to advance_name
.endproc

;*******************************************************************************
; ADVANCE NAME
; Advances the name-pool word offset past a terminated name, including padding
; to the next word boundary: name_top += floor(Y / 2) + 1.
; IN:
;   - .Y: byte offset of the terminator (number of name bytes before the NUL)
; OUT:
;   - name_top: word offset of the next free name-pool entry
.proc advance_name
	tya
	lsr
	sec
	adc name_top
	sta name_top
	bcc @done
	inc name_top+1
	bne @done
	inc name_full
@done:	clc
	rts
.endproc

;*******************************************************************************
; CHECK NAME SPACE
; Check if the given name fits in memory
; OUT:
;   - .C: set if we are out of memory in the name memory pool
.proc check_name_space
	lda name_full
	bne @full
	tya
	lsr
	sec
	adc name_top
	tax
	lda name_top+1
	adc #0
	bcc @ok
	bne @full
	cpx #0
	beq @ok
@full:	RETURN_ERR ERR_OOM
@ok:	clc
	rts
.endproc

;*******************************************************************************
; IS LOCAL
; Returns with .Z clear if the given label name represents a
; scoped label (begins with '@', or '.' for an object-local symbol)
; IN:
;  - .XY: the label to test
; OUT:
;  - .A: nonzero if the label is local
;  - .Z: clear if label is local, set if not
.proc is_local
@l=temp+2
	stxy @l
	ldy #$00
	lda (@l),y
	ldy @l+1
	cmp #'@'
	beq @local
	cmp #'.'
	bne :+
@local:
	lda #$01	; flag that label IS local
	rts
:	lda #$00	; flag that label is NOT local
	rts
.endproc

;*******************************************************************************
; LABEL BY ID
; Returns the address for the label with the given ID
; IN:
;  - .XY: the id of the label to get the address of
; OUT:
;  - .XY:   address of the given label id
;  - label: points to the label struct that was returned
.proc by_id
	jmp getaddr
.endproc

;*******************************************************************************
; ID BY ALPHA INDEX
; Looks up the ID of the label at the provided alphabetical index.
; IN:
;  - .XY: the alphabetical index of the label to get the ID of
; OUT:
;  - .XY: the ID of the label at the given alphabetical index
.proc id_by_alpha_index
	lda #>label_names_sorted_ids
	jmp read_index_id
.endproc

;*******************************************************************************
; BY ADDR
; Returns the label for a given address by performing a binary search on the
; cache of sorted label addresses
; IN:
;  - .XY: the label address to get the name of
; OUT:
;  - .XY: the ID of the label (exact match or closest one at address less than
;         the one provided.
;  - .C: set if no EXACT match for the label is found
.proc by_addr
	lda #$00
	; fall through to by_addr_nth
.endproc

;*******************************************************************************
; BY ADDR NTH
; Returns the nth of the labels at exactly the given address (counting from 0)
; or, if there is no label at the address, the closest one below it
; IN:
;  - .A:  n
;  - .XY: the label address to get the name of
; OUT:
;  - .XY: the ID of the label (nth exact match or closest one at address less
;         than the one provided)
;  - .C: set if fewer than n+1 labels are at exactly the address
.proc by_addr_nth
@target = r6
@low = rc
@high = re
@mid = zp::tmp10
	sta addr_skip
	jsr ensure_index
	stxy @target
	ldxy #label_addresses_sorted
	stxy @low
	lda __label_indexed_count
	asl
	sta @high
	lda __label_indexed_count+1
	rol
	adc #>label_addresses_sorted
	sta @high+1

	; find the first key above the target in the half-open interval
@search:
	sec
	lda @high
	sbc @low
	tax
	lda @high+1
	sbc @low+1
	bne @half
	cpx #$00
	beq @found

	; find the middle entry on a two-byte boundary
@half:	lsr
	tay
	txa
	ror
	and #$fe		; offsets are even, so carry is clear
	adc @low
	sta @mid
	tya
	adc @low+1
	sta @mid+1
	ldy #$01
	PAGE_LOAD @mid, SYM_INDEXES
	cmp @target+1
	bne @order
	dey
	PAGE_LOAD @mid, SYM_INDEXES
	cmp @target
@order:	bcc @higher
	beq @higher
	ldxy @mid
	stxy @high
	jmp @search
@higher:
	ldxy @mid
	add16 #$02
	stxy @low
	jmp @search

	; switch from sorted addresses to their matching symbol IDs
@found:	lda @low+1
	clc
	adc #>(label_addresses_sorted_ids-label_addresses_sorted)
	sta @low+1
@previous:
	ldxy @low
	cmpw #label_addresses_sorted_ids
	beq @none
	sub16 #$02
	stxy @low
	ldy #$00
	PAGE_LOAD @low, SYM_INDEXES
	tax
	iny
	PAGE_LOAD @low, SYM_INDEXES
	tay

	; skip labels without an assembled address and float constants
	jsr loadlabel
	lda file_id
	bpl @excluded
	lda flags
	and #$fe
	cmp #(SEG_FLOAT << 1)
	beq @excluded
	ldxy addr
	cmpw @target
	ldxy id
	bcs @exact
	sec
	rts
@excluded:
	lda addr
	ora addr+1
	bne @previous		; a float pool handle may hide a lower address
	ldxy zero_id		; every remaining key is zero
	cpy #$ff
	beq @none
	lda @target
	ora @target+1
	beq @exact
	sec
	rts

	; continue to the next label at the address until n are skipped
@exact:	lda addr_skip
	beq @ok
	dec addr_skip
	jmp @previous
@ok:	clc
	rts
@none:	ldxy #$ffff
	RETURN_ERR ERR_LABEL_UNDEFINED
.endproc

;*******************************************************************************
; ID BY ADDR INDEX
; Returns the ID of the nth label sorted by address.
; IN:
;   - .XY: the index of the label to get from the sorted addresses
; OUT:
;   - .XY: the id of the nth label (in sorted order)
.proc id_by_addr_index
	jsr ensure_index
	lda #>label_addresses_sorted_ids
	; fall through to read_index_id
.endproc

;*******************************************************************************
; READ INDEX ID
; Reads a symbol ID from a page-aligned index array.
; IN:
;   - .A: high byte of the array base
;   - .XY: item index
; OUT:
;   - .XY: symbol ID
.proc read_index_id
@tmp = rc
	sta @tmp+1
	txa
	asl
	sta @tmp
	tya
	rol
	adc @tmp+1
	sta @tmp+1
	ldy #$00
	PAGE_LOAD @tmp, SYM_INDEXES
	tax
	iny
	PAGE_LOAD @tmp, SYM_INDEXES
	tay
	rts
.endproc

;*******************************************************************************
; ISVALID
; checks if the label name given is a valid label name
; IN:
;  - .XY: the address of the label
; OUT:
;  - .C: set if the label is NOT valid
.proc is_valid
	jsr read_name_token
	bcs @ret
	jmp is_valid_name
@ret:	rts
.endproc

;*******************************************************************************
; IS VALID NAME
; Checks the characters in a symbol name.
; IN:
;   - .XY: zero-terminated name
; OUT:
;   - .C: set and .A = error code if invalid
.proc is_valid_name
@name = r4
	stxy @name
	ldy #$00

; first character must be a letter, '@', or an object-local '.'
@l0:	lda (@name),y
	iny
	jsr iswhitespace
	beq @l0

	; check first non whitespace char
	cmp #'@'
	beq @cont
	cmp #'.'
	beq @cont
	cmp #'a'
	bcc @err
	cmp #'Z'+1
	bcs @err

	; make sure string is not an opcode (opcodes are not valid labels).
	lda zp::line
	pha
	lda zp::line+1
	pha
	lda @name
	sta zp::line
	lda @name+1
	sta zp::line+1
	tya
	pha			; save name offset (isopcode clobbers .Y)
	CALLMAIN asm::isopcode
	pla
	tay			; restore name offset
	pla
	sta zp::line+1
	pla
	sta zp::line
	bcc @err

	; following characters must be between '0' and 'Z'
@cont:
@l1:	lda (@name),y
	jsr isseparator
	beq @done
	cmp #'.'		; object qualifier within a symbol name
	beq @nextchar
	cmp #'0'
	bcc @err
	cmp #'Z'+1
	bcs @err
@nextchar:
	iny
	bne @l1
	beq @toolong		; unterminated byte-indexed input
@err:	RETURN_ERR ERR_ILLEGAL_LABEL

@toolong:
	RETURN_ERR ERR_LABEL_TOO_LONG
@done:	RETURN_OK
.endproc

;*******************************************************************************
; GET NAME
; Copies the name of the label ID given to the provided buffer
; IN:
;  - .XY: the ID of the label to get the name of
;  - r0:  destination with room for a page (normally lbl::namebuffer)
; OUT:
;  - (r0): the label name
;  - .Y:   the length of the copied label
.proc get_name
@dst = r0
	jsr loadlabel
	ldy #0
@copy:	PAGE_LOAD name, SYM_NAMES
	sta (@dst),y
	beq @done
	iny
	bne @copy
@done:	rts
.endproc

;*******************************************************************************
; GET ADDR
; Returns the address of the given label ID.
; IN:
;  - .XY: the ID of the label to get the address of
; OUT:
;  - label: label data is loaded (via loadlabel)
;  - .XY:   address of the label
;  - .C:    set if its value has not been assembled
.proc getaddr
	jsr loadlabel
	lda file_id
	bpl @unknown
	ldxy addr
	clc
	rts
@unknown:
	ldxy #$0000
	RETURN_ERR ERR_LABEL_UNDEFINED
.endproc

;*******************************************************************************
; GET FILE AND LINE
; Returns the file ID and the line number for the requested label ID
; IN:
;   - .XY: ID of label to get file/line # of
; OUT:
;   - .A:  file ID for label
;   - .XY: line number within file (zero if no source definition is available)
.proc get_file_and_line
	jsr loadlabel
	jsr project_edits
	ldxy lineno
	lda file_id
	and #LABEL_FILE_MASK
	clc
	rts
.endproc

;*******************************************************************************
; SET LOCATION
; Stores definition metadata for the already loaded symbol.
; IN:
;   - label_fileid: file ID of the symbol
;   - label_lineno: line number for the symbol
.proc set_location
	jsr live_record
	bne :+
	lda zp::label_lineno
	ora zp::label_lineno+1
	beq :+
	jsr insert_name			; a retired definition is live again
:	jsr forget_location

	; detach an existing symbol before assigning it to another file
	lda file_id
	eor zp::label_fileid
	and #LABEL_FILE_MASK
	beq same_file
	jsr unlink_file

	; fresh and recycled IDs have no previous file link
::new_record_location:
	lda #$01
same_file:
	pha
	lda zp::label_fileid
	and #LABEL_FILE_MASK
	sta zp::label_fileid

	; store the new file ID with the symbol's assembled flag
	lda file_id
	and #LABEL_ASSEMBLED
	ora zp::label_fileid
	sta file_id
	ldy #LABEL_FILE
	PAGE_STORE label, SYM_RECORDS
	ldxy zp::label_lineno
	stxy lineno
	jsr store_line
	jsr count_location
	pla
	beq @done
	jmp link_file
@done:	rts
.endproc

;*******************************************************************************
; REMAP FILES
; Translates saved file IDs after dbgi::load.
; OUT:
;   - .C: set if a saved file ID is invalid and the table was discarded
.proc remap_files
@id=r8
	jsr flush_edits
	jsr clear_file_heads
	ldxy #$0000
	stxy @id
@loop:	ldxy @id
	cmpw __label_num
	beq @done
	jsr loadlabel		; pending mappings were drained above
	lda lineno
	ora lineno+1
	beq @next

	; translate the saved file ID to its ID in this session
	lda file_id
	and #LABEL_FILE_MASK
	CALL FINAL_BANK_DEBUG, dbgi::globalfile
	jcs clear_load_error
	sta zp::label_fileid
	jsr forget_location
	lda file_id
	and #LABEL_ASSEMBLED
	ora zp::label_fileid
	sta file_id
	ldy #LABEL_FILE
	PAGE_STORE label, SYM_RECORDS
	jsr count_location
@next:	jsr link_file
	incw @id
	jmp @loop
@done:	clc
@ret:	rts
.endproc

;*******************************************************************************
; IS DEFINITION SEPARATOR
; IN:
;  - .A: character to test
; OUT:
;  - .Z: set if the char is whitespace or a ':'
.proc is_definition_separator
	cmp #':'
	beq :+		; -> rts
	; fall through to iswhitespace
.endproc

;*******************************************************************************
; ISWHITESPACE
; Checks if the given character is a whitespace character
; IN:
;  - .A: the character to test
; OUT:
;  - .Z: set if if the character in .A is whitespace
.proc iswhitespace
	cmp #$0d	; newline
	beq :+
	cmp #$09	; TAB
	beq :+
	cmp #' '
:	rts
.endproc

;*******************************************************************************
; ISSEPARATOR
; IN:
;  - .A: the character to test
; OUT:
;  - .Z: set if the char in .A is any separator
.proc isseparator
@xsave=zp::util
	; do fast check for alpha + '@'
	cmp #$40
	bcc @other
	cmp #$5b
	bcc @done

@other:	jsr iswhitespace
	beq @done

	stx @xsave
	ldx #@numops-1
:	cmp @ops,x
	beq @end
	dex
	bpl :-
@end:	php
	ldx @xsave
	plp
@done:	rts
@ops: 	.byte '(', ')', '+', '-', '*', '/', '[', ']', '^', '&', K_PIPE, ',', ':',0
	.byte '<', '>', '=', '!'
@numops = *-@ops
.endproc

;*******************************************************************************
; INDEX
; Rebuilds the address index when its keys or membership have changed.
; OUT:
;   - .C: clear
.proc index
	jsr flush_edits
@slot = r4
@idx = r6
	lda address_index_dirty
	jeq @done
	lda __label_num+1
	bne @busy
	lda __label_num
	cmp #BUSY_RECORDS
	bcc @build
@busy:	CALL FINAL_BANK_DEBUG, working::show
	jsr @build
	CALL FINAL_BANK_DEBUG, working::hide
	clc
	rts

@build:	lda #$00
	sta address_index_dirty
	sta @slot
	sta @slot+1
	sta @idx
	lda #>label_addresses_sorted
	sta @idx+1
	ldxy #$ffff
	stxy zero_id

@next:	ldxy @slot
	cmpw __label_num
	beq @sort
	jsr loadlabel
	jsr live_record
	beq @advance

	; remember an assembled integer label at address zero
	lda addr
	ora addr+1
	bne @keys
	lda file_id
	bpl @keys
	lda flags
	and #$fe
	cmp #(SEG_FLOAT << 1)
	beq @keys
	ldxy @slot
	stxy zero_id

	; write this address and ID to their parallel arrays
@keys:	ldxy addr
	jsr @put
	ldxy @slot
	jsr @put
	incw @idx
	incw @idx
@advance:
	incw @slot
	jmp @next
@sort:	CALL FINAL_BANK_MACROS, ::symbol_sort::run
@done:	clc
	rts

; write .XY to the current index slot
@put:	tya
	ldy #$01
	PAGE_STORE @idx, SYM_INDEXES
	txa
	dey
	PAGE_STORE @idx, SYM_INDEXES
	; toggle between corresponding words in the address and ID arrays
	lda @idx+1
	eor #>(label_addresses_sorted ^ label_addresses_sorted_ids)
	sta @idx+1
	rts
.endproc

;*******************************************************************************
; ENSURE INDEX
; Rebuilds the address index if needed.
; IN:
;   - .XY: requested address or index
; OUT:
;   - .XY: preserved
.proc ensure_index
	lda address_index_dirty
	beq @done

	; save the requested index and scratch registers across the sort
	txa
	pha
	tya
	pha
	ldx #$1f
@save:	lda zp::tmp10,x
	pha
	dex
	bpl @save
	jsr index
	ldx #$00
@load:	pla
	sta zp::tmp10,x
	inx
	cpx #$20
	bcc @load
	pla
	tay
	pla
	tax
@done:	rts
.endproc

;*******************************************************************************
; RECORD POINTER
; Computes the byte offset of a symbol record.
; IN:
;  - .XY: symbol ID
; OUT:
;  - label: record offset
.proc record_pointer
@tmp=temp
	; get address of the label data to (*SIZEOF_LABEL)
	stxy label

	txa
	asl			; *2
	sta @tmp
	rol label+1
	ldx label+1
	stx @tmp+1
	asl			; *4
	rol label+1
	adc @tmp		; *6
	sta label
	lda label+1
	adc @tmp+1
	sta label+1
	asl label		; *12
	rol label+1

	; add offset to labels data
	lda label
	clc
	adc #<labels
	sta label
	lda label+1
	adc #>labels
	sta label+1

	rts
.endproc

;*******************************************************************************
; LOAD LABEL
; Loads the label pointers for the label of the given ID
; IN:
;   - .XY: id of the label to get the data for
; OUT
;   - label, flags, hash, addr, id, name: values for the requested label
.proc loadlabel
	jsr record_pointer
	; fall through to read_label
.endproc

;*******************************************************************************
; READ LABEL
; Loads the complete record at the current symbol pointer.
; IN:
;   - label: record offset
; OUT:
;   - flags through lineno: fields from the matched record
.proc read_label
	ldxy label
	jmp sympage::copy_record
.endproc

;*******************************************************************************
; HASH NAME
; Returns a hash key for the given label
; IN:
;   - .XY: address of the label to return hash key for
; OUT:
;   - hash: hashed value for the symbol
.proc hash_name
@name=r0
	stxy @name
	ldy #$00
	sty hash
	sty hash+1
@l0:
	lda (@name),y
	jsr isseparator
	beq @done
	pha
	ldx #$05
@rotate:
	asl hash
	rol hash+1
	bcc :+
	inc hash
:	dex
	bne @rotate
	pla
	eor hash
	sta hash
	iny
	bne @l0

@done:	ldxy hash
	rts
.endproc

;*******************************************************************************
; GET LIST
; Returns the address of the linked list of symbols for the given hash value
; The list returned is based on the lower 11 bits of the hash
; IN:
;  - .XY: the symbol's hash
; OUT:
;  - list: the address of the list
.proc getlist
	; get offset of bucket for the given hash
	tya
	and #$07		; only use low 3 bits of MSB
	sta bucket+1

	; *2 to get word alignment
	txa
	asl
	rol bucket+1
	adc #<label_buckets
	sta bucket
	lda bucket+1
	adc #>label_buckets
	sta bucket+1

	; initialize list pointer to first element
	ldy #$00
	LOADB_Y bucket
	sta list
	iny
	LOADB_Y bucket
	sta list+1
	rts
.endproc

;*******************************************************************************
; LIST NEXT
; Advances the given symbol linked list to the next node
; IN:
;   - r0: the list to advance
; OUT:
;   - r0: now points to next node in list
;   - .C: set if the list is already at the end
.proc listnext
@tmp=ra
	ldy #LIST_NEXT		; offset to NEXT pointer

	; check if we're already at end of the list, and return .C set if so
	PAGE_LOAD list, SYM_NODES		; get LSB of NEXT pointer
	sta @tmp
	tax
	iny
	PAGE_LOAD list, SYM_NODES		; get MSB
	ora @tmp		; is NEXT pointer value $0000?
	beq @end		; if so, we're at the end of the list

	; update list pointer to next node
	PAGE_LOAD list, SYM_NODES
	stx list
	sta list+1
	RETURN_OK

@end:	sec
	rts
.endproc

;*******************************************************************************
; LIST END
; Follows the list pointer until it is at the tail of the list (last node)
; LIST END
.proc listend
:	jsr listnext
	bcc :-
	rts
.endproc

;*******************************************************************************
; LIST APPEND
; Appends the given pointer to the current list
; IN:
;   - list:  list to advance
;   - label: pointer to symbol data to append as node to the list
.proc listappend
	; check if the list already exists
	iszero list
	bne @append_list

	; empty list, initialize it by creating the HEAD node
	ldy #$00
	lda listtop
	STOREB_Y bucket
	iny
	lda listtop+1
	STOREB_Y bucket
	jmp @set_node	; continue to write the LABEL and NEXT pointers for node

@append_list:
	; go to end of existing list and point TAIL to node we WILL add
	jsr listend

	ldy #LIST_NEXT
	lda listtop
	PAGE_STORE list, SYM_NODES
	iny
	lda listtop+1
	PAGE_STORE list, SYM_NODES

@set_node:
	; write the data for this new node (label pointer)
	ldy #LIST_LABEL
	lda label
	PAGE_STORE listtop, SYM_NODES
	iny
	lda label+1
	PAGE_STORE listtop, SYM_NODES

	; set NEXT pointer for new node to 0 (TAIL)
	ldy #LIST_NEXT
	lda #$00
	PAGE_STORE listtop, SYM_NODES
	iny
	PAGE_STORE listtop, SYM_NODES

	; move listtop to next available node
	lda listtop
	clc
	adc #SIZEOF_LABEL_LIST_NODE
	sta listtop
	bcc @done
	inc listtop+1

@done:	rts
.endproc

;*******************************************************************************
; FIND IN LIST
; Seeks for the given symbol name in the given list
; IN:
;   - .XY:  name of the symbol to look for
;   - list: linked list of bucket containing symbol
; OUT:
;   - .C:    set if the label is not found
;   - .A:    ERR_LABEL_UNDEFINED (if .C is set)
;   - label: if found, pointer to the label data for the matching symbol
.proc find_in_list
@sym   = r0
@len   = r2
@name  = temp
@other = temp+2
	; check if the list exists
	iszero list
	beq @notfound

	stxy @name

	; get the length to compare
	ldy #0
:	lda (@name),y
	jsr isseparator
	beq @cont
	iny
	bne :-
	beq @notfound
@cont:	sty @len

@l0:	; get address of the label data for this node
	ldy #LIST_LABEL
	PAGE_LOAD list, SYM_NODES
	sta @sym
	iny
	PAGE_LOAD list, SYM_NODES
	sta @sym+1
	ora @sym
	beq @notfound	; if LABEL address is $0000, label doesn't exist in list

	; first: does the HASH match? if not, don't bother comparing the NAME
	ldy #LABEL_HASH
	PAGE_LOAD @sym, SYM_RECORDS	; LSB of symbol's hash
	cmp hash
	bne @next
	iny
	PAGE_LOAD @sym, SYM_RECORDS	; MSB of symbol's hash
	cmp hash+1
	bne @next

	; hash matches, does the NAME match?
	ldy #LABEL_NAME
	PAGE_LOAD @sym, SYM_RECORDS
	sta @other
	iny
	PAGE_LOAD @sym, SYM_RECORDS
	sta @other+1
	lda @len
	jsr cmp_name	; do labels match?
	beq @found	; if so, we're done

@next:	jsr listnext	; move list to next node (if there is one)
	bcc @l0

@notfound:
	RETURN_ERR ERR_LABEL_UNDEFINED

@found:	; set the label pointer to the matching label's data
	ldy #LIST_LABEL
	PAGE_LOAD list, SYM_NODES
	sta label
	iny
	PAGE_LOAD list, SYM_NODES
	sta label+1
	RETURN_OK
.endproc

;*******************************************************************************
; DUMP
; Dumps the symbol table to the open file.
; A 2-byte header (number of symbols) is stored first
; Named symbol records include definition lines and file IDs local to dbgi::dump's
; filename table, preserving the assembled bit. Anonymous symbols are omitted.
.proc dump
	lda #$00
	beq dump_records
.endproc

;*******************************************************************************
; DUMP PROGRAM
; Writes the resolved symbols belonging to the assembled or linked program
; IN:
;   - output channel: open debug file
; OUT:
;   - .C: set on a symbol output error
.export __label_dump_program
.proc __label_dump_program
	lda #$01
	; fall through to dump_records
.endproc

;*******************************************************************************
; DUMP RECORDS
; Numbers the saved symbols consecutively, starting at zero
; IN:
;   - .A: zero for live editor symbols or nonzero for resolved program symbols
; OUT:
;   - .C: set on a symbol output error
.proc dump_records
@symname = r0
@symdata = r2
@cnt     = r4
@serial  = r6
	sta dump_resolved
	jsr flush_edits
	lda dump_resolved
	beq @all
	CALL FINAL_BANK_DEBUG, dbgi::prepare_object_files
	jmp @count
@all:	CALL FINAL_BANK_DEBUG, dbgi::preparefiles

	; count the records that will be written
@count:	ldxy #$0000
	stxy @cnt
	stxy @serial
@size:	ldxy @serial
	cmpw __label_num
	beq @header
	jsr loadlabel
	jsr dumpable_record
	beq :+
	incw @cnt
:	incw @serial
	jmp @size

@header:
	lda @cnt
	jsr krn::chrout
	lda @cnt+1
	jsr krn::chrout
	ora @cnt
	jeq @done
	jsr setup_for_load_or_dump
	ldxy #$0000
	stxy @serial
@l0:	ldxy @symdata
	jsr sympage::copy_record
	jsr dumpable_record
	bne @live
	jsr next_sym
	jmp @l0
@live:	ldy #$00
	SELECT_BANK "SYMBOLS"
@record:
	PAGE_LOAD @symdata, SYM_RECORDS
	cpy #LABEL_FILE
	bne @flags
	CALL FINAL_BANK_DEBUG, dbgi::dump_symbol_file
	jmp @nextbyte

	; write consecutive symbol IDs in the output file
@flags:	cpy #LABEL_ID
	bne :+
	lda @serial
	jmp @writebyte
:	cpy #LABEL_ID+1
	bne :+
	lda @serial+1
	jmp @writebyte
:	cpy #LABEL_FLAGS
	bne @writebyte
	cmp #(SEG_FLOAT << 1)
	bne @writebyte
	lda #(SEG_FLOAT_PACKED << 1)
@writebyte:
	jsr krn::chrout
@nextbyte:
	iny
	cpy #SIZEOF_LABEL
	bcc @record

	; write the packed value after a float record
	ldy #LABEL_FLAGS
	PAGE_LOAD @symdata, SYM_RECORDS
	cmp #(SEG_FLOAT << 1)
	bne @name
	ldy #LABEL_ADDR
	PAGE_LOAD @symdata, SYM_RECORDS
	tax
	iny
	PAGE_LOAD @symdata, SYM_RECORDS
	tay
	CALL FINAL_BANK_EXPR, expr::fconst_write
	bcs @ret
@name:
	ldy #LABEL_NAME
	PAGE_LOAD @symdata, SYM_RECORDS
	sta @symname
	iny
	PAGE_LOAD @symdata, SYM_RECORDS
	sta @symname+1
	; write the symbol name
	ldy #$00
	; name references are decoded by the paging backend
:	PAGE_LOAD @symname, SYM_NAMES
	jsr krn::chrout
	iny
	cmp #$00
	bne :-

	jsr next_sym
	incw @serial

	; decrement count and repeat until all labels are dumped
	lda @cnt
	bne :+
	dec @cnt+1
:	dec @cnt
	jne @l0
	lda @cnt+1
	jne @l0

@done:	clc
@ret:	rts
.endproc

;*******************************************************************************
; DUMPABLE RECORD
; Tests whether the selected symbol belongs in the current output file
; IN:
;   - file_id: file and assembled flag
;   - flags: symbol segment and addressing mode
;   - lineno: definition line
; OUT:
;   - .Z: set to omit this record
.proc dumpable_record
	lda dump_resolved
	jeq live_record
	bit file_id
	bpl @omit
	lda flags
	and #$fe		; segment zero is an unresolved import
	rts
@omit:	lda #$00
	rts
.endproc

;*******************************************************************************
; LOAD
; Loads the symbol table and rebuilds its hash map and per-file lists.
; OUT:
;   - .C: set on error (corrupt or truncated symbol table)
.proc load
@symname = r0
@symdata = r2
@cnt     = r4
	jsr clr

	; load the number of symbols
	jsr @getb
	sta __label_num
	sta @cnt
	jsr @getb
	sta __label_num+1
	sta @cnt+1

	; validate the symbol count
	ldxy __label_num
	cmpw #MAX_LABELS
	bcc :+
	beq :+
	lda #ERR_TOO_MANY_LABELS
	jmp @error

:	iszero __label_num
	bne :+
	RETURN_OK		; no symbols

:	jsr setup_for_load_or_dump

@l0:	; load each symbol
	ldy #$00
	SELECT_BANK "SYMBOLS"
:	jsr @getb
	PAGE_STORE @symdata, SYM_RECORDS
	iny
	cpy #SIZEOF_LABEL
	bcc :-

	; read a saved float value and replace it with its pool index
	ldy #LABEL_FLAGS
	PAGE_LOAD @symdata, SYM_RECORDS
	and #$fe
	cmp #(SEG_FLOAT_PACKED << 1)
	bne @nameptr
	CALL FINAL_BANK_EXPR, expr::fconst_read
	jcs @error

	tya
	ldy #LABEL_ADDR+1
	PAGE_STORE @symdata, SYM_RECORDS
	dey
	txa
	PAGE_STORE @symdata, SYM_RECORDS
	ldy #LABEL_FLAGS
	lda #(SEG_FLOAT << 1)
	PAGE_STORE @symdata, SYM_RECORDS
@nameptr:
	ldxy name_top
	stxy @symname
	ldy #LABEL_NAME
	lda @symname
	PAGE_STORE @symdata, SYM_RECORDS
	iny
	lda @symname+1
	PAGE_STORE @symdata, SYM_RECORDS

	; Read a terminated name into shared scratch before reserving pool space.
	ldy #0
@readname:
	jsr @getb
	sta sympage::name_buffer,y
	beq @checkspace
	iny
	bne @readname
	lda #ERR_IO_ERROR	; unterminated byte-indexed name
	jmp @error
@checkspace:
	jsr check_name_space
	jcs @error
	ldy #0
@storename:
	lda sympage::name_buffer,y
	PAGE_STORE @symname, SYM_NAMES
	beq @nameend
	iny
	bne @storename
@nameend:
	jsr advance_name
	jsr next_sym

	lda @cnt
	bne :+
	dec @cnt+1
:	dec @cnt
	jne @l0
	lda @cnt+1
	jne @l0

	; rebuild name buckets and file lists from the loaded records
	SELECT_BANK "SYMBOLS"
	lda #$00
	sta @cnt
	sta @cnt+1
@rebuild:
	ldxy @cnt
	cmpw __label_num
	beq @loaded
	jsr loadlabel
	ldxy @cnt		; each file link must identify its own record
	cmpw id
	bne @bad_id
	jsr live_record
	beq @dead
	jsr insert_name
	jmp :+
@dead:	lda #$01
	sta retired

	; rebuild the file's location count and symbol list
:	jsr count_location
	jsr link_file

	; use the stored hash to append the label to its bucket's list
	ldxy hash
	jsr getlist
	jsr listappend

	incw @cnt
	jmp @rebuild

@loaded:	lda #$01
	sta address_index_dirty	; defer the address sort until needed
	RETURN_OK

;-------------------------------------------------------------------------------
; read a byte from the file, checking for read errors/EOF
@getb:	jsr krn::readst
	bne @trunc
	jmp krn::chrin

@trunc:	pla			; unwind @getb's return address
	pla
@bad_id:
	lda #ERR_IO_ERROR

@error:	; fall through to clear_load_error
.endproc

;*******************************************************************************
; CLEAR LOAD ERROR
; Discards the incomplete symbol table after a failed load or file remap.
; IN:
;   - .A: error code
; OUT:
;   - .A: preserved error code
;   - .C: set
.proc clear_load_error
	pha
	SELECT_BANK "SYMBOLS"
	jsr clr			; don't leave a partially loaded symbol table
	pla
	sec
	rts

.endproc

;*******************************************************************************
; NEXT SYM
; Advances r2 to the next fixed-size record
.proc next_sym
@symdata = r2
	lda @symdata
	clc
	adc #SIZEOF_LABEL
	sta @symdata
	bcc :+
	inc @symdata+1
:	rts
.endproc

;*******************************************************************************
; SETUP FOR LOAD OR DUMP
.proc setup_for_load_or_dump
@symname = r0
@symdata = r2
	ldxy #0
	stxy @symname
	ldxy #labels
	stxy @symdata
	rts
.endproc

;*******************************************************************************
; CMP NAME
; Compares the string in (str0) to the label name in (str2)
; Compare the complete stored name directly in the paged pool.
; IN:
;  temp:   one of the strings to compare
;  temp+2: packed word-offset reference of the other string
;  .A:       the max length to compare
; OUT:
;  -A: 0 if strings are equal
;  .Z: set if the strings are equal
.export cmp_name
.proc cmp_name
@name = temp
@other = temp+2
	tax
	beq @nomatch
	tay
	PAGE_LOAD @other, SYM_NAMES
	bne @nomatch		; stored name must end at the requested length
@loop:	dey
	PAGE_LOAD @other, SYM_NAMES
	cmp (@name),y
	bne @nomatch
	dex
	bne @loop
	lda #0
	rts
@nomatch:
	lda #$ff
	rts
.endproc

;*******************************************************************************
; DISCOVER
; Records where a label is defined before assembly.
; IN:
;   - .XY:              qualified name in shared RAM
;   - zp::label_fileid: source file ID
;   - zp::label_lineno: physical definition line
; OUT:
;   - .XY: symbol ID on success
;   - .C: set if the name is invalid or symbol storage is full
.proc discover
	lda #ADD_DISCOVERED
	jmp addlabel
.endproc

;*******************************************************************************
; FIND VALUE
; Finds a label by name if it has an assembled or imported value.
; IN:
;   - .XY: source name
; OUT:
;   - .XY: symbol ID on success
;   - .C: set if absent or only discovered
.proc find_value
	lda #$01
	jmp lookup
.endproc

;*******************************************************************************
; INVALIDATE FILE
; Clears source-only locations before a reload or after a failed source load.
; IN:
;   - .A: source file ID
; OUT:
;   - r0-rf: preserved
.proc invalidate_file
	pha
	jsr settle_file
	pla
	tax
	DISCOVERY_LOAD located_lo
	bne @needed
	DISCOVERY_LOAD located_hi
	beq @done

	; walk this file's symbols and clear source-only locations
@needed:
	txa
	jsr first_file_symbol
@loop:	cpy #$ff
	beq @done
	jsr loadlabel
	lda file_id
	bmi @next		; keep the loaded program's assembled location
	jsr clear_line
@next:	ldxy id
	jsr next_file_symbol
	jmp @loop
@done:	rts
.endproc

;*******************************************************************************
; CLEAR LOCATION
; Clears one definition location and returns the next symbol ID in the file
; IN:
;   - .A: source file ID
;   - .XY: current symbol ID
; OUT:
;   - .XY: next symbol ID, or $ffff at the end of the file list
.export __label_clear_location
.proc __label_clear_location
	cmpw __label_num
	jcs first_file_symbol	; the table was replaced between idle visits
	pha
	jsr loadlabel
	lda file_id
	and #LABEL_FILE_MASK
	sta temp
	pla
	cmp temp
	jne first_file_symbol	; the next record moved to a different file
	jsr clear_line
	ldxy id
	jmp next_file_symbol
.endproc

;*******************************************************************************
; CLEAR LINE
; Clears the symbol's source line and updates the file's location count
; IN:
;   - label: loaded symbol record
.proc clear_line
	lda lineno
	ora lineno+1
	beq @done
	jsr forget_location
	lda #$00
	sta lineno
	sta lineno+1
	jmp store_line
@done:	rts
.endproc

;*******************************************************************************
; BEGIN EDITS
; Keeps idle processing out of an unfinished editor operation.
.export __label_begin_edits
.proc __label_begin_edits
	inc edit_depth
	rts
.endproc

;*******************************************************************************
; END EDITS
; Ends an editor operation without walking its symbols.
.export __label_end_edits
.proc __label_end_edits
	lda edit_depth
	beq @done
	dec edit_depth
@done:	rts
.endproc

;*******************************************************************************
; QUEUE EDIT
; Combines adjacent source edits into one line range and total line offset.
; IN:
;   - r0-r1: affected line
;   - r2: line offset ($01 insert, $ff delete, $00 character edit)
;   - r3: nonzero to preserve the affected line
;   - r5: source file ID, or $ff if unnamed
; OUT:
;   - r0-rf: preserved
.export __label_queue_edit
.proc __label_queue_edit
event_file = r6
event_prefix = r7
event_end = r9
event_delta = rb
edit_current_end = rd
@line = r0
@offset = r2
@preserve = r3
@file = r5
	ldx @file
	cpx #MAX_FILES
	bcs @empty
	DISCOVERY_LOAD located_hi
	bne @check
	DISCOVERY_LOAD located_lo
	beq @empty
@check:	lda @file
	jsr ready_bit
	beq @cache
	lda @file
	jsr file_queue_head
	beq @empty		; if entire file is being invalidated -> done

@cache:	jsr cache_edit
	bne @range
@empty:	rts

@range:
	ldx #$08
@save:	lda event_file,x
	pha
	dex
	bpl @save

	; record the preserved prefix and last invalidated line for this edit
	lda @file
	sta event_file
	ldxy @line
	stxy event_prefix
	stxy event_end
	lda #$00
	sta event_delta+1
	lda @offset
	sta event_delta
	bpl @retained
	dec event_delta+1
	incw event_end
@retained:
	lda @preserve
	bne @pending
	decw event_prefix

	; start a new range or compare this edit with the pending one
@pending:
	lda edit_file
	cmp #$ff
	jeq @new
	cmp event_file
	jne @flush

	; compare this edit with the pending range in current source coordinates
	ldxy edit_end
	add16 edit_delta
	stxy edit_current_end
	ldxy event_prefix
	cmpw edit_current_end
	bcc @touching
	bne @flush
@touching:
	ldxy event_end
	cmpw edit_prefix
	bcc @flush

	; extend the invalidated range back into the original source coordinates
	cmpw edit_current_end
	bcc @prefix
	beq @prefix
	sub16 edit_delta
	stxy edit_end
@prefix:
	ldxy event_prefix
	cmpw edit_prefix
	bcs @delta
	stxy edit_prefix
@delta:
	ldxy edit_delta
	add16 event_delta
	stxy edit_delta
	jmp @done

@flush:
	; queue the completed range before starting another edit run
	jsr enqueue_edit

	; save the new range and its line offset
@new:	lda edit_free
	bne @slot
	lda event_file
	jsr invalidate_queued_file
	jmp @done

@slot:	jsr reserve_edit_slot
	lda event_file
	sta edit_file
	ldxy event_prefix
	stxy edit_prefix
	ldxy event_end
	stxy edit_end
	ldxy event_delta
	stxy edit_delta
@done:	ldx #$00
@restore:
	pla
	sta event_file,x
	inx
	cpx #$09
	bcc @restore
	rts
.endproc

;*******************************************************************************
; EDIT SLOT
; Finds a nine-byte edit slot in the node pool.
; IN:
;   - .A: slot number, $01-$3f
; OUT:
;   - temp: node-pool offset
.proc edit_slot
	sta temp
	ldx #>SYM_EDIT_QUEUE
	stx temp+1
	asl
	asl
	asl
	bcc :+
	inc temp+1
:	clc
	adc temp		; nine bytes per slot
	bcc :+
	inc temp+1
:	sta temp
	rts
.endproc

;*******************************************************************************
; FILE QUEUE
; Addresses a file's head and tail in the queue directory.
; IN:
;   - .A: file ID
; OUT:
;   - temp: head address (tail at displacement MAX_FILES)
.proc file_queue
	sta temp
	lda #>SYM_EDIT_FILES
	sta temp+1
	rts
.endproc

;*******************************************************************************
; FILE QUEUE HEAD
; Reads the first range in the file's edit queue.
; IN:
;   - .A: file ID
; OUT:
;   - .A: first slot, or zero if empty
;   - temp: file queue directory address
.proc file_queue_head
	jsr file_queue
	ldy #$00
	jmp read_node_byte
.endproc

;*******************************************************************************
; CLEAR EDITS
; Initializes the range pool and clears the ready-file bitmap.
.proc clear_edits
	jsr reset_edit_cache
	sta edit_file
	lda #$00
	sta edit_jobs
	sta edit_depth
	sta work_stop
	sta work_file
	ldx #MAX_FILES/8-1
:	sta edit_ready,x
	dex
	bpl :-
	lda #<(1-SYM_EDIT_SLOTS)
	sta edit_free
	rts
.endproc

;*******************************************************************************
; READY BIT
; Tests whether a file has queued ranges
; IN:
;   - .A: file ID
; OUT:
;   - .X: bitmap byte index
;   - .Y: index of the file's bit mask
;   - .Z: set when the edit queue is empty
.proc ready_bit
	tax
	and #$07
	tay
	txa
	lsr
	lsr
	lsr
	tax
	lda edit_masks,y
	and edit_ready,x
	rts
.endproc
edit_masks: .byte $01,$02,$04,$08,$10,$20,$40,$80

;*******************************************************************************
; RESERVE EDIT SLOT
; Reserves an available slot for a new edit range.
; IN:
;   - .A: nonzero free-list head or unused slot index
; OUT:
;   - edit_slot_id: reserved slot
.proc reserve_edit_slot
	bpl @reuse

@unused:
	; $c1..$ff encode untouched slots $01..$3f, followed by zero
	inc edit_free
	and #SYM_EDIT_SLOTS-1
	sta edit_slot_id
	rts

	; take the first recycled slot off the free list
@reuse:	sta edit_slot_id
	jsr edit_slot
	ldy #$00
	jsr read_node_byte
	sta edit_free
	rts
.endproc

;*******************************************************************************
; ENQUEUE EDIT
; Appends the accumulated range to its file's queue
; IN:
;   - edit_file:    owner of the accumulated range, or $ff when empty
;   - edit_slot_id: reserved queue slot when a range is present
;   - edit_prefix:  last preserved line
;   - edit_end:     last invalidated line
;   - edit_delta:   signed line offset
; OUT:
;   - r0-rf: preserved
.proc enqueue_edit
	lda edit_file
	bmi @done
	jsr ready_bit
	bne @write
	lda edit_file
	jsr start_file_queue

	; store the range and the number of symbols present at the edit
@write:	lda edit_slot_id
	jsr edit_slot
	ldy #$00
	lda #$00
	jsr write_node_byte
	lda __label_num
	ldy #$07
	jsr write_node_byte
	iny
	lda __label_num+1
	jsr write_node_byte
	ldy #$06
@copy:	lda edit_file,y
	jsr write_node_byte
	dey
	bne @copy

	; link the new slot after the old tail, or install the first head
	lda edit_file
	jsr file_queue
	ldy #MAX_FILES
	jsr read_node_byte
	tax
	lda edit_slot_id
	jsr write_node_byte
	ldy #$00
	cpx #$00
	beq @link
	txa
	jsr edit_slot
@link:	lda edit_slot_id
	jsr write_node_byte

	lda #$ff
	sta edit_file
@done:	rts
.endproc

;*******************************************************************************
; START FILE QUEUE
; Adds a file with an empty range list to the idle worker.
; IN:
;   - .A: file ID
;   - .XY: byte index and bit index from ready_bit
.proc start_file_queue
	pha
	lda edit_masks,y
	ora edit_ready,x
	sta edit_ready,x
	pla
	ldx edit_jobs
	bne :+
	tax
	dex
	stx work_file
:	inc edit_jobs
	jsr file_queue
	lda #$00
	tay
	jsr write_node_byte
	ldy #MAX_FILES
	jmp write_node_byte
.endproc

.import __discover_queue_rescan

;*******************************************************************************
; INVALIDATE QUEUED FILE
; Replaces an overflowing file's ranges with a source rescan. A ready file
; with an empty list has no usable locations until its old ones are cleared.
; IN:
;   - .A: edited file ID
;   - src::activebuff: its source buffer
.proc invalidate_queued_file
	pha
	jsr ready_bit
	bne @release
	pla
	jsr start_file_queue
	jmp @rescan
@release:
	pla
	ldx #$00
	cmp work_file
	bne :+
	stx work_stop
:	jsr release_ranges
@rescan:
	JUMP FINAL_BANK_MACROS, __discover_queue_rescan
.endproc

;*******************************************************************************
; RANGE NEXT
; Reads the next edit slot in the queue.
; IN:
;   - .A: queue slot
; OUT:
;   - .A: next slot, or zero at the tail
.proc range_next
	jsr edit_slot
	ldy #$00
	jmp read_node_byte
.endproc

;*******************************************************************************
; APPLY RANGES
; Updates a definition line by applying queued edits in order.
; IN:
;   - .A: first slot, or zero
;   - .X: last slot to apply, or zero for the entire chain
;   - lineno: stored definition line
; OUT:
;   - lineno: mapped line, or zero if removed
.proc apply_ranges
@slot = temp+2
@last = temp+3
@next = r6
@limit = rd
	stx @last
@loop:	cmp #$00
	beq @done
	sta @slot
	jsr edit_slot
	ldxy temp
	jsr sympage::copy_edit
	ldxy id
	cmpw @limit
	bcs @advance		; definition was created after this edit
	ldxy lineno
	jsr map_edit
	stxy lineno
	txa
	ora lineno+1
	beq @done
@advance:
	lda @slot
	cmp @last
	beq @done
	lda @next
	jmp @loop
@done:	rts
.endproc

;*******************************************************************************
; MAP EDIT
; Calculates the definition line after one edit.
; IN:
;   - .XY: definition line
;   - r7-r8: last preserved line
;   - r9-ra: last invalidated line
;   - rb-rc: signed line offset
; OUT:
;   - .XY: updated line, or zero for an invalidated definition
.proc map_edit
@prefix = r7
@end = r9
@delta = rb
	cmpw @prefix
	bcc @done
	beq @done
	cmpw @end
	bcc @remove
	beq @remove
	add16 @delta
@done:	rts
@remove:
	ldxy #$0000
	rts
.endproc

;*******************************************************************************
; PROJECT EDITS
; Calculates the current definition line including pending edits.
; IN:
;   - id, file_id, lineno: loaded symbol metadata
; OUT:
;   - lineno: current definition line, or zero if unavailable
;   - r0-rf: preserved
.proc project_edits
@file = temp+4
	lda lineno
	ora lineno+1
	bne :+
	rts
:
	lda file_id
	and #LABEL_FILE_MASK
	cmp #MAX_FILES
	bcc :+
	rts
:
	ldx edit_jobs
	bne :+
	cmp edit_file
	bne @done
:	sta @file
@scratch = r6
@prefix = r7
	ldx #$08
@save:	lda @scratch,x
	pha
	dex
	bpl @save

	; find the first queued edit this symbol still needs
	lda @file
	jsr ready_bit
	beq @pending
	lda @file
	jsr file_queue_head
	bne :+
	sta lineno
	sta lineno+1
	beq @restore
:	sta @scratch
	lda @file
	cmp work_file
	bne @head
	lda work_stop
	beq @head
	lda work_cursor+1
	bmi @visited		; the last pending symbol moved to another file
	ldxy id
	cmpw work_cursor
	bcc @head
	beq @head
@visited:
	lda work_stop
	jsr range_next		; this symbol already received the active batch
	jmp @apply
@head:	lda @scratch
@apply:	ldx #$00
	jsr apply_ranges

	; apply the edit still being collected for this file
@pending:
	lda @file
	cmp edit_file
	bne @restore
	ldx #$05
@copy:	lda edit_prefix,x
	sta @prefix,x
	dex
	bpl @copy
	ldxy lineno
	jsr map_edit
	stxy lineno
@restore:
	ldx #$00
@pop:	pla
	sta @scratch,x
	inx
	cpx #$09
	bcc @pop
@done:	rts
.endproc

;*******************************************************************************
; SETTLE FILE
; Applies pending line edits to one file before changing a symbol.
; IN:
;   - .A: destination file ID
; OUT:
;   - r0-rf: preserved
.proc settle_file
@file = temp+4
	cmp #MAX_FILES
	bcs @done
	sta @file
	jsr reset_edit_cache
	lda @file
	cmp edit_file
	bne @ready
	jsr enqueue_edit
@ready:	lda @file
	jsr ready_bit
	beq @done

	; release the queued slots if this file has no locations left
	ldx @file
	DISCOVERY_LOAD located_lo
	bne @drain
	DISCOVERY_LOAD located_hi
	bne @drain
	cpx work_file
	bne :+
	lda #$00
	sta work_stop
:	txa
	pha
	ldx #$00
	jsr release_ranges
	pla
	jmp unready_file
@drain:
	; keep an unrelated partially processed batch at its current cursor
	ldx @file
	cpx work_file
	beq @same
	ldy #$03
@save:	lda work_file,y
	pha
	dey
	bpl @save
	stx work_file
	lda #$00
	sta work_stop
	jsr @same
	ldy #$00
@restore:
	pla
	sta work_file,y
	iny
	cpy #$04
	bcc @restore
@done:	rts
@same:	lda #$ff
	jmp preserve_step
.endproc

;*******************************************************************************
; FLUSH EDITS
; Applies all pending line edits before saving or remapping the symbol table.
.export __label_flush_edits = flush_edits
.proc flush_edits
	jsr enqueue_edit
@loop:	lda edit_jobs
	beq @done
	jsr choose_work
	lda work_file
	jsr settle_file
	jmp @loop
@done:	rts
.endproc

;*******************************************************************************
; LONG EDIT
; Checks whether publishing a definition could drain a long location update.
; IN:
;   - __label_num: symbol table size
; OUT:
;   - .C: set if location updates should run in the background
.export __label_long_edit
.proc __label_long_edit
	lda edit_jobs
	bne @size
	lda edit_file
	bmi @ready
@size:	lda __label_num
	cmp #<BUSY_RECORDS
	lda __label_num+1
	sbc #>BUSY_RECORDS
	rts
@ready:	clc
	rts
.endproc

;*******************************************************************************
; IDLE STEP
; Applies one queued symbol update between editor commands.
; OUT:
;   - .C: set if busy or a symbol update was attempted
.export __label_idle_step
.proc __label_idle_step
	lda edit_depth
	bne @busy
	lda __label_num
	ora __label_num+1
	beq @empty
	lda edit_file
	bpl @work
	lda edit_jobs
	beq @empty
@work:	lda #EDIT_BATCH_SIZE
	jsr preserve_step
@busy:	sec
	rts
@empty:	clc
	rts
.endproc

;*******************************************************************************
; CHOOSE WORK
; Selects the next ready file between batches in round-robin order.
; IN:
;   - edit_jobs: nonzero ready-file count
; OUT:
;   - work_file: selected file
.proc choose_work
	lda work_stop
	bne @done
@next:	inc work_file
	lda work_file
	and #MAX_FILES-1
	sta work_file
	jsr ready_bit
	bne @done
	lda edit_ready,x
	bne @next
	lda work_file		; skip the rest of an empty bitmap byte
	ora #$07
	sta work_file
	bne @next
@done:	rts
.endproc

;*******************************************************************************
; PRESERVE STEP
; Saves scratch registers while applying queued edits.
; IN:
;   - .A: maximum symbols to update, or $ff to finish the selected file
; OUT:
;   - r0-rf: preserved
;   - label through temp+4: preserved
.proc preserve_step
@scratch = r6
	tay
	ldx #$09
@regs:	lda @scratch,x
	pha
	dex
	bpl @regs
	ldx #$18
@labels:
	lda label,x
	pha
	dex
	bpl @labels

	; process one idle batch or finish all edits for the selected file
	tya
	bmi @drain
	pha
	jsr enqueue_edit
	jsr choose_work
	pla
	jsr step_file
	jmp @restore

@drain:	lda #BUSY_RECORDS
@quick:	pha
	jsr @one
	beq @finished
	pla
	sec
	sbc #$01
	bne @quick

	CALL FINAL_BANK_DEBUG, working::show
@busy:	jsr @one
	bne @busy
	CALL FINAL_BANK_DEBUG, working::hide
	jmp @restore
@finished:
	pla

@restore:
	ldx #$00
@restore_labels:
	pla
	sta label,x
	inx
	cpx #$19
	bcc @restore_labels
	ldx #$00
@restore_regs:
	pla
	sta @scratch,x
	inx
	cpx #$0a
	bcc @restore_regs
	rts

@one:	lda #$ff		; finish the active batch before any newer ranges
	jsr step_file
	lda work_file
	jmp ready_bit
.endproc

;*******************************************************************************
; STEP FILE
; Applies the current batch of edits to one symbol
; IN:
;   - work_file: file to visit
;   - .A: maximum ranges per batch, or $ff for all queued ranges
.proc step_file
@head = rf
@limit = r7
	sta @limit
	lda work_file
	jsr file_queue_head
	sta @head
	lda work_stop
	bne @visit

	; freeze the batch boundary so later edits start a separate walk
	lda @head
	bne @batch
	lda #$ff		; invalidate one old location per visit
	sta work_stop
	bne @first
@batch:	sta work_stop
	dec @limit
	beq @first
	jsr range_next
	bne @batch
@first:	lda work_file
	jsr first_file_symbol
	stxy work_cursor

	; find the next symbol with a location in this file
@visit:	ldxy work_cursor
	cpy #$ff
	beq @finish
	jsr loadlabel
	lda file_id
	and #LABEL_FILE_MASK
	cmp work_file
	bne @next
	lda lineno
	ora lineno+1
	beq @next

	; apply the batch and update the count if the location was removed
	lda @head
	bne @map
	sta lineno
	sta lineno+1
	beq @removed
@map:	ldx work_stop
	jsr apply_ranges
	lda lineno
	ora lineno+1
	bne @store
@removed:
	ldx work_file
	jsr decrement_locations
@store:	jsr store_line
@next:	ldxy id
	jsr next_file_symbol
	stxy work_cursor
	cpy #$ff
	bne @done

	; release the batch and check for more edits to this file
@finish:
	lda work_file
	ldx work_stop
	jsr release_ranges
	bne @reset		; more edits arrived after the batch was frozen
	lda work_file
	jsr unready_file
@reset:	lda #$00
	sta work_stop
@done:	rts
.endproc

;*******************************************************************************
; STORE LINE
; Writes the mapped definition line into the loaded record.
; IN:
;   - label: record offset
;   - lineno: definition line
.proc store_line
	bit file_id
	bmi @write
	lda lineno
	ora lineno+1
	bne @write
	jsr remove_name
	lda #$01
	sta retired
@write:	ldy #LABEL_LINE
	lda lineno
	PAGE_STORE label, SYM_RECORDS
	iny
	lda lineno+1
	PAGE_STORE label, SYM_RECORDS
	rts
.endproc

;*******************************************************************************
; RELEASE RANGES
; Returns processed edit slots to the free list.
; IN:
;   - .A: file ID
;   - .X: last slot to release, or zero for the whole queue
; OUT:
;   - .A: first remaining slot
;   - .Z: set if the queue is empty
.proc release_ranges
@head = temp+2
@file = temp+3
	sta @file
	jsr file_queue_head
	beq @done
	sta @head
	cpx #$00
	bne @tail
	ldy #MAX_FILES
	jsr read_node_byte
	tax
@tail:	txa
	jsr edit_slot
	ldy #$00
	jsr read_node_byte
	tax			; first slot remaining in the file queue

	; link the released slots to the front of the free list
	lda edit_free
	jsr write_node_byte
	lda @head
	sta edit_free

	; point the file queue at the first remaining slot
	lda @file
	jsr file_queue
	txa
	jmp write_node_byte
@done:	rts
.endproc

;*******************************************************************************
; UNREADY FILE
; Removes a file whose last pending update has finished from the bitmap.
; IN:
;   - .A: ready file ID
.proc unready_file
	jsr ready_bit
	lda edit_masks,y
	eor edit_ready,x
	sta edit_ready,x
	dec edit_jobs
	rts
.endproc

;*******************************************************************************
; CLEAR FILE HEADS
; Empties every per-file symbol list before rebuilding the label table.
.proc clear_file_heads
	ldxy #SYM_FILE_HEADS
	stxy temp
	ldy #$00
	lda #$ff
@loop:	PAGE_STORE temp, SYM_RECORDS
	iny
	cpy #<(MAX_FILES*2)
	bne @loop
	clc
	rts
.endproc

;*******************************************************************************
; FILE HEAD SLOT
; Locates a file's list head in the record pool.
; IN:
;   - .A: source file ID
; OUT:
;   - temp: paged offset
;   - temp+4: symbol pool
.proc file_head_slot
	asl			; file IDs fit in seven bits
	adc #<SYM_FILE_HEADS
	sta temp
	lda #>SYM_FILE_HEADS
	adc #$00
	sta temp+1
	lda #SYM_RECORDS
	sta temp+4
	rts
.endproc

;*******************************************************************************
; FILE NEXT SLOT
; Locates a symbol's next-ID entry in the record or node pool.
; IN:
;   - .XY: symbol ID
; OUT:
;   - temp: paged offset
;   - temp+4: symbol pool
.proc file_next_slot
	txa
	asl
	tax
	tya
	rol
	tay
	cpy #>(SYM_FILE_NEXT_SPLIT*2)
	bcc @records

	; store the upper IDs in the unused tail of the hash-node pool
	add16 #(SYM_FILE_NEXT_NODES-SYM_FILE_NEXT_SPLIT*2)
	stxy temp
	lda #SYM_NODES
	sta temp+4
	rts
@records:
	add16 #SYM_FILE_NEXT_RECORDS
	stxy temp
	lda #SYM_RECORDS
	sta temp+4
	rts
.endproc

;*******************************************************************************
; FIRST FILE SYMBOL
; Reads the first symbol ID belonging to a file.
; IN:
;   - .A: source file ID
; OUT:
;   - .XY: first symbol ID, or $ffff for an empty list
.export __label_first_file_symbol = first_file_symbol
.proc first_file_symbol
	jsr file_head_slot
	jmp read_file_slot
.endproc

;*******************************************************************************
; NEXT FILE SYMBOL
; Reads the next symbol ID belonging to the same file.
; IN:
;   - .XY: current symbol ID
; OUT:
;   - .XY: next symbol ID, or $ffff at the end of the list
.proc next_file_symbol
	jsr file_next_slot
	; fall through to read_file_slot
.endproc

;*******************************************************************************
; READ FILE SLOT
; Reads a symbol ID from a file-list slot.
; IN:
;   - temp: paged offset
;   - temp+4: symbol pool
; OUT:
;   - .XY: stored symbol ID
.proc read_file_slot
.macro LOAD_ID pool
	ldy #$00
	PAGE_LOAD temp, pool
	tax
	iny
	PAGE_LOAD temp, pool
	tay
	rts
.endmacro
	lda temp+4
	bne @nodes
	LOAD_ID SYM_RECORDS
@nodes:	LOAD_ID SYM_NODES
.endproc

;*******************************************************************************
; READ NODE BYTE
; Reads one byte relative to a node-pool offset.
; IN:
;   - temp: node-pool offset
;   - .Y: byte displacement
; OUT:
;   - .A: stored byte
.proc read_node_byte
	PAGE_LOAD temp, SYM_NODES
	rts
.endproc

;*******************************************************************************
; WRITE FILE SLOT
; Writes a symbol ID to a file-list slot.
; IN:
;   - temp: paged offset
;   - temp+4: symbol pool
;   - .XY: symbol ID
; OUT:
;   - temp+2..3: preserved successor ID
.proc write_file_slot
.macro STORE_ID pool
	tya
	ldy #$01
	PAGE_STORE temp, pool
	dey
	txa
	PAGE_STORE temp, pool
	rts
.endmacro
	lda temp+4
	bne @nodes
	STORE_ID SYM_RECORDS
@nodes:	STORE_ID SYM_NODES
.endproc

;*******************************************************************************
; WRITE NODE BYTE
; Writes one byte relative to a node-pool offset.
; IN:
;   - temp: node-pool offset
;   - .Y: byte displacement
;   - .A: byte to write
.proc write_node_byte
	PAGE_STORE temp, SYM_NODES
	rts
.endproc

;*******************************************************************************
; FIND FILE SLOT
; Finds the incoming link for an existing or new ID in descending order.
; IN:
;   - file_id: owning file and assembled flag
;   - id: symbol ID
; OUT:
;   - .C: set if the file ID is unavailable
;   - .XY: first ID less than or equal to id, or $ffff
;   - temp: incoming link offset
;   - temp+4: incoming link pool
;   - temp+2..3: preserved successor ID
.proc find_file_slot
	lda file_id
	and #LABEL_FILE_MASK
	cmp #MAX_FILES
	bcs @done
	jsr file_head_slot
@find:	jsr read_file_slot
	cpy #$ff
	beq @found
	cmpw id
	bcc @found
	beq @found
	jsr file_next_slot
	jmp @find
@found:	clc
@done:	rts
.endproc

;*******************************************************************************
; LINK FILE
; Inserts the loaded symbol into its file's list in descending ID order.
; IN:
;   - id: symbol ID
;   - file_id: owning file and assembled flag
.proc link_file
@successor = temp+2
	jsr find_file_slot
	bcs @done
	stxy @successor

	; point the incoming link at the inserted symbol
	ldxy id
	jsr write_file_slot

	; point the inserted symbol at the old successor
	ldxy id
	jsr file_next_slot
	ldxy @successor
	jmp write_file_slot
@done:	rts
.endproc

;*******************************************************************************
; UNLINK FILE
; Removes the loaded symbol from its old file's list.
; IN:
;   - id: symbol ID
;   - file_id: old owning file and assembled flag
.proc unlink_file
@successor = temp+2
	ldxy id
	jsr next_file_symbol
	stxy @successor

	jsr find_file_slot
	bcs @done
	cmpw id
	bne @done

	; advance a pending idle visit past the removed symbol
	cmpw work_cursor
	bne @replace
	ldxy @successor
	stxy work_cursor
@replace:
	ldxy @successor
	jmp write_file_slot
@done:	rts
.endproc

;*******************************************************************************
; LOCATED FILE
; Selects the counter for a loaded symbol with a source location.
; IN:
;   - file_id: loaded symbol's file and assembled flag
;   - lineno: loaded symbol's definition line
; OUT:
;   - .X: file ID when carry is clear
;   - .C: set if the symbol has no source location
.proc located_file
	lda file_id
	and #LABEL_FILE_MASK
	tax
	cpx #MAX_FILES
	bcs @none
	lda lineno
	ora lineno+1
	beq @none
	clc
	rts
@none:	sec
	rts
.endproc

;*******************************************************************************
; COUNT LOCATION
; Counts a loaded symbol's source location.
; IN:
;   - file_id: loaded symbol's file and assembled flag
;   - lineno: loaded symbol's definition line
.proc count_location
	jsr located_file
	bcs @done
	DISCOVERY_LOAD located_lo
	clc
	adc #$01
	DISCOVERY_STORE located_lo
	bcc @done
	DISCOVERY_LOAD located_hi
	adc #$00
	DISCOVERY_STORE located_hi
@done:	rts
.endproc

;*******************************************************************************
; FORGET LOCATION
; Removes a loaded symbol's previous source location from its file count.
; IN:
;   - file_id: loaded symbol's file and assembled flag
;   - lineno: loaded symbol's definition line
.proc forget_location
	jsr located_file
	bcc decrement_locations
	rts
.endproc

;*******************************************************************************
; DECREMENT LOCATIONS
; Removes one live definition from its file's counter.
; IN:
;   - .X: source file ID
.proc decrement_locations
	DISCOVERY_LOAD located_lo
	sec
	sbc #$01
	DISCOVERY_STORE located_lo
	bcs @done
	DISCOVERY_LOAD located_hi
	sbc #$00
	DISCOVERY_STORE located_hi
@done:	rts
.endproc

BANKED_SEG "MACROCODE", FINAL_BANK_MACROS
.scope symbol_sort
;*******************************************************************************
; READ KEY
; Reads a 16-bit sort key from the mapped index or in one REU transfer.
; IN:
;   - ptr: zero-page pointer to the index entry
; OUT:
;   - key: two-byte key in zero page
.macro READ_KEY ptr, key
.ifdef vic20
	ldy #$00
	LOADB_Y ptr
	sta key
	iny
	LOADB_Y ptr
	sta key+1
.else
	ldxy ptr
	lda #key
	CALL FINAL_BANK_SYMBOLS, sympage::copy_index_key
.endif
.endmacro

;*******************************************************************************
; INDEX
; Sorts address keys and their corresponding symbol IDs.
;
; Code adapted from code by Vladimir Lidovski aka litwr (with help of BigEd)
; via codebase64.org
.proc run
@i          = r0
@j          = r2
@a          = r4
@b          = r6
@ub         = r8
@lb         = ra
@tmp        = rc
@num        = re
@idi        = zp::tmp10
@idj        = zp::tmp12
@sp         = zp::tmp14
@arr        = zp::util+2
	lda __label_indexed_count+1
	bne @index_by_addr	; > 255 labels -> sort
	lda __label_indexed_count
	cmp #$02
	bcs @index_by_addr
	clc
	rts			; 0 or 1 labels -> nothing to sort

;-------------------------------------------------------------------------------
; index by address
@index_by_addr:
.ifdef vic20
	lda #SYMBOL_INDEXES_BANK
	sta $9ffa
	lda #SYMBOL_INDEXES_BANK+1
	sta $9ffc
	ldxy #$4000
.else
	ldxy #label_addresses_sorted
.endif
	stxy @arr
	; @num = 2*(__label_indexed_count-1)
	lda __label_indexed_count
	sec
	sbc #$01
	sta @num
	lda __label_indexed_count+1
	sbc #$00
	sta @num+1
	asl @num
	rol @num+1

	; skip partitions for keys already in order, including all-zero addresses
	ldxy @arr
	stxy @i
	add16 @num
	stxy @ub
	READ_KEY @i, @b
@ordered:
	ldxy @b
	stxy @a
	ldxy @i
	add16 #$02
	stxy @i
	READ_KEY @i, @b
	jsr addr_comparator
	bcc @in_order
	bne @quicksort
@in_order:
	ldxy @i
	cmpw @ub
	bcc @ordered
	rts

@quicksort0:
	tsx
	cpx #16		; stack limit
	bcs @qsok

	ldx @sp
	txs

@quicksort:
	; initialize upper bound pointer to end of array to sort
	lda @arr
	sta @lb
	clc
	adc @num
	sta @ub
	lda @arr+1
	sta @lb+1
	adc @num+1
	sta @ub+1

	tsx
	stx @sp

@qsok:	; @i = @lb
	lda @lb
	sta @i
	lda @lb+1
	sta @i+1

	; @j = @ub
	ldy @ub+1
	sty @j+1
	lda @ub
	sta @j

	; @tmp = (@j + @i) / 2
	clc		; this code works only for the evenly aligned arrays
	adc @i
	and #$fc
	sta @tmp
	tya
	adc @i+1
	ror
	sta @tmp+1
	ror @tmp

	; @a = array[(@j+@i) / 2]
	READ_KEY @tmp, @a

@qsloop1:
	; @b = array[i]
	; while (@b  > @a) { inc @i }
	READ_KEY @i, @b

	jsr addr_comparator	; is @a < @b?
	bcc @qs_l1
	beq @qs_l1

	lda #$02		; move @i to next element
	clc
	adc @i
	sta @i
	bcc @qsloop1
	inc @i+1
	bne @qsloop1		; branch always

@qs_l1:	READ_KEY @j, @b
	jsr addr_comparator	; is @a < @b?
	bcs @qs_l3		; if so, break

	lda @j
	sec
	sbc #$02		; move @j to prev element
	sta @j
	bcs @qs_l1
	dec @j+1
	bne @qs_l1		; branch always

@qs_l3:
	lda @j			; compare iterators i and j
	cmp @i
	lda @j+1
	sbc @i+1
	bcc @qs_l8

	; each ID array starts MAX_LABELS words after its keys
	lda @i
	sta @idi
	lda @i+1
	clc
	adc #>(MAX_LABELS*2)
	sta @idi+1
	lda @j
	sta @idj
	lda @j+1
	clc
	adc #>(MAX_LABELS*2)
	sta @idj+1

	ldy #$01		; swap both bytes of each key and its ID
@qs_l6:
.ifdef vic20
	SWAPB_Y @i, @j
	SWAPB_Y @idi, @idj
.else
	CALL FINAL_BANK_SYMBOLS, ::sort_swap
.endif

	dey
	bpl @qs_l6

	clc
	lda #$02
	adc @i
	sta @i
	bcc :+
	inc @i+1
:	sec
	lda @j
	sbc #$02
	sta @j
	bcs :+
	dec @j+1
:	cmp @i
	lda @j+1
	sbc @i+1
	bcc @qs_l8		; stop before reading past either partition end
	jmp @qsloop1

@qs_l8:	lda @lb
	cmp @j
	lda @lb+1
	sbc @j+1
	bcs @qs_l5

	lda @i+1
	pha
	lda @i
	pha
	lda @ub+1
	pha
	lda @ub
	pha
	lda @j+1
	sta @ub+1
	lda @j
	sta @ub
	jsr @quicksort0

	pla
	sta @ub
	pla
	sta @ub+1
	pla
	sta @i
	pla
	sta @i+1

@qs_l5:	lda @i
	cmp @ub
	lda @i+1
	sbc @ub+1
	bcs @done

	lda @i+1
	sta @lb+1
	lda @i
	sta @lb
	jmp @qsok
@done:  rts

.endproc

;*******************************************************************************
; ADDR COMPARATOR
; Comparator for the quicksort procedure for sort-by ADDRESS.
; IN:
;   - @a: address of first address to compare (LHS of comparison)
;   - @b: address of second address to compare (RHS of comparison)
; OUT:
;   - .C: set if the address @a >= @b
;   - .Z: set if the values are equal
.proc addr_comparator
@a = r4
@b = r6
	lda @a+1
	cmp @b+1
	bne :+
	lda @a
	cmp @b
:	rts
.endproc

.endscope
BANKED_SEG "LABELS", FINAL_BANK_SYMBOLS

;*******************************************************************************
; INSERT NAME
; Adds the loaded symbol to the alphabetical index.
; IN:
;  - id: symbol ID
;  - name: word offset of the symbol's spelling
.proc insert_name
	lda #1
	bne change_name
.endproc

;*******************************************************************************
; REMOVE NAME
; Removes the loaded symbol from the alphabetical index if present.
; IN:
;  - id: symbol ID
;  - name: word offset of the symbol's spelling
.proc remove_name
	lda #0
.endproc
change_name:
	JUMP ALPHA_BANK, update_alpha

;*******************************************************************************
; RECORD NAME
; Reads the location of a symbol's spelling.
; IN:
;  - .XY: symbol ID
; OUT:
;  - r6: word offset of the name in SYM_NAMES
.proc record_name
@name = r6
	jsr record_pointer
	ldy #LABEL_NAME
	PAGE_LOAD label, SYM_RECORDS
	sta @name
	iny
	PAGE_LOAD label, SYM_RECORDS
	sta @name+1
	rts
.endproc

.ifdef c64
;*******************************************************************************
; SORT SWAP
; Exchanges one byte of the sort keys and their associated symbol IDs.
; IN:
;   - r0-r1: left key offset
;   - r2-r3: right key offset
;   - zp::tmp10: left ID offset
;   - zp::tmp12: right ID offset
;   - .Y: byte offset
.proc sort_swap
@left = r0
@right = r2
@left_id = zp::tmp10
@right_id = zp::tmp12
	INDEX_SWAP @left, @right
	INDEX_SWAP @left_id, @right_id
	rts
.endproc
.endif

;*******************************************************************************
; CACHE EDIT
; Skips repeated character edits to a line whose invalidation is already queued.
; IN:
;   - r2: line offset
;   - r3: preserve-line flag
;   - r0-r1: affected line
;   - r5: source file
; OUT:
;   - .Z: set for a redundant character edit
.proc cache_edit
@line = r0
@offset = r2
@preserve = r3
@file = r5
	lda @offset
	ora @preserve
	bne reset_edit_cache
	ldxy @line
	lda @file
	cmp char_cache
	bne @new
	cmpw char_cache+1
	beq @done
@new:	sta char_cache
	stxy char_cache+1
	lda #$01
@done:	rts
.endproc

;*******************************************************************************
; RESET EDIT CACHE
; Forgets the last character edit after a line or symbol changes.
; OUT:
;   - .Z: clear
.proc reset_edit_cache
	lda #$ff
	sta char_cache
	rts
.endproc

.ifdef vic20
BANKED_SEG "VIEWERS", ALPHA_BANK
ALPHA_BASE = $6000	; map the ID array into BLK3 while shifting
.else
BANKED_CODE "DBGUI", ALPHA_BANK
ALPHA_BASE = label_names_sorted_ids
.endif

;*******************************************************************************
; COMPARE ALPHA
; Compares the loaded symbol with the symbol at an alphabetical index.
; IN:
;  - .XY: alphabetical index
;  - r4: word offset of the loaded name
; OUT:
;  - .C, .Z: unsigned name comparison, with ID breaking ties
.proc compare_alpha
@needle       = r4
@candidate    = r6
@candidate_id = ra
@offset       = rc
	CALL FINAL_BANK_SYMBOLS, id_by_alpha_index
	stxy @candidate_id
	cmpw id
	beq @done
	CALL FINAL_BANK_SYMBOLS, record_name

	; reserve stack space for a block of each name
	tsx
	txa
	sec
	sbc #SYM_NAME_BLOCK*2
	tax
	txs
	lda #$00
	sta @offset

	; copy the next block of both names
@block:	tsx
	inx
	stx zp::bankaddr0
	lda @needle
	clc
	adc @offset
	tax
	ldy @needle+1
	bcc :+
	iny
:	CALL FINAL_BANK_SYMBOLS, sympage::copy_name
	tsx
	txa
	clc
	adc #SYM_NAME_BLOCK+1
	sta zp::bankaddr0
	lda @candidate
	clc
	adc @offset
	tax
	ldy @candidate+1
	bcc :+
	iny
:	CALL FINAL_BANK_SYMBOLS, sympage::copy_name

	tsx
	ldy #SYM_NAME_BLOCK
@char:	lda $0101,x
	cmp $0101+SYM_NAME_BLOCK,x
	bne @release
	cmp #$00
	beq @equal
	inx
	dey
	bne @char

	; advance by the block size in words
	lda @offset
	;sec
	adc #SYM_NAME_BLOCK/2-1
	sta @offset
	bne @block

@equal:	ldxy id
	cmpw @candidate_id

	; release the blocks, keeping the result of the comparison
@release:
	php
	pla
	tay
	tsx
	txa
	clc
	adc #SYM_NAME_BLOCK*2
	tax
	txs
	tya
	pha
	plp
@done:	rts
.endproc

;*******************************************************************************
; UPDATE ALPHA
; Inserts or erases the loaded symbol in the sorted ID array.
; IN:
;  - .A: one for insertion, zero for removal
;  - id: symbol ID
;  - name: word offset of the symbol's spelling
.proc update_alpha
@low    = r0
@high   = r2
@needle = r4
@mid    = r8
@insert = re
	; preserve the workspace of the edit, assembly or load in progress
	tay
	ldx #$0f
:	lda @low,x
	pha
	dex
	bpl :-
	lda label
	pha
	lda label+1
	pha
	lda temp
	pha
	lda temp+1
	pha

	sty @insert
	ldxy name
	stxy @needle
	ldxy #0
	stxy @low
	ldxy __label_indexed_count
	stxy @high
	cmpw @low
	jeq @absent

	; ascending definitions append after a single comparison
	sub16 #1
	jsr compare_alpha
	beq @last
	bcc @search
	ldxy @high
	stxy @low
	bcs @absent
@last:	ldxy @high
	sub16 #1
	stxy @low
	jmp @found

@search:
	ldxy @low
	cmpw @high
	beq @absent
	add16 @high
	tya
	lsr
	tay
	txa
	ror
	tax
	stxy @mid
	jsr compare_alpha
	beq @match
	bcc @before
	ldxy @mid
	stxy @low
	incw @low
	jmp @search

@before:
	ldxy @mid
	stxy @high
	jmp @search
@match:	ldxy @mid
	stxy @low
@found:	lda @insert
	bne @done
	beq @move
@absent:
	lda @insert
	beq @done
@move:	jsr shift_alpha
	lda #1
	sta address_index_dirty

@done:	pla
	sta temp+1
	pla
	sta temp
	pla
	sta label+1
	pla
	sta label
	ldx #$00
:	pla
	sta @low,x
	inx
	cpx #$10
	bne :-
	rts
.endproc

;*******************************************************************************
; SHIFT ALPHA
; Makes or closes a two-byte gap and publishes the new live count.
; IN:
;  - r0: alphabetical index
;  - re: one for insertion, zero for removal
;  - id: symbol ID to insert
.proc shift_alpha
@index = r0
@left = r2
@src = r4
@dst = r6
@hole = r8
@size = ra
@buffer = rc
@insert = re
	lda @index
	asl
	sta @hole
	lda @index+1
	rol
	adc #>ALPHA_BASE
	sta @hole+1

	ldxy __label_indexed_count
	lda @insert
	bne :+
	decw __label_indexed_count
	ldxy __label_indexed_count
:	sub16 @index
	stxy @left
	asl @left
	rol @left+1
.ifdef vic20
	lda $9ffc
	pha
	lda #SYMBOL_INDEXES_BANK+3
	sta $9ffc
	lda $9ff2
	pha
	ora #$30		; make BLK3 writable in the viewer bank
	sta $9ff2
.endif
	lda @left
	ora @left+1
	jeq @finish

	ldxy @hole
	stxy @src		; lower of the two overlapping spans
.ifdef c64
	; preserve the shared name buffer in unused index-pool space
	ldxy #sympage::name_buffer
	stxy @buffer
	lda #128
	sta @size
	ldxy #label_names_sorted
	lda #$90
	jsr alpha_dma
.endif
@next:	lda #128
	ldx @left+1
	bne :+
	cmp @left
	bcc :+
	lda @left
:	sta @size
	ldxy @left
	jsr @back
	stxy @left
	lda @insert
	beq @positions
	; work from the end during insertion to preserve unread slots
	ldxy @hole
	add16 @left
	stxy @src
@positions:
	ldxy @src
	add16 #2
	stxy @dst
.ifdef c64
	ldxy @src
	lda @insert
	bne :+
	ldxy @dst		; deletion moves the upper span down
:	lda #$91
	jsr alpha_dma
	ldxy @dst
	lda @insert
	bne :+
	ldxy @src
:	lda #$90
	jsr alpha_dma
.else
	ldy @size
	lda @insert
	beq @up
	tya
	bpl @down

	; move a full block up from its last byte
@downblock:
	.repeat 16
	dey
	lda (@src),y
	sta (@dst),y
	.endrepeat
	tya
	bne @downblock
	beq @copied

	; move the last partial block
@down:	dey
	lda (@src),y
	sta (@dst),y
	tya
	bne @down
	beq @copied

@up:	tya
	bmi @fullup
	ldy #$00
@uppart:
	lda (@dst),y
	sta (@src),y
	iny
	cpy @size
	bcc @uppart
	bcs @copied

	; move a full block down from its first byte
@fullup:
	ldy #$00
@upblock:
	.repeat 16
	lda (@dst),y
	sta (@src),y
	iny
	.endrepeat
	bpl @upblock
.endif

@copied:
	lda @insert
	bne @remaining
	lda @src
	clc
	adc @size
	sta @src
	bcc @remaining
	inc @src+1

@remaining:
	lda @left
	ora @left+1
	jne @next
.ifdef c64
	lda #128
	sta @size
	ldxy #label_names_sorted
	lda #$91
	jsr alpha_dma
.endif
@finish:
	lda @insert
	beq @restore
.ifdef c64
	; write the pair directly from the loaded ID in zero page
	ldxy #id
	stxy @buffer
	ldxy @hole
	lda #2
	sta @size
	lda #$90
	jsr alpha_dma
.else
	ldy #0
	lda id
	sta (@hole),y
	iny
	lda id+1
	sta (@hole),y
.endif
	incw __label_indexed_count
@restore:
.ifdef vic20
	pla
	sta $9ff2
	pla
	sta $9ffc
.endif
	rts

@back:	txa
	sec
	sbc @size
	tax
	bcs :+
	dey
:	rts
.endproc

.ifdef c64
;*******************************************************************************
; ALPHA DMA
; Copies a span between the index pool and a CPU buffer.
; IN:
;  - .XY: index pool offset
;  - .A: REU command
;  - ra: byte count
;  - rc: CPU buffer address
.proc alpha_dma
@size = ra
@buffer = rc
	php
	sei
	pha
	lda $01
	pha
	ora #$06
	sta $01
	lda @buffer
	sta $df02
	lda @buffer+1
	sta $df03
	stx $df04
	sty $df05
	lda #SYMBOL_RECORDS_REU_BANK+SYM_INDEXES
	sta $df06
	lda @size
	sta $df07
	lda #0
	sta $df08
	sta $df0a
	pla
	tax
	pla
	sta $df01
	stx $01
	plp
	rts
.endproc
.endif
