.import __label_add
.import __label_discover, __label_find_value, __label_invalidate_file
.import __label_queue_edit, __label_begin_edits, __label_end_edits
.import __label_addanon
.import __label_addrmode
.import __label_address_by_id
.import __label_id_by_addr_index
.import __label_by_id
.import __label_by_addr
.import __label_by_addr_nth
.import __label_clr
.import __label_count_floats
.import __label_dump, __label_dump_program
.import __label_find, __label_find_exact
.import __label_get_addr
.import __label_get_banon
.import __label_get_fanon
.import __label_get_line
.import __label_get_name
.import __label_get_segment
.import __label_id_by_alpha_index
.import __label_flush_edits, __label_index, __label_indexed_count
.import __label_is_local
.import __label_isvalid
.import __label_load
.import __label_remap_files
.import __label_address
.import __label_num
.import __label_numanon
.import __label_anon_cursor
.import __label_popscope
.import __label_set
.import __label_set_addr
.import __label_setscope
.import __label_namespace_reset, __label_namespace_check
.import __label_namespace_open, __label_namespace_close
.import __label_source_scope

; SEGMENT ID FLAGS
SEG_UNDEF = $00	; segment is undefined (external)
SEG_ABS   = $ff	; symbol represents a constant (not tied to a segment)

; Debug-info block id for absolute code that runs in the disk drive's memory
; (.DRIVE/.ENDDRIVE).  Drive code are effectively SEG_ABS (never relocated)
SEG_DRIVE = $fe

; A named float constant (.EQ with a float value).  The symbol's ADDR field is
; an index into the evaluator's float pool rather than a value.  The FLAGS byte
; stores the segment in 7 bits and pads $7f back to SEG_ABS, so $7e is the
; highest live tag. Real object-local fragment IDs stop at 124. Global linker
; references are separate 16-bit pointers; resolved link symbols use SEG_ABS.
SEG_FLOAT = $7e
; On disk this distinct tag is followed by a packed five-byte payload.
; It must never be stored in an in-memory symbol or used as a segment index.
SEG_FLOAT_PACKED = $7d

SYM_UNRESOLVED = $ffff	; magic value for unresolved symbol ID

.import __sympage_name_buffer

.scope lbl
	flush_edits = __label_flush_edits ; direct entry in FINAL_BANK_SYMBOLS
	indexed_count = __label_indexed_count
	dump_program = __label_dump_program
	find_exact        = __label_find_exact ; direct entry in FINAL_BANK_SYMBOLS
	namebuffer        = __sympage_name_buffer ; 256-byte shared I/O scratch
	anon_cursor       = __label_anon_cursor
	discover          = __label_discover
	findvalue         = __label_find_value
	invalidate_file   = __label_invalidate_file
	; Direct entries in FINAL_BANK_SYMBOLS.
	queue_edit        = __label_queue_edit
	begin_edits       = __label_begin_edits
	end_edits         = __label_end_edits
	add               = __label_add
	addanon           = __label_addanon
	addrmode          = __label_addrmode
	idbyaddrindex     = __label_id_by_addr_index
	addr              = __label_address
	addr_and_mode     = __label_address_by_id
	by_id             = __label_by_id
	by_addr           = __label_by_addr
	by_addr_nth       = __label_by_addr_nth
	clr               = __label_clr
	; Direct entry in FINAL_BANK_SYMBOLS (no MAIN trampoline).
	count_floats      = __label_count_floats
	dump              = __label_dump
	load              = __label_load
	remapfiles        = __label_remap_files
	find              = __label_find
	get_banon         = __label_get_banon
	get_fanon         = __label_get_fanon
	get_line          = __label_get_line
	getname           = __label_get_name
	getsegment        = __label_get_segment
	getaddr           = __label_get_addr
	id_by_alpha_index = __label_id_by_alpha_index
	index             = __label_index
	islocal           = __label_is_local
	isvalid           = __label_isvalid
	num               = __label_num
	numanon           = __label_numanon
	popscope          = __label_popscope
	set               = __label_set
	setaddr           = __label_set_addr
	setscope          = __label_setscope
	namespace_reset   = __label_namespace_reset
	namespace_check   = __label_namespace_check
	namespace_open    = __label_namespace_open
	namespace_close   = __label_namespace_close
	source_scope      = __label_source_scope
.endscope
