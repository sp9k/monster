.importzp __debug_src_line
.importzp __debug_file

.import __debug_buffer_fileid
.import __debug_discovery_fileid
.import __debug_edit_fileid, __debug_close_source, __debug_name_source
.import __debug_scratch_buffer
.import __debug_dump_symbol_file
.import __debug_addr2line
.import __debug_end_block
.import __debug_get_filename
.import __debug_line2addr
.import __debuginfo_init
.import __debuginfo_initonce
.import __debug_new_block
.import __debug_numfiles
.import __debug_rename_file
.import __debug_set_file
.import __debug_store_line

.import __debuginfo_dump
.import __debuginfo_load
.import __debuginfo_get_fileid
.import __debuginfo_set_seg_id
.import __debuginfo_top
.import __debug_prepare_files, __debug_dump_files, __debug_load_files
.import __debug_local_file, __debug_global_file
.import __debug_directive, __debug_startpass, __debug_endpass
.import __debug_drive_space
.import __debug_addr2line_drive, __debug_line2addr_drive
.import __debug_drive_has_line
.import __debug_drive_pages
.import __debug_begin_unit, __debug_end_unit, __debug_unload_unit
.import __debug_get_unit, __debug_find_unit, __debug_init_main

BLOCK_START_ADDR     = 0
BLOCK_STOP_ADDR      = 2
BLOCK_LINE_BASE      = 4
BLOCK_LINE_COUNT     = 6
BLOCK_FILE_ID        = 8
BLOCK_SEGMENT_ID     = 9
BLOCK_LINE_PROG      = 10
BLOCK_PROG_STOP_ADDR = 12
SIZEOF_BLOCK_HEADER  = 14

; debug-info units (see debug-units-plan.md)
MAX_UNITS    = 16
UNIT_MAIN    = $01	; unit 0 from a full assembly/link/load
UNIT_DRIVE   = $02	; unit has at least one SEG_DRIVE block
UNIT_NO_FILE = $ff	; begin_unit: take file ID from unit's first block

.import __debug_prepare_object_files, __debug_dump_prepared
.scope dbgi
	prepare_object_files = __debug_prepare_object_files
	dump_prepared = __debug_dump_prepared
	; Direct entries in FINAL_BANK_DEBUG (use CALL, not CALLMAIN).
	buffer_fileid = __debug_buffer_fileid
	discovery_fileid = __debug_discovery_fileid
	edit_fileid  = __debug_edit_fileid
	close_source = __debug_close_source
	name_source  = __debug_name_source
	scratch_buffer = __debug_scratch_buffer
	dump_symbol_file = __debug_dump_symbol_file
	preparefiles = __debug_prepare_files
	dumpfiles    = __debug_dump_files
	loadfiles    = __debug_load_files
	localfile    = __debug_local_file
	globalfile   = __debug_global_file

	; drive address space (.DRIVE/.ENDDRIVE).  Direct entries in
	; FINAL_BANK_DEBUG (use CALL/JUMP FINAL_BANK_DEBUG, not CALLMAIN)
	directive       = __debug_directive
	startpass       = __debug_startpass
	endpass         = __debug_endpass
	drive_space     = __debug_drive_space
	addr2line_drive = __debug_addr2line_drive
	line2addr_drive = __debug_line2addr_drive
	drive_has_line  = __debug_drive_has_line
	drive_pages     = __debug_drive_pages

	; debug-info units.  Direct entries in FINAL_BANK_DEBUG
	; (use CALL/JUMP FINAL_BANK_DEBUG, not CALLMAIN)
	begin_unit      = __debug_begin_unit
	init_main       = __debug_init_main
	end_unit        = __debug_end_unit
	unload_unit     = __debug_unload_unit
	get_unit        = __debug_get_unit
	find_unit       = __debug_find_unit
	addr2line    = __debug_addr2line
	dump         = __debuginfo_dump
	endblock     = __debug_end_block
	file         = __debug_file
	get_filename = __debug_get_filename
	getfileid    = __debuginfo_get_fileid
	line2addr    = __debug_line2addr
	load         = __debuginfo_load
	init         = __debuginfo_init
	initonce     = __debuginfo_initonce
	newblock     = __debug_new_block
	numfiles     = __debug_numfiles
	rename_file  = __debug_rename_file
	setfile      = __debug_set_file
	set_seg_id   = __debuginfo_set_seg_id
	srcline      = __debug_src_line
	storeline    = __debug_store_line
	top          = __debuginfo_top
.endscope
