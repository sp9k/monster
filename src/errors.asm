;*******************************************************************************
; ERRORS.ASM
; This file contains the error definitions for errors that may occur during
; assembly or some other situations (such as loading a file).  The errors
; are stored in a compressed, 5-bits per character, format.  You can generate
; compressed errors with the utils/compress-text.py tool.
;*******************************************************************************

.include "layout.inc"
.include "macros.inc"
.include "memory.inc"
.include "string.inc"
.include "text.inc"

.ifdef c64
.import __ram_mem01
.endif

.ifdef ultimem
.include "vic20/ultimem/banks.inc"
.endif

.segment "ERRORS"
;*******************************************************************************
err_unknown_err:
	;.byte "unknown error",0
	.byte $ab,$8b,$73,$d7,$76,$c5,$94,$8f,$90,$0

err_stack_underflow:
	;.byte "stack underflow",0
	.byte $9d,$1, $1a,$db, $ab,$84, $2c,$86, $63,$d7, $0

err_stack_overflow:
	;.byte "stack overflow",0
	.byte $9d,$1,$1a,$db,$7d,$85,$91,$8c,$7d,$c0

err_line_too_long:
	;.byte "oversized line",0
	.byte $7d,$85,$94,$c9,$d1,$44,$db,$9,$71,$40

err_invalid_expression:
	;.byte "invalid expression",0
	.byte $4b,$96,$b,$9,$26,$c5,$c4,$12,$2c,$d3,$4b,$ce,$0

err_invalid_args_for_macro:
	;.byte "invalid macro args",0
	.byte $4b,$96,$b,$9,$26,$cd,$8,$d2,$7e,$c1,$91,$d3,$0

err_syntax:
	;.byte "syntax error",0
	.byte $9e,$4e,$a0,$58,$d9,$52,$93,$d2,$0

err_invalid_directive:
	;.byte "invalid directive",0
	.byte $4b,$96,$b,$9,$26,$c4,$4c,$85,$1d,$9,$b1,$40

err_undefined_label:
	;.byte "label undefined",0
	.byte $60,$42,$2b,$1b,$ab,$84,$29,$89,$71,$44,$0

err_unmatched_endif:
	;.byte "endif with no if",0
	.byte $2b,$84,$49,$9b,$ba,$54,$46,$ce,$7e,$c9,$30,$0
err_too_many_macros:
	; .byte "too many macros",0
	.byte $a3,$cf,$db,$41,$76,$5b,$68,$43,$93,$d3,$0

;*******************************************************************************
err_unaligned_label:
	;.byte "label not left aligned",0
	.byte $60,$42,$2b,$1b,$73,$d4,$db,$5,$35,$1b,$b,$9,$3b,$85,$20,$0

err_illegal_opcode:
	;.byte "invalid opcode",0
	.byte $4b,$96,$b,$9,$26,$cf,$80,$cf,$21,$40

err_illegal_addrmode:
	;.byte "invalid addr mode",0
	.byte $4b,$96,$b,$9,$26,$c1,$21,$12,$db,$4f,$21,$40

err_oversized_operand:
	;.byte "oversized operand", 0
	.byte $7d,$85,$94,$c9,$d1,$44,$db,$d0,$2c,$81,$71,$0

err_illegal_label:
	;.byte "invalid label",0
	.byte $4b,$96,$b,$9,$26,$cc,$8,$85,$60,$0

err_label_too_long:
	; .byte "label too long",0
	.byte $60,$42,$2b,$1b,$a3,$cf,$db,$f,$71,$c0

err_unexpected_char:
	;.byte "unexpected char", 0
	.byte $ab,$85,$c4,$5,$1d,$5,$26,$c3,$40,$52,$0

err_value_expected:
	;.byte "expected value", 0
	.byte $2e,$10,$28,$d4,$29,$1b,$b0,$4c,$a9,$40

err_io:
	;.byte "io error"
	.byte $4b,$db,$2c,$92,$7c,$80

err_no_macro_name:
	;.byte "no macro name",0
	.byte $73,$db,$68,$43,$93,$db,$70,$4d,$28,$0

err_unresolvable_label:
	;.byte "label unresolvable",0
	.byte $60,$42,$2b,$1b,$ab,$92,$2c,$cf,$65,$81,$13,$5,$0

err_cyclic_include:
	;.byte "cyclic include",0
	.byte $1e,$43,$62,$43,$da,$4e,$1b,$15,$21,$40

err_failed_to_open_include:
	;.byte "cannot open include",0
	.byte $18,$4e,$73,$d4,$db,$d0,$2b,$9b,$4b,$83,$65,$44,$28,$0

err_overlapping_segments:
	;.byte "segment overlap",0
	.byte $99,$47,$69,$4e,$a6,$cf,$b1,$52,$60,$50,$0

err_max_files_exceeded:
	;.byte "too many files",0
	.byte $a3,$cf,$db,$41,$76,$5b,$32,$4c,$2c,$c0

err_param_name_too_long:
	;.byte "param name too long",0
	.byte $80,$52,$b,$5b,$70,$4d,$2e,$d4,$7b,$db,$63,$ce,$38,$0

err_line_not_found:
	;.byte "no line for address",0
	.byte $73,$db,$62,$4e,$2e,$c6,$7c,$9b,$9,$4,$91,$53,$98,$0

err_no_origin:
	;.byte "origin unset",0
	.byte $7c,$89,$3a,$4e,$dd,$4e,$99,$54,$0

err_branch_out_of_range:
	;.byte "range error",0
	.byte $90,$4e,$39,$5b,$2c,$92,$7c,$80

err_file_not_found:
	;.byte "file not found",0
	.byte $32,$4c,$2e,$ce,$7d,$1b,$33,$d5,$71,$0

err_unknown_segment:
	;.byte "unknown segment",0
	.byte $ab,$8b,$73,$d7,$76,$d3,$29,$cd,$2b,$94,$0

err_import_undefined:
	; .byte "import undefined",0
	.byte $4b,$50,$7c,$94,$dd,$4e,$21,$46,$4b,$85,$20,$0

err_pc_target_unwritable:
	; .byte "pc target unwritable",0
	.byte $80,$db,$a0,$52,$39,$54,$dd,$4e,$bc,$89,$a0,$42,$61,$40

err_cannot_reduce:
	; .byte "cannot reduce expr", 0
	.byte $18,$4e,$73,$d4,$dc,$85,$25,$43,$2e,$c5,$c4,$12,$0

err_too_many_open_files:
	;.byte "too many open files",0
	.byte $a3,$cf,$db,$41,$76,$5b,$7c,$5,$76,$c6,$4b,$5,$98,$0

err_logical_file_in_use:
	;.byte "logical file in use",0
	.byte $63,$c7,$48,$c1,$66,$c6,$4b,$5,$da,$4e,$dd,$53,$28,$0

err_drive_did_not_respond:
	;.byte "no drive response",0
	.byte $73,$db,$24,$89,$b1,$5b,$91,$53,$83,$ce,$99,$40

err_file_too_big:
	; .byte "file too big",0
	.byte $32,$4c,$2e,$d4,$7b,$db,$12,$47,$0

err_unnamed_buffer:
	;.byte "unnamed buffer",0
	.byte $ab,$8e,$b,$45,$26,$c2,$a9,$86,$2c,$80

err_too_many_buffers:
	;.byte "too many open buffers",0
	.byte $a3,$cf,$db,$41,$76,$5b,$7c,$5,$76,$c2,$a9,$86,$2c,$93,$0

err_no_filename:
	;.byte "no file name",0
	.byte $73,$db,$32,$4c,$2e,$ce,$b,$45,$0

err_no_open_scope:
	; .byte "no open scope",0
	.byte $73,$db,$7c,$5,$76,$d3,$1b,$d0,$28,$0

err_label_already_defined:
	.byte $60,$42,$2b,$1b,$b,$12,$28,$44,$ce,$c4,$29,$89,$71,$44,$0

err_too_many_labels:
	.byte $68,$58,$db,$1,$11,$4c,$9e,$c5,$c0,$c5,$29,$5,$20,$0

err_label_unknown_pass1:
	; .byte "unknown label address",0
	.byte $ab,$8b,$73,$d7,$76,$cc,$8,$85,$66,$c1,$21,$12,$2c,$d3,$0

err_invalid_command:
	.byte $4b,$96,$b,$9,$26,$c3,$7b,$4d,$b,$84,$0

err_copy_too_big:
	.byte $1b,$d0,$ce,$d3,$2b,$5,$1d,$9,$7b,$9b,$a3,$cf,$d8,$89,$38,$0

err_buffer_name_exists:
	.byte $15,$46,$31,$52,$db,$81,$69,$5b,$2e,$9,$9d,$13,$0

err_buffer_full:
	.byte $15,$46,$31,$52,$d9,$95,$63,$0

err_too_many_global_refs:
; "too many global refs"
.byte $a3,$cf,$db,$41,$76,$5b,$3b,$f,$10,$4c,$dc,$85,$34,$c0

err_too_many_segments:
; "too many segments"
.byte $a3,$cf,$db,$41,$76,$5b,$99,$47,$69,$4e,$a4,$c0

err_section_too_small:
; .byte "section overrun",0
.byte $99,$43,$a2,$4f,$76,$cf,$b1,$52,$95,$4e,$0

err_addrmode_mismatch:
; "conflicting addr modes"
.byte $1b,$ce,$33,$9,$1d,$9,$71,$db,$9,$4,$96,$cd,$79,$5,$98,$0

err_already_exported:
; "multiple definitions"
.byte $6d,$4c,$a2,$50,$61,$5b,$21,$46,$4b,$89,$a2,$4f,$74,$c0

err_unknown_type:
; "unknown type"
.byte $ab,$8b,$73,$d7,$76,$d4,$cc,$5,$0

err_unexpected_type:
; "unexpected type"
.byte $ab,$85,$c4,$5,$1d,$5,$26,$d4,$cc,$5,$0

err_conflicting_segments:
; "conflicting seg types"
.byte $1b,$ce,$33,$9,$1d,$9,$71,$db,$99,$47,$dd,$19,$81,$53,$0

err_data_in_bss:
; "bss has nonzero data"
.byte $14,$d3,$da,$1,$9e,$ce,$7b,$9a,$2c,$8f,$d9,$1,$a0,$40

err_oom:
; "out of memory"
.byte $7d,$54,$db,$c6,$db,$45,$6b,$d2,$c8,$0

err_ctx_full:
; "context full"
.byte $1b,$ce,$a1,$58,$a6,$c6,$ab,$c,$0

err_no_matching_scope:
; .byte "no matching scope",0
.byte $73,$db,$68,$54,$1a,$9,$71,$db,$98,$cf,$81,$40

err_filename_too_long:
; .byte "filename too long",0
.byte $32,$4c,$2b,$81,$69,$5b,$a3,$cf,$db,$f,$71,$c0

err_too_many_watches:
; .byte "too many watches",0
.byte $a3,$cf,$db,$41,$76,$5b,$b8,$54,$1a,$5,$98,$0

err_too_many_breakpoints:
; .byte "too many breakpoints",0
.byte $a3,$cf,$db,$41,$76,$5b,$14,$85,$a,$d0,$7a,$4e,$a4,$c0

err_rorg_not_absolute:
; .byte "rorg needs abs origin",0
.byte $93,$d2,$3e,$ce,$29,$44,$9e,$c1,$14,$db,$7c,$89,$3a,$4e,$0

err_unclosed_if:
; .byte "unclosed .if",0
.byte $ab,$83,$63,$d3,$29,$1b,$e2,$46,$0

err_unclosed_ctx:
; .byte "unclosed .mac or .rep",0
.byte $ab,$83,$63,$d3,$29,$1b,$e3,$41,$1e,$cf,$96,$dc,$91,$50,$0

err_cannot_assemble_log:
; .byte "cannot assemble log",0
.byte $18,$4e,$73,$d4,$d8,$53,$99,$4d,$13,$5,$db,$f,$38,$0

err_divide_by_zero:
; .byte "divide by zero",0
.byte $22,$56,$49,$5,$d8,$99,$de,$85,$93,$c0

err_duplicate_block:
; .byte "duplicate block",0
.byte $25,$50,$62,$43,$d,$5,$d8,$8c,$78,$cb,$0

err_unknown_key:
; .byte "unknown key",0
.byte $ab,$8b,$73,$d7,$76,$cb,$2e,$40

err_no_segments:
; .byte "no segments defined",0
.byte $73,$db,$99,$47,$69,$4e,$a4,$db,$21,$46,$4b,$85,$20,$0

err_too_many_ifs:
; .byte "too many nested ifs",0
.byte $a3,$cf,$db,$41,$76,$5b,$71,$53,$a1,$44,$da,$46,$98,$0

err_too_many_ifdefs:
; .byte "too many ifdefs",0
.byte $a3,$cf,$db,$41,$76,$5b,$49,$84,$29,$93,$0

err_ifdef_pass_mismatch:
; .byte "ifdef pass mismatch",0
.byte $49,$84,$29,$9b,$80,$53,$9e,$cd,$4c,$cd,$d,$3,$40,$0

err_missing_required_key:
; .byte "missing required key",0
.byte $6a,$53,$9a,$4e,$3e,$d2,$2c,$55,$4c,$85,$26,$cb,$2e,$40

err_too_many_objects:
; .byte "too many objects",0
.byte $a3,$cf,$db,$41,$76,$5b,$78,$8a,$28,$d4,$98,$0

err_duplicate_name:
; .byte "duplicate name",0
.byte $25,$50,$62,$43,$d,$5,$db,$81,$69,$40

err_segment_out_of_range:
; .byte "segment out of range",0
.byte $99,$47,$69,$4e,$a6,$cf,$ad,$1b,$79,$9b,$90,$4e,$39,$40

err_not_integral:
; .byte "non integral value",0
.byte $73,$ce,$da,$4e,$a1,$47,$90,$4c,$dd,$81,$65,$45,$0

err_invalid_alignment:
; .byte "invalid alignment",0
.byte $4b,$96,$b,$9,$26,$c1,$62,$47,$73,$45,$75,$0

err_watch_exists:
; .byte "watch already exists",0
.byte $b8,$54,$1a,$1b,$b,$12,$28,$44,$ce,$c5,$c2,$53,$a4,$c0

err_sid_format:
; invalid or unsupported sid
.byte $4b,$96,$0b,$09,$26,$cf,$96,$d5,$74,$d5,$84,$0f,$95,$05,$26,$d3,$49,$00
err_sid_address:
; sid address out of range
.byte $9a,$44,$d8,$44,$24,$85,$9c,$db,$7d,$54,$db,$c6,$dc,$81,$71,$c5,$00
err_expression_too_complex:
; expression too complex
.byte $2e,$10,$91,$53,$9a,$4f,$76,$d4,$7b,$db,$1b,$cd,$83,$5,$c0,$0

;*******************************************************************************
err_disk_full: .byte $22,$53,$5e,$c6,$ab,$0c,$00

err_no_linked_image:
; .byte "no linked image",0
.byte $73,$db,$62,$4e,$59,$44,$da,$4d,$9,$c5,$0

err_debugger_not_installed:
; .byte "debugger not installed",0
.byte $21,$42,$a9,$c7,$2c,$9b,$73,$d4,$da,$4e,$9d,$1,$63,$5,$20,$0

err_drive_stack_overflow:
; .byte "drive stack overflow",0
.byte $24,$89,$b1,$5b,$9d,$1,$1a,$db,$7d,$85,$91,$8c,$7d,$c0

err_no_active_program:
; .byte "no active program",0
.byte $73,$db,$8,$d4,$4d,$85,$dc,$12,$79,$d2,$b,$40

err_breakpoint_in_rom:
; .byte "breakpoint in rom",0
.byte $14,$85,$a,$d0,$7a,$4e,$a6,$c9,$76,$d2,$7b,$40

err_drive_not_absolute:
; .byte "drive needs abs origin",0
.byte $24,$89,$b1,$5b,$71,$45,$24,$db,$08,$93,$db,$d2,$49,$c9,$70,$00

err_nested_drive:
; .byte "nested .drive",0
.byte $71,$53,$a1,$44,$df,$04,$92,$56,$28,$00

err_enddrive_without_drive:
; .byte "enddrive with no drive",0
.byte $2b,$84,$24,$89,$b1,$5b,$ba,$54,$46,$ce,$7e,$c4,$92,$56,$28,$00

err_unclosed_drive:
; .byte "unclosed .drive",0
.byte $ab,$83,$63,$d3,$29,$1b,$e1,$12,$4d,$85,$00

err_too_many_units:
; .byte "too many units",0
.byte $a3,$cf,$db,$41,$76,$5b,$ab,$89,$a4,$c0

err_unknown_unit:
; .byte "no such unit",0
.byte $73,$db,$9d,$43,$46,$d5,$72,$54,$00

err_no_such_breakpoint:
; .byte "no such breakpoint",0
.byte $73,$db,$9d,$43,$46,$c2,$91,$41,$5c,$0f,$4b,$94,$00

err_drive_debug_off:
; .byte "drive debug off",0
.byte $24,$89,$b1,$5b,$21,$42,$a9,$db,$79,$86,$0

err_drive_busy:
; .byte "drive is busy",0
.byte $24,$89,$b1,$5b,$4c,$db,$15,$53,$c8,$0

err_out_of_range:
; .byte "value out of range",0
.byte $b0,$4c,$a9,$5b,$7d,$54,$db,$c6,$dc,$81,$71,$c5,$0

.linecont +
.define errors \
	err_unknown_err, \
	err_stack_underflow, \
	err_stack_overflow, \
	err_line_too_long, \
	err_invalid_expression, \
	err_invalid_args_for_macro, \
	err_syntax, \
	err_invalid_directive, \
	err_undefined_label, \
	err_unmatched_endif, \
	err_too_many_macros, \
	err_unaligned_label, \
	err_illegal_opcode, \
	err_illegal_addrmode, \
	err_oversized_operand,\
	err_illegal_label, \
	err_label_too_long, \
	err_unexpected_char, \
	err_value_expected, \
	err_io, \
	err_no_macro_name, \
	err_unresolvable_label, \
	err_cyclic_include, \
	err_failed_to_open_include, \
	err_overlapping_segments, \
	err_max_files_exceeded, \
	err_param_name_too_long, \
	err_line_not_found, \
	err_no_origin, \
	err_branch_out_of_range, \
	err_file_not_found, \
	err_unknown_segment, \
	err_import_undefined, \
	err_pc_target_unwritable, \
	err_cannot_reduce, \
	err_too_many_open_files, \
	err_logical_file_in_use, \
	err_drive_did_not_respond, \
	err_file_too_big, \
	err_unnamed_buffer, \
	err_too_many_buffers, \
	err_no_filename, \
	err_no_open_scope, \
	err_label_already_defined, \
	err_too_many_labels, \
	err_label_unknown_pass1, \
	err_invalid_command, \
	err_copy_too_big, \
	err_buffer_name_exists, \
	err_buffer_full, \
	err_too_many_global_refs, \
	err_too_many_segments, \
	err_section_too_small, \
	err_addrmode_mismatch, \
	err_already_exported, \
	err_unknown_type, \
	err_unexpected_type, \
	err_conflicting_segments, \
	err_data_in_bss, \
	err_oom, \
	err_ctx_full, \
	err_no_matching_scope, \
	err_filename_too_long, \
	err_too_many_watches, \
	err_too_many_breakpoints, \
	err_rorg_not_absolute, \
	err_unclosed_if, \
	err_unclosed_ctx, \
	err_cannot_assemble_log, \
	err_divide_by_zero, \
	err_duplicate_block, \
	err_unknown_key, \
	err_no_segments, \
	err_too_many_ifs, \
	err_too_many_ifdefs, \
	err_ifdef_pass_mismatch, \
	err_missing_required_key, \
	err_too_many_objects, \
	err_duplicate_name, \
	err_segment_out_of_range, \
	err_not_integral, \
	err_invalid_alignment, \
	err_watch_exists, \
	err_sid_format, \
	err_sid_address, \
	err_expression_too_complex, \
	err_disk_full, \
	err_no_linked_image, \
	err_debugger_not_installed, \
	err_drive_stack_overflow, \
	err_no_active_program, \
	err_breakpoint_in_rom, \
	err_drive_not_absolute, \
	err_nested_drive, \
	err_enddrive_without_drive, \
	err_unclosed_drive, \
	err_too_many_units, \
	err_unknown_unit, \
	err_no_such_breakpoint, \
	err_drive_debug_off, \
	err_drive_busy, \
	err_out_of_range
.linecont -
errorslo: .lobytes errors
errorshi: .hibytes errors
NUM_ERRORS=*-errorshi

.CODE
;*******************************************************************************
; GET
; Returns the address of the given error id's error message
; IN:
;  - .A: the ID of the error to get the message for
; OUT:
;  -.XY: the address of the error message
.export __err_get
.proc __err_get
.ifdef c64
	; the error text and its tables live under the KERNAL ROM; make them
	; readable even when called from banked code on the cart build
	ldy #$34
	sty $01
.endif
	tax
	cpx #NUM_ERRORS
	bcc :+
	ldx #$00		; no such error; report it as the unknown one
:
.ifdef ultimem
@err=r0
@compressed_buff=mem::spare+120
	; bank in the errors
	lda $9ffe
	pha
	lda #ERRORS_BANK
	sta $9ffe	; bring errors into BLK5

	; copy the error to a buffer
	lda errorslo,x
	sta @err
	lda errorshi,x
	sta @err+1
	ldy #$00
@l0:	lda (@err),y
	sta @compressed_buff,y
	beq :+
	iny
	bne @l0

:	pla
	sta $9ffe
	ldxy #@compressed_buff
.else
	ldy errorshi,x
	lda errorslo,x
	tax
.endif

.ifdef c64
	jsr str::uncompress
	lda __ram_mem01
	sta $01		; restore the caller's memory context
	rts
.else
	jmp str::uncompress
.endif
.endproc
