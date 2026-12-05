;*******************************************************************************
; DISCOVERY
; Parses symbol definitions when loading source or completing an edited line.
; Stores names and source lines in the label table.
; Values, anything inside a conditional block (.if/.else), macro bodies, and
; repeats are left til assembly as the editor lacks the context to accurately
; map these.
;*******************************************************************************

.include "asm.inc"
.include "beep.inc"
.include "debug.inc"
.include "jumplist.inc"
.include "config.inc"
.include "debuginfo.inc"
.include "edit.inc"
.include "errors.inc"
.include "errlog.inc"
.include "file.inc"
.include "labels.inc"
.include "limits.inc"
.include "macro.inc"
.include "macros.inc"
.include "memory.inc"
.include "ram.inc"
.include "source.inc"
.include "symbolpages.inc"
.include "target.inc"
.include "text.inc"
.include "working.inc"
.include "zeropage.inc"
.macpack longbranch

;*******************************************************************************
path = mem::spare
name = mem::spare+$100

; navigation scratch above the longest discovery path (64 bytes and a dot)
reference   = path+$80
ref_line    = reference+MAX_LABEL_LEN+1
ref_column  = ref_line+2
; temporary state for the current physical line
scopekind   = ref_column+1
context     = ref_column+2
line_error  = context+1
assignment  = line_error+1
seen_bytes  = assignment+1
hold_buffer = reference		; used only before navigation reads its word
hold_line   = reference+1
candidate   = seen_bytes+1	; symbol ID across the location lookup
seen_ids    = name+MAX_LINE_LEN+1 ; two bytes per definition on this line

; scope and local-label state used while reading names
length      = seen_ids+MAX_LINE_LEN+1
depth       = length+1
pathlen     = depth+1
anchorlen   = pathlen+1
anchor      = anchorlen+1
skip        = anchor+$10
continued   = skip+1
macro_count = continued+1
ends        = macro_count+1
kinds       = ends+$10
lex_end     = kinds+$10
TOP_SIZE = 6+$10		; six counters and the local-label anchor
LEX_SIZE = TOP_SIZE+$20		; nested scope lengths and kinds
.assert ends-depth = TOP_SIZE, lderror, "lexical checkpoint size"
.assert lex_end-depth = LEX_SIZE, lderror, "scope checkpoint size"
.assert lex_end+4 <= sympage::name_buffer, lderror, "lexical scratch overflow"

SET_ACTION   = $11		; .set uses the .eq action in the low nibble
HOLD_LINE    = $fc		; track scopes but skip labels on this line
PLAN_LINE    = $fd
PROBE_LINE   = $fe		; look for a definition before reading its context
CONTEXT_ONLY = $ff		; read scopes and anchors without adding symbols

;*******************************************************************************
; VARS
source_file = lex_end
number      = source_file+1
column      = number+2

; private bits in the source buffer flags; bit zero is the editor dirty flag
HAS_SCOPE = $02
HAS_LOCALS = $04
HAS_FILTER = $08
RESEED = $20
SCANNING = $40
RESCAN = $80

.segment "MACRO_VARS"
; track candidate lines modulo 128 for the most recently indexed buffer
scope_lines:    .res $10
anchor_lines:   .res $10
owner:          .byte $00
scan_offset:    .res 3
partial = __discover_partial
repair_cursor:  .word $0000	; next old symbol, $ffff when reading source
load_conflict:  .byte $00	; $80 to move definitions after loading the file
repair_file:    .byte $00	; file ID of the current scan
plan_size:      .byte $00
plan_column:    .byte $00
span_size = r3			; live from read_chunk to the chunk scan
span_bank = r4

.segment "MACROBSS"
saved_path:     .res MAX_LABEL_LEN+1
saved_lex:      .res LEX_SIZE
saved_partial:  .res MAX_LINE_LEN+1
saved_text:     .res MAX_LINE_LEN+1
saved_plan:     .res $100

.import __label_first_file_symbol, __label_clear_location
.import __discover_context, bank_next
.import __discover_partial
.import __src_base, __src_bank, __src_data, __src_seg_len, find_prev
.import __discover_valid, __discover_next_line, __discover_pending

;*******************************************************************************
.ifdef c64
BANKED_CODE "EDITMAIN", FINAL_BANK_MAIN
.else
.CODE
.endif
BANK_TABLE discovery_table, FINAL_BANK_SYMBOLS, "LABELS"
.macro ENTRY target
	BANK_ENTRY discovery_table, "LABELS", target
.endmacro
.export __discover_begin, __discover_line
.export __discover_invalidate
.export __discover_edited
.export __discover_go
__discover_go:         ENTRY go
__discover_begin:      ENTRY begin
__discover_line:       ENTRY scan_line
__discover_invalidate: ENTRY invalidate
__discover_edited:     ENTRY edited

BANKED_SEG "LABELS", FINAL_BANK_SYMBOLS

;*******************************************************************************
; BEGIN
; Starts scanning a file for label definitions.
; IN:
;   - src::activebuff: named destination buffer
.proc begin
	; register the source file and discard its previous discovered locations
	lda #$ff
	sta seen_bytes		; streaming load uses ordinary discovery
	CALL FINAL_BANK_MACROS, reset_filter
	lda #$00
	sta __discover_valid
	CALL FINAL_BANK_MACROS, reset_context

	; look up the file ID for the buffer being loaded
	ldxy zp::str0
	CALLMAIN dbgi::setfile
	bcc @file
	lda #$ff
	sta skip
	rts
@file:	sta source_file
	JUMPMAIN lbl::invalidate_file
.endproc

BANKED_SEG "DEBUGINFO_CODE", FINAL_BANK_DEBUG

;*******************************************************************************
; APPEND
; Records a qualified label name and its source line.
; IN:
;   - name, length: qualified token
;   - source_file: file ID
;   - number: physical source line
.proc append
	lda source_file
	bpl @record
	cmp #PLAN_LINE
	bne @done
	JUMP FINAL_BANK_MACROS, stage_name

	; record the name with its file and line number
@record:
	sta zp::label_fileid
	ldxy number
	stxy zp::label_lineno
	ldxy #name
	JUMP FINAL_BANK_MACROS, record_definition
@done:	rts
.endproc

BANKED_SEG "LABELS", FINAL_BANK_SYMBOLS

;*******************************************************************************
; INVALIDATE
; Discards discovered locations after a source load fails.
; IN:
;   - src::activebuff: buffer being changed
.proc invalidate
	lda #$00
	sta __discover_valid
	lda #$01
	bne edit_locations
.endproc

;*******************************************************************************
; EDITED
; Queues a location update for the edited line.
; IN:
;   - .A: character inserted or deleted
;   - src::activebuff, src::line: edited source location
.proc edited

	; check whether the edit changes the scope of later labels
	ldx src::activebuff
	pha
	lda __discover_context,x
	and #(RESCAN|HAS_SCOPE|HAS_LOCALS)
	beq :+
	pla
	pha
	CALL FINAL_BANK_MACROS, check_edit
:	pla
	ldx #$01
	stx __discover_pending
	; earlier edits invalidate the checkpoint, later edits keep its prefix
	ldx src::line+1
	cpx __discover_next_line+1
	bcc @reset
	bne @keep
	ldx src::line
	cpx __discover_next_line
	bcc @reset
	bne @keep
	ldx partial
	beq @keep
@reset:	ldx #$00
	stx __discover_valid

	; clear this line's locations on a character edit
@keep:
	cmp #$0d
	beq @done
	cmp #$0a
	beq @done
	lda #$00
	beq edit_locations
@done:	rts
.endproc

;*******************************************************************************
; EDIT LOCATIONS
; Resolves the active file and updates its discovered locations.
; IN:
;   - .A: zero to invalidate the current line, nonzero for the entire file
;   - src::activebuff, src::line: edited source location
; OUT:
;   - r0-rf: preserved
.proc edit_locations
@line = r0
@offset = r2
@preserve = r3
@whole_file = r4
@file = r5
	tay
	ldx #$05		; save the queue arguments and mode
@save:	lda r0,x
	pha
	dex
	bpl @save
	sty @whole_file

	; look up the file and select a single-line or whole-file update
	lda src::activebuff
	CALL FINAL_BANK_DEBUG, dbgi::edit_fileid
	bcs @restore
	ldx @whole_file
	bne @wholefile

	; queue the edited line without shifting any following definitions
	sta @file
	ldxy src::line
	stxy @line
	lda #$00
	sta @offset
	sta @preserve
	jsr lbl::queue_edit
	jmp @restore

@wholefile:
	CALLMAIN lbl::invalidate_file
@restore:
	ldx #$00
@pop:	pla
	sta r0,x
	inx
	cpx #$06
	bcc @pop
	rts
.endproc

BANKED_SEG "DEBUGINFO_CODE", FINAL_BANK_DEBUG

;*******************************************************************************
; WHITESPACE
; Advances the current physical line past spaces and tabs.
; IN:
;   - column: current input offset
; OUT:
;   - .A: next non-whitespace character
.proc whitespace
	ldx column
@loop:	lda mem::linebuffer,x
	cmp #' '
	beq @next
	cmp #$09
	bne @done
@next:	inx
	bne @loop
@done:	stx column
	rts
.endproc

;*******************************************************************************
; IDENTIFIER CHAR
; Recognizes one source identifier character.
; IN:
;   - .A: source character
; OUT:
;   - .A: original character
;   - .C: clear for a letter, digit, underscore, period or at sign
.export __discover_identifier_char = identifier_char
.proc identifier_char
	cmp #'.'
	beq @yes
	cmp #'@'
	beq @yes
	cmp #$5f
	beq @yes
	cmp #'0'
	bcc @no
	cmp #'9'+1
	bcc @ret
	cmp #$41
	bcc @no
	cmp #$5b
	bcc @ret
	cmp #$61
	bcc @no
	cmp #$7b
@ret:	rts
@yes:	clc
	rts
@no:	sec
	rts
.endproc

;*******************************************************************************
; TOKEN
; Reads a name or directive from the current statement.
; IN:
;   - column: input offset
; OUT:
;   - name: zero-terminated token
;   - length: token byte count
;   - column: offset after the token
.proc token
	jsr whitespace
	ldy #$00

@loop:	jsr identifier_char
	bcs @done
	sta name,y
	iny
	inx
	lda mem::linebuffer,x
	bne @loop

@done:	lda #$00
	sta name,y
	sty length
	stx column
	rts
.endproc

BANKED_SEG "MACROCODE", FINAL_BANK_MACROS

;*******************************************************************************
; RESET FILTER
; Starts tracking lines that can affect later names in the active buffer
; IN:
;   - src::activebuff: source buffer to index from its first line
.proc reset_filter
	ldx #MAX_SOURCES
@owner:	lda __discover_context,x
	and #($ff-HAS_FILTER-SCANNING)
	sta __discover_context,x
	dex
	bpl @owner

	; give the active buffer the scope and anchor line filters
	ldx src::activebuff
	lda __discover_context,x
	and #FLAG_DIRTY
	ora #HAS_FILTER
	sta __discover_context,x

	; clear both filters before scanning the buffer
	lda #$00
	sta load_conflict
	ldx #$1f
@clear:	sta scope_lines,x
	dex
	bpl @clear
	rts
.endproc

;*******************************************************************************
; LINE BIT
; Selects the filter bit for a physical line
; IN:
;   - .A: low byte of the line number
; OUT:
;   - .X: byte index
;   - .A: bit mask
.proc line_bit
	tax
	and #$07
	tay
	txa
	and #$7f
	lsr
	lsr
	lsr
	tax
	lda masks,y
	rts
masks:	.byte $01,$02,$04,$08,$10,$20,$40,$80
.endproc

;*******************************************************************************
; CHECK EDIT
; Queues a scan if the edited line could change later label names
; IN:
;   - .A: edited character
;   - .X: active buffer
.proc check_edit
	tay
	lda __discover_context,x
	bmi @queue		; restart an interrupted rescan
	cpy #$0d
	beq @newline
	cpy #$0a
	beq @newline

	; check whether this line sets a scope or a local-label prefix
	lda __discover_context,x
	and #HAS_FILTER
	beq @queue
	lda src::line
	jsr line_bit
	tay
	and scope_lines,x
	bne @queue
	tya
	and anchor_lines,x
	beq @done
	ldx src::activebuff
	lda __discover_context,x
	and #HAS_LOCALS
	bne @queue
@done:	rts
@newline:
	CALLMAIN src::end	; appending leaves all indexed line numbers intact
	beq @done
@queue:	; fall through to queue_rescan
.endproc

;*******************************************************************************
; QUEUE RESCAN
; Marks the active buffer to be scanned again
.proc queue_rescan
	ldx src::activebuff
	lda __discover_context,x
	and #($ff-SCANNING-RESEED)
	ora #RESCAN
	sta __discover_context,x
	clc
	rts
.endproc

;*******************************************************************************
; RENAMED
; Updates local labels that use the buffer name as their prefix
; IN:
;   - src::activebuff: renamed buffer
; OUT:
;   - .C: clear
.export __discover_renamed
.proc __discover_renamed
	ldx src::activebuff
	lda __discover_context,x
	and #(HAS_LOCALS|RESCAN)
	bne queue_rescan
	clc
	rts
.endproc

;*******************************************************************************
; NOTE SCOPE
; Marks a line where a scope, block or continuation affects later lines
; IN:
;   - source_file: file ID or editor scan mode
;   - number: physical source line
.proc note_scope
	ldx src::activebuff
	lda __discover_context,x
	ora #HAS_SCOPE
	sta __discover_context,x
	lda source_file
	cmp #CONTEXT_ONLY
	beq @done
	cmp #PLAN_LINE
	bcc @index

	; queue a new scan if this scope line is missing from the filter
	lda __discover_context,x
	and #HAS_FILTER
	beq queue_rescan
	lda ref_line
	jsr line_bit
	and scope_lines,x
	beq queue_rescan
	rts
@index:	lda number
	jsr line_bit
	ora scope_lines,x
	sta scope_lines,x
@done:	rts
.endproc

;*******************************************************************************
; SET ANCHOR
; Records the first name component of an ordinary top-level definition.
; IN:
;   - name: definition name
;   - length: token length
.proc set_anchor
	lda depth
	bne @done
	lda name
	cmp #'@'
	beq @done
	lda source_file
	cmp #CONTEXT_ONLY
	beq @copy
	cmp #PLAN_LINE
	bcc @note
	ldx src::activebuff
	lda __discover_context,x
	and #HAS_LOCALS
	beq @copy
	lda __discover_context,x
	and #HAS_FILTER
	beq @queue
	lda ref_line
	jsr line_bit
	and anchor_lines,x
	bne @copy
@queue:	jsr queue_rescan
	bne @copy
@note:	lda number
	jsr line_bit
	ora anchor_lines,x
	sta anchor_lines,x

	; copy the part before the first dot as the local-label prefix
@copy:	ldx #$00

@anchor:
	cpx length
	beq @anchored
	cpx #$10
	beq @anchored
	lda name,x
	cmp #'.'
	beq @anchored
	sta anchor,x
	inx
	bne @anchor
@anchored:
	stx anchorlen
@done:	rts
.endproc

BANKED_SEG "DEBUGINFO_CODE", FINAL_BANK_DEBUG

;*******************************************************************************
; QUALIFY
; Adds the scope or local-label prefix to a name.
; IN:
;   - name, length: unqualified token
; OUT:
;   - name, length: qualified token
;   - .C: set if the qualified name exceeds MAX_LABEL_LEN
.proc qualify
	lda length
	cmp #MAX_LABEL_LEN+1
	bcs @done

	; return without adding a prefix if the name contains a dot
	ldx #$00
@dots:	lda name,x
	cmp #'.'
	beq @absolute
	inx
	cpx length
	bcc @dots

	; select the scope prefix, or the anchor for a top-level @ label
	lda pathlen
	sta context
	lda name
	cmp #'@'
	bne @prefix
	lda depth
	bne @prefix
	lda anchorlen
	sta context

@prefix:
	lda length
	clc
	adc context
	cmp #MAX_LABEL_LEN+1
	bcs @done
	tay
	ldx length
	sta length

	; move the token and its terminator right to make room for the prefix
@shift:	lda name,x
	sta name,y
	dey
	dex
	bpl @shift

	; prepend the active scope path or the top-level local-label anchor
	ldx context
@copy:	dex
	bmi @absolute
	lda path,x
	ldy depth
	bne @store
	lda anchor,x
@store:	sta name,x
	jmp @copy

@absolute:
	clc
@done:	rts
.endproc

BANKED_SEG "LABELS", FINAL_BANK_SYMBOLS

;*******************************************************************************
; SCAN LINE
; Checks a source line for label definitions as the file loads.
; IN:
;   - mem::linebuffer:     source contents to parse
;   - file::source_column: physical length, $51 if the line was truncated
.proc scan_line
	ldx file::source_column
	lda #$00
	sta file::source_column
	JUMP FINAL_BANK_DEBUG, parse_line
.endproc

BANKED_SEG "DEBUGINFO_CODE", FINAL_BANK_DEBUG

;*******************************************************************************
; PARSE LINE
; Checks one physical line for definitions and scope changes
; IN:
;   - mem::linebuffer: physical source line or prefix
;   - .X:              physical length, at most MAX_LINE_LEN for discovery
;   - source_file:     file ID, CONTEXT_ONLY, or PROBE_LINE
; OUT:
;   - source_file: CONTEXT_ONLY if a probe found a possible definition
.proc parse_line
	cpx #MAX_LINE_LEN+1
	jcs @advance
	lda #$00
	sta mem::linebuffer,x
	lda skip
	cmp #$ff
	jeq @advance

	; save the assembler's text pointer and start at column zero
	lda zp::line
	pha
	lda zp::line+1
	pha
	ldy continued
	lda #$00
	sta continued
	sta column

	; record whether this line continues onto the next one
	cpx #$00
	beq @parse
	lda mem::linebuffer-1,x
	cmp #LINE_CONT
	bne @parse
	inc continued
	tya
	pha
	CALL FINAL_BANK_MACROS, note_scope
	pla
	tay

	; skip parsing if the previous line continued onto this one
@parse:	tya
	jne @done

	; read the first token of the next statement
@statement:
	jsr token
	lda length
	jeq @separator
	lda name
	cmp #'.'
	jeq @directive
	lda skip
	jne @separator

	lda source_file
	cmp #CONTEXT_ONLY
	bne @definition
	ldx depth
	beq @definition
@following:
	ldy column
	jsr whitespace		; a label can precede a scope directive
	cmp #'.'
	bne @separator
	sty column		; is_macro expects the original token end

	; skip opcodes and reject tokens that cannot begin a label
@definition:
	ldxy #name
	stxy zp::line
	CALLMAIN asm::isopcode
	bcc @separator
	lda name
	cmp #'@'
	beq @label
	cmp #$5f
	beq @label
	and #$df
	cmp #$41
	bcc @separator
	cmp #$5b
	bcs @separator

	; mark buffers that use local labels
@label:	lda name
	cmp #'@'
	bne :+
	ldy src::activebuff
	lda __discover_context,y
	ora #HAS_LOCALS
	sta __discover_context,y
:	ldx source_file
	cpx #PROBE_LINE
	beq @possible
	CALL FINAL_BANK_SYMBOLS, is_macro
	bcc @separator
	jsr whitespace
	cmp #'('
	beq @separator

	; set the local-label prefix and record the full name
	lda #$00
	sta assignment
	CALL FINAL_BANK_MACROS, set_anchor
	lda source_file
	cmp #CONTEXT_ONLY
	beq @following_token
	CALL FINAL_BANK_DEBUG, qualify
	bcs @separator
	jsr append
@following_token:
	ldx column
	lda mem::linebuffer,x
	cmp #'.'
	jeq @statement

	; find the next colon outside a quoted string or character
@separator:
	ldx column
@char:	lda mem::linebuffer,x
	beq @done
	inx
	cmp #';'
	beq @done
	cmp #':'
	beq @resume
	cmp #'"'
	beq @quote
	cmp #$27
	bne @char
	ldy mem::linebuffer,x	; the literal byte itself may be an apostrophe
	beq @done
	inx

@quote:	sta context
@quoted:
	lda mem::linebuffer,x
	beq @done
	inx
	cmp context
	bne @quoted
	beq @char

@resume:
	stx column
	jmp @statement

@possible:
	inc source_file		; signal that this line needs its enclosing context

	; restore the caller's parsing pointer
@done:	pla
	sta zp::line+1
	pla
	sta zp::line
@advance:
	incw number
	clc
	rts

;-------------------------------------------------------------------------------
@directive:
	; compare the token with each directive name in the table
	ldx #$00
@word:	ldy #$01		; every directive starts with a dot
@match:	lda directives,x
	cmp #$20		; action byte terminates the name
	bcc @matched
	lda name,y
	and #$df
	cmp directives,x
	bne @nextword
	inx
	iny
	bne @match
@nextword:
	lda directives,x
	inx
	cmp #$20
	bcs @nextword
	lda directives,x
	bne @word
	jmp @separator
@matched:
	lda name,y
	bne @nextword
	lda directives,x

	; .set shares the .eq action and allows repeated assignments
	sta assignment
	and #$0f
	cmp #$02
	bcc :+
	CALL FINAL_BANK_MACROS, note_scope

	; check whether this directive can define a name
:	lda assignment
	and #$0f
	ldx source_file
	cpx #PROBE_LINE
	bne @action
	cmp #$03		; .proc
	beq @possible
	cmp #$01		; .eq or .set
	beq @possible
	jmp @separator		; later statements may still define a symbol
@action:
	; record macro names and update the skipped-block depth
	cmp #$08
	bne :+
	ldx skip
	bne @skipblock
	jsr token
	CALL FINAL_BANK_SYMBOLS, remember_macro
	jmp @skipblock
:
	cmp #$06
	bcc @active
	cmp #$07
	beq @endblock
@skipblock:
	inc skip
	jmp @done
@endblock:
	lda skip
	jeq @done
	dec skip
@end_action:
	jmp @done

;-------------------------------------------------------------------------------
@active:
	ldx skip
	bne @end_action
	sta scopekind
	cmp #$04
	bcs @close
	jsr token
	lda length
	beq @end_action
	CALL FINAL_BANK_DEBUG, qualify
	bcc @qualified
	ldx scopekind
	dex
	beq @end_action
	bne @disable

	; record constants and procedures before opening any new scope
@qualified:
	lda scopekind
	cmp #$02
	beq @path		; .scope only extends the path
	bcc :+
	CALL FINAL_BANK_MACROS, set_anchor		; a top-level procedure defines a label
:	jsr append
	lda scopekind
	cmp #$01
	jeq @separator

	; save the enclosing scope and extend the path with the new scope name
@path:	ldx depth
	cpx #$10
	bcs @disable
	lda pathlen
	sta ends,x
	lda scopekind
	sta kinds,x
	inc depth
	ldx length
	lda #'.'
	sta name,x
	inx
	stx pathlen
@pathcopy:
	dex
	lda name,x
	sta path,x
	cpx #$00
	bne @pathcopy
	jmp @separator

	; restore the enclosing path only when the closing directive matches
@close:	ldx depth
	jeq @done
	dex
	sec
	sbc #$02
	cmp kinds,x
	jne @done
	dec depth
	lda ends,x
	sta pathlen
	jmp @separator
@disable:
	lda #$ff
	sta skip
	jmp @done
.endproc

;-------------------------------------------------------------------------------
directives:
	.byte "eq",$01,"set",SET_ACTION,"scope",$02,"proc",$03
	.byte "endscope",$04,"endproc",$05
	.byte "mac",$08,"rep",$06,"if",$06
	.byte "ifdef",$06,"ifndef",$06
	.byte "endmac",$07,"endrep",$07,"endif",$07,0

BANKED_SEG "LABELS", FINAL_BANK_SYMBOLS

;*******************************************************************************
; REMEMBER MACRO
; Records an active macro declaration's name while skipping its body.
; IN:
;   - name: macro name
;   - length: macro name length
.proc remember_macro
@slot = r0
	lda length
	beq @done
	cmp #$11
	bcs @done
	lda macro_count
	cmp #MAX_MACROS
	bcs @done

	; store the name length followed by the macro name
	jsr macro_slot
	ldy #$00
	lda length
	PAGE_STORE @slot, SYM_RECORDS

@copy:	lda name,y
	iny
	PAGE_STORE @slot, SYM_RECORDS
	cpy length
	bcc @copy
	inc macro_count
@done:	rts
.endproc

;*******************************************************************************
; MACRO SLOT
; Finds the slot for a macro name read from source.
; IN:
;   - .A: zero-based macro index
; OUT:
;   - r0: record offset
.proc macro_slot
@slot = r0
@index = r2

	; multiply the macro index by the 17-byte slot size
	sta @index
	lda #$00
	sta @slot+1
	lda @index
	.repeat 4
	asl
	rol @slot+1
	.endrepeat
	clc
	adc @index
	sta @slot
	bcc :+
	inc @slot+1
:	ldxy @slot
	add16 #SYM_DISCOVERY_MACROS
	stxy @slot
	rts
.endproc

;*******************************************************************************
; IS MACRO
; Recognizes declared macros and parameterized calls using the assembler parser.
; IN:
;   - name: statement token
;   - length: token length
;   - column: offset following the token in mem::linebuffer
; OUT:
;   - .C: clear for a macro call, set for a possible label
.proc is_macro
@slot = r0
@index = r2
	ldx column
	lda mem::linebuffer,x
	cmp #':'
	jeq @label
	lda length
	cmp #$11
	bcs @syntax
	ldxy #name
	CALL FINAL_BANK_MACROS, mac::get
	bcc @done

	; compare the token with macro names recorded during this source load
	lda #$00
	jsr macro_slot

@next:	lda @index
	cmp macro_count
	beq @syntax
	ldy #$00
	PAGE_LOAD @slot, SYM_RECORDS
	cmp length
	bne @advance

@match:	iny			; slot byte zero holds the name length
	PAGE_LOAD @slot, SYM_RECORDS
	cmp name-1,y
	bne @advance
	cpy length
	bcc @match
	clc
@done:	rts

@advance:
	ldxy @slot
	add16 #$11
	stxy @slot
	inc @index
	jmp @next

@syntax:
	; copy the remaining statement for the macro syntax parser
	lda column
	sec
	sbc length
	tax
	ldy #$00
@copy:	lda mem::linebuffer,x
	sta sympage::name_buffer,y
	beq @check
	inx
	iny
	bne @copy
@check:	ldxy #sympage::name_buffer
	CALL FINAL_BANK_MACROS, mac::isvalid
	bcs @done
	cpx #$01		; a bare unknown name may still be a label
	beq @call

@label: sec
	rts
@call:	clc
	rts
.endproc

;*******************************************************************************
; GO
; Resolves the cursor word in its source context and jumps to its definition.
; IN:
;   - source cursor: reference to navigate from
.proc go
	CALL FINAL_BANK_MACROS, __discover_refresh
	CALLMAIN src::pushp
	jcs @err

	; move left to the start of the name under the cursor
	CALLMAIN src::atcursor
	CALL FINAL_BANK_DEBUG, identifier_char
	bcs @start
@left:	CALLMAIN src::prev
	bcs @start
	CALL FINAL_BANK_DEBUG, identifier_char
	bcc @left

	; save the source position and read the name from left to right
@start:	ldxy src::line
	stxy ref_line
	lda zp::srcx
	sta ref_column
	ldx #$00
@word:	stx length
	CALLMAIN src::end
	beq @lookup
	CALLMAIN src::next
	CALL FINAL_BANK_DEBUG, identifier_char
	bcs @lookup
	ldx length
	cpx #MAX_LABEL_LEN
	bcs @fail
	sta reference,x
	inx
	bne @word

@lookup:
	ldx length
	beq @fail
	lda #$00
	sta reference,x

	; look up dotted names directly and other names in the current scope
@dots:	dex
	bmi @relative
	lda reference,x
	cmp #'.'
	bne @dots
	ldxy #reference
	jsr lbl::find_exact
	jmp @found
@relative:
	CALL FINAL_BANK_DEBUG, resolve_reference

	; restore the cursor before adding the jump to its history
@found:	bcs @fail
	stxy ref_line
	CALLMAIN src::popgoto
	CALLMAIN jumps::begin
	ldxy ref_line
	CALLMAIN dbg::gotolabel
	bcs @reload
	JUMPMAIN jumps::commit

@fail:	CALLMAIN src::popgoto
@reload:	CALLMAIN edit::refreshline	; restore the complete line
@err:	JUMPMAIN beep::short
.endproc

;*******************************************************************************
; READ PREFIX
; Reads the requested prefix of the current physical line
; IN:
;   - .A: maximum characters to read
; OUT:
;   - mem::linebuffer: source text
;   - .X: length read
;   - .C: clear
.proc read_prefix
	cmp #MAX_LINE_LEN+1
	bcc :+
	lda #MAX_LINE_LEN+1
:	ldxy #mem::linebuffer
	CALLMAIN src::readspan
	tya
	tax
	clc
	rts
.endproc

;*******************************************************************************
; FINISH LINE
; Records definitions on a completed editor line in their current source scope
; IN:
;   - src::activebuff: edited source buffer
;   - src::line:       completed physical line
; OUT:
;   - source cursor: preserved
;   - .A: duplicate definition error, or zero
.export __discover_finish_line
.proc __discover_finish_line
	lda #MAX_LINE_LEN+1
	; fall through to __discover_finish_prefix
.endproc

;*******************************************************************************
; FINISH PREFIX
; Checks definitions up to the proposed split on the current line
; IN:
;   - .A: maximum characters to check
;   - src::line: physical source line
; OUT:
;   - .A: duplicate definition error, or zero
;   - source cursor: preserved
.export __discover_finish_prefix
.proc __discover_finish_prefix
	sta ref_column
	lda #$00
	sta line_error
	CALLMAIN src::pushp
	jcs @done

	; read the line up to the requested column and check for a saved match
	CALLMAIN src::home
	lda ref_column
	jsr read_prefix
	stx ref_column
	ldxy src::line
	stxy ref_line
	CALL FINAL_BANK_MACROS, matching_plan
	bcs @probe
	cmp #$00
	beq @restore
	bne @check
	; return immediately for instructions and comments even on a cold scan
@probe:	lda #$00
	sta skip
	sta continued
	lda #PROBE_LINE
	sta source_file
	ldx ref_column
	CALL FINAL_BANK_DEBUG, parse_line
	lda source_file
	cmp #PROBE_LINE
	beq @restore
	lda #$00
@check:	pha			; saved names still match the line
	CALL FINAL_BANK_MACROS, refresh_for_check
	pla
	bcs @prepare		; a rescan invalidates any saved plan
	cmp #$00
	bne @owner

	; scan the preceding lines before collecting names from this one
@prepare:
	CALL FINAL_BANK_MACROS, catch_up
	bcs @restore
	lda ref_column
	jsr read_prefix
	CALL FINAL_BANK_MACROS, prepare_plan

	; record the saved names with this buffer's file ID and line number
@owner:	lda src::activebuff
	CALL FINAL_BANK_DEBUG, dbgi::discovery_fileid
	bcs @restore
	sta source_file
	sta zp::label_fileid
	ldxy ref_line
	stxy number
	stxy zp::label_lineno
	lda #$00
	sta seen_bytes
	CALL FINAL_BANK_MACROS, publish_plan
@restore:
	CALLMAIN src::popgoto
@done:	lda line_error
	rts
.endproc



BANKED_SEG "MACROCODE", FINAL_BANK_MACROS

;*******************************************************************************
; READ CONTEXT
; Reads preceding lines to find the scope and local-label prefix
; IN:
;   - ref_line:  physical line to read
;   - ref_column: number of characters needed on that line
; OUT:
;   - mem::linebuffer: requested source line
;   - .X:              physical length capped at MAX_LINE_LEN+1
;   - .C:              set if the line was not found
.proc read_context
	jsr catch_up
	bcs @done
	; extracting a reference may have consumed its terminating newline
	ldxy src::line
	cmpw ref_line
	beq :+
	CALLMAIN src::prev
:	CALLMAIN src::home
	lda ref_column
	JUMP FINAL_BANK_SYMBOLS, read_prefix
@done:	rts
.endproc

BANKED_SEG "DEBUGINFO_CODE", FINAL_BANK_DEBUG

;*******************************************************************************
; LOCAL PREFIX
; Finds the qualifier of an @ reference at the given source column.
; IN:
;   - .X: byte offset of the @ on the current line
; OUT:
;   - mem::asmbuffer: qualifier followed by @
;   - .Y: number of bytes before the @
;   - .C: set if the source context could not be read
.export __discover_local_prefix
.proc __discover_local_prefix
	stx ref_column
	ldxy src::line
	stxy ref_line
	CALLMAIN src::pushp
	bcs @done
	CALL FINAL_BANK_MACROS, read_context
	bcs @restore
	jsr parse_line
	lda skip
	cmp #$ff
	beq @restore

	lda #'@'
	sta name
	lda #$00
	sta name+1
	lda #$01
	sta length
	jsr qualify
	bcs @restore

	ldy length
@copy:	dey
	lda name,y
	sta mem::asmbuffer,y
	tya
	bne @copy
	lda length
	sec
	sbc #$01
	clc				; ok

@restore:
	php
	pha
	CALLMAIN src::popgoto
	CALLMAIN edit::refreshline
	pla
	tay
	plp
@done:	rts
.endproc

;*******************************************************************************
; RESOLVE REFERENCE
; Looks up the name at the cursor, starting in its enclosing scope
; IN:
;   - reference:  undotted token
;   - ref_line:   line of the reference
;   - ref_column: starting column of the reference
; OUT:
;   - .XY: symbol ID on success
;   - .C:  set on failure
.proc resolve_reference
	CALL FINAL_BANK_MACROS, read_context
	bcs @ret

	jsr parse_line	; include the reference prefix
	lda skip
	cmp #$ff
	beq @missing		; malformed or oversized enclosing scope

	; try the name with the current scope or local-label prefix
@try:	ldx #$00
@copy:	lda reference,x
	sta name,x
	beq @qualify
	inx
	bne @copy
@qualify:
	stx length
	jsr qualify
	bcs @parent
	ldxy #name
	CALL FINAL_BANK_SYMBOLS, lbl::find_exact
	bcs @parent
	stxy candidate
	CALLMAIN lbl::get_line
	cpx #$00
	bne @found
	cpy #$00
	beq @parent
@found:	ldxy candidate
	clc
	rts

	; try the enclosing scope for an ordinary name
@parent:
	lda reference
	cmp #'@'		; local references use exactly one anchor
	beq @missing
	ldx depth
	beq @missing
	dex
	stx depth
	lda ends,x
	sta pathlen
	jmp @try
@missing:
	sec
@ret:	rts
.endproc

BANKED_SEG "MACROCODE", FINAL_BANK_MACROS

;*******************************************************************************
; RECORD DEFINITION
; Keeps the first definition in a file and checks completed editor lines
; IN:
;   - .XY: qualified name in shared RAM
;   - zp::label_fileid: source file ID
;   - zp::label_lineno: physical definition line
;   - assignment: SET_ACTION for .set
; OUT:
;   - line_error: ERR_LABEL_ALREADY_DEFINED on a conflicting definition
.proc record_definition
	CALL FINAL_BANK_SYMBOLS, lbl::find_exact
	bcs @record
	stxy candidate
	CALLMAIN lbl::get_line	; includes pending edits to the original file
	cpx #$00
	bne @located
	cpy #$00
	beq @record		; the previous definition has been removed

@located:
	bit seen_bytes
	bpl @typed
	cmp zp::label_fileid	; a reload has invalidated this file's old lines
	beq @done
	lda seen_bytes
	cmp #$ff		; defer cross-file transfers until EOF
	bne @replay
	lda #$01
	sta load_conflict
	rts
@replay:
	bit load_conflict
	bmi @record
	rts			; keep the first occurrence in the loaded file

	; check whether this name already belongs to the line being edited
@typed:	cmp zp::label_fileid
	bne @duplicate
	cmpw zp::label_lineno
	bne @duplicate
	ldxy candidate
	jmp @remember

@record:
	ldxy #name
	CALLMAIN lbl::discover
	bcs @done
	bit seen_bytes
	bmi @done
	stxy candidate

	; a recheck can revisit its own location once per physical line
@remember:
	ldx seen_bytes
@seen:	dex
	bmi @new
	dex
	lda seen_ids,x
	cmp candidate
	bne @seen
	tya
	cmp seen_ids+1,x
	bne @seen

@duplicate:
	lda assignment		; .set can assign the same name again
	cmp #SET_ACTION
	beq @done
	lda #ERR_LABEL_ALREADY_DEFINED
	sta line_error
	rts

@new:	ldx seen_bytes
	lda candidate
	sta seen_ids,x
	tya
	sta seen_ids+1,x
	inx
	inx
	stx seen_bytes
@done:	rts
.endproc

;*******************************************************************************
; Saved scan state and label names use macro expansion RAM
CHUNK_SIZE = $40
chunk_text = mem::spare+$380

worker_ptr = r8
.macro worker_load backing, dest, count
	ldxy #backing
	stxy worker_ptr
	LOADBLK worker_ptr, dest, count
.endmacro

.macro worker_store src, backing, count
	ldxy #backing
	stxy worker_ptr
	STOREBLK src, worker_ptr, count
.endmacro

;*******************************************************************************
; RESET CONTEXT
; Starts scanning at the first line of the active buffer.
; IN:
;   - src::activebuff: source buffer
.proc reset_context
	lda #$00
	sta number+1
	sta file::source_column
	sta depth
	sta pathlen
	sta skip
	sta continued
	sta anchorlen
	sta macro_count
	lda #$01
	sta number

	; copy up to 16 filename characters before the first dot into anchor
	CALLMAIN src::current_filename
	stxy zp::str0
	bcs @unnamed
	ldy #$00
@stem:	lda (zp::str0),y
	beq @done
	cmp #'.'
	beq @done
	sta anchor,y
	iny
	cpy #$10
	bcc @stem
@done:	sty anchorlen
@unnamed:
	rts
.endproc

;*******************************************************************************
; SAVE CONTEXT
; Saves the scope, local anchor, block stack and macro count before a line
; IN:
;   - path: active scope path
;   - depth: first byte of the scan state
.proc save_context
	worker_store depth, saved_lex, TOP_SIZE
	lda depth
	beq @done
	worker_store ends, saved_lex+TOP_SIZE, $20
	worker_store path, saved_path, MAX_LABEL_LEN+1
@done:
	rts
.endproc

;*******************************************************************************
; RESTORE CONTEXT
; Restores the saved scope, local-label prefix, block stack and macro count
; OUT:
;   - path: active scope path
;   - depth: first byte of the restored scan state
.proc restore_context
	worker_load saved_lex, depth, TOP_SIZE
	lda depth
	beq @done
	worker_load saved_lex+TOP_SIZE, ends, $20
	worker_load saved_path, path, MAX_LABEL_LEN+1
@done:
	rts
.endproc

;*******************************************************************************
; SEEK CONTEXT
; Restarts at line one if the saved position cannot be used
; IN:
;   - ref_line: requested physical line
;   - src::activebuff: source buffer
.proc seek_context
	lda __discover_valid
	beq @reset
	lda src::activebuff
	cmp owner
	bne @reset
	ldxy ref_line
	cmpw __discover_next_line
	bcs @done
@reset:	lda __discover_valid
	beq :+
	ldx owner
	lda __discover_context,x
	bpl :+
	and #($ff-SCANNING)
	sta __discover_context,x

	; restart at the first byte of the active buffer
:	lda src::activebuff
	sta owner
	lda #$00
	sta partial
	sta scan_offset
	sta scan_offset+1
	sta scan_offset+2
	sta __discover_next_line+1
	lda #$01
	sta __discover_valid
	sta __discover_next_line
	lda #$ff
	sta plan_column
	jsr reset_context
	jsr save_context
@done:	rts
.endproc

;*******************************************************************************
; READ CHUNK
; Reads up to 64 bytes from one source segment, keeping the cursor in place
; IN:
;   - scan_offset: logical byte offset in the active buffer
; OUT:
;   - chunk_text: up to CHUNK_SIZE bytes from one source segment
;   - span_size: byte count
;   - .C: set at the end of the buffer
.proc read_chunk
@pos = r0
	; locate the logical offset relative to the current source segment
	lda __src_bank
	sta span_bank
	sec
	lda scan_offset
	sbc __src_base
	sta @pos
	lda scan_offset+1
	sbc __src_base+1
	sta @pos+1
	lda scan_offset+2
	sbc __src_base+2
	sta @pos+2
	jcc @previous

	; check whether the next bytes are before the editing gap
	ldx zp::srccur
	lda zp::srccur+1
	sec
	sbc #>__src_data
	tay
	lda @pos+2
	bne @suffix
	cmpw @pos
	bcc @suffix
	jne @available
@suffix:
	; translate offsets after the gap to physical offsets in this segment
	ldxy zp::srccur2
	sub16 zp::srccur
	add16 @pos
	stxy @pos
	bcc :+
	inc @pos+2
:	ldx zp::srcend
	lda zp::srcend+1
	sec
	sbc #>__src_data
	tay
@segment:
	lda @pos+2
	bne @next
	cmpw @pos
	bcc @next
	bne @available

	; subtract this segment's length and follow its link
@next:	stx span_size
	sec
	lda @pos
	sbc span_size
	sta @pos
	sty span_size
	lda @pos+1
	sbc span_size
	sta @pos+1
	lda @pos+2
	sbc #$00
	sta @pos+2
	ldx span_bank
	lda bank_next-FINAL_BANK_SOURCE0,x
	cmp #$fe		; end of the source chain
	jcs @end
	sta span_bank
	CALLMAIN __src_seg_len
	jmp @segment

@previous:
	; preceding segments are packed and their lengths exclude the gap
	ldx span_bank
	CALLMAIN find_prev
	jcs @end
	sta span_bank
	CALLMAIN __src_seg_len
	txa
	clc
	adc @pos
	sta @pos
	tya
	adc @pos+1
	sta @pos+1
	lda @pos+2
	adc #$00
	sta @pos+2
	bmi @previous

	; limit the read to the bytes left in this segment or one chunk
@available:
	sub16 @pos
	cpy #$00
	bne @full
	cpx #$00
	beq @end
	cpx #CHUNK_SIZE
	bcc @copy
@full:	ldx #CHUNK_SIZE
@copy:	stx span_size
.ifdef vic20

	; map the source bank and copy through the first newline
	lda $9ffc
	pha
	lda span_bank
	sta $9ffc
	lda @pos+1
	ora #$60
	sta @pos+1
	ldy #$00
@byte:	lda (@pos),y
	sta chunk_text,y
	cmp #$0d
	beq @copied
	iny
	cpy span_size
	bcc @byte
@copied:	pla
	sta $9ffc
.else

	; read the chunk from the source buffer in the REU
	lda span_bank
	sta reu::reuaddr+2
	ldxy @pos
	stxy reu::reuaddr
	ldxy #chunk_text
	stxy reu::c64addr
	ldx span_size
	ldy #$00
	stxy reu::txlen
	jsr reu::load
	lda #FINAL_BANK_MACROS
	sta reu::reuaddr+2
.endif
	clc
	rts
@end:	sec
	rts
.endproc

;*******************************************************************************
; STEP CONTEXT
; Scans up to one source chunk or one physical newline
; IN:
;   - .A: file ID for publication or CONTEXT_ONLY
;   - scan_offset: next unread byte
; OUT:
;   - .C: set at the end of the source
.proc step_context
	sta source_file
	jsr read_chunk
	bcc @bytes
	ldx partial
	beq @eof
	worker_load saved_partial, mem::linebuffer, MAX_LINE_LEN+1
	jmp @parse		; final unterminated line
@eof:	sec
	rts

	; pick up any text saved at the end of the previous chunk
@bytes:
	ldx partial
	beq @scan
	worker_load saved_partial, mem::linebuffer, MAX_LINE_LEN+1
	ldx partial
@scan:	ldy #$00
@byte:	lda chunk_text,y
	iny
	cmp #$0d
	beq @line
	cpx #MAX_LINE_LEN+1
	bcs :+
	sta mem::linebuffer,x
	inx
:	cpy span_size
	bcc @byte

	; save the unfinished line for the next scan
	jsr @advance
	stx partial
	worker_store mem::linebuffer, saved_partial, MAX_LINE_LEN+1
	clc
	rts
@line:	jsr @advance
	stx partial

	; parse the complete line with its saved scope
@parse:	jsr restore_context
	ldxy __discover_next_line
	stxy number
	lda #$80		; a background scan keeps other files' definitions
	sta seen_bytes
	ldx partial
	CALL FINAL_BANK_DEBUG, parse_line
	jsr save_context
	lda #$00
	sta partial
	lda #$ff
	sta plan_column
	incw __discover_next_line
	clc
	rts

@advance:
	tya
	clc
	adc scan_offset
	sta scan_offset
	bcc :+
	inc scan_offset+1
	bne :+
	inc scan_offset+2
:	rts
.endproc

;*******************************************************************************
; CATCH UP
; Scans up to the line needed for a syntax check or a jump to a definition
; IN:
;   - ref_line: required source line
; OUT:
;   - .C: set if the line could not be reached
.proc catch_up
	ldx src::activebuff
	lda __discover_context,x
	bpl :+
	and #($ff-SCANNING)
	sta __discover_context,x
:	jsr seek_context
	ldxy __discover_next_line
	cmpw ref_line
	beq @ready

	; allow one scan step to finish without flashing the status row
	jsr @step
	bcs @return
	ldxy __discover_next_line
	cmpw ref_line
	beq @ready

	CALL FINAL_BANK_DEBUG, working::show
@next:	jsr @step
	bcs @missing
	ldxy __discover_next_line
	cmpw ref_line
	bne @next
	CALL FINAL_BANK_DEBUG, working::hide
@ready:	jsr restore_context
	lda #CONTEXT_ONLY
	sta source_file
	ldxy ref_line
	stxy number
	clc
@return:
	rts
@missing:
	CALL FINAL_BANK_DEBUG, working::hide
	sec
	rts
@step:	lda #CONTEXT_ONLY
	jmp step_context
.endproc

;*******************************************************************************
; MATCHING PLAN
; Checks whether the buffer, line number and text match the saved scan
; IN:
;   - ref_line: requested physical line
;   - ref_column: physical prefix length
;   - mem::linebuffer: physical prefix
; OUT:
;   - .A: stored plan size on a match
;   - .C: clear if the prepared names match
.proc matching_plan
	lda __discover_valid
	beq @miss
	lda src::activebuff
	cmp owner
	bne @miss
	ldxy __discover_next_line
	cmpw ref_line
	bne @miss
	lda ref_column
	cmp plan_column
	bne @miss

	; compare the text up to the saved column
	worker_load saved_text, chunk_text, MAX_LINE_LEN+1
	ldy ref_column
@check:	dey
	bmi @match
	lda chunk_text,y
	cmp mem::linebuffer,y
	beq @check
@miss:	sec
	rts
@match:	lda plan_size
	clc
	rts
.endproc

;*******************************************************************************
; PREPARE PLAN
; Saves the label names found so far on the line being edited
; IN:
;   - .X: physical prefix length
;   - mem::linebuffer: physical prefix
;   - depth, path: scope at the start of the line
.proc prepare_plan
	stx plan_column
	worker_store mem::linebuffer, saved_text, MAX_LINE_LEN+1
	lda #$00
	sta plan_size
	lda #PLAN_LINE
	sta source_file
	ldx plan_column
	JUMP FINAL_BANK_DEBUG, parse_line
.endproc

;*******************************************************************************
; STAGE NAME
; Appends one qualified definition and its assignment kind to the current plan
; IN:
;   - name: qualified definition
;   - length: name length
;   - assignment: assignment kind
.proc stage_name
@ptr = r8
	lda plan_size
	sec
	adc length		; assignment byte, name and terminator
	bcs @full
	adc #$01
	bcs @full
	cmp #$ff
	bcs @full

	; append the assignment type and terminated name to the list
	ldxy #saved_plan
	stxy @ptr
	ldy plan_size
	lda assignment
	STOREB_Y @ptr
	ldx #$00
@copy:	iny
	lda name,x
	STOREB_Y @ptr
	inx
	cpx length
	bcc @copy
	iny
	lda #$00
	STOREB_Y @ptr
	iny
	sty plan_size
	rts
@full:	lda #$ff
	sta plan_size
	rts
.endproc

;*******************************************************************************
; PUBLISH PLAN
; Checks and records each completed definition in source order
; IN:
;   - zp::label_fileid: file ID
;   - zp::label_lineno: physical line
.proc publish_plan
@ptr = r8
	ldy #$00
	cpy plan_size
	beq @done
	lda plan_size
	cmp #$ff
	beq @large

	; read the assignment type and name from the next entry
@next:	ldx #<saved_plan
	stx @ptr
	ldx #>saved_plan
	stx @ptr+1
	LOADB_Y @ptr
	sta assignment
	ldx #$00
@name:	iny
	LOADB_Y @ptr
	sta name,x
	inx
	cmp #$00
	bne @name
	iny
	tya
	pha
	ldxy #name
	jsr record_definition
	pla
	tay
	cpy plan_size
	bcc @next
@done:	rts

	; exceptionally dense lines use the same parser with direct publication
@large:	jsr restore_context
	ldx plan_column
	JUMP FINAL_BANK_DEBUG, parse_line
.endproc

;*******************************************************************************
; COMMIT LOAD
; Updates definitions also found in other files after this file finishes loading
; IN:
;   - source_file: destination file ID
.export __discover_commit
.proc __discover_commit
	lda load_conflict
	beq @done
	CALL FINAL_BANK_DEBUG, working::show
	lda source_file
	sta repair_file
	lda #$80
	sta load_conflict
	jsr seek_context

	; rescan the loaded file to update names also found in other files
@next:	lda repair_file
	jsr step_context
	bcc @next
	lda #$00
	sta load_conflict
	sta __discover_valid
	CALL FINAL_BANK_DEBUG, working::hide
@done:	rts
.endproc

BANKED_SEG "DEBUGINFO_CODE", FINAL_BANK_DEBUG

;*******************************************************************************
; RESET DISCOVERY
; Marks open buffers to be scanned after the symbol table is cleared
; IN:
;   - src::numbuffers: number of open source buffers
.export __discover_reset
.proc __discover_reset
	lda #$00
	sta __discover_valid
	ldx src::numbuffers
	cpx #MAX_SOURCES+1
	bcs @done
@next:	dex
	bmi @done
	lda __discover_context,x
	and #($ff-SCANNING)
	ora #(RESEED|RESCAN)
	sta __discover_context,x
	bne @next
@done:	clc
	rts
.endproc

BANKED_SEG "MACROCODE", FINAL_BANK_MACROS

;*******************************************************************************
; REPAIR STEP
; Clears one old location or scans the next part of the source
; IN:
;   - src::activebuff: buffer whose dependent definitions need refreshing
.proc repair_step
	ldx src::activebuff
	lda __discover_context,x
	and #SCANNING
	beq @start
	cpx owner
	bne @start
	lda __discover_valid
	bne @step
@start:	txa
	CALL FINAL_BANK_DEBUG, dbgi::discovery_fileid
	bcs @done
	sta repair_file

	; start with old locations unless the symbol table was cleared
	ldx src::activebuff
	lda __discover_context,x
	and #RESEED
	pha
	beq @old
	ldxy #$ffff
	bne @cursor
@old:	lda repair_file
	CALL FINAL_BANK_SYMBOLS, __label_first_file_symbol
@cursor:
	stxy repair_cursor
	jsr reset_filter
	lda #$00
	sta __discover_valid
	jsr seek_context
	ldx src::activebuff
	pla
	ora __discover_context,x
	ora #(SCANNING|RESCAN)
	sta __discover_context,x

	; clear one old location before scanning the source
@step:	ldxy repair_cursor
	cpy #$ff
	beq @text
	lda repair_file
	CALL FINAL_BANK_SYMBOLS, __label_clear_location
	stxy repair_cursor
	rts

	; skip recording names on the line still being edited
@text:	ldx src::activebuff
	cpx hold_buffer
	bne @publish
	ldxy __discover_next_line
	cmpw hold_line
	bne @publish
	lda #HOLD_LINE
	bne @scan
@publish:
	lda repair_file
@scan:	jsr step_context
	bcc @return
@done:	ldx src::activebuff
	lda __discover_context,x
	and #($ff-RESCAN-SCANNING-RESEED)
	sta __discover_context,x
@return:
	rts
.endproc

;*******************************************************************************
; REFRESH
; Finishes pending scans before a jump to a definition or a symbol list lookup
; IN:
;   - src::numbuffers: number of open source buffers
.export __discover_refresh
.proc __discover_refresh
	ldx #$ff
	lda errlog::editpending
	beq :+
::refresh_for_check:
	ldx src::activebuff
:	stx hold_buffer
	ldxy src::line
	stxy hold_line
	ldx #$00
	txa
	pha

	; find the next open buffer marked for a scan
@next:	cpx src::numbuffers
	bcs @done
	lda __discover_context,x
	bpl @advance
	pla
	bne :+
	CALL FINAL_BANK_DEBUG, working::show
:	lda #$01
	pha
	txa
	pha
	lda src::activebuff
	pha
	txa
	cmp src::activebuff
	beq :+
	CALLMAIN src::setbuff

	; save the displayed line while scanning this buffer
:	worker_store mem::linebuffer, saved_text, MAX_LINE_LEN+1
@scan:	jsr repair_step
	ldx src::activebuff
	lda __discover_context,x
	bmi @scan
	worker_load saved_text, mem::linebuffer, MAX_LINE_LEN+1
	pla
	cmp src::activebuff
	beq :+
	CALLMAIN src::setbuff
:	pla
	tax
@advance:
	inx
	bne @next
@done:	pla
	lsr			; carry reports whether any buffer was reindexed
	bcc :+
	CALL FINAL_BANK_DEBUG, working::hide
	sec
:
	rts
.endproc

;*******************************************************************************
; IDLE
; Scans part of the source between editor keypresses
; IN:
;   - src::activebuff: editor buffer
;   - src::line: line being edited
.proc __discover_idle
	lda src::activebuff
	cmp src::numbuffers
	bcs @clear
	tax
	lda __discover_context,x
	bpl @prefix
	lda errlog::editpending
	bne @prefix
	lda #$ff
	sta hold_buffer
	CALLMAIN text::savebuff
	jsr repair_step
	JUMPMAIN text::restorebuff

	; scan up to the line being edited
@prefix:
	ldxy src::line
	stxy ref_line
	jsr seek_context
	ldxy __discover_next_line
	cmpw ref_line
	beq @prepare
	CALLMAIN text::savebuff
	lda #CONTEXT_ONLY
	jsr step_context
	JUMPMAIN text::restorebuff

	; collect the names typed so far on this line
@prepare:
	lda errlog::editpending
	beq @clear
	jsr restore_context
	ldx #$00
@length:
	lda mem::linebuffer,x
	beq @stage
	inx
	cpx #MAX_LINE_LEN+1
	bcc @length
@stage:	jsr prepare_plan
@clear:	lda #$00
	sta __discover_pending
	rts
.endproc

BANKED_SEG "LABELS", FINAL_BANK_SYMBOLS
.import __label_poll

;*******************************************************************************
; EDITOR GET KEY
; Reads a key or runs one scan step while the keyboard buffer is empty
; OUT:
;   - .A: editor key or zero
;   - .Z: set when no key is ready
.export __discover_get_key
.proc __discover_get_key
	jsr __label_poll
	beq @idle

	; prepare the command's destination on the next idle poll
	sta __discover_pending
	rts

@idle:	lda __discover_pending
	bne @pending
	ldx src::activebuff
	lda __discover_context,x
	bpl @empty
	lda errlog::editpending
	bne @empty
@pending:
	lda $c6
	bne @empty		; input is waiting for a free edit slot
	CALL FINAL_BANK_MACROS, __discover_idle
@empty:	lda #$00
	rts
.endproc
