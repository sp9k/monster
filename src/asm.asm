;*******************************************************************************
; ASM.ASM
; This file contains the entrypoint for the primary assembly procedure as well
; as much of the code used to assemble a given line of text to its binary
; representation.
;
; ASSEMBLER OVERVIEW
; The assembler operates in 2 passes.
; Pass 1:
;  - generate symbol table (label names and addresses)
;  - create macro definitions (.MAC)
;
; Pass 2:
;  - validate labels (make sure we correctly inferred their sizes if not
;    forward declared)
;  - write the program binary by assembling:
;   - instructions
;   - macro invocations
;   - .REP blocks
;   - directives like .DB and .DW
;
; There are (sensible) limitations due to the 2 pass nature of the assembler
;  1. Macros must be defined before first use
;  2. The size of all labels must be known (or correctly implied) in the first
;     pass. For example:
;     ```
;      LDA TARGET
;      LOOP:
;     ```
;     To generate the correct addresse for LOOP, the assembler needs to know if
;     TARGET is a zeropage or absolute address.
;     With insufficient data (e.g. forward references), labels are assumed to be
;     absolute (2 byte) addresses, which is usually a safe assumption unless
;     you're writing code in the zeropage.
;  3. Constants (.EQ) must be defined before first use (for similar reasons
;     that labels must be defined before use)
;     For example, consider this erroneous case:
;     ```
;       LDA ADDR
;       .EQ ADDR $10
;     ```
;     In this example, we don't know whether to use zeropage or absolute
;     addressing for the LDA, which could lead to incorrect addresses being
;     generated for the rest of the pass.
;     ```
;       .EQ ADDR $10
;       LDA ADDR
;     ```
;     In this ^ correct example, we know to use zeropage addressing and the
;     first and second passes will generate the same labels hereafter.
;
;     If an address is incorrectly implied in pass 1, there will be an error
;     generated when we validate it in pass 2
;*******************************************************************************

.include "asmflags.inc"
.include "codes.inc"
.include "config.inc"
.include "undo.inc"
.include "ctx.inc"
.include "debuginfo.inc"
.include "drivemem.inc"
.include "edit.inc"
.include "errors.inc"
.include "errlog.inc"
.include "expr.inc"
.include "file.inc"
.include "fp.inc"
.include "kernal.inc"
.include "layout.inc"
.include "labels.inc"
.include "limits.inc"
.include "line.inc"
.include "linker.inc"
.include "log.inc"
.include "macro.inc"
.include "macros.inc"
.include "memory.inc"
.include "object.inc"
.include "ram.inc"
.include "image.inc"
.include "string.inc"
.include "text.inc"
.include "source.inc"
.include "util.inc"
.include "strings.inc"
.include "target.inc"
.include "vmem.inc"
.include "zeropage.inc"
.include "lexer.inc"

.macpack longbranch

.ifdef vic20
CUR_BANK .set FINAL_BANK_MAIN
.endif

eval_expr = expr::eval

;*******************************************************************************
; ASM INFORMATION
; These zeropage locations are filled with information after each call to
; asm::tokenize
indirect_hint = zp::asmtmp	; 1=indirect, 0=absolute
indexed       = zp::asmtmp+1	; 1=x-indexed, 2=y-indexed, 0=not indexed
immediate     = zp::asmtmp+2	; 1=immediate, 0=not immediate
operandsz     = zp::asmtmp+3	; size of the operand (in bytes)
				; $ff indicates 1 or 2 bytes
cc            = zp::asmtmp+4	; "cc" bits of opcode under construction
resulttype    = zp::asmtmp+5	; how to format line (ASM_COMMENT, etc.)
opcode        = zp::asmtmp+6	; opcode (if there was one)
operand       = zp::asmtmp+7	; operand (if there was one)

; inputs to asm::disassemble_op
.exportzp __asm_disasm_opcode  = opcode
.exportzp __asm_disasm_operand = operand

savereg       = zp::text

SEG_CODE = 1	; flag for CODE segment
SEG_BSS  = 2	; flag for BSS segment (all data must be 0, PC not updated)

.segment "BSS_NOINIT"
;*******************************************************************************
.export ifstack
ifstack:   .res MAX_IFS	; TRUE/FALSE values for the active IF blocks
			; (referenced as ifstack-1,x; x in [1, ifstacksp])
ifstacksp: .byte 0	; stack pointer to "if" stack

.export __asm_ifstack
.export __asm_ifdepth
__asm_ifstack = ifstack
__asm_ifdepth = ifstacksp

;*******************************************************************************
; INCLUDE STACK
; Stack of debug file ID of every file whose assembly is currently in
; progress (the outermost file is at index 0).  A file that is already on the
; chain is a cyclic .INC
.ifdef ultimem
.segment "SHAREBSS2"
.endif

MAX_INCLUDE_DEPTH = 6

includestack: .res MAX_INCLUDE_DEPTH
includesp:    .byte 0	; number of files on the include stack
includeabort: .byte 0	; error code that stopped assembly (0 if none)

; Named segment selections saved by .PUSHSEG, reset at the start of each pass.
MAX_SEGSTACK = $10
segstack_ids:   .res MAX_SEGSTACK
segstacksp:     .byte $00
.export __asm_segdepth
__asm_segdepth = segstacksp

.ifdef ultimem
.segment "BSS_NOINIT"
.endif

;*******************************************************************************
; .IFDEF result log.  Pass 2's label table contains ALL labels defined during
; pass 1, so re-evaluating a .IFDEF in pass 2 answers TRUE for symbols that
; are defined AFTER it (where pass 1 answered FALSE)
; Pass 1 records each .IFDEF result here and pass 2 replays them
; (see do_ifdef/record_ifdef/replay_ifdef)
MAX_IFDEFS = 255
ifdefresults: .res 32	; one bit per recorded .IFDEF result
ifdefidx:     .byte 0	; index of the next .IFDEF to record/replay
ifdefcnt:     .byte 0	; number of .IFDEFs recorded in pass 1

; Opcode/operand values captured when asm::disassemble is called.
; These are cached here for the simulator to avoid refetching unnecessarily.
.export __asm_raw_opcode
.export __asm_raw_operand
__asm_raw_opcode:  .byte 0
__asm_raw_operand: .word 0

.segment "SHAREBSS"

;*******************************************************************************
; ORIGIN
; the lowest address in the program
.export __asm_origin
__asm_origin:
origin: .word 0

;*******************************************************************************
; TOP
; the inclusive last address in the program; valid when has_output is nonzero
.export __asm_top
__asm_top:
top: .word 0

.export __asm_section_size
__asm_section_size:
section_size: .res 3		; bytes reserved in the current object section

.export __asm_has_output
__asm_has_output:
has_output: .byte 0		; set if program contains any non-BSS bytes

;*******************************************************************************
; PCSET
; If !0, the PC is set (a .ORG directive has been executed or the PC was
; externally set)
.export __asm_pcset
__asm_pcset:
pcset: .byte 0

;*******************************************************************************
; LINENUM
; TOKENIZE uses this as the line number to map the address of the assembled
; instruction to
.export __asm_linenum
__asm_linenum: .word 0

;*******************************************************************************
; SEGTYPE
; When assembling to object code (asm::mode != 0)
; this contains the mode for the emitted local SEGMENT. This also affects the
; size of labels defined in the segment.
; See object.inc for enumerated values.
.export __asm_segtype
__asm_segtype: .byte 0

.export __asm_segmentid
__asm_segmentid: .byte 0	; The current SEGMENT id (set by .SEG/.SEGZP)

;*******************************************************************************
; ASM MODE
; object assembly flag
; if !0 (object mode):
;   tokenize will assemble the given line as object code to the current
;   input file (file::open + CHKIN)
; if 0 (direct mode):
;   lines will be assembled directly to memory at the address in
;   zp::asmresult
.export __asm_mode
__asm_mode: .byte 0

;*******************************************************************************
; assembler control flags (ASM_CTRL_* in asmflags.inc)
.export __asm_control_flags
__asm_control_flags: .byte 0

.DATA
;*******************************************************************************
; TO DRIVE
; If !0, assembled bytes are stored to the disk drive's memory instead of
; virtual memory
.export __asm_to_drive
__asm_to_drive: .byte 0

.segment "SHAREBSS"

;*******************************************************************************
; ASMBUFFER
; Source is copied here so that it can be messed with while assembling
.export asmbuffer
asmbuffer = mem::asmbuffer

.segment "ASMBANK"
;*******************************************************************************
NUM_OPCODES = 78
CC_00       = 0
CC_01       = 8
CC_10       = 16
CC_IMP      = 24
CC_11       = 58	; undocumented "combination" ops (SLO, RLA, ...)
CC_EXC      = 66	; undocumented ops that need an explicit opcode
AAA_JMP     = $02
AAA_JMP_IND = $03

; Internal marker values for the `cc` variable.  0-2 are the real cc bits of
; the aaabbbcc encoding, and CC_11 instructions use the real %11 as well. The
; two blocks that don't encode normally use markers outside that range
CC_IMP_ID   = 4		; branches, JSR and the implied single-byte instructions
CC_EXC_ID   = 5		; entry in the exception table (see opcode_exceptions)

opcodes:
; cc = 00
; The aaa=000 slot is NOP: $04 (zp), $0C (abs), $14 (zp,x) and $1C (abs,x)
; all fall out of the normal encoding.  Its implied ($EA) and immediate ($80)
; forms do not, and are handled by @validate_cc.
.byte "nop" ; 000 0
.byte "bit" ; 001 3
.byte "jmp" ; 010 4
.byte "jmp" ; 011 5
.byte "sty" ; 100 6
.byte "ldy" ; 101 7
.byte "cpy" ; 110 8
.byte "cpx" ; 111 9
;cc = 01
.byte "ora" ; 000 a
.byte "and" ; 001 b
.byte "eor" ; 010 c
.byte "adc" ; 011 d
.byte "sta" ; 100 e
.byte "lda" ; 101 f
.byte "cmp" ; 110 10
.byte "sbc" ; 111 11
;cc = 10
.byte "asl" ; 000 12
.byte "rol" ; 001 13
.byte "lsr" ; 010 14
.byte "ror" ; 011 15
.byte "stx" ; 100 16
.byte "ldx" ; 101 17
.byte "dec" ; 110 18
.byte "inc" ; 111 19

opcode_branches:
; branch $10, $30, $50...
.byte "bpl"
.byte "bmi"
.byte "bvc"
.byte "bvs"
.byte "bcc"
.byte "bcs"
.byte "bne"
.byte "beq"

;implied + jsr
opcode_singles_strings:
.byte "brk"
.byte "jsr"
.byte "rti"
.byte "rts"
.byte "php"
.byte "plp"
.byte "pha"
.byte "pla"
.byte "dey"
.byte "tay"
.byte "iny"
.byte "inx"
.byte "clc"
.byte "sec"
.byte "cli"
.byte "sei"
.byte "tya"
.byte "clv"
.byte "cld"
.byte "sed"
.byte "txa"
.byte "txs"
.byte "tax"
.byte "tsx"
.byte "dex"
.byte "nop"

;*******************************************************************************
; UNDOCUMENTED OPCODES
; cc = 11 opcodes
; These encode normally like the documented instructions. The entry's
; position in this block is its aaa value and the bbb encoding is the same as
; the one used by the cc = 01 instructions (see bbb01).  The combinations that
; don't exist are rejected by the illegal_opcodes list.
opcode_illegals:
.byte "slo" ; 000
.byte "rla" ; 001
.byte "sre" ; 010
.byte "rra" ; 011
.byte "sax" ; 100
.byte "lax" ; 101
.byte "dcp" ; 110
.byte "isc" ; 111

;*******************************************************************************
; UNDOCUMENTED OPCODES
; These don't follow the aaabbbcc encoding.  aaa is insufficient to identify
; these (e.g. aaa=100 is SAX at 4 bbb values but TAS at bbb=110 and SHA at
; bbb=100/111), so their opcodes are given explicitly and selected by the
; address mode the operand parses to.
; A mnemonic that has more than one form lists them consecutively with bit 7
; of its mode byte set on all but the last (see @validate_exception).
opcode_exceptions:
.byte "anc"
.byte "alr"
.byte "arr"
.byte "sbx"
.byte "ane"
.byte "sha"	; (zp),y
.byte "sha"	; abs,y
.byte "shx"
.byte "shy"
.byte "tas"
.byte "las"
.byte "jam"

MORE = $80	; set in exception_modes if another form of the mnemonic follows

;*******************************************************************************
; Indices into the mnemonic table (opcodes) for the undocumented opcodes
; that have to be disassembled from a table (see disasm_exc_ops)
MNE_NOP = 0		; the aaa=000, cc=00 slot
MNE_SBC = CC_01+7
MNE_ANC = CC_EXC+0
MNE_ALR = CC_EXC+1
MNE_ARR = CC_EXC+2
MNE_SBX = CC_EXC+3
MNE_ANE = CC_EXC+4
MNE_SHA = CC_EXC+5
MNE_SHX = CC_EXC+7
MNE_SHY = CC_EXC+8
MNE_TAS = CC_EXC+9
MNE_LAS = CC_EXC+10
MNE_JAM = CC_EXC+11

; MODE_ flag combinations, named to match the address modes
M_IMP  = MODE_IMPLIED
M_IMM  = MODE_IMMEDIATE|MODE_ZP
M_ZP   = MODE_ZP
M_ZPX  = MODE_ZP|MODE_X_INDEXED
M_ABS  = MODE_ABS
M_ABSX = MODE_ABS|MODE_X_INDEXED
M_ABSY = MODE_ABS|MODE_Y_INDEXED
M_INDY = MODE_ZP|MODE_INDIRECT|MODE_Y_INDEXED

exception_ops:
.byte $0b	; anc #imm
.byte $4b	; alr #imm
.byte $6b	; arr #imm
.byte $cb	; sbx #imm
.byte $8b	; ane #imm
.byte $93	; sha (zp),y
.byte $9f	; sha abs,y
.byte $9e	; shx abs,y
.byte $9c	; shy abs,x
.byte $9b	; tas abs,y
.byte $bb	; las abs,y
.byte $02	; jam

exception_modes:
.byte IMMEDIATE, IMMEDIATE, IMMEDIATE, IMMEDIATE, IMMEDIATE
.byte ZEROPAGE_Y_INDIRECT|MORE, ABS_Y
.byte ABS_Y			; shx
.byte ABS_X			; shy
.byte ABS_Y			; tas
.byte ABS_Y			; las
.byte IMPLIED			; jam

;*******************************************************************************
; DISASSEMBLY EXCEPTIONS
; Undocumented opcodes whose mnemonic and/or address mode can't be recovered
; from the aaabbbcc encoding.  Everything else, including the cc = 11 block
; and NOP $04/$0C/$14/$1C, decodes normally.
; This list is searched before illegal_opcodes, which still rejects the
; documented mnemonics that share these encodings (e.g. STY abs,x is $9C)
disasm_exc_ops:
	; immediate combinations
	.byte $0b, $2b, $4b, $6b, $8b, $cb, $eb
	; the "unstable address high byte" group
	.byte $93, $9b, $9c, $9e, $9f, $bb
	; JAM
	.byte $02, $12, $22, $32, $42, $52, $62, $72, $92, $b2, $d2, $f2
	; NOP, implied
	.byte $1a, $3a, $5a, $7a, $da, $fa
	; NOP, immediate
	.byte $80, $82, $89, $c2, $e2
	; NOP, zeropage and zeropage,x
	.byte $44, $64
	.byte $34, $54, $74, $d4, $f4
	; NOP, absolute,x
	.byte $3c, $5c, $7c, $dc, $fc
num_disasm_exc = *-disasm_exc_ops

disasm_exc_mne:
	.byte MNE_ANC, MNE_ANC, MNE_ALR, MNE_ARR, MNE_ANE, MNE_SBX, MNE_SBC
	.byte MNE_SHA, MNE_TAS, MNE_SHY, MNE_SHX, MNE_SHA, MNE_LAS
	.res 12, MNE_JAM
	.res 23, MNE_NOP

disasm_exc_modes:
	.byte M_IMM, M_IMM, M_IMM, M_IMM, M_IMM, M_IMM, M_IMM
	.byte M_INDY, M_ABSY, M_ABSX, M_ABSY, M_ABSY, M_ABSY
	.res 12, M_IMP
	.res 6, M_IMP
	.res 5, M_IMM
	.res 2, M_ZP
	.res 5, M_ZPX
	.res 5, M_ABSX

;*******************************************************************************
; OPCODETAB
; This table is used for instructions (mostly single byte) that don't follow
; the encoding of the other instructions well.
; They are thus considered separately during assembly/disassembly
opcodetab:
.byte $10, $30, $50, $70, $90, $B0, $D0, $F0 	;branches
opcode_singles:
.byte $00, $20, $40, $60			; BRK, JSR, RTI, RTS
.byte $08, $28, $48, $68, $88, $A8, $C8, $E8	; PHP, PLP, PHA, PLA, DEY, TAY, INY, INX
.byte $18, $38, $58, $78, $98, $B8, $D8, $F8	; CLC, SEC, CLI, SEI, TYA, CLV, CLD, SED
.byte $8A, $9A, $AA, $BA, $CA, $EA		; TXA, TXS, TAX, TSX, DEX, NOP
num_opcode_singles=*-opcode_singles

;*******************************************************************************
; DIRECTIVES
; keep enum, names and handlers in the same order
.enum
; directives accepted by interactive monitor assembly
DIRECTIVE_DB
DIRECTIVE_EQ
DIRECTIVE_DW
DIRECTIVE_DF
DIRECTIVE_REP
DIRECTIVE_MAC
DIRECTIVE_ENDMAC
DIRECTIVE_ENDREP
DIRECTIVE_INCBIN
DIRECTIVE_RES
DIRECTIVE_ALIGN
DIRECTIVE_LOCAL
; remaining directives require normal assembly
DIRECTIVE_INC
DIRECTIVE_ORG
DIRECTIVE_RORG
DIRECTIVE_IF
DIRECTIVE_ELSE
DIRECTIVE_ENDIF
DIRECTIVE_IFDEF
DIRECTIVE_IMPORT
DIRECTIVE_EXPORT
DIRECTIVE_SEG
DIRECTIVE_SEGZP
DIRECTIVE_BSS
DIRECTIVE_BSSZP
DIRECTIVE_IMPORTZP
DIRECTIVE_PUSHSEG
DIRECTIVE_POPSEG
DIRECTIVE_SCOPE
DIRECTIVE_ENDSCOPE
DIRECTIVE_PROC
DIRECTIVE_ENDPROC
DIRECTIVE_SET
DIRECTIVE_DRIVE
DIRECTIVE_ENDDRIVE
.endenum

NUM_MONITOR_DIRECTIVES = DIRECTIVE_LOCAL+1

directives:
	.byte "db",0
	.byte "eq",0
	.byte "dw",0
	.byte "df",0
	.byte "rep",0
	.byte "mac",0
	.byte "endmac",0
	.byte "endrep",0
	.byte "incbin",0
	.byte "res",0
	.byte "align",0
	.byte "local",0
	.byte "inc",0
	.byte "org",0
	.byte "rorg",0
	.byte "if",0
	.byte "else",0
	.byte "endif",0
	.byte "ifdef",0
	.byte "import",0
	.byte "export",0
	.byte "seg",0
	.byte "segzp",0
	.byte "bss",0
	.byte "bsszp",0
	.byte "importzp",0
	.byte "pushseg",0
	.byte "popseg",0
	.byte "scope",0
	.byte "endscope",0
	.byte "proc",0
	.byte "endproc",0
	.byte "set",0
	.byte "drive",0
	.byte "enddrive",0
directives_len=*-directives
.assert directives_len <= $ff, error, "directive names exceed byte index"

;*******************************************************************************
.linecont +
.define directive_vectors definebyte, defineconst, defineword, definefloat, \
	repeat, macro, create_macro, handle_repeat, \
	incbinfile, directive_res, directive_align, directive_local, \
	includefile, defineorg, define_psuedo_org, do_if, \
	do_else, do_endif, do_ifdef, import, \
	export, directive_seg, directive_segzp, directive_bss, \
	directive_bsszp, importzp, directive_pushseg, directive_popseg, \
	directive_scope, directive_endscope, directive_proc, directive_endproc, \
	directive_set, directive_drive, directive_enddrive
.linecont -

.pushseg
.ifdef vic20
.segment "CODE"
.endif
directive_vectorslo: .lobytes directive_vectors
directive_vectorshi: .hibytes directive_vectors
.popseg

;*******************************************************************************
; see MODE_ constants in asmflags.inc
bbb_modes:
bbb00_modes:
	.byte MODE_IMMEDIATE | MODE_ZP	; 000
	.byte MODE_ZP		        ; 001
	.byte $ff		        ; 010
	.byte MODE_ABS		        ; 011
	.byte $ff		        ; 100
	.byte MODE_ZP | MODE_X_INDEXED  ; 101
	.byte $ff		        ; 110
	.byte MODE_ABS | MODE_X_INDEXED	; 111

bbb01_modes:
	.byte MODE_ZP | MODE_X_INDEXED | MODE_INDIRECT
	.byte MODE_ZP
	.byte MODE_IMMEDIATE | MODE_ZP
	.byte MODE_ABS
	.byte MODE_ZP | MODE_INDIRECT | MODE_Y_INDEXED
	.byte MODE_ZP | MODE_X_INDEXED
	.byte MODE_ABS | MODE_Y_INDEXED
	.byte MODE_ABS | MODE_X_INDEXED

bbb10_modes:
	.byte MODE_IMMEDIATE | MODE_ZP	; 000
	.byte MODE_ZP		        ; 001
	.byte MODE_IMPLIED	        ; 010
	.byte MODE_ABS		        ; 011
	.byte $ff		        ; 100
	.byte MODE_ZP | MODE_X_INDEXED  ; 101 (Y_INDEXED for STX,LDX)
	.byte $ff		        ; 110
	.byte MODE_ABS | MODE_X_INDEXED	; 111 (Y_INDEXED for STX,LDX)

;*******************************************************************************
; ADDRESS MODE TABLES
; The following tables store the bbb values for the encoding for various
; configurations of addressing, e.g. zeropage, x-indexed.
; They are stored consistently such that the same addressing type maps to
; the same location in each table.  This makes it easy to translate from the
; type of addressing we're doing and the bit representation of the bbb encoding
; for the instruction.
; There are 3 tables, each represents the bbb values for a given set of cc
; instructions: cc 01, cc 10, and cc 00.
; A $ff in the table represents an invalid addressing mode for that type of
; instruction.
IMPLIED=0
IMMEDIATE=1
ZEROPAGE=2
ZEROPAGE_X=3
ZEROPAGE_X_INDIRECT=4
ZEROPAGE_Y_INDIRECT=5
ABS=6
ABS_X=7
ABS_Y=8
ABS_IND=9
bbb01:  .byte $ff ; implied/accumulator
	.byte $02 ; immediate
	.byte $01 ; zp
	.byte $05 ; zp,x
	.byte $00 ; (zp,x)
	.byte $04 ; (zp),y
	.byte $03 ; abs
	.byte $07 ; abs,x
	.byte $06 ; abs,y
	.byte $ff ; (abs)

bbb10:  .byte $02 ; implied/accumulator
	.byte $00 ; immediate
	.byte $01 ; zp
	.byte $05 ; zp,x
	.byte $ff ; (zp,x)
	.byte $ff ; (zp),y
	.byte $03 ; abs
	.byte $07 ; abs,x
	.byte $ff ; abs,y
	.byte $ff ; (abs)

bbb00:  .byte $ff ; implied/accumulator
	.byte $00 ; immediate
	.byte $01 ; zp
	.byte $05 ; zp,x
	.byte $ff ; (zp,x)
	.byte $ff ; (zp),y
	.byte $03 ; abs
	.byte $07 ; abs,x
	.byte $ff ; abs,y
	.byte $ff ; (abs)

illegal_opcodes:
	.byte %10001001 ; STA #imm

	.byte %00000010 ; ASL #imm
	.byte %00100010 ; ROL #imm
	.byte %01000010 ; LSR #imm
	.byte %01100010 ; ROR #imm
	.byte %10000010 ; STX #imm
	.byte %11000010 ; DEC #imm
	.byte %11100010 ; INC #imm
	.byte %10001010 ; STX A
	.byte %10101010 ; LDX A
	.byte %11001010 ; DEC A
	.byte %11101010 ; INC A
	.byte %10011110 ; STX ABS,X

	.byte %00100000 ; BIT #imm
	.byte %00110100 ; BIT zp,x
	.byte %00111100 ; BIT abs,x
	.byte %10000000 ; STY #imm
	.byte %10011100	; STY abs,x
	.byte %11010100 ; CPY zp,x
	.byte %11011100 ; CPY abs,x
	.byte %11110100 ; CPX zp,x
	.byte %11111100 ; CPX abs,x

	; cc = 11 gaps
	; exceptions to the normal encoding handled via opcode_exceptions
	.byte $0b	; SLO #imm (really ANC)
	.byte $2b	; RLA #imm (really ANC)
	.byte $4b	; SRE #imm (really ALR)
	.byte $6b	; RRA #imm (really ARR)
	.byte $8b	; SAX #imm (really ANE)
	.byte $cb	; DCP #imm (really SBX)
	.byte $eb	; ISC #imm (really SBC)
	.byte $93	; SAX (zp),y (really SHA)
	.byte $9b	; SAX abs,y  (really TAS)
	.byte $9f	; SAX abs,x  (really SHA abs,y)
	.byte $bb	; LAX abs,y with explicit Y indexing (really LAS)
num_illegals = *-illegal_opcodes

;*******************************************************************************
; PUSH INCLUDE
; Adds the file that dbgi::file names to the include stack. A file that is
; already on the stack is being included by one of its own includes.
; OUT:
;   - .A: the error code if the file could not be added to the stack
;   - .C: set on error
.proc push_include
	lda dbgi::file
	ldx #$00
@l0:	cpx includesp
	beq @push		; reached the end of the stack: no cycle
	cmp includestack,x
	beq @cyclic
	inx
	bne @l0			; branch always

@push:	cpx #MAX_INCLUDE_DEPTH
	bcs @toodeep
	sta includestack,x
	inc includesp
	RETURN_OK

@cyclic:
	RETURN_ERR ERR_CYCLIC_INCLUDE
@toodeep:
	RETURN_ERR ERR_TOO_MANY_OPEN_FILES
.endproc

BANKED_CODE "ASMBANK"

;*******************************************************************************
; RESET
; Resets the internal assembly context (labels and pointer to target)
.proc areset
	lda #TYPE_UNDEF
	sta __asm_segtype

	; empty CONTEXT and IF stacks
	lda #$00
	sta ifstacksp
	sta segstacksp
	sta __asm_control_flags
	sta ifdefidx		; restart the .IFDEF result log (pass 1)

	jsr ctx::init
	CALL FINAL_BANK_MACROS, mac::reset_expansion
	CALL FINAL_BANK_MACROS, mac::init
	CALLMAIN obj::init
	CALLMAIN lbl::clr

	; fall through to RESETPC
.endproc

;*******************************************************************************
; RESETPC
; Resets the PC for, for example, beginning a new pass on the assembler
.export resetpc
.proc resetpc
	lda #$00
	sta pcset
	rts
.endproc

;*******************************************************************************
; START PASS
; Resets assembly context in preparation for the given pass
; IN:
;   - .A: the pass # (1 or 2)
; OUT:
;   - None
.proc startpass
	pha

	; disable VERIFY (assemble)
	lda #IMAGE_MODE_NONE
	sta zp::verify
	sta image::mode
.ifdef ultimem
	jsr undo::release
.endif

	sta ifstacksp		; reset the .IF stack (may leak from prior pass)
	sta __asm_control_flags
	sta segstacksp		; reset saved segment selections for this pass
	sta includesp		; reset the include stack
	sta includeabort	; and the "stop assembling" latch
	sta has_output
	sta section_size
	sta section_size+1
	sta section_size+2
	sta top			; set top of program to 0
	sta top+1
	sta origin
	sta origin+1
	sta zp::asmresult	; also set default physical address to 0
	sta zp::asmresult+1
	sta __asm_segmentid
	sta __asm_segtype	; reset segment type (TYPE_UNDEF) for the pass

	; reset lexical scopes and drive address space
	CALL FINAL_BANK_DEBUG, dbgi::startpass

	; ignore whitespace in expressions
	CALL FINAL_BANK_EXPR, expr::end_on_ws

	jsr ctx::init		; init the context
	pla
	sta zp::pass		; set pass #
	cmp #$01
	jeq areset
@pass2:
	; (areset resets macro expansion for pass 1)
	CALL FINAL_BANK_MACROS, mac::reset_expansion
	CALL FINAL_BANK_MACROS, mac::reset_mutables
	lda ifdefidx		; snapshot the number of .IFDEF results
	sta ifdefcnt		; recorded during pass 1...
	lda #$00
	sta lbl::anon_cursor
	sta lbl::anon_cursor+1
	sta ifdefidx		; ...and replay them from the start
	jsr resetpc		; reset PC
	jmp ctx::init		; re-init the context
.endproc

;*******************************************************************************
; END PASS
; Validates the assembly state at the end of a pass.
; Returns an error if a .IF, .DRIVE, or lexical scope block or a .MAC/.REP
; context was left unclosed.
; OUT:
;   - .A: the error code (if .C is set)
;   - .C: set if a block was left unterminated
.proc endpass
	lda ifstacksp		; all .IF blocks closed?
	beq :+
	RETURN_ERR ERR_UNCLOSED_IF

:	lda ctx::active		; all .MAC/.REP blocks closed?
	beq :+
	RETURN_ERR ERR_UNCLOSED_CTX
:	JUMP FINAL_BANK_DEBUG, dbgi::endpass
.endproc

;*******************************************************************************
; TOKENIZE
; Assembles the string at (XY) into an instruction in (asm::result)
; if (XY) contains an instruction.  Any labels or comments encountered are
; saved at the address in (pc).
; in:
;  - .XY: the string to assemble
;  - .A:  the bank of the string to assemble
;  - zp::asmresult: pointer to the location to assemble the instruction
;  - zp::verify: nonzero to check syntax without assembling
; OUT:
;  - .A: the type of the result e.g. ASM_OPCODE or the error code
;  - .C: set if an error occurred
.proc tokenize
	; copy the line to the main RAM bank and
	stxy zp::bankaddr0
	ldxy #asmbuffer
	stxy zp::bankaddr1
	jsr ram::copyline
	bcc @copied
	RETURN_ERR ERR_LINE_TOO_LONG	; line doesn't fit the asm buffer
@copied:
	lda #$00		; 0-terminate (COPYLINE may stop at a CR)
	sta asmbuffer,y

	lda zp::verify
	sta expr::syntax_only
	jsr assemble_line
	php
	pha
	lda #$00
	sta expr::syntax_only
	pla
	plp
	rts
.endproc

;*******************************************************************************
; ASSEMBLE LINE
; Assembles the line in the asmbuffer.
; Saves the source spelling for macro expansion.
; IN:
;  - asmbuffer: the 0-terminated line to assemble
; OUT:
;  - .A: the type of the result e.g. ASM_OPCODE or the error code
;  - .C: set if an error occurred
.proc assemble_line
	lda #$00
	sta lex::cached
	ldy #$00
@copy:
	lda asmbuffer,y
	sta mac::source,y
	beq prepared
	iny
	cpy #MAX_LINE_LEN+1
	bcc @copy
	RETURN_ERR ERR_LINE_TOO_LONG

prepared:
	jsr edit::update_progress

	ldxy #asmbuffer
	stxy zp::line

;-------------------------------------------------------------------------------
; check if we're in an .IF (FALSE) and if we are, return
@checkifs:
	lda zp::verify
	bne assemble_with_ctx	; if verifying, .IF state is stale - ignore it
	ldx ifstacksp
:	dex
	bmi assemble_with_ctx	; no active .IF, or all conditions were true
	lda ifstack,x
	beq @if_false
	bne :-

@if_false:
	; asm is off, check for ENDIF, ELSE, or a nested IF/IFDEF
	; anything else: return without assembling
	jsr line::process_ws
	jsr is_directive
	bcs noasm		; if not directive continue
	jsr getdirective
	bcs @ret		; if error, return it
	ldx #ASM_DIRECTIVE
	stx resulttype
	cmp #DIRECTIVE_ENDIF
	bne :+
	jmp do_endif		; handle .ENDIF
:	cmp #DIRECTIVE_ELSE
	bne :+
	jmp do_else		; handle .ELSE
:	cmp #DIRECTIVE_IF
	beq @skipped_if
	cmp #DIRECTIVE_IFDEF
	bne noasm

@skipped_if:
	; push a FALSE entry for a .IF/.IFDEF within a disabled block so that
	; its .ELSE/.ENDIF don't affect the enclosing .IF
	lda ifstacksp
	cmp #MAX_IFS
	bcc :+
	RETURN_ERR ERR_TOO_MANY_IFS
:	inc ifstacksp
	ldx ifstacksp
	lda #$00
	sta ifstack-1,x
	lda #ASM_DIRECTIVE
	RETURN_OK
@ret:	rts
.endproc

;*******************************************************************************
; ASSEMBLE TOKENS
; Decodes the token record in CTX_TOKEN_BUFFER and assembles it
; IN:
;  - CTX_TOKEN_BUFFER: the record to assemble
; OUT:
;  - .A: the type of the result e.g. ASM_OPCODE or the error code
;  - .C: set if an error occurred
.proc assemble_tokens
	CALL LEX_DECODE_BANK, lex::decode
	bcs @ret
	jmp assemble_line::prepared
@ret:	rts
.endproc

;*******************************************************************************
; NOASM
; Returns with .A=ASM_NONE
.proc noasm
	lda #ASM_NONE
	RETURN_OK
.endproc

;*******************************************************************************
; ASSEMBLE WITH CTX
; assembly entrypoint for successive single-line assembly
; if a label is found, for example, we will reenter here after adding the label
; to assemble any opcode, directive, etc. that may still be in the line
.proc assemble_with_ctx
	CALL LEX_BANK, lex::eatws
	bcs @badtoken
	beq noasm
; check if the line is a full line comment
@chk_comment:
	;lda (zp::line),y
	cmp #';'
	bne @directive
	; rest of the line is a comment, we're done
	lda #ASM_COMMENT
	sta resulttype
	RETURN_OK

; 1. check if the line contains a directive
@directive:
	jsr is_directive
	bcs @ctx		; if not directive -> continue
	jsr getdirective
	bcs @ret		; return error
	sta resulttype		; save result type

	; if a context is capturing lines (an open .MAC/.REP body or a
	; nested context), directives are part of the body: store them
	; instead of executing them.  the context-control directives
	; (.mac/.endmac/.rep/.endrep) always execute to manage the capture
	lda zp::verify
	bne @exec_directive

	lda ctx::active
	beq @exec_directive	; no active context -> execute
	lda ctx::open
	bne @chkctl		; context is open -> body line
	lda ctx::active
	cmp #$02
	bcc @exec_directive	; top-level context closed -> execute
	lda zp::ctx+repctx::type
	bpl @exec_directive	; parent isn't capturing -> execute

@chkctl:
	lda resulttype		; restore directive's type
	cmp #DIRECTIVE_REP
	bcc @ctx
	cmp #DIRECTIVE_ENDREP+1
	bcs @ctx		; not context-control: store in the body

@exec_directive:
	lda #ASM_DIRECTIVE
	sta resulttype
	stxy zp::jmpvec
	jmp (zp::jmpvec)

; after directives, handle context if any. this is used for things like an
; active macro definition (the lines between .mac and .endmac)
@ctx:	jsr handle_ctx
	bcs @ret	; err -> exit
	bne assemble	; if context wasn't handled, assemble
@ret:	rts

@badtoken:
	; a line that can't be split into tokens may still be stored in a
	; context (it is only an error if it is assembled)
	pha			; save the error
	jsr handle_ctx
	bcs @ctxerr
	bne @lexerr		; not stored -> return the error
	pla
	lda #$00
	rts
@ctxerr:
	tax
	pla
	txa
	rts
@lexerr:
	pla
	sec
	rts
.endproc

;*******************************************************************************
; ASSEMBLE
; This is the entrypoint for assembly after checking comments, directives, and
; the state of the .IF stack.  That is, this entrypoint will always assemble
; the input line regardless of overall assembly state.
; This is used to assemble lines for open contexts (e.g. .REP)
; asm::tokenize does not complete assembly when a context is open; it simply
; stores the line to the current context.
; IN:
;  - zp::line: string to assemble (assumed to be in shared RAM)
;  - zp::asmresult: pointer to the location to assemble the instruction
; OUT:
;  - .A: the type of the result e.g. ASM_OPCODE or the error code
;  - .C: set if an error occurred
.proc assemble
@tmp=r0
@noctx:	ldy #$00
	sty indirect_hint
	sty indexed
	sty operandsz
	sty immediate
	sty resulttype		; ASM_NONE

; check if the line contains an instruction
@opcode:
	jsr getopcode
	bcs @macro	; not opcode -> check macro

	; we found an opcode, store it and continue to operand, etc.
	stx opcode	; save the opcode
	lda #ASM_OPCODE
	sta resulttype
	jne @getopws	; branch always

; check if the line contains a macro
@macro:	ldxy zp::line
	lda zp::verify
	beq @getmacro

	; if verifying, check if the line looks like a macro invocation
	CALL FINAL_BANK_MACROS, mac::isvalid
	bcs @chklabels		; doesn't look like a macro -> check for a label
	cpx #$00		; were any parameters given?
	beq @only_name		; if not, the line is ambiguous (see below)
	RETURN_OK		; macro invocation (.A is already ASM_MACRO)

	; could be either a macro invocation or a label definition
	; only treat as macro if one if that macro has been defined
@only_name:
	ldxy zp::line
	CALL FINAL_BANK_MACROS, mac::get
	bcs @chklabels		; no such macro -> it's a label definition
	lda #ASM_MACRO
	RETURN_OK

@getmacro:
	CALL FINAL_BANK_MACROS, mac::get
	bcs @chklabels		; if not macro, skip

	pha			; save macro id
	jsr line::process_word	; read past macro name
	pla			; restore macro id

	jsr assemble_macro
	bcs @ret0		; error
	lda #ASM_MACRO
	sta resulttype
	;clc
@ret0:	rts

; check if the line is a label definition
@chklabels:
	jsr is_anondef		; anonymous label (:)?
	bne @label		; not an anonymous label definition
@anonlabel:
	jsr line::incptr
	lda (zp::line),y
	jsr islineterminator	; end of line or comment?
	beq :+
	jsr util::is_whitespace	; anon label must be followed by whitespace
	beq :+
	RETURN_ERR ERR_UNEXPECTED_CHAR
:	lda zp::verify
	bne @label_done		; if verifying, don't add a label
	lda pcset		; an anonymous label needs an origin too
	bne @anonok		; (else virtualpc holds a stale address)
	RETURN_ERR ERR_NO_ORIGIN

@anonok:
	ldxy zp::virtualpc
	jsr pass1		; pass 1?
	bne @validate_anon	; if not, just validate
	CALLMAIN lbl::addanon	; add the anonymous label
	bcc @label_done
	rts			; return error (too many anonymous labels?)

@validate_anon:
	lda __asm_mode
	beq :+
	incw lbl::anon_cursor
:
	; make sure the anonymous label was correctly assigned in pass 1
	lda #$01
	CALLMAIN lbl::get_banon
	bcs :+
	cmpw zp::virtualpc
	beq @label_done
	lda #ERR_LABEL_NOT_KNOWN_PASS1
	sec			; phase error
:	rts

@label:	jsr is_label
	bcs @getopws
	jsr do_label
	bcs :-			; if error -> return

@label_done:
	jsr storedebuginfo	; store debug info for label
	bcs @ret0		; return error (debug info full)

	; move the line pointer past the label reference
	; example cases handled: "foo lda #$00", "foo:lda #$00"
@skipname:
	CALL FINAL_BANK_SYMBOLS, skip_label_name

@name_done:
	ldxy zp::line
	jsr assemble_with_ctx	; assemble the rest of the line
	jcs @ret0		; return error
	cmp #ASM_LABEL
	bne @retlabel

	; if we found another label, return error
	RETURN_ERR ERR_UNEXPECTED_CHAR

@retlabel:
	lda #ASM_LABEL		; return as LABEL (don't indent this line)
	RETURN_OK

; from here on we are either reading a comment or an operand
@getopws:
	CALL LEX_BANK, lex::eatws
	bcs @evalfailed
	jsr islineterminator_or_separator
	bne @chk_comment
	jmp @done

@chk_comment:
	cmp #';'		; are we at a comment?
	bne @parse_operand
	jmp @done		; if comment, we're done

@parse_operand:
	cmp #LEX_IMMARG
	bne :+
	inc immediate		; macro argument that includes its own '#'
	jmp @evalexpr
:	cmp #'#'
	bne @lparen		; if not '#' check for a paren (indirect)
	inc immediate		; flag operand as IMMEDIATE
	jsr line::incptr
	lda (zp::line),y	; get the next character

	; if IMMEDIATE, skip parentheses (treat as part of expression)
	jmp @evalexpr

@lparen:
	; not immediate, assume expressions are 2 bytes
	cmp #'('
	bne @evalexpr
	CALL LEX_BANK, lex::indirect
	bcs @unexpected_char	; unbalanced parens, e.g. a missing ')'
	bne @evalexpr
	inc indirect_hint	; might be dealing with indirect opcode

; all chars not part of expression have been processed, evaluate the expression
@evalexpr:
	; first check if this is an anonymous label reference
	jsr is_anonref
	bne @eval		; not anon ref -> continue
	jsr anonref
	bcc @eval_anon_done

@evalfailed:
	ldx zp::verify
	beq :+

	; did eval fail while verifying due to undefined label?
	; continue if so
	cmp #ERR_LABEL_UNDEFINED
	bne :+

	; treat as valid instruction for verification purposes
	lda #ASM_OPCODE
	RETURN_OK

:	sec
	rts			; return error

@eval:	jsr eval_expr
	bcs @evalfailed		; return error, eval failed
	skw			; skip force address size
@eval_anon_done:
	lda #$02		; force word operand for anon (relative) label

@eval_done:
	stxy operand	; save the operand to store later
	sta operandsz	; save size of the operand

	lda zp::verify
	beq @assembly_imm

	; when verifying, treat unresolved symbols as 1 byte
	lda expr::kind
	cmp #VAL_ABS
	beq @cont
	bne @force_imm	; unresolved/relocatable values still need a dummy size

@assembly_imm:
	; in pass 1, force immediate evaluations to 1 byte
	lda zp::pass
	cmp #$02
	beq @cont
@force_imm:
	lda immediate
	beq @cont
	lda #$01
	sta operandsz	; force zeropage addressing for IMMEDIATE operation

; we've evaluated the expression, now look for a right parentheses,
; ',X' or ',Y' to conclude if this is indirect or indexed addressing
@cont:	jsr line::process_ws	; .Y=0
	;ldy #$00
	lda indirect_hint	; is indirect flagged? (we saw a '(' earlier)?
	beq @index		; if not, skip to absolute

; Handle indirect hint. May be x pre-indexed, indirect or indirect:
; The expression evaluation will eat the ')' for indirect/indirect-y
; This means the only special case to look for is ",X)"
; if no indexing, or opcode is not JMP, not indirect
@rparen:
	; look for indexing or ",X"
	lda (zp::line),y	; get first char
	cmp #','		; is it a ','?
	bne @index		; if not, continue to check indexing

	jsr line::nextch	; eat any WS and get next char
	and #$df
	cmp #'x'		; is it an .X?
	bne @getindexy		; try Y indexing

@xind:	jsr line::nextch	; get next char after ",X"
	inc indexed		; inc once to flag X-indexed
	cmp #')'
	beq @finishline		; if ')', continue

@unexpected_char:
	RETURN_ERR ERR_UNEXPECTED_CHAR

@index: ldy #$00
	lda (zp::line),y
	cmp #','
	bne @getws2
	jsr line::nextch		; get next char (past any whitespace)

@getindexx:
	and #$df
	cmp #'x'
	bne @getindexy		; if not X check Y
	jsr is_ldx_stx		; check the special case of LDX y-indexed
	bcs :+			; if not LDX y-indexed continue
	; ,X is illegal for LDX/STX
	RETURN_ERR ERR_ILLEGAL_ADDRMODE

:	inc indexed	 	; inc once to flag ,X indexed
	bne @finishline		; validate nothing but a comment from here on

@getindexy:
	cmp #'y'
	bne @unexpected_char2

	inc indexed	 ; inc once for X-indexed
	jsr is_ldx_stx	 ; check LDX y-indexed
	bcc @finishline	 ; treat like ,X for encoding if LDX ,Y or STX ,Y
	inc indexed	 ; if NOT LDX y-indexed, inc twice for Y-indexed

;-------------------------------------------------------------------------------
; finish the line by checking for whitespace and/or a comment
@finishline:
	jsr line::incptr		; next char
@getws2:
	jsr line::process_ws

	; check for comment or garbage
	jsr islineterminator_or_separator
	beq @done
@unexpected_char2:
	RETURN_ERR ERR_UNEXPECTED_CHAR

;-------------------------------------------------------------------------------
; done, create the assembled result based upon the opcode, operand, and addr mode
@done:	lda resulttype
	cmp #ASM_OPCODE
	beq @chkaddrmode
	cmp #ASM_NONE
	bne @noemit	; anything else (label, etc.): done, nothing to write

	; the line had content but assembled to nothing: e.g. "$1234"
	RETURN_ERR ERR_SYNTAX_ERROR

@noemit:
	clc		; ok
@ret:	rts

@chkaddrmode:
	jsr getaddrmode
	bcs @ret	; failed to get a valid address mode for instruction

@checkjmp:
	tax
	; JMP (xxxx) has a different opcode than JMP
	lda opcode
	cmp #$40
	bne @getbbb		; if not $40, not a JMP
	lda cc			; if cc is not 00,
	bne @getbbb		; not a JMP
	lda indirect_hint	; get indirect flag
	beq @jmpabs		; if not set, this is an ABS JMP

@jmpind:
	cpx #ABS_IND	; only abs-indirect is supported for JMP (XXXX)
	jne @err
	lda #$6c
	sta opcode		; fix the opcode variable
	jne @noerr		; branch always

@jmpabs:
	cpx #ZEROPAGE
	bne :+
	ldx #ABS	; force ABS for JMP
	inc operandsz
:	cpx #ABS
	jne @err 	; only ABS supported for JMP XXXX
	lda #$4c
	sta opcode
	jne @noerr	; branch always

@getbbb:
	; get bbb bits based upon the address mode and cc
	lda cc
	cmp #CC_EXC_ID
	jeq @validate_exception
	cmp #CC_IMP_ID
	beq :+
	jmp @validate_cc

:	; check if opcode was a JSR
	lda opcode
	cmp #$20
	bne @chkbra

@jsr:	cpx #ZEROPAGE
	bne :+
	ldx #ABS	; force ABS for JMP
	inc operandsz
:	cpx #ABS
	jne @err	; only ABS supported for JSR
	jeq @noerr

@chkbra:
	; check if opcode was a branch
	and #$1f
	cmp #$10
	jne @verifyimm

@rel_branch:
	cpx #ZEROPAGE
	beq :+
	cpx #ABS
	jne @err
:
	lda __asm_mode
	beq @fixed_branch
	lda expr::kind
	cmp #VAL_ABS
	bne @deferred_branch
	lda __asm_segmentid
	cmp #SEG_ABS
	beq @fixed_branch
	; An absolute target still needs a relocated branch site.
	lda #SEG_ABS
	sta expr::segment
	lda #VAL_REL
	sta expr::kind

@deferred_branch:
	; A relocatable branch's target and site can be in different fragments
	lda expr::postproc
	jne @err
	ldy #$01
	lda operand
	jsr writeb
	jcs @opdone

	lda #$10		; PC-relative relocation: byte operand + addend
	ldy #$01
	jsr write_reloc

	jcs @opdone
	lda #$01
	sta operandsz
	lda opcode
	ldy #$00
	jsr writeb
	jcc @store_done
	rts
@fixed_branch:
	; convert operand to relative address (operand - (zp::virtualpc+2))
	lda zp::virtualpc
	clc
	adc #$02
	sta @tmp
	lda zp::virtualpc+1
	adc #$00
	sta @tmp+1

	lda operand		; LSB of operand
	sec
	sbc @tmp
	sta operand		; overwrite operand with new relative address
	tax
	lda operand+1		; MSB of operand
	sbc @tmp+1		; MSB - >PC
	beq @chkfwd		; $00xx: in range if xx < $80
	cmp #$ff		; $ffxx: in range if xx >= $80
	bne @rangeerr		; not $00xx or $ffxx: out of range

@chkbwd:
	cpx #$80
	bcs @store_offset	; -128 to -1: ok
	bcc @rangeerr		; out of range

@chkfwd:
	cpx #$80
	bcc @store_offset	; 0 to 127: ok

@rangeerr:
	jsr pass1
	beq @store_offset	; on pass 1, offset might not be correct: allow
	lda zp::verify		; while typing, virtualpc/pass are stale, so
	bne @store_offset	; the offset is meaningless: allow
	lda #ERR_BRANCH_OUT_OF_RANGE
	sec
	rts

@verifyimm:
	; remaining opcodes are single byte- implied/accumulator only
	cpx #IMPLIED
	beq @noerr
@err:	RETURN_ERR ERR_ILLEGAL_ADDRMODE

@store_offset:
	; Both site and target are absolute: write the final displacement.
	ldy #$01	; .Y = 1 (offset to operand)
	sty operandsz	; force operand size to 1 for branches
	txa		; .A = relative offset (operand)
	jsr writeb	; write the offset (no relocation)
	bcs @opdone	; if error, return

	; write the opcode for the branch
	lda opcode
	dey		; .Y=0
	jsr writeb
	bcc @store_done
	rts

@noerr:
; write the opcode
	lda opcode
	ldy #$00
	jsr writeb
	bcs @opdone

; now store the operand byte(s)
@store_value:
	lda operandsz
	beq @dbg		; if no operand, continue
	ldy #$01		; offset to operand
	cmp #$01
	beq @store_byte

@store_word:
	lda operand+1
	ldx operand
	ldy #$01		; offset to operand
	jsr writew_with_reloc
	bcs @opdone		; if unsuccessful, return err
	bcc @dbg

@store_byte:
	lda operand
	jsr writeb_with_reloc	; write the LSB
@store_done:
	bcs @opdone		; if error, return

;-------------------------------------------------------------------------------
; store debug info if enabled
@dbg:	jsr storedebuginfo
	bcs @opdone		; if error (debug info full), return

;-------------------------------------------------------------------------------
; update virtualpc and asmresult by (1 + operand size)
@updatepc:
	ldx operandsz
	inx
	txa
	jsr addpc		; add operand size + 1 to assembly pointers

	jsr is_anondef		; is line on a ':'?
	bne @checkdone		; if not, continue
@nextop:
	jsr line::incptr
	jsr assemble_with_ctx
	bcs @opdone

@checkdone:
	lda #ASM_OPCODE
	clc			; ok
@opdone:
	rts

;-------------------------------------------------------------------------------
; check that the BBB and CC combination we have is valid
@validate_cc:
	lda cc
	ora opcode
	bne @getbbb_cc

	; at this point if aaa000 and cc=00 we are dealing with a NOP
	; check the special undocumented forms of it (IMPLIED and IMMEDIATE)
	; its ZP and absolute forms encode normally
	cpx #IMPLIED
	bne :+
	lda #$ea
	sta opcode
	jmp @noerr

:	cpx #IMMEDIATE
	bne @getbbb_cc
	lda #$80
	sta opcode
	jmp @noerr

@getbbb_cc:
	ldy cc		; are CC bits 0?
	bne :+		; if so, skip
	lda bbb00,x
:	cpy #$01
	bne :+
	lda bbb01,x
:	cpy #$02
	bne :+
	lda bbb10,x
:	cpy #$03	; cc = 11 indexes the same bbb table as cc = 01
	bne :+
	lda bbb01,x

:	cmp #$ff	; check INVALID value ($ff)
	jeq @err	; if invalid, return error

	; move bbb bits to their proper location (<< 2)
	asl
	asl

	; construct opcode from (aa << 6) (bbb<<2) | (cc)
	ora cc
	ora opcode

	; finally, check for invalid instructions ("gaps" in the ISA)
	ldx #num_illegals-1
:	cmp illegal_opcodes,x
	jeq @err
	dex
	bpl :-

	; if instruction is valid, write out its opcode
	sta opcode
	jmp @noerr

;-------------------------------------------------------------------------------
; resolve an entry in the exception table (see opcode_exceptions).
; `opcode` contains the index of the mnemonic's first form and .X holds the
; address mode the operand parsed to.  A mnemonic with more than one form
; lists them consecutively with MORE set in all but the last mode byte.
@validate_exception:
	stx @tmp		; .X = address mode
@exc_retry:
	ldy opcode		; .Y = the mnemonic's first form
:	lda exception_modes,y
	and #$ff & ~MORE
	cmp @tmp
	beq @exc_found		; this form takes the mode we parsed
	lda exception_modes,y
	bpl @exc_promote	; no more forms to try
	iny
	bne :-			; branch always

@exc_promote:
	; none of the forms take a zeropage-indexed operand - every indexed
	; instruction in this table is absolute-indexed - so promote the
	; operand to 2 bytes and look again (as is done for "zp, y")
	lda @tmp
	cmp #ZEROPAGE_X
	jne @err
	lda #ABS_X
	sta @tmp
	inc operandsz
	bne @exc_retry		; branch always

@exc_found:
	lda exception_ops,y
	sta opcode
	jmp @noerr
.endproc

;*******************************************************************************
; IS_LABEL
; IN:
;  - zp::line: string to check if label
; OUT:
;  - .C: set if NOT a label
.proc is_label
	ldxy zp::line
	JUMPMAIN lbl::isvalid
.endproc

;*******************************************************************************
; DO LABEL
; State machine component
; Extracts the label from the line
; pass 1: adds the label to the symbol table
; pass 2 (if assembling to object): maps symbol to its section
; IN:
;   - zp::line: label definition
; OUT:
;   - .C: set and .A = error code on failure
do_label = __asm_do_label
.export __asm_do_label
.proc __asm_do_label
	JUMP FINAL_BANK_SYMBOLS, do_label_impl
.endproc
.pushseg
LABEL_CALLER_BANK = CUR_BANK
BANKED_SEG "LABELS", FINAL_BANK_SYMBOLS
CUR_BANK .set FINAL_BANK_SYMBOLS
;*******************************************************************************
; DO LABEL IMPLEMENTATION
; Defines or validates an address label in its source scope.
; IN:
;   - zp::line: label definition
; OUT:
;   - .C: set and .A = error code on failure
.proc do_label_impl
	lda #ASM_LABEL
	sta resulttype
	lda zp::verify
	bne @ok			; if checking syntax, don't change label scope
	ldxy zp::line
	lda zp::virtualpc
	sta zp::label_value
	lda zp::virtualpc+1
	sta zp::label_value+1

	CALL FINAL_BANK_SYMBOLS, lbl::source_scope
	bcs @ret

@cont:	lda pcset
	bne :+
	RETURN_ERR ERR_NO_ORIGIN

:	ldxy zp::line
	lda zp::pass
	cmp #$01
	bne @validate		; if not pass 1, don't add the label
	lda #$ff		; infer address mode
	JUMP FINAL_BANK_ASM, add_label

@validate:
	; pass 2: validation and symbol mapping (OBJ)
	; make sure the label's address hasn't moved since pass 1
	CALLMAIN lbl::findvalue
	bcs @ret		; label not found at all -> return err
	CALLMAIN lbl::getaddr
	cmpw zp::label_value
	bne @err		; mismatch -> return err
@ok:	RETURN_OK

@err:	lda #ERR_LABEL_NOT_KNOWN_PASS1
	sec			; phase error
@ret:	rts
.endproc
;*******************************************************************************
; SKIP LABEL NAME
; Advances past a definition name and its optional colon.
; IN:
;   - zp::line: definition text, or whitespace after an anonymous label
; OUT:
;   - zp::line: text following the name
.proc skip_label_name
@scan:	ldy #$00
	lda (zp::line),y
	beq @ret
	CALLMAIN util::is_whitespace
	beq @ret
	cmp #':'
	beq @colon
	CALLMAIN line::incptr
	jmp @scan
@colon:
	CALLMAIN line::incptr
@ret:	rts
.endproc
.popseg
CUR_BANK .set LABEL_CALLER_BANK

;*******************************************************************************
; IS ANONDEF
; Returns .Z set if zp::line points to an anonymous label definition
; OUT:
;  - .Z: Set if zp::line is on an anonymous label reference
.proc is_anondef
	ldy #$00
	lda (zp::line),y
	cmp #':'
	rts
.endproc

;*******************************************************************************
; IS ANONREF
; Returns .Z set if zp::line points to an anonymous label reference
; OUT:
;  - .Z: Set if zp::line is on an anonymous label reference
.proc is_anonref
	ldy #$00
	lda (zp::line),y
	cmp #'+'
	beq @sign
	cmp #'-'
	bne @ret

@sign:	; only more +/- may follow (e.g. "-5" is an expression)
	iny
	lda (zp::line),y
	cmp #'+'
	beq @sign
	cmp #'-'
	beq @sign
	jsr islineterminator_or_separator
	beq @ret
	jsr util::is_whitespace
@ret:	rts
.endproc

;*******************************************************************************
; ANONREF
; evaluates the anonymous reference in (line) and returns
; the address it corresponds to
; IN:
;  - zp::line points to the anonymous reference e.g. ":++"
; OUT:
;  - .XY:      the address that is referenced
;  - .A:       the size of the label
;  - .C:       set if invalid reference or on error
;  - zp::line: if there was an anonymous reference, updated to point past it
.proc anonref
	jsr pass1
	bne @pass2

@pass1:	; if pass 1, return success with dummy value
	jsr line::process_word
	lda #VAL_REL
	sta expr::kind
	lda __asm_segmentid
	sta expr::segment
	lda #$00
	sta expr::postproc
	ldxy zp::virtualpc	; TODO: dummy address
	lda #2
	RETURN_OK

@pass2:	ldy #$00
	lda (zp::line),y	; forward or backward?
	cmp #'+'
	beq @f			; if +, forward
	cmp #'-'
	bne @err		; if not -, invalid

@b:	; count the '-'s
	iny
	lda (zp::line),y
	beq @bdone
	jsr util::is_whitespace
	beq @bdone
	cmp #'-'
	beq @b
@err:	RETURN_ERR ERR_UNEXPECTED_CHAR

@bdone: tya
	clc
	adc zp::line
	sta zp::line
	bcc :+
	inc zp::line+1
:	tya
	ldxy zp::virtualpc
	JUMPMAIN lbl::get_banon

@f:	; count the '+'s
	iny
	lda (zp::line),y
	beq @fdone
	jsr util::is_whitespace
	beq @fdone
	cmp #'+'
	beq @f
	RETURN_ERR ERR_UNEXPECTED_CHAR

@fdone:	tya
	clc
	adc zp::line
	sta zp::line
	bcc :+
	inc zp::line+1
:	tya
	ldxy zp::virtualpc
	JUMPMAIN lbl::get_fanon
.endproc

;*******************************************************************************
; STOREDEBUGINFO
; Stores the current VPC to the current source line
; If debug info generation is disabled, does nothing
.proc storedebuginfo
	lda zp::verify
	bne @skip		; if verifying, nothing to store

	jsr pass1		; are we on pass 1?
	beq @skip		; if so, don't generate debug info

	lda zp::gendebuginfo
	bne @gen
@skip:	clc			; nothing to store; OK
	rts

@gen:	ldxy zp::virtualpc	; current PC (address)
	stxy r0
	ldxy __asm_linenum	; get line # to map to address
	JUMPMAIN dbgi::storeline	; map them
.endproc

;*******************************************************************************
; GETADDRMODE
; Returns the address mode according to the global assembly flags:
; immediate, indexed, and indirect.
; This may or may not be legal for the instruction, it is constructed just
; from the syntax of the user's line.
; OUT:
;  - .A: the address mode
;  - .C: clear on success, set on error
.export getaddrmode
.proc getaddrmode
	lda operandsz
	jeq @impl
	cmp #$02
	beq @abs
	cmp #$01
	beq @zp
@err:   RETURN_ERR ERR_OVERSIZED_OPERAND

;-------------------------------------------------------------------------------
@zp:	lda immediate
	bne @imm
	ldx indexed
	lda indirect_hint
	beq @zpdirect
	dex
	bmi @zpind	; indirect and not indexed -> promote to (abs)
	txa
	clc
	adc indirect_hint
	adc indirect_hint
	adc #ZEROPAGE
	RETURN_OK

@zpind:	; (zp): treat as absolute indirect (e.g. JMP ($00f0))
	inc operandsz	; increase operand size to 2 bytes
	lda #ABS_IND
	RETURN_OK

@zpdirect:
	cpx #$02	; ,Y indexed?
	bne :+
	; there is no "zp, y" indexed; force to "abs, y"
	inc operandsz	; force operand size to 2 bytes
	lda #ABS_Y	; and mode to absolute, y indexed
	RETURN_OK

:	txa
	clc
	adc #ZEROPAGE
	RETURN_OK

;-------------------------------------------------------------------------------
@abs:   lda immediate
	beq @nonimmediate
	lda expr::kind
	cmp #VAL_DIFF
	beq :+
	cmp #VAL_DEFERRED	; is expression deferred?
	beq :+			; if so, trust it will be properly sized
	cmp #VAL_ABS
	bne @oversized		; word sized immediate value -> error
	lda expr::value+2
	and operand+1
	cmp #$ff		; is operand negative (byte)?
	bne @oversized		; if not -> oversized
	bit operand
	bpl @oversized		; signed immediate range is -128..-1
:
	lda #$01		; check the deferred result's byte range at link time
	sta operandsz
	bne @imm
@nonimmediate:
	lda indirect_hint
	beq :+
	lda indexed
	beq @absind	; no indexing -> (abs)

	; if verifying or on pass 1, assume we're dealing with a zeropage
	; address even though we don't know for sure yet
	lda zp::verify
	bne @assume_zp
	jsr pass1
	bne @illegalmode ; error- indirect absolute doesn't support indexing

@assume_zp:
	lda #$01
	sta operandsz	; treat the operand as zeropage
	jmp @zp

@absind:
	lda #ABS_IND
	RETURN_OK
:	lda indexed
	clc
	adc #ABS
	RETURN_OK

@imm:	lda indirect_hint
	bne @illegalmode ; error- immediate doesn't support indirection
	lda indexed
	bne @illegalmode ; error- immediate doesn't support indexing
	lda #IMMEDIATE
	RETURN_OK

@illegalmode:
	RETURN_ERR ERR_ILLEGAL_ADDRMODE

@impl:	;lda #IMPLIED (0)
@done:	RETURN_OK

;-------------------------------------------------------------------------------
@oversized:
	lda zp::verify
	bne @range_error
	jsr pass1
	beq @done

@range_error:
	RETURN_ERR ERR_OVERSIZED_OPERAND
.endproc

;*******************************************************************************
; GETTEXT
; Parses an enquoted text string (or a string macro argument) in zp::line and
; returns it in mem::spare
; returns the length in .A ($ff if no string was found)
.proc gettext
	ldy #$00
	lda (zp::line),y
	cmp #'"'
	beq :+
	ldxy #mem::spare
	lda #MAX_LINE_LEN
	CALL FINAL_BANK_MACROS, mac::string_arg
	bcc @ret
	bcs @err

:	ldx #$00
@l0:	jsr line::incptr
	lda (zp::line),y
	beq @err		; no closing quote
	cmp #'"'
	beq @done
	sta mem::spare,x
	inx
	bne @l0

@done:	jsr line::incptr
	txa
	RETURN_OK
@err:	lda #ERR_SYNTAX_ERROR
	sec
@ret:	rts
.endproc

;*******************************************************************************
; IS OPCODE
; Checks if the value in zp::line is an opcode
; IN:
;  - zp::line: the line to parse the opcode from
; OUT:
;   - .A: if line contains an opcode, the index of it in the assembler's table
;   - .C: set if the string is not an opcode
.proc isopcode
@buff = r0
	; sanity check that input is 3 characters (index 3 is a separator)
	ldy #$03
	lda (zp::line),y
	jsr islineterminator_or_separator
	beq @search
	jsr util::is_whitespace
	bne @err

@search:
	; read the opcode from line into a buffer
	ldy #$02
@l0:	lda (zp::line),y
	and #$df		; compare mnemonic letters in either case
	sta @buff,y
	dey
	bpl @l0
	iny			; .Y = 0 (first opcode ID)

	ldx #$00
@loop:	; does opcode match?
	lda opcodes,x
	cmp @buff+0
	bne @next
	lda opcodes+1,x
	cmp @buff+1
	bne @next
	lda opcodes+2,x
	cmp @buff+2
	beq @done		; match found -> done

@next:	inx
	inx
	inx
	iny
	cpx #NUM_OPCODES*3
	bcc @loop
@err:	RETURN_ERR ERR_ILLEGAL_OPCODE

@done:	tya
	RETURN_OK
.endproc

;*******************************************************************************
; GETOPCODE
; Parses zp::line for an instruction and returns information about it if it
; is determined to be an instruction
; IN:
;  - zp::line: the line to parse the opcode from
; OUT:
;  - .A: ASM_OPCODE (on success) else error
;  - .X: the opcode's ID
;  - .C: set if (line) is not an opcode
;  - cc: updated with the cc part of the opcode
.proc getopcode
	lda #$00
	sta cc

	; check if (zp::line) is an opcode and get its index if it is
	jsr isopcode
	bcs @ret

	; look up cc bits for this opcode (.A = index of opcode)
	cmp #CC_01
	bcc @setcc
	inc cc
	cmp #CC_10
	bcc @setcc
	inc cc
	cmp #CC_IMP
	bcc @setcc
	cmp #CC_11
	bcs @undocumented

; branches, JSR and the implied single-byte instructions don't follow the
; aaabbbcc encoding; look their opcode up in a table
	ldx #CC_IMP_ID
	stx cc
	sec
	sbc #CC_IMP
	tax
	lda opcodetab,x
	tax
	jmp @return

;-------------------------------------------------------------------------------
@undocumented:
	cmp #CC_EXC
	bcs @exception

; the cc = 11 block encodes normally (the entry's position within the block is
; also its aaa value)
	ldx #$03		; the real cc bits
	stx cc
	sec
	sbc #CC_11
	bcs @setcc		; branch always (.C is set by the SBC)

;-------------------------------------------------------------------------------
@exception:
; opcode depends on the address mode, which hasn't been parsed yet
; save the table index and resolve it in @validate_exception once it has been.
	ldx #CC_EXC_ID
	stx cc
	sec
	sbc #CC_EXC
	tax
	jmp @return

@setcc:	asl
	asl
	asl
	asl
	asl
	tax

@return:
	; update line ptr and return
	lda zp::line
	clc
	adc #$03
	sta zp::line
	bcc :+
	inc zp::line+1
:	RETURN_OK

@ret:	rts
.endproc

;*******************************************************************************
; IS_DIRECTIVE
; Checks if the contents of (zp::line) represent a directive
; OUT:
;   - .C: set if (zp::line) is not a directive
.proc is_directive
	ldy #$00
	lda (zp::line),y
	cmp #'.'
	bne @no
@yes:	clc			; zp::line is a directive
	rts
@no:	sec			; not a directive
	rts
.endproc

;*******************************************************************************
; GETDIRECTIVE
; Returns the handler and ID for the directive in (zp::line)
; OUT:
;  - .A:  the ID of the directive (if one is found)
;  - .XY: the address of the directive's handler
;  - .C:  set if the contents of zp::line is not a valid directive
.proc getdirective
@cnt=r2
	ldx #$00
	stx @cnt
@l0:	ldy #$01
@l1:	lda directives,x
	beq @found
	lda (zp::line),y
	and #$df
	cmp directives,x
	bne @next
	inx
	iny
	bne @l1

@next:	inc @cnt		; move to next directive

	; every name in the fixed table has a terminator
@l2:	inx
	lda directives-1,x
	bne @l2

	cpx #directives_len			; end of the table?
	bcc @l0					; if not, check next directive
@invalid:
	RETURN_ERR ERR_INVALID_DIRECTIVE

@found: ; make sure there are no trailing characters
	lda (zp::line),y
	beq :+
	jsr util::is_whitespace
	bne @next		; trailing char -> continue

:	; check flags for directive restrictions during capture/expansion
	lda __asm_control_flags
	and #ASM_CTRL_MONITOR_DIRECTIVES
	beq @allowed		; no directive restriction
	lda zp::verify
	bne @allowed		; if just verifying -> also allow all directives

	; check if directive is legal within the monitor
	lda @cnt
	cmp #NUM_MONITOR_DIRECTIVES
	bcs @invalid

@allowed:
	; move the line pointer to after the directive
	tya
	clc
	adc zp::line
	sta zp::line
	bcc :+
	inc zp::line+1
:	jsr line::process_ws

	ldx @cnt
	ldy directive_vectorshi,x
	lda directive_vectorslo,x
	tax
	lda @cnt		; get the ID of the directive
	RETURN_OK
.endproc

;*******************************************************************************
; WORD TYPE
; Classify the first WORD while editing. Directive operands may be incomplete.
; Reuse validation to distinguish labels from opcodes and defined macros.
; Used for formatting (autoindentation of the line)
; IN:
;  - zp::line:   zero-terminated word
;  - zp::verify: nonzero (validation only)
; OUT:
;  - .A: ASM_* type on success, error code on failure
;  - .C: set if the word cannot be validated
.proc word_type
	jsr is_directive
	bcc @directive
	jmp assemble

@directive:
	jsr getdirective
	bcs @done
	cmp #DIRECTIVE_ORG
	beq @org
	lda #ASM_DIRECTIVE
	RETURN_OK
@org:	lda #ASM_ORG
	clc
@done:	rts
.endproc

;*******************************************************************************
; HANDLE REPEAT
; Closes, replays, and releases the repeat block ending at .endrep
; IN:
;   - zp::verify: !0 to check syntax without executing the block
; OUT:
;   - .A: error code on failure
;   - .C: set on failure
.proc handle_repeat
	lda zp::verify
	beq :+
	lda #ASM_DIRECTIVE
	RETURN_OK

:	; close the context
	lda #CTX_REPEAT
	jsr ctx::end
	bcs @ret

	lda __asm_control_flags
	;clc
	bmi @ret		; if ASM_CTRL_NOEXPAND_REPEAT, don't expand .REP

	; playback the stored .REP context
	jsr replay_repeat

	; release the .REP context
	php
	pha
	jsr release_repeat
	pla
	plp
@ret:	rts
.endproc

;*******************************************************************************
; REPLAY REPEAT
; Executes a closed repeat.
; IN:
;   - zp::ctx: closed repeat context to replay
; OUT:
;   - .A: error code on failure
;   - .C: set on failure
.proc replay_repeat
@itername=$100
	; init iterator to 0
	lda #$00
	sta zp::ctx+repctx::iter
	sta zp::ctx+repctx::iter+1
	jsr ctx::rewind

	iszero zp::ctx+repctx::iter_end
	beq @done

;-------------------------------------------------------------------------------
; update the iterator symbol, including iteration zero on every replay
@l0:	jsr ctx::rewind

	lda zp::ctx+repctx::numparams	; was an iterator given?
	beq @l1				; if not, just assemble the lines

	lda zp::ctx+repctx::iter
	sta zp::label_value
	lda zp::ctx+repctx::iter+1
	sta zp::label_value+1

	; (re)load the iterator name from the context.  $100 is a shared
	; scratch buffer so the name must be refreshed on every iteration
	ldxy #@itername
	jsr ctx::getparams

	ldxy #@itername
	lda #SEG_ABS
	sta zp::label_segmentid
	lda #$01		; define label as 16-bit (ABSOLUTE)
	sta zp::label_mode

	CALLMAIN lbl::set
	bcs @ret

;-------------------------------------------------------------------------------
; assemble all lines for the iteration
; each line sets asm::linenum to the source line it was captured from
@l1:	jsr ctx::getrecord	; get a line to assemble
	bcs @ret
	cmp #$00
	beq @next		; if at the end, continue to next iteration

	jsr assemble_tokens
	bcc @l1			; ok -> repeat
@ret:	rts

@next:	; increment iterator and repeat if more iterations left
	incw zp::ctx+repctx::iter
	ldxy zp::ctx+repctx::iter
	cmpw zp::ctx+repctx::iter_end
	bne @l0

@done:	RETURN_OK
.endproc

;*******************************************************************************
; RELEASE REPEAT
; Releases a repeat context.
; IN:
;   - zp::ctx: context to release
; OUT:
;   - .A: error code on failure
;   - .C: set if no context is active
.proc release_repeat
	jsr ctx::pop
	bcs @ret

	lda ctx::active
	bne :+
	CALLMAIN lbl::popscope	; all contexts popped, pop the scope
:	clc
@ret:	rts
.endproc

;*******************************************************************************
; HANDLE CTX
; If a context is active, copies the contents of the asmbuffer to it
; OUT:
;  - .Z: set if the line was handled by this handler
;  - .C: set on error
.proc handle_ctx
	lda zp::verify
	bne @ok

	lda ctx::active
	beq @ok		; no contexts -> continue

	ldxy #asmbuffer

	; check if the active context is "open" or "closed"
	; open:   write to context
	; closed: write to parent context (nested, parent capturing) OR
	;         return for assembler to handle
	cmp #$02		; activectx < 2?
	bcc @toplevel		; if yes, we're using first context (top)

@nested:
	lda ctx::open		; is context open?
	bne @write_ctx		; if yes, write it to the context buffer
	lda zp::ctx+repctx::type
	bpl @ok			; parent isn't capturing -> assemble it

;-------------------------------------------------------------------------------
; context is closed, replace the iterator with its value and write the line
; to the parent context's buffer
	jsr ctx::write_parent
	jmp @ctx_done

@toplevel:
	lda ctx::open
	beq @ok		; no context open -> continue

@write_ctx:
	jsr ctx::write	; copy the line to the context

@ctx_done:
	bcs @done
	lda #$00	; flag that the context was handled
	skw
@ok:	lda #$01	; flag context NOT handled
	clc		; no error
@done:	rts
.endproc

;*******************************************************************************
; DEFINEBYTE
; Defines 0 or more bytes and stores them in (asmresult)
; OUT:
;  - .A: ASM_DIRECTIVE on success, error code on failure
;  - .C: set if a value could not be parsed or written
.proc definebyte
	jsr line::process_ws
	jsr eval_expr
	bcs @notval
	lda expr::kind
	cmp #VAL_DIFF
	beq @ok		; the final byte range is checked by the linker
	lda expr::postproc
	bne @ok		; byte selection is applied after adding fragment base
	cpy #$00
	beq @ok
	RETURN_ERR ERR_OVERSIZED_OPERAND

@notval:
	pha				; save parse error
	jsr gettext			; quoted text or a string macro arg
	bcc :+
	pla				; restore expression parse error
	sec
	rts
:	tax
	pla
	txa
	jmp @gottext

@ok:	; store the extracted value
	ldy #$00
	txa
	jsr writeb_with_reloc
	bcs @ret
	jsr incpc
	jmp @commaorws

@text:	jsr gettext
	bcs @err

@gottext:
	; store extracted text
	tay
	tax
	beq @done
	dex
	dey
:	lda mem::spare,y
	jsr writeb
	bcs @ret
	dey
	bpl :-

	; update program pointers
	inx
	txa
	jsr addpc

@commaorws:
	; process rest of line (more bytes or terminator)
	ldy #$00
	lda (zp::line),y
	beq @done
	cmp #';'		; comment?
	beq @done
	jsr line::incptr
	cmp #','
	beq definebyte
	jsr util::is_whitespace
	beq @commaorws

	; unexpected character
@err:	RETURN_ERR ERR_SYNTAX_ERROR
@done:	lda #ASM_DIRECTIVE
	clc
@ret:	rts
.endproc

;*******************************************************************************
; DEFINEFLOAT
; Defines one or more floating point values and stores them, in the BASIC ROM's
; 5-byte packed format, at (asmresult).
; Integer expressions are promoted (".df 1" = ".df 1.0")
; OUT:
;  - .A: ASM_DIRECTIVE on success, error code on failure
;  - .C: set if a value could not be parsed
.proc definefloat
	JUMP FINAL_BANK_FP, definefloat_impl
.endproc

.pushseg
FP_CALLER_BANK .set CUR_BANK
.segment "FP"
CUR_BANK .set FINAL_BANK_FP

;-------------------------------------------------------------------------------
.proc definefloat_impl
@i=r4
	CALLMAIN line::process_ws
	jsr expr::eval_float
	bcs @ret

	; write the packed value a byte at a time
	lda #$00
	sta @i
@l0:	ldx @i
	lda expr::floatval,x
	ldy #$00
	CALL FINAL_BANK_ASM, writeb
	bcs @ret
	CALL FINAL_BANK_ASM, incpc
	inc @i
	lda @i
	cmp #FP_SIZE
	bcc @l0

@commaorws:
	; process rest of line (more values or terminator)
	ldy #$00
	lda (zp::line),y
	beq @done
	cmp #';'		; comment?
	beq @done
	CALLMAIN line::incptr
	cmp #','
	beq definefloat_impl
	CALLMAIN util::is_whitespace
	beq @commaorws

	; unexpected character
	RETURN_ERR ERR_SYNTAX_ERROR

@done:	lda #ASM_DIRECTIVE
	clc
@ret:	rts
.endproc

.popseg
CUR_BANK .set FP_CALLER_BANK

;*******************************************************************************
; DEFINEWORD
; Parses zp::line for a word value and stores it to zp::asmresult if possible.
; OUT:
;  - .A: ASM_DIRECTIVE on success, error code on failure
;  - .C: set if a word could not be parsed
.proc defineword
	jsr line::process_ws
	jsr eval_expr
	bcs @ret

	; store the extracted value
	tya				; .A=MSB
	ldy #$00
	jsr writew_with_reloc
	bcs @ret			; return err

	lda #$02
	jsr addpc

@commaorws:
	ldy #$00
	lda (zp::line),y
	beq @done
	cmp #';'
	beq @done
	jsr line::incptr
	cmp #','
	beq defineword
	jsr util::is_whitespace
	beq @commaorws
	; unexpected character
@err:	RETURN_ERR ERR_SYNTAX_ERROR
@done:	lda #ASM_DIRECTIVE
	clc
@ret:	rts
.endproc

;*******************************************************************************
; DIRECTIVE RES
; Reserves the defined number of bytes, with an optional constant byte fill
; IN:
;   - zp::line: count expression or full-address-space literal, optional fill
; OUT:
;   - .A: ASM_DIRECTIVE on success, error code on failure
;   - .C: set on error
.proc directive_res
@cnt=r0
@fill=r2
	jsr line::process_ws
	CALL FINAL_BANK_CTX, reserve_operands
	bcs @err
	sta @fill
	stxy @cnt
	lda zp::verify
	bne @done		; syntax is enough while editing; values may be stale

@loop:	iszero @cnt
	beq @done
	lda @fill
	ldy #$00
	jsr writeb
	bcs @err
	jsr incpc
	decw @cnt
	jmp @loop

@done:	lda #ASM_DIRECTIVE
	RETURN_OK
@err:	rts
.endproc

;*******************************************************************************
; IMPORTZP
; Imports the label following this directive as a zeropage label reference
; e.g. `IMPORT LABEL`
; The label is assumed to be in the zeropage ($00-$ff) address range.
; The actual resolution of the label will happen when the object code is linked
.proc importzp
	lda #$00		; ZP

	skw
	; fall through to import
.endproc

;*******************************************************************************
; IMPORT
; Imports the label following this directive
; e.g. `IMPORT LABEL`
; The label is assumed to be in the absolute ($100-$ffff) address range.
; The actual resolution of the label will happen when the object code is linked
.proc import
	lda #$01			; ABS
	sta zp::label_mode

	lda zp::verify
	bne @skip		; don't record imports when verifying

	jsr pass1
	beq :+
@skip:	lda #ASM_DIRECTIVE
	RETURN_OK			; imports are handled in pass 1

:	ldxy zp::line
	JUMP FINAL_BANK_LINKER, obj::add_import
.endproc

;*******************************************************************************
; EXPORT
; Exports the label following this directive
; e.g. `EXPORT LABEL`
.proc export
	lda zp::verify
	bne @skip		; don't record exports when verifying

	jsr pass1
	bne :+
@skip:	lda #ASM_DIRECTIVE
	RETURN_OK		; exports are done in pass 2

:	; if producing an object file, add to its EXPORTs
	ldxy zp::line
	JUMP FINAL_BANK_LINKER, obj::add_export
.endproc

; Segment stack handlers run with the other directive helpers (context bank).
directive_pushseg: JUMP FINAL_BANK_CTX, push_segment
directive_popseg:  JUMP FINAL_BANK_CTX, pop_segment

; .LOCAL and .SET are handled by the macro code
directive_local:   JUMP FINAL_BANK_MACROS, mac::local
directive_set:     JUMP FINAL_BANK_MACROS, mac::set

; Lexical directives run in the symbol bank.
directive_scope:
	lda #$00
	skw
directive_proc:
	lda #$01
	JUMP FINAL_BANK_SYMBOLS, lbl::namespace_open
directive_endscope:
	lda #$00
	skw
directive_endproc:
	lda #$01
	JUMP FINAL_BANK_SYMBOLS, lbl::namespace_close

;*******************************************************************************
; DIRECTIVE BSS ZP
; Handles the `.BSSZP` directive
; This directive is only valid when assembling to object. It creates a new
; SECTION in the object file, closing the current one (if one exists)
.proc directive_bsszp
	lda #TYPE_BSSZP
	skw
	; fall through to directive_seg
.endproc

;*******************************************************************************
; DIRECTIVE BSS
; Handles the `.BSS` directive
; This directive is only valid when assembling to object. It creates a new
; SECTION in the object file, closing the current one (if one exists)
.proc directive_bss
	lda #TYPE_BSS
	skw
	; fall through to directive_seg
.endproc

;*******************************************************************************
; DIRECTIVE SEG ZP
; Handles the `.SEGZP` directive
; This directive is only valid when assembling to object. It creates a new
; SECTION in the object file, closing the current one (if one exists)
; The section created must be placed into the zeropage by the linker
.proc directive_segzp
	lda #TYPE_SEGZP
	skw
	; fall through to directive_seg
.endproc

;*******************************************************************************
; DIRECTIVE SEG
; Handles the `.SEG` directive
; This directive is only valid when assembling to object. It creates a new
; SECTION in the object file, closing the current one (if one exists)
.proc directive_seg
@name=$100
	lda #TYPE_SEG		; absolute addressing
	sta __asm_segtype

	; get the name of the segment
	jsr util::parse_enquoted_line
	bcc @add

	pha
	ldxy #@name
	lda #MAX_LINE_LEN
	CALL FINAL_BANK_MACROS, mac::string_arg
	bcs :+
	pla
	jmp @add
:	pla
	sec
	rts		; error

@add:	; if verifying, the name is validated; skip all side effects
	lda zp::verify
	beq select_segment
	lda #ASM_DIRECTIVE
	RETURN_OK
.endproc

;*******************************************************************************
; SELECT SEGMENT
; Closes the active section and resumes a named segment, recording debug blocks.
; IN:
;   - $100: segment name
;   - __asm_segtype: segment type
; OUT:
;   - .A: ASM_DIRECTIVE on success, error code on failure
;   - .C: set on section or debug block failure
.proc select_segment
	ldxy __asm_linenum
	stxy dbgi::srcline

	; end the current BLOCK of debug info (if one is open)
	lda zp::gendebuginfo	; only touch debug info when generating it
	beq @nodbgi		; (e.g. NOT from the monitor's assembler)
	jsr pass1
	beq @nodbgi		; only end block in pass 2
	ldxy zp::virtualpc	; current address in the active SEGMENT
	CALLMAIN dbgi::endblock	; end the current block

@nodbgi:
	lda #$01
	sta pcset	; mark PC set (linker will take care of setting it)

	; close the current section (if any)
	CALLMAIN obj::close_section

	; create a new SECTION for the parsed SEGMENT name
	lda __asm_segtype
	CALL FINAL_BANK_LINKER, obj::add_section
	bcs @err		; propagate error (e.g. too many segments)

	; set PC to base of this SECTION (0 if new, or where we left off
	; if not) so that labels will be relative to the SEGMENT
	stxy zp::virtualpc

	sta __asm_segmentid		; set SEGMENT id

	; if pass 2 (and generating debug info), create new block
	lda zp::gendebuginfo
	beq @done
	jsr pass1
	beq @done

	lda __asm_segmentid
	CALLMAIN dbgi::set_seg_id	; set segment ID for debug info

	; create a new BLOCK of debug info at zp::virtualpc
	ldxy zp::virtualpc
	CALLMAIN dbgi::newblock	; start new block for the new SEGMENT
	bcs @err

@done:	lda #ASM_DIRECTIVE
	RETURN_OK
@err:	rts
.endproc

;*******************************************************************************
; INCBINFILE
; Includes the enquoted binary file
; The contents of the file are inserted directly as binary values at the
; current assembly address.
.proc incbinfile
@filename=$100
@offset=r0
@size=r0
@size_specified=r2
@errcode=r3
	lda zp::verify
	beq @cont

	; don't include a file when verifying
	lda #ASM_DIRECTIVE
	clc			; ok
@ret0:	rts

@cont:	ldxy #@filename
	stxy r0
	ldxy zp::line
	CALL FINAL_BANK_MACROS, mac::filename
	bcs @ret0
	stxy zp::line
	jsr line::incptr

	ldxy #@filename
	jsr file::exists
	bcc @exists
@erropen:
	RETURN_ERR ERR_FAILED_OPEN_INCLUDE

@exists:
	ldxy #@filename
	jsr file::open_r
	bcs @erropen
	pha		; save file handle
	tax
	jsr krn::chkin	; CHKIN (use file as input)

	lda #$00
	sta @size_specified

	; look for the optional offset parameter
	jsr line::process_ws
	;lda (zp::line),y
	beq @l0			; end of line -> continue
	cmp #';'
	beq @l0			; comment (';') -> continue

	cmp #','
	bne @badchar		; unexpected character
	jsr line::incptr
	jsr eval_expr
	bcs @err
	stxy @offset

	; read @offset many bytes and throw them away
@skip:	iszero @offset
	beq @sizeparam
	jsr file::readb
	bcs @err
	decw @offset
	jmp @skip

	; get the optional size parameter
@sizeparam:
	jsr line::process_ws
	;lda (zp::line),y
	beq @l0			; end of line -> continue
	cmp #';'
	beq @l0			; comment (';') -> continue
	cmp #','
	bne @badchar		; unexpected character
	jsr line::incptr
	jsr eval_expr
	bcs @err
	stxy @size
	iszero @size
	beq @eof		; if size is 0, we're done
	inc @size_specified

@l0:	; read the binary file contents byte-by-byte
	jsr file::readb
	bcs @err
	ldy file::eof
	bne @eof		; loop until EOF

	;ldy #$00
	jsr writeb		; write the byte
	bcs @err
	jsr incpc
	lda @size_specified
	beq @l0

	; if a size was given, decrement the counter and loop if !0
	decw @size
	iszero @size
	bne @l0
	beq @eof		; branch always

@badchar:
	lda #ERR_UNEXPECTED_CHAR
	sec
	bcs @err		; branch always

@eof:	clc			; return without err
@err:	sta @errcode		; save the error code (if any)
	pla			; restore file handle
	php			; save success status flag
	jsr file::close		; cleanup (close the file)
	plp			; restore success flag
	lda #ASM_DIRECTIVE	; format type (if no error)
	bcc @ret
	lda @errcode		; error: return the error code
@ret:	rts
.endproc

;*******************************************************************************
; INCLUDEFILE
; Include file assembles the contents of the given file.
;
; Also generates debug info; the debug info generated will depend on the pass
; Pass 1:
;  Gets the number of lines/segments in the file
; Pass 2:
;  Stores the corresponding lines for addresses of assembled code
.proc includefile
@filename=$100
	CALL FINAL_BANK_MACROS, mac::filename
	bcs :+				; -> rts (failed to parse filename)

	ldxy #@filename

; entry point for assembling a given file
include_entry:
@fname=rc
@readfile:
	stxy @fname

	lda zp::verify
	beq @inc
	lda #ASM_DIRECTIVE	; format type
	clc			; don't include a file when verifying
:	rts

@inc:	lda edit::sigint	; check if user wants out
	beq :+
	lda #$00
	RETURN_OK

:	; log the name of the file being assembled
	ldxy @fname
	jsr log::out

	; save the current debug file ID and line number
	lda dbgi::file
	pha
	lda __asm_linenum
	pha
	lda __asm_linenum+1
	pha

	ldxy @fname
	jsr file::exists
	bcc :+
	lda #ERR_FAILED_OPEN_INCLUDE
@reterr:
	tax			; save error code
	pla
	sta __asm_linenum+1	; restore the line number (MSB)
	pla
	sta __asm_linenum	; restore the line number (LSB)
	pla
	sta dbgi::file		; restore the debug file ID
	txa			; restore error code
	sec
	rts

@reterr_pop:
	dec includesp		; drop this file from the include stack
	jmp @reterr

:	; add the filename to debug info (if it isn't yet), reset line number
	; and finally create a new block of debug information.
	ldxy @fname
	CALLMAIN dbgi::setfile
	bcs @reterr		; propagate error (e.g. too many files)

	; add this file to the include stack (fails if it's already in it)
	jsr push_include
	bcs @reterr		; every exit below here unwinds through @close

	ldxy #1
	stxy dbgi::srcline
	stxy __asm_linenum

	lda zp::gendebuginfo	; only touch debug info when generating it
	beq @open
	jsr pass1
	beq @open		; only create new block in pass 2

	; end current file's block and start a new one at the current address
	lda pcset
	beq @open
	ldxy zp::virtualpc	; current address
	CALLMAIN dbgi::endblock	; end the current block
	ldxy zp::virtualpc	; current address
	CALLMAIN dbgi::newblock	; start new block for included file
	bcs @reterr_pop		; propagate error (e.g. debug info full)

@open:	ldxy @fname
	jsr file::open_r	; open the file we are including
	bcs @reterr_pop

	pha			; save id of the file we're working on
	sta zp::file
	CALLMAIN edit::assembly_file

; read a line from file
@doline:
	lda edit::sigint
	jne @close		; unwind every active include
	ldxy #mem::spare
	lda zp::file
	jsr file::getline	; read a line from the file
	bcc @asm
	ldx file::eof
	bne @close		; at end of file -> done
	jsr errlog::log		; log the read error
	bcc :+
	sta includeabort	; fatal/at limit: stop assembling everything
:	jmp @close		; and stop assembling this file

; assemble the line
@asm:	lda edit::sigint	; check if user signaled to abort assembly
	bne @close		; if they did, cleanup and quit
	ldxy #mem::spare
	lda zp::file
	pha
	lda file::lines_read	; save the # of physical lines this getline read;
	pha			; a nested .INC clobbers the global (as with eof)
	lda file::eof		; save OUR file's EOF state: a nested .INC or
	pha			; .INCBIN in this line clobbers the global

	lda #FINAL_BANK_MAIN	; any bank that is valid (low mem is used)
	jsr tokenize
	bcc @ok
	jsr errlog::log		; log the error (.C stays set if fatal/too many)
	bcc @ok
	sta includeabort	; fatal/at limit: stop assembling everything
				; (.C is still set, so @ok falls out to @close)

@ok:	pla			; restore our EOF state
	sta file::eof
	pla			; restore our physical line count
	sta file::lines_read
	pla			; restore the file ID we included from
	sta zp::file		; and temporarily store it
	bcs @close

@next:	; advance the line number by the # of physical lines the getline
	; consumed (>1 when line-continuation markers joined lines)
	lda file::lines_read
	clc
	adc __asm_linenum
	sta __asm_linenum
	bcc :+
	inc __asm_linenum+1
:	lda file::eof		; EOF?
	beq @doline		; repeat til we are

@close: dec includesp		; this file is no longer on the include stack
	pla			; get the file ID for the include file to close
	jsr file::close		; close the file

	pla
	sta __asm_linenum+1	; restore the line number (MSB)
	pla
	sta __asm_linenum	; restore the line number (LSB)

	pla			; restore debug file ID
	sta dbgi::file
	CALLMAIN edit::assembly_file

	lda zp::gendebuginfo	; only touch debug info when generating it
	beq @done
	jsr pass1
	beq @done		; if not pass 2, don't mess with debug info

	; create new block in file we included from (if PC is set)
	lda pcset
	beq @done
	ldxy __asm_linenum
	stxy dbgi::srcline	; resume at the line of the .INC itself
	ldxy zp::virtualpc
	CALLMAIN dbgi::endblock	; end the block for the included file
	ldxy zp::virtualpc
	CALLMAIN dbgi::newblock	; start a new block in original file
	bcs @err
@done:
	lda includeabort	; did a fatal error / the error limit stop us?
	bne @abort		; if so, don't keep assembling the including file
	RETURN_OK		; (.A is the 0 we just loaded)
@abort:	sec			; return the code that ended assembly
	rts
@err:	rts
.endproc

;*******************************************************************************
; DEFINEORG
; Hanldes the .ORG directive.
; Parses an expression for a value and sets the asmresult and virtualpc
; addresses to it
; e.g.: `.ORG $1000` or `ORG $1000+LABEL`
.proc defineorg
	jsr line::process_ws
	jsr eval_expr
	jcs @ret		; error

	; if verifying, the expression is validated; skip all side effects
	lda zp::verify
	beq @doorg
	lda #ASM_ORG
	RETURN_OK

@doorg:	jsr require_const	; the origin must not vary between passes
	jcs @ret

	; if generating debug info (pass 2), end the current block (if any)
	lda zp::gendebuginfo
	beq @setpc
	jsr pass1
	beq @setpc		; only end block in pass 2
	txa			; save the new origin (LSB)
	pha
	tya			; save the new origin (MSB)
	pha
	ldxy zp::virtualpc	; the address reached before this .ORG
	CALLMAIN dbgi::endblock	; end the current block
	pla			; restore the new origin (MSB)
	tay
	pla			; restore the new origin (LSB)
	tax

@setpc:	stxy zp::asmresult
	stxy zp::virtualpc
	lda pcset
	bne @chkorg

	; The first origin sets the base; emitted bytes establish TOP.
	inc pcset
	stxy origin
	bne @done		; branch always

@chkorg:
	; check if new PC is lower than current base origin
	cpy origin+1
	beq :+			; check LSB
	bcs @done
	bcc @set
:	cpx origin
	bcs @done
@set:	stxy origin

@done:	; set the segment type for this .ORG region
	ldx #TYPE_SEGZP		; assume zeropage
	tya			; .Y (new origin MSB) == 0?
	beq :+			; if so -> ZP type
	ldx #TYPE_ABS		; absolute
:	stx __asm_segtype	; set segment mode

	; close the current section (if any)
	CALLMAIN obj::close_section

	lda #$00
	sta $100		; name for this segment is null (empty)

	; set segment to ABSOLUTE (we know the exact address of all labels
	; declared within a .ORG "section")
	lda #SEG_ABS
	sta __asm_segmentid

	; create a new SECTION for the parsed SEGMENT name
	CALL FINAL_BANK_LINKER, obj::add_section
	bcs @ret		; propagate error (e.g. too many segments)

	; if generating debug info (pass 2), create the new block at the new
	; origin.
	lda zp::gendebuginfo
	beq @ok
	jsr pass1
	beq @ok			; only create a block in pass 2

	ldxy __asm_linenum
	stxy dbgi::srcline
	lda #SEG_ABS
	CALLMAIN dbgi::set_seg_id	; .ORG blocks are absolute (never relocated)
	ldxy zp::virtualpc
	CALLMAIN dbgi::newblock	; create a block for the new origin
	bcs @ret

@ok:	lda #ASM_ORG
	clc			; ok
@ret:	rts
.endproc

;*******************************************************************************
; SET PC
; Sets the address to assemble at next time tokenize is called.
; This is only useful in the context of assembling a line directly to
; memory.  It should not be used when assembling a file/buffer
; IN:
;   - .XY: the address to assemble the next instruction to
.proc set_pc
	stxy zp::asmresult
	stxy zp::virtualpc
	lda #$01
	sta pcset
	rts
.endproc

;*******************************************************************************
; DIRECTIVE DRIVE
; Handles the .DRIVE directive, which starts the drive address space
; OUT:
;   - .A: ASM_DIRECTIVE or error code
;   - .C: set on error
.proc directive_drive
	lda #$00
	.byte $2c		; skip .ENDDRIVE's LDA

	; fall through to directive_enddrive's JUMP
.endproc

;*******************************************************************************
; DIRECTIVE ENDDRIVE
; Handles the .ENDDRIVE directive, which ends the drive address space.
; DIRECTIVE_DRIVE skips the LDA below to share the JUMP
; OUT:
;   - .A: ASM_DIRECTIVE or error code
;   - .C: set on error
.proc directive_enddrive
	lda #$01
	JUMP FINAL_BANK_DEBUG, dbgi::directive
.endproc

;*******************************************************************************
; DEFINE_PSUEDO_ORG
; Hanldes the .RORG directive.
; Parses an expression for a value and sets the virtualpc  address to it.
; Note that the physical assembly target (asmresult) is unaffected.
; e.g.: `.RORG $1000` or `RORG $1000+LABEL`
.proc define_psuedo_org
	; .RORG addresses are runtime-absolute, so .RORG is only valid in an
	; absolute (.ORG) context: not in a relocatable SEGMENT and not before
	; an origin has been set.
	; if verifying, the segment state is stale - skip this validation
	lda zp::verify
	bne @absok
	lda __asm_segmentid
	cmp #SEG_ABS
	beq @absok
	RETURN_ERR ERR_RORG_NOT_ABSOLUTE

@absok:	jsr line::process_ws
	jsr eval_expr
	bcs @ret		; error

	; if verifying, the expression is validated; skip all side effects
	lda zp::verify
	beq @dorg
	lda #ASM_DIRECTIVE
	RETURN_OK

@dorg:	jsr require_const	; the origin must not vary between passes
	bcs @ret

	; if generating debug info (pass 2), end the current block (if any) at
	; the current address
	lda zp::gendebuginfo
	beq @setpc
	jsr pass1
	beq @setpc		; only split blocks in pass 2
	txa			; save the new origin (LSB)
	pha
	tya			; save the new origin (MSB)
	pha
	ldxy zp::virtualpc	; the address reached before this .RORG
	CALLMAIN dbgi::endblock	; end the current block
	pla			; restore the new origin (MSB)
	tay
	pla			; restore the new origin (LSB)
	tax

@setpc:
	; TODO: require expression to resolve in pass 1
	stxy zp::virtualpc

	; if generating debug info (pass 2), create a new block at the new
	; origin.  The block is marked SEG_ABS: .RORG addresses are runtime-
	; absolute, so the loader must not relocate them by any SEGMENT base.
	lda zp::gendebuginfo
	beq @ok
	jsr pass1
	beq @ok			; only create a block in pass 2

	ldxy __asm_linenum
	stxy dbgi::srcline
	lda #SEG_ABS
	CALLMAIN dbgi::set_seg_id	; .RORG blocks are absolute (never relocated)
	ldxy zp::virtualpc	; the new (runtime) origin
	JUMPMAIN dbgi::newblock	; create a block

@ok:	clc			; ok
@ret:	rts
.endproc

;*******************************************************************************
; REPEAT
; generates assembly for the parameterized code between this directive
; and the lines that follow until '.endrep'
; EXAMPLE:
;   .rep 10,I
;       asl
;   .endrep
;   will produce 10 'asl's
.proc repeat
@buff=r0
	lda zp::verify
	bne @done		; don't handle when NOT verifying

	; if there are no open contexts, start a non-renderable scope
	ldy ctx::active
	bne :+
	sty @buff+1		; 0
	iny			; 1
	sty @buff		; 1
	dey			; 0
	ldx #@buff
	CALLMAIN lbl::setscope	; set scope to a binary (unrenderable) prefix
	bcs @err

:	lda #CTX_REPEAT
	jsr ctx::push		; push a new context
	bcs @err		; too many contexts

	jsr eval_expr  	; get the number of times to repeat the code
	bcs @errzero		; error evaluating # of reps expression
	jsr require_const	; the count must not vary between passes
	bcs @errzero

@ok:	stxy zp::ctx+repctx::iter_end	; set number of iterations
	jsr line::process_ws		; .Y=0
	;ldy #$00
	;lda (zp::line),y

	; initialize iterator (number of repititons)
	sty zp::ctx+repctx::iter
	sty zp::ctx+repctx::iter+1
	sty zp::label_value
	sty zp::label_value+1

	cmp #','
	beq @getparam
	jsr islineterminator
	beq @done		; no iterator given (allowed)
	lda #ERR_UNEXPECTED_CHAR ; comma must follow the # of reps
	bne @errzero		; branch always

@getparam:
	; get the name of the iterator
	jsr line::incptr
@saveparam:
	ldxy zp::line
	jsr ctx::addparam
	bcs @errzero		; error adding parameter
	ldxy zp::line

	; define the label for the iterator as a constant with value 0
	lda #SEG_ABS
	sta zp::label_segmentid
	lda #$01		; define label as 16-bit (ABSOLUTE)
	sta zp::label_mode
	CALLMAIN lbl::set
	bcs @errzero

@cont:	stxy zp::line		; update line pointer to after parameter

@done:	clc			; ok
	lda #ASM_DIRECTIVE
@err:	rts

@errzero:
	; error after the context was opened: zero the iteration count so the
	; captured block assembles nothing and .ENDREP unwinds it normally
	pha			; save the error code
	lda #$00
	sta zp::ctx+repctx::iter_end
	sta zp::ctx+repctx::iter_end+1
	pla			; restore the error code
	sec
	rts
.endproc

;*******************************************************************************
; MACRO
; Begins the definition of a macro, which will continue until '.endmac' is
; EXAMPLE:
;   .mac add8 A, B
;       lda #A
;       clc
;       adc #B
;   .endmac
;   will define a macro that can be used like:
;   add8 10, 20
.proc macro
	lda zp::verify
	bne @done	; if verifying, just return OK

	lda #CTX_MACRO
	jsr ctx::push	; push a new context
	bcs @ret	; if error -> return

	jsr pass1
	bne @done	; macro definition handled in pass 1

; get the first parameter (the name)
@getname:
	jsr line::process_ws
	jsr islineterminator
	bne @storename
	lda #ERR_NO_MACRO_NAME
	bne @errpop		; branch always

@storename:
	ldxy zp::line
	jsr ctx::addparam
	bcs @errpop		; return err
	stxy zp::line		; update line pointer

@getparams:
	jsr line::process_ws	; .Y=0
	;lda (zp::line),y
	jsr islineterminator
	beq @done
	ldxy zp::line
	jsr ctx::addparam
	bcs @errpop		; error (e.g. too many parameters)
	stxy zp::line

	; look for the comma or line-end
	jsr line::process_ws	; sets .Y to 0
	;lda (zp::line),y
	jsr islineterminator
	beq @done
	cmp #','
	beq :+
	lda #ERR_UNEXPECTED_CHAR
	bne @errpop		; branch always

:	jsr line::incptr
	bne @getparams
@done:	lda #ASM_DIRECTIVE
	clc
@ret:	rts

@errpop:
	; error after the context was opened: close it so that the macro
	; body is not captured with a bad definition
	pha			; save the error code
	jsr ctx::pop		; pop the context we pushed
	pla			; restore the error code
	sec
	rts
.endproc

;*******************************************************************************
; CREATE_MACRO
; This is the handler for the .endmac directive
; It uses the active context to finish creating a macro from that context.
.proc create_macro
	; if verifying, just return OK
	lda zp::verify
	bne @ok

	; close the macro context
	lda #CTX_MACRO
	jsr ctx::end
	bcs @ret

	jsr pass1
	bne @done		; done, macros are defined in pass 1

	jsr ctx::rewind

	; create the macro
	ldxy #$100
	jsr ctx::getparams	; get the parameters for the macro
	ldxy #$100
	stxy r0
	CALL FINAL_BANK_MACROS, mac::add
	bcc @done
	pha			; save error code (too many macros/OOM)
	jsr ctx::pop		; cleanup; pop the context
	pla			; restore error code
	sec
	rts

@done:	; done with this context, disable it
	jsr ctx::pop		; cleanup; pop the context
@ok:	lda #ASM_DIRECTIVE
	clc
@ret:	rts
.endproc

;*******************************************************************************
; DIRECTIVE ALIGN
; Handler for the "align" directive. Pads the next n bytes until the PC is
; "aligned" to a multiple of the operand.  A second operand may be provided
; to set the pad value.  If not provided, 0 is used.
; EXAMPLE:
;   .align $100, $ff
directive_align: JUMP FINAL_BANK_CTX, align_impl

;*******************************************************************************
; DISASSEMBLE
; disassembles the given instruction
; IN:
;  - .A:  0=disassemble to string, !0=don't disassemble to string
;  - .XY: address of the instruction to disassemble
;  - r0:  address of the buffer to disassemble to (if A != 0)
; OUT:
;  - .A:   the size of the instruction that was disassembled
;  - .X:   the address modes for the instruction
;  - .C:   clear if instruction was successfully disassembled
;  - (r0): the (0-terminated) disassembled instruction string (if A IN=0)
.proc disassemble
@opaddr=ra
	pha			; save nostr flag
	stxy @opaddr		; opcode
	jsr vmem::load
	sta opcode
	sta __asm_raw_opcode

	; read the operand bytes
	lda @opaddr		; operand address = opcode address + 1
	clc
	adc #$01
	tax
	lda @opaddr+1
	adc #$00
	tay
	jsr vmem::load
	sta operand
	sta __asm_raw_operand

	lda @opaddr		; operand byte 2 address = opcode address + 2
	clc
	adc #$02
	tax
	lda @opaddr+1
	adc #$00
	tay
	jsr vmem::load
	sta operand+1
	sta __asm_raw_operand+1
	pla			; restore nostr flag

	; fall through to disasm
.endproc

;*******************************************************************************
; DISASM
; Entrypoint for disassembling values in opcode and operand directly
; IN:
;   - .A:      0=disassemble to string, !0=don't disassemble to string
;   - r0:      address of the buffer to disassemble to (if A != 0)
;   - ra:      address of instruction
;   - opcode:  opcode of the instruction to disassemble
;   - operand: operand of instruction to disassemble
; OUT:
;  - .A:   the size of the instruction that was disassembled
;  - .X:   the address modes for the instruction
;  - .C:   clear if instruction was successfully disassembled
;  - (r0): the (0-terminated) disassembled instruction string (if A IN=0)
.export __asm_disassemble_op
__asm_disassemble_op:
.proc disasm
@dst=r0
@cc=r2
@optab=r7
@cc8=r7
@xxy=r7
@cc8_plus_aaa=r7
@modes=r7
@bbb=r8
@nostr=r9
@illegals=r7
@opaddr=ra
@op=opcode
@operand=operand

	sta @nostr

; check for single byte opcodes
@chksingles:
	lda @op
	ldx #num_opcode_singles-1
:	cmp opcode_singles,x
	beq @implied_or_jsr
	dex
	bpl :-
	bmi @chkexceptions

@implied_or_jsr:
	pha
	txa	; * 3 to get offset in opcode string table
	sta @op
	asl
	adc @op
	tax

	ldy #3
:	lda opcode_singles_strings,x
	jsr @appendch
	inx
	dey
	bne :-
	pla
	cmp #$20	; JSR
	bne @implied_

	lda #MODE_ABS
	sta @modes
	jmp @cont

@implied_:
	lda #$00
	jsr @appendch		; 0-terminate
	lda #$01
	ldx #MODE_IMPLIED
	clc			; ok
@ret:	rts

@chkexceptions:
	; check for undocumented opcodes that don't follow the typical encoding
	ldx #num_disasm_exc-1
:	lda @op
	cmp disasm_exc_ops,x
	beq @exception
	dex
	bpl :-
	bmi @chkillegals	; branch always

@exception:
	; write the mnemonic first: @modes and @optab are the same register
	lda disasm_exc_mne,x
	jsr @write_mneumonic
	lda disasm_exc_modes,x	; (.X is preserved by @write_mneumonic)
	sta @modes
	jmp @chkimplied

@chkillegals:
	; check if the opcode is "illegal"
	ldxy #illegal_opcodes
	stxy @illegals
	ldy #num_illegals-1
	lda @op
:	cmp (@illegals),y
	beq @ret		; if illegal, quit with .C set
	dey
	bpl :-

; check for branches/exceptions
@checkbranch:
	lda @op
	and #$1f
	cmp #$10
	bne @not_branch
@branch:
	; get bits 5, 6 and 7 to determine branch type
	lda @op
	asl
	rol
	rol
	rol
	and #$07
	sta @xxy
	asl
	adc @xxy
	tax
	ldy #$02
:	lda opcode_branches,x
	jsr @appendch
	inx
	dey
	bpl :-

@get_branch_target:
	lda #MODE_ABS
	sta @modes

	lda @nostr
	beq @render_target	; if rendering, continue

	; if not redering, no need to compute branch target -> return
	ldx @modes
	lda #$02
	clc
	rts

@render_target:
	; calculate target address PC+2+operand
	; sign extend the operand
	lda @operand
	bpl :+
	lda #$ff
	skw
:	lda #$00
	sta @operand+1

	; operand + opaddr + 2
	lda @operand
	clc
	adc @opaddr
	sta @operand
	lda @operand+1
	adc @opaddr+1
	sta @operand+1
	lda #$02
	clc
	adc @operand
	sta @operand
	lda @operand+1
	adc #$00
	sta @operand+1
	jsr @cont 	; @operand now contains absolute address, render it
	lda #$02	; size is 2
	rts

@not_branch:
	lda @op
	and #$03	; get cc
	sta @cc
	; get opcodes table offset (each block is 8 opcodes)
	asl
	asl
	asl
	cmp #$03*8	; cc = 11?
	bne :+
	lda #CC_11	; its mnemonics are past the single-byte ones
:	sta @cc8

	; get aaa - opcode offset (each mneumonic is 3 bytes)
	lda @op
	lsr
	lsr
	lsr
	lsr
	lsr
	clc
	adc @cc8
	ldy @cc
	cpy #$03
	beq :+			; every cc = 11 mnemonic exists
	cmp #(opcode_branches-opcodes)/3
	bcs @invalid
:	jsr @write_mneumonic
	jmp @get_addrmode

@invalid:
	rts			; .C is still set from the bounds check

@get_addrmode:
	; get bbb and find the addressing mode for the instruction
	lda @op
	cmp #$6c	; handle JMP (ind) - it doesn't match "normal" encoding
	bne :+
	lda #MODE_INDIRECT | MODE_ABS
	sta @modes
	bne @cont

:	lsr
	lsr
	and #$07
	sta @bbb

	; get the cc offset into the bbb_modes table
	lda @cc
	cmp #$03
	bne :+
	lda #$01	; cc = 11 has the same address modes as cc = 01
:	asl
	asl
	asl
	adc @bbb	; add bbb to get the table position of our instruction
	tax

	lda bbb_modes,x
	sta @modes

	; for LDX/STX (and LAX/SAX, which share their aaa values) the ,X
	; encodings (bbb=101/111) actually mean ,Y
	lda @cc
	cmp #$02
	beq :+
	cmp #$03
	bne @chkimplied
:
	lda @modes
	and #MODE_X_INDEXED
	beq @chkimplied
	lda @modes
	and #MODE_INDIRECT	; (zp,x) is x-indexed but never means ,Y
	bne @chkimplied
	lda @op
	and #$e0	; get aaa
	cmp #$80	; STX?
	beq @swapxy
	cmp #$a0	; LDX?
	bne @chkimplied
@swapxy:
	lda @modes
	eor #MODE_X_INDEXED|MODE_Y_INDEXED	; swap ,X -> ,Y
	sta @modes

@chkimplied:
	lda @modes
	and #MODE_IMPLIED
	beq @cont	; if not implied, go on
@implied:
	lda #$00
	jsr @appendch	; 0-terminate
	lda #$01	; 1 byte in size
	ldx @modes
	RETURN_OK

@cont:	lda @nostr
	jne @done

	; add a space before operand
	lda #' '
	jsr @appendch

	; draw the opcode
	ldy #$00
@drawop:
	lda @modes
	and #MODE_INDIRECT
	beq :+
@indirect:
	lda #'('
	jsr @appendch

:	lda @modes
	and #MODE_IMMEDIATE
	beq :+
@immediate:
	lda #'#'
	jsr @appendch

:	lda @modes
	and #MODE_ZP
	beq :+
@zeropage:
	lda #'$'
	jsr @appendch

	lda @operand
	jsr util::hextostr
	tya
	jsr @appendch
	txa
	jsr @appendch

:	lda @modes
	and #MODE_ABS
	beq @chkindexed

@absolute:
	lda #'$'
	jsr @appendch

	lda @operand+1
	jsr util::hextostr
	tya
	jsr @appendch
	txa
	jsr @appendch

	lda @operand
	jsr util::hextostr
	tya
	jsr @appendch
	txa
	jsr @appendch

@chkindexed:
	lda @modes
	and #MODE_X_INDEXED
	beq :+
@xindexed:
	lda #','
	jsr @appendch
	lda #'x'
	jsr @appendch

:	lda @modes
	and #MODE_INDIRECT
	beq :+
@indirect2:
	lda #')'
	jsr @appendch

:	lda @modes
	and #MODE_Y_INDEXED
	beq @done
@yindexed:
	lda #','
	jsr @appendch
	lda #'y'
	jsr @appendch

@done:  ldx #$02
	lda @modes
	and #MODE_ZP
	bne :+
	inx
:	lda #$00
	jsr @appendch

	txa			; .A = size
	ldx @modes		; .X = address modes
	RETURN_OK

;-------------------------------------------------------------------------------
; WRITE MNEUMONIC
; Writes the 3 character mnemonic for the give OPCODES index
; IN:
;   - .A: index in opcodes table to get mneumonic for
; CLOBBERS:
;   - @optab (and therefore @modes)
; PRESERVES:
;   - .X
@write_mneumonic:
	sta @xxy
	asl
	adc @xxy	; * 3 to get the offset into the mnemonic table
	adc #<opcodes
	sta @optab
	lda #>opcodes
	adc #$00
	sta @optab+1

	ldy #$00
:	lda (@optab),y
	jsr @appendch
	iny
	cpy #$03
	bne :-
	rts

;-------------------------------------------------------------------------------
; APPEND CH
; Appends a character to the disassembled instruction
@appendch:
	sty savereg
	ldy @nostr
	bne :+
	;ldy #$00
	sta (@dst),y
	incw @dst
:	ldy savereg
	rts
.endproc

;*******************************************************************************
; ASSEMBLE_MACRO
; Takes the contents of (line) and expands it to the corresponding macro.
; IN:
;  - .A the id of the macro to assemble
.proc assemble_macro
	JUMP FINAL_BANK_MACROS, mac::asm
.endproc

;*******************************************************************************
; MACRO ENABLED
; Checks if the current conditional branch is active
; OUT:
;   - .Z: clear if the conditional branch IS active
.export macro_enabled
.proc macro_enabled
	ldx ifstacksp

@next:	dex
	bmi @yes
	lda ifstack,x
	bne @next
	rts
@yes:	lda #$01
	rts
.endproc

;*******************************************************************************
; DO_IF
; handles .IF during assembly
; OUT:
;  - .C: set if error
.proc do_if
	CALL FINAL_BANK_EXPR, expr::eval_bool
	bcs @done

	; if verifying, evaluate the condition for its syntax only
	lda zp::verify
	beq @exec
	lda #ASM_DIRECTIVE
	RETURN_OK

@exec:	jsr require_const	; the condition must not vary between passes
	bcs @done

	lda ifstacksp
	cmp #MAX_IFS
	bcc :+
	RETURN_ERR ERR_TOO_MANY_IFS

:	txa
	bne @true
	tya
	beq @false

@true:	ldx #$01

@false:	; store the TRUE/FALSE value to the if stack
	txa
	inc ifstacksp
	ldx ifstacksp
	sta ifstack-1,x
	lda #ASM_DIRECTIVE
	clc			; ok
@done:	rts
.endproc

;*******************************************************************************
; DO_ENDIF
; Handles .ENDIF during assembly
.proc do_endif
	lda zp::verify
	bne @skip

	lda ifstacksp
	bne :+
	RETURN_ERR ERR_UNMATCHED_ENDIF

:	dec ifstacksp
@skip:	lda #ASM_DIRECTIVE
	RETURN_OK
.endproc

;*******************************************************************************
; DO_ELSE
; handles .ELSE during assembly
.proc do_else
	lda zp::verify
	bne @skip

	ldx ifstacksp
	bne :+
	RETURN_ERR ERR_UNMATCHED_ENDIF	; no .IF is active

:	lda #$01
	eor ifstack-1,x
	sta ifstack-1,x
@skip:	lda #ASM_DIRECTIVE
	RETURN_OK
.endproc

;*******************************************************************************
; DO_IFDEF
; handles the .IFDEF directive during assembly
.proc do_ifdef
	lda zp::verify
	beq :+
	lda #ASM_DIRECTIVE
	RETURN_OK

:	lda ifstacksp
	cmp #MAX_IFS
	bcc :+
	RETURN_ERR ERR_TOO_MANY_IFS

:	jsr pass1
	bne @replay	; pass 2 -> replay the result recorded in pass 1

	; pass 1: check if the label exists (at THIS point in the source)
	ldxy zp::line
	CALLMAIN lbl::findvalue
	lda #$00
	bcs :+		; label not defined
	lda #$01

:	jsr record_ifdef	; record the result for pass 2 to replay
	bcs @err		; too many .IFDEFs
	bcc @push		; branch always

@replay:
	; pass 2: replay .ifdef computed in pass 1
	jsr replay_ifdef
	bcs @err

@push:	; store TRUE/FALSE to the if stack
	inc ifstacksp
	ldx ifstacksp
	sta ifstack-1,x
@done:
	jsr line::process_word
	lda #ASM_DIRECTIVE
	RETURN_OK
@err:	rts
.endproc

;*******************************************************************************
; RECORD IFDEF
; Records the result of a .IFDEF evaluated in pass 1 (see do_ifdef)
; IN:
;   - .A: the result (0 or 1)
; OUT:
;   - .A: the result (unchanged on success)
;   - .C: set if there are too many .IFDEFs to record
.proc record_ifdef
@res=r2
	sta @res
	ldx ifdefidx
	cpx #MAX_IFDEFS
	bcs @toomany
	inc ifdefidx

	txa
	and #$07	; bit index
	tay
	txa
	lsr
	lsr
	lsr
	tax		; byte index (result index / 8)

	lda @res
	bne @set

@clear:	lda ifdefmasks,y
	eor #$ff
	and ifdefresults,x
	sta ifdefresults,x
	lda @res
	RETURN_OK

@set:	lda ifdefmasks,y
	ora ifdefresults,x
	sta ifdefresults,x
	lda @res
	RETURN_OK

@toomany:
	RETURN_ERR ERR_TOO_MANY_IFDEFS
.endproc

;*******************************************************************************
; REPLAY IFDEF
; Returns the .IFDEF result that was recorded at this position during pass 1
; (see do_ifdef)
; OUT:
;   - .A: the recorded result (0 or 1)
;   - .C: set if there is no result recorded for this position (the passes
;         encountered a different number of .IFDEFs)
.proc replay_ifdef
	ldx ifdefidx
	cpx ifdefcnt
	bcs @norecord
	inc ifdefidx

	txa
	and #$07	; bit index
	tay
	txa
	lsr
	lsr
	lsr
	tax		; byte index (result index / 8)

	lda ifdefresults,x
	and ifdefmasks,y
	beq :+
	lda #$01
:	RETURN_OK

@norecord:
	RETURN_ERR ERR_IFDEF_PASS_MISMATCH
.endproc

;-------------------------------------------------------------------------------
.ifdef vic20
ifdefmasks = $8270	; $01,$02,$04,$08,$10,$20,$40,$80
.elseif .defined(c64)
; read while banked: keep the table in the assembler's ROM bank
ifdefmasks: .byte $01,$02,$04,$08,$10,$20,$40,$80
.else
.PUSHSEG
.RODATA
ifdefmasks: .byte $01,$02,$04,$08,$10,$20,$40,$80
.POPSEG
.endif

;*******************************************************************************
; ISLINETERMINATOR OR SEPARATOR
; Returns .Z flag set if the given character is a line terminator OR an
; instruction separator (':')
; IN:
;   - .A: character to check
.proc islineterminator_or_separator
	cmp #':'
	beq :+			; -> RTS

	; fall through to islineterminator
.endproc

;*******************************************************************************
; ISLINETERMINATOR
; IN:
;  .A: the character to check
; OUT:
;  - .Z: set if the .A is a 0 or ';'
.proc islineterminator
	cmp #$00
	beq :+
	cmp #';'
:	rts
.endproc

;*******************************************************************************
; IS_LDX_STX
; Checks if the given opcode is a LDX/STX
; OUT:
;  - .C: clear if the given opcode is a LDX/STX
.proc is_ldx_stx
	pha
	lda indirect_hint
	bne @no		; "(zp), y" is a real Y-indexed mode, don't fold it
	lda cc
	cmp #$02	; cc = %10 (STX/LDX)?
	beq :+
	cmp #$03	; cc = %11 (SAX/LAX, same aaa values)?
	bne @no

:	lda opcode	; get aaa
	cmp #$80	; aaa = 100 STX/SAX ($8)
	beq @yes
	cmp #$a0	; aaa = 101 LDX/LAX ($a)
	beq @yes
@no:	sec
	skb
@yes:	clc
	pla
	rts
.endproc

;*******************************************************************************
; DEFINECONST
; Handles the .EQ directive
; Effective on 1st pass only
.proc defineconst
@segid=r4		; SEG_ABS, or SEG_FLOAT for a named float constant
	jsr pass1
	beq :+
@skip:	lda #ASM_DIRECTIVE
	RETURN_OK

:	lda zp::verify
	bne @skip		; don't define constants when verifying

	ldxy zp::line
	CALLMAIN lbl::isvalid
	bcs @err

	lda zp::line		; save label name's address
	pha
	lda zp::line+1
	pha

	; read to next whitespace (move past the constant name)
	jsr line::process_word

@cont:	jsr line::process_ws	; eat whitespace
	inc zp::pass		; require label predefinition for constants

	CALL FINAL_BANK_EXPR, expr::eval_keep

	dec zp::pass		; set pass back to correct value
	bcs @cleanup_err

	lda expr::kind
	cmp #VAL_FLOAT
	bne @isint

	; result is a float: store its value and continue to store handle to
	; its value in the symbol
	CALL FINAL_BANK_EXPR, expr::fconst_add
	bcs @cleanup_err
	lda #SEG_FLOAT
	bne @setval		; branch always

@cleanup_err:
	; clean the stack and return the error
	tax
	pla
	pla
	txa
	sec
@err:	rts

@isint:	jsr require_const
	bcs @cleanup_err
	lda #SEG_ABS
@setval:
	sta @segid
	stxy zp::label_value

	; restore label name address
	pla
	tay
	pla
	tax

	lda @segid
	sta zp::label_segmentid

	cmp #SEG_FLOAT
	bne :+
	lda #$00		; a float's "address" is an index; keep mode 0
	beq @setmode

:	lda zp::label_value+1
	beq @setmode		; if MSB is 0, use ZP mode (0)
	lda #$01		; ABS mode (1)

@setmode:
	sta zp::label_mode
	jsr define_label
	bcs @err

	lda #ASM_DIRECTIVE
	RETURN_OK
.endproc

;*******************************************************************************
; ADD LABEL
; Adds a label with the given mode
; IN:
;   - .A:  the address mode for the label (0=ZP, 1=ABS), $ff=infer
;   - .XY: address of the label to add
; OUT:
;   - .C: set on error
.proc add_label
	cmp #$ff
	bne @add	; if size is not inferred, just add the label

	lda __asm_mode
	beq @direct	; if assembling directly (.ORG), infer mode from PC

@seg:	; assembling to object: use the segment's mode
	lda __asm_segtype
	jsr type2mode
	jmp @add

@direct:
	; .ORG: labels in the zeropage are ZP (0), everything else ABS
	lda zp::virtualpc+1
	beq @add
	lda #$01		; ABS

@add:	sta zp::label_mode
	lda __asm_segmentid
	sta zp::label_segmentid
	; fall through to add_defined_label
.endproc

;*******************************************************************************
; DEFINE LABEL
; Adds a label definition at the current source location.
.proc define_label
	lda dbgi::file
	sta zp::label_fileid
	lda __asm_linenum
	sta zp::label_lineno
	lda __asm_linenum+1
	sta zp::label_lineno+1
	JUMPMAIN lbl::add
.endproc

;*******************************************************************************
; TYPE TO MODE
; Returns the label address mode that corresponds to the given TYPE
; IN:
;   - .A: the segment TYPE to get the address mode for (e.g. TYPE_BSS)
; OUT:
;   - .A: the corresponding MODE (*ZP=0, others=1)
.proc type2mode
	cmp #TYPE_SEGZP
	beq @zp
	cmp #TYPE_BSSZP
	beq @zp
@abs:	lda #$01
	rts
@zp:	lda #$00
	rts
.endproc

;*******************************************************************************
; INCPC
; Advances the logical PC by 1 and reserves output (for non-BSS data)
; OUT:
;   - None
.proc incpc
	lda #$01
	; fall through to addpc
.endproc

;*******************************************************************************
; ADD PC
; Counts reserved bytes, advances the logical PC, and advances output for
; non-BSS data
; IN:
;   - .A: the amount to advance
; OUT:
;   - None
.proc addpc
	cmp #$00
	beq @done
	ldx zp::verify
	bne @done

	pha
	clc
	adc section_size
	sta section_size
	bcc @counted
	inc section_size+1
	bne @counted
	inc section_size+2

@counted:
	pla
	pha
	clc
	adc zp::virtualpc
	sta zp::virtualpc
	bcc :+
	inc zp::virtualpc+1
:	pla

	ldx __asm_segtype
	cpx #TYPE_BSS
	beq @done		; if BSS -> don't update output size
	cpx #TYPE_BSSZP
	beq @done

	clc
	adc zp::asmresult
	sta zp::asmresult
	bcc update_top
	inc zp::asmresult+1
	bcs update_top

@done:	rts
.endproc

;*******************************************************************************
; UPDATE TOP
; Sets the inclusive last initialized address (if the current PC is higher than
; the existing one).
; IN:
;   - zp::asmresult: next output address
; OUT:
;   - None
.proc update_top
	ldxy zp::asmresult
	cpx #$00
	bne :+
	dey
:	dex
	cmpw top
	bcc :+
	stxy top

:	lda #$01
	sta has_output
	rts
.endproc

;*******************************************************************************
; WRITEB
; Stores a byte to (zp::asmresult),y
; Also checks if the origin has been set
; IN:
;  - .A: the value to write to (zp::asmresult),y
;  - .Y: the offset from (zp::asmresult) to write to
; OUT:
;  - .C: set on error, clear on success
.proc writeb
@savex=re
@savey=rf
	sta zp::bankval
	lda zp::verify
	bne @ok			; if just verifying, don't write
	bit __asm_control_flags
	bvs @ok			; ASM_CTRL_SIZE_ONLY skips byte emission

	lda __asm_segtype
	cmp #TYPE_BSS
	beq @bss
	cmp #TYPE_BSSZP
	bne @initialized

@bss:	lda zp::bankval
	beq @ok
	RETURN_ERR ERR_DATA_IN_BSS

@initialized:
	lda pcset
	bne :+
	RETURN_ERR ERR_NO_ORIGIN

:	stx @savex
	sty @savey

	; compute effective address (asmresult + offset)
	tya			; .A = offset
	clc
	adc zp::asmresult
	tax			; effective address LSB
	lda zp::asmresult+1
	adc #$00
	tay			; effective address MSB

	lda __asm_to_drive
	bne @drive

	jsr vmem::writable
	bcc :+
	lda #ERR_PC_TARGET_UNWRITABLE
	;sec
	rts			; address is not writable

:	lda zp::bankval		; get the byte to write
	jsr vmem::store
@done:	ldx @savex
	ldy @savey
:				; <- write_reloc
@ok:	clc
:	rts			; <- writeb_with_reloc

@drive:	lda zp::bankval
	CALL FINAL_BANK_DRIVEMEM, drivemem::store
	bcc @done
	rts
.endproc

;*******************************************************************************
; WRITEB WITH RELOC
; Writes the given byte out with relocation information
; IN:
;   - .A: the byte to write
;   - .Y: the offset from asmresult to write to
.proc writeb_with_reloc
	jsr writeb
	bcs :-			; -> rts

	lda #$00		; 0=zeropage
	; fall through to write_reloc
.endproc

;*******************************************************************************
; WRITE RELOC
; If assembling to object code, writes the relocation information
; IN:
;   - .A:       0=byte, 1=word, $10=PC-relative branch
;   - .Y:       offset from zp::asmresult to apply relocation
;   - expr::*:  evaluated kind, fragment/symbol, addend and byte selection
.proc write_reloc
	ldx zp::verify
	bne :--				; verifying -> ok (no relocation)

	ldx __asm_mode
	beq :--				; DIRECT mode -> ok (no relocation)

	ldx zp::pass
	cpx #$01
	beq :--				; -> ok (no relocation on pass 1)
	JUMPMAIN obj::addreloc		; create/append relocation entry
.endproc

;*******************************************************************************
; WRITEW WITH RELOC
; Writes the given word out with relocation information
; IN:
;   - .XA: the word to write
;   - .Y: the offset from asmresult to write to
.proc writew_with_reloc
	pha
	txa
	jsr writeb		; write LSB
	pla			; restore MSB
	bcs :-			; -> rts

	iny			; next byte
	jsr writeb		; write MSB
	bcs :-			; -> rts

	lda #$01		; 1=ABS
	dey			; restore .Y
	jmp write_reloc
.endproc

;*******************************************************************************
; PASS 1
; OUT:
;   - .Z: set if we the current pass number is 1
.proc pass1
	lda zp::pass
	cmp #$01
	rts
.endproc

;*******************************************************************************
; REQUIRE CONST
; Validates that the last evaluated expression (expr::eval) produced a
; CONSTANT (a fully resolved, non-relocatable value).
; Directives that change the structure of the program (.IF, .REP count,
; .RES count, .ORG/.RORG target, ...) must not depend on values that can
; differ between the two assembly passes: a forward reference evaluates to a
; dummy in pass 1 and to its real value in pass 2, for example.
; OUT:
;   - .C: set if the expression was not constant (error code in .A)
.proc require_const
	lda expr::kind
	cmp #VAL_ABS
	beq @ok
	lda expr::segment
	cmp #SEG_UNDEF
	beq @unresolved
	RETURN_ERR ERR_CANNOT_REDUCE	 ; relocatable value

@unresolved:
	RETURN_ERR ERR_UNRESOLVABLE_LABEL ; forward reference

@ok:	clc
	rts
.endproc

;*******************************************************************************
; REPORT
; Writes a report about the current assembly state
; This is used after completing assembly to inform the user about the number
; of labels, etc. used
.export __asm_report
.proc __asm_report

.endproc

;*******************************************************************************
; MAIN-bank entry points (the implementations run banked on the cart build)
.export __asm_reset
.export __asm_startpass
.export __asm_endpass
.export __asm_tokenize
.export __asm_assemble_tokens
.export __asm_assemble_view
.export __asm_include
.export __asm_set_pc
.export __asm_disassemble
.export __asm_is_opcode
.export __asm_word_type
.export __asm_type_to_mode
.export __asm_replay_repeat
.export __asm_release_repeat

.ifdef c64
.CODE
__asm_reset:        JUMP FINAL_BANK_ASM, areset
__asm_startpass:    JUMP FINAL_BANK_ASM, startpass
__asm_endpass:      JUMP FINAL_BANK_ASM, endpass
__asm_tokenize:     JUMP FINAL_BANK_ASM, tokenize
__asm_assemble_tokens: JUMP FINAL_BANK_ASM, assemble_tokens
__asm_assemble_view: JUMP FINAL_BANK_ASM, assemble_line::prepared
__asm_include:      JUMP FINAL_BANK_ASM, includefile::include_entry
__asm_set_pc:       JUMP FINAL_BANK_ASM, set_pc
__asm_disassemble:  JUMP FINAL_BANK_ASM, disassemble
__asm_is_opcode:    JUMP FINAL_BANK_ASM, isopcode
__asm_word_type:    JUMP FINAL_BANK_ASM, word_type
__asm_type_to_mode: JUMP FINAL_BANK_ASM, type2mode
__asm_replay_repeat: JUMP FINAL_BANK_ASM, replay_repeat
__asm_release_repeat: JUMP FINAL_BANK_ASM, release_repeat
.else
__asm_reset        = areset
__asm_replay_repeat = replay_repeat
__asm_release_repeat = release_repeat
__asm_startpass    = startpass
__asm_endpass      = endpass
__asm_tokenize     = tokenize
__asm_assemble_tokens = assemble_tokens
__asm_assemble_view = assemble_line::prepared
__asm_include      = includefile::include_entry
__asm_set_pc       = set_pc
__asm_disassemble  = disassemble
__asm_is_opcode    = isopcode
__asm_word_type    = word_type
__asm_type_to_mode = type2mode
.endif

;*******************************************************************************
; DIRECTIVE HELPERS
; Directive parsing executes in the context bank
.segment "CTX"
CUR_BANK .set FINAL_BANK_CTX

;*******************************************************************************
; SEGMENT STACK SYNTAX
; Checks that a segment stack directive has no operand.
; IN:
;   - zp::line: text following the directive
; OUT:
;   - .C: set and .A = error code for an unexpected operand
.proc segment_stack_syntax
	CALLMAIN line::process_ws
	beq @ok
	cmp #';'
	beq @ok
	RETURN_ERR ERR_UNEXPECTED_CHAR
@ok:	RETURN_OK
.endproc

;*******************************************************************************
; DIRECTIVE PUSHSEG
; Saves the active named segment and its type on the segment stack.
; IN:
;   - zp::line: text following .PUSHSEG
;   - asm segment state: active named segment
; OUT:
;   - .A: ASM_DIRECTIVE on success, error code on failure
;   - .C: set on invalid syntax, missing named segment, or stack overflow
.proc push_segment
	jsr segment_stack_syntax
	bcs @ret
	lda zp::verify
	bne @done
	lda __asm_segmentid
	beq @noseg
	cmp #SEG_ABS
	beq @noseg
	ldx segstacksp
	cpx #MAX_SEGSTACK
	bcs @full
	sta segstack_ids,x
	inc segstacksp
@done:	lda #ASM_DIRECTIVE
	RETURN_OK
@noseg:
	RETURN_ERR ERR_NO_SEGMENTS
@full:	RETURN_ERR ERR_STACK_OVERFLOW
@ret:	rts
.endproc

;*******************************************************************************
; DIRECTIVE POPSEG
; Resumes the last saved named segment at its current end, with its saved type.
; IN:
;   - zp::line: text following .POPSEG
;   - segment stack: selection saved by .PUSHSEG
; OUT:
;   - .A: ASM_DIRECTIVE on success, error code on failure
;   - .C: set on invalid syntax, stack underflow, or segment selection failure
.proc pop_segment
	jsr segment_stack_syntax
	bcs @ret
	lda zp::verify
	bne @done
	ldx segstacksp
	beq @empty
	dex
	lda segstack_ids,x
	CALL FINAL_BANK_LINKER, obj::copy_segment_name
	sta __asm_segtype
	CALL FINAL_BANK_ASM, select_segment
	bcs @ret
	dec segstacksp
@done:	lda #ASM_DIRECTIVE
	RETURN_OK
@empty:
	RETURN_ERR ERR_STACK_UNDERFLOW
@ret:	rts
.endproc

;*******************************************************************************
; RESERVE OPERANDS
; Evaluates the count and optional byte fill for .RES before reserving output.
; Full BSS reservations are recorded directly; initialized output emits its
; first byte here and leaves the remaining $ffff bytes to DIRECTIVE RES.
; IN:
;   - zp::line: count expression or $10000/65536, optional constant byte fill
; OUT:
;   - .A: fill byte (zero when omitted)
;   - .XY: remaining count for DIRECTIVE RES
;   - zp::line: after the parsed operands
;   - .C: set and .A = error code on invalid input
.proc reserve_operands
@count=operand
@fill=r2
	ldx #$00
	ldy #$00
	lda (zp::line),y
	cmp #'$'
	beq @match
	ldx #@decimal-@literals

@match:	lda @literals,x
	beq @end
	cmp (zp::line),y
	bne @expression
	inx
	iny
	bne @match

@end:	lda (zp::line),y
	beq @full
	cmp #';'
	beq @full
	cmp #','
	beq @full
	cmp #' '
	beq @space
	cmp #$09
	bne @expression

@space: iny
	bne @end

@expression:
	CALL FINAL_BANK_ASM, eval_expr
	jcs @ret
	lda #$00		; ordinary 16-bit count
	beq @parsedcount	; branch always

@full:	tya
	clc
	adc zp::line
	sta zp::line
	bcc :+
	inc zp::line+1
:	lda #VAL_ABS
	sta expr::kind
	ldxy #$0000
	lda #$01		; full-address-space count

@parsedcount:
	pha			; preserve full-count flag while parsing fill
	stxy @count
	lda zp::verify
	bne @optional		; if verifying, skip const parsing

	; make sure argument is valid const
	CALL FINAL_BANK_ASM, require_const
	bcs @cleanup

;-------------------------------------------------------------------------------
@optional:
	lda #$00
	sta @fill
	CALLMAIN line::process_ws
	CALL FINAL_BANK_ASM, islineterminator
	beq @parsed
	cmp #','
	bne @badchar
	CALLMAIN line::incptr
	CALL FINAL_BANK_ASM, eval_expr
	bcs @cleanup
	lda zp::verify
	bne @byte				; if verifying, skip const parsing
	CALL FINAL_BANK_ASM, require_const
	bcs @cleanup

@byte:	tya
	bne @badbyte				; expression must be single byte
	stx @fill
	CALLMAIN line::process_ws		; eat the argument
	CALL FINAL_BANK_ASM, islineterminator
	beq @parsed

@badchar:
	lda #ERR_UNEXPECTED_CHAR
	bne @cleanup
@badbyte:
	lda #ERR_OVERSIZED_OPERAND
@cleanup:
	tax
	pla
	txa
	sec
	rts

@parsed:
	pla
	tax			; full-count flag
	lda zp::verify
	bne @done		; if verifying -> done

	; check if current segment is BSS (don't store values if so)
	lda __asm_segtype
	cmp #TYPE_BSS
	beq @bss
	cmp #TYPE_BSSZP
	bne @reserve
@bss:	lda @fill
	beq @reserve
	RETURN_ERR ERR_DATA_IN_BSS	; fill value !0 in BSS seg, return err

;-------------------------------------------------------------------------------
@reserve:
	txa
	beq @ordinary

	; if .RES is $10000 bytes, only accept at start of empty address space
	lda zp::virtualpc
	ora zp::virtualpc+1
	ora section_size
	ora section_size+1
	ora section_size+2
	bne @overflow
	lda __asm_segtype
	cmp #TYPE_SEGZP
	beq @overflow
	cmp #TYPE_BSSZP
	beq @overflow
	cmp #TYPE_BSS
	bne @initialized
	inc section_size+2	; BSS has no physical output or fill bytes

@done:	ldxy #$0000
	lda @fill
	RETURN_OK

;-------------------------------------------------------------------------------
@initialized:
	lda @fill
	ldy #$00
	CALL FINAL_BANK_ASM, writeb
	bcs @ret
	CALL FINAL_BANK_ASM, incpc
	ldxy #$ffff
	lda @fill
	RETURN_OK

@ordinary:
	ldxy @count
	lda @fill
	RETURN_OK

@overflow:
	RETURN_ERR ERR_OVERSIZED_OPERAND
@ret:	rts

;-------------------------------------------------------------------------------
@literals:
	.byte "$10000",0
@decimal:
	.byte "65536",0
.endproc

;*******************************************************************************
; ALIGN IMPLEMENTATION
; Handler for the .ALIGN directive
; IN:
;   - zp::line: alignment and optional fill expressions
; OUT:
;   - .A: ASM_DIRECTIVE on success, error code on failure
;   - .C: set on error
.proc align_impl
@align = operand
@fill  = r2
@cnt   = r3
	; get the first parameter (the alignment)
	CALLMAIN line::process_ws
	CALL FINAL_BANK_ASM, eval_expr
	bcc :+
	rts			; return the error
:	stxy @align

	; when verifying, the expression is validated; skip all side effects
	lda zp::verify
	beq :+
	lda #ASM_DIRECTIVE
	RETURN_OK

:	CALL FINAL_BANK_ASM, require_const
	jcs @ret
	; an alignment of 0 is invalid
	iszero @align
	bne :+
	RETURN_ERR ERR_SYNTAX_ERROR

:	; get the optional second parameter (the fill value; default 0)
	lda #$00
	sta @fill
	CALLMAIN line::process_ws	; .A = next character
	CALL FINAL_BANK_ASM, islineterminator
	beq @pad		; end of line -> use the default fill
	cmp #','
	bne @badchar		; only a ',' may follow the alignment
	CALLMAIN line::incptr

	CALL FINAL_BANK_ASM, eval_expr		; get the fill value
	jcs @ret
	CALL FINAL_BANK_ASM, require_const
	jcs @ret

	tya			; fill value must fit in a single byte
	beq :+
	RETURN_ERR ERR_OVERSIZED_OPERAND
:	stx @fill

	; nothing else may follow the fill value (except a comment)
	CALLMAIN line::process_ws
	CALL FINAL_BANK_ASM, islineterminator
	beq @pad

@badchar:
	RETURN_ERR ERR_UNEXPECTED_CHAR

@pad:	lda __asm_mode
	beq @absolute
	lda __asm_segmentid
	beq @absolute
	cmp #SEG_ABS
	jne @fragment

@absolute:
	; get the pad count: (align - (PC MOD align)) MOD align
	; compute PC MOD align by repeated subtraction
	lda zp::virtualpc
	sta @cnt
	lda zp::virtualpc+1
	sta @cnt+1
@mod:	lda @cnt+1
	cmp @align+1
	bcc @moddone		; remainder < align -> done
	bne @sub		; remainder MSB > align MSB -> subtract
	lda @cnt
	cmp @align
	bcc @moddone		; remainder < align -> done
@sub:	lda @cnt
	sec
	sbc @align
	sta @cnt
	lda @cnt+1
	sbc @align+1
	sta @cnt+1
	jmp @mod

@moddone:
	; if the remainder is 0, the PC is already aligned
	iszero @cnt
	beq @done

	; pad count = align - remainder
	lda @align
	sec
	sbc @cnt
	sta @cnt
	lda @align+1
	sbc @cnt+1
	sta @cnt+1

	; write the pad bytes
@fillloop:
	iszero @cnt
	beq @done
	lda @fill
	ldy #$00
	CALL FINAL_BANK_ASM, writeb		; write the fill byte
	bcs @ret		; return error (e.g. no origin)
	CALL FINAL_BANK_ASM, incpc
	decw @cnt
	jmp @fillloop

@done:	lda #ASM_DIRECTIVE
	clc
@ret:	rts

;-------------------------------------------------------------------------------
@fragment:
	lda @fill
	beq @boundary
	lda __asm_segtype
	cmp #TYPE_BSS
	beq @bssfill
	cmp #TYPE_BSSZP
	bne @boundary

@bssfill:
	RETURN_ERR ERR_DATA_IN_BSS

@boundary:
	; close the debug block
	lda zp::gendebuginfo
	beq @split
	CALL FINAL_BANK_ASM, pass1
	beq @split
	ldxy zp::virtualpc
	CALLMAIN dbgi::endblock

@split:	; create a new fragment in the current segment
	ldxy @align
	lda @fill
	CALL FINAL_BANK_LINKER, obj::split_fragment
	bcs @ret
	sta __asm_segmentid
	stxy zp::virtualpc

	lda zp::gendebuginfo
	beq @done
	CALL FINAL_BANK_ASM, pass1
	beq @done

	lda __asm_segmentid
	CALLMAIN dbgi::set_seg_id
	ldxy __asm_linenum
	stxy dbgi::srcline
	ldxy zp::virtualpc
	CALLMAIN dbgi::newblock
	bcs @ret
	jmp @done
.endproc
