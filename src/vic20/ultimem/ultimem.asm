;*******************************************************************************
; ULTIMEM.ASM
; This file contains utilities for selecting RAM/ROM configurations in the
; Ultimem
; At a high level, RAM123 and IO 2/3 are generally used as shared RAM across
; all banks.
; BLK's 1, 2, 3, 5 are generally configured to be ROM containing code for the
; bank.
;*******************************************************************************

.include "banks.inc"
.include "../../zeropage.inc"

.segment "ULTIREGS"
;*******************************************************************************
; BANK
; This virtual register contains the current "bank", which is used to
; select the appropriate configuration of Ultimem registers by looking them
; up in the tables (see ultim::select_bank)
.export __ultimem_bank
__ultimem_bank: .byte 0

.segment "ULTICFG"

;*******************************************************************************
; SELECT PROG 00
; Maps the prog00 virtual RAM area to BLK5, leaving all other regions as is
.export __ultimem_select_prog00
.proc __ultimem_select_prog00
	; bank in the area containing prog00
	lda #SIMRAM_00_BANK
	; fall through to __ultimem_select_blk5
.endproc

;*******************************************************************************
; SELECT BLK5
; Maps the given RAM bank to BLK5, leaving all other regions as is
; IN:
;  - .A: the RAM bank to map to BLK5
.export __ultimem_select_blk5
.proc __ultimem_select_blk5
	sta $9ffe
	lda #$d5
	sta $9ff2
	rts
.endproc

;*******************************************************************************
; RESET BLK5
; Restores BLK5 to the default ROM bank. All other banks are unaffected
.export __ultimem_reset_blk5
.proc __ultimem_reset_blk5
	; reset BLK5 RAM area
	lda #$04
	sta $9ffe
	lda #$55
	sta $9ff2
	rts
.endproc

;*******************************************************************************
; SELECT BANK
; Selects the given logical bank, configuring BLK 1,2,3, and 5 with the
; preset RAM/ROM configuration for that "bank".
; Takes 69 cycles on stock Ultimem or 19 with Ultimme + profile extension
; IN:
;   - .A: the bank to activate
.export __ultimem_select_bank
.proc __ultimem_select_bank
	cmp #NUM_BANKS+1	; 2 (2)
	bcc :+			; 3 (5)

	; if id is above last virutal bank index, treat as raw bank value
	; this is used for source buffers
	sta $9ff8
	;sec
	adc #$00
	sta $9ffa
	adc #$01
	sta $9ffc
	lda #$7f		; RAM in BLK1,2,3
	sta $9ff2
	rts

:	sta __ultimem_bank	; 4 (9)
.ifdef ultimem_p
	sta $9ff3		; 4 (13) UltiMem-P: load this bank's profile
	rts			; 6 (19)
.else
	stx @savex		; 4 (13)
	sta @savea		; 4 (17)
	tax			; 2 (19)

	lda cfg-1,x		; 4 (23)
	sta $9ff2		; 4 (27)
	lda blk1-1,x		; 4 (31)
	sta $9ff8		; 4 (35)
	lda blk2-1,x		; 4 (39)
	sta $9ffa		; 4 (43)
	lda blk3-1,x		; 4 (47)
	sta $9ffc		; 4 (51)
	lda blk5-1,x		; 4 (55)
	sta $9ffe		; 4 (59)

@savex=*+1
	ldx #$00		; 2 (61)
@savea=*+1
	lda #$00		; 2 (63)
	rts			; 6 (69)
.endif
.endproc

.ifdef ultimem_p
;*******************************************************************************
; INIT PROFILES
; Populates the UltiMem-P profile SRAM with one register profile per virtual
; bank.
; Each profile contains a configuration for the complete range $9ff1,...,$9fff.
; NOTE: all profiles keep RAM123 and IO2/3 as shared RAM (bank 0).
.export __ultimem_init_profiles
.proc __ultimem_init_profiles
	; enable SAVEMODE - writes to $9ff3 now save the live registers into
	; the addressed profile instead of loading from it
	lda $9ff0
	ora #$20		; set bit5 (savemode)
	and #$bf		; keep bit6 (reset) clear
	sta $9ff0

	; trigger the profile command with the $55,$aa sequence
	lda #$55
	sta $9ff3
	lda #$aa
	sta $9ff3

	; write register values shared by every profile
	lda #$3f
	sta $9ff1		; RAM123, IO2, IO3 all RAM r/w
	lda #$00
	sta $9ff4		; RAM123 bank = 0
	sta $9ff5
	sta $9ff6		; IO bank = 0
	sta $9ff7
	sta $9ff9		; BLK1/2/3/5 bank MSB's
	sta $9ffb
	sta $9ffd
	sta $9fff

	ldx #$01		; profile index
@l0:	lda cfg-1,x
	sta $9ff2		; BLK 1/2/3/5 RAM/ROM config
	lda blk1-1,x
	sta $9ff8		; BLK1 bank
	lda blk2-1,x
	sta $9ffa		; BLK2 bank
	lda blk3-1,x
	sta $9ffc		; BLK3 bank
	lda blk5-1,x
	sta $9ffe		; BLK5 bank
	txa
	sta $9ff3		; save profile
	inx			; move to next profile
	cpx #NUM_BANKS+1
	bne @l0			; repeat for all profiles

	; turn SAVEMODE off: writes to $9ff3 now load profiles again
	lda $9ff0
	and #$df		; clear bit5 (savemode)
	sta $9ff0

	; restore the boot ROM mapping so that the init procedure can continue
	lda #$00
	sta $9ffe		; set BLK5 to boot ROM (bank 0)
	lda #$55
	sta $9ff2		; BLK 1/2/3/5 config (all ROM)
	rts
.endproc
.endif	; ultimem_p

;*******************************************************************************
; VIRTUAL BANK CONFIG MAP
; VIEWERS keeps MAIN in BLK1-3 and replaces only BLK5 with ROM block 31.
; DRVDBG shares the console's RAM (BLK1-3) with ROM block 34 in BLK5.
blk1: .byte $01, $02, $05, $05, $08, $0b, $0e, $11
      .byte $40, $40, $14, $17, $1b, $10, $1e, $14
      .byte $18, $3d, $5f, $0b, $01, $3d, $11
blk2: .byte $02, $03, $06, $06, $09, $0c, $0f, $12
      .byte $40, $40, $15, $18, $1c, $11, $1f, $15
      .byte $19, $3e, $00, $0c, $02, $3e, $12
blk3: .byte $03, $04, $07, $07, $0a, $0d, $10, $13
      .byte $40, $40, $16, $19, $1d, $12, $20, $16
      .byte $1a, $3f, $03, $0d, $03, $3f, $13
blk5: .byte $04, $05, $06, $06, $07, $08, $09, $0a
      .byte $0b, $0b, $0c, $0d, $0e, $13, $21, $17
      .byte $1b, $1c, $1d, $1e, $1f, $21, $22
blk5_end:

; keep the configuration bytes in RAM123 to leave room in RAMIO
.pushseg
.segment "BANKCODE2"
cfg:  .byte $55, $7f, $7f, $7f, $7f, $7f, $7f, $7f
      .byte $7f, $7f, $7f, $7f, $7f, $55, $ff, $55
      .byte $55, $7f, $57, $7f, $55, $7f, $7f

.assert blk2-blk1 = NUM_BANKS, error, "BLK1 configuration count"
.assert blk3-blk2 = NUM_BANKS, error, "BLK2 configuration count"
.assert blk5-blk3 = NUM_BANKS, error, "BLK3 configuration count"
.assert blk5_end-blk5 = NUM_BANKS, error, "BLK5 configuration count"
.assert *-cfg = NUM_BANKS, error, "Bank configuration count"

.popseg
