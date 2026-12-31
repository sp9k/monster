;*******************************************************************************
; BEEP.ASM
; This file contains the C64 beeper, which plays short tones on SID voice 3.
; BEEP_SHORT requests a beep and the frame IRQ (BEEP_UPDATE) plays it
;*******************************************************************************

.include "settings.inc"

.import __sid_active
.import __sid_paused

BEEP_START = $80	; flag in beep_tmr for a requested beep not yet started

.CODE

;*******************************************************************************
; BEEP_SHORT
; Plays a short beep. Call beep::update to run the sounds player
; Because beeps are typically returned for errors, the .C flag is returned SET
; OUT:
;   - .C: set
.export __beep_short
.proc __beep_short
	lda #BEEP_START|SHORT_BEEP_DURATION
	sta beep_tmr
	sec
	rts
.endproc

;*******************************************************************************
.segment "KEYDECODE"

beep_tmr: .byte 0	; frames left in the beep (BEEP_START: not yet started)

;*******************************************************************************
; BEEP_UPDATE
; Runs one step of the sound player. Call this every frame if you are playing
; sounds.  I/O must be visible
.export __beep_update
.proc __beep_update
	lda beep_tmr
	beq @done
	bmi @start

	; update timer and c
	dec beep_tmr
	bne @done	; still playing -> done
	lda #BEEP_WAVE
	sta BEEP_SID+4	; release gate
@done:	rts

;-------------------------------------------------------------------------------
@start:	and #$ff^BEEP_START
	sta beep_tmr

	; if SID is playing -> abort
	lda __sid_active
	ora __sid_paused
	bne @cancel

	; release gate so that setting it again triggers envelope
	lda #BEEP_WAVE
	sta BEEP_SID+4

	; program voice 3 (ADSR written before gate is set)
	ldx #$06
:	lda beepregs,x
	sta BEEP_SID,x
	dex
	bpl :-
	lda #BEEP_VOL
	sta $d418
	rts

;-------------------------------------------------------------------------------
@cancel:
	lda #$00
	sta beep_tmr
	rts
.endproc

;*******************************************************************************
; BEEPREGS
; Voice 3 register values
beepregs:
	.word BEEP_FREQ		; frequency
	.word BEEP_PULSE_WIDTH	; pulse width
	.byte BEEP_WAVE|$01	; control + gate
	.byte BEEP_AD		; AD
	.byte BEEP_SR		; SR
