;*******************************************************************************
; ERRLOG.ASM
; This file contains the code for the error window, which displays a log of
; errors to the user. It is activated by the editor when an error occurs and
; is closed by the editor when the errors have all been addressed or when the
; user closes it.
;*******************************************************************************

.include "asm.inc"
.include "beep.inc"
.include "breakpoints.inc"
.include "config.inc"
.include "debug.inc"
.include "debuginfo.inc"
.include "discovery.inc"
.import __discover_valid, __discover_context, __discover_next_line
.import __discover_recheck
.include "draw.inc"
.include "edit.inc"
.include "errlogconst.inc"
.include "errors.inc"
.include "format.inc"
.include "gui.inc"
.include "guis.inc"
.include "key.inc"
.include "keycodes.inc"
.include "limits.inc"
.include "labels.inc"
.include "log.inc"
.include "macros.inc"
.include "memory.inc"
.include "ram.inc"
.include "screen.inc"
.include "source.inc"
.include "string.inc"
.include "strings.inc"
.include "text.inc"
.include "ui.inc"
.include "zeropage.inc"

; jump history shares this annotation bank
.import __jump_close, __jump_shift
.import __undo_key_begin, __undo_key_commit, __undo_discard
.import __undo_line_changed
.import __ERRLOG_BSS_RUN__, __ERRLOG_BSS_SIZE__
.import __debug_breakpoint_data, __debug_breakpoint_bytes

.ifdef vic20
CUR_BANK .set FINAL_BANK_MAIN
.endif

;*******************************************************************************
; CONSTANTS
ASM_MAX_ERRORS = 8
MAX_ERRORS     = ERRLOG_MAX_ERRORS
MAX_DISMISSED  = ERRLOG_MAX_DISMISSED
LIVE_BUFFER    = $80
MAX_HEIGHT     = 4

; Short names for the constants shared with errlog.inc
SPLIT_LINE  = ERRLOG_SPLIT_LINE
BLANK_ABOVE = ERRLOG_BLANK_ABOVE
BLANK_BELOW = ERRLOG_BLANK_BELOW
JOIN_LINES   = ERRLOG_JOIN_LINES
DELETE_ABOVE = ERRLOG_DELETE_ABOVE

NAV_NONE            = ERRLOG_NAV_NONE
NAV_CHECK_ON_LEAVE  = ERRLOG_NAV_CHECK_ON_LEAVE
NAV_CHECK_ON_RETURN = ERRLOG_NAV_CHECK_ON_RETURN

;*******************************************************************************
; ERRORS
; Parallel arrays that make up the error log.  Each error is comprised of a
; line number (LSB/MSB), an owner, and an error code. Owners below $80
; are assembly file IDs; $80+buffer identifies a live syntax error.
; Source close compacts these buffer IDs along with the source table.
.ifdef vic20
.segment "SHAREBSS2"
.else
.BSS
.endif
; These values are read directly by the editor, source and GUI code.
.export __errlog_numerrs
__errlog_numerrs:
numerrs: .byte 0
.export __errlog_asmerrors
__errlog_asmerrors: .byte 0	; assembly error count, independent of visible entries

; Source position before an editor key. Source mutations cancel this snapshot;
; only navigation (or command-mode RETURN) may validate the line being left.
.export __errlog_navpending
__errlog_navpending: .byte NAV_NONE

; bit 0 holds unfinished text out of discovery; bit 7 marks an unchanged
; line moved by opening a blank above it. Both are checked upon departure.
.export __errlog_editpending
__errlog_editpending: .byte 0

.segment "ERRLOG_BSS"
generation: .word 0
dismiss_generation: .word 0
.pushseg
.segment "UNDO_VARS"
; pending lines are remapped by edits, including undo replay
CHECK_SLOTS = $04
check_owner:  .byte 0
check_notice: .byte 0
check_counts: .res MAX_SOURCES
check_los:    .res MAX_SOURCES*CHECK_SLOTS
check_his:    .res MAX_SOURCES*CHECK_SLOTS
meta_errors:       .byte 0
meta_breakpoints:  .byte 0
meta_dismissals:   .byte 0
meta_same:         .byte 0
meta_dismiss_same: .byte 0
meta_length:       .byte 0
meta_index:        .byte 0
meta_entry:        .res 5
annotation_backup: .res $200
shared_backup:     .res 4
breakpoint_backup: .res UNDO_BREAKPOINT_BYTES
breakpoint_count:  .byte 0

.export __errlog_recheck_full
__errlog_recheck_full: .byte 0

.assert __ERRLOG_BSS_SIZE__ > $100, lderror, "annotation backup tail"
.assert __ERRLOG_BSS_SIZE__ < $200, lderror, "annotation backup size"
.assert MAX_BREAKPOINTS = UNDO_MAX_BREAKPOINTS, error, "breakpoint capacity"
.assert __debug_breakpoint_bytes = UNDO_BREAKPOINT_BYTES, lderror
.assert __errlog_editpending-numerrs = 3, error, "shared backup layout"

.popseg

errcodes:   .res MAX_ERRORS
errlineslo: .res MAX_ERRORS
errlineshi: .res MAX_ERRORS
errfileids: .res MAX_ERRORS

navbuffer:           .byte 0
navline:             .word 0
navpos:              .word 0
navrow:              .byte 0
navkey:              .byte 0 ; the key before_key is deciding about
navdest:             .byte 0 ; buffer after_key must return the editor to
check_length:    .byte 0 ; maximum source bytes to check for definitions
livechanged:         .byte 0
newlinemode:         .byte 0 ; last RETURN insertion, for validation rollback
.export __errlog_insertmode = insertmode
.export __errlog_deletemode = deletemode
insertmode:          .byte 0 ; scoped to the editor's blank-line insertion
deletemode:          .byte 0 ; scoped to the editor's whole-line deletion

; Dismissal belongs to a source line, independently of its current error
; code. Keep it through edits until RETURN explicitly checks the line again.
numdismissed:  .byte 0
dismisslo:     .res MAX_DISMISSED
dismisshi:     .res MAX_DISMISSED
dismissowners: .res MAX_DISMISSED

;*******************************************************************************
; SHIFT ERRORS D
; Shifts the line numbers for all errors on lines at or below the current one
; DOWN by the given offset.
; IN:
;  - .XY: the line number to shift
;  - .A:  the offset to shift
;  - r0:  the file ID of the file to shift within
BANKED_SEG "ERRLOG_CODE", FINAL_BANK_ERRLOG
CUR_BANK .set FINAL_BANK_ERRLOG
.export __errlog_shift_errorsd
.proc shift_errorsd
@fileid=r0
@line=r1
@offset=r3
	stxy @line
	sta @offset
	ldx numerrs
	beq @done
	dex

@l0:	lda @fileid
	cmp errfileids,x
	bne @next
	lda errlineshi,x
	cmp @line+1
	bcc @next
	bne @shift
	lda errlineslo,x
	cmp @line
	bcc @next
@shift:	lda errlineslo,x
	clc
	adc @offset
	sta errlineslo,x
	bcc @next
	inc errlineshi,x
@next:	dex
	bpl @l0
@done:	rts
.endproc

;*******************************************************************************
; SHIFT ERRORS U
; Shifts UP the line numbers for all errors on lines below the current one by
; the given offset.
; IN:
;  - .XY: the line number to shift
;  - .A:  the offset to shift
;  - r0:  the file ID of the file to shift within
.export __errlog_shift_errorsu
.proc shift_errorsu
@fileid=r0
@line=r1
@offset=r3
	stxy @line
	sta @offset
	ldx numerrs
	beq @done
	dex

@l0:	lda @fileid
	cmp errfileids,x
	bne @next
	lda errlineshi,x
	cmp @line+1
	bcc @next
	bne @shift
	lda errlineslo,x
	cmp @line
	beq @next
	bcc @next
@shift:	lda errlineslo,x
	sec
	sbc @offset
	sta errlineslo,x
	bcs @next
	dec errlineshi,x
@next:	dex
	bpl @l0
@done:	rts
.endproc

;*******************************************************************************
; GETBYLINE
; Returns whether an error is logged at the given line, in the given file.
; IN:
;  - .XY: line # to look up
;  - .A:  file ID of the line
; OUT:
;  - .A: error code logged at the given line (if one exists)
;  - .X: index of the error at the given line (if one exists)
;  - .C: set if there is no error at the given line
.export __errlog_getbyline
.proc getbyline
@line=r2
@file=r4
	stxy @line
	sta @file

	ldx numerrs
	beq @notfound
	dex
@l0:	lda @file
	cmp errfileids,x
	bne @next
	lda @line
	cmp errlineslo,x
	bne @next
	lda @line+1
	cmp errlineshi,x
	bne @next
	lda errcodes,x
	RETURN_OK		; found -> .C clear, .A = error code

@next:	dex
	bpl @l0
@notfound:
	sec			; no error on this line
	rts
.endproc

.CODE
CUR_BANK .set FINAL_BANK_MAIN
;*******************************************************************************
; MAIN-bank entry points
.export __errlog_activate
.export __errlog_clear
.export __errlog_reset
.export __errlog_log
.export __errlog_next
.export __errlog_after_key
.export __errlog_before_key
.export __errlog_show
.export __errlog_check_line
.export __errlog_refresh
.export __errlog_close_buffer
.export __errlog_deleted
.export __errlog_delete_linebreak
.export __errlog_dismiss
.export __errlog_undismiss
.export __errlog_inserted
.export __errlog_newline
.export __errlog_cancel_newline
.export __errlog_insertion_mode
.export __errlog_get_current
.export __errlog_set_live

.macro ERRLOGJUMP proc
	BANK_ENTRY errlog_table, "ERRLOG_CODE", proc
.endmacro

ERRLOG_BANK = FINAL_BANK_ERRLOG
BANK_TABLE errlog_table, ERRLOG_BANK, "ERRLOG_CODE"
__errlog_shift_errorsd: ERRLOGJUMP shift_errorsd
__errlog_shift_errorsu: ERRLOGJUMP shift_errorsu
__errlog_getbyline:     ERRLOGJUMP getbyline

__errlog_activate:      ERRLOGJUMP activate
__errlog_clear:         ERRLOGJUMP clear
__errlog_reset:         ERRLOGJUMP reset
__errlog_log:           ERRLOGJUMP logerr
__errlog_next:          ERRLOGJUMP next
__errlog_set_live:       ERRLOGJUMP set_live
__errlog_get_current:    ERRLOGJUMP get_current
__errlog_inserted:      ERRLOGJUMP inserted
__errlog_newline:       ERRLOGJUMP newline
__errlog_cancel_newline: ERRLOGJUMP cancel_newline
__errlog_insertion_mode: ERRLOGJUMP insertion_mode
__errlog_deleted:       ERRLOGJUMP deleted
__errlog_delete_linebreak: ERRLOGJUMP delete_linebreak
__errlog_dismiss:       ERRLOGJUMP dismiss_current
__errlog_undismiss:     ERRLOGJUMP undismiss_current
__errlog_close_buffer:  ERRLOGJUMP close_buffer
__errlog_refresh:       ERRLOGJUMP refresh
__errlog_check_line:    ERRLOGJUMP check_line
__errlog_show:          ERRLOGJUMP show
__errlog_before_key:    ERRLOGJUMP before_key
__errlog_after_key:     ERRLOGJUMP after_key
keyhandler_vec:         ERRLOGJUMP keyhandler
getline_vec:            ERRLOGJUMP getline

.PUSHSEG
.RODATA
;*******************************************************************************
; MENU
; The window descriptor for the error log (read by the window manager from
; the MAIN bank)
menu:
.byte GUI_ERRLOG	; id for errlog
.byte GUI_CLASS_LIST
.byte MAX_HEIGHT	; initial height
.byte 1			; min height
.byte 12		; max height
.word strings::errors	; title
.word keyhandler_vec	; key handler
.word getline_vec	; get line handler
.word numerrs		; pointer to number of errors
.POPSEG

; editor, source and rendering calls use their MAIN entries
BANKED_SEG "ERRLOG_CODE", FINAL_BANK_ERRLOG
CUR_BANK .set FINAL_BANK_ERRLOG

;*******************************************************************************
; ACTIVATE
; Displays the error window and resizes the editor to fit it.
.proc activate
	ldxy #menu
	JUMPMAIN gui::open
.endproc

;*******************************************************************************
; GETLINE
; callback to get the item in .A
getline:
	cmp numerrs
	bcs :+
	jmp render_error
:	rts			; out of range

;*******************************************************************************
; KEYHANDLER
; callback to handle keypress
.proc keyhandler
	cmp #GUI_KEY_SELECT
	beq @select
	cmp #K_DEL
	beq @dismiss
	cmp #K_DISMISS_ERR
	beq @dismiss
	cmp #K_RETURN
	beq :+
@ret:	clc			; flag to stay in menu
	rts

:	txa
	pha			; save index

	jsr load_owner		; open the buffer/file holding the error
	pla			; restore index
	bcs @ret		; if failed to load file -> continue

	tax

	ldy errlineshi,x
	lda errlineslo,x
	tax
	cmpw #0
	beq @ret
	; edit::gotoline lives in MIDRAM (unreadable from this banked context)
	CALLMAIN edit::gotoline	; go to the line # corresponding to the error

	; update saved cursor to new position after gotoline
	lda zp::curx
	sta gui::cursave_x
	lda zp::cury
	sta gui::cursave_y

	lda #GUI_RET_QUIT
	sec			; flag to exit menu
	rts

@select:
	; show the selected error message on the status/message row
	cpx numerrs
	bcs @ret		; empty list -> nothing selected

	lda errcodes,x
	CALLMAIN err::get
	CALLMAIN text::info
	CALLMAIN ui::update_statusline
	lda edit::status_row
	CALLMAIN text::status
	clc			; flag to stay in menu
	rts

@dismiss:
	cpx numerrs
	bcs @ret

	jsr dismiss_selected	; dismiss the selected error
	bcs @ret

	CALLMAIN edit::refresh
	lda numerrs		; any errors left?
	bne @ret		; if so, return

	; no errors left, flag to close window
	lda #GUI_RET_CLOSE
	sec
	rts
.endproc

;*******************************************************************************
; RESET
; Removes all errors and dismissals, and cancels pending validation.
.proc reset
	incw dismiss_generation
	lda dismiss_generation
	ora dismiss_generation+1
	bne :+
	CALLMAIN __undo_discard
:
	lda #0
	sta numdismissed
	sta check_notice
	; fall through to clear
.endproc

;*******************************************************************************
; CLEAR
; Removes all errors and cancels pending validation. Dismissals are preserved.
.proc clear
	incw generation
	lda generation
	ora generation+1
	bne :+
	CALLMAIN __undo_discard
:
	lda #NAV_NONE
	sta numerrs
	sta __errlog_asmerrors
	sta __errlog_navpending
	sta __errlog_editpending
	sta insertmode
	sta deletemode
	rts
.endproc

;*******************************************************************************
; LOG
; Adds the given error to the error log.  The current source line number and
; file is mapped to it if applicable
; IN:
;  - .A:  the error code
; OUT:
;  - .C: set if ASM_MAX_ERRORS have been logged since log was cleared
;        or if the error we provided is considered fatal
.proc logerr
	ldx __errlog_asmerrors
	cpx #ASM_MAX_ERRORS
	bcc :+
	rts
:
	ldx numerrs
	cpx #MAX_ERRORS
	bcc :+
	rts
:
	inc __errlog_asmerrors

	pha
	sta errcodes,x

	; map the line # and file ID
	lda asm::linenum
	sta errlineslo,x
	lda asm::linenum+1
	tay
	sta errlineshi,x
	lda dbgi::file
	sta errfileids,x
	inc numerrs

	pla
	ldx #@num_fatal_errors-1
@isfatal:
	cmp @fatal_errors,x
	beq @done		; fatal -> exit (with .C set)
	dex
	bpl @isfatal

	clc			; not fatal
@done:	php

	; log the error to the log file too
	lda numerrs
	sec
	sbc #$01		; render_error takes the log INDEX, not the code
	jsr render_error
	CALLMAIN log::out

	CALLMAIN edit::currentfile
	bcs @result
	cmp dbgi::file
	bne @result
	lda asm::linenum
	sec
	sbc edit::base
	tax
	lda asm::linenum+1
	sbc edit::base+1
	bne @result
	cpx edit::height
	bcs @result
	lda #COLOR_ERROR
	CALLMAIN draw::hline
@result:
	plp
@ret:	rts

@fatal_errors:
	.byte ERR_NO_ORIGIN
@num_fatal_errors=*-@fatal_errors
.endproc

;*******************************************************************************
; RENDER ERROR
; Renders the given error for display.
; If error is in current buffer, its filename is omitted.
; the active buffer.
; IN:
;   - .A: index of the error to get
; OUT:
;   - .XY: address to the rendered error message (file + line #)
.proc render_error
@err=ra
	sta @err
	tax

	lda errcodes,x
	CALLMAIN err::get

	; push error string
	tya
	pha
	txa
	pha

	; push line #
	ldx @err
	lda errlineslo,x
	pha
	lda errlineshi,x
	pha

	; check if error belongs to the active buffer
	jsr current_owners
	ldx @err
	jsr matches_owner
	bne @other
	ldxy #strings::edit_line_err_local
	jmp @render

	; get the filename and push it
@other:	lda errfileids,x
	bpl @file
	and #$7f
	CALLMAIN src::filename	; also returns [NO NAME] for unnamed buffers
	jmp @name
@file:	CALLMAIN dbgi::get_filename
	bcc @name
	ldxy #strings::question_marks
@name:	tya
	pha
	txa
	pha
	ldxy #strings::edit_line_err

@render:
	RENDER_STR
	rts
.endproc

;*******************************************************************************
; NEXT
; Returns the next error line in the active buffer, wrapping at EOF
; OUT:
;  - .XY: the next error line (if one exists)
;  - .Z: set if the active buffer has no mapped errors
.proc next
@min=r6
@first=r8
@found=ra
	jsr current_owners
	ldxy #$ffff
	stxy @min
	stxy @first
	lda #0
	sta @found
	ldx numerrs
	beq @done
	dex

@loop:	jsr matches_owner
	bne @next
	lda #1
	sta @found
	lda errlineshi,x
	cmp @first+1
	bcc @savefirst
	bne @after
	lda errlineslo,x
	cmp @first
	bcs @after

@savefirst:
	lda errlineslo,x
	sta @first
	lda errlineshi,x
	sta @first+1

@after:	lda errlineshi,x
	cmp src::line+1
	bcc @next
	bne @candidate
	lda errlineslo,x
	cmp src::line
	bcc @next
	beq @next

@candidate:
	lda errlineshi,x
	cmp @min+1
	bcc @take
	bne @next
	lda errlineslo,x
	cmp @min
	bcs @next

@take:	lda errlineslo,x
	sta @min
	lda errlineshi,x
	sta @min+1

@next:	dex
	bpl @loop
	ldxy @min
	cmpw #$ffff
	bne @result
	ldxy @first

@result:
	lda @found
@done:	rts
.endproc

;*******************************************************************************
; LOAD OWNER
; Loads the buffer or file containing the error. Live buffers need no debug
; file table.
; IN:
;  - .X: index of the error
; OUT:
;  - .C: set if the buffer or file could not be loaded
.proc load_owner
	lda errfileids,x
	bpl @file
	and #$7f
	JUMPMAIN edit::gotobuffer
@file:	JUMPMAIN dbg::loadfile
.endproc

;*******************************************************************************
; CURRENT OWNERS
; Cache both identities of the active buffer. $ff is never a valid file ID.
; IN:
;  - src::activebuff: the buffer whose identities to look up
; OUT:
;  - r4: live owner ID ($80 + buffer number)
;  - r5: debug file ID ($ff if the buffer has no file ID)
; CLOBBERS:
;  - r0-r3, .AXY
.proc current_owners
@ownerid=r4
@fileid=r5
	lda src::activebuff
	CALL FINAL_BANK_DEBUG, dbgi::edit_fileid
	bcc :+
	lda #$ff
:	sta @fileid
	lda src::activebuff
	ora #LIVE_BUFFER
	sta @ownerid
	rts
.endproc

;*******************************************************************************
; MATCHES OWNER
; Checks whether the error belongs to either cached owner.
; IN:
;  - .X: index of the error
;  - r4: primary owner ID
;  - r5: alternate debug file ID ($ff if none)
; OUT:
;  - .Z: set if the error belongs to either owner
;  - .XY: unchanged
.proc matches_owner
@ownerid=r4
@fileid=r5
	lda errfileids,x	; get error's file ID
	cmp @ownerid		; does it match the "owner"'s?
	beq @done		; yes -> done
	cmp #LIVE_BUFFER	; is this a source (non-asm) error?
	bcs @different		; if so, and it didn't match, we're done
	cmp @fileid		; if it's a file ID, compare against that
	rts

@different:
	lda #1			; no match, including the invalid $ff owner
@done:	rts
.endproc

;*******************************************************************************
; META PUT
; Writes one packed annotation byte
; IN:
;  - .A:    byte to write
;  - r6-r7: destination
; OUT:
;  - r6-r7: next destination
.proc meta_put
@ptr=r6
	ldy #$00
	sta (@ptr),y
	incw @ptr
	rts
.endproc

;*******************************************************************************
; META GET
; Reads one packed annotation byte
; IN:
;  - r6-r7: source
; OUT:
;  - .A: byte read
;  - r6-r7: next source
.proc meta_get
@ptr=r6
	ldy #$00
	lda (@ptr),y
	incw @ptr
	rts
.endproc

;*******************************************************************************
; META ENTRY
; Reads one packed annotation entry
; IN:
;  - .A:    entry length
;  - r6-r7: source
; OUT:
;  - meta_entry: packed entry
;  - r6-r7:      next source
.proc meta_read_entry
	sta meta_length
	ldx #$00
@loop:	jsr meta_get
	sta meta_entry,x
	inx
	cpx meta_length
	bne @loop
	rts
.endproc

;*******************************************************************************
; UNDO SNAPSHOT
; Packs the active buffer's generation, errors, breakpoints and dismissals
; IN:
;  - .XY: destination in shared annotation RAM
; OUT:
;  - .XY: snapshot byte count
.export __errlog_undo_snapshot
.proc __errlog_undo_snapshot
@file=r5
@ptr=r6
@start=r8
	stxy @ptr
	stxy @start
	jsr current_owners
	lda generation
	jsr meta_put
	lda generation+1
	jsr meta_put
	lda dismiss_generation
	jsr meta_put
	lda dismiss_generation+1
	jsr meta_put
	lda #$00
	sta meta_errors
	sta meta_breakpoints
	sta meta_dismissals
	jsr meta_put
	jsr meta_put
	jsr meta_put

	ldx #$00
@errors:
	cpx numerrs
	bcs @breakpoints
	jsr matches_owner
	bne @next_error
	lda errlineslo,x
	jsr meta_put
	lda errlineshi,x
	jsr meta_put
	lda errcodes,x
	jsr meta_put
	lda errfileids,x
	and #LIVE_BUFFER
	jsr meta_put
	inc meta_errors

@next_error:
	inx
	bne @errors
@breakpoints:
	ldx dbg::numbreakpoints
	beq @dismissals
	lda @file
	cmp #$ff
	beq @dismissals
	ldx #$00
@break:	lda @file
	cmp dbg::breakpoint_fileids,x
	bne @next_break
	lda dbg::breakpoint_lineslo,x
	jsr meta_put
	lda dbg::breakpoint_lineshi,x
	jsr meta_put
	lda dbg::breakpoint_flags,x
	jsr meta_put
	lda dbg::breakpointslo,x
	jsr meta_put
	lda dbg::breakpointshi,x
	jsr meta_put
	inc meta_breakpoints

@next_break:
	inx
	cpx dbg::numbreakpoints
	bcc @break
@dismissals:
	ldx #$00
@dismiss:
	cpx numdismissed
	bcs @done
	jsr matches_dismissed
	bne @next_dismiss
	lda dismisslo,x
	jsr meta_put
	lda dismisshi,x
	jsr meta_put
	lda dismissowners,x
	and #LIVE_BUFFER
	jsr meta_put
	inc meta_dismissals

@next_dismiss:
	inx
	bne @dismiss

@done:	ldy #$04
	lda meta_errors
	sta (@start),y
	iny
	lda meta_breakpoints
	sta (@start),y
	iny
	lda meta_dismissals
	sta (@start),y
	sec
	lda @ptr
	sbc @start
	tax
	lda @ptr+1
	sbc @start+1
	tay
	rts
.endproc

;*******************************************************************************
; META CHANGED
; Tests whether a packed entry belongs to a changed line
; IN:
;  - meta_entry: packed entry beginning with a source line
; OUT:
;  - .Z: set if the line is unchanged
.proc meta_changed
	ldx meta_entry
	ldy meta_entry+1
	CALL FINAL_BANK_UNDO, __undo_line_changed
	cmp #$00
	rts
.endproc

;*******************************************************************************
; CHANGED ENTRY
; Tests a table entry without disturbing its index or metadata pointers
.macro CHANGED_ENTRY low, high
	stx meta_index
	lda low,x
	ldy high,x
	tax
	CALL FINAL_BANK_UNDO, __undo_line_changed
	ldx meta_index
	cmp #$00
.endmacro

;*******************************************************************************
; UNDO RESTORE
; Restores annotations, retaining assembly results from newer generations
; IN:
;  - .XY: packed snapshot in shared annotation RAM
; OUT:
;  - .C: set if an annotation table fills; caller must roll back replay
;  - .A: zero for error capacity, one for breakpoint/dismissal capacity
.export __errlog_undo_restore
.proc __errlog_undo_restore
@ptr=r6
@live=r4
@file=r5
	stxy @ptr
	jsr current_owners
	lda #$01
	sta meta_same
	jsr meta_get
	cmp generation
	beq :+
	lda #$00
	sta meta_same
:	jsr meta_get
	cmp generation+1
	beq :+
	lda #$00
	sta meta_same
:	lda #$01
	sta meta_dismiss_same
	jsr meta_get
	cmp dismiss_generation
	beq :+
	lda #$00
	sta meta_dismiss_same
:	jsr meta_get
	cmp dismiss_generation+1
	beq :+
	lda #$00
	sta meta_dismiss_same
:	jsr meta_get
	sta meta_errors
	jsr meta_get
	sta meta_breakpoints
	jsr meta_get
	sta meta_dismissals

	ldx numerrs
	beq @errors
	dex
@remove_error:
	jsr matches_owner
	bne @next_error
	lda meta_same
	bne @remove
	lda errfileids,x
	bpl @next_error
@remove:
	CHANGED_ENTRY errlineslo, errlineshi
	beq @next_error
	jsr remove
@next_error:
	dex
	bpl @remove_error

@errors:
	lda meta_errors
	beq @remove_breaks
	dec meta_errors
	lda #$04
	jsr meta_read_entry
	jsr meta_changed
	beq @errors
	lda meta_entry+3
	bmi @live_error
	lda meta_same
	beq @errors
	lda @file
	cmp #$ff
	beq @errors
	bne @error_owner

@live_error:
	lda @live
@error_owner:
	ldx numerrs
	cpx #MAX_ERRORS
	bcs @error_full
	sta errfileids,x
	lda meta_entry
	sta errlineslo,x
	lda meta_entry+1
	sta errlineshi,x
	lda meta_entry+2
	sta errcodes,x
	inc numerrs
	jmp @errors
@error_full:
	lda #$00
	sec
	rts

@remove_breaks:
	ldx dbg::numbreakpoints
	beq @breakpoints
	lda @file
	cmp #$ff
	beq @breakpoints
	dex
@remove_break:
	lda @file
	cmp dbg::breakpoint_fileids,x
	bne :+
	CHANGED_ENTRY dbg::breakpoint_lineslo, dbg::breakpoint_lineshi
	beq :+
	stx meta_index
	CALLMAIN dbg::removebreakpointbyid
	ldx meta_index
:	dex
	bpl @remove_break

@breakpoints:
	lda meta_breakpoints
	beq @remove_dismissals
	dec meta_breakpoints
	lda #$05
	jsr meta_read_entry
	jsr meta_changed
	beq @breakpoints
	lda @file
	cmp #$ff
	beq @breakpoints
	ldx dbg::numbreakpoints
	cpx #MAX_BREAKPOINTS
	bcc :+
	jmp @annotation_full
:
	sta dbg::breakpoint_fileids,x
	lda meta_entry
	sta dbg::breakpoint_lineslo,x
	lda meta_entry+1
	sta dbg::breakpoint_lineshi,x
	lda meta_entry+2
	sta dbg::breakpoint_flags,x
	lda meta_same
	bne :+
	sta meta_entry+3
	sta meta_entry+4
:	lda meta_entry+3
	sta dbg::breakpointslo,x
	lda meta_entry+4
	sta dbg::breakpointshi,x
	inc dbg::numbreakpoints
	jmp @breakpoints

@remove_dismissals:
	ldx numdismissed
	beq @dismissals
	dex
@remove_dismiss:
	jsr matches_dismissed
	bne :+
	lda dismisslo,x
	ora dismisshi,x
	beq @drop_dismiss
	lda meta_dismiss_same
	beq :+
	CHANGED_ENTRY dismisslo, dismisshi
	beq :+

@drop_dismiss:
	jsr remove_dismissed
:	dex
	bpl @remove_dismiss
@dismissals:
	lda meta_dismissals
	beq @done
	dec meta_dismissals
	lda #$03
	jsr meta_read_entry
	jsr meta_changed
	beq @dismissals
	lda meta_dismiss_same
	beq @dismissals
	lda meta_entry+2
	bmi @live_dismiss
	lda @file
	cmp #$ff
	beq @dismissals
	bne @dismiss_owner

@live_dismiss:
	lda @live
@dismiss_owner:
	ldx numdismissed
	cpx #MAX_DISMISSED
	bcs @annotation_full
	sta dismissowners,x
	lda meta_entry
	sta dismisslo,x
	lda meta_entry+1
	sta dismisshi,x
	inc numdismissed
	jmp @dismissals

@done:	RETURN_OK
@annotation_full:
	lda #$01
	sec
	rts
.endproc

;*******************************************************************************
; UNDO BACKUP
; Saves annotation tables and navigation history before tentative replay
.export __errlog_undo_backup
.proc __errlog_undo_backup
	ldx #$00
@page:	lda __ERRLOG_BSS_RUN__,x
	sta annotation_backup,x
	inx
	bne @page
@tail:	lda __ERRLOG_BSS_RUN__+$100,x
	sta annotation_backup+$100,x
	inx
	cpx #<__ERRLOG_BSS_SIZE__
	bne @tail
	ldx #$03
@shared:
	lda numerrs,x
	sta shared_backup,x
	dex
	bpl @shared
	ldx #UNDO_BREAKPOINT_BYTES-1
@break:	lda __debug_breakpoint_data,x
	sta breakpoint_backup,x
	dex
	bpl @break
	lda dbg::numbreakpoints
	sta breakpoint_count
	rts
.endproc

;*******************************************************************************
; UNDO ROLLBACK
; Restores annotation tables and navigation history after rejected replay
.export __errlog_undo_rollback
.proc __errlog_undo_rollback
	ldx #$00
@page:	lda annotation_backup,x
	sta __ERRLOG_BSS_RUN__,x
	inx
	bne @page
@tail:	lda annotation_backup+$100,x
	sta __ERRLOG_BSS_RUN__+$100,x
	inx
	cpx #<__ERRLOG_BSS_SIZE__
	bne @tail
	ldx #$03
@shared:
	lda shared_backup,x
	sta numerrs,x
	dex
	bpl @shared
	ldx #UNDO_BREAKPOINT_BYTES-1
@break:	lda breakpoint_backup,x
	sta __debug_breakpoint_data,x
	dex
	bpl @break
	lda breakpoint_count
	sta dbg::numbreakpoints
	rts
.endproc

;*******************************************************************************
; GET CURRENT
; Query mapped errors at the current source line, including unnamed buffers.
; IN:
;  - src::activebuff: the buffer to check
;  - src::line:       the source line to check
; OUT:
;  - .A: error code (if one exists)
;  - .X: index of the error (if one exists)
;  - .C: set if the line has no mapped error
.proc get_current
	ldx numerrs
	beq @missing

	jsr current_owners
	ldx numerrs
	dex
@loop:	jsr matches_owner
	bne @next
	lda errlineslo,x
	cmp src::line
	bne @next
	lda errlineshi,x
	cmp src::line+1
	bne @next
	lda errcodes,x
	clc
	rts
@next:	dex
	bpl @loop
@missing:
	sec
	rts
.endproc

;*******************************************************************************
; REMOVE
; Removes an error entry, retaining the order of the remaining entries.
; IN:
;  - .X: index of the error to remove
; OUT:
;  - .X: unchanged
;  - r0-rf: unchanged
.proc remove
	txa
	pha
@loop:	inx
	cpx numerrs
	bcs @done
	lda errcodes,x
	sta errcodes-1,x
	lda errlineslo,x
	sta errlineslo-1,x
	lda errlineshi,x
	sta errlineshi-1,x
	lda errfileids,x
	sta errfileids-1,x
	jmp @loop
@done:	dec numerrs
	pla
	tax
	rts
.endproc

;*******************************************************************************
; MATCHES DISMISSED
; Match a dismissal to either cached identity of a buffer.
; IN:
;  - .X: index of the dismissal
;  - r4: primary owner ID
;  - r5: alternate debug file ID ($ff if none)
; OUT:
;  - .Z: set if the dismissal belongs to either owner
;  - .XY: unchanged
.proc matches_dismissed
@ownerid=r4
@fileid=r5
	lda dismissowners,x
	cmp @ownerid
	beq @done
	cmp #LIVE_BUFFER
	bcs @different
	cmp @fileid
	rts
@different:
	lda #1
@done:	rts
.endproc

;*******************************************************************************
; FIND DISMISSED
; Finds a dismissal for the given line and either owner.
; IN:
;  - r0-r1: source line to look up
;  - r4: primary owner ID
;  - r5: alternate debug file ID ($ff if none)
; OUT:
;  - .X: index of the dismissal (if one exists)
;  - .C: set if no matching dismissal exists
.proc find_dismissed
@line=r0
	ldx numdismissed
	beq @missing

	dex
@loop:	jsr matches_dismissed
	bne @next
	lda dismisslo,x
	cmp @line
	bne @next
	lda dismisshi,x
	cmp @line+1
	bne @next
	clc
	rts
@next:	dex
	bpl @loop

@missing:
	sec
	rts
.endproc

;*******************************************************************************
; REMOVE DISMISSED
; Removes a "dismissal"
; IN:
;  - .X: index of the dismissal to remove
; OUT:
;  - .X: unchanged
;  - r0-rf: unchanged
.proc remove_dismissed
	txa
	pha

@loop:	inx
	cpx numdismissed
	bcs @done
	lda dismisslo,x
	sta dismisslo-1,x
	lda dismisshi,x
	sta dismisshi-1,x
	lda dismissowners,x
	sta dismissowners-1,x
	jmp @loop
@done:	dec numdismissed
	pla
	tax
	rts
.endproc

;*******************************************************************************
; DISMISS SELECTED
; Remove one visible entry and saves it as a "dismissal" so that navigating back
; to the line does not redraw the dismissed error.
; IN:
;  - .X: index of the error to dismiss
; OUT:
;  - .C: set if the dismissal table is full (the error stays visible)
.proc dismiss_selected
@line=r0
@ownerid=r4
@fileid=r5
	txa
	pha			; save the error's index

	lda errfileids,x
	bmi @owner		; live error: it already names its buffer

	CALLMAIN dbgi::get_filename
	bcs @byfile
	CALLMAIN src::buffer_by_name
	bcs @byfile
	ora #LIVE_BUFFER
	bmi @owner		; branch always (LIVE_BUFFER is bit 7)

@byfile:
	pla
	pha			; peek at the error's index
	tax
	lda errfileids,x	; no open buffer owns it: keep the file ID

@owner: sta @ownerid
	lda #$ff
	sta @fileid		; no alternate owner ID to match
	pla
	tax			; restore the error's index
	pha
	lda errlineslo,x
	sta @line
	lda errlineshi,x
	sta @line+1
	jsr find_dismissed
	bcc @remove
	ldx numdismissed
	cpx #MAX_DISMISSED
	bcs @full
	lda @line
	sta dismisslo,x
	lda @line+1
	sta dismisshi,x
	lda @ownerid
	sta dismissowners,x
	inc numdismissed

@remove:
	pla
	tax
	jsr remove
	clc
	rts
@full:	pla
	CALLMAIN beep::short
	sec
	rts
.endproc

;*******************************************************************************
; DISMISS CURRENT
; Editor shortcut: dismiss all mapped errors at the cursor without moving it.
; IN:
;  - src::activebuff: the buffer containing the mapped errors
;  - src::line: the source line whose mapped errors to dismiss
.proc dismiss_current
@loop:	jsr get_current
	bcs @done
	jsr dismiss_selected
	bcc @loop
@done:	CALLMAIN edit::redrawline
	jmp refresh
.endproc

;*******************************************************************************
; UNDISMISS CURRENT
; RETURN releases all dismissals for the original line before it is split.
; IN:
;  - src::activebuff: the buffer containing the dismissals
;  - src::line: the original source line
.proc undismiss_current
@line=r0
	lda numdismissed
	beq @done
	jsr current_owners
	ldxy src::line
	stxy @line
@loop:	jsr find_dismissed
	bcs @done
	jsr remove_dismissed
	jmp @loop
@done:	rts
.endproc

;*******************************************************************************
; SET LIVE
; Replaces or removes a line's live error. Assembly errors are not cleared by
; a syntax-only check.
; IN:
;  - .XY: the source line to update
;  - .A: the error code (0 to clear the live error)
;  - r0: the source buffer number
; OUT:
;  - .C: set if a new mapped error did not fit
;  - livechanged: nonzero if a mapped error was added, changed, or removed
.proc set_live
@ownerid=r0
@linehi=r1
@linelo=r2
	pha
	lda #0
	sta livechanged
	txa
	pha
	tya
	pha
	lda @ownerid
	ora #LIVE_BUFFER
	sta @ownerid

	jsr getbyline

	bcs @append
	pla
	pla
	pla
	beq @remove
	cmp errcodes,x
	beq @ok
	sta errcodes,x
	inc livechanged
	clc
	rts
@remove:
	jsr remove
	inc livechanged
	clc
	rts

@append:
	ldx numerrs
	pla
	sta @linehi
	pla
	sta @linelo
	pla
	beq @ok
	cpx #MAX_ERRORS
	bcs @done
	sta errcodes,x
	lda @ownerid
	sta errfileids,x
	lda @linelo
	sta errlineslo,x
	lda @linehi
	sta errlineshi,x
	inc numerrs
	inc livechanged
@ok:	clc
@done:	rts
.endproc

;*******************************************************************************
; CHECK SLOTS
; Finds the pending definition slots belonging to one buffer.
; IN:
;   - .X: buffer number
; OUT:
;   - .X: first slot
;   - .Y: number of stored lines
.proc check_slots
	lda check_counts,x
	cmp #CHECK_SLOTS
	bcc :+
	lda #CHECK_SLOTS
:	tay
	txa
	asl
	asl
	tax
	rts
.endproc

;*******************************************************************************
; FIND PENDING DEFINITION
; Looks for a completed line in the active buffer's pending checks.
; IN:
;   - .X: buffer number
;   - r0-r1: physical line
; OUT:
;   - .C: set on a match
;   - .X: matching slot or the next slot
.proc find_pending_definition
@line = r0
	jsr check_slots
@next:	dey
	bmi @miss
	lda check_los,x
	cmp @line
	bne @advance
	lda check_his,x
	cmp @line+1
	beq @done
@advance:
	inx
	bne @next		; branch always
@miss:	clc
@done:	rts
.endproc

;*******************************************************************************
; DEFER DEFINITION
; Schedules a duplicate check for the completed source line.
; IN:
;   - src::line: line to validate in the active buffer
.export __errlog_defer_definition
.proc __errlog_defer_definition
	ldxy src::line
	lda src::activebuff
	; fall through to queue_definition
.endproc

;*******************************************************************************
; QUEUE DEFINITION
; Remembers a line to check when all source locations are current.
; IN:
;   - .A: open buffer number
;   - .XY: completed physical line
.proc queue_definition
@line = r0
	cmp src::numbuffers
	bcs @done
	sta check_owner
	stxy @line
	tax
	lda __discover_context,x
	and #CHECK_LINES
	bne @lookup
	sta check_counts,x
@lookup:
	jsr find_pending_definition
	bcs @schedule
	ldy check_owner
	lda check_counts,y
	cmp #CHECK_SLOTS
	bcs @all
	lda @line
	sta check_los,x
	lda @line+1
	sta check_his,x
	ldx check_owner
	inc check_counts,x
	bne @schedule

	; a burst exceeding the short list gets a full diagnostic pass
@all:	bne @schedule		; already marked for a full pass
	lda #CHECK_SLOTS+1
	sta check_counts,y
	lda __discover_context,y
	and #($ff-SCANNING)
	sta __discover_context,y

	; restart the scan if it has already passed this line
@schedule:
	ldxy @line
	cmpw __discover_next_line
	ldx check_owner
	lda __discover_context,x
	ora #CHECK_LINES
	bcs :+
	and #($ff-SCANNING)
:	sta __discover_context,x
@done:	rts
.endproc

;*******************************************************************************
; RECHECK DUPLICATES
; Revisits existing duplicate errors when another definition changes.
; IN:
;   - numerrs: number of mapped errors
.export __errlog_recheck_duplicates
.proc __errlog_recheck_duplicates
	lda #$00
	sta __discover_recheck
	ldx numerrs
@next:	dex
	bmi @done
	lda errcodes,x
	cmp #ERR_LABEL_ALREADY_DEFINED
	bne @next
	lda errfileids,x
	bpl @next
	txa
	pha
	lda errfileids,x
	and #$7f
	ldy errlineshi,x
	pha
	lda errlineslo,x
	tax
	pla
	jsr queue_definition
	pla
	tax
	jmp @next
@done:	rts
.endproc

;*******************************************************************************
; PENDING DEFINITION
; Tests whether the scan should hold or validate this line.
; IN:
;   - __discover_next_line: line being scanned
; OUT:
;   - .C: set for a pending line
.export __errlog_pending_definition
.proc __errlog_pending_definition
@line = r0
	ldxy __discover_next_line
	stxy @line
	ldx src::activebuff
	lda __discover_context,x
	and #CHECK_LINES
	beq @no
	lda check_counts,x
	cmp #CHECK_SLOTS+1
	bcs @done
	jmp find_pending_definition
@no:	clc
@done:	rts
.endproc

;*******************************************************************************
; CHECKED DUPLICATE
; Updates only the duplicate diagnostic for a completed line.
; IN:
;   - .A: duplicate error or zero
;   - __discover_next_line: checked physical line
.export __errlog_checked_duplicate
.proc __errlog_checked_duplicate
@line = r0
	ldx fmt::enable
	beq @done
	pha
	lda src::activebuff
	ora #LIVE_BUFFER
	ldxy __discover_next_line
	jsr getbyline
	bcs @missing
	cmp #ERR_LABEL_ALREADY_DEFINED
	bne @discard
	pla
	beq @store
	rts
@missing:
	pla
	beq @done
	pha
	lda numdismissed
	beq @add
	jsr current_owners
	ldxy __discover_next_line
	stxy @line
	jsr find_dismissed
	bcc @discard
@add:	pla
@store:	ldx src::activebuff
	stx @line
	ldxy __discover_next_line
	pha
	jsr set_live
	pla
	bcs @done
	ora #$01		; one for a removal, error code for a new duplicate
	ora check_notice
	sta check_notice
	rts
@discard:
	pla
@done:	rts
.endproc

;*******************************************************************************
; REPORT CHECKS
; Refreshes the open error log and reports a new duplicate after scanning.
; IN:
;   - check_notice: changes to live diagnostics since the last update
.export __errlog_report_checks
.proc __errlog_report_checks
	lda check_notice
	beq @done
	ldx #$00
	stx check_notice
	cmp #$01
	beq @refresh
	lda #ERR_LABEL_ALREADY_DEFINED
	CALLMAIN edit::typein_error
	CALLMAIN edit::refresh_status
@refresh:
	jmp refresh
@done:	rts
.endproc

;*******************************************************************************
; INSERTION MODE
; The editor scopes this mode around insertion of a blank line. Ordinary
; source edits split text and invalidate mapped errors on the split line.
; IN:
;  - .A: SPLIT_LINE, BLANK_ABOVE, or BLANK_BELOW
.proc insertion_mode
	sta insertmode
	rts
.endproc

;*******************************************************************************
; NEWLINE
; Inserts a newline and preserves the original one
; RETURN preserves the original line when it only opens a blank line above
; or below it. Splitting actual text still invalidates the split line.
; IN:
;  - .A: !0 to allow a split whose prefix fails syntax checking
;  - mem::linebuffer and the editor cursor: current line and insertion point
; OUT:
;  - .C: set if the newline could not be inserted
;  - .A: error code when .C is set
.proc newline
	jsr check_split
	bcc :+
	rts

:	ldxy zp::srccur
	cmpw zp::srccur2
	bne @clear

	; out of room; preemptively open gap to make sure insert succeeds
	CALLMAIN src::open_gap
	bcc @clear
	rts

@clear: jsr get_current
	bcs @classify		; if no error on line, continue
	jsr remove		; remove error for the line
	jmp @clear		; repeat til all errors are removed

@classify:
	CALLMAIN text::char_index
	cmp #$00			; was last char read a 0?
	beq @below			; if last char read was 0 -> end of line

	; find first non-whitespace char
@prefix:
	cpy #$00
	beq @above		; only whitespace before cursor: shift down
	dey
	lda mem::linebuffer,y
	cmp #' '
	beq @prefix		; eat whitespace
	cmp #$09
	beq @prefix		; eat whitespace
	lda #SPLIT_LINE
	beq @insert		; branch always

@above: lda #BLANK_ABOVE	; newline is at beginning of line
	skw
@below: lda #BLANK_BELOW	; newline is at end of line
@insert:
	sta newlinemode
	sta insertmode
	lda #$0d
	CALLMAIN src::insert	; insert the newline character
	php
	pha

	; reset the insertmode for the newline
	lda #SPLIT_LINE
	sta insertmode
	pla
	plp
	bcs @ret

	; did we insert at start of line?
	lda newlinemode
	cmp #BLANK_ABOVE
	bne @done
	lda zp::curx
	bne @done

	; newline at start of line, clear its contents
	ldx zp::cury
	sta mem::breakpoint_rows,x	; clear breakpoint in cleared row
	CALLMAIN draw::resetline
	lda zp::cury
	CALLMAIN scr::clrline		; physically clear it to
@done:	clc
@ret:	rts
.endproc

;*******************************************************************************
; CHECK SPLIT
; Checks a tentative prefix before splitting a line that has a breakpoint.
; Rejected splits leave the source and its breakpoints intact.
; IN:
;  - .A:             !0 to skip validation for a forced newline
;  - mem::linebuffer: current source line
;  - cursor:          position of the proposed split
; OUT:
;  - .C: set if the prefix is invalid
;  - .A: error code when .C is set
.proc check_split
	tax			; .A == 0?
	bne @ok			; if not, don't validate

	ldx dbg::numbreakpoints
	beq @ok
	ldx fmt::enable
	beq @ok			; validation is disabled
	CALLMAIN edit::currentfile
	bcs @ok
	CALLMAIN brkpt::getbyline
	bcs @ok			; no breakpoint to lose if validation fails
	CALLMAIN text::char_index
	cmp #$00
	beq @ok			; if end of line, use normal validation
	cpy #$00
	beq @ok			; opening above has no prefix to validate

	; save the full line and check the text before the split
	tya
	pha
	CALLMAIN text::savebuff	; discovery reads other lines for scope
	pla
	tax			; byte length of the temporary prefix
	lda #$00
	sta mem::linebuffer,x
	jsr validate_line

	; restore the full line and the result of the check
	php
	pha
	CALLMAIN text::restorebuff
	pla
	plp
	bcc @done

	; keep the prefix error instead of rechecking the unchanged full line
	ldx #NAV_NONE
	stx __errlog_navpending
@done:	rts
@ok:	RETURN_OK
.endproc

;*******************************************************************************
; CANCEL NEWLINE
; Called if validation fails to undo a newline that was inserted.
.proc cancel_newline
	lda #JOIN_LINES
	ldx newlinemode
	cpx #BLANK_BELOW		; was newline applied at end of line?
	bne :+
	lda #ERRLOG_DELETE_BELOW	; set mode to preserve breakpoint
:	sta deletemode

	CALLMAIN src::backspace		; delete newline
	lda #JOIN_LINES
	sta deletemode			; reset deletemode
	rts
.endproc

;*******************************************************************************
; INSERTED
; Called AFTER src::line advances. Splits invalidate the original line;
; opening above/below preserves it. Shift all subsequent source lines.
; IN:
;  - src::activebuff: the buffer being edited
;  - src::line: the source line after the inserted newline
;  - insertmode: SPLIT_LINE, BLANK_ABOVE, or BLANK_BELOW
; OUT:
;  - insertmode: reset to SPLIT_LINE
.proc inserted
@line=r0
@preserve=r3
@offset=r2
	jsr current_owners
	lda insertmode
	sta @preserve		; preserve text when opening a blank line
	lda #SPLIT_LINE
	sta insertmode		; consume the mode before another source edit
	ldxy src::line
	stxy @line
	lda @line
	bne :+
	dec @line+1
:	dec @line		; original line that was split

	lda #$01
	sta @offset
	jsr __jump_shift

	lda @preserve
	cmp #BLANK_ABOVE
	bne @shift

	; keep the unchanged line eligible for deferred validation
	lda #$80
	sta __errlog_editpending

	; shift the original line along with the lines below it
	lda @line
	bne :+
	dec @line+1
:	dec @line
@shift:
	jmp edit_lines
.endproc

;*******************************************************************************
; DELETE LINEBREAK
; Remove the separator after the editor has cleared a line. Preserve
; the unchanged neighbor's errors, and reset the mode even for an empty buffer.
; IN:
;  - .A: DELETE_ABOVE (first line) or DELETE_BELOW (any later line)
.proc delete_linebreak
	sta deletemode
	jsr clear_line_state
	lda deletemode
	cmp #DELETE_ABOVE
	bne @below
	CALLMAIN src::delete
	jmp @done
@below:
	CALLMAIN src::backspace
@done:
	lda #JOIN_LINES
	sta deletemode
	rts
.endproc

;*******************************************************************************
; DELETED
; Invalidates joined text (or just the deleted line for whole-line deletion)
; and shifts later entries up.
; IN:
;  - src::activebuff: the buffer being edited
;  - src::line: the surviving joined line
.proc deleted
	lsr __discover_valid	; the joined line can precede the checkpoint
@line=r0
@preserve=r3
@offset=r2
	jsr current_owners
	lda deletemode
	sta @preserve
	lda #JOIN_LINES
	sta deletemode

	ldxy src::line
	stxy @line
	lda @preserve
	beq @shift
	cmp #DELETE_ABOVE
	beq @above
	incw @line
	jsr clear_line_dismissals
	decw @line
	jmp @shift
@above:
	jsr clear_line_dismissals
	decw @line
@shift:	lda #$ff
	sta @offset

	jsr __jump_shift
	; fall through
.endproc

;*******************************************************************************
; EDIT LINES
; Shifts mapped errors, dismissals and breakpoints after an insertion/deletion.
; Invalidate both sides of a join; syntax/assembly results there are stale.
; IN:
;  - r2:    line offset ($01 for insertion, $ff for deletion)
;  - r0-r1: affected line (entries after it are shifted)
;  - r3:    nonzero to preserve mapped errors on the affected line
;  - r4:    primary owner ID
;  - r5:    alternate debug file ID ($ff if none)
.proc edit_lines
	jsr shift_pending_checks
	jsr edit_annotations
	jmp shift_dismissed
.endproc

;*******************************************************************************
; SHIFT PENDING CHECKS
; Follows completed lines through inserted and deleted newlines.
; IN:
;   - r0-r1: last unshifted line
;   - r2: signed line offset
.proc shift_pending_checks
@line = r0
@delta = r2
	ldx src::activebuff
	lda __discover_context,x
	and #CHECK_LINES
	beq @done
	jsr check_slots
@next:	dey
	bmi @done

	; skip slots at or before the last unshifted line
	lda @line
	cmp check_los,x
	lda @line+1
	sbc check_his,x
	bcs @advance

	lda @delta
	bmi @up
	inc check_los,x
	bne @advance
	inc check_his,x
	bne @advance		; branch always
@up:	lda check_los,x
	bne :+
	dec check_his,x
:	dec check_los,x
@advance:
	inx
	bne @next		; branch always
@done:	rts
.endproc

;*******************************************************************************
; EDIT ANNOTATIONS
; Shifts and/or removes mapped-errors and breakpoints as needed.
; Other files and address-only breakpoints are unaffected. Scratch inputs are
; as for edit_lines; an offset of zero removes just the affected line's entries.
; IN:
;   - r5: id of file that was edited
; CLOBBERS:
;   - zp::util+3: table index (available throughout source edit callbacks)
.proc edit_annotations
@fileid=r5
@index=zp::util+3	; table index saved before map_edited_line uses .XY
	CALL FINAL_BANK_SYMBOLS, lbl::queue_edit
	ldx numerrs
	beq @breakpoints

;-------------------------------------------------------------------------------
	dex
@errors:
	jsr matches_owner
	bne @next_error
	stx @index
	lda errlineslo,x
	ldy errlineshi,x
	tax
	jsr map_edited_line

	txa
	ldx @index		; restore the table index without changing carry
	bcs @remove_error
	sta errlineslo,x
	tya
	sta errlineshi,x
	jmp @next_error
@remove_error:
	jsr remove
@next_error:
	dex
	bpl @errors

;-------------------------------------------------------------------------------
@breakpoints:
	lda @fileid
	cmp #$ff
	beq @done
	ldx dbg::numbreakpoints
	beq @done
	dex

@l0:	lda dbg::breakpoint_fileids,x
	cmp @fileid
	bne @next
	stx @index
	lda dbg::breakpoint_lineslo,x
	ldy dbg::breakpoint_lineshi,x
	tax
	jsr map_edited_line

	txa
	ldx @index
	bcs @remove_breakpoint
	sta dbg::breakpoint_lineslo,x
	tya
	sta dbg::breakpoint_lineshi,x
	jmp @next

@remove_breakpoint:
	CALLMAIN dbg::removebreakpointbyid
	ldx @index		; breakpoint removal leaves this scratch byte intact
@next:	dex
	bpl @l0

@done:	rts
.endproc

;*******************************************************************************
; MAP EDITED LINE
; Invalidates split/joined lines and shifts later lines.
; IN:
;  - .XY:   entry's line number
;  - r0-r1: affected line
;  - r2:    offset ($01=INSERT, $ff=DELETE, $00 clear without shifting)
;  - r3:    nonzero to preserve entries on the affected line
; OUT:
;  - .XY: mapped line number
;  - .C:  set if the entry must be removed
; CLOBBERS:
;  - .A
.proc map_edited_line
@line=r0
@offset=r2
@preserve=r3
	cpy @line+1
	bcc @keep
	bne @later
	cpx @line
	bcc @keep
	bne @later
	lda @preserve
	beq @remove

@keep:	RETURN_OK

@remove:
	sec
	rts

@later: lda @offset
	beq @keep
	bmi @up
	inx
	bne @mapped
	iny

@mapped:
	clc
	rts

@up:	cpx #0
	bne :+
	dey
:	dex
	cpy @line+1
	bne @mapped
	cpx @line
	bne @mapped
	; The second side of a join (or the deleted whole line) shifted onto
	; the affected line. CPX left carry set: discard its entry.
	rts
.endproc

;*******************************************************************************
; SHIFT DISMISSED
; Shifts any "dismissed" errors.
; Unlike mapped errors, "dismissals" need to survive changes to the affected
; line.
; IN:
;  - r0-r1: affected line (entries after it are shifted)
;  - r2:    line offset ($01 for insertion, $ff for deletion)
;  - r4:    primary owner ID
;  - r5:    alternate debug file ID ($ff if none)
.proc shift_dismissed
@line=r0
@offset=r2
	ldx numdismissed
	beq @done

	dex
@loop:	jsr matches_dismissed
	bne @next
	lda dismisshi,x
	cmp @line+1
	bcc @next
	bne @later
	lda dismisslo,x
	cmp @line
	bcc @next
	beq @next

@later: ; increment the dismissal's line #
	lda @offset
	bmi @up
	inc dismisslo,x
	bne @next
	inc dismisshi,x
	jmp @next

@up:	; decrement the dismissal's line #
	lda dismisslo,x
	bne :+
	dec dismisshi,x
:	dec dismisslo,x
@next:	dex
	bpl @loop

@done:	rts
.endproc

;*******************************************************************************
; CLEAR LINE STATE
; Called upon line deletion. Removes all breakpoints/errors belonging to the
; affected line.
.proc clear_line_state
@line=r0
@offset=r2
@preserve=r3
	jsr current_owners
	ldxy src::line
	stxy @line

	lda #$00
	sta @offset
	sta @preserve
	jsr edit_annotations

	jmp clear_line_dismissals
.endproc

;*******************************************************************************
; CLEAR LINE DISMISSALS
; Removes dismissals for one line without changing its neighbors
; IN:
;  - r0-r1: source line
;  - r4: live buffer owner
;  - r5: alternate debug file owner
.proc clear_line_dismissals
@loop:	jsr find_dismissed
	bcs @done
	jsr remove_dismissed
	jmp @loop
@done:	rts
.endproc

;*******************************************************************************
; CLOSE BUFFER
; Called before a source buffers closes. Drops this buffer's mapped errors and
; dismissals and decrements live "owner IDs" above it
; IN:
;  - src::activebuff: buffer being closed (before buffer IDs compact)
.proc close_buffer
	lda numerrs		; a scratch definition may disappear
	sta __discover_recheck
	lsr __discover_valid	; buffer numbers may be reused or compacted
@ownerid=r0
	ldx src::activebuff
@counts:
	cpx #MAX_SOURCES-1
	bcs @slots
	lda check_counts+1,x
	sta check_counts,x
	inx
	bne @counts
@slots:	lda src::activebuff
	asl
	asl
	tax
@move:	cpx #(MAX_SOURCES-1)*CHECK_SLOTS
	bcs @closed
	lda check_los+CHECK_SLOTS,x
	sta check_los,x
	lda check_his+CHECK_SLOTS,x
	sta check_his,x
	inx
	bne @move
@closed:
	jsr __jump_close
	CALL FINAL_BANK_DEBUG, dbgi::close_source
	lda #NAV_NONE
	sta __errlog_navpending
	sta __errlog_editpending
	lda src::activebuff
	ora #LIVE_BUFFER	; OR to mark as "live" (not-debug id) buffer
	sta @ownerid

;------------------------------------------------------------------------------
; shift errors
	ldx numerrs
	beq @dismissals
	dex

@loop:	lda errfileids,x
	cmp @ownerid
	bcc @next
	bne @shift
	jsr remove
	jmp @next
@shift:	dec errfileids,x
@next:	dex
	bpl @loop

;------------------------------------------------------------------------------
; shift dismissals
@dismissals:
	ldx numdismissed
	beq @done
	dex

@loopdismiss:
	lda dismissowners,x
	cmp @ownerid
	bcc @nextdismiss
	bne @shiftdismiss
	jsr remove_dismissed
	jmp @nextdismiss
@shiftdismiss:
	dec dismissowners,x

@nextdismiss:
	dex
	bpl @loopdismiss

@done:	rts
.endproc

;*******************************************************************************
; REFRESH
; Refresh an already-open error window without stealing focus from others.
.proc refresh
	lda gui::active_type
	cmp #GUI_ERRLOG
	bne @done
	lda numerrs
	bne :+
	JUMPMAIN gui::close
:	JUMPMAIN gui::refresh
@done:	rts
.endproc

;*******************************************************************************
; SHOW
; Display live errors without entering the window's keyboard loop.
.proc show
	lda numerrs
	beq refresh
	ldxy #menu
	JUMPMAIN gui::select
.endproc

;*******************************************************************************
; CHECK LINE
; Verify the current line and replace its live error.  Returns the result
; of the verification assembly pass as well.
; IN:
;  - mem::linebuffer: source text to check
;  - src::activebuff: buffer containing the line
;  - src::line:       source line being checked
; OUT:
;  - .A:          token type/error (0 if checking was skipped)
;  - .C:          set on syntax error
;  - livechanged: nonzero if the live error changed
.proc check_line
	ldx #MAX_LINE_LEN+1
	; fall through to validate_line
.endproc

;*******************************************************************************
; VALIDATE LINE
; Checks the displayed text and records an entry if it contains an error
; IN:
;   - .X: maximum source bytes to check for definitions
;   - mem::linebuffer: text to check
; OUT:
;   - .A: token type or error
;   - .C: set on error
.proc validate_line
@line=r0
	stx check_length
	lda #$00
	sta __errlog_editpending
	lda fmt::enable
	beq @skip
	lda numdismissed
	beq @check
	jsr current_owners
	ldxy src::line
	stxy @line
	jsr find_dismissed
	bcs @check

@skip:	lda check_length
	CALL FINAL_BANK_SYMBOLS, discover::finish_prefix
	lda #0
	sta livechanged
	RETURN_OK

@check:
	; fall through to the syntax-only validator
.endproc

;*******************************************************************************
; CHECK SYNTAX
; Updates the current line's live diagnostic without changing assembly errors
; IN:
;  - mem::linebuffer: source text to check
;  - src::activebuff: buffer containing the line
;  - src::line: source line being checked
;  - zp::verify: nonzero for syntax-only validation
; OUT:
;  - .A: token type or error code
;  - .C: set on syntax error
.proc check_syntax
@buffer=r0
	ldxy #mem::linebuffer
	lda #FINAL_BANK_MAIN
	CALLMAIN asm::tokenize
	bcs @result

	; check definitions in the part of the line that parsed
	pha			; keep the token type for formatting
	lda check_length
	CALL FINAL_BANK_SYMBOLS, discover::finish_prefix
	pla
	clc
@result:
	php
	pha
	bcs :+
	lda #0
:	ldx src::activebuff
	stx @buffer
	ldxy src::line
	jsr set_live
	bcc :+
	lda #$01
	sta __errlog_recheck_full
:
	pla
	plp
	rts
.endproc

;*******************************************************************************
; CLEAR LIVE CHANGED
; Removes stale live errors on lines marked by undo/redo replay
; IN:
;  - .XY: first candidate line
;  - r0-r1: last candidate line
;  - src::activebuff: buffer to recheck
;  - undo line bitmap: changed lines in the restored source
.export __errlog_clear_live_changed
.proc __errlog_clear_live_changed
@last=r0
@first=r2
@owner=r4
	stxy @first
	lda src::activebuff
	ora #LIVE_BUFFER
	sta @owner
	ldx numerrs
	beq @done
	dex
@loop:	lda errfileids,x
	cmp @owner
	bne @next
	; avoid a bitmap bank call for errors outside the edited bounds
	lda errlineshi,x
	cmp @first+1
	bcc @next
	bne @lastline
	lda errlineslo,x
	cmp @first
	bcc @next
@lastline:
	lda errlineshi,x
	cmp @last+1
	bcc @changed
	bne @next
	lda @last
	cmp errlineslo,x
	bcc @next
@changed:
	CHANGED_ENTRY errlineslo, errlineshi
	beq @next
	jsr remove
@next:	dex
	bpl @loop
@done:	rts
.endproc

;*******************************************************************************
; RECHECK LINE
; Validates restored text without formatting and respects restored dismissals
; IN:
;  - mem::linebuffer: restored source line
;  - src::activebuff: buffer containing the line
;  - src::line: source line being checked
; OUT:
;  - zp::verify: preserved
.export __errlog_recheck_line
.proc __errlog_recheck_line
@line=r0
	jsr current_owners
	ldxy src::line
	stxy @line
	jsr find_dismissed
	bcc @done
	lda zp::verify
	pha
	lda #$01
	sta zp::verify
	lda #MAX_LINE_LEN+1
	sta check_length
	jsr check_syntax
	pla
	sta zp::verify
@done:	lda #NAV_NONE
	sta __errlog_editpending
	sta __errlog_navpending
	rts
.endproc

;*******************************************************************************
; BEFOREKEY
; Snapshot an editor key's starting position without disturbing its arguments.
; Only edited lines are checked upon leaving. Source edits cancel navpending
; and set editpending in src::mark_dirty. RETURN (breaking/ending line)
; forces validation.
; IN:
;  - .A: the editor key to handle
; OUT:
;  - .AXY: unchanged
;  - .P: unchanged
;  - navpending: NAV_NONE, NAV_CHECK_ON_LEAVE, or NAV_CHECK_ON_RETURN
; CLOBBERS:
;  - navkey, navbuffer, navline, navpos
.proc before_key
	; save registers
	php
	jsr __undo_key_begin
	pha
	sta navkey		; keep the key for the checks below
	txa
	pha
	tya
	pha

	CALL FINAL_BANK_SYMBOLS, lbl::begin_edits

	lda #NAV_NONE
	sta __errlog_navpending
	lda zp::verify
	beq @done
	lda src::activebuff
	cmp #MAX_SOURCES
	bcs @done
	sta navbuffer		; set buffer we're on BEFORE key is handled

	lda fmt::enable
	beq @edited
	lda navkey
	cmp #K_RETURN
	beq @return		; set navpending to check always (RETURN)
	cmp #K_FORCE_NEWLINE
	beq @return		; same as RETURN - always check
@edited:
	lda __errlog_editpending
	beq @done		; don't validate motion from unchanged lines
	lda #NAV_CHECK_ON_LEAVE
	bne @cont		; branch always (only check if we leave line)

@return:
	jsr undismiss_current
	lda #NAV_CHECK_ON_RETURN
@cont:	sta __errlog_navpending	; set navpending to check if we leave the line
	ldxy src::line
	stxy navline		; set line we're on BEFORE key is handled
	CALLMAIN src::pos
	stxy navpos		; save source position before handling key too

@done:	; restore registers
	pla
	tay
	pla
	tax
	pla
	plp
	rts
.endproc

;*******************************************************************************
; AFTER KEY
; After navigation, check an edited departed line using its source text. Preserve
; the destination buffer, source/cursor position and line buffer. No formatting
; or beep: an invalid line must not prevent the user from navigating away.
; IN:
;  - navpending: the pending validation state from before_key
;  - navbuffer, navline, navpos: the position saved before the key
; OUT:
;  - navpending: NAV_NONE
;  - mem::linebuffer: restored to the destination line's text
; CLOBBERS:
;  - r0-r5, navrow, navdest, livechanged
.proc after_key
	jsr after_key_impl
	CALL FINAL_BANK_SYMBOLS, lbl::end_edits
	jmp __undo_key_commit
.endproc

;*******************************************************************************
; AFTER KEY IMPL
; Validates a departed source line using the saved navigation snapshot
; IN:
;  - navpending: pending validation state
; OUT:
;  - navpending: NAV_NONE
.proc after_key_impl
@delta=r0
	ldx __errlog_navpending
	bne :+
	rts

:	lda #NAV_NONE
	sta __errlog_navpending
	cpx #NAV_CHECK_ON_RETURN
	beq @check
	lda src::activebuff
	cmp navbuffer
	bne @check
	lda src::line
	cmp navline
	bne @check
	lda src::line+1
	cmp navline+1
	bne @check
	rts			; stayed on the same line: no validation

@check:	lda navbuffer
	cmp src::numbuffers
	bcc :+
	rts

:	; find the line we left and see if it's still visible
	; (it may have scrolled offscreen, or be in a different buffer)
	lda #$ff		; -1
	sta navrow
	lda src::activebuff
	cmp navbuffer
	bne @save
	sec

	; @delta = navline - srcline
	lda navline
	sbc src::line
	sta @delta
	lda navline+1
	sbc src::line+1
	sta @delta+1
	clc

	; .X = @delta + cury
	lda @delta
	adc zp::cury
	tax
	lda @delta+1
	adc #0
	bne @save

	; is .X on screen?
	cpx edit::height
	beq @visible
	bcs @save

@visible:
	stx navrow

@save:  CALLMAIN text::savebuff
	lda src::activebuff
	sta navdest		; buffer to return to
	CALLMAIN src::pushp	; destination source position

	lda navbuffer
	cmp src::activebuff
	beq :+
	CALLMAIN src::setbuff
:

	ldxy navpos
	CALLMAIN src::goto
	CALLMAIN src::home

	CALLMAIN src::get
	jsr check_line
	bcc :+
	CALL FINAL_BANK_SYMBOLS, discover::finish_line
	sec
:
	php			; save the syntax result over the restore
	lda livechanged
	beq @restore
	lda navrow		; is line still on screen?
	bmi @restore		; if not, continue

	; redraw the line that was navigated from
	lda zp::cury
	pha
	lda navrow
	sta zp::cury
	CALLMAIN edit::redrawline
	pla
	sta zp::cury

@restore:
	; restore both source cursors (the current source position and the
	; previous one before the key was handled)
	ldxy navpos
	CALLMAIN src::goto
	lda navdest
	cmp src::activebuff
	beq :+
	CALLMAIN src::forceset
:
	CALLMAIN src::popgoto
	CALLMAIN text::restorebuff
	plp				; restore the syntax result

	lda livechanged			; .C is untouched by LDA
	beq @done
	bcc @valid
	jmp show

@valid:	jmp refresh
@done:	rts
.endproc
