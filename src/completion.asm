.include "border.inc"
.include "config.inc"
.include "discovery.inc"
.include "draw.inc"
.include "edit.inc"
.include "errors.inc"
.include "key.inc"
.include "keycodes.inc"
.include "labels.inc"
.include "layout.inc"
.include "limits.inc"
.include "macros.inc"
.include "memory.inc"
.include "ram.inc"
.include "screen.inc"
.include "source.inc"
.include "text.inc"
.include "zeropage.inc"
.macpack longbranch

.ifdef vic20
BANKED_SEG "VIEWERS", FINAL_BANK_VIEWERS
.else
BANKED_CODE "DBGUI", FINAL_BANK_DBGUI
.endif

RIGHT_COL = SCREEN_WIDTH-1
NAME_WIDTH = RIGHT_COL-1

; Modal scratch is live only after discovery and indexing have finished.
; The symbol reader uses the preceding page for lbl::namebuffer.
prefix       = mem::spare+$300
first        = prefix+MAX_LABEL_LEN+1	; first matching index
limit        = first+2			; exclusive range end
page         = limit+2			; index on first visible menu row
low          = page+2
high         = low+2
mid          = high+2
upper        = mid+2
hidden       = upper+1		; implicit qualifier before a local @ label
length       = hidden+1		; qualified prefix length
top          = length+1
rows         = top+1
selected     = rows+1		; selection relative to top
row          = selected+1	; physical row being drawn
display_from = row+1
clipped      = display_from+1
frame_top    = clipped+1
frame_end    = frame_top+1
colors       = frame_end+1
.assert colors+SCREEN_HEIGHT <= mem::spareend, lderror, "completion scratch"

;*******************************************************************************
; OPEN
; Offers indexed symbols matching the source bytes before the insert cursor.
; IN:
;   - zp::srcx: byte column in the active source line
;   - zp::cury: active editor row
.export __completion_open
.proc __completion_open
	lda edit::height
	beq @empty
	bmi @empty
	cmp zp::cury
	bcs @lookup
@empty:	rts

@lookup:
	CALL FINAL_BANK_MACROS, discover::refresh
	CALL FINAL_BANK_SYMBOLS, lbl::flush_edits
	jsr read_prefix
	jcs @missing

	; find the consecutive alphabetical indexes sharing this prefix
	ldxy #$0000
	stxy low
	lda #$00
	sta upper
	jsr bound
	ldxy low
	stxy first
	stxy page
	inc upper
	jsr bound
	ldxy low
	stxy limit
	cmpw first
	jeq @missing

	jsr place
	; keep the new part of a long prefix in view on the first page
	lda length
	sec
	sbc #NAME_WIDTH/2
	bcc :+
	cmp hidden
	bcs @column
:	lda hidden
@column:
	sta display_from
	lda #$00
	sta selected
	jsr save_rows
	jsr draw_frame
	jsr draw_page

@key:	CALLMAIN key::waitch
	cmp #K_RETURN
	jeq @accept
	cmp #K_QUIT
	jeq @cancel
	cmp #K_WIN_CLOSE
	jeq @cancel
	CALLMAIN key::isdown
	beq @down
	CALLMAIN key::isup
	beq @up
	cmp #K_LEFT
	beq @left
	cmp #K_RIGHT
	bne @key
	lda clipped
	beq @key
	lda display_from
	clc
	adc #NAME_WIDTH-2
	bne @pan
@left:	lda display_from
	cmp hidden
	beq @key
	sec
	sbc #NAME_WIDTH-2
	bcc :+
	cmp hidden
	bcs @pan
:	lda hidden
@pan:	sta display_from
	jmp @redraw

	; move the window only when the highlight reaches an edge
@up:	lda selected
	beq @scrollup
	jsr toggle_selection
	dec selected
	bpl @highlight
@scrollup:
	ldxy page
	cmpw first
	beq @key
	decw page
	jmp @redraw

@down:	lda selected
	clc
	adc #$01
	jsr page_index
	cmpw limit
	jcs @key
	ldx selected
	inx
	cpx rows
	beq @scrolldown
	jsr toggle_selection
	inc selected
@highlight:
	jsr toggle_selection
	jmp @key

@scrolldown:
	incw page
@redraw:
	jsr draw_page
	jmp @key

@accept:
	jsr restore_rows
	lda selected
	jsr page_index
	jsr read_name
	jmp apply

@cancel:
	jmp restore_rows
@missing:
	ldx #@msg_end-@msg-1
:	lda @msg,x
	sta mem::statusinfo,x
	dex
	bpl :-
	rts

;-------------------------------------------------------------------------------
@msg:	.byte "no matching symbols",0
@msg_end:
.endproc

;*******************************************************************************
; READ PREFIX
; Copies the identifier before the cursor and qualifies a leading local @.
; OUT:
;   - prefix: lookup bytes in source case
;   - length: qualified byte count
;   - hidden: implicit qualifier length
;   - .C: set if the prefix is too long or its context is unavailable
.proc read_prefix
	ldx zp::srcx
	cpx #MAX_LINE_LEN+1
	bcs @done
@left:	cpx #$00
	beq @start
	lda mem::linebuffer-1,x
	CALL FINAL_BANK_DEBUG, discover::identifier_char
	bcs @start
	dex
	bne @left

@start:	ldy #$00
	cpx zp::srcx
	beq @copy
	lda mem::linebuffer,x
	cmp #'@'
	bne @copy
	txa
	pha
	CALL FINAL_BANK_DEBUG, discover::local_prefix
	pla
	tax
	bcs @done

@copy:	sty hidden
@scope:	dey
	bmi @word
	lda mem::asmbuffer,y
	sta prefix,y
	jmp @scope

@word:	ldy hidden
@next:	cpx zp::srcx
	beq @end
	cpy #MAX_LABEL_LEN
	bcs @done
	lda mem::linebuffer,x
	CALL FINAL_BANK_DEBUG, discover::identifier_char
	sta prefix,y
	iny
	inx
	bne @next
@end:	sty length
	clc
@done:	rts
.endproc

;*******************************************************************************
; READ NAME
; Reads a symbol from the alphabetical index.
; IN:
;   - .XY: 16-bit alphabetical index
; OUT:
;   - lbl::namebuffer: full, terminated symbol name
.proc read_name
@dst = r0
	CALLMAIN lbl::id_by_alpha_index
	lda #<lbl::namebuffer
	sta @dst
	lda #>lbl::namebuffer
	sta @dst+1
	JUMPMAIN lbl::getname
.endproc

;*******************************************************************************
; BOUND
; Bisects the sorted index for the first or past-last prefix match.
; IN:
;   - low: initial lower bound
;   - upper: zero to include equal prefixes, one to skip them
; OUT:
;   - low: resulting alphabetical index
.proc bound
	ldxy lbl::indexed_count
	stxy high
@next:	ldxy low
	cmpw high
	beq @done
	add16 high
	tya
	lsr
	tay
	txa
	ror
	tax
	stxy mid
	jsr read_name
	ldy #$00
@cmp:	cpy length
	beq @equal
	lda lbl::namebuffer,y
	cmp prefix,y
	bcc @after
	bne @before
	iny
	bne @cmp

@equal:	lda upper
	bne @after
@before:
	ldxy mid
	stxy high
	jmp @next
@after:	ldxy mid
	stxy low
	incw low
	jmp @next
@done:	rts
.endproc

;*******************************************************************************
; PLACE
; Fits the menu beside the cursor on the side with more editor rows.
; OUT:
;   - frame_top: first covered row
;   - frame_end: first row after the menu
;   - top: first symbol row
;   - rows: visible match count
.proc place
	lda edit::height
	sec
	sbc zp::cury
	cmp zp::cury
	php			; carry set when the lower side is larger or tied
	bcs :+
	lda zp::cury
:	ldy #0			; keep side borders alone in very short panes
	cmp #3
	bcc :+
	sbc #2			; reserve both horizontal borders
	iny
:	sty frame_top		; border height until placement is known
	sta rows
	ldxy limit
	sub16 first
	cpy #$00
	bne :+
	cpx rows
	bcs :+
	stx rows
:	lda zp::cury
	plp
	bcc @above
	adc frame_top		; carry set, skip cursor and upper border
	bne @set
@above:	sec
	sbc rows
	sbc frame_top
@set:	sta top
	clc
	adc rows
	adc frame_top
	sta frame_end
	lda top
	sec
	sbc frame_top
	sta frame_top
	rts
.endproc

;*******************************************************************************
; PAGE INDEX
; Converts a row offset to an alphabetical index.
; IN:
;   - .A: row relative to the top of the menu
; OUT:
;   - .XY: corresponding symbol index
.proc page_index
	clc
	adc page
	tax
	lda page+1
	adc #$00
	tay
	rts
.endproc

;*******************************************************************************
; SAVE ROWS
; Backs up the characters and palette index of each covered source row.
.proc save_rows
	lda frame_top
	sta row
@loop:	ldx row
	lda mem::rowcolors_idx,x
	sta colors,x
	txa
	CALLMAIN scr::save_row
	ldx row
	CALLMAIN draw::resetline
	jsr next_frame_row
	bcc @loop
	rts
.endproc

;*******************************************************************************
; RESTORE ROWS
; Restores each saved palette index and the original contents of its row.
.proc restore_rows
	lda frame_top
	sta row
@loop:	ldx row
	lda colors,x
	CALLMAIN draw::hline
	lda row
	CALLMAIN scr::restore_row
	jsr next_frame_row
	bcc @loop
	rts
.endproc

;*******************************************************************************
; NEXT FRAME ROW
; Advances the iterator over all rows covered by the frame.
; OUT:
;   - .C: set at the end of the frame
.proc next_frame_row
	inc row
	lda row
	cmp frame_end
	rts
.endproc

;*******************************************************************************
; DRAW FRAME
; Draws the upper and lower edges when the pane has room for both.
.proc draw_frame
	lda frame_top
	cmp top
	beq @done
	ldx #BORDER_TL
	ldy #BORDER_TR
	CALLMAIN draw::border
	lda frame_end
	sec
	sbc #1
	ldx #BORDER_BL
	ldy #BORDER_BR
	JUMPMAIN draw::border
@done:	rts
.endproc

;*******************************************************************************
; NEXT ROW
; Advances the row iterator.
; OUT:
;   - .C: set at the end of the menu
.proc next_row
	inc row
	lda row
	sec
	sbc top
	cmp rows
	rts
.endproc

;*******************************************************************************
; DRAW PAGE
; Draws the visible matches and highlights the selected row.
.proc draw_page
	lda #$00
	sta clipped
	lda top
	sta row
	lda #$00
@loop:	jsr page_index
	jsr read_name
	; keep shorter names visible when paging through longer neighbors
	tya
	sec
	sbc #NAME_WIDTH
	bcc @start
	cmp hidden
	bcc @start
	beq @start
	clc
	adc #$01		; final page reserves a column for the left arrow
	cmp display_from
	bcc :+
	lda display_from
:	tay
	cpy hidden
	beq @start
	lda #'<'
	sta mem::asmbuffer+1
	ldx #2
	bne @name
@start:	ldy hidden
	ldx #1
@name:	lda lbl::namebuffer,y
	beq @pad
	sta mem::asmbuffer,x
	iny
	inx
	cpx #RIGHT_COL
	bcc @name
	lda lbl::namebuffer,y
	beq @put
	inc clipped
	lda #'>'
	sta mem::asmbuffer-1,x
	bne @put
@pad:	lda #' '
:	sta mem::asmbuffer,x
	inx
	cpx #RIGHT_COL
	bcc :-
@put:	lda #BORDER_VBAR
	sta mem::asmbuffer
	sta mem::asmbuffer+RIGHT_COL
	lda row
	ldxy #mem::asmbuffer
	CALLMAIN text::puts
	jsr next_row
	bcc @loop
	; fall through to toggle_selection
.endproc

;*******************************************************************************
; TOGGLE SELECTION
; Reverses the selected row between its two vertical borders.
.proc toggle_selection
	lda selected
	clc
	adc top
	ldy #1
	ldx #RIGHT_COL
	JUMPMAIN scr::rvsline_part_physical
.endproc

;*******************************************************************************
; APPLY
; Replaces the rest of the cursor word, preserving the typed prefix and tail.
; IN:
;   - lbl::namebuffer: selected symbol
;   - length: bytes of the selected name already matched
.proc apply
	; a full display line may be the clipped prefix of a longer source line
	CALLMAIN text::linelen
	cpx #MAX_LINE_LEN
	bcc @spelling
	lda #MAX_LINE_LEN+1
	sec
	sbc zp::srcx
	sta tail
	ldxy #mem::linebuffer2
	CALLMAIN src::readspan
	cpy tail
	bcc @spelling
	lda #ERR_LINE_TOO_LONG
	JUMPMAIN edit::typein_error

@spelling:
	; find the end of the old identifier and stage the proposed line
	ldx zp::srcx
	stx original_x
@tail:	lda mem::linebuffer,x
	CALL FINAL_BANK_DEBUG, discover::identifier_char
	bcs @stage
	inx
	bne @tail

@stage:	stx tail
	CALLMAIN text::savebuff
	ldx zp::srcx
	ldy length
@suffix:
	lda lbl::namebuffer,y
	beq @endname
	cpx #MAX_LINE_LEN
	jcs @too_long
	sta mem::linebuffer,x
	inx
	iny
	bne @suffix
@endname:
	stx new_end
	ldy tail
@rest:	lda mem::linesave,y
	sta mem::linebuffer,x
	beq @width
	cpx #MAX_LINE_LEN
	bcs @too_long
	inx
	iny
	bne @rest

@width:	CALLMAIN text::rendered_line_len
	bcs @too_long

	; accepting the existing spelling only advances the cursor
	ldx new_end
	cpx tail
	bne @capacity
@same:	cpx original_x
	beq @advance
	dex
	lda mem::linebuffer,x
	cmp mem::linesave,x
	beq @same
	bne @capacity
@advance:
	ldx zp::srcx
	cpx new_end
	beq @redraw
	CALLMAIN src::next
	jmp @advance

	; check space before making the first change to source
@capacity:
	lda new_end
	sec
	sbc zp::srcx
	CALL FINAL_BANK_DEBUG, src::can_insert
	bcs @full
	ldx zp::srcx
@insert:
	cpx new_end
	beq @remove
	lda mem::linebuffer,x
	CALLMAIN src::insert
	ldx zp::srcx
	jmp @insert

@remove:
	lda tail
	sec
	sbc original_x
	sta tail
	beq @redraw
@del:	CALLMAIN src::delete
	dec tail
	bne @del
@redraw:
	CALLMAIN edit::sync_cur
	JUMPMAIN edit::redrawline

@too_long:
	lda #ERR_LINE_TOO_LONG
	bne @error
@full:	lda #ERR_BUFFER_FULL
@error:	pha
	CALLMAIN text::restorebuff
	pla
	JUMPMAIN edit::typein_error
.endproc

;*******************************************************************************
; menu storage can be reused once the saved rows have been restored
tail       = colors
new_end    = colors+1
original_x = colors+2
