;*******************************************************************************
; GUI.ASM
; This file contains the window manager for the windows that share the bottom
; of the screen: list menus (error log, breakpoints, watches, buffers) and
; custom windows (the monitor and memory viewer).
;
; Open windows are kept in a stack. The top of the stack is the "active"
; window, which is displayed with its contents at the bottom of the window
; area (gui::baserow).  The title of every open window is displayed above the
; active window's contents so that it is apparent which windows are open.
; The editor is resized to fit above the window area.
;
; Windows are created from a table with the following layout:
;	0: type id (see guis.inc)
;	1: class (GUI_CLASS_LIST or GUI_CLASS_CUSTOM)
;	2: initial height (content rows)
;	3: minimum height
;	4: maximum height
;	5: address of the title string
;	LIST class:                     CUSTOM class:
;	7: key handler                  7: draw handler
;	9: get line handler             9: enter handler
;	B: pointer to number of items   B: resize handler (0 for none)
;
; LIST handlers:
;  key handler:  IN:  .A: the key code, .X: the selected item's index
;                OUT: .C: set to exit the window with the code in .A
;                     (GUI_RET_QUIT or GUI_RET_SWITCH)
;  get line:     IN:  .A: the item index to get the line of data for
;                OUT: .XY: the rendered line to display
;
; CUSTOM handlers (all called with .A: top content row, .X: bottom row):
;  draw handler:   draws the full contents of the window
;  enter handler:  interacts until done; returns a GUI_RET_x code in .A
;  resize handler: (optional) called instead of the draw handler when the
;                  window grows or shrinks.  The window's contents are
;                  anchored at the bottom row, so rows that remain on screen
;                  keep their contents; the handler only needs to draw the
;                  rows revealed by growing (its own saved geometry still
;                  holds the pre-resize rows when it is called).  A window
;                  with no resize handler (0) gets a full draw instead
;
; All handler vectors must reside in the MAIN bank.  Windows implemented in
; another bank (e.g. the monitor) must register MAIN-bank stubs that forward
; to their bank.
; Handlers should stay away from the gui zeropage area (see zeropage.inc)
;*******************************************************************************

.include "beep.inc"
.include "config.inc"
.include "cursor.inc"
.include "debug.inc"
.include "draw.inc"
.include "edit.inc"
.include "guis.inc"
.include "key.inc"
.include "keycodes.inc"
.include "layout.inc"
.include "macros.inc"
.include "memory.inc"
.include "monitor.inc"
.include "screen.inc"
.include "settings.inc"
.include "string.inc"
.include "text.inc"
.include "zeropage.inc"

;*******************************************************************************
MAX_WINDOWS = 6

;*******************************************************************************
; WINdow record offsets
WIN_TYPE   = 0		; window type id (GUI_x)
WIN_CLASS  = 1		; GUI_CLASS_LIST or GUI_CLASS_CUSTOM
WIN_HEIGHT = 2		; current content height in rows
WIN_MINH   = 3		; minimum content height
WIN_MAXH   = 4		; maximum content height
WIN_TITLE  = 5		; address of the title string
WIN_V0     = 7		; LIST: key handler           CUSTOM: draw handler
WIN_V1     = 9		; LIST: getline handler       CUSTOM: enter handler
WIN_V2     = $b		; LIST: pointer to # of items CUSTOM: resize handler
WIN_SCROLL = $d		; LIST: scroll offset
WIN_SELECT = $e		; LIST: selection offset
WIN_PREMAX = $f		; height before the window was maximized (0 if none)
WIN_SIZE   = $10	; size of window record

WIN_DESC_SIZE = WIN_SCROLL	; the part initialized from the descriptor

;*******************************************************************************
; zeropage state for the active window (see zeropage.inc)
wtop    = zp::gui	; first (top) row of the active window's contents
getkey  = zp::gui+1	; LIST: key handler
getline = zp::gui+3	; LIST: get line handler
numptr  = zp::gui+5	; LIST: pointer to the number of items
num     = zp::gui+7	; LIST: number of items (loaded from numptr)
wheight = zp::gui+8	; effective content height of the active window
scroll  = zp::gui+9	; LIST: scroll offset
select  = zp::gui+$a	; LIST: selection offset
wbot    = zp::gui+$b	; last (bottom) row of the active window's contents

.BSS
;*******************************************************************************
windows: .res MAX_WINDOWS*WIN_SIZE	; the window stack (0 = bottom)
rectmp:  .res WIN_SIZE			; scratch record for reordering

; dispatch vector for window handlers.
; Aligned so its low byte is never $FF: `jmp (gvec)` on the NMOS 6502 fetches
; the target's high byte from the wrong address if the vector straddles a page.
.align 2
gvec: .word 0

; active window's effective height before a grow/shrink (see resized)
oldh: .byte 0

; save area for the focused window's input line (see savelb/restorelb)
.segment "VIEW_SHARED"
lbsave: .res MAX_LINE_LEN+1
.BSS

; cursor position of the editor, saved while a window has focus.
; window code that redraws the editor behind the manager's back (e.g. the
; debugger's source view) must keep these in sync
.export __gui_cursave_x
.export __gui_cursave_y
__gui_cursave_x: .byte 0
__gui_cursave_y: .byte 0

.DATA
;*******************************************************************************
depth: .byte 0		; number of open windows

; bottom row of the window area
.export __gui_baserow
__gui_baserow:
baserow: .byte STATUS_ROW-1

; type id of the active window (0 if no windows are open)
.export __gui_active_type
__gui_active_type: .byte 0

; saved editor mode while a window has focus, otherwise zero
.export __gui_infocus
__gui_infocus:
infocus: .byte 0

; if !0 windows are not rendered
hidden:  .byte 0

; GUI_RET_SWITCH when a command run by doglobal raised a window, else 0
switchreq: .byte 0

.PUSHSEG
.RODATA

; byte offset of each window record in the stack
; e.g. WIN_SIZE, WIN_SIZE*2, ... WIN_SIZE*(MAX_WINDOWS+1)
recoffs:
.repeat MAX_WINDOWS+1, i
	.byte i*WIN_SIZE
.endrepeat
.POPSEG

.segment "GUICODE"

;*******************************************************************************
; RECPTR
; Returns a pointer to the window record at the given stack index
; IN:
;   - .X: the stack index of the record
; OUT:
;   - r0: address of the record
.proc recptr
	lda recoffs,x
	clc
	adc #<windows
	sta r0
	lda #>windows
	adc #$00
	sta r0+1
	rts
.endproc

;*******************************************************************************
; ACTIVE
; Returns a pointer to the active (top of stack) window record
; OUT:
;   - r0: address of the active record
;   - .C: set if no windows are open
.proc active
	ldx depth
	beq @none
	dex
	jsr recptr
	clc
	rts
@none:	sec
	rts
.endproc

;*******************************************************************************
; HEIGHT
; Returns the effective content height of the active window.  For LIST
; windows this is the smaller of the window's height and its item count
; (at least 1 row).
; IN:
;   - r0: address of the active record
; OUT:
;   - .A: the effective height
.proc height
@num=zp::guitmp
	ldy #WIN_CLASS
	lda (r0),y
	bne @custom

	; LIST: min(height, number of items)
	ldy #WIN_V2
	lda (r0),y
	sta @num
	iny
	lda (r0),y
	sta @num+1
	ldy #$00
	lda (@num),y
	ldy #WIN_HEIGHT
	cmp (r0),y
	bcc @clamp	; fewer items than rows: shrink to fit

@custom:
	ldy #WIN_HEIGHT
	lda (r0),y

@clamp:	bne @done
	lda #$01	; at least 1 row
@done:	rts
.endproc

;*******************************************************************************
; LAYOUT
; Computes the geometry for the active window: its content rows
; [wtop, wbot] and the editor height that leaves room for the window and
; one title row per open window.  The height is clamped so that the title
; rows never leave the screen; a maximized window leaves the editor no rows
; at all (.A = $ff).
; IN:
;   - r0: address of the active record
; OUT:
;   - wtop/wbot/wheight: geometry of the active window's contents
;   - .A: new editor height (index of its last row)
;   - .C: clear if editor is completely hidden by GUI window(s)
.proc layout
	jsr height
	sta wheight

	; clamp to the rows above the baserow not needed for title rows
	lda baserow
	sec
	sbc depth
	adc #$00	; .A = baserow - depth + 1 (.C was set)
	cmp wheight
	bcs :+
	sta wheight

:	lda baserow
	sta wbot
	sec
	sbc wheight	; .A = the active window's title row
	tax
	inx
	stx wtop	; contents begin below the title

	; editor's last row = baserow - height - (1 title row per window)
	sbc depth
	rts
.endproc

;*******************************************************************************
; SWAPCUR
; If a window has focus, exchanges the live cursor with the saved editor
; cursor and mode. Used around editor drawing so that it sees its own state
; If the editor is focused (not a GUI window), does nothing
.proc swapcur
	lda infocus
	beq @done
	ldx zp::editor_mode
	sta zp::editor_mode
	stx infocus

	; exchange Y, then X
	ldx #$01
:	lda zp::curx,x
	ldy __gui_cursave_x,x
	sta __gui_cursave_x,x
	sty zp::curx,x
	dex
	bpl :-
@done:	rts
.endproc

;*******************************************************************************
; SAVELB
; Saves the line buffer temporarily
.proc savelb
	lda infocus
	beq @done
	ldx #MAX_LINE_LEN
:	lda mem::linebuffer,x
	sta lbsave,x
	dex
	bpl :-
@done:	rts
.endproc

;*******************************************************************************
; RESTORELB
; Restores the linebuffer from temporary storage
.proc restorelb
	lda infocus
	beq @done
	ldx #MAX_LINE_LEN
:	lda lbsave,x
	sta mem::linebuffer,x
	dex
	bpl :-
@done:	rts
.endproc

;*******************************************************************************
; DRAW ALL
; Redraws the entire window area: resizes the editor (rendering any rows it
; gains), draws the active window's contents, and draws the title row of
; every open window.
; Does nothing if no windows are open.
.export __gui_refresh
__gui_refresh:
.proc draw_all
	lda hidden
	bne @ret
	jsr active
	bcc :+
@ret:	rts		; hidden or no windows are open

:	jsr layout
	jsr update_editor

	; draw the active window's contents
	jsr active
	ldy #WIN_CLASS
	lda (r0),y
	beq @list
	ldy #WIN_V0
	jsr callvec
	jmp __gui_refresh_titles

@list:	jsr list_loadvars
	jsr list_draw
	jmp __gui_refresh_titles
.endproc

;*******************************************************************************
; TOGGLEHIDE
; Toggles rendering of the window area.  While hidden, the open windows keep
; their state but are not drawn and the editor occupies the entire window
; area.
.export __gui_togglehide
.proc __gui_togglehide
	lda depth
	beq @done	; no windows are open

	lda hidden
	eor #$01
	sta hidden
	beq draw_all	; toggled back on: redraw the whole window area

	; hide: give the editor the entire window area
	lda baserow	; the editor's last row when no windows are drawn
	sec		; flag editor should be drawn
	jmp update_editor
@done:	rts
.endproc

;*******************************************************************************
; UPDATE EDITOR
; Resizes the editor to the height computed by layout, rendering any new rows
; as needed and clearing breakpoint markers on rows covered by windows.
; Must be called with the .A and .C values returned by layout intact.
; IN:
;   - .A: the new editor height (index of its last row)
;   - .C: set if the editor should have at least one row; clear if the windows
;         cover every row and the editor must be hidden (.A is then invalid)
.proc update_editor
@row=zp::guitmp
@old=zp::guitmp+1
@edh=zp::guitmp+2
	bcs @gotedh	; the editor keeps at least one row (0 = only row 0)
	lda #$ff	; the windows fill every row above the baserow

@gotedh:
	sta @edh
	ldx zp::editor_height
	stx @old

	; check if we need to grow, shrink, hide, or unhide the editor
	cmp zp::editor_height
	beq @done
	cmp #$ff
	beq @edhide
	inx			; was the editor hidden?
	beq @edunhide
	cmp zp::editor_height
	bcs @edgrow

;-------------------------------------------------------------------------------
; SHRINK editor
@edshrink:
	jsr resize_editor
	jmp @covered

;-------------------------------------------------------------------------------
; HIDE editor
@edhide:
	; hide the editor; its cursor is clamped when it is revealed again
	sta zp::editor_height

@covered:
	; clear only newly covered rows (including the highlight)
	ldx @old
@clear: cpx edit::highlight_row
	bne :+
	ldy #$ff
	sty edit::highlight_row

:	lda #$00
	sta mem::breakpoint_rows,x
.ifdef hard8x8
	sta mem::highlight_rows,x
	jsr scr::draw_gutter_row
.endif
	dex
	cpx @edh
	bne @clear
@done:	rts

;-------------------------------------------------------------------------------
; UNHIDE editor
@edunhide:
	; reflow from the full height, then render each revealed row once
	lda baserow
	sta zp::editor_height
	jsr resize_editor
	ldx #$00		; render starting at row zero

;-------------------------------------------------------------------------------
; GROW editor
@edgrow:
	; render the source rows revealed by the shrinking window area
	; .X is the old last row + 1, or zero when unhiding
	stx @row
	lda @edh
	sta zp::editor_height
	jsr swapcur

@grow0:	lda @row
	jsr edit::reveal_row	; restore text, annotations, and selection
	lda @row
	cmp @edh
	inc @row		; preserves carry from the last-row check
	bcc @grow0
	jmp swapcur
.endproc

;*******************************************************************************
; RESIZE EDITOR
; Updates the editor cursor while preserving the focused window's input
; IN:
;   - zp::guitmp+2: new editor height (index of its last row)
.proc resize_editor
@edh=zp::guitmp+2
	jsr swapcur		; temporarily move cursor back to editor
	jsr savelb		; save line buffer
	lda @edh
	jsr edit::resize
	jsr restorelb		; restore line buffer
	jmp swapcur		; return cursor to the window
.endproc

;*******************************************************************************
; DRAW TITLES
; Draws one title row per open window; the active window's title is directly
; above its contents (centered), older windows' titles are drawn above it at the
; far left of their rows.
; Also updates the active window type.
.export __gui_refresh_titles
.proc __gui_refresh_titles
@row=zp::guitmp
@i=zp::guitmp+1
@title=r2
	ldx wtop
	dex
	stx @row
	ldx depth
	dex
	stx @i
@t0:	ldx @i
	jsr recptr
	ldy #WIN_TITLE
	lda (r0),y
	sta @title
	iny
	lda (r0),y
	sta @title+1

	ldx #$00	; column for inactive windows: far left
	ldy @i
	iny
	cpy depth
	bne @pad

	; active window: center the title
	ldxy @title
	jsr str::len
	eor #$ff		; .A = -(len+1)
	sec
	adc #SCREEN_WIDTH	; .A = SCREEN_WIDTH - len
	lsr			; /2
	tax

@pad:	; build the title line with .X leading spaces
	txa
	tay
	lda #' '
@sp:	dey
	bmi @cp
	sta mem::spare,y
	bpl @sp			; branch always (.Y >= 0)

@cp:	ldy #$00
@cp0:	lda (@title),y
	sta mem::spare,x
	beq @print	; done at the 0 terminator
	inx
	iny
	bne @cp0

@print:	ldxy #mem::spare
	lda @row
	jsr text::print
	ldx @row
	lda #COLOR_RVS
	jsr draw::hline
	dec @row
	dec @i
	bpl @t0

	; fall through to update_type
.endproc

;*******************************************************************************
; UPDATE TYPE
; Updates the active window type from the top window record
; OUT:
;   - .C: clear when a window is open
.proc update_type
	jsr active
	ldy #WIN_TYPE
	lda (r0),y
	sta __gui_active_type
	rts
.endproc

;*******************************************************************************
; CALLVEC
; Calls the active window's handler whose vector is at the given record
; offset, passing the window's content geometry
; IN:
;   - .Y: record offset of the vector (WIN_V0 or WIN_V1)
;   - r0: address of the active record
.proc callvec
	lda (r0),y
	sta gvec
	iny
	lda (r0),y
	sta gvec+1
	lda wtop
	ldx wbot
	jmp (gvec)
.endproc

;*******************************************************************************
; LIST LOADVARS
; Copies the active LIST window's state to the zeropage and clamps the
; scroll/selection to the item count, which may have changed since the state
; was saved (e.g. an item was deleted)
; IN:
;   - r0: address of the active record
.proc list_loadvars
	; copy the three handler vectors
	ldy #WIN_V0
	ldx #$00
:	lda (r0),y
	sta getkey,x
	iny
	inx
	cpx #$06
	bcc :-

	; read scroll and selection with .Y at WIN_SCROLL
	lda (r0),y
	sta scroll
	iny
	lda (r0),y
	sta select

	ldy #$00
	lda (numptr),y
	sta num

	; clamp scroll/selection to the item count
	lda scroll
	clc
	adc select
	cmp num
	bcc @inwin	; scroll+select < num: still a valid item

	ldx num
	bne :+
	stx scroll	; no items: home the selection
	stx select
	rts

:	dex		; .X = index of the last item
	txa
	cmp wheight
	bcs @scrl
	stx select	; all items fit: select the last one
	lda #$00
	sta scroll
	rts

@scrl:	;sec
	sbc wheight	; .A = last - hght
	adc #$00	; scroll = last - wheight + 1
	sta scroll
@bottom:
	ldx wheight
	dex
	stx select	; select the bottom row
	rts

@inwin:	lda select
	cmp wheight
	bcc @done	; select < wheight: still within the window
	;sec
	sbc wheight	; .A = select - hght
	;sec
	adc #$00	; .A = select - wheight + 1
	clc
	adc scroll	; .A = scroll + (select - wheight + 1)
	sta scroll
	jmp @bottom
@done:	rts
.endproc

;*******************************************************************************
; LIST SAVEVARS
; Saves the zeropage scroll/selection state back to the active record
.proc list_savevars
	jsr active
	bcs @done
	ldy #WIN_SCROLL
	lda scroll
	sta (r0),y
	iny
	lda select
	sta (r0),y
@done:	rts
.endproc

;*******************************************************************************
; LIST DRAW
; Draws the contents of the active LIST window (item 0 on the bottom row,
; increasing upwards) and highlights the selected item
.proc list_draw
	lda #$00	; draw from the bottom row

	; fall through to list_draw_from
.endproc

;*******************************************************************************
; LIST DRAW FROM
; Draws the active LIST window's contents from the given item offset up to
; the top of the window and highlights the selected item.  Used to draw only
; the rows revealed by growing the window (the rows below are unchanged)
; IN:
;   - .A: the item offset (number of rows above the bottom) to draw from
.proc list_draw_from
@row=zp::guitmp
@i=zp::guitmp+1
	sta @i
	lda wbot
	sec
	sbc @i
	sta @row

@l0:	lda scroll
	clc
	adc @i
	cmp num
	bcs @blank	; row is past the last item

	jsr @callgetline ; get the next line of data

	lda @row
	jsr text::print
	jmp @next

@blank:	lda @row
	jsr scr::clrline

@next:	ldx @row
	jsr draw::resetline
	dec @row
	inc @i
	lda @i
	cmp wheight
	bcc @l0
	jmp list_highlight

@callgetline:
	jmp (getline)
.endproc

;*******************************************************************************
; LIST HIGHLIGHT
; Highlights the selected item of the active LIST window (does nothing if
; the window has no items)
.proc list_highlight
	lda num
	beq @done
	lda wbot
	sec
	sbc select
	tax
	lda #COLOR_SELECT
	jmp draw::hline
@done:	rts
.endproc

;*******************************************************************************
; DO GLOBAL
; Offers the key to the editor's universal command handler, which runs only its
; window-safe commands while a window has focus (gui::infocus gates its table).
; IN:
;   - .A: the key to offer
; OUT:
;   - .C: set for GUI_RET_SWITCH
;   - .A: if .C set, GUI_RET_SWITCH if command activated another window
;   - .A: if .C clear, 0 if command ran
;   - .A: if .C clear, !0 for any unhandled key
.proc doglobal
	pha			; save the key
	jsr swapcur
	jsr savelb
	pla

	jsr edit::universalkey
	php			; save "command ran" flag
	pha			; save key
	jsr restorelb
	jsr swapcur
	pla			; restore key
	plp			; restore "command ran" flag
	bcc @done		; if no command for this key -> continue

	; did the command we ran request a new window to be activated?
	lda switchreq
	bne @switch		; if so -> switch to it

	jsr draw_all
	lda #$00		; key was consumed
	clc
@done:	rts

@switch:
	ldx #$00
	stx switchreq
	sec			; flag that we activated a new window
	rts
.endproc

;*******************************************************************************
; HANDLE KEY
; Translates common window keys into window manager actions, and runs the
; universal editor commands that still apply while a window has focus.
; IN:
;   - .A: key to handle
; OUT:
;   - .A: GUI_RET_x action if handled, else original key
;   - .C: set if handled
;   - .A: 0 if the key was a universal command that was already handled
;         in place; the caller should keep going, but must repaint anything it
;         draws outside its window contents (e.g. the monitor's input line)
.export __gui_handlekey
.proc __gui_handlekey
	ldx #@count-$01
@loop:	cmp @keys,x
	beq @found
	dex
	bpl @loop
	jmp doglobal		; not a window key: offer it to the editor

@found:	lda @actions,x
	rts

;-------------------------------------------------------------------------------
@keys:	.byte K_QUIT, K_SWAP_WINS, K_RESTORE, K_WIN_CLOSE, K_WIN_UP, K_WIN_DOWN
@count = *-@keys
@actions:
	.byte GUI_RET_QUIT, GUI_RET_QUIT, GUI_RET_CLOSEALL, GUI_RET_CLOSE
	.byte GUI_RET_CYCLE, GUI_RET_CYCLE_DOWN
.endproc

;*******************************************************************************
; LIST ENTER
; The interaction loop shared by all LIST windows.  Handles selection
; movement and the common window keys; all other keys are passed to the
; window's key handler.
; OUT:
;   - .A: the GUI_RET_x code to return to the manager
.proc list_enter
@loop:	; tell the handler which item is selected
	lda #GUI_KEY_SELECT
	jsr @keycallback

	jsr key::waitui
	pha

	; unhighlight the selection in case we move
	lda num
	beq :+
	lda wbot
	sec
	sbc select
	tax
	jsr draw::resetline

:	pla
	jsr __gui_handlekey
	bcc @local
	pha
	jsr list_savevars
	pla
	rts

@local:	cmp #K_WIN_GROW
	bne :+
	jsr __gui_grow
	jmp @rehl

:	cmp #K_WIN_SHRINK
	bne :+
	jsr __gui_shrink

@rehl:	jsr list_highlight	; rehighlight (it was cleared above)
	jmp @loop
:	cmp #K_WIN_MAXIMIZE
	bne :+
	jsr __gui_maximize
	jmp @loop

:	jsr key::isup
	bne @chkdown
	ldx num
	beq @abort	; no items -> nothing to move to
@up:	lda select
	clc
	adc scroll
	adc #$01	; need to check num-1
	cmp num
	bcs @redraw	; out of bounds: rehighlight (it was cleared above)
	ldx select
	inx
	cpx wheight
	bcc @goup	; if selection is below the top row, just move it
	inc scroll
	jmp @redraw
@goup:	inc select
	jmp @redraw

@abort:	jmp @loop

@chkdown:
	jsr key::isdown
	bne @getch
	ldx num
	beq @abort	; no items -> nothing to move to
	lda select
	beq @scrolldn
	dec select
	jmp @redraw
@scrolldn:
	lda scroll
	beq @redraw	; can't move: rehighlight (it was cleared above)
	dec scroll

@redraw:
	; a plain selection move only changes the list contents; leave the
	; title rows alone (redrawing them every keypress flickers them)
	jsr list_savevars
	jsr list_draw
	jmp @loop

; full redraw (titles included) for when the active window may have changed
@fullredraw:
	jsr list_savevars
	jsr draw_all
	jmp @loop

;-------------------------------------------------------------------------------
@getch:	pha
	jsr list_savevars	; the handler may change the active window
	pla
	jsr @keycallback
	bcc @fullredraw		; if the handler didn't exit, redraw & continue
	rts			; return the handler's GUI_RET_x code

@keycallback:
	; get the selected item's index
	pha
	lda scroll
	clc
	adc select
	tax
	pla
	jmp (getkey)
.endproc

;*******************************************************************************
; ENTER
; Gives focus to the active window until the user returns focus to the
; editor.  Beeps if no windows are open.
.export __gui_enter
.proc __gui_enter
	lda depth
	bne :+
	jmp beep::short	; no windows are open

:	lda infocus
	beq :+

	; another GUI window is already open, flag that we want to open
	; the new window and let the editor handle doing so
	lda #GUI_RET_SWITCH
	sta switchreq
	rts

:	lda zp::curx
	sta __gui_cursave_x
	lda zp::cury
	sta __gui_cursave_y
	jsr cur::off
	lda #$00
	sta hidden	; giving a window focus turns rendering back on
	lda zp::editor_mode
	sta infocus

@loop:	; restore editor cursor before entering a window
	lda __gui_cursave_x
	sta zp::curx
	lda __gui_cursave_y
	sta zp::cury
	jsr draw_all

	jsr dispatch_enter
	cmp #GUI_RET_CYCLE
	beq @cycle
	cmp #GUI_RET_CYCLE_DOWN
	beq @cycledown
	cmp #GUI_RET_SWITCH
	beq @loop
	cmp #GUI_RET_CLOSEALL
	bne :+
	jsr __gui_dismissall
	jmp @quit

:	cmp #GUI_RET_CLOSE
	bne @quit

	; GUI_RET_CLOSE: pop the window and focus the one below it
	jsr __gui_close
	bcs @quit		; that was the last one: back to the editor

	jsr key::flush
	jmp @loop

@quit:	; GUI_RET_QUIT: return focus to the editor
	jsr unhide_editor	; give the editor its rows back if it has none
	lda #$00
	sta infocus
	sta dbg::interface
	jsr cur::unlimit
	lda __gui_cursave_x
	sta zp::curx
	lda __gui_cursave_y
	sta zp::cury
	; reload the editor's line: resizes during the session may have moved
	; the cursor, and the window's input shared the linebuffer
	jsr edit::refreshline
	jsr key::flush
	lda zp::editor_mode
	cmp #MODE_VISUAL
	bcc :+
	lda zp::cury
	jmp edit::reveal_row	; selection already includes its cursor cell
:
	jmp cur::on

@cycle:	jsr rotate
	jmp @loop
@cycledown:
	jsr rotate_down
	jmp @loop
.endproc

;*******************************************************************************
; DISPATCH ENTER
; Runs the active window's interaction handler
; OUT:
;   - .A: the GUI_RET_x code it returned
.proc dispatch_enter
	jsr active
	ldy #WIN_CLASS
	lda (r0),y
	beq @list
	ldy #WIN_V1
	jmp callvec
@list:	jmp list_enter
.endproc

;*******************************************************************************
; ROTATE
; Moves the active window to the bottom of the stack, making the next most
; recently used window active
.proc rotate
	lda depth
	cmp #$02
	bcc @done	; nothing to rotate

	; save the active record
	jsr active
	ldy #WIN_SIZE-1
:	lda (r0),y
	sta rectmp,y
	dey
	bpl :-

	; shift every other record up one slot
	ldy depth
	ldx recoffs,y
	dex
@l0:	lda windows-WIN_SIZE,x
	sta windows,x
	dex
	cpx #WIN_SIZE
	bcs @l0

	; and put the old active window on the bottom
	ldx #WIN_SIZE-1
:	lda rectmp,x
	sta windows,x
	dex
	bpl :-
@done:	rts
.endproc

;*******************************************************************************
; ROTATE DOWN
; Rotates the window stack in reverse to select the window below, wrapping at
; the bottom.
.proc rotate_down
@record=r0
	ldx #$00
	jsr recptr
	ldxy @record
	jmp __gui_select
.endproc

;*******************************************************************************
; SELECT
; Makes the window for the given descriptor the active window without giving
; it focus.  If a window of the descriptor's type is already open it is
; raised (keeping its state); otherwise a new window is created.
; IN:
;   - .XY: address of the window descriptor
.export __gui_select
.proc __gui_select
@desc=r2
@type=zp::guitmp
@end=zp::guitmp+1
	stxy @desc

	; look for an open window of this type
	ldy #WIN_TYPE
	lda (@desc),y
	sta @type
	ldx #$00
@find:	cpx depth
	bcs @create
	jsr recptr
	ldy #WIN_TYPE
	lda (r0),y
	cmp @type
	beq @found
	inx
	bne @find

;-------------------------------------------------------------------------------
; not open yet; create a new window on top of the stack
@create:
	cpx #MAX_WINDOWS
	bcs @done	; too many windows
	jsr recptr

	; copy the descriptor
	ldy #WIN_DESC_SIZE-1
:	lda (@desc),y
	sta (r0),y
	dey
	bpl :-

	; initialize scroll/selection offsets and pre-maximize height
	lda #$00
	ldy #WIN_SCROLL
	sta (r0),y
	iny
	sta (r0),y
	iny
	sta (r0),y

	inc depth
	bne @settype	; branch always
@done:	rts

;-------------------------------------------------------------------------------
; window .X is already open; raise it to the top of the stack
@found:	txa
	tay
	iny
	cpy depth
	beq @settype	; already active

	; save the record
	ldy #WIN_SIZE-1
:	lda (r0),y
	sta rectmp,y
	dey
	bpl :-

	; shift the records above it down one slot
	ldy depth
	dey
	lda recoffs,y
	sta @end	; byte offset of the top record
	lda recoffs,x
	tax
@l0:	lda windows+WIN_SIZE,x
	sta windows,x
	inx
	cpx @end
	bcc @l0

	; and put the raised window on top
	ldy #$00
:	lda rectmp,y
	sta windows,x
	inx
	iny
	cpy #WIN_SIZE
	bcc :-

@settype:
	lda @type
	sta __gui_active_type
	rts
.endproc

;*******************************************************************************
; OPEN
; Opens (or raises) the window for the given descriptor and gives it focus
; until the user returns focus to the editor
; IN:
;   - .XY: address of the window descriptor
.export __gui_open
.proc __gui_open
	jsr __gui_select
	jmp __gui_enter
.endproc

;*******************************************************************************
; GROW
; Grows the active window by one row (if it has room to grow by).
; Redraws only what the resize changed on screen (see resized).
; OUT:
;   - .A: the top content row of the active window
;   - .X: the bottom content row of the active window
.export __gui_grow
.proc __gui_grow
	lda hidden
	beq :+
	jmp geom	; hidden; do nothing

:	jsr active
	bcs geom
	jsr layout	; get the effective height before growing
	lda wheight
	sta oldh
	ldy #WIN_HEIGHT
	lda (r0),y
	ldy #WIN_MAXH
	cmp (r0),y
	bcs geom	; already at max height

	adc #$01	; (.C clear)
	ldy #WIN_HEIGHT
	sta (r0),y

	jsr layout
	bcs @ok		; the editor keeps at least one row

	; editor would be hidden: allow it only if the window has focus
	; and the new height is displayable
	lda infocus
	beq @revert	; the editor is active: make sure it has > 0 rows

	lda wheight
	ldy #WIN_HEIGHT
	cmp (r0),y
	bne @revert	; the new height exceeds the displayable rows

	lda oldh	; save the pre-grow height so un-maximizing
	ldy #WIN_PREMAX	; (or returning focus to the editor) restores it
	sta (r0),y
	jsr layout	; restore .A/.C (the editor height)
@ok:	jmp resized

@revert:
	ldy #WIN_HEIGHT
	lda (r0),y
	sec
	sbc #$01
	sta (r0),y
	jsr layout	; restore the active geometry
	jmp geom
.endproc

;*******************************************************************************
; SHRINK
; Shrinks the active window by one row (if it is above its minimum height).
; Redraws only what the resize changed on screen (see resized).
; OUT:
;   - .A: the top content row of the active window
;   - .X: the bottom content row of the active window
.export __gui_shrink
.proc __gui_shrink
	lda hidden
	bne geom	; hidden -> don't render

	jsr active
	bcs geom
	jsr layout	; get the effective height before shrinking
	lda wheight
	sta oldh
	ldy #WIN_HEIGHT
	lda (r0),y
	ldy #WIN_MINH
	cmp (r0),y
	beq geom	; already at min height
	bcc geom

	sbc #$01
	ldy #WIN_HEIGHT
	sta (r0),y

	jsr layout
	jmp resized
.endproc

;*******************************************************************************
; REDRAW
; redraw the window area and return the active window's geometry
.proc redraw
	jsr draw_all

	; fall through to geom
.endproc

;*******************************************************************************
; GEOM
; Entrypoint to get current window dimensions
; OUT:
;   - .A: window's top row
;   - .X: window's bottom row
.proc geom
	lda wtop
	ldx wbot
	rts
.endproc

;*******************************************************************************
; RESIZED
; Redraws only what a grow/shrink of the active window changed on screen.
; The window's contents are anchored at the baserow, so rows that remain in
; the window keep their contents: growing draws the newly revealed top rows
; and shrinking draws no content at all (the title rows and the editor
; absorb the difference).
; Must be entered with the .A and .C values returned by layout intact (they
; are forwarded to update_editor).
; IN:
;   - oldh: effective height before the resize
;   - .A:   new editor height (index of its last row)
;   - .C:   set if the editor should keet at least one row; clear if not
; OUT:
;   - .A: the top content row of the active window
;   - .X: the bottom content row of the active window
.proc resized
	; if the editor is coming back from hidden, its cursor reflow may
	; draw on rows that still belong to the windows: use a full redraw,
	; which repaints the whole window area afterwards
	bcc :+			; if editor hidden -> continue
	ldx zp::editor_height
	inx			; WAS the editor hidden ($ff)?
	beq redraw		; unhide: redraw everything

:	jsr update_editor
	jsr active
	ldy #WIN_CLASS
	lda (r0),y
	bne @custom

	; LIST: if clamping the scroll/selection to the new height moved
	; them, the contents shift: redraw them all
	jsr list_loadvars
	ldy #WIN_SCROLL
	lda (r0),y
	cmp scroll
	bne @full
	iny
	lda (r0),y
	cmp select
	bne @full

	lda wheight
	cmp oldh
	beq geom	; same effective height: nothing changed
	bcc @titles	; shrank: the remaining rows are unchanged
	lda oldh	; grew: draw only the revealed top rows
	jsr list_draw_from
	jmp @titles

@full:	jsr list_draw
	jmp @titles

@custom:
	lda wheight
	cmp oldh
	beq geom	; same effective height: nothing changed
	ldy #WIN_V2
	lda (r0),y
	iny
	ora (r0),y
	beq @fulldraw	; no resize handler: draw the full contents

	dey		; .Y=WIN_V2
	jsr callvec	; call resize handler
	jmp @titles

@fulldraw:
	ldy #WIN_V0
	jsr callvec

@titles:
	jsr __gui_refresh_titles	; the title rows moved with the resize
	jmp geom
.endproc

;*******************************************************************************
; MAXIMIZE
; Maximizes the active window: gives it every row above the baserow not
; needed for the open windows' title rows.  LIST windows are still limited
; to their item count (see height).  The editor keeps no rows while a
; window is maximized; they are given back when the window shrinks or when
; focus returns to the editor.
; If the window is already maximized, restores the height it had before.
; OUT:
;   - .A: the top content row of the active window
;   - .X: the bottom content row of the active window
.export __gui_maximize
.proc __gui_maximize
	lda hidden
	bne geom	; the windows aren't rendered
	jsr active
	bcs geom

	; biggest height that leaves a row for each open window's title
	lda baserow
	sec
	sbc depth
	adc #$00	; .A = baserow - depth + 1 (.C was set)
	ldy #WIN_HEIGHT
	cmp (r0),y
	beq @restore	; already maximized: put back the saved height
	bcc @restore

	; save the current height (if the editor is visible at it) and maximize
	pha
	ldx zp::editor_height
	inx
	beq :+		; editor already hidden: not a height worth restoring
	lda (r0),y
	ldy #WIN_PREMAX
	sta (r0),y
:	pla
	ldy #WIN_HEIGHT
	sta (r0),y
	jmp redraw

@restore:
	jsr restore_height
	jmp redraw
.endproc

;*******************************************************************************
; RESTORE HEIGHT
; Returns the active window to the height it had before it was maximized.
; Falls back to the minimum height if no height was saved or if the saved
; one no longer leaves the editor a row.
; IN:
;   - r0: address of the active record
.proc restore_height
	ldy #WIN_PREMAX
	lda (r0),y
	beq @min
	ldy #WIN_HEIGHT
	sta (r0),y
	jsr layout
	bcs @done	; editor gets at least one row back

@min:	; resize window to its minimum height
	ldy #WIN_MINH
	lda (r0),y
	dey
	sta (r0),y

@done:	rts
.endproc

;*******************************************************************************
; UNHIDE EDITOR
; If the active window covers the entire window area, shrinks it back so
; that the editor regains its rows.  Called when focus returns to the editor
.proc unhide_editor
	lda zp::editor_height
	cmp #$ff
	bne @done
	jsr active
	bcs @done
	jsr restore_height
	jmp draw_all
@done:	rts
.endproc

;*******************************************************************************
; CLOSE
; Closes the active (top of stack) window, removing it from the stack.  The
; window below it becomes active; if it was the last open window, the editor
; is given the entire window area back.
; Redrawing the remaining windows is left to the caller (see __gui_enter).
; OUT:
;   - .C: set if no windows remain open
.export __gui_close
.proc __gui_close
	lda depth
	beq @none	; no windows are open
	dec depth
	beq @last

	; the window below is active now.  It can only have gained room (the
	; closed window's title row went away), so its height still fits
	jmp update_type

@last:	; that was the last window; restore whole window area to the editor
	lda #$00
	sta __gui_active_type
	sta hidden
	lda baserow	; the editor's last row when no windows are drawn
	sec		; flag editor should be drawn
	jsr update_editor

@none:	sec		; no windows remain open
	rts
.endproc

;*******************************************************************************
; CLOSEALL
; Closes all windows.  Restoring the editor's size is left to the caller.
.export __gui_closeall
.proc __gui_closeall
	lda #$00
	sta depth
	sta __gui_active_type
	sta infocus
	sta hidden
	sta mon::windowed
	sta key::restore_pending
	rts
.endproc

;*******************************************************************************
; DISMISS ALL
; Closes every window
.export __gui_dismissall
.proc __gui_dismissall
	lda infocus
	pha

	jsr __gui_closeall
	; lda #$00
	sta dbg::interface	; flag that GUI debug interface is now active
	pla

	sta infocus
	lda baserow
	sec
	jmp update_editor
.endproc
