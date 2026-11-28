; command codes are unique within each input mode; window/debugger bindings
; may reuse editor codes when that view has focus

; NAVIGATION KEYS
K_LEFT      = $9d	; cursor left
K_RIGHT     = $1d	; cursor right
K_UP        = $91       ; cursor up
K_DOWN      = $11       ; cursor down
K_HOME      = $13	; HOME

K_UP_ARROW  = $5e	; up arrow

K_PREV_BUFF    = $08	; Ctrl + h
K_NEXT_BUFF    = $0c	; Ctrl + l
K_NEW_BUFF     = $aa	; C=   + n
K_CLOSE_BUFF   = $ab	; C=   + q
K_SHOW_BUFFERS = $86	; F3

K_UDG_EDIT         = $b8	; C= + u
K_UDG_TOGGLE_MODE  = $6d	; m
K_UDG_CLEAR        = $93	; SHIFT + CLR/HOME

; GLOBAL INTERFACE KEYS
K_RESTORE       = $ff	; internal RESTORE event (not real keyboard code)
K_RETURN        = $0d	; RETURN
K_FORCE_NEWLINE = $8d	; SHIFT + RETURN
K_QUIT          = $03	; STOP
K_DEL           = $14	; DELETE

; EDITOR KEYS
K_COMPLETE       = $ef	; C= + Space (decoded at keyscan)
K_UNDO           = $75	; u (command mode)
K_REDO           = $12	; CTRL + r (command mode)
K_GO_BASIC       = $85	; F1
K_SID_VIEW       = $ec	; C= + f1 (C64)
K_SID_TOGGLE     = $ed	; C= + f3 (C64)
K_SID_RESTART    = $ee	; C= + f5 (C64)
K_MEM_CONFIG     = $89	; F2
K_ASM_DEBUG      = $b0	; C= + a (assemble with debug info)
K_DEBUG          = $ac	; C= + d

K_LINK           = $b6  ; C= + l (link)
K_BUILD          = $ae	; C= + s (build and link BUILD)
K_MONITOR_WIN    = $88	; F7

K_NEXT_PAL       = $e8	; CTRL + + (custom decode on both machines)
K_PREV_PAL       = $e9  ; CTRL + - (leaves SHIFT + - for underscore)
K_TOGGLE_FMT     = $bb  ; C= + f

K_HELP           = $3f	; ?

K_SET_BREAKPOINT = $bf	; C= + B
K_VIEW_LOG       = $8a	; f4 (SHIFT + f3)
K_VIEW_MACROS    = $a7	; C= + m
K_REFRESH        = $bc  ; C= + c
K_RENAME         = $b2  ; C= + r
K_DIR            = $2d  ; -
K_LIST_SYMBOLS   = $b7  ; C= + y
K_VIS_WHITESPACE = $be	; C= + v
K_FIND           = $2f	; /
K_FIND_NEXT      = $6e	; n (command mode)
K_FIND_PREV      = $4e	; SHIFT + n (command mode)
K_GETCMD         = ':'  ; :

K_GOTO_BUFF1     = $90  ; CTRL + 1
K_GOTO_BUFF2     = $05  ; CTRL + 2
K_GOTO_BUFF3     = $1c  ; CTRL + 3
K_GOTO_BUFF4     = $9f  ; CTRL + 4
K_GOTO_BUFF5     = $9c  ; CTRL + 5
K_GOTO_BUFF6     = $1e  ; CTRL + 6
K_GOTO_BUFF7     = $1f  ; CTRL + 7
K_GOTO_BUFF8     = $9e  ; CTRL + 8
K_JUMPBACK       = $b9	; C= + o
K_JUMPFORWARD    = $a2	; C= + i
K_NEXT_DRIVE     = $a6  ; C= + +
K_PREV_DRIVE     = $dc  ; C= + -
K_EDIT_STATE     = $89	; F2
K_SWAP_WINS      = $b3	; C= + w (toggle window focus)
K_NEXT_ERR       = $b1  ; C= + e
K_DISMISS_ERR    = $bd  ; C= + x
K_CHECK_LINE     = $a3  ; C= + t

K_NEXT_BANNER    = $ea	; CTRL + ; (next ";;;" comment banner)
K_PREV_BANNER    = $eb	; CTRL + : (previous ";;;" comment banner)

;*******************************************************************************
; DEBUGGER KEYS
K_MEMVIEW		= $8c	; F8 (SHIFT + F7)
K_BRKVIEW		= $87	; F5
K_WATCHVIEW		= $8b	; F6
K_SWAP_USERMEM		= $20	; SPACE
K_SWAP_USERMEM_TUI	= $85	; F1
K_RESET_STOPWATCH	= $b2	; C= + r
K_QUIT_DEBUGGER		= $bd	; C= + x
K_GOTO_BREAK		= $5e	; up-arrow
K_ENTER_DEBUG_CMD	= $21	; !
K_TOGGLE_INFO           = $76	; v

K_GO       = $a5	; C= + g
K_JUMP     = $af	; C= + p (set PC to the line under the cursor)
K_STEPOVER = $73	; s
K_TRACE    = $74	; t
K_STEP     = $7a	; z
; K_STEPOUT  = $5e	; up-arrow
K_STEPOUT  = $79	; y
K_STEPOUT_LIMITED  = $59	; Y

K_SET_WATCH = $77	; w (for use in MEMORY editor)
K_ADD_WATCH = $b3	; C= + w (for use in WATCH editor)

;*******************************************************************************
; WINDOW KEYS
K_WIN_UP		= $0b	; ctrl + k (cycle up through windows)
K_WIN_DOWN		= $0a	; ctrl + j (cycle down through windows)
K_WIN_GROW		= $a1	; C= + k (grow the active window)
K_WIN_SHRINK		= $b5	; C= + j (shrink the active window)
K_WIN_MAXIMIZE		= $ad	; C= + z (maximize/restore the active window)
K_WIN_HIDE		= $b4	; C= + h (toggle rendering of the windows)
K_WIN_CLOSE		= $ab	; C= + q (close the active window)

;*******************************************************************************
; MONITOR KEYS
K_MON_CLEAR		= $b6	; C= + l

;*******************************************************************************
; KEY REMAPPINGS
K_BACKSLASH   = $5c	; Euro symbol
K_CARET       = $5e	; up-arrow
K_UNDERSCORE  = $5f	; SHIFT + minus
K_GRAVE       = $60	; left-arrow
K_CURLY_OPEN  = $7b	; SHIFT + @
K_PIPE        = $7c	; SHIFT + pound
K_CURLY_CLOSE = $7d	; SHIFT + *
K_TILDE       = $7e	; SHIFT + left-arrow
