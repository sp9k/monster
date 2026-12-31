;*******************************************************************************
; VIDEO SETTINGS

;*******************************************************************************
; available color schemes
COLORSCHEME_DEFAULT = 1
COLORSCHEME_BW      = 2

;*******************************************************************************
COLORSCHEME = COLORSCHEME_DEFAULT	; colorscheme
;COLORSCHEME = COLORSCHEME_BW

;*******************************************************************************
; DEFAULT COLORSCHEME
.if COLORSCHEME=COLORSCHEME_DEFAULT
TEXT_COLOR	        = $07
BORDER_COLOR	        = $01
BG_COLOR	        = $01
DEFAULT_900F            = (BG_COLOR<<4 | BORDER_COLOR)
DEFAULT_RVS             = DEFAULT_900F^$08
GUI_SELECT_COLOR        = ($0e << 4) | BORDER_COLOR
BREAKPOINT_ON_COLOR     = ($09<<4 | BORDER_COLOR)
BREAKPOINT_OFF_COLOR    = ($0e<<4 | BORDER_COLOR)
ERROR_COLOR	        = ($09<<4 | BORDER_COLOR)	; $900f color of error highlight
DEBUG_LINE_COLOR        = ($70|BORDER_COLOR)		; row cursor color during debug
ASM_SUCCESS_COLOR       = ($0d<<4 | BORDER_COLOR)	; color for asm done message
DEBUG_REG_CHANGED_COLOR = 2				; color for register that was changed during STEP

;*******************************************************************************
; B/W COLORSCHEME
.elseif COLORSCHEME = COLORSCHEME_BW
TEXT_COLOR	 = $01	      		; text color for the editor
BORDER_COLOR	 = $00|$08     		; border color for the editor
BG_COLOR	 = $00	      		; bg color for the editor
DEFAULT_900F            = (BG_COLOR<<4 | BORDER_COLOR)
DEFAULT_RVS             = DEFAULT_900F^$08
GUI_SELECT_COLOR        = DEFAULT_RVS
BREAKPOINT_ON_COLOR     = DEFAULT_RVS
BREAKPOINT_OFF_COLOR    = DEFAULT_RVS
ERROR_COLOR	        = DEFAULT_RVS	; $900f color of error highlight
DEBUG_LINE_COLOR        = DEFAULT_RVS	; row cursor color during debug
ASM_SUCCESS_COLOR       = DEFAULT_RVS	; color for asm done message
DEBUG_REG_CHANGED_COLOR = TEXT_COLOR	; color for register that was changed during STEP
.endif

;*******************************************************************************
; BEEP SETTINGS
BEEP_SID            = $d40e	; address of SID to play beep
BEEP_FREQ           = $1cd6	; ~440Hz
BEEP_PULSE_WIDTH    = $0800	; 50% duty cycle
BEEP_AD             = $06	; instant attack / ~200ms decay
BEEP_SR             = $00	; 0 sustain
BEEP_WAVE           = $40	; pulse waveform, gate bit clear
BEEP_VOL            = $0f	; master volume, filters off
SHORT_BEEP_DURATION = 10	; frames before gate release
