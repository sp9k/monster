;*******************************************************************************
; stack errors
ERR_STACK_UNDERFLOW = 1
ERR_STACK_OVERFLOW  = 2

;*******************************************************************************
; string errors
ERR_LINE_TOO_LONG = 3

;*******************************************************************************
; expression errors
ERR_INVALID_EXPRESSION = 4

;*******************************************************************************
; macro errors
ERR_INVALID_MACRO_ARGS = 5
ERR_SYNTAX_ERROR       = 6
ERR_INVALID_DIRECTIVE  = 7
ERR_LABEL_UNDEFINED    = 8
ERR_UNMATCHED_ENDIF    = 9
ERR_TOO_MANY_MACROS    = 10

;*******************************************************************************
; assembly errors
ERR_UNALIGNED_LABEL      = 11
ERR_ILLEGAL_OPCODE       = 12
ERR_ILLEGAL_ADDRMODE     = 13
ERR_OVERSIZED_OPERAND    = 14
ERR_ILLEGAL_LABEL        = 15
ERR_LABEL_TOO_LONG       = 16
ERR_UNEXPECTED_CHAR      = 17
ERR_VALUE_EXPECTED       = 18
ERR_IO_ERROR             = 19
ERR_NO_MACRO_NAME        = 20
ERR_UNRESOLVABLE_LABEL   = 21
ERR_CYCLIC_INCLUDE       = 22
ERR_FAILED_OPEN_INCLUDE  = 23
ERR_OVERLAPPING_SEGMENTS = 24
ERR_MAX_FILES_EXCEEDED   = 25
ERR_PARAM_NAME_TOO_LONG  = 26
ERR_LINE_NOT_FOUND       = 27
ERR_NO_ORIGIN            = 28
ERR_BRANCH_OUT_OF_RANGE  = 29
ERR_FILE_NOT_FOUND       = 30
ERR_UNKNOWN_SEGMENT      = 31
ERR_IMPORT_UNDEFINED     = 32
ERR_PC_TARGET_UNWRITABLE = 33
ERR_CANNOT_REDUCE        = 34

;*******************************************************************************
; file i/o errors
ERR_TOO_MANY_OPEN_FILES   = 35
ERR_LOGICAL_FILE_IN_USE   = 36
ERR_DRIVE_DID_NOT_RESPOND = 37
ERR_FILE_TOO_BIG          = 38

;*******************************************************************************
ERR_UNNAMED_BUFFER   = 39
ERR_TOO_MANY_BUFFERS = 40
ERR_NO_FILENAME      = 41
ERR_NO_OPEN_SCOPE    = 42

ERR_LABEL_ALREADY_DEFINED = 43
ERR_TOO_MANY_LABELS       = 44
ERR_LABEL_NOT_KNOWN_PASS1 = 45

ERR_INVALID_COMMAND = 46

ERR_COPY_TOO_BIG = 47

ERR_BUFFER_NAME_EXISTS   = 48
ERR_BUFFER_FULL          = 49

;*******************************************************************************
; linker errors
ERR_TOO_MANY_GLOBAL_REFS = 50
ERR_TOO_MANY_SEGMENTS    = 51
ERR_SECTION_TOO_SMALL    = 52
ERR_ADDRMODE_MISMATCH    = 53
ERR_ALREADY_EXPORTED     = 54
ERR_UNKNOWN_TYPE         = 55
ERR_UNEXPECTED_TYPE      = 56
ERR_CONFLICTING_SEGMENTS = 57
ERR_DATA_IN_BSS          = 58

;*******************************************************************************
; general errors
ERR_OOM                  = 59
ERR_CTX_FULL             = 60
ERR_NO_MATCHING_SCOPE    = 61
ERR_FILENAME_TOO_LONG    = 62

;*******************************************************************************
; debugger errors
ERR_TOO_MANY_WATCHES     = 63
ERR_TOO_MANY_BREAKPOINTS = 64

;*******************************************************************************
; more assembler errors
ERR_RORG_NOT_ABSOLUTE    = 65
ERR_UNCLOSED_IF          = 66
ERR_UNCLOSED_CTX         = 67
ERR_CANNOT_ASSEMBLE_LOG  = 68
ERR_DIVIDE_BY_ZERO       = 69

;*******************************************************************************
; LINK file (linker config) errors
ERR_DUPLICATE_BLOCK = 70
ERR_UNKNOWN_KEY     = 71
ERR_NO_SEGMENTS     = 72

;*******************************************************************************
; .IF/.IFDEF errors
ERR_TOO_MANY_IFS         = 73
ERR_TOO_MANY_IFDEFS      = 74
ERR_IFDEF_PASS_MISMATCH  = 75

;*******************************************************************************
; LINK file validation errors
ERR_MISSING_REQUIRED_KEY = 76
ERR_TOO_MANY_OBJECTS     = 77
ERR_DUPLICATE_NAME       = 78

;*******************************************************************************
; link-time address errors
ERR_SEGMENT_OUT_OF_RANGE = 79

;*******************************************************************************
; expression errors
ERR_NOT_INTEGRAL         = 80

;*******************************************************************************
; LINK file ALIGN errors
ERR_INVALID_ALIGNMENT    = 81

; Monitor watch errors
ERR_WATCH_EXISTS         = 82

; C64 SID loader errors
ERR_SID_FORMAT           = 83
ERR_SID_ADDRESS          = 84

; RPN list, operator stack or float literal pool exhausted
ERR_EXPRESSION_TOO_COMPLEX = 85

ERR_DISK_FULL = 86

; monitor image mode selected without a completed linked image
ERR_NO_LINKED_IMAGE = 87

; drive debugger
ERR_DEBUGGER_NOT_INSTALLED = 88	; drive reset while a program is debugged
ERR_DRIVE_STACK_OVERFLOW   = 89
ERR_NO_ACTIVE_PROGRAM      = 90
ERR_BREAKPOINT_IN_ROM      = 91	; a BRK can't be planted in the drive's ROM

;*******************************************************************************
; drive address space (.DRIVE/.ENDDRIVE) errors
ERR_DRIVE_NOT_ABSOLUTE     = 92
ERR_NESTED_DRIVE           = 93
ERR_ENDDRIVE_WITHOUT_DRIVE = 94
ERR_UNCLOSED_DRIVE         = 95

;*******************************************************************************
; debug-info unit errors
ERR_TOO_MANY_UNITS = 96
ERR_UNKNOWN_UNIT   = 97

;*******************************************************************************
; drive debugger errors (continued)
ERR_NO_SUCH_BREAKPOINT = 98
ERR_DRIVE_DEBUG_OFF    = 99
ERR_DRIVE_BUSY         = 100	; DOS command while the drive's DOS isn't running

;*******************************************************************************
; general errors
ERR_OUT_OF_RANGE = 101	; a value is outside the range allowed

;*******************************************************************************
; DOS STATUS CODES
; Stands in for the code the drive reports in its error message when that
; message can't be read (e.g. the drive never answered).  It is outside the
; range of any real DOS code, so io::readerr's callers may map it like any
; other status.
DOS_ERR_UNKNOWN = $fe

.import __err_get

.scope err
	get = __err_get
.endscope

;*******************************************************************************
; RETURN_ERR
; Executes an RTS after loading .A with the given code and setting the carry flag
; - .C - set
; - .A - the error code
;
.macro RETURN_ERR code
	lda #code
	sec
	rts
.endmacro

;*******************************************************************************
; RETURN_OK
; Clears the carry and returns (RTS)
.macro RETURN_OK
	clc
	rts
.endmacro
