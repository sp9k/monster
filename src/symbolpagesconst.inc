SYM_RECORDS = 0
SYM_NODES   = 1
SYM_INDEXES = 2
SYM_NAMES   = 3

SYM_NAME_BLOCK = $08	; bytes of each name to compare at a time

; Bits in the FILE byte of a symbol record.
LABEL_ASSEMBLED = $80
LABEL_FILE_MASK = $7f

; Offset of the object-owner table after the hash nodes.
; Each byte identifies the object that owns a symbol during linking.
SYM_LINK_OWNERS = 4 + 4096*4

; Name-only macro declarations collected during one source-file load.
SYM_DISCOVERY_MACROS = $10 + 4096*12

; File lists share the unused tails of the record and hash-node pools.
SYM_FILE_NEXT_SPLIT   = $0a00
SYM_FILE_NEXT_RECORDS = SYM_DISCOVERY_MACROS + 128*$11
SYM_FILE_NEXT_NODES   = SYM_LINK_OWNERS + 4096
SYM_FILE_HEADS        = SYM_FILE_NEXT_RECORDS + SYM_FILE_NEXT_SPLIT*2

; Slot zero is the end marker. Its address overlaps the last file links.
; Slots 1-63 hold the next slot, three range words, and the symbol count.
SYM_EDIT_SLOTS = $40
SYM_EDIT_SIZE  = $09
SYM_EDIT_QUEUE = $5c00
SYM_EDIT_FILES = (SYM_EDIT_QUEUE+SYM_EDIT_SLOTS*SYM_EDIT_SIZE+$ff) & $ff00
