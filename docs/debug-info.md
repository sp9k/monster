# Debug information internals

Developer reference for Monster’s debug-information format. These implementation
details may change at any time and are not part of the user manual.

Debug information is stored in a few tables as described below. At a high level, these are:

  - FILE TABLE: maps file IDs to their filenames
  - BLOCKS: stores ranges of addresses and lines for blocks of code
  - LINE PROGRAMS: state machine that resolves addresses and line numbers when executed
  - UNITS: groups the BLOCKS produced by each assembly

## File table
The FILE TABLE maps filenames to an implicit ID, which is the index of a given filename in this table.


|  SIZE    | DESCRIPTION                     |
|----------|---------------------------------|
|   16     | filename 0                      |
|   16     | filename 1                      |
|   16     | ...                             |


## Blocks
To simplify the storage of chunks of noncontiguous addresses and multi-file programs, mappings are broken down into BLOCKS.
Each BLOCK header  defines a file id (BLOCKS will always reference one file only), and a range of lines and addresses.

The table below describes the layout of a BLOCK (header).


|  FIELD       | SIZE  | DESCRIPTION
|--------------|-------|-----------------------------------------------------------------
| base         |  2    | the (segment relative) address that this block begins at
| top address  |  2    | the (segment relative) top address represented by the block + 1
| base line    |  2    | the lowest line number represented by the block
| # of lines   |  2    | the number of lines in the range represented by the block
| file id      |  1    | index in the file table
| segment id   |  1    | segment id for the block (only used for linking)
| program      |  2    | address of the line mapping program
| program end  |  2    | address of the end of the line program


For BLOCKS that begin with a `.SEG` directive, addresses in that BLOCK are relative to a SEGMENT.
The SEGMENT table that the id references is described in more detail in the [object code internals](object-code.md#segments) document.

BLOCKS that begin with a `.ORG` directive, will contain the SEC\_ABS ($ff) segment id, which
means their addresses are absolute (not relative to any SEGMENT).  The linker will look up the link-time
addresses for all SEGMENTS and transform the addresses in the header to absolute ones.

BLOCKS assembled between `.DRIVE` and `.ENDDRIVE` use the SEG\_DRIVE ($fe) segment id.
Their addresses are absolute as with `SEG_ABS` blocks, but they represent addresses in the disk
drive's memory.  The `dbgi::addr2line_drive`, and `dbgi::line2addr_drive` routines are used to
look up these drive-based mappings.

The _top address_ for a BLOCK is the last address in the block + 1.
In other words, the range represented starts at the base address (inclusive)
and ends at the top address (exclusive): `[base, top)`.

Also note that a given BLOCK always represents a line/address range within a single file.
If the file changes during assembly, e.g. when a `.INC` directive is encountered, a new
BLOCK is created.

In the assembler, the pseudo-ops that force the creation of a block are:

  - including a file (`.INC`)
  - setting the address (`.ORG`, `.RORG`)
  - creating/activating a SEGMENT (`.SEG`, `.SEGZP`)
  - entering or leaving the drive's address space (`.DRIVE`, `.ENDDRIVE`)

## Line program
The line program facilitates compact mapping of line numbers to addresses.
It is a state machine with the following variables:

 - line number
 - address (or program counter)

Commands modify this state in order to produce the address <-> line mapping.
There are two types of instructions to handle this process: "basic" and "extended".
Each type is detailed below.

### BASIC instructions

The most basic operation, which is so common that it requires no special opcode, adds a small
offset to the current line number AND program counter.  These are both encoded into a single
byte according to the following layout:

|   FIELD     | BITS |  DESCRIPTION
|-------------|------|------------------------------------------------------
| line offset | 0-3  | number of lines to advance the "line" count
| addr offset | 4-7  | number of bytes to advance the PC or address offset

### Extended instructions

For cases when a small offset to either the line or address is not enough (e.g. a macro
that expands to more than 16 bytes), or generally to handle bigger "jumps" in the line mapping, these instructions are required.
The extended instructions begin with a $00 value prefix, which is not a valid basic instruction
because at least one of the line or address states must be advanced for each entry in the line table.

Below is the list of extended commands and their effects.

| COMMAND NAME  |  OPERAND  | CODE | OPERAND SIZE| EFFECT                                            |
|---------------|-----------|------|-------------|---------------------------------------------------|
| `SET_ADDRESS` | address   |  $01 | 2           | Sets the address to the given absolute address    |
| `RESERVED`    |    -      |  $02 | x           | Reserved (unused)                                 |
| `RESERVED`    |    -      |  $03 | x           | Reserved (unused)                                 |
| `ADVANCE_LINE`| offset    |  $04 | 2           | Moves the line by the given signed offset         |
| `ADVANCE_PC`  | offset    |  $05 | 2           | Moves the address by the given signed offset      |
| `SET_PC`      | address   |  $06 | 2           | Sets the address to the given absolute address      |
| `END`         |  -        |  $00 | 0           | Marks the end of the program (block)              |


````{note}

To illustrate how the BLOCK and LINE PROGRAM data look in memory, we will examine their
in-memory form for the following simple program:
```
.org $1000
    lda #$00
    sta $900f
loop:
    jmp loop
```

The BLOCK header sets up the file ID, line number, and (base) address.
In this program, we start with a base address of $1000 (.ORG $1000).  The first
meaningful line (line that may be executed) is line 2, so we store this in the header as well.
This example has 5 lines and occupies 8 bytes. With these two pieces of data we have enough information
to fill in the following selected header fields:

| FIELD                 | DATA
|-----------------------|--------------
| base address          | $00 $10
| top address           | $08 $10
| base line             | $02 $00
| number of lines       | $04 $00
| file ID               | $01
| line program address  | $00 $20

The state machine is initialized with values from the block header, so we enter the program with:

  - line number: 2
  - file ID: 1
  - address: $1000

Note that this corresponds to `lda #$00` in our code.  If we are looking for the address $1000 or line
number 2, we never actually execute any instructions in the line program as the initialization has
already landed us on our target.

All that's left now is to build the line program for this block.  As mentioned, "lda #$00" is implicitly
handled by the base state for the state machine, which means we only need two "basic" line-program
instructions to resolve "sta $900f" and "jmp loop".  Here's what those look like in memory:

| VALUE | DESCRIPTION                                                 |
|-------|-------------------------------------------------------------|
| $21   | move line by 1 and address by 2 (we are now at `sta $900f`) |
| $32   | move line by 2 and address by 3 (we are now at `jmp loop`)  |

````

## Debug information generation

The flow for generating debug information is:

 1. begin block: a new BLOCK is defined for the current file, line, and address
 2. add lines: instructions are added to the line program for the active block to produce a program capable of resolving the addresses and lines for each CPU instruction.
 3. end block: the most recently defined BLOCK is closed

## Units

A **UNIT** is a structure containing all BLOCKs produced by one assembly.

Debug information may hold several _units_ at once. Doing a full assembly will clear all debug information.
The "main" _unit_ is the result of this "full" assembly initiated from the editor, while assembling files from
the monitor (`a address "file"`) creates additional units.
  - UNIT 0 (main): this is the primary unit and is the result of a full assembly from the editor, a
    link operation, or a program loaded with its debug information.
  - UNIT 1..n (monitor units): created per file for each assembly from the monitor. These units are
    named based on the file they were assembled from, and are automatically unloaded/recreated
    if the file of the same name is reassembled.

Assemblies only append BLOCKS, so a unit always represents a contiguous group of BLOCKS. Each BLOCK's
line programs are contiguous as well.  The unit table records, for each unit:

| FIELD        | SIZE  | DESCRIPTION
|--------------|-------|-----------------------------------------------------------------
| file id      |  1    | (global) file ID of the unit's top-level file
| first block  |  1    | index of the unit's first BLOCK
| block count  |  1    | number of BLOCKS in the unit
| flags        |  1    | MAIN (unit 0 from a full assembly/link/load), DRIVE (has a SEG\_DRIVE BLOCK)

Up to 16 units may be defined at one time.

The flow from the previous section is wrapped by a unit:

 1. begin unit (`dbgi::begin_unit`): the unit's first block is the current number of BLOCKS
 2. the assembly begins and ends its BLOCKS as usual
 3. end unit (`dbgi::end_unit`): the block count is recorded.  A unit with no BLOCKS is dropped

When a UNIT is "unloaded" (`dbgi::unload_unit`, the monitor's `unload` command) debug information
is compacted into the area freed by the unload.

Saving a program or writing an object file writes only the main unit's debug information
(its BLOCKS and line programs).  If there is no main unit, no BLOCKS are written.

---

## Using debug information
Once debug information is generated, its primary function is to map lines to addresses and vice versa.

Both lookups search the BLOCKS newest-first.  Where units overlap (e.g. a file assembled from
the monitor over part of the main program), the most recent assembly wins.

### Mapping address to line

To map a given address to its corresponding line number, the line program for the block that contains
its address is executed.  Once the line program reaches a PC value equal to the one that is sought,
the current line number is returned.

### Mapping line to address

The line to address mapping works just like address to line mapping.  The first block containing the
file/line range being sought is executed.  When the line program's line number is equal to the one
requested, the PC value for the program at that point is returned.
