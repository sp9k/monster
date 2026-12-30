## Monitor

The monitor is a text-based interface for debugging programs and manipulating
program state.  It offers the same functionality as the GUI debugger plus a plethora of other commands to
manipulate the program state.  The monitor and graphical debugger affect the same global debug state.
Changes made in one (e.g. creating a watch) will be reflected in the other.

Input in the monitor is buffered as with BASIC commands (but unlike the graphical
debugger). Lines are entered and when you wish to execute them, press {c64-key}`RETURN`.

---

### Activation

Press {c64-key}`F7` to activate the monitor as a window.  In this mode the editor (or, while debugging,
the source view) remains visible above the monitor window.  The window may be resized with {c64-keys}`C= + K`
(grow) and {c64-keys}`C= + J` (shrink).  These keys work both while the monitor is active and from the editor
while the window is open.

Press {c64-keys}`C= + Z` while the monitor has focus to maximize it or restore its previous size.

The monitor can be activated from the editor both during normal editing and while debugging.
The default state of the virtual machine when you boot is the state of the Vic right after its normal
cold start procedure executes, which is what you will see in the monitor if entered without first
assembling a program.

When the monitor is quit (the `x` command), the window is left onscreen (as with other GUI windows).
Press {c64-key}`F7` to re-enter it.  Press {c64-keys}`C= + Q` while the monitor window has focus to close it, just like other windows.

### Modes

The monitor can operate in three modes: VIRTUAL (the default), EXTENDED, and DRIVE.
Type `ex` to enter extended mode or `drive` to enter drive mode. Type `x`
to return to virtual mode.

#### Virtual Mode (Default)

In VIRTUAL mode, the monitor interacts with the simulated "virtual" state
of the machine.  This is the same state that is affected during normal debugging.

#### Extended Mode

EXTENDED mode exists to allow patching the actual physical RAM where the user program's
back-up is stored. Use cases for this are quite particular.  If you need to
store information to the image that cannot be known until AFTER linking (like a
checksum) you can use this to do so.

Extended mode addresses the linked image with 24-bit offsets, beginning at `$000000`.

In extended mode, `m`, `mf`, `p`, `f`, `move`, `c`, `h`, `dump`, and `s` commands all operate on the
image. Writes beyond the image's length extend it, and writing below the active image's start address
lower the image's base to include the new bottom.


```
$ex
Em $010000 $010008
Ep $010002 $ea
Ef $010004 $010008 $00
Es $000000 $020000 patched.bin
Eq
$
```

`ex` requires a completed linked image; a failed or unfinished rebuild
makes image memory commands unavailable. Switching modes resets image display
continuation to zero.

The `a` and `d` commands are not available in extended mode, and `new` is only available in virtual mode.
Registers, execution controls, breakpoints, and watches also always refer to the simulated CPU
regardless of mode (except in DRIVE mode; see [Drive debugging](#drive-debugging)).

#### Drive Mode

DRIVE mode redirects commands to/from the drive instead of the simulated memory.
When activated, a floppy disk indicator is shown for the prompt.
The 1541, 1570/1571, and 1581 drives are supported by this mode.

**Syntax:** `drive [device]`

With no argument, the target drive is the one currently selected (and it
follows that selection if it changes later).  To access a different drive,
give its device number (8-30).  The number is an expression, so bare numbers
are decimal: `drive 9` and `drive $09` both select device 9.  An invalid
device number reports `range error` and leaves the mode unchanged.  Every
command in drive mode, including assembling with `a`, uses the chosen device.

```
$drive
Dm $0300 $0308
Da $0600 "drivecode.s"
Dd $0600 $0606
Dx
$
```

In drive mode, `g <address>` runs the code at the given address _on the drive_
(not the host program), by using the drive debugger (see below).

```
Da $0500 "drivecode.s"
Dg $0500
```

Note that commands that read/write a large amount of data may take some time as each
byte is handled via a separate DOS command. Press {c64-key}`RESTORE` if you wish/need
to abort a long running operation.

Be careful in this mode as you may disrupt memory in the drive that could end up corrupting
the disk.

#### Drive debugging

In DRIVE mode, the execution and breakpoint commands debug code running on the
drive instead of the host's simulated program.

To enable more useful debugging, a small debug stub may be installed to the drive,
however, this off by default.  Leaving the debug stub disabled is useful if you are testing code
that requires full use of the drive's RAM since the RAM debugger must be installed in
the drive's memory, which can eat into precious drive-side resources.

With debugging off, you can still assemble code to the drive, disassemble it (or read the drive's
memory in other ways), and execute code with the `g` command, which will simply send the appropriate
`M-E` DOS command to run it. The monitor will not wait for `g` execution to complete in this mode,
but drive commands will fail with `drive is busy` until the program returns to the DOS.

To enable more robust debugging, use the `debug on` command. This command uploads a RAM debugger,
a small program that enables stopping, stepping, and breakpoints. To disable the debugger, use the
`debug off` command.

Drives containing Monster's dedicated debug ROM can be debugged without the RAM debugger; see
[OneROM drive debugging](#onerom-drive-debugging).

| COMMAND             | DESCRIPTION                                                                  |
|---------------------|------------------------------------------------------------------------------|
| `debug`             | shows the drive debugging mode (`off` or `ram`)                              |
| `debug on`          | turns drive debugging on by uploading the RAM debugger                       |
| `debug off`         | turns drive debugging off (the default)                                      |
| `debug page [page]` | shows or sets the page of drive RAM used by the RAM debugger (default `$03`) |

With debugging on:

| COMMAND        | DESCRIPTION                                                          |
|----------------|----------------------------------------------------------------------|
| `g address`    | runs a new program at `address` in the drive                         |
| `g`            | continues the stopped program                                        |
| `t address`    | simulates a new program at `address` until it reaches a breakpoint   |
| `t`            | simulates the stopped program until it reaches a breakpoint          |
| `r`            | shows the stopped program's registers                                |
| `z`            | steps one instruction                                                |
| `n`            | steps one instruction, running a subroutine (`JSR`) as one           |
| `zo`           | runs until the current subroutine returns                            |
| `b`            | lists the drive breakpoints                                          |
| `ba address`   | adds a drive breakpoint                                              |
| `bl file line` | adds a drive breakpoint at a source line of drive code               |
| `br id`        | removes a drive breakpoint by its ID (0-7) or address                |
| `verify`       | compares the drive's memory with the drive code of the last build    |

NOTE: the `r`, `z`, `n`, `zo`, `t`, and `g` (without address) require the debugger to be installed
(they will error with `drive debug off` if it's not).

With the RAM debugger, `g` runs the program in the drive at full speed with
**breakpoints disabled**.  Breakpoints cannot be installed with the RAM-based drive debugger
because the 1541's stock ROM does not provide a usable vector for the BRK instruction.

Breakpoints only stop the program while it is simulated: by `t`, `n`, and `zo`.
Note that simulation of these is especially slow when debugging the drive code (see [How it works](#how-it-works)).


When the program stops (at a breakpoint or after a step), its registers and the
instruction at the drive's PC are shown.  Execution ends when it returns from the code that `g`
entered at (the matching `RTS` instruction).

```
Ddebug on
Dba $0507
Dt $0500
 pc  a  x  y  sp nv-bdizc
0507 06 00 00 40 00 10000
$0507 inx
Dz
 pc  a  x  y  sp nv-bdizc
0508 06 01 00 40 00 10000
$0508 bne $050c
Dg
program exited
```

##### Source-level debugging

Drive code assembled with source mappings can be debugged using the line mappings
generated from `.DRIVE` blocks in the assembled source code.

Assembling an assembly "unit" from the monitor (e.g. `a $1000 test.s`)
adds mappings for that unit, which can be managed with the `UNIT` and `UNLOAD`
commands.  Note that doing a full assembly of your program from the editor will
reinitialize assembly state and wipe all units.


##### Verifying drive code

A host program usually stores its drive code in its own memory and uploads it
with `M-W` commands.  To ensure the drive contains a correct copy of the
uploaded code, run the `verify` command.  If a mismatch is found,
the monitor will list differing bytes: `$<drive address> <drive's value> <assembled value>`.
If everything is correct, the command will print `verify ok`.

```
Dverify
$0500 00 a9
$0501 ff 05
Da $0500 "drivecode.s"
Dverify
verify ok
```

Code can be assembled/uploaded directly to the drive with the `a` command. In this case, verification is not supported.

##### How it works

The RAM debugger is a small program (~1 page) uploaded to the drive's memory.
It handles entry into the code to debug (e.g. `g $514`) as well as saving the
state of the drive when execution completes or is interrupted.

Note that the CBM DOS is used to handle reading/writing to the drive
including memory-based commands like `m`, `d`, `p`, `@`, etc. Clobbering important
DOS state may impair functionality.

With the RAM debugger active, steps are simulated by the monitor,
which reads and writes the drive's memory with DOS commands and simulates the
instruction instead of running it directly on the drive.  Instructions that
access the drive's I/O (`$1800`-`$7fff`), on the other hand, are copied to the
RAM debugger and physically run on the drive instead.  Because the monitor reads
the drive's ROM as well as its RAM, `z` can step into and through the DOS ROM.

The `g` command runs the program natively (at full speed) until it returns.
Breakpoints are **not** supported in this mode.  The trace (`t`) command
simulates the program until it reaches a breakpoint or returns, and `n` and
`zo` simulate until the subroutine returns (or a breakpoint is reached).
{c64-key}`RESTORE` halts simulation of any of these.

While a program runs natively, the drive's DOS is busy and cannot answer on the serial bus,
so the monitor polls it until the DOS answers again (meaning the program
returned to it).  {c64-key}`RESTORE` stops the monitor from waiting (`program running`) but
can't stop the program, which may/will keep running in the drive.  A
subsequent `g` will wait for it again. Until the user program returns, the bus is stalled for
every device, and drive mode commands will error with `drive is busy`.

The DOS answers the monitor's memory commands with its serial bus code, which
requires proper configuation of VIA1.  To accomodate this, on the 1541 and 1570/1571, the
RAM debugger swaps VIA1's port B (`$1800`), its data direction (`$1802`), PCR
(`$180c`), and interrupt enables (`$180e`) at every stop and resume.

VIA2's PCR (`$1c0c`), which selects the disk head's read or write mode, is swapped the
same way. This is to prevent destructive behavior, where a program stopped while writing
could be left overwriting the track.  The motor and LED bits of VIA2's port B (bits 2 and 3
of `$1c00`) are also swapped to stop the disk from spinning while the program is stopped.
Note that the disk takes a moment to get back up to speed, so the first reads after a resume may fail.
Also be warned that stepping through code with the disk head in write mode is still certain to cause
disk corruption.  This protection simply prevents destruction while the monitor has control.
See more in the "Limitations" section below.

The 1541, 1570/1571, and 1581 are supported.  Changing the drive with `drive`
clears the drive breakpoints and any stopped program.

##### Limitations

Debugging a remote mechanical device like a floppy drive is a complex undertaking,
and it requires some careful considerations on your part.  Unlike when you debug
on your Vic-20, which virtualizes essentially all the state while you debug,
the disk drive has very scarce resources that must be shared.  It is also particularly
sensitive to timing due to the physical nature of a spinning disk. To minimize your
chance of destroying data, make sure to understand and heed the following limitations.

- Simulation takes a few DOS commands per instruction that misses the
  monitor's small cache of drive memory, so `t`, `n`, and `zo` are far
  slower than the drive.  Timing sensitive code, which it is very likely you
  are writing, must be run with the `g` command in realtime.
- Breakpoints only stop a simulated program (`t`, `n`, and `zo`); they are
  not supported at full speed execution (`g`)
- The DOS's IRQ handler (job loop) is suspended while a program is being simulated.
- Only code started with `g address` can be stopped.  DOS jobs (which run in
  the drive's interrupt handler) can't be debugged this way.
- The program's stack below the point where it was started is limited to 64
  bytes, and entering through the RAM debugger uses 2 more bytes of stack
  than a plain `M-E`.
- Only VIA1's port B, data direction, PCR, and interrupt enables, and
  VIA2's PCR and its port B motor and LED bits, are swapped at a stop.  A
  program that pulls CLK or DATA while it runs still holds up the monitor
  until it stops, and its other VIA1 and VIA2 changes stay in effect while it
  is stopped.  The head stays on the track the program stepped it to, so the
  DOS's next disk command may have to find its track again.  Nothing is
  swapped on the 1581, whose motor stays as the program left it.
- Avoid stopping or stepping code that writes to the disk. The overhead of
  the debugger will likely lead to disk corruption. Use the `g` command to run
  these in realtime.
- The RAM debugger's page must not be used by the program or by the DOS.  Use
  `debug page` to move it (`$03`-`$1f`; pages above `$07` exist only on the
  1581, and will be rejected on other drives).  The page can't be changed while a
  program is running.  The default, `$0300` (buffer 0), is the buffer the DOS allocates
  last; file I/O takes buffers from the top down.  Avoid `$0700` on the
  1541/1571: it holds the disk's BAM, and a disk write after the RAM debugger
  replaced it would write the RAM debugger to the disk as the BAM.
- While a program is stopped, the RAM debugger's page is reserved with a `#n`
  direct-access channel (secondary address 14) so that the DOS doesn't use it
  for file I/O.  Only pages `$03`-`$07` (buffers 0-4) can be reserved, and only
  if the DOS isn't already using the buffer (`$0700` never is).  The
  channel is closed when the program exits or the drive or page changes.
- Other disk I/O while a program is stopped uses the DOS's free buffers
  (`$0300`-`$06ff`) and may overwrite drive code there.  The source view is
  the exception: when it loads a file that isn't open in the editor, the
  monitor first saves the drive pages holding code assembled with `.DRIVE`
  (up to 8 pages) and writes them back afterwards.  Drive code without
  debug information, code beyond those 8 pages, and the program's data
  (e.g. a sector it read into a buffer) are not protected.
- Memory accesses during debugging are handled via a DOS memory command,
  which uses some zero page addresses as well as the command buffer (`$0200`-`$0229`).
  Program values there are likely to be clobbered.
- A program run natively (`g`) that never returns can
  only be stopped by resetting the drive (power it off and on, or press its
  reset button if it has one).
- While a program runs natively, the drive acknowledges ATN in hardware but
  its DOS never releases DATA, so the serial bus is stalled for _every_
  device, not just the drive being debugged.  If you press {c64-key}`RESTORE`
  to stop waiting for the program, don't do any other disk I/O (saving or
  loading a file, reading the directory, printing, etc.) until it returns.
  The monitor's drive commands check the bus first and fail with
  `drive is busy`, but the KERNAL's serial routines wait forever and the
  machine hangs.
- The monitor checks the bus by asserting ATN, as if to start a command, so
  every device sees ATN pulses both while `g` waits and before each drive
  command runs.  A program that uses the serial bus itself (e.g. a fast
  loader) may be disrupted by these pulses; run it with `debug off`.
- A stopped program's state is kept in the RAM debugger's page.  If the drive
  is reset or that page is overwritten while the program is stopped, the
  program is lost and can't be continued.

#### Dedicated ROM Debugger

This section only applies to drives whose DOS ROM has been replaced with
Monster's debug ROM (for example on a One ROM).
Other drives and builds use the RAM debugger described previously in
[Drive debugging](#drive-debugging).

A drive whose DOS ROM has been patched with Monster's ROM monitor can be
debugged without the RAM debugger. This debugger requires no upload and no drive RAM
is used. The debugger talks to the drive over the serial bus's CLK and DATA lines instead
of DOS commands.
Execution and breakpoint commands are the same as with the RAM debugger,
with the differences listed below.

##### Differences from the RAM debugger

With the debug ROM:

- Software breakpoints are available within user code (although not in ROM).
- An instruction that accesses the drive's I/O is run below the monitor's
  stack instead of in the RAM debugger's page, and with IRQs masked.
- The `g`, `n`, and `zo` commands run the program in the drive at
  full speed with a `BRK` where it should stop.  In cases where `n` and `zo` return
  into ROM (where no `BRK` can be installed), the commands will fallback to
  simulation instead.
- `t` simulates the program until it reaches a breakpoint, as with the RAM
  debugger, so it can stop in ROM.
- The DOS's IRQ handler (its job loop) doesn't run while a program is
  stepped or simulated, only while it runs in the drive.
- {c64-key}`RESTORE` interrupts the wait for a running program
  (`program running`); `g` waits for it again.
- While a program is stopped the drive is in the ROM monitor and the DOS
  doesn't answer commands. Memory commands still work.  `debug off` (or starting a new program)
  returns the stopped program to the DOS through its exit.
- The monitor uses 18 bytes of stack below the program's while stopped, and
  steps that change the SP need a few more.

The DOS is untouched otherwise, the drive behaves as a stock drive until a program is started with
`g address`.

### File redirection
The output from a given monitor command can be redirected to file instead of the screen by using the
redirect (`>`) operator.  When placed at the end of a command, the redirect operator writes all output from
that command to the following file.

For example:

`r > regs.txt`

Will write the contents of the simulated 6502's registers to the disk file `regs.txt`

### Command History

The cursor keys allow you to navigate to previous commands (UP) or more recent ones (DOWN).
The last 16 commands are saved for recall in this way.

### Commands

The table below is a quick reference for the available monitor commands. See
the corresponding command section for syntax, argument details, and examples.

Arguments to commands are separated by whitespace.  This means that **expression parsing behaves
differently** than it does in other parts of Monster.  For example `M 10 + 30` is not a valid
expression.  Expression parsing breaks at each whitespace, meaning the first argument is
interpreted as `10` the second as `+` (illegal, by the way), and the third as `30`. The correct
invocation would be `M 10+30`.

```{warning}
The `a`, `f`, `move`, `p`, and `new` commands change simulated memory
immediately. They may clobber active program state you are debugging.
```

| COMMAND   | NAME                        | DESCRIPTION                                          |
|-----------|-----------------------------|------------------------------------------------------|
| `?`       | `EVAL`                      | evaluates the following expression and prints result |
| `@`       | `DOS COMMAND`               | sends a DOS command and prints the drive's status    |
| `a`       | `ASSEMBLE`                  | assembles an instruction into memory                 |
| `b`       | `LIST BREAKPOINTS`          | lists the active breakpoints                         |
| `ba`      | `ADD BREAKPOINT AT ADDRESS` | adds a breakpoint at an address                      |
| `bl`      | `ADD BREAKPOINT AT LINE`    | adds a breakpoint at a source line                   |
| `br`      | `REMOVE BREAKPOINT`         | removes a breakpoint by ID                           |
| `bt`      | `BACKTRACE`                 | displays a rendered view of the call stack           |
| `c`       | `COMPARE`                   | compares two blocks of memory                        |
| `clear`   | `CLEAR`                     | clears the monitor display                           |
| `d`       | `DISASSEMBLE`               | disassembles a range of memory                       |
| `debug`   | `DRIVE DEBUGGING`           | shows/sets drive debugging mode or page (drive mode) |
| `drive`   | `DRIVE MODE`                | selects a disk drive's memory (optional device #)    |
| `dump`    | `DUMP MEMORY`               | renders memory as assembleable `.db` directives      |
| `ex`      | `EXTENDED MODE`             | selects the linked image's memory                    |
| `f`       | `FILL MEMORY`               | fills a memory range with one or more values         |
| `files`   | `SHOW FILES`                | lists files in the current debug information         |
| `g`       | `GO`                        | continues execution, optionally at a new address     |
| `h`       | `HUNT`                      | searches memory for a sequence of values             |
| `labels`  | `LABEL LINES`               | shows/turns label lines in disassembly on or off     |
| `m`       | `SHOW MEMORY`               | displays the contents of memory                      |
| `mf`      | `SHOW FLOATS`               | displays memory as five-byte CBM floats              |
| `move`    | `MOVE MEMORY`               | copies a range of memory to a new address            |
| `new`     | `INITIALIZE BASIC`          | re-runs the BASIC warm-start process                 |
| `n`       | `STEP OVER`                 | runs the next instruction, stepping over subroutines |
| `p`       | `POKE MEMORY`               | writes a byte to memory                              |
| `r`       | `REGISTERS`                 | displays the simulated 6502 registers                |
| `s`       | `SAVE MEMORY`               | saves a memory range to a file                       |
| `t`       | `TRACE`                     | continues execution with tracing enabled             |
| `units`   | `LIST UNITS`                | lists the units in the current debug information     |
| `unload`  | `UNLOAD UNIT`               | removes an assembly's debug information              |
| `verify`  | `VERIFY DRIVE CODE`         | compares drive memory with built drive code (drive)  |
| `w`       | `LIST WATCHES`              | lists the active watches                             |
| `wa`      | `ADD WATCH`                 | adds a load-and-store watch                          |
| `wal`     | `ADD LOAD WATCH`            | adds a load watch                                    |
| `was`     | `ADD STORE WATCH`           | adds a store watch                                   |
| `wr`      | `REMOVE WATCH`              | removes a watch by ID                                |
| `x`       | `QUIT`                      | returns to virtual mode, or exits if already in it   |
| `z`       | `STEP`                      | runs one instruction                                 |
| `zo`      | `STEP OUT`                  | runs until the current subroutine returns            |

Arguments shown in square brackets are optional. Most address and value
arguments may be expressions, such as `label+10`.

#### Evaluate

**Syntax:** `? expression`

**Behavior:** Evaluates the following expression and prints the result.

````{example}
With `SCREEN_H` defined as 24:

```text
$? (2.0*SCREEN_H)
48
$? 2*24
$0030
```

Floating-point results are printed in decimal. Integer expressions use unsigned
24-bit arithmetic, wrapping at `$ffffff`.  Literals unrepresentable in 24-bits are not allowed.

```
$? $ffff+1
$010000
$? $10000*3+$20
$030020
```
````

#### DOS command

**Syntax:** `@[command]`

**Behavior:** Sends `command` (if given) to the drive's command channel and
prints the drive's status.  With no command, only the status is read.  The
drive is the one that drive mode uses (see `drive`), and the command works in
every mode.  Commands are sent up to 40 characters; spaces after the `@` are
skipped.  Letters before the first `:` (the command itself) are sent as the
capitals the DOS expects, so `@i` and `@ui` work as typed; everything after
the `:` (filenames, arguments) is sent unchanged, so `@s:drv.a` scratches the
file Monster saved as `drv.a`.

````{example}
```text
$@
00, OK,00,00
$@ui
73,CBM DOS V2.6 1541,00,00
$@i0
00, OK,00,00
```
````

#### Assemble

**Syntax:** `a address instruction`

**Behavior:** Assembles the instruction at the address given by the expression. After a
successful assembly, the monitor prepares another `a` command at the address
immediately following the new instruction.

````{example}
Enter the first instruction, then complete each prepared command with the next instruction.

```text
$a $2000 lda #$00
$a $2002 sta $900f
$a $2005 rts
$a $2006
```

The monitor begins each new line with the next address. Press RETURN without an instruction at `$2006` to finish.
````

Macros and repeat blocks (`.REP`) can be defined in the monitor too as
shown below:

```
$a $2000 .mac color value
$a $2000 lda #value
$a $2000 sta $900f
$a $2000 .endmac
$a $2000 color 7
$a $2005 .rep 3,I
$a $2005 rol $1000+I
$a $2005 .endrep
$a $200b
```

As with normal assembly, nested repeats (including repeats inside macro definitions and
macro calls inside repeats) are supported.

As long as the assembly state is not reset (e.g. via a full assembly of a buffer), macros defined
in this way are available.

#### Assemble File

An entire file can be assembled with the `a` command as well.

```{example}
$a $1000 hello.s
```

This will perform the full two pass assembly on the contents of `hello.s`.

Debug information is recorded for the file in every mode (virtual and drive), so
its lines can be used for source-level debugging.  Each file assembled this way
adds a *unit* to the current debug information, alongside the program built in
the editor.  Assembling the same file again replaces that file's previous unit.
A full assembly from the editor clears every unit.  Use `units` to list the
units and `unload` to remove one.

#### List breakpoints

**Syntax:** `b`

**Behavior:** Lists every active breakpoint, including the ID used by the `br` command.

````{example}
With two enabled source breakpoints:

```text
$b
* 00 GAME.S L:120 [MAIN] $2000
* 01 GAME.S L:148 [DRAW] $2040
```

IDs are hexadecimal. Here `*` represents the enabled-breakpoint icon shown by the monitor.
````

#### Add breakpoint at address

**Syntax:** `ba address`

**Behavior:** Adds a breakpoint at the given address. If debug information maps the address
to a source line, the breakpoint is associated with that line as well.

````{example}
With no existing breakpoints, `main=$2000`, and `$2003` mapped to line 121 of `game.s`:

```text
$ba main+3
$b
* 00 GAME.S L:121 [MAIN] $2003
```

Adding the breakpoint is silent; the `b` command displays it (`*` is the enabled-breakpoint icon).
````

#### Add breakpoint at line

**Syntax:** `bl filename line`

**Behavior:** Adds a breakpoint at the given line in a file loaded with the current debug
information.

````{example}
With no existing breakpoints and line 120 of `game.s` mapped to `main` at `$2000`:

```text
$bl game.s 120
$b
* 00 GAME.S L:120 [MAIN] $2000
```

The following `b` confirms the addition
````

#### Remove breakpoint

**Syntax:** `br id`

**Behavior:** Removes the breakpoint with the given ID. Use `b` to list breakpoint IDs.

````{example}
With breakpoint 00 as the only breakpoint:

```text
$br 0
$b
$
```

Removal is silent. If no breakpoints left, `b` prints nothing
````

#### Backtrace

**Syntax:** `bt [offset]`

**Behavior:** Displays a rendered view of the call stack, beginning just above the current
stack pointer. The optional offset adjusts the starting position and must be
less than `$80`. Stack contents are inferred, so data stored on the stack may
appear as an invalid frame.

````{example}
Suppose SP is `$f3`, `draw=$2040`, and `main=$2000`. The stack contains saved return addresses `$2048` at `$01fc` and `$2007` at `$01fe`.

```text
$bt 8
$FC $2046 DRAW+$0006
$FE $2005 MAIN+$0005
```

The offset skips eight stack bytes. Each row shows the stack offset, the inferred JSR address, and its nearest symbol plus offset.
````

#### Compare

**Syntax:** `c address1 address2 count`

**Behavior:** Compares `count` bytes beginning at the two addresses and displays each pair
that differs.

````{example}
```text
$f $2000 $2020 $00
$f $2100 $2120 $00
$p $2103 $ff
$p $2110 $80
$c $2000 $2100 $20
2003 2103 $00 $FF
2010 2110 $00 $80
```

Each output row gives the two addresses followed by their differing byte values. Equal bytes produce no output.
````

#### Clear

**Syntax:** `clear`

**Behavior:** Clears the monitor and returns the cursor to the origin.
Pressing {c64-keys}`C= + L` performs the same action.

````{example}
```text
$clear
```

The display is cleared and a new `$` prompt appears at the top of the monitor.
````

#### Disassemble

**Syntax:** `d [start [end]]`

**Behavior:** Disassembles memory beginning at `start-address`. If no end address is given,
the command disassembles at least `$10` bytes. If no start address is given,
disassembly continues from the monitor's current default address.

````{example}
With bytes `$a9,$00,$8d,$0f,$90,$e8,$d0,$fd` at `$2000`:

```text
$d $2000 $2008
$2000 LDA #$00
$2002 STA $900F
$2005 INX
$2006 BNE $2005
```

Addresses are shown on screen. When disassembly is redirected to a file, the address column is omitted.

```text
$d $2000 $2008
$2000 LDA #$00
$2002 STA $900F
loop:
$2005 INX
$2006 BNE $2005
```

As shown above, by default, labels are also shown at their addresses.
Use `labels off` to hide label lines (see [Label lines](#label-lines)).

#### Label lines

**Syntax:** `labels [on|off]`

**Behavior:** Turns the `label:` lines shown by the disassemble (`d`) command
on or off.  If no argument is given, shows the current setting.  On by default.

```text
$labels off
$labels
labels off
```

#### Dump memory

**Syntax:** `dump [start [end]]`

**Behavior:** Renders the selected memory as assembleable `.db` directives. If no end
address is given, the command dumps `$40` bytes. If no start address is given,
the dump begins at the monitor's current default address. This command is
particularly useful with [file redirection](#file-redirection).

````{example}
Suppose `$1000` contains the eight sprite bytes shown below.

```text
$dump $1000 $1008 > data.s
```

The command writes this line to `data.s`, rather than displaying it:

```text
.DB $18,$3C,$7E,$FF,$FF,$7E,$3C,$18
```
````

#### Fill memory

**Syntax:** `f start end value [, value ...]`

**Behavior:** Fills the half-open range `[start-address, end-address)` with the given values.
When more than one value is supplied, the sequence repeats until the range is
full.

````{example}
```text
$f $1000 $1010 $00, $ff
$m $1000 $1010
1000:  00 FF 00 FF 00 FF 00 FF ........
1008:  00 FF 00 FF 00 FF 00 FF ........
```

The fill itself is silent; `m` verifies the repeating pattern.
````

#### Show files

**Syntax:** `files`

**Behavior:** Lists every source file loaded in the current debug information.

````{example}
With debug information loaded for these two source files:

```text
$files
GAME.S
SPRITES.S
```
````

#### List units

**Syntax:** `units`

**Behavior:** Lists all units in the current debug information.
A unit is the debug information from one assembly.  Unit 0 (`main`) is the
program from a full assembly in the editor, the result of a _link_, or a program loaded
with its debug information.  Each file assembled from the monitor (`a address "file"`)
creates another unit named after that file.

Each line in the list shows the unit's index, file name, its address range,
and (optionally) a tag: `main`, reserved for the "main" assembly (unit 0), or `drive` if the unit
was assembled into the disk drive's memory.

For units covering the same addresses, the most recently assembled one is mapped for
source-level debugging.

````{example}
With a program built in the editor and a drive routine assembled from the monitor:

```text
$units
 0 main.s     $1001-$1c40  main
 1 patch.s    $1e00-$1e80
 2 drive.s    $0500-$0588  drive
```
````

#### Unload unit

**Syntax:** `unload index` or `unload "name"`

**Behavior:** Removes the debug information of the unit with the given index or
file name.

````{example}
Either command removes the drive routine's unit (by index or by name):

```text
$unload 1
$unload "drive.s"
```
````

#### Go

**Syntax:** `g [address]`

**Behavior:** Continues execution without tracing. If an address is supplied, it becomes the
new program counter before execution begins.  In drive mode the address is
required and the code runs in the drive instead (see [Drive Mode](#drive-mode)).

````{example}
```text
$g main
```

Execution resumes at `main`. The command does not print a success message; press RESTORE to interrupt the running program.
````

#### Hunt

**Syntax:** `h start value [, value ...]`

**Behavior:** Searches from `start-address` through `$ffff` for the first occurrence of the
given sequence and displays its address.

````{example}
```text
$f $2000 $2020 $00
$f $2010 $2014 $de,$ad,$be,$ef
$h $2000 $de,$ad,$be,$ef
$2010
```

Only the first matching address is printed. If no match is found through `$ffff`, the command returns without printing an address.
````

#### Show memory

**Syntax:** `m [start [end]]`

**Behavior:** Displays memory beginning at `start-address`. If no end address is given, the
command displays `$40` bytes. If no start address is given, display continues
from the monitor's current default address.

````{example}
With `message=$2200` and `HELLO, MONSTER!` followed by a zero byte at that address:

```text
$m message message+$10
2200:  48 45 4C 4C 4F 2C 20 4D HELLO, M
2208:  4F 4E 53 54 45 52 21 00 ONSTER!.
```

Each row shows an address, eight hexadecimal bytes, and their character equivalents. Bytes outside `$20`–`$7f` are shown as dots.
````

#### Show floating-point memory

`mf [start [end]]` displays 5 bytes per value of the given address range.
The end address is exclusive. If the range doesn't contain a multiple of 5 bytes, the final row is displayed
without the floating point value.

EW

````{example}
```text
$mf $2000 $200a
2000: 80 00 00 00 00 .5
2005: 81 40 00 00 00 1.5
```
````

#### Move memory

**Syntax:** `move start end destination`

**Behavior:** Copies the half-open range `[start-address, end-address)` to `destination`.

````{example}
```text
$f $2000 $2010 $01,$02,$03,$04
$move $2000 $2010 $2100
$m $2100 $2110
2100:  01 02 03 04 01 02 03 04 ........
2108:  01 02 03 04 01 02 03 04 ........
```

The copy is silent; here `m` displays the destination post-command.
````

#### Initialize BASIC

**Syntax:** `new`

**Behavior:** Reinitializes user memory by running the BASIC warm-start process.

```{warning}
`new` resets the current BASIC user-memory state. Save anything you need before
running it.
```

````{example}
```text
$new
```

There is no textual result. The simulated BASIC user-memory state is reinitialized.
````

#### Poke memory

**Syntax:** `p address value`

**Behavior:** Writes the given byte value to an address.

````{example}
Assuming the surrounding bytes are zero:

```text
$p $00fb $2a
$m $00f8 $0100
00F8:  00 00 00 2A 00 00 00 00 ...*....
```

The write is silent; `m` confirms that `$00fb` now contains `$2a`.
````

#### Registers

**Syntax:** `r`

**Behavior:** Displays the current simulated 6502 register values. It also sets the
monitor's default address to the current program counter for subsequent `d`,
`dump`, or `m` commands.

````{example}
For a program paused at `$2000` with A=`$08`, X=`$03`, Y=`$00`, SP=`$ff`, status=`$24`, and the cycle counter at zero:

```text
$r
 PC  A  X  Y  SP NV-BDIZC ADDR      CLK
2000 08 03 00 FF 00 00100 ----         0
```

The `addr` field is `----` when the last instruction did not access data memory. If the cycle count is invalid it is shown as `???`.
````

#### Save memory

**Syntax:** `s start end filename`

**Behavior:** Saves the half-open range `[start-address, end-address)` to the given file.

````{example}
```text
$s $1000 $2000 memory.bin
```

On success, the prompt returns without a confirmation message. The file contains the selected memory range.
````

#### Step over

**Syntax:** `n`

**Behavior:** Runs the next instruction and returns to the monitor. A `JSR` and the called
subroutine are treated as a single instruction.

````{example}
Suppose `$2000` contains `jsr $2010`, followed by `sta $900f` at `$2003`. The subroutine contains `inx` and `rts`. Initially A=`$08`, X=`$03`, Y=`$00`, SP=`$ff`, status=`$24`, and the cycle count is zero.

```text
$n
TRACING.. PRESS [RESTORE] TO STOP
 PC  A  X  Y  SP NV-BDIZC ADDR      CLK
2003 08 04 00 FF 00 00100 01FF        14
STA $900F
```

The subroutine returns before the register display. The last stack read was at `$01ff`; the final line is the next instruction, which has not yet executed.
````

#### Trace

**Syntax:** `t`

**Behavior:** Continues execution with instruction tracing enabled.

````{example}
For a loop containing `inx` at `$2000` and `jmp $2000` at `$2001`, this is one possible result after pressing RESTORE. In this example A=`$08`, Y=`$00`, SP=`$ff`, status=`$24`

```text
$t
 PC  A  X  Y  SP NV-BDIZC ADDR      CLK
2001 08 04 00 FF 00 00100 ----      ???
JMP $2000
```

The state is shown as is when the trace is interrupted.
````

#### List watches

**Syntax:** `w`

**Behavior:** Lists every active watch, including the ID used by the `wr` command.

````{example}
With an unchanged load-and-store watch at `$00fb` (value `$20`) and a load watch covering `$1000`–`$10ff`:

```text
$w
00  $00FB: 20 LOAD/STORE
01  $1000-$10FF LOAD
```

IDs and byte values are hexadecimal. The mode suffix is `load` for loads, `store` for
stores, or `load/store` for both. A watch marked as changed has `!` after its ID.
````

#### Add watch

**Syntax:** `wa start [end]`

**Behavior:** Adds a watch that triggers when the selected address or range is either read
from or written to.

````{example}
With no existing watches, `player_x=$00fb`, and `player_y=$00fc`:

```text
$wa player_x player_y
$w
00  $00FB-$00FC LOAD/STORE
```

Adding the watch is silent; `w` displays the newly watched range (note "LOAD/STORE", meaning the watch is triggered on any access
````

Only one watch can cover an identical address range, regardless of its mode.
Adding the same address or range again reports `WATCH ALREADY EXISTS` and
leaves the existing watch unchanged. To change its mode, delete the existing watch first.

````{example}
Starting with no watches and `$20` stored at `$00fb`:

```text
$wal $00fb
$was $00fb
WATCH ALREADY EXISTS
$w
00  $00FB: 20 LOAD
$wr 0
$was $00fb
$w
00  $00FB: 20 STORE
```
````

#### Add load watch

**Syntax:** `wal start [end]`

**Behavior:** Adds a watch that triggers only when the selected address or range is read.

````{example}
With no existing watches:

```text
$wal $1000 $10ff
$w
00  $1000-$10FF LOAD
```

The `load` suffix confirms that this watch triggers only on loads.
````

#### Add store watch

**Syntax:** `was start [end]`

**Behavior:** Adds a watch that triggers only when the selected address or range is written
to.

````{example}
With no existing watches and `score=$00fd`:

```text
$was score score+2
$w
00  $00FD-$00FF STORE
```

The watch covers the three score bytes, including the ending address.
````

#### Remove watch

**Syntax:** `wr id`

**Behavior:** Removes the watch with the given ID. Use `w` to list watch IDs.

Removing a watch renumbers the remaining watches. List them again before
deleting another. You can also delete a watch in the graphical watch viewer by pressing
**DEL**.

````{example}
With watch 00 as the only watch:

```text
$wr 0
$w
$
```

Removal is silent. With no watches left, `w` prints nothing and the prompt returns.
````

#### Quit

**Syntax:** `x`

**Behavior:** Exits the monitor and returns to the editor or source view. The monitor window
remains onscreen until it is closed with {c64-keys}`C= + Q`.  Because that key
must be pressed while the window has focus, re-enter the monitor
({c64-key}`F7` or {c64-keys}`C= + W`) and press it there to close the window.

````{example}
```text
$x
```

Focus returns to the editor or source view; the command prints no confirmation.
````

#### Step

**Syntax:** `z`

**Behavior:** Runs the next instruction and returns to the monitor, displaying the updated
registers and next instruction.

````{example}
Suppose `$2000` contains `inx` and `$2001` contains `sta $900f`. Initially A=`$08`, X=`$03`, Y=`$00`, SP=`$ff`, status=`$24`, and the cycle count is zero.

```text
$z
 PC  A  X  Y  SP NV-BDIZC ADDR      CLK
2001 08 04 00 FF 00 00100 ----         2
STA $900F
```

X increases to `$04`, PC advances by one byte, and the cycle count increases by two. The printed `sta` is the next instruction.
````

#### Step out

**Syntax:** `zo`

**Behavior:** Runs until the current subroutine returns with `RTS`, then displays the updated
registers and next instruction.

````{example}
Suppose execution is paused at an `inx` followed by `rts` inside a subroutine. The saved return address is `$2002`, so execution resumes at `sta $900f` at `$2003`. Initially A=`$08`, X=`$03`, Y=`$00`, SP=`$fd`, status=`$24`, and the cycle count is zero.

```text
$zo
TRACING.. PRESS [RESTORE] TO STOP
 PC  A  X  Y  SP NV-BDIZC ADDR      CLK
2003 08 04 00 FF 00 00100 01FF         8
STA $900F
```

The two instructions take eight cycles, and the return restores SP to `$ff`.
````

### Monitor shortcuts

These keys perform monitor or window actions directly; they are not typed at
the monitor prompt.

| KEY                  | NAME                 | DESCRIPTION                                                          |
|----------------------|----------------------|----------------------------------------------------------------------|
| {c64-key}`F1`        | `VIEW SCREEN`        | toggles `$1000`-`$2000` between monitor and program memory           |
| {c64-key}`F2`        | `ENTER USER PROGRAM` | enters the running program, or BASIC if no program has been debugged |
| {c64-keys}`C= + L`   | `CLEAR`              | clears the monitor display, like the `clear` command                 |
| {c64-keys}`C= + K`   | `GROW WINDOW`        | grows the monitor window by one row in windowed mode                 |
| {c64-keys}`C= + J`   | `SHRINK WINDOW`      | shrinks the monitor window by one row in windowed mode               |
| {c64-keys}`C= + Z`   | `MAXIMIZE WINDOW`    | toggles the monitor window between maximized and its last size       |
| {c64-keys}`C= + Q`   | `CLOSE WINDOW`       | closes the monitor window (windowed mode only)                       |
| {c64-key}`RESTORE`   | `CLOSE ALL WINDOWS`  | closes every window and returns to the source editor                |
| {c64-keys}`C= + W`   | `FOCUS EDITOR`       | returns focus to the editor while leaving the monitor open           |
| {c64-keys}`Ctrl + K` | `WINDOW UP`          | cycles up through open windows, wrapping at the top                  |
| {c64-keys}`Ctrl + J` | `WINDOW DOWN`        | cycles down through open windows, wrapping at the bottom             |
