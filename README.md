<p align="center">
  <img width="718" alt="Screenshot 2024-09-17 at 7 52 42 PM" src="https://github.com/user-attachments/assets/8a0b14ef-3b51-4dbf-b85f-b272051a85e9">
</p>

## OVERVIEW

<img width="718" alt="Screenshot 2024-09-17 at 7 52 42 PM" src="https://github.com/user-attachments/assets/c8d3dae7-52f2-420b-95de-56edf8c89d2e">


Monster is an all-in-one development system comprised of an editor, assembler, debugger, and linker running natively on the Commodore VIC-20 and C64.
The design philosophy is uncompromising maximalism without sacrificing efficiency or code density.

Large RAM expansions have become ubiquitous on the Vic-20 in recent years, so the philosophy of
this project is to provide a rich feature set for a generously expanded memory configuration.
Virtually any feature that I deem valuable in an assembly IDE is implemented.  Monster leverages the Ultimem
expansion to implement the following features (and many more) while running in such a way that almost the entire
flat address space is still available for the user's program.


| Features                                                  |
|-----------------------------------------------------------|
| 40 column bitmap-based editor                             |
| vi-style keybindings                                      |
| interactive source-level debugger                         |
| linker                                                    |
| breakpoint editor                                         |
| memory viewer/editor                                      |
| robust label support (including anonymous and local)      |
| directory viewer                                          |
| symbol viewer                                             |
| automatic formatting and syntax checking                  |
| powerful macro support                                    |
| virtual memory for user program isolation                 |
| user-defined character editor                             |
| many, many more...                                        |

For more information about each of the major components of Monster, refer to the documents
linked below.

 **[Assembler](docs/assembler.md)**

 **[Editor](docs/editor.md)**

 **[Debugger](docs/debugger.md)**

 **[Monitor](docs/monitor.md)**

 **[Linker](docs/linker.md)**

---

## REQUIREMENTS

The C64 version uses a Magic Desk cartridge and a 16 MiB REU.
The VIC-20 version requires the [Ultimem](https://www.go4retro.com/products/ultimem).

Much of this RAM is used to store the multiple source code buffers (up to 8), but it is also used to store code, debug-info, and other data.

The banked memory allows the user program to execute in almost complete
isolation.  The user program state is entirely backed up in the Ultimem, which means that, although this environment consumes a vast amount of
memory itself, everything except address the IO address space ($9800-$9fff) is preserved when control moves between the
editor and the user program.  Moreso even than small monitor cartridges, the program itself is virtually unaware of the resident tooling.

## RUNNING

Use the cartridge image for your machine’s video standard. From the repository root,
start the C64 version in VICE with one of these commands:

```sh
x64sc -ntsc -reu -reusize 16384 -cartcrt bin/c64/monster-ntsc.crt
x64sc -pal  -reu -reusize 16384 -cartcrt bin/c64/monster-pal.crt
```

Attach a work disk to drive 8 to load and save programs. On the VIC-20, flash the
matching image from `bin/vic20/` to your UltiMem, or run it in VICE:

```sh
xvic -ntsc -ultimem bin/vic20/monster-ntsc.bin
```

## BUILD INSTRUCTIONS

Install make, Python 3, and [cc65 at the revision used by CI](https://github.com/cc65/cc65/tree/84bcd53c4569e448a5600d0adb7b94f00ac1d408).
Run these commands from the repository root.
For a single C64 cartridge, select `NTSC` or `PAL`. The output is `src/monster.crt`.

```sh
make -C src TARGET=c64 REGION=NTSC cart
```

To build and package both C64 cartridges in `bin/c64/`, run:

```sh
./src/make-release.sh c64
```

To build a VIC-20 UltiMem cartridge, run:

```sh
make -C src TARGET=vic20 REGION=NTSC cart
```

---

### EXAMPLE PROGRAM
Here is a simple hello world program to demonstrate the basic syntax of the assembler:

```
.ORG $1400
START:
  JSR $E5B5
  LDX #$00
  LDA #' '
CLR:
  STA $1000,X
  STA $1100,X
  DEX
  BNE CLR
DISP:
  LDA MSG,X
  BEQ DONE
  JSR $FFD2
  INX
  BNE DISP
DONE:
  JMP DONE

MSG:
.DB "HELLO WORLD!",0
```

## AI DISCLOSURE

I have a complicated relationship with AI, especially as it pertains to this project.  I spent years toiling by
hand to implement the first iterations of Monster, but I've decided that ultimately my goal is to build
the best native 6502 IDE I can with whatever tools available.

The last commit made before implementing AI tools, which you'll find to be still fully recognizable compared to the current state, is
[`7cd02f1e3bc1e39403f4640c23d0b6b17a8277c3`](https://github.com/gummyworm/monster/commit/7cd02f1e3bc1e39403f4640c23d0b6b17a8277c3)
(July 5, 2026).
