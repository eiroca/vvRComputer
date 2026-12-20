# AGENTS.md

## Build and verify
- Build the Lazarus/FPC project with `lazbuild src/pascal/main/vvComputer.lpi` (requires Lazarus LCL/GTK2). There is no test suite or CI.
- `vvComputer.lpi` honors the `BUILD_PATH` env var. When unset, binary and units are written to `src/pascal/main/vvComputer/Default/`; that directory is gitignored, so don't commit it.
- Keep unit filenames exactly as referenced (`uCPU.pas`, `uCPU_6502.pas`, capitalized `CPU`). Linux FPC is case-sensitive.

## Layout
- `src/pascal/main/vvComputer.lpr`, `gui/FMain.pas`: LCL GUI entrypoint and emulator orchestration. `FMain` currently instantiates `T8080ProcessorUnit` (not 8085/6502) and `FStringTerminal`.
- `src/pascal/main/lib/uCPU.pas`: generic `TCPU<RegType, AddrType>`, `TCPU_ClassA`, opcode/instruction types, tracing, disassembly, memory map.
- `src/pascal/main/lib/uCPU_808x.pas`: `TCPU_8080`/`TCPU_8085`. `lib/uCPU_6502.pas`: `TCPU_6502` variants (`B6502`, `U6502`, `W65C02`, `R65C02`). Opcode tables are `CPUTable_*.inc`, included directly inside the `Init*` methods; `uCPU_6502` is not yet wired into the GUI/device layer.
- `src/pascal/main/lib/uDevice.pas`: device-bus model (`TDeviceUnit`, `TDevice` threads, `TVideoUnit`/`TSoundUnit` stubs). Memory is 4 KB blocks; a CPU maps 64 KB as 16 four-KB banks selected via processor registers. `LoadPRG` reads a 2-byte little-endian start address; `LoadBIN` writes at a fixed address; `LoadBanks` loads 4 KB-aligned files sequentially from a starting bank.
- `src/pascal/main/toolkit/`: CP/M BDOS emulation (`uEmuCPM.pas`, intercepts the opcode at `BDOS_ADDR = $0005` for console calls) and terminal forms/implementations (`uStringTerminal`, `uScreenTerminal`).

## Runtime quirks
- Startup loads ROMs from hardcoded relative path `ROM\` (Windows-style separator in current code) as `bank_XXXX.bin`, 4 KB per bank; missing ROMs just log `ROMs MISSING!`. Run from the directory containing the `ROM` data.
- GUI Run accepts `.PRG` (embedded load address) or `.COM` (loaded at `$0100`).
- `fonts/` holds fonts required by some video drivers; licenses are per `fonts/README.md`.

## Assembler sources
- `src/assembler/808x/*.8080.asm` are RetroAssembler sources (not FPC); `test_FFFF.8080.asm` is the bank `$FFFF` firmware/boot loader. `mcpm_FFFF.8080.asm` produces a 4 KB bank filled with `HLT`. RetroAssembler itself is not included.

## Conventions
- All sources use the AGPL-3.0 header (Enrico Croce, 2020-2026). Keep it on new/edited files.
- `.gitignore` ignores `backup/` directories, `*.bak`, `*.lps`, `*.prg`, and `**/compile.bat`.
