# Proposal

## Why

The repository already contains CPU implementations and a metadata-driven disassembler, but disassembly is only reachable from the GUI or during execution tracing. There is no way to statically disassemble a program file from the command line, and DAI cassette/audio/BASIC files wrap machine code in formats that require dedicated decoding and hybrid CALLM handling.

## What Changes

- Add a new standalone console subproject `CPUdis` under `src/pascal/CPUdis/` (`.lpr` + `.lpi`), built with `lazbuild` like `cpmemu` and free of LCL/GUI dependencies.
- CLI accepts a positional input file and options:
  - `-c <cpu>` (required) selects the CPU model (same names/aliases as the emulator, e.g. `8080`, `8085`, `6502`, `W65C02`).
  - `-a <addr>` optional start address (required for `.bin`, overrides any embedded start otherwise).
  - `-e <addr>` optional end address (defaults to the end of the loaded data).
  - `-o <file>` optional output file (defaults to stdout).
- Input formats:
  - `.bin`: raw binary loaded at `-a`.
  - `.sbin`: 2-byte little-endian start address header followed by data.
  - `.prg`: 2-byte little-endian start address header followed by data (repository convention).
  - `.com`: CP/M program loaded at `$0100`.
  - `.wav`: converted to `.dai` by invoking the external `DTcli` converter, then processed as `.dai`.
  - `.dai`: parsed as a DAI cassette file; binary files use their embedded start/end addresses, BASIC files are decoded to BASIC source instead of assembly, and hybrid BASIC files with `CALLM` emit the BASIC listing followed by a disassembly starting at the `CALLM` target address.
- Add tests covering CLI option handling, each input format, DAI detection (binary vs pure BASIC vs hybrid `CALLM`), WAV conversion integration (mocked/optional), and error cases.

## Capabilities

### New Capabilities

- `cpudis-cli`: Command-line CPU disassembler behavior: option parsing, input format detection/loading, address selection, DAI BASIC/hybrid handling, WAV conversion via external converter, and text listing output.

### Modified Capabilities

- None.

## Impact

- New files: `src/pascal/CPUdis/CPUdis.lpr`, `src/pascal/CPUdis/CPUdis.lpi` (and supporting units as needed).
- Reuses existing CPU/disassembler units (`uCPU`, `uCPU_8080`/`8085`/`6502`, etc.) and disassembly instruction metadata.
- External runtime dependency on `DTcli` (from DAI-Tools) for `.wav` → `.dai` conversion; clear error when unavailable.
- Does not modify existing GUI, `cpmemu`, or CPU emulation behavior.
- Build outputs follow the existing `BUILD_PATH`/`Default/` convention; document build/usage in README/AGENTS as part of implementation.
