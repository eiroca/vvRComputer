# Proposal

## Why

CPUdis and vvComputer currently carry separate disassembly and formatting pipelines: the CLI builds custom textual listings in `uCPUdisEngine.pas`/`uCPUdisSpec.pas`, while the GUI `TfmDevice.btDisassembleClick` formats instructions, reference labels, and a memory map directly in `FDevice.pas`. The underlying `TCPU.Disassemble` memory analysis is also not shared cleanly with the CLI loop, and the current output is not valid source for the RetroAssembler toolchain used by the DAI projects.

A single LCL-free disassembly library should provide one decode/reference analysis engine and one RetroAssembler-syntax renderer for both CPUdis and vvComputer. The generated source must reassemble with RetroAssembler to the original byte sequence and use symbols, labels, macros, and data directives to stay as close as possible to the original source.

## What Changes

- Add a reusable, LCL-free disassembly library with a memory abstraction usable with both `TCPUdisImage` (loaded/valid ranges) and vvComputer CPU/MMU memory, plus a shared CPU/decoder integration.
- Unify the memory-analysis engine around `TCPU.Disassemble`: fix instruction/reference address bookkeeping, distinguish code/data/entry references consistently, and use the same analysis result for CLI and GUI disassembly.
- Replace the ad-hoc instruction formatter and `FDevice.btDisassembleClick` formatting with one RetroAssembler-compatible renderer producing `.target`, configurable `.format`, `.org`, labels, `.equ` symbols, instructions, `;` comments, self-contained definitions for spec macros used in the output, and `Text_MSG`/`Text_STR` macro calls (with their definitions) for string data.
- Preserve decode rules (`SymbolTable` and `Macros` from `--spec`) in the shared library: symbols and generated labels for code/data references, macro calls, string data blocks emitted via `Text_MSG`/`Text_STR` at their original addresses, and RetroAssembler-compatible output that reassembles to the original bytes.
- Make CPUdis emit the shared RetroAssembler-syntax output for normal and hybrid DAI machine-code sections while keeping its existing CLI options, input loaders, help, and error behavior.
- Make vvComputer's Disassemble action produce the same shared RetroAssembler-syntax output for the selected address range instead of the previous ad-hoc disassembly/reference/memory-map dump.
- Validate round-trip behavior by assembling generated output with RetroAssembler and comparing it byte-for-byte with the original disassembled bytes, including DAI `helloworld` fixtures from `/home/enrico/develop/other/DAI-software/`.

## Capabilities

### New Capabilities

- `disassembly-library`: Shared disassembly analysis, RetroAssembler source rendering, symbol/macro/string rules, and round-trip behavior used by both CPUdis and vvComputer.

### Modified Capabilities

- `cpudis-cli`: Machine-code output switches to the shared RetroAssembler syntax and rule expansion; existing CLI options, loaders, help, and error behavior remain.
- `device-commands-ui`: The Disassemble action uses the shared library and displays the unified RetroAssembler-formatted output for the requested address range.

## Impact

- New shared library units under `src/pascal/vvComputer/lib/` (LCL-free, usable from standalone CPUdis and the GUI).
- Changes to `uCPU.pas` (`TCPU.Disassemble`/`TMemoryMap` analysis), `src/pascal/CPUdis/lib/` (`uCPUdisEngine.pas`, `uCPUdisSpec.pas`, `uCPUdisCLI.pas`), and `src/pascal/vvComputer/gui/FDevice.pas` (`btDisassembleClick`).
- Project/search-path updates for `CPUdis.lpi`, `vvComputer.lpi`, and `vvTests.lpi`; updates to `TestCPUdis.pas` and new unit/integration tests for shared output and round-trip.
- External verification uses the existing DAI-software repository and RetroAssembler (`RETROASSEMBLER`/`~/tools/retroassembler/retroassembler.dll`); no DAI-software code is added as a project dependency.
- `README.md` and `AGENTS.md` updates for the shared library, RetroAssembler output format, and round-trip workflow.
