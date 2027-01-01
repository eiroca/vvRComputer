# Tasks

## 1. Shared disassembly core

- [x] 1.1 Add `src/pascal/vvComputer/lib/uDisasmSpec.pas` with the memory-agnostic symbol-table/macro parser and matcher generalized from `uCPUdisSpec.pas`, plus `src/pascal/vvComputer/lib/uDisasm.pas` with callback-based memory/readability abstractions; register the units in `vvTests.lpi` and verify the new units compile with `BUILD_PATH=/tmp/vvbuild-tests/ lazbuild src/pascal/tests/vvTests.lpi`.
- [x] 1.2 Fix `TCPU.Disassemble`/`TMemoryMap` bookkeeping in `src/pascal/vvComputer/lib/uCPU.pas` so code ranges and entry/code/data reference addresses use the decoded instruction start address; extend CPU tests and verify existing and new map/reference assertions pass.
- [x] 1.3 Implement shared analysis in `uDisasm.pas`: valid-range traversal, rule macro/string pre-scan, contiguous `TCPU.Disassemble` segments, reference labels, and warnings; add unit tests for loaded boundaries, skip regions, malformed rules, and identical analysis results; verify tests pass.
- [x] 1.4 Implement the RetroAssembler renderer core in `uDisasm.pas` (`.target`, `.format`, `.org`, labels, symbol/generated labels, external `.equ`, instruction syntax with comma-space operands, `; ADDR: BYTES` comments) and unit tests for 8080 and 6502 source shape; verify tests pass.

## 2. Rules, round-trip, CPUdis integration

- [x] 2.1 Implement rule rendering in the shared library: self-contained RetroAssembler `.macro` definitions for used macros, macro calls with all consumed bytes in comments, string `Text_MSG`/`Text_STR` macro blocks (with self-contained definitions) at original addresses with RetroAssembler-safe escapes, skipped decode regions, and out-of-range warnings; add tests using `spec/DAI` fixtures and verify they pass.
- [x] 2.2 Add round-trip verification tests that assemble rendered source with RetroAssembler when available (raw 8080/6502 and DAI `helloworld` payload) and compare bytes; run the DAI-software `helloworld` build in a temporary `BUILD_PATH` and verify the assembled disassembly matches the original payload.
- [x] 2.3 Refactor `uCPUdisEngine.pas`, `uCPUdisSpec.pas`, and `uCPUdisCLI.pas` to use the shared library/renderer, select `.format` from input type (`prg` for `.prg`, `sbin` for `.sbin`, `bin` otherwise), preserve help/options/loaders/DTcli/hybrid handling/errors, and update `CPUdis.lpi` and `TestCPUdis.pas` for RetroAssembler output; verify `TTestCPUdis` passes and smoke tests for `-h`, `examples/8080/helloworld.com`, `examples/DAI/prog/helloworld.dai`, `.wav`, and `--spec DAI` run successfully.

## 3. GUI integration and documentation

- [x] 3.1 Update `TfmDevice.btDisassembleClick` in `src/pascal/vvComputer/gui/FDevice.pas` to use the shared analysis/renderer with a side-effect-free CPU memory adapter, preserve the default `iAdrStart + 20` end address, remove the legacy reference/memory-map output, and assemble the output in `mTools`; verify `vvComputer.lpi` builds and add/extend tests comparing GUI/shared output with CPUdis for the same CPU/range.
- [x] 3.2 Update `README.md` and `AGENTS.md` for the shared library, RetroAssembler source format, labels/symbols/macros/string `Text_MSG`/`Text_STR` blocks, CPUdis/GUI integration, and round-trip verification commands; verify the documented build and test commands work.

## 4. Integration verification

- [x] 4.1 Build `CPUdis`, `vvComputer`, and `vvTests` with throwaway `BUILD_PATH` directories and run the full test suite; verify zero errors/failures and that CPUdis/shared disassembly tests are included.
- [x] 4.2 Run CPUdis smoke checks (`-h`, `examples/8080/helloworld.com`, `--spec DAI`, `examples/DAI/prog/helloworld.dai`, `examples/DAI/prog/helloworld.wav`) and verify RetroAssembler-compatible output and `wav`/`dai` output equivalence.
- [x] 4.3 Re-run the DAI-software `helloworld` round-trip using CPUdis and RetroAssembler and verify byte-exact reassembly plus symbol/macro/string source fidelity.
- [x] 4.4 Run `openspec validate add-shared-disassembly-library --strict` and verify the change is valid before review/archive.

## Workflow follow-up

- Archive the change after review and verification are complete.
