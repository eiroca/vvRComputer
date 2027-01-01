# Tasks

## 1. Analysis implementation

- [x] 1.1 Add terminator detection to shared analysis for 8080/8085 and 6502/65C02 return/unconditional-jump mnemonics and for macros whose final body step is a terminator.
- [x] 1.2 Replace the linear final decode pass in `uDisasm.pas` with control-flow-aware worklist traversal: seed entry and referenced branch/call/jump targets, stop fallthrough after terminators, skip macro/string spans, avoid overlaps, and populate `InstList`/`MemMap` only for discovered code.
- [x] 1.3 Ensure unreferenced bytes after terminators are left non-code and rendered through existing `.byte`/`.ds` data handling, without spurious segment-start labels.

## 2. Tests and verification

- [x] 2.1 Add `TestDisasm` tests for data after `RET`, `RZ`, `RTS`, `RTI`, and `JMP`, macro ending in return, non-terminator fallthrough after `CALL`/conditional branch, referenced target after a terminator, `.byte` non-zero data, `.ds` zero runs, determinism, and RetroAssembler round-trip.
- [x] 2.2 Update `TestCPUdis` expectations and fixtures affected by post-terminator data classification (notably `helloworld.dai` padding after `DAI_Exit` as `.ds 7, $00`, no `L0412` NOP block) and add CLI coverage for referenced targets after terminators.
- [x] 2.3 Rebuild `CPUdis`, `vvComputer`, and `vvTests`, run the full test suite and smoke checks, and verify all existing 8080/DAI RetroAssembler round-trips remain byte-exact.

## 3. Documentation and validation

- [x] 3.1 Update `README.md` and `AGENTS.md` to document terminator-aware disassembly (data after returns/unconditional jumps unless referenced) and the updated test count.
- [x] 3.2 Run `openspec validate treat-data-after-return-jump --strict` and verify the change is valid.
