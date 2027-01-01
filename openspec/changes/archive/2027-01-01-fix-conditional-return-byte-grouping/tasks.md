# Tasks

## 1. Implementation

- [x] 1.1 Update `IsTerminatorMnemonic` in `src/pascal/vvComputer/lib/uDisasm.pas` to exclude conditional returns (`RZ`, `RNZ`, `RC`, `RNC`, `RP`, `RM`, `RPE`, `RPO`), keeping only unconditional returns (`RET`, `RTS`, `RTI`) and unconditional jumps (`JMP`, `PCHL`); ensure macro final-step termination uses the same behavior.
- [x] 1.2 Update fallback `.byte` data rendering in `uDisasm.pas` to group consecutive non-code data runs longer than 4 bytes into `.byte` lines of up to 8 comma-separated values with combined `; ADDR: BYTES` comments, preserving `.ds` handling and single-byte output for runs <=4.

## 2. Tests and verification

- [x] 2.1 Update/add `TestDisasm` tests: conditional returns (`RZ`, `RC`, etc.) fall through to following instructions; unconditional `RET`/`RTS`/`RTI`/`JMP`/`PCHL` still terminate; macro ending in conditional return falls through while macro ending in unconditional return terminates; grouped `.byte` runs at boundaries 4, 5, 8, 9+ with comments and determinism; RetroAssembler round-trip for grouped bytes.
- [x] 2.2 Update/add `TestCPUdis` tests for conditional-return CLI listing and grouped `.byte` output; update affected assertions (including tests expecting single-byte lines for long runs).
- [x] 2.3 Rebuild `CPUdis`, `vvComputer`, and `vvTests`, run full tests, smoke checks, and verify all existing RetroAssembler example round-trips remain byte-exact.

## 3. Documentation and validation

- [x] 3.1 Update `README.md` and `AGENTS.md` for unconditional-only terminators and grouped `.byte` output.
- [x] 3.2 Run `openspec validate fix-conditional-return-byte-grouping --strict` and verify the change is valid.
