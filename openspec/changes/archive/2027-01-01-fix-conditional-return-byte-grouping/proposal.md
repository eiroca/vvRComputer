# Proposal

## Why

Conditional returns (`RZ`, `RC`, `RNZ`, `RNC`, `RP`, `RM`, `RPE`, `RPO`) may continue execution at the next instruction, but the current terminator logic stops disassembly after them and treats following valid code as data. Also, long sequences of non-code data bytes are emitted as one `.byte` line per byte, producing unnecessarily long listings instead of compact grouped directives.

## What Changes

- Stop treating conditional return instructions (and macros whose final step is a conditional return) as terminators. Only unconditional returns (`RET`, `RTS`, `RTI`) and unconditional jumps (`JMP`, `PCHL`) stop linear fallthrough.
- Keep conditional returns as regular fallthrough instructions: decoding continues at the next address (and referenced targets remain decode roots).
- When the fallback data renderer would emit more than 4 consecutive `.byte` bytes, group them into `.byte` directives with up to 8 comma-separated byte values per line, each with a combined `; ADDR: BYTES` comment, while preserving byte order and round-trip output.
- Keep runs of 4 or fewer data bytes as single-byte `.byte` lines and keep `.ds <length>, $00` for zero runs of 2 or more.

## Capabilities

### New Capabilities
None.

### Modified Capabilities

- `disassembly-library`: restrict terminators to unconditional returns/jumps and add grouped `.byte` data rendering for runs longer than 4 bytes.
- `cpudis-cli`: update post-terminator listing requirements for conditional-return fallthrough and grouped `.byte` lines.

## Impact

- Terminator detection in `src/pascal/vvComputer/lib/uDisasm.pas` (instruction mnemonic and macro final step).
- Fallback data rendering in `uDisasm.pas` for consecutive `.byte` runs.
- Tests in `src/pascal/tests/lib/TestDisasm.pas` and `src/pascal/tests/lib/TestCPUdis.pas`, including round-trip verification.
- `README.md`/`AGENTS.md` notes for conditional returns and grouped `.byte` output.
