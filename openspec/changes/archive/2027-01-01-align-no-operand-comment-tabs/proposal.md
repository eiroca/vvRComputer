# Proposal

## Why

Instruction lines without operands currently render with a single tab between the mnemonic and the trailing byte comment, for example `\tRAL\t; 052F: 17`. To keep the comment column visually aligned with instruction lines that have operands (mnemonic, tab, operand, tab, comment), no-operand instructions should use two tab characters before the comment: `\tRAL\t\t; 052F: 17`.

## What Changes

- When an instruction has no operands, emit two tab characters between the mnemonic and the `; ADDR: BYTES` comment instead of one.
- Keep instruction lines with operands (`\tMNEMONIC\tOPERANDS\t; comment`), macro calls, string blocks, labels, data lines, and all other formatting unchanged.

## Capabilities

### New Capabilities
None.

### Modified Capabilities

- `disassembly-library`: update RetroAssembler source output formatting for no-operand instructions.
- `cpudis-cli`: update disassembly listing format for no-operand instructions.

## Impact

- `FormatInstructionText` in `src/pascal/vvComputer/lib/uDisasm.pas`.
- Tests in `src/pascal/tests/lib/TestDisasm.pas` and `src/pascal/tests/lib/TestCPUdis.pas` that assert no-operand instruction lines (`HLT`, `RET`, `RZ`, `RNC`, `RTS`, `RTI`, `NOP`, etc.).
- Documentation in `README.md` / `AGENTS.md` if needed; RetroAssembler round-trip unaffected (whitespace only).
