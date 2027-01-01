# Proposal

## Why

The current disassembly analysis linearly decodes every loaded byte in the selected range. After a return instruction (`RET`, `RZ`, `RTS`, `RTI`, ...) or an unconditional jump (`JMP`, ...), execution does not fall through to the following bytes, so padding, strings, tables, or embedded data there are currently decoded as bogus instructions (for example zero padding after `DAI_Exit` appears as a run of `NOP`s instead of data).

## What Changes

- Make shared disassembly analysis control-flow aware instead of a pure linear sweep: do not fall through after return instructions or unconditional jumps.
- Treat bytes after those terminators as non-code data unless they are reached by another decoded instruction's branch/call/jump target; referenced targets are decoded as code even when they occur after a terminator.
- Preserve fallthrough after non-terminator instructions such as `CALL`, conditional branches, and ordinary instructions, while adding their in-range code targets as additional decoded code roots.
- Recognize macros whose final body instruction is a terminator (for example `DAI_Exit` ending in `ret`) as terminating code flow too.
- Render non-code post-terminator bytes through the existing data path (`.byte`, or `.ds <length>, $00` for zero runs), without bogus labels for unreferenced data starts.
- Keep the behavior shared by CPUdis and vvComputer through `uDisasm` and preserve byte-exact RetroAssembler round-trip.

## Capabilities

### New Capabilities
None.

### Modified Capabilities

- `disassembly-library`: distinguish terminators and code roots, stop fallthrough after returns/unconditional jumps, and decode referenced targets as code while leaving unaccessed following bytes as data.
- `cpudis-cli`: machine-code listings show data (`.byte`/`.ds`) after return/jump terminators unless another instruction references that address as code.

## Impact

- Shared analysis/decoding flow in `src/pascal/vvComputer/lib/uDisasm.pas` and terminator detection helpers (including macro bodies) in `uDisasm`/`uDisasmSpec`.
- Expected output changes for programs with padding or data after returns/jumps (notably DAI `helloworld`: zeros after `DAI_Exit` become `.ds 7, $00` instead of `NOP` instructions).
- Tests in `src/pascal/tests/lib/TestDisasm.pas` and `src/pascal/tests/lib/TestCPUdis.pas`.
- Round-trip verification with RetroAssembler and existing 8080/DAI fixtures, plus `README.md` / `AGENTS.md` notes.
