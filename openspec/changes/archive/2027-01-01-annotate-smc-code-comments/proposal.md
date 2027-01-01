# Proposal

## Why

Self-modifying code is currently reported with a global warning on stderr and handled by gray-zone traversal, but the generated listing does not identify which instruction patches code or which instruction is patched. Readers (and source-fidelity output) need the warning attached directly to both the modifying instruction and the modified instruction as assembler comments, and the SMC warning should no longer pollute stderr.

## What Changes

- Stop emitting the self-modifying-code warning into the shared `warnings` collector; CPUdis SHALL NOT write an SMC warning to stderr. Other warnings (for example out-of-range string data and symbol width warnings) remain unchanged.
- Record the self-modifying write relationships (modifier instruction address and modified target address/instruction) discovered during self-modifying-code analysis.
- In the shared renderer, emit a standalone assembler comment line (`; ... self-modifying code ...`) immediately before:
  - the instruction that modifies code, naming the target address(es) it writes; and
  - the rendered instruction (or macro item) whose bytes are modified, naming the modifying instruction address(es).
- Keep comments deterministic with sorted/deduplicated addresses and handle modifiers that appear after their targets in address order as well as multiple writes/self-writes.
- Keep gray-zone behavior and rounding unchanged; comments are ignored by RetroAssembler, so round-trip output remains byte-exact.
- Leave output unchanged for non-self-modifying programs.

## Capabilities

### New Capabilities
None.

### Modified Capabilities

- `disassembly-library`: detect self-modifying code without emitting a warnings-collector warning; expose/record write relationships and render warning comments before modifying and modified instructions.
- `cpudis-cli`: remove the SMC stderr warning while keeping other stderr warnings, and include the comment annotations in listings with existing gray-zone listing behavior.

## Impact

- Shared analysis/renderer in `src/pascal/vvComputer/lib/uDisasm.pas`: remove the SMC `AddWarning` call, retain/record write relationships, and emit listing comments around instruction/macro lines.
- Tests in `src/pascal/tests/lib/TestDisasm.pas` and `src/pascal/tests/lib/TestCPUdis.pas` (update existing SMC tests that expect a stderr warning, add comment assertions); documentation in `README.md` / `AGENTS.md`.
- GUI listings using the shared renderer receive the comments automatically; no API breakage.
