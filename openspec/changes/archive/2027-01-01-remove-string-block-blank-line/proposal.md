# Proposal

## Why

String macro blocks are currently emitted with an unconditional blank line before them (`EmitStringBlock` in `uDisasm.pas` adds an empty line). This creates an unwanted empty line between unrelated data/instructions and a string block, for example between `.ds 7, $00` and `L0419 Text_MSG("Hello world!")` in the DAI `helloworld` disassembly.

## What Changes

- Remove the blank line emitted before string macro data blocks in the shared renderer.
- Emit each string block directly at its original address, adjacent to the preceding output line, while keeping its label, `Text_MSG`/`Text_STR` call, trailing byte comment, macro definitions, and decode skipping unchanged.
- Leave all other blank lines (directives/prologue separators, macro definition spacing, etc.) unchanged.

## Capabilities

### New Capabilities
None.

### Modified Capabilities

- `cpudis-cli`: the string macro data emission requirement no longer includes a blank line before the string block; blocks appear immediately after the preceding listing line.

## Impact

- Renderer change in `src/pascal/vvComputer/lib/uDisasm.pas` (`EmitStringBlock`).
- Test expectation updates in `src/pascal/tests/lib/TestDisasm.pas` and `src/pascal/tests/lib/TestCPUdis.pas` for absence of the blank line and adjacency to preceding `.ds`/instruction output.
- Minor documentation note in `README.md` if blank-line formatting is described.
