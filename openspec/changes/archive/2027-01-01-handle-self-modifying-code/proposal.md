# Proposal

## Why

Terminator-aware disassembly stops linear fallthrough after unconditional returns and jumps, treating following bytes as data unless referenced. Programs containing self-modifying code (for example DAI-software `miniGraph.dai`, which patches a `CALL` target and `MVI` immediates) can place executable handlers directly after a `RET`; those handlers then appear as `.byte` data and dynamic targets such as `CALL $0000` are not followed. In this situation the analysis should warn that the code is self-modifying and switch to a conservative disassembly mode that continues past terminators while still compacting zero runs in the uncertain “gray” zones.

## What Changes

- Detect self-modifying code when a decoded direct memory-store instruction writes into bytes covered by decoded code (instructions or matched macro spans).
- Emit a warning through the shared analysis warnings channel (CPUdis writes it to stderr) when self-modifying code is detected.
- When self-modifying code is detected, rerun/succeed with a gray-zone-aware traversal that:
  - does not stop linear disassembly after unconditional returns or jumps (`RET`, `RTS`, `RTI`, `JMP`, `PCHL`, and macros ending with them);
  - marks the post-terminator encountered regions as gray zones;
  - applies zero-run compaction in those gray zones: runs of two or more zero bytes at an instruction boundary are emitted as `.ds <length>, $00` instead of `NOP` instructions, while other bytes decode as instructions.
- Keep non-self-modifying programs unchanged (terminators still stop fallthrough, no warning) and preserve macro/string protection, valid-memory boundaries, extra entry roots, labels/externals, and byte-exact RetroAssembler round-trip.

## Capabilities

### New Capabilities
None.

### Modified Capabilities

- `disassembly-library`: add self-modifying-code detection, warning reporting, and gray-zone traversal/zero compaction.
- `cpudis-cli`: report the self-modifying-code warning on stderr and emit continued gray-zone listings for SMC inputs such as `miniGraph.dai`.

## Impact

- Shared analysis/renderer changes in `src/pascal/vvComputer/lib/uDisasm.pas` (store detection, two-phase traversal, gray spans/zero-run skipping, warning text).
- CPUdis warning propagation already flows through `warnings` to stderr; update tests/smoke checks for `miniGraph.dai` and crafted SMC inputs.
- Tests in `src/pascal/tests/lib/TestDisasm.pas`, `src/pascal/tests/lib/TestCPUdis.pas`; documentation in `README.md` / `AGENTS.md`.
- No GUI/API breaking changes: existing `AnalyzeDisassembly`/`RenderDisassembly` signatures remain compatible; GUI uses the shared path.
