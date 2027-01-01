# Proposal

## Why

Non-code data areas in disassembly output are currently rendered as one `.byte $00` line per zero byte, producing noisy listings for zero-filled memory. RetroAssembler provides the `.ds <length>` directive to represent a zero-filled block compactly while preserving the original byte sequence during reassembly.

## What Changes

- In the shared disassembly renderer, collapse runs of two or more consecutive `$00` bytes in memory areas not marked as code into a single RetroAssembler `.ds <length>, $00` line.
- Keep code-marked bytes unchanged, including valid instructions whose opcode is `$00`; also preserve string blocks and macro spans.
- Emit isolated non-code zero bytes (`length` 1) and non-zero data bytes as `.byte` lines as before.
- Include the standard `; ADDR: BYTES` trace comment on emitted `.ds` lines and ensure the rendered output still reassembles byte-for-byte with RetroAssembler.
- Apply the behavior uniformly to CPUdis and vvComputer through the shared renderer.

## Capabilities

### New Capabilities
None.

### Modified Capabilities

- `disassembly-library`: add zero-run collapsing to `.ds <length>, $00` for non-code data regions.
- `cpudis-cli`: machine-code listings emit `.ds <length>, $00` for runs of two or more non-code zero bytes.

## Impact

- Shared renderer in `src/pascal/vvComputer/lib/uDisasm.pas` and its analysis/memory-map checks.
- Unit tests in `src/pascal/tests/lib/TestDisasm.pas` and `src/pascal/tests/lib/TestCPUdis.pas`.
- Round-trip verification with RetroAssembler and DAI/8080 example fixtures.
- Documentation updates in `README.md` and `AGENTS.md`.
