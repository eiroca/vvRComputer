# Proposal

## Why

Macros can reference code addresses that are not called directly by the instruction stream (for example a DAI VSync interrupt handler installed with `DAI_SetVSyncInt(addr: code)` via `lxi H, addr; shld $0070`). The current macro parser rejects the `code` parameter type, and even after accepting it the target handler would remain non-code data unless it is explicitly disassembled as a code entry point.

## What Changes

- Add a `code` macro parameter type: accepted by the `Macros` parser, matched as a 16-bit address operand (three-byte instructions), rejected in `.byte` steps, and formatted in macro calls as the target label when in-range (symbol name or generated `Lxxxx`) or `$XXXX` when out-of-range.
- When a reached macro match has one or more `code` parameters, add each matched target address to the analysis code roots if it lies within the requested disassembly range and loaded/valid memory; otherwise ignore it silently without warning.
- Ensure those code roots are traversed like extra entry points (including after terminators, in SMC gray zones, and in hybrid DAI sections), receive labels/reference metadata, and preserve byte-exact RetroAssembler round-trip.
- Preserve all existing byte/character/word/string macro behavior and non-macro listings.

## Capabilities

### New Capabilities
None.

### Modified Capabilities

- `disassembly-library`: add code macro parameter parsing/matching/formatting and code-root seeding from matched macro parameter values.
- `cpudis-cli`: expose code macro entry-point handling in CLI listings and errors for invalid `.byte` code parameters.

## Impact

- Shared rule/macro parser and matcher in `src/pascal/vvComputer/lib/uDisasmSpec.pas`.
- Shared analysis/renderer in `src/pascal/vvComputer/lib/uDisasm.pas` (code-root addition and macro argument label resolution).
- Tests in `src/pascal/tests/lib/TestDisasm.pas` and `TestCPUdis.pas`; `spec/DAI/Macros` already contains a `code` parameter macro fixture.
- Documentation in `README.md` / `AGENTS.md`; no GUI/API breaking changes.

## Fixture

`spec/DAI/Macros` declares `.macro DAI_SetVSyncInt(addr: code)` with body `lxi H, addr` / `shld $0070` and is ready to use as the reference fixture for tests.
