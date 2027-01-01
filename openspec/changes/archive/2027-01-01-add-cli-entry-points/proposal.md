# Proposal

## Why

CPUdis currently accepts only one start address (`-a` or the input format's embedded start), so additional code entry points inside the same memory range cannot be marked as code roots. With terminator-aware disassembly, bytes after returns/jumps are treated as data unless another instruction references them; declaring additional entry points lets users tell the analyzer where independent code starts.

## What Changes

- Add an optional repeatable `--entry <addr[,addr...]>` CLI option accepting one or more 16-bit entry addresses in addition to the effective start address.
- Pass the extra entry points to shared disassembly analysis as additional code roots, independent of branch/call references, so code at those addresses is decoded even after a terminator or inside otherwise non-code bytes.
- Keep the effective start address as the primary `Main:` entry and existing range/start/end behavior unchanged when `--entry` is omitted or as before otherwise.
- Validate entry addresses (syntax, effective range, loaded memory) and report errors on stderr with non-zero exit before emitting partial output; document the option in `--help`.
- Apply the additional roots to normal machine-code listings and hybrid DAI machine-code sections.

## Capabilities

### New Capabilities
None.

### Modified Capabilities

- `disassembly-library`: accept optional additional code entry roots in the shared analysis and decode from them while leaving uncovered addresses as data.
- `cpudis-cli`: add the optional `--entry` option with list parsing, validation, help documentation, and listing behavior for extra entry points.

## Impact

- CLI option parsing/help and range validation in `src/pascal/CPUdis/lib/uCPUdisCLI.pas`.
- Shared analysis API/traversal in `src/pascal/vvComputer/lib/uDisasm.pas` (coordinated with the active `treat-data-after-return-jump` worklist design).
- Tests in `src/pascal/tests/lib/TestDisasm.pas` and `src/pascal/tests/lib/TestCPUdis.pas`.
- `README.md` and `AGENTS.md` option/renderer documentation; GUI unaffected.
