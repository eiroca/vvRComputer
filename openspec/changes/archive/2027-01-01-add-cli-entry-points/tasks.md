# Tasks

## 1. CLI option and validation

- [x] 1.1 Add `--entry <addr[,addr...]>` to `TCPUdisOptions`/`ParseCommandLine` in `uCPUdisCLI.pas`: accept comma-separated and repeated values using the existing address parser, deduplicate addresses, reject malformed/empty entries, and document the option in `BuildHelpText`.
- [x] 1.2 Validate extra entries after effective start/end resolution (range and loaded memory) with stderr diagnostic and non-zero exit before output; pass entries to normal and hybrid DAI section disassembly.

## 2. Shared analysis support

- [x] 2.1 Extend `AnalyzeDisassembly`/`RenderDisassembly` in `uDisasm.pas` (and `uCPUdisEngine.pas` adapter) with optional extra code roots seeded alongside the start address, producing labels/reference metadata for roots and keeping uncovered bytes as data without changing output when no roots are supplied.
- [x] 2.2 Integrate extra roots with the terminator-aware code-root worklist from `treat-data-after-return-jump` (or equivalent traversal), handling overlaps/protected spans and hybrid section subsets deterministically.

## 3. Tests and verification

- [x] 3.1 Add `TestDisasm` tests for single/multiple extra roots, labels, intervening data (`.ds`/`.byte`), deterministic ordering, no-roots unchanged behavior, and round-trip byte-exact output with extra roots.
- [x] 3.2 Add/update `TestCPUdis` tests for `--entry` parsing (comma/repeated/dedup), invalid/out-of-range/unloaded errors, help text, normal and hybrid DAI listing behavior, and unchanged output without `--entry`.
- [x] 3.3 Rebuild `CPUdis`, `vvComputer`, and `vvTests`, run full tests, smoke checks, and all existing RetroAssembler example round-trips.

## 4. Documentation and validation

- [x] 4.1 Update `README.md` and `AGENTS.md` for `--entry` usage, validation, and extra code roots.
- [x] 4.2 Run `openspec validate add-cli-entry-points --strict` and verify the change is valid.
