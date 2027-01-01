# Tasks

## 1. Analysis metadata and warning removal

- [x] 1.1 Remove the self-modifying-code `AddWarning` call from `AnalyzeDisassembly` in `uDisasm.pas` so the shared `warnings` collector (and CPUdis stderr) receives no SMC warning; preserve all other warnings and the gray-zone rerun.
- [x] 1.2 Store self-modifying write relationships (modifier address, target address; all overlapping writes, deduplicated/sorted) in `TDisasmAnalysis` from the SMC detection/traversal in `uDisasm.pas`, keeping only targets that overlap decoded instruction or macro spans.

## 2. Renderer comments

- [x] 2.1 Emit deterministic standalone `; WARNING: self-modifying code: writes ...` and `; WARNING: self-modifying code: modified by ...` comment lines immediately before modifying and modified instruction/macro lines in `RenderDisassemblyAnalysis`, after labels and without affecting byte output or non-SMC listings.

## 3. Tests and verification

- [x] 3.1 Add/update `TestDisasm` tests for comments before modifying and modified instructions, modifier-after-target ordering, multiple/`SHLD` writes deduplication, self-modification both sides, no comments for non-SMC, absence of SMC warnings in the collector, determinism, and RetroAssembler round-trip of annotated SMC source.
- [x] 3.2 Add/update `TestCPUdis` tests for SMC CLI listings (crafted SMC input and `miniGraph.dai`: comments before `$046B`/`$0473`, `$04D2`/`$047E`; no SMC warning on stderr; other stderr warnings still emitted; non-SMC no comment annotations).
- [x] 3.3 Rebuild `CPUdis`, `vvComputer`, and `vvTests`, run the full suite, smoke checks, and verify all RetroAssembler example round-trips remain byte-exact.

## 4. Documentation and validation

- [x] 4.1 Update `README.md` and `AGENTS.md` for SMC comment annotations and removal of the SMC stderr warning, preserving other warning/gray-zone docs and updating test count.
- [x] 4.2 Run `openspec validate annotate-smc-code-comments --strict` and verify the change is valid.
