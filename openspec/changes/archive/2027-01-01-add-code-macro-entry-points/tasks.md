# Tasks

## 1. Code macro parameter support

- [x] 1.1 Add `mptCode` to `TDisasmMacroParamType`; accept `code` in `AddParam`; match `code` parameters as 16-bit operands in `MatchOperandToken`; reject `code` in `.byte` steps/validation with a macro error.
- [x] 1.2 Format `code` macro arguments with the target label (symbol or generated `Lxxxx`) when in-range/labeled, otherwise `$XXXX`; update renderer/spec formatting plumbing deterministically.
- [x] 1.3 Verify the `spec/DAI/Macros` `DAI_SetVSyncInt(addr: code)` fixture loads and matches with `lxi H, addr` + `shld $0070`.

## 2. Code root seeding

- [x] 2.1 When a reached macro match has `code` parameters, add each in-range and valid loaded target to `Result.ExtraRoots` and the traversal root worklist, ignoring out-of-range/unloaded targets without warning; ensure labels, Reference metadata, terminator/SMC/hybrid traversal, and deduplication work.

## 3. Tests and verification

- [x] 3.1 Add `TestDisasm` tests for code type parsing/matching, `.byte` rejection, in-range root decoding/labels after terminator/data, out-of-range numeric/ignored with no warning, multiple code params, label-based macro call formatting, determinism, and RetroAssembler round-trip.
- [x] 3.2 Add/update `TestCPUdis` tests for CLI listing/error behavior with a `code` macro (in-range target decoded/labeled, out-of-range target numeric no warning), including loading the `spec/DAI` `DAI_SetVSyncInt` fixture.
- [x] 3.3 Rebuild `CPUdis`, `vvComputer`, and `vvTests`, run the full suite, smoke checks, and verify all RetroAssembler example round-trips remain byte-exact.

## 4. Documentation and validation

- [x] 4.1 Update `README.md` and `AGENTS.md` for the `code` macro parameter type/entry roots and updated test count.
- [x] 4.2 Run `openspec validate add-code-macro-entry-points --strict` and verify the change is valid.
