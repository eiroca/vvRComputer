# Tasks

## 1. Renderer implementation

- [x] 1.1 Update the non-code fallback traversal in `src/pascal/vvComputer/lib/uDisasm.pas` to detect maximal runs of at least two consecutive `$00` bytes that are loaded, inside the requested range, not code-marked, and not covered by instructions, macro calls, or string blocks; emit `\t.ds\t<length>, $00\t; ADDR: BYTES` for the run and advance the cursor.
- [x] 1.2 Keep isolated zero bytes and nonzero gap bytes as `.byte`, and leave code-marked zero opcodes, string blocks, and macro spans unchanged.

## 2. Tests and round-trip verification

- [x] 2.1 Add shared renderer tests in `src/pascal/tests/lib/TestDisasm.pas` for two-or-more zero runs, isolated zeros, nonzero boundaries, code-marked `$00` instructions, trace comments, and deterministic output.
- [x] 2.2 Update/extend `src/pascal/tests/lib/TestCPUdis.pas` CLI expectations and regenerated fixtures where non-code zero runs now render as `.ds <length>, $00`.
- [x] 2.3 Add or extend RetroAssembler round-trip tests to include `.ds` output and verify existing 8080/DAI fixtures still reassemble byte-exact.

## 3. Documentation and validation

- [x] 3.1 Update `README.md` and `AGENTS.md` to document `.ds <length>, $00` zero-run rendering and the updated test count.
- [x] 3.2 Build `CPUdis`, `vvComputer`, and `vvTests`; run the full test suite, smoke checks, and `openspec validate emit-ds-for-zero-runs --strict`.
