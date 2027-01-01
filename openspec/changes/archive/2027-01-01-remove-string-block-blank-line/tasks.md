# Tasks

## 1. Renderer change

- [x] 1.1 Remove the blank line before string macro blocks in `EmitStringBlock` in `src/pascal/vvComputer/lib/uDisasm.pas` without changing the block label, `Text_MSG`/`Text_STR` selection, comments, escaping, definitions, or decode skipping.

## 2. Tests and verification

- [x] 2.1 Update/add tests in `src/pascal/tests/lib/TestDisasm.pas` and `src/pascal/tests/lib/TestCPUdis.pas` asserting no blank line precedes a string block (including `.ds` followed directly by `L0419 Text_MSG(...)` in `helloworld`) while unaffected blank lines remain.
- [x] 2.2 Rebuild `CPUdis`, `vvComputer`, and `vvTests`, run the full test suite and smoke checks, and verify RetroAssembler example round-trips remain byte-exact.

## 3. Documentation and validation

- [x] 3.1 Update `README.md`/`AGENTS.md` if string-block formatting is documented, noting there is no blank separator line.
- [x] 3.2 Run `openspec validate remove-string-block-blank-line --strict` and verify the change is valid.
