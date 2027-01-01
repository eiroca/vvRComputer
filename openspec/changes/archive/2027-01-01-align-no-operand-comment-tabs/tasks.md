# Tasks

## 1. Renderer change

- [x] 1.1 Update `FormatInstructionText` in `src/pascal/vvComputer/lib/uDisasm.pas` so no-operand instructions emit two tabs between mnemonic and trailing `; ADDR: BYTES` comment (`\tRAL\t\t; 052F: 17`), leaving with-operand/macro/data formatting unchanged.

## 2. Tests and verification

- [x] 2.1 Update/add `TestDisasm` and `TestCPUdis` assertions for no-operand instruction lines (`HLT`, `RET`, `RZ`, `RNC`, `RTS`, `RTI`, `NOP`, `RAL`) to expect two tabs, and add a direct `RAL` at `$052F` check.
- [x] 2.2 Rebuild `CPUdis`, `vvComputer`, and `vvTests`, run the full test suite and smoke checks, and verify all RetroAssembler example round-trips remain byte-exact.

## 3. Documentation and validation

- [x] 3.1 Update `README.md`/`AGENTS.md` if no-operand spacing is documented, and test count.
- [x] 3.2 Run `openspec validate align-no-operand-comment-tabs --strict` and verify the change is valid.
