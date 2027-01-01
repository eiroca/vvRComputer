# Tasks

## 1. Detection and warning

- [x] 1.1 Add direct-store target collection and code-span overlap detection in `uDisasm.pas`, identifying 8080/8085 and 6502/65C02 direct stores into decoded instruction or macro bytes and ignoring ordinary data variables.
- [x] 1.2 On detection, emit a single warning through the `warnings` collector containing `self-modifying code`, offending write instruction address, and target address; keep non-SMC runs warning-free.

## 2. Gray-zone traversal and rendering

- [x] 2.1 Implement the two-phase analysis: run normal traversal first, and when self-modifying code is detected rerun traversal in SMC/gray mode without stopping fallthrough on unconditional terminators (including macros ending in terminators).
- [x] 2.2 Track gray zones (post-terminator regions) in SMC mode and, at gray instruction boundaries, skip runs of >=2 zero bytes so existing renderer fallback emits `.ds <length>, $00` instead of decoding NOPs; keep non-zero gray-zone instructions decoded and protected macro/string handling intact.
- [x] 2.3 Verify `--entry`, labels/externals, byte comments, `.byte` grouping, `.ds` compaction, and non-SMC output remain unchanged.

## 3. Tests and examples

- [x] 3.1 Add `TestDisasm` tests for direct store into decoded code triggering warning and gray-mode continuation after `RET`/`JMP`, data-variable store not triggering, gray-zone zero run rendered `.ds` while code decodes, non-SMC behavior unchanged, and RetroAssembler round-trip of the SMC listing.
- [x] 3.2 Add `TestCPUdis` tests for stderr self-modifying warning and continued gray-zone listing on a crafted SMC file and on `examples/DAI/development/miniGraph.dai` (handlers decoded, `.ds 8, $00` present), plus non-SMC no-warning regression.
- [x] 3.3 Rebuild `CPUdis`, `vvComputer`, and `vvTests`, run the full suite, smoke tests (`-h`, examples `.com`/`.dai`/`.wav`, `miniGraph.dai`), and verify all RetroAssembler example round-trips remain byte-exact.

## 4. Documentation and validation

- [x] 4.1 Update `README.md` and `AGENTS.md` with self-modifying-code detection, warning, gray-zone zero compaction behavior, and updated test count.
- [x] 4.2 Run `openspec validate handle-self-modifying-code --strict` and verify the change is valid.
