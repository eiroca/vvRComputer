# Tasks

## 1. Project scaffolding and CLI options

- [x] 1.1 Create `src/pascal/CPUdis/CPUdis.lpi` and `CPUdis.lpr` modeled on `cpmemu` (console-only, `LazUtils`, build modes, `BUILD_PATH` output), add `src/pascal/CPUdis/CPUdis/` to `.gitignore`; verify `BUILD_PATH=/tmp/vvbuild-cpudis/ lazbuild src/pascal/CPUdis/CPUdis.lpi` produces the executable.
- [x] 1.2 Implement CLI argument parsing for positional input, `-c <cpu>`, `-a <addr>`, `-e <addr>`, and `-o <file>` with stderr diagnostics and non-zero exit codes for missing input/`-c`, unknown options, and invalid addresses; verify with unit tests in `src/pascal/tests/lib/TestCPUdis.pas` (registered in `vvTests.lpi`) covering each error and a valid invocation.
- [x] 1.3 Implement listing output routing to stdout by default and to `-o` when supplied, failing cleanly if the output file cannot be written; verify with unit tests asserting stdout vs file output and the failure path.

## 2. Image loading and machine-code disassembly

- [x] 2.1 Implement the 64K memory image and format loaders for `.bin` (raw at `-a`, error without `-a`), `.sbin`/`.prg` (2-byte little-endian start address header), `.com` (`$0100`), and unsupported extensions; verify with unit tests covering `helloworld.prg` (`$03EC`), a temporary `.sbin`, a `.com`, missing `-a` on `.bin`, and an unsupported extension.
- [x] 2.2 Implement DAI cassette container parsing (file type byte, length-prefixed blocks, checksums) and binary (`$31`) start/length extraction; verify with unit tests covering a generated binary DAI, explicit `-a`/`-e` overrides, truncated/checksum-invalid data, and unsupported file types.
- [x] 2.3 Implement CPU model selection matching `TryParseCPUModel` names/aliases, CPU instantiation with image memory callbacks, `TCPU.Disassemble` range handling (`-e` inclusive stop, bytes within loaded image only), and the listing format (`ADDR: BYTES  INSTRUCTION`); verify with unit tests on `3E 41 76` at `$0100` for 8080, a different-CPU decoding case, and end-address limiting.

## 3. DAI BASIC, hybrid CALLM, and DTcli integration

- [x] 3.1 Implement DTcli discovery (env/test override, executable directory, `PATH`), private temporary directory management with cleanup, and `TProcess` invocation for WAV→DAI (`--convert-file=BIN`) and DAI→BAS (`--convert-file=BAS`) with captured diagnostics; verify with unit tests for command construction/cleanup and an integration test using `examples/DAI/prog/helloworld.wav` when DTcli is available plus a missing-converter error test via override.
- [x] 3.2 Implement DAI BASIC (`$30`) source output, `CALLM` target extraction (`CALLM #HEX` and decimal, case-insensitive), and hybrid disassembly from each in-range target mapped from the `$03EC` program base to the program block end or `-e`; verify with tests that `helloworld.dai` prints `CALLM #3F7` then disassembly at `03F7`, a pure BASIC fixture emits no disassembly, `-e` limits the code range, and an out-of-range target produces a diagnostic and no decode.
- [x] 3.3 Wire the `.wav` pipeline end-to-end through temporary `.dai` processing and ensure temp files/directories (including DTcli's `metadata.json`) are removed even on failure; verify with an integration test that `helloworld.wav` output matches `helloworld.dai` and that failed conversions exit non-zero without a listing.

## 4. Integration checks and documentation

- [x] 4.1 Document CPUdis build and usage (options, input formats, DAI BASIC/hybrid behavior, DTcli requirement) in `README.md` and update `AGENTS.md` build/layout notes; verify the documented build command and a documented example invocation match actual behavior.
- [x] 4.2 Run the full test suite (`BUILD_PATH=/tmp/vvbuild-tests/ lazbuild src/pascal/tests/vvTests.lpi` and the runner) and build CPUdis; verify all tests pass and smoke-check `CPUdis -c 8080 examples/8080/helloworld.com` and `CPUdis -c 8080 examples/DAI/prog/helloworld.dai` / `.wav`.

## Workflow follow-up

- Archive the change after implementation and review are complete.
