# Tasks

## 1. Decode rule unit
- [x] 1.1 Add `src/pascal/CPUdis/lib/uCPUdisSpec.pas` with symbol-table parsing (`NAME = VALUE`, comments, blank lines, first-definition-wins) and lookup by address.
- [x] 1.2 Implement spec folder resolution for `--spec` (existing directory, `spec/<name>` from cwd, near executable) with stderr-ready diagnostics for unresolved specs and folders missing both `SymbolTable` and `Macros`.
- [x] 1.3 Implement `Macros` parsing for `.macro NAME(params)` ... `.endmacro`, typed parameters (`byte`, `character`, `string`), instruction pattern tokens, `.byte` steps, comments/blank lines, and errors for malformed files.
- [x] 1.4 Implement macro matching/expansion helpers: bind/compare operands and `.byte` values, select longest match then file order, and format macro arguments using comma-space separation and symbol names or generated `Lxxxx` labels for `string` parameters.

## 2. CLI help and options
- [x] 2.1 Extend `TCPUdisOptions`/`ParseCommandLine` in `uCPUdisCLI.pas` with `-h`/`--help` (bypasses input/`-c` requirements) and `--spec <name|path>`.
- [x] 2.2 Emit command help on stdout with exit code 0 without requiring input/`-c`, documenting options, `--spec`, and supported input formats.
- [x] 2.3 Load the selected spec before disassembly and report resolution/loading errors on stderr with non-zero exit; emit the default listing without symbol/macro rules when `--spec` is omitted.

## 3. Listing integration
- [x] 3.1 Update `FormatInstructionLine` / `DisassembleRange` in `uCPUdisEngine.pas` to emit assembler-style `\tMNEMONIC[\tOPERAND]\t; ADDR: BYTES` lines with comma-space operand formatting (for example `\tMVI\tA, $41`), substitute 16-bit address operands with symbol names while preserving trailing byte comments, leave 8-bit immediates unchanged, and handle no-operand instructions with a tab before the comment.
- [x] 3.2 Expand matching macros at the current disassembly address into assembler-style `\tNAME(args)\t; ADDR: BYTES` lines with comma-space separation between multiple arguments, all consumed bytes in the comment, and advance over matched bytes.
- [x] 3.3 Handle `string` macro parameters: use `<symbol-or-Lxxxx>` label in the macro argument, keep the blank line and `<label>\t.byte <len>\t; ADDR: BYTE` / `\t.ascii "<text>"\t; ADDR: BYTES` data block at the string's original address in the listing, skip the data region from instruction decoding, and warn on out-of-range strings.
- [x] 3.4 Apply rule expansion to hybrid DAI BASIC machine-code sections as well as normal machine-code listings, keeping BASIC source lines unchanged.
- [x] 3.5 Emit a `Main:` label line before the first instruction at the effective entry point for normal machine-code listings and at each hybrid DAI `CALLM` target section.

## 4. Tests and documentation
- [x] 4.1 Add/update unit tests in `src/pascal/tests/lib/TestCPUdis.pas` for help output, spec lookup, `Main:` entry labels in normal and hybrid DAI listings, assembler-style instruction formatting with trailing byte comments and comma-space operand spacing, symbol substitution (including duplicates/immediates), byte and operand macro matching with consumed-byte comments and comma-space multi-argument calls, longest-match/tie-break, string macro labels (`symbol-or-Lxxxx`) in calls and commented data block emission/skipping at the original address, malformed/unknown spec errors, and default output without `--spec` using the new format without symbol/macro expansion.
- [x] 4.2 Add/update integration/smoke coverage using `spec/DAI` rules with normal and hybrid DAI listings, including `Main:` at the CALLM target, comma-space operand/argument formatting, and byte comments on instructions/macros/data lines.
- [x] 4.3 Build `CPUdis` and `vvTests`, run the full test suite plus smoke checks for `examples/8080/helloworld.com`, `examples/DAI/prog/helloworld.dai`, and `.wav`.
- [x] 4.4 Update `README.md` and `AGENTS.md` with `-h`/`--help`, `--spec`, rule-folder layout, `Main:` entry labels, comma-space operand/argument formatting, assembler-style output with trailing byte comments, string-label/original-data-block behavior, and new unit/test coverage.
