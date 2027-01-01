# Proposal

## Why

CPUdis has no discoverable command help, and raw disassembly does not take advantage of project-specific symbol tables and macro definitions such as the DAI rules in `spec/DAI`. Adding built-in help and an optional `--spec` rule set makes listings readable for target systems (DAI firmware routines, mode calls, print strings) while keeping plain disassembly as the default.

## What Changes

- Add `-h` / `--help` options that print command usage, all options (including `--spec`), supported input formats, and exit with code 0 without requiring an input file or `-c`.
- Add an optional `--spec <name|path>` option selecting a decoding-rule folder. If the value is an existing directory it is used directly; otherwise it is resolved as `spec/<name>` from the current directory or near the executable. The folder may contain `SymbolTable` and `Macros`.
- Emit machine-code listings in assembler style: a `Main:` label line before the first instruction at the entry point (effective start address for normal inputs, or each DAI hybrid `CALLM` target), and instruction lines formatted as `\tMNEMONIC[\tOPERANDS]\t; ADDR: BYTES` with uppercase 4-hex address and hex bytes in a trailing comment; comma-separated instruction operands use a single space after the comma (for example `\tMVI\tA, $41`).
- Parse `SymbolTable` entries (`NAME = $HEX`, `;` comments): replace 16-bit address operands whose numeric value matches an entry with the symbol name, leaving 8-bit immediates unchanged and preserving raw bytes in the trailing comment; first definition wins for duplicate addresses.
- Parse `.macro NAME(params)` ... `.endmacro` definitions from `Macros` with instruction patterns, `.byte` items, comments, and argument types (`byte`, `character`, `string`, or none). When the sequence at the current disassembly position matches, emit an assembler-style macro invocation line (`\tNAME(arg1, arg2)\t; ADDR: BYTES`) consuming all matched bytes, using a comma and single space between multiple arguments, with all consumed bytes in the trailing comment; longest matching pattern wins, with file order used as tie-breaker.
- Handle `string` macro arguments: the captured operand is an address pointing to a length-prefixed byte string in the loaded image. Render the macro argument with its symbol name when available, otherwise the generated label `Lxxxx` (never a hex value). Emit the assembler-style data block (`<symbol-or-Lxxxx>\t.byte <len>\t; ADDR: BYTES` and `\t.ascii "<escaped text>"\t; ADDR: BYTES`) at the string's original address in the listing, and skip decoding that data region as instructions.
- Apply rules to normal machine-code listings and to hybrid DAI BASIC machine-code disassembly when `--spec` is supplied; report invalid spec folders, malformed rule files, or missing rules with stderr diagnostics and non-zero exit codes.

## Capabilities

### New Capabilities

- None.

### Modified Capabilities

- `cpudis-cli`: adds help/usage behavior, spec rule selection and loading, and symbol/macro rule expansion for disassembly output.

## Impact

- Affected CLI code in `src/pascal/CPUdis/` (`uCPUdisCLI.pas`, `uCPUdisEngine.pas`, and new rule/macro units under `src/pascal/CPUdis/lib/`).
- New parsing/expansion logic and unit tests in `src/pascal/tests/lib/TestCPUdis.pas`; `README.md` and `AGENTS.md` updates for `-h`/`--help`, `--spec`, `Main:` entry labels, comma-space operand formatting, and the assembler-style byte-comment listing format.
- Uses existing `spec/DAI/SymbolTable` and `spec/DAI/Macros` fixtures; default machine-code listings now use the new assembler-style format with `Main:` and byte comments even when `--spec` is omitted, while `--spec` still controls symbol substitution and macro expansion.
