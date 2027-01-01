# Design

## Context

CPUdis currently parses a small fixed option set in `src/pascal/CPUdis/lib/uCPUdisCLI.pas` and emits listings from `DisassembleRange` in `src/pascal/CPUdis/lib/uCPUdisEngine.pas`. Instruction text is produced in `FormatInstructionLine` from the CPU opcode `fmt` string and the decoded operand. There is no usage/help output and no mechanism to decorate a listing with project-specific knowledge.

The repository already carries rule fixtures in `spec/DAI/`:

- `spec/DAI/SymbolTable`: `NAME = $HEX` definitions with `;` comments, including duplicate addresses (first definition should win).
- `spec/DAI/Macros`: `.macro NAME(params)` ... `.endmacro` definitions using instruction patterns, `.byte` items, and typed parameters (`byte`, `character`, `string`).

See `proposal.md` for motivation and the `cpudis-cli` delta spec for the observable behavior contract.

## Goals / Non-Goals

**Goals:**
- Add `-h`/`--help` with exit code 0 and no requirement for input/`-c`.
- Add `--spec <name|path>` to load and apply decode rules; default output still changes to the new assembler-style listing format, but without symbol/macro expansion when omitted.
- Support symbol substitution on 16-bit address operands, macro sequence expansion, and length-prefixed string data emission in assembler style at the string's original address.
- Emit `Main:` entry labels, comma-space operand spacing, and trailing `; ADDR: BYTES` comments for instructions, macro calls, and string data lines.
- Keep the standalone CLI free of LCL and `uDeviceCPU`, and keep non-listing CLI behavior intact while updating tests/docs for the new listing format.

**Non-Goals:**
- Full RetroAssembler macro semantics (conditionals, parameter defaults, nested macros, expression evaluation).
- Changing BASIC source decoding or DTcli conversion behavior except that rules also apply to hybrid DAI machine-code sections.
- Rewriting the CPU instruction tables or moving disassembly logic into the emulator core.

## Decisions

### New rule unit

Add `src/pascal/CPUdis/lib/uCPUdisSpec.pas` containing:

- `TCPUdisSpec` — loaded rule set: symbol map, ordered macro definitions, resolution/loading/error reporting.
- Symbol table parse of `NAME = VALUE` lines (`$` and `0x` hex, optionally decimal), trimming whitespace, ignoring `;` comments and blank lines; duplicate values keep the first name in file order.
- Macro model: `TCPUdisMacroParam` (name, type `byte`/`character`/`string`), `TCPUdisMacroStep` (kind `instruction` or `byte`, mnemonic/operand tokens or literal/parameter reference), and `TCPUdisMacroDef` (name, params, steps, source order).
- `LoadFromDirectory`: reads optional `SymbolTable` and `Macros`; error if neither exists or parsing fails. Parse `.macro NAME(params)` until `.endmacro`; an unterminated block or unrecognized non-comment body line is an error. Parameter type defaults to `byte` when omitted.
- `ResolveSpecFolder(value)`: existing directory is used directly; otherwise probe `GetCurrentDir/spec/<value>` then executable-directory `spec/<value>` (and parent/config fallback if consistent with `FindEmulatorIni`), failing with a diagnostic naming the unresolved spec.
- Later lookup helpers: `FindSymbol(addr)` and macro matching/expansion state.

The unit depends only on FPC RTL, `uCPUdisImage`, and the CPU disassembler interfaces.

### CLI parsing and help

Extend `TCPUdisOptions` with `HelpRequested` and `SpecValue`. `ParseCommandLine`:

- Recognize `-h` and `--help`; set `HelpRequested` and skip the required-input/`-c` checks.
- Recognize `--spec` with a value (reject missing/empty value); resolve/load the spec in `RunCPUdisCLI` only for non-help invocations, after CLI/input validation but before writing a listing.
- Keep existing `-c`, `-a`, `-e`, `-o` behavior and error messages.

`RunCPUdisCLI` returns immediately with code 0 and a usage/help text on stdout when `HelpRequested` is set. Help documents usage, `-c`, `-a`, `-e`, `-o`, `--spec`, `-h`/`--help`, and supported input extensions (`.bin`, `.sbin`, `.prg`, `.com`, `.dai`, `.wav`).

### Listing format and entry label

Machine-code listings become assembler-style in all modes:

- Before the first instruction of each machine-code section, emit `Main:` on its own line. Normal machine-code inputs have one section starting at the effective start address (image default or `-a`); hybrid DAI BASIC inputs have one section per `CALLM` target, each starting with `Main:` at that target. BASIC source lines remain untouched.
- Format an instruction line as `\tMNEMONIC[\tOPERANDS]\t; ADDR: BYTES`. Split the rendered CPU instruction text at its first whitespace: emit the mnemonic, then a tab and the operand text if present, then a tab and the byte comment. No-operand instructions render as `\tRET\t; 0102: C9`. Normalize commas separating operands to comma plus a single space (`A,$41` -> `A, $41`, `H,$0419` -> `H, $0419`) while keeping tabs between mnemonic and operands (`\tRST\t5`).
- Byte comments use the 4-hex-digit uppercase start address, `: `, and uppercase instruction bytes separated by single spaces.
- Macro calls and string data lines also end with `\t; ADDR: BYTES` comments (macro calls list every consumed byte; `.byte` lists the length byte; `.ascii` lists all string bytes).
- The old `ADDR: BYTES  INSTRUCTION` prefix is removed; ordering remains ascending address order.

### Symbol substitution

`FormatInstructionLine` remains the formatter for normal instructions. When a spec is present:

- Decode with the selected CPU as today.
- For 16-bit operand instructions (decoded instruction length 3), look up `inst^.operand` in the symbol table and, on a hit, replace the rendered `$XXXX` operand text with the symbol name while preserving the mnemonic/operand separation, byte comment, and address order.
- 8-bit immediates (length 2) are never substituted.

Existing disassembly uses `fmt` strings with a single operand placeholder and renders it as `$XX`/`$XXXX`; text-level replacement on the operand token avoids changing CPU core formatting. The formatted instruction text is then split into mnemonic/operand and combined with the trailing byte comment.

### Macro matching and expansion

`DisassembleRange` accepts an optional `TCPUdisSpec` and warning sink:

1. At the current address, try all macro definitions in file order. Matching decodes instructions sequentially using the selected CPU, compares mnemonic and operand tokens case-insensitively, binds placeholder tokens to decoded operand values, and compares `.byte` pattern items against raw memory bytes. Repeated placeholders must bind to the same value. A macro must fit inside `[curAddr, endAddr]` and the loaded image.
2. Among matching macros choose the longest matched byte span; ties keep the earliest definition.
3. On a match, emit `\tNAME(arg1, arg2)\t; ADDR: BYTES` and advance by the matched instruction/byte span; multiple macro arguments use a comma and single space. The byte comment includes all bytes consumed by the macro. Arguments are emitted in declaration order: byte/character parameters as `$XX`; `string` parameters as the symbol name when the captured address has one, otherwise as the generated label `Lxxxx` (never hex).
4. When a matched macro has a `string` parameter, do not emit the data block at the macro call site. Resolve the label (`symbol-or-Lxxxx`) and register the captured address as a pending string data region `[addr, addr+1+length)` for skip/emission, reading the length-prefixed string from the loaded image (length byte then `length` character bytes); avoid duplicate registrations for the same address. Validate the address/length at registration: if not fully loaded, report a warning on stderr and skip data emission.
   During the address traversal, when `curAddr` reaches a registered string address, emit a blank line followed by:
   - label line: `<symbol-or-Lxxxx>\t.byte <length>\t; <addr>: <length-byte>`
   - text line: `\t.ascii "<escaped>"\t; <addr+1>: <string-bytes>` (printable ASCII preserved, others escaped).
   Then skip the region so it is not decoded as instructions. The data block therefore remains at its original position in the listing, while the macro call earlier in the listing refers to it by the same label.
5. Otherwise emit the normal formatted line (with symbol substitution) and advance as today.

Macro parsing treats instruction operands as whitespace/comma-separated tokens; register and literal tokens must match, while identifier tokens matching declared parameters are placeholders. Literal `$`/decimal operands are compared by numeric value. `rst 5` matches opcode/decoded mnemonic `RST 5`; `mvi A, ch` matches `MVI` register `A` and binds the 8-bit immediate; `lxi H, msgAddr` binds the 16-bit immediate; `call $DB32` matches literal address `$DB32`; `.byte f` binds or compares the next byte. Comments (`;`) and blank lines in macro bodies are ignored.

The same expansion/symbol helper is used for both normal machine-code listings and the hybrid DAI BASIC machine-code sections produced by `RunCPUdisCLI`, while BASIC source lines remain untouched.

### Error handling and test strategy

- Spec resolution/loading happens before disassembly output is produced; errors raise and are caught by the existing `RunCPUdisCLI` exception handler, which clears stdout, writes `CPUdis: ...` to stderr, and returns non-zero.
- Extend `TTestCPUdis` with synthetic temporary spec folders and fake CPU images covering: help (`-h`, `--help` without input/`-c`), spec resolution by path/name/unknown, `Main:` entry label for normal and hybrid DAI CALLM sections, new assembler-style instruction lines with trailing byte comments, symbol replacement with duplicates/comments/immediates untouched, byte macro matching (`DAI_ROMCall5`, `DAI_modeAuto`) with consumed-byte comments, operand parameter matching (`DAI_mode`, `DAI_printC`), string macro expansion using `symbol-or-Lxxxx` labels with the commented data block emitted and skipped at the original string address, symbol label in both call and block, out-of-range warning, longest-match and tie-break, malformed macro/symbol errors, hybrid DAI with `--spec spec/DAI`, and default output without `--spec` using the new format but no symbol/macro expansion.
- Add CLI smoke checks against `spec/DAI` and update `README.md`/`AGENTS.md` usage notes.

## Risks / Trade-offs

- [Text-level operand replacement] The CPU `fmt` text is used for symbols and comma-space normalization. This is simple and keeps CPU units untouched, but must handle tabs and `$` formatting consistently; tests cover formatting for 8080/6502.
- [Macro pattern ambiguity] Multiple macros can match the same bytes; longest span then file order gives deterministic behavior and is documented/tested.
- [String data skipping] A string address may be outside the current disassembly range or repeated by multiple macros. Pending string regions are registered when macros match and rendered when traversal reaches their original address; duplicate registrations per address prevent duplicate blocks and decoding. Data outside the loaded image emits a stderr warning without failing the whole listing, and a block outside the selected range is not emitted.
- [Spec lookup near executable] Installed binaries may not sit beside `spec/`; cwd lookup is primary, and unresolved names fail with a clear diagnostic.
- [Listing format change] Removing the `ADDR: BYTES` prefix and adding `Main:`/byte comments changes default output for all machine-code listings, even without `--spec`; tests and documentation must be updated together.

## Migration Plan

No data or file-format migration is required. Default machine-code listings change to assembler-style lines with trailing byte comments, comma-space operand formatting, and a `Main:` entry label; consumers expecting the old prefix or unspaced commas must adapt. `--spec` remains optional and controls symbol substitution and macro expansion only. Rule files remain plain text; `spec/DAI` is used as the reference fixture.

## Open Questions

None.
