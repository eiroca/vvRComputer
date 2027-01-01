# Spec Delta

## ADDED Requirements

### Requirement: Help output
The CPUdis CLI SHALL accept `-h` and `--help` to print a command help text on stdout and exit with code 0. Help SHALL NOT require an input file or the `-c` option, and SHALL document the available options (including `--spec`), the supported input formats, and a usage synopsis.

#### Scenario: Short help option
- **WHEN** CPUdis is invoked as `CPUdis -h`
- **THEN** it exits with code 0 and prints usage and option documentation on stdout

#### Scenario: Long help option without required arguments
- **WHEN** CPUdis is invoked as `CPUdis --help` with no input file and no `-c`
- **THEN** it exits with code 0 and prints the help text instead of reporting a missing option or input

### Requirement: Decode rule spec selection
The CPUdis CLI SHALL accept an optional `--spec <value>` option selecting a decoding-rule folder. An existing directory SHALL be used directly; otherwise CPUdis SHALL resolve `<value>` as `spec/<value>` from the current working directory, then near the executable. The folder MAY contain `SymbolTable` and `Macros` files. Without `--spec`, CPUdis SHALL emit the default listing without symbol substitution or macro expansion.

#### Scenario: Existing directory path
- **WHEN** `--spec /path/to/rules` names an existing directory containing `SymbolTable` and `Macros`
- **THEN** CPUdis loads the rules from that directory and applies them to the listing

#### Scenario: Spec name resolution
- **WHEN** `--spec DAI` is given and `spec/DAI` exists under the current directory
- **THEN** CPUdis loads the rules from `spec/DAI`

#### Scenario: No spec option
- **WHEN** `--spec` is omitted
- **THEN** CPUdis emits the default assembler-style listing with `Main:` and byte comments, without symbol substitution or macro expansion

### Requirement: Symbol table substitution
When a spec is loaded, CPUdis SHALL parse `SymbolTable` entries of the form `NAME = VALUE` (with `;` comments and blank lines ignored) and SHALL replace 16-bit address operands in disassembled instructions with the symbol name when the operand value matches an entry. The raw instruction bytes SHALL remain preserved in the trailing byte comment, and 8-bit immediates SHALL NOT be replaced. When multiple symbols map to the same address, the first definition in the file SHALL be used.

#### Scenario: Address operand replaced by symbol
- **WHEN** `SymbolTable` defines `FILLMEM = $ED54` and `$0100` contains `CD 54 ED` (`CALL $ED54`)
- **THEN** the instruction line is emitted as `\tCALL\tFILLMEM\t; 0100: CD 54 ED`

#### Scenario: Immediate operand not replaced
- **WHEN** `SymbolTable` defines a symbol at `$0041` and `$0100` contains `3E 41` (`MVI A, $41`)
- **THEN** the instruction line remains `\tMVI\tA, $41\t; 0100: 3E 41`

#### Scenario: Duplicate symbol address
- **WHEN** `SymbolTable` defines two names with the same value
- **THEN** the first defined name is used in disassembled operands

#### Scenario: Comments and blank lines ignored
- **WHEN** `SymbolTable` contains `;` comments and empty lines between definitions
- **THEN** parsing succeeds and only valid `NAME = VALUE` entries are used

### Requirement: Macro definition parsing
When a spec is loaded, CPUdis SHALL parse macro definitions in the `Macros` file, each delimited by `.macro NAME(params)` and `.endmacro`. A macro body SHALL contain instruction patterns, optional `.byte <value>` items, and comment or blank lines. Parameters SHALL be declared with optional types, including `byte`, `character`, and `string`, and an untyped parameter; a parameter SHALL be usable as an operand placeholder in an instruction or as a `.byte` value.

#### Scenario: Byte macro definition
- **WHEN** `Macros` defines `.macro DAI_ROMCall5(f: byte)` with body `rst 5` and `.byte f`
- **THEN** the definition loads with one byte parameter and two pattern steps

#### Scenario: String macro definition
- **WHEN** `Macros` defines `.macro DAI_print(msgAddr: string)` with body `lxi H, msgAddr` and `call $DB32`
- **THEN** the definition loads with one string parameter and two instruction pattern steps

### Requirement: Macro sequence expansion
When a macro pattern matches at the current disassembly address, CPUdis SHALL emit `\tNAME(arg1, arg2)\t; ADDR: BYTES`, with a comma and single space between multiple arguments, list all consumed bytes in the comment, and advance past them. `.byte` placeholders SHALL consume raw bytes. Longest match SHALL win, with definition order breaking ties. Byte/character arguments render as values; `string` arguments render as a symbol when available, otherwise `Lxxxx` (not hex).

#### Scenario: ROM call macro expansion
- **WHEN** `$0100` contains `EF 18` and `DAI_ROMCall5(f: byte)` matches `rst 5` followed by one byte
- **THEN** CPUdis emits `\tDAI_ROMCall5($18)\t; 0100: EF 18` and advances past both bytes

#### Scenario: Macro with fixed byte pattern
- **WHEN** `$0100` contains `3E FF EF 18`, matching `DAI_modeAuto` (`mvi A, $FF`, `rst 5`, `.byte $18`)
- **THEN** CPUdis emits `\tDAI_modeAuto()\t; 0100: 3E FF EF 18` and consumes all three instructions/bytes

#### Scenario: Longest match wins
- **WHEN** two macros both match at the current address
- **THEN** the macro with the longer matched pattern is emitted

#### Scenario: Macro print call expansion
- **WHEN** `$0400` contains `21 19 04 CD 32 DB`, matching `lxi H, $0419` followed by `call $DB32`
- **THEN** CPUdis emits `\tDAI_print(L0419)\t; 0400: 21 19 04 CD 32 DB` (or the same with `SYMBOL` if `$0419` has a symbol name)

### Requirement: String macro data emission
For a `string` macro parameter, CPUdis SHALL treat the captured address as a byte-length-prefixed character string. Macro calls SHALL use the same label as the data block: the symbol name when available, otherwise `Lxxxx`. When disassembly reaches that address, CPUdis SHALL emit a blank line and assembler-style `<label>\t.byte <length>\t; ADDR: BYTE` and `\t.ascii "<text>"\t; ADDR: BYTES` lines there and skip the string bytes as instructions.

#### Scenario: String macro call uses generated label
- **WHEN** `$0400` contains `21 19 04 CD 32 DB` and captures address `$0419` containing length byte `1` followed by `$41` (`A`), with no symbol for `$0419`
- **THEN** the macro call is emitted as `\tDAI_print(L0419)\t; 0400: 21 19 04 CD 32 DB`

#### Scenario: String data block remains at original address
- **WHEN** the disassembly range contains code before `$0419`, then length byte `01` and `A` (`41`) at `$0419`
- **THEN** the data block appears at `$0419` with `L0419\t.byte 1\t; 0419: 01` and `\t.ascii "A"\t; 041A: 41`, after intervening instructions and not immediately after the macro call

#### Scenario: String label uses symbol table
- **WHEN** the captured string address has a symbol name in `SymbolTable`
- **THEN** both the macro call argument and the data block label use that symbol name instead of `Lxxxx`

#### Scenario: String data not disassembled
- **WHEN** the disassembly range includes the string data bytes
- **THEN** those bytes are emitted only as the `.byte`/`.ascii` data block and not as machine-code instructions

#### Scenario: Out-of-range string data
- **WHEN** a `string` macro parameter captures an address or length that is not fully loaded in the image
- **THEN** CPUdis reports a diagnostic on stderr and emits no data block for it

### Requirement: Operand spacing
CPUdis SHALL render commas between instruction operands with a single following space (for example `\tMVI\tA, $41`), while keeping tabs between mnemonic and operands. Macro call arguments SHALL use the same comma-space separator (for example `\tNAME($01, $02)`).

#### Scenario: Instruction operand spacing
- **WHEN** `$0100` contains `3E 41` (`MVI A,$41`)
- **THEN** the listing line is emitted as `\tMVI\tA, $41\t; 0100: 3E 41`

#### Scenario: Macro argument spacing
- **WHEN** a matched macro has multiple typed arguments
- **THEN** its call line separates arguments with a comma and single space, for example `\tNAME($01, $02)\t; ADDR: BYTES`

### Requirement: Entry point label
CPUdis SHALL emit a `Main:` label line before the first disassembled instruction at the entry point. For normal machine-code inputs the entry point is the effective start address (embedded default or `-a` override). For hybrid DAI BASIC files each machine-code `CALLM` section SHALL start with `Main:` at the CALLM target address. BASIC source lines SHALL remain unchanged.

#### Scenario: Normal machine-code entry label
- **WHEN** bytes `3E 41 76` are disassembled at `$0100` with `-c 8080`
- **THEN** the listing starts with `Main:` followed by the instruction at `$0100`

#### Scenario: Hybrid DAI CALLM entry label
- **WHEN** a hybrid DAI BASIC program has a `CALLM` target at `$03F7`
- **THEN** its disassembly section starts with `Main:` at `$03F7` and the BASIC source lines are unchanged

### Requirement: Decode rule error handling
CPUdis SHALL report an error on stderr and exit with a non-zero code when `--spec` names a spec that cannot be resolved, when the selected folder contains neither `SymbolTable` nor `Macros`, when a rule file is malformed, or when a macro pattern/argument cannot be processed. Invalid rule errors SHALL occur before producing a partial listing when detected during loading.

#### Scenario: Unknown spec name
- **WHEN** `--spec DOES_NOT_EXIST` does not resolve to an existing directory or `spec/DOES_NOT_EXIST`
- **THEN** CPUdis exits non-zero with a diagnostic naming the unresolved spec

#### Scenario: Malformed macro definition
- **WHEN** `Macros` has an unterminated `.macro` block or an invalid body line
- **THEN** CPUdis exits non-zero with a diagnostic about the malformed macro file

## MODIFIED Requirements

### Requirement: Command-line options
The CPUdis CLI SHALL accept one positional input file and the options `-c <cpu>` (required unless help is requested), `-a <addr>` (optional start address), `-e <addr>` (optional end address), `-o <file>` (optional output file), `--spec <name|path>` (optional decode-rule folder), and `-h`/`--help`. Missing required input or `-c` (when not requesting help), unknown options, unknown CPU models, and unreadable input files SHALL produce a diagnostic on stderr and a non-zero exit code.

#### Scenario: Successful invocation
- **WHEN** CPUdis is invoked as `CPUdis -c 8080 -a 0100 program.bin`
- **THEN** it exits with code 0 and prints the disassembly listing on stdout

#### Scenario: Missing CPU option
- **WHEN** CPUdis is invoked with an input file but without `-c`
- **THEN** it exits non-zero and reports the missing CPU option on stderr

#### Scenario: Unknown CPU model
- **WHEN** `-c` names a CPU model not supported by the emulator
- **THEN** it exits non-zero with a diagnostic naming the invalid CPU

#### Scenario: Unknown option
- **WHEN** an unrecognized option is passed
- **THEN** it exits non-zero with a usage or unknown-option diagnostic

#### Scenario: Help bypasses required options
- **WHEN** CPUdis is invoked with `-h` or `--help`
- **THEN** it prints help and exits successfully without requiring an input file or `-c`

### Requirement: Disassembly listing format
For machine-code input, CPUdis SHALL emit instructions in ascending address order, with a `Main:` label line before the first instruction at the entry point. Instruction lines SHALL be assembler-style `\tMNEMONIC[\tOPERANDS]\t; ADDR: BYTES` using uppercase 4-hex address and bytes for the CPU selected by `-c`. Macro and string data lines SHALL include byte comments, and string blocks SHALL stay at their original address. Disassembly SHALL stop at the end address and decode only loaded addresses.

#### Scenario: 8080 listing
- **WHEN** bytes `3E 41 76` are disassembled at `$0100` with `-c 8080`
- **THEN** the listing contains `Main:`, `\tMVI\tA, $41\t; 0100: 3E 41`, and `\tHLT\t; 0102: 76`

#### Scenario: CPU selection changes decoding
- **WHEN** the same bytes are disassembled with `-c 8080` and with `-c 6502`
- **THEN** the instruction mnemonics are decoded according to the selected CPU

#### Scenario: End address stops listing
- **WHEN** the end address falls before the last loaded byte
- **THEN** no instruction starting after the end address appears in the listing

#### Scenario: Rule-expanded output is assembler style
- **WHEN** `--spec` enables a macro match or string data block
- **THEN** the emitted macro call and data lines use assembler-style formatting with trailing byte comments instead of the old `ADDR: BYTES` listing prefix
