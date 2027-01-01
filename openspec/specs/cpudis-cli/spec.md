# cpudis-cli Specification

## Purpose

Defines the behavior of CPUdis, a command-line disassembler that turns CPU program files (raw binaries, load-address formats, CP/M programs, and DAI cassette/audio/BASIC files) into text listings on stdout or in an output file.

## Requirements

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

### Requirement: Output destination
CPUdis SHALL write the listing to stdout by default, and to the file named by `-o` when provided. Invalid combinations of options SHALL fail before writing a listing.

#### Scenario: Default stdout output
- **WHEN** `-o` is omitted
- **THEN** the listing is written to stdout

#### Scenario: Output file
- **WHEN** `-o out.txt` is provided
- **THEN** the listing is written to `out.txt` and not to stdout

### Requirement: Address range selection
The start address SHALL come from `-a` when provided, otherwise from the input format metadata. A `.bin` input SHALL require `-a`. The end address SHALL come from `-e` when provided, otherwise from the input format's embedded end address or the last loaded byte. Disassembly SHALL stop once the next instruction address would exceed the end address. An end address before the start address SHALL fail.

#### Scenario: Raw binary without start address
- **WHEN** a `.bin` input is given without `-a`
- **THEN** CPUdis exits non-zero and reports that `-a` is required

#### Scenario: Default end is end of loaded data
- **WHEN** a `.com` input has no `-e`
- **THEN** disassembly continues through the last byte of the loaded file

#### Scenario: Explicit end address
- **WHEN** `-e 0102` is given for a longer program
- **THEN** only instructions starting at or before address `$0102` are listed

#### Scenario: Explicit start overrides metadata
- **WHEN** `-a 0200` is given for a `.prg` file whose header says `$03EC`
- **THEN** disassembly starts at `$0200` using the file payload

#### Scenario: Invalid range
- **WHEN** `-e` is lower than `-a`
- **THEN** CPUdis exits non-zero with a range diagnostic

### Requirement: Raw and load-address input formats
CPUdis SHALL load `.bin` files as raw bytes at the `-a` address, `.sbin` and `.prg` files as a two-byte little-endian start address followed by the payload, and `.com` files at `$0100`. An unsupported file extension SHALL be rejected with a diagnostic.

#### Scenario: SBIN start address
- **WHEN** a `.sbin` file starts with bytes `00 04`
- **THEN** its payload is loaded starting at `$0400`

#### Scenario: PRG start address
- **WHEN** a `.prg` file starts with bytes `EC 03`
- **THEN** its payload is loaded starting at `$03EC`

#### Scenario: COM load address
- **WHEN** a `.com` file is loaded
- **THEN** its payload is placed starting at `$0100`

#### Scenario: Unsupported extension
- **WHEN** an input file has an extension not listed as supported
- **THEN** CPUdis exits non-zero with an unsupported-format diagnostic

### Requirement: Disassembly listing format
For machine-code input, CPUdis SHALL emit RetroAssembler-compatible source with `.target`, `.format`, `.org`, a `Main:` label, and instructions with `; ADDR: BYTES` comments; no-operand instructions SHALL use two tabs before the comment. Macro/string lines SHALL keep byte comments, string blocks SHALL stay at their original address, non-code zero runs SHALL emit `.ds <length>, $00`, and disassembly SHALL stop at the end address and decode only loaded addresses.

#### Scenario: 8080 listing
- **WHEN** bytes `3E 41 76` are disassembled at `$0100` with `-c 8080`
- **THEN** the listing contains `.target "8080"`, `.format "bin"`, `.org $0100`, `Main:`, `\tMVI\tA, $41\t; 0100: 3E 41`, and `\tHLT\t\t; 0102: 76`

#### Scenario: No-operand instruction uses two tabs before comment
- **WHEN** bytes `17` (`RAL`) are disassembled at `$052F` with `-c 8080`
- **THEN** the listing contains `\tRAL\t\t; 052F: 17`

#### Scenario: CPU selection changes decoding
- **WHEN** the same bytes are disassembled with `-c 8080` and with `-c 6502`
- **THEN** the `.target` directive and instruction mnemonics match the selected CPU

#### Scenario: End address stops listing
- **WHEN** the end address falls before the last loaded byte
- **THEN** no instruction starting after the end address appears in the listing

#### Scenario: Rule-expanded output is assembler style
- **WHEN** `--spec` enables a macro match or string data block
- **THEN** the emitted macro call and data lines are RetroAssembler-compatible lines with trailing byte comments

#### Scenario: Non-code zero run uses .ds
- **WHEN** the disassembled range contains two or more consecutive `$00` bytes in memory not marked as code
- **THEN** the listing emits `\t.ds\t<length>, $00\t; ADDR: BYTES` instead of individual `.byte $00` lines while preserving round-trip bytes

### Requirement: DAI binary file disassembly
For `.dai` files whose cassette file type is binary (`$31`), CPUdis SHALL parse the cassette blocks and use the embedded start address and content as the default address range, with `-a` and `-e` overriding the embedded bounds. Malformed, truncated, checksum-invalid, or unsupported file types SHALL produce a diagnostic and non-zero exit code.

#### Scenario: Binary DAI uses embedded range
- **WHEN** a valid `.dai` binary file contains start address and content metadata
- **THEN** the listing starts at the embedded start address and ends at the embedded content end

#### Scenario: Overrides on binary DAI
- **WHEN** `-a` or `-e` is passed for a `.dai` binary file
- **THEN** the explicit option overrides the corresponding embedded bound

#### Scenario: Unsupported DAI type
- **WHEN** a `.dai` file contains an array file type (`$32`) or another unsupported type
- **THEN** CPUdis exits non-zero with a diagnostic

### Requirement: DAI BASIC source output
For `.dai` files whose cassette file type is BASIC (`$30`), CPUdis SHALL decode the tokenized program to BASIC source through the external DTcli converter and print the BASIC listing instead of a disassembly. A pure BASIC program with no `CALLM` statement SHALL produce no machine-code listing.

#### Scenario: Pure BASIC program
- **WHEN** a `.dai` BASIC file contains only BASIC statements without `CALLM`
- **THEN** the output contains the decoded BASIC source lines and no disassembly address lines

### Requirement: Hybrid BASIC and CALLM disassembly
When decoded DAI BASIC source contains `CALLM` statements, CPUdis SHALL print the BASIC listing first and then, for each `CALLM` target address, disassemble machine-code bytes starting at that address from the DAI BASIC program image mapped at `$03EC`, continuing to the program block end or to the `-e` address when provided. `CALLM` targets outside the loaded program image SHALL be reported and skipped.

#### Scenario: Hybrid CALLM program
- **WHEN** `helloworld.dai` is disassembled with `-c 8080`
- **THEN** the output contains the `CALLM #3F7` BASIC line followed by a disassembly starting at address `03F7`

#### Scenario: End address limits hybrid code
- **WHEN** `-e` is given for a hybrid `.dai` file
- **THEN** the machine-code disassembly stops at that end address

#### Scenario: Target outside program image
- **WHEN** a decoded `CALLM` address lies outside the program block range
- **THEN** CPUdis reports the target as out of range and does not decode memory for it

### Requirement: WAV conversion through external converter
For `.wav` input, CPUdis SHALL convert the WAV to a temporary `.dai` file using the external `DTcli` converter (`DTcli --convert-file=BIN <input.wav> -o <temp.dai>`) and then process the resulting `.dai` with the same DAI handling. If DTcli is missing or the conversion fails, CPUdis SHALL exit non-zero with a diagnostic. Temporary conversion files SHALL be removed after processing.

#### Scenario: WAV matches DAI output
- **WHEN** `helloworld.wav` is disassembled
- **THEN** its output matches the output produced for `helloworld.dai`

#### Scenario: Missing DTcli
- **WHEN** a `.wav` input is given and the external converter cannot be found
- **THEN** CPUdis exits non-zero with a diagnostic about the missing converter

#### Scenario: Conversion failure
- **WHEN** the WAV file is invalid or conversion fails
- **THEN** CPUdis exits non-zero with a diagnostic and does not emit a listing

### Requirement: Help output
The CPUdis CLI SHALL accept `-h` and `--help` to print a command help text on stdout and exit with code 0. Help SHALL NOT require an input file or the `-c` option, and SHALL document the available options (including `--spec`), the supported input formats, and a usage synopsis.

#### Scenario: Short help option
- **WHEN** CPUdis is invoked as `CPUdis -h`
- **THEN** it exits with code 0 and prints usage and option documentation on stdout

#### Scenario: Long help option without required arguments
- **WHEN** CPUdis is invoked as `CPUdis --help` with no input file and no `-c`
- **THEN** it exits with code 0 and prints the help text instead of reporting a missing option or input

### Requirement: Decode rule spec selection
The CPUdis CLI SHALL accept an optional `--spec <value>` option selecting a decoding-rule folder. An existing directory SHALL be used directly; otherwise CPUdis SHALL resolve `<value>` as `spec/<value>` from the current working directory, then near the executable. The folder MAY contain `SymbolTable` and `Macros` files. Without `--spec`, CPUdis SHALL emit the default RetroAssembler-format source without symbol substitution or macro expansion.

#### Scenario: Existing directory path
- **WHEN** `--spec /path/to/rules` names an existing directory containing `SymbolTable` and `Macros`
- **THEN** CPUdis loads the rules from that directory and applies them to the listing

#### Scenario: Spec name resolution
- **WHEN** `--spec DAI` is given and `spec/DAI` exists under the current directory
- **THEN** CPUdis loads the rules from `spec/DAI`

#### Scenario: No spec option
- **WHEN** `--spec` is omitted
- **THEN** CPUdis emits the default RetroAssembler-format source with `Main:` and byte comments, without symbol substitution or macro expansion

### Requirement: Symbol table substitution
CPUdis SHALL parse `SymbolTable` `NAME = VALUE` entries (`;` comments and blank lines ignored). Hex width is significant: `$00` is byte, `$0000` is word. Only word symbols replace matching 16-bit address operands and labels; byte symbols never match 16-bit operands. Raw bytes stay in trailing comments and 8-bit immediates are not replaced. Odd-width hex literals are treated as byte/word and warned on stderr. Duplicate same-value same-width entries use the first definition.

#### Scenario: Address operand replaced by symbol
- **WHEN** `SymbolTable` defines `FILLMEM = $ED54` and `$0100` contains `CD 54 ED` (`CALL $ED54`)
- **THEN** the instruction line is emitted as `\tCALL\tFILLMEM\t; 0100: CD 54 ED`

#### Scenario: Immediate operand not replaced
- **WHEN** `SymbolTable` defines a symbol at `$0041` and `$0100` contains `3E 41` (`MVI A, $41`)
- **THEN** the instruction line remains `\tMVI\tA, $41\t; 0100: 3E 41`

#### Scenario: Byte symbol does not match word operand
- **WHEN** `SymbolTable` defines `RST0_BGN = $00` and `$0100` contains `21 00 00` (`LXI H, $0000`)
- **THEN** the operand remains `$0000` and no `RST0_BGN` label/equ is emitted

#### Scenario: Odd-width symbol literal warning
- **WHEN** `SymbolTable` defines `SHORT = $1` or `LONG = $123`
- **THEN** CPUdis treats them as byte/word respectively and reports the odd hex digit width as a warning on stderr

#### Scenario: Duplicate symbol address
- **WHEN** `SymbolTable` defines two names with the same value
- **THEN** the first defined name is used in disassembled operands

#### Scenario: Comments and blank lines ignored
- **WHEN** `SymbolTable` contains `;` comments and empty lines between definitions
- **THEN** parsing succeeds and only valid `NAME = VALUE` entries are used

### Requirement: Macro definition parsing
When a spec is loaded, CPUdis SHALL parse macro definitions in the `Macros` file, each delimited by `.macro NAME(params)` and `.endmacro`. A macro body SHALL contain instruction patterns, optional `.byte <value>` items, and comment or blank lines. Parameters SHALL be declared with optional types, including `byte`, `character`, `word`, and `string`, and an untyped parameter; a parameter SHALL be usable as an operand placeholder in an instruction or as a `.byte` value.

#### Scenario: Byte macro definition
- **WHEN** `Macros` defines `.macro DAI_ROMCall5(f: byte)` with body `rst 5` and `.byte f`
- **THEN** the definition loads with one byte parameter and two pattern steps

#### Scenario: String macro definition
- **WHEN** `Macros` defines `.macro DAI_print(msgAddr: string)` with body `lxi H, msgAddr` and `call $DB32`
- **THEN** the definition loads with one string parameter and two instruction pattern steps

### Requirement: Macro sequence expansion
When a macro pattern matches, CPUdis SHALL emit a RetroAssembler-compatible `\tNAME(arg1, arg2)\t; ADDR: BYTES` call, include all consumed bytes in the comment, emit the compatible definition needed for reassembly, and advance past the matched bytes. Longest match wins; definition order breaks ties. Byte/character arguments render as values; `string` arguments render as a symbol or `Lxxxx`.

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

#### Scenario: Macro definition is available for reassembly
- **WHEN** a macro call is emitted in CPUdis output
- **THEN** the output includes the RetroAssembler-compatible macro definition needed to assemble that call back to the matched bytes

### Requirement: String macro data emission
For a `string` macro parameter, CPUdis SHALL use the symbol name or `Lxxxx` label in the macro call and at the string's original address emit a `<label>\tText_MSG("<text>")` or `<label>\tText_STR("<text>")` macro line with no preceding blank line, a trailing `; ADDR: BYTES` comment, used macro definitions, and skip those bytes as instructions.

#### Scenario: String macro call uses generated label
- **WHEN** `$0400` contains `21 19 04 CD 32 DB` and captures address `$0419` containing length byte `1` followed by `$41` (`A`), with no symbol for `$0419`
- **THEN** the macro call is emitted as `\tDAI_print(L0419)\t; 0400: 21 19 04 CD 32 DB`

#### Scenario: String data block remains at original address
- **WHEN** the disassembly range contains code before `$0419`, then length byte `01` and `A` (`41`) at `$0419`
- **THEN** the data block appears at `$0419` as `L0419\tText_STR("A")\t; 0419: 01 41` with `.macro Text_STR(message)` in the prologue, after intervening instructions and not immediately after the macro call

#### Scenario: String block follows preceding line without blank line
- **WHEN** the line immediately before a string block is data such as `\t.ds\t7, $00\t; 0412: 00 00 00 00 00 00 00`
- **THEN** the string block line (`L0419\tText_MSG("Hello world!")\t; 0419: ...`) follows directly on the next line with no blank line between them

#### Scenario: String data with CR uses Text_MSG
- **WHEN** the string data at `$0419` is `0D` followed by `Hello world!\r`
- **THEN** the block is emitted as `L0419\tText_MSG("Hello world!")\t; 0419: 0D 48 ... 0D` (final CR stripped because `Text_MSG` appends it) with `.macro Text_MSG(message)` in the prologue; non-CR-terminated strings use `Text_STR` with the whole text

#### Scenario: String label uses symbol table
- **WHEN** the captured string address has a symbol name in `SymbolTable`
- **THEN** both the macro call argument and the string macro block label use that symbol name instead of `Lxxxx`

#### Scenario: String data not disassembled
- **WHEN** the disassembly range includes the string data bytes
- **THEN** those bytes are emitted only as the string macro block and not as machine-code instructions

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

### Requirement: Self-modifying code warning and gray-zone listing
CPUdis SHALL emit the gray-zone listing and SMC comment annotations when shared analysis detects self-modifying code, without writing an SMC warning to stderr. Other stderr warnings SHALL remain unchanged. Without self-modifying code, existing stderr and listing behavior SHALL remain unchanged.

#### Scenario: miniGraph self-modifying warning
- **WHEN** CPUdis disassembles `examples/DAI/development/miniGraph.dai` with `--spec DAI`
- **THEN** stderr does not contain a self-modifying-code warning and the listing continues decoding handler code after the earlier `RET`/`JMP` regions with SMC comment annotations

#### Scenario: miniGraph gray zero run
- **WHEN** the self-modifying `miniGraph.dai` listing reaches the zero run after the last handler
- **THEN** the zero run is emitted as `.ds 8, $00` with its byte comment instead of eight `NOP` instructions

#### Scenario: Other stderr warnings remain
- **WHEN** a non-SMC warning such as out-of-range string data occurs
- **THEN** CPUdis still reports that warning on stderr

#### Scenario: Non-self-modifying listing unchanged
- **WHEN** CPUdis disassembles a program with no store into decoded code
- **THEN** no self-modifying warning appears on stderr and the existing terminator-aware listing is unchanged

### Requirement: Optional entry point list
The CPUdis CLI SHALL accept an optional repeatable `--entry <addr[,addr...]>` option supplying additional 16-bit code entry points alongside the effective start address. Values SHALL accept the same address syntax as `-a`/`-e`; malformed, out-of-range, or unloaded entries SHALL report a stderr diagnostic and exit non-zero before producing a listing. Help SHALL document the option. Without `--entry`, output SHALL remain unchanged.

#### Scenario: Single additional entry root
- **WHEN** `$0100` ends with `RET`, `$0101..$0103` are zero data, and `$0104` contains `3E 41 76` (`MVI A, $41; HLT`), disassembling with `-a 0100 -e 0106 --entry 0104`
- **THEN** `$0101..$0103` are emitted as `.ds 3, $00` data and `$0104` is decoded as code with a label and `MVI A, $41`

#### Scenario: Comma-separated and repeated entries
- **WHEN** `--entry 0104,0108 --entry 010A` is passed
- **THEN** `$0104`, `$0108`, and `$010A` are all used as code roots, with duplicate addresses deduplicated

#### Scenario: Invalid entry address
- **WHEN** `--entry xyz` is passed
- **THEN** CPUdis exits non-zero with a diagnostic on stderr and produces no listing

#### Scenario: Entry outside range or unloaded
- **WHEN** an entry address is outside the effective start/end range or is not loaded in the image
- **THEN** CPUdis exits non-zero with a diagnostic on stderr before producing partial output

#### Scenario: Hybrid DAI sections use extra entries
- **WHEN** a hybrid DAI program has `CALLM` sections and `--entry` supplies addresses within a section's range
- **THEN** those addresses are additional code roots in the section disassembly

#### Scenario: Help documents entry option
- **WHEN** CPUdis is invoked with `-h` or `--help`
- **THEN** the help text documents `--entry <addr[,addr...]>`

### Requirement: Post-terminator data listing
CPUdis listings SHALL show non-code data after unconditional return and jump terminators using `.byte` for non-zero or isolated bytes and `.ds <length>, $00` for zero runs of 2 or more. Conditional returns SHALL fall through to following instructions; referenced code targets after terminators SHALL be decoded as code.

#### Scenario: Padding after DAI_Exit becomes data
- **WHEN** `helloworld.dai` is disassembled with `--spec DAI` and the bytes after `DAI_Exit($0000)` are unreferenced zero padding
- **THEN** the listing emits `.ds 7, $00` for that padding instead of a block of `NOP` instructions

#### Scenario: Conditional return continues listing
- **WHEN** `RZ`, `RC`, or another conditional return is followed by a valid instruction
- **THEN** CPUdis decodes and lists the following instruction instead of emitting it as `.byte`/`.ds` data

#### Scenario: Non-zero post-terminator data
- **WHEN** unreferenced non-zero bytes follow an unconditional `RET` or `JMP`
- **THEN** they are emitted as `.byte` data lines rather than decoded instructions

#### Scenario: Jump target after terminator stays code
- **WHEN** a decoded instruction references an address located after an unconditional return or jump terminator
- **THEN** CPUdis decodes instructions at that referenced address while leaving unreferenced gaps as data

### Requirement: Grouped byte data listing
When CPUdis emits more than 4 consecutive non-code bytes as `.byte` directives, it SHALL group them into lines of up to 8 comma-separated `$XX` values with a combined `; ADDR: BYTES` comment per line; runs of 4 or fewer SHALL keep one byte per `.byte` line, and zero runs of 2 or more SHALL remain `.ds <length>, $00`.

#### Scenario: Grouped data listing
- **WHEN** CPUdis emits 10 consecutive non-code data bytes
- **THEN** the listing contains a `.byte` line with 8 comma-separated values and a second `.byte` line with the remaining 2 values

#### Scenario: Grouped data round-trip
- **WHEN** the grouped CLI listing is assembled with RetroAssembler
- **THEN** the resulting bytes equal the original data bytes

### Requirement: Self-modifying code comment annotations in CLI listings
CPUdis listings SHALL include the shared self-modifying-code comment annotations directly before the modifying instruction and before the modified instruction, while emitting the gray-zone listing. Listings without self-modifying code SHALL contain no such comment annotations and no SMC stderr warning.

#### Scenario: miniGraph comments before modifier and modified call
- **WHEN** CPUdis disassembles `examples/DAI/development/miniGraph.dai` with `--spec DAI`
- **THEN** comments containing `self-modifying code` appear before the `STA $0474` instruction at `$046B` and before the `CALL` instruction at `$0473` whose operand is modified

#### Scenario: miniGraph comments for later modifier and earlier target
- **WHEN** the listing includes `GraphMoveTo` writing `$047F` after the `MVI L,$00` instruction at `$047E`
- **THEN** comment annotations appear before both `$047E` and the modifying store `$04D2`

#### Scenario: No stderr SMC warning
- **WHEN** CPUdis disassembles a self-modifying program
- **THEN** stderr contains no `self-modifying code` warning and CPUdis exits successfully

#### Scenario: Non-SMC listing unchanged
- **WHEN** CPUdis disassembles a program without self-modifying stores
- **THEN** no self-modifying comments are added and existing output is unchanged

### Requirement: Code macro entry points in listings
CPUdis SHALL handle `code` macro parameters using the shared rules: an in-range code argument SHALL become an additional entry point decoded and labelled in the listing, while an out-of-range argument SHALL remain numeric and be ignored as a code root without warning. Existing non-code-macro listings SHALL remain unchanged.

#### Scenario: In-range code macro target listed
- **WHEN** CPUdis disassembles a range with a matched `.macro SET_HANDLER(addr: code)` whose target is inside the range and valid
- **THEN** the listing decodes the target as code and the macro call references its label

#### Scenario: Out-of-range code macro target
- **WHEN** the matched code macro target lies outside the selected start/end range or loaded memory
- **THEN** CPUdis exits successfully without a warning and the call keeps `$XXXX`

#### Scenario: Existing macro listings unchanged
- **WHEN** CPUdis uses byte/character/word/string macro parameters
- **THEN** their parsing, matching, formatting, and entry-point behavior remain unchanged
