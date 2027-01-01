# Spec Delta

## MODIFIED Requirements

### Requirement: Disassembly listing format
For machine-code input, CPUdis SHALL emit RetroAssembler-compatible source with `.target`, `.format`, and `.org` directives, a `Main:` entry label, and instructions in CPU-specific RetroAssembler syntax with `; ADDR: BYTES` comments. Macro/string lines SHALL keep byte comments, string blocks SHALL stay at their original address, and disassembly SHALL stop at the end address and decode only loaded addresses.

#### Scenario: 8080 listing
- **WHEN** bytes `3E 41 76` are disassembled at `$0100` with `-c 8080`
- **THEN** the listing contains `.target "8080"`, `.format "bin"`, `.org $0100`, `Main:`, `\tMVI\tA, $41\t; 0100: 3E 41`, and `\tHLT\t; 0102: 76`

#### Scenario: CPU selection changes decoding
- **WHEN** the same bytes are disassembled with `-c 8080` and with `-c 6502`
- **THEN** the `.target` directive and instruction mnemonics match the selected CPU

#### Scenario: End address stops listing
- **WHEN** the end address falls before the last loaded byte
- **THEN** no instruction starting after the end address appears in the listing

#### Scenario: Rule-expanded output is assembler style
- **WHEN** `--spec` enables a macro match or string data block
- **THEN** the emitted macro call and data lines are RetroAssembler-compatible lines with trailing byte comments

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
For a `string` macro parameter, CPUdis SHALL treat the captured address as a byte-length-prefixed string and use the symbol name or `Lxxxx` label in both macro call and data block. At the string's original address CPUdis SHALL emit a blank line and a `<label>\tText_MSG("<text>")` call when the text ends with `\r` (CR stripped from the argument) or `<label>\tText_STR("<text>")` otherwise, with a trailing `; ADDR: BYTES` comment for all string bytes, emit the used `Text_MSG`/`Text_STR` macro definitions, and skip those bytes as instructions.

#### Scenario: String macro call uses generated label
- **WHEN** `$0400` contains `21 19 04 CD 32 DB` and captures address `$0419` containing length byte `1` followed by `$41` (`A`), with no symbol for `$0419`
- **THEN** the macro call is emitted as `\tDAI_print(L0419)\t; 0400: 21 19 04 CD 32 DB`

#### Scenario: String data block remains at original address
- **WHEN** the disassembly range contains code before `$0419`, then length byte `01` and `A` (`41`) at `$0419`
- **THEN** the data block appears at `$0419` as `L0419\tText_STR("A")\t; 0419: 01 41` with `.macro Text_STR(message)` in the prologue, after intervening instructions and not immediately after the macro call

#### Scenario: String data with CR uses Text_MSG
- **WHEN** the string data at `$0419` is `0D` followed by `Hello world!\r`
- **THEN** the block is emitted as `L0419\tText_MSG("Hello world!")\t; 0419: 0D 48 ... 0D` with `.macro Text_MSG(message)` in the prologue

#### Scenario: String label uses symbol table
- **WHEN** the captured string address has a symbol name in `SymbolTable`
- **THEN** both the macro call argument and the string macro block label use that symbol name instead of `Lxxxx`

#### Scenario: String data not disassembled
- **WHEN** the disassembly range includes the string data bytes
- **THEN** those bytes are emitted only as the string macro block and not as machine-code instructions

#### Scenario: Out-of-range string data
- **WHEN** a `string` macro parameter captures an address or length that is not fully loaded in the image
- **THEN** CPUdis reports a diagnostic on stderr and emits no data block for it
