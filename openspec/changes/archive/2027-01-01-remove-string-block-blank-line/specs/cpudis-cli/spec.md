# Spec Delta

## MODIFIED Requirements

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
