# Spec Delta

## Purpose

Provides shared, LCL-free disassembly analysis and RetroAssembler-syntax rendering used by CPUdis and vvComputer, including code/data reference analysis, symbols, macros, string data, and byte-exact round-trip reassembly.

## ADDED Requirements

### Requirement: Shared disassembly analysis
The shared library SHALL expose one analysis pipeline for a CPU model, memory reader, address range, and optional decode rules. For identical inputs, every caller SHALL receive the same instructions, labels, memory reference map, macro matches, and string data.

#### Scenario: CPUdis and vvComputer share analysis
- **WHEN** CPUdis and vvComputer analyze the same CPU, memory bytes, address range, and rules
- **THEN** both receive identical instruction lists, reference classifications, and rendered source

#### Scenario: Code and data references are classified
- **WHEN** disassembly encounters an entry point, a branch or call target, and a data reference target
- **THEN** the analysis marks code ranges and entry/code/data reference targets for the renderer

### Requirement: RetroAssembler source output
The renderer SHALL emit RetroAssembler-compatible source with `.target`, `.format`, and `.org` directives, labels, RetroAssembler instruction syntax, data directives/macros, and `;` comments. Instruction, macro, and string data lines SHALL retain `; ADDR: BYTES` trace comments.

#### Scenario: 8080 source output
- **WHEN** bytes `3E 41 76` are rendered for 8080 at `$0100` with the default `bin` format
- **THEN** the output contains `.target "8080"`, `.format "bin"`, `.org $0100`, a `Main:` label, and instruction lines for `MVI A, $41` and `HLT`

#### Scenario: CPU-specific addressing syntax
- **WHEN** the same memory is rendered for 6502
- **THEN** the output uses 6502 mnemonics and RetroAssembler addressing syntax valid for `.target "6502"`

#### Scenario: Output is deterministic
- **WHEN** the same analysis input is rendered repeatedly
- **THEN** the resulting source is identical each time

### Requirement: Round-trip reassembly
Assembling rendered machine-code source with RetroAssembler SHALL reproduce the original byte sequence of the disassembled range exactly. When `.format` is `prg` or `sbin`, the corresponding load header SHALL be reproduced with the payload.

#### Scenario: Raw 8080 round-trip
- **WHEN** rendered source for an 8080 byte range is assembled with RetroAssembler using `.format "bin"`
- **THEN** the assembled bytes equal the original disassembled bytes byte-for-byte

#### Scenario: DAI program round-trip
- **WHEN** a machine-code range from a DAI-software program such as `helloworld` is rendered and assembled with RetroAssembler
- **THEN** the assembled bytes equal the original machine-code bytes byte-for-byte

#### Scenario: Header format round-trip
- **WHEN** a `.prg` or `.sbin` range is rendered with the matching `.format` directive and assembled
- **THEN** the load address and payload match the original format

### Requirement: Source-fidelity labels and symbols
The renderer SHALL label the entry point `Main:` and use symbol-table names by declared width: `$0000` is word, `$00` is byte. Only word symbols match 16-bit operands and labels. In-range targets SHALL be labeled with valid RetroAssembler identifiers; external addresses SHALL be defined with `.equ`.

#### Scenario: Symbol operand and label
- **WHEN** the symbol table defines `FILLMEM = $ED54` and `$ED54` is a disassembled target
- **THEN** the call operand and corresponding label use `FILLMEM`

#### Scenario: External symbol definition
- **WHEN** an instruction references `$DB32` and the symbol table defines `R0PRINT = $DB32` outside the disassembled range
- **THEN** the output uses `R0PRINT` and emits `R0PRINT .equ $DB32`

#### Scenario: Byte symbol does not match word operand
- **WHEN** the symbol table defines `RST0_BGN = $00` and the instruction operand is 16-bit `$0000`
- **THEN** `RST0_BGN` is not used and the operand remains `$0000`

#### Scenario: Odd-width symbol literal warning
- **WHEN** the symbol table defines `$1` or `$123`
- **THEN** they are treated as byte/word respectively and a width warning is reported

#### Scenario: Reference labels
- **WHEN** a branch or data instruction references another address inside the range
- **THEN** the output labels that target with a valid RetroAssembler identifier and uses it in the operand

### Requirement: Macro and string emission
Matched macro sequences SHALL render as RetroAssembler macro calls with trace comments, and the output SHALL be self-contained by emitting the RetroAssembler-compatible definitions of referenced macros. Length-prefixed string data SHALL be emitted as a `Text_MSG` or `Text_STR` macro call at the string's original address, SHALL skip decoding those bytes as instructions, and SHALL escape text using syntax accepted by RetroAssembler.

#### Scenario: Macro call reassembles
- **WHEN** `DAI_ROMCall5($18)` matches bytes `EF 18`
- **THEN** the output emits the macro call, its `; ADDR: BYTES` comment, and a compatible macro definition, and reassembles to `EF 18`

#### Scenario: String data remains at original address
- **WHEN** a `string` macro captures address `$0419` containing a length-prefixed string
- **THEN** the macro call uses the same label and the `Text_MSG`/`Text_STR` call appears at `$0419`, with the used string macro definitions emitted, and is not decoded as instructions

#### Scenario: Text_MSG and Text_STR selection
- **WHEN** the captured text ends with `\r` versus any other text
- **THEN** the output uses `Text_MSG` (stripping the final CR from the argument) for CR-terminated text and `Text_STR` otherwise, and both reassemble to the original length byte and text

#### Scenario: Out-of-range string data
- **WHEN** a `string` macro captures an address or length outside the loaded/valid memory
- **THEN** the analysis reports a diagnostic and emits no data block for it

### Requirement: Valid memory and error boundaries
Analysis SHALL decode only valid or loaded addresses within the inclusive requested range and SHALL stop at the range or memory boundary. Malformed rule input SHALL fail before producing partial rendered output.

#### Scenario: Unloaded boundary stops analysis
- **WHEN** disassembly reaches an unloaded or invalid byte after valid instructions
- **THEN** no instruction or data line is emitted for that invalid address

#### Scenario: Malformed rules fail early
- **WHEN** a macro or symbol rule cannot be parsed
- **THEN** the caller receives a diagnostic and no partial source output
