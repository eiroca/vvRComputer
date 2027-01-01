# disassembly-library Specification

## Purpose

Provides shared, LCL-free disassembly analysis and RetroAssembler-syntax rendering used by CPUdis and vvComputer, including code/data reference analysis, symbols, macros, string data, and byte-exact round-trip reassembly.

## Requirements

### Requirement: Shared disassembly analysis
The shared library SHALL expose one analysis pipeline for a CPU model, memory reader, address range, and optional decode rules. For identical inputs, every caller SHALL receive the same instructions, labels, memory reference map, macro matches, and string data.

#### Scenario: CPUdis and vvComputer share analysis
- **WHEN** CPUdis and vvComputer analyze the same CPU, memory bytes, address range, and rules
- **THEN** both receive identical instruction lists, reference classifications, and rendered source

#### Scenario: Code and data references are classified
- **WHEN** disassembly encounters an entry point, a branch or call target, and a data reference target
- **THEN** the analysis marks code ranges and entry/code/data reference targets for the renderer

### Requirement: RetroAssembler source output
The renderer SHALL emit RetroAssembler-compatible source with `.target`, `.format`, and `.org` directives, labels, RetroAssembler instruction syntax, data directives/macros, and `;` comments. Instruction, macro, and string data lines SHALL retain `; ADDR: BYTES` trace comments, and instructions without operands SHALL place two tabs between the mnemonic and the comment.

#### Scenario: 8080 source output
- **WHEN** bytes `3E 41 76` are rendered for 8080 at `$0100` with the default `bin` format
- **THEN** the output contains `.target "8080"`, `.format "bin"`, `.org $0100`, a `Main:` label, and instruction lines for `MVI A, $41` and `HLT`

#### Scenario: No-operand instruction spacing
- **WHEN** bytes `17` (`RAL`) are rendered at `$052F`
- **THEN** the line is `\tRAL\t\t; 052F: 17` with two tabs between mnemonic and comment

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

### Requirement: Self-modifying code detection and gray zones
The shared analysis SHALL detect decoded direct stores into bytes covered by decoded code and activate self-modifying-code mode without emitting an SMC warning into the warnings collector. When detected, it SHALL continue past unconditional terminators, mark post-terminator regions as gray zones, and render gray-zone zero runs of two or more bytes as `.ds <length>, $00` rather than `NOP`, while decoding other instructions.

#### Scenario: Direct write into decoded code warns
- **WHEN** decoded code contains a direct store (`STA`, `SHLD`, `STX`, `STY`, `STZ`, or equivalent absolute/zero-page store) whose target address lies inside decoded instruction or macro bytes
- **THEN** the analysis sets self-modifying-code mode and records write relationships without adding a self-modifying warning to the warnings collector; the listing comments carry the warning

#### Scenario: Direct write to ordinary data does not warn
- **WHEN** a decoded store writes to an address that is not part of decoded code, such as a data variable
- **THEN** no self-modifying-code mode or warning is activated and normal terminator behavior applies

#### Scenario: Self-modifying code continues after terminator
- **WHEN** self-modifying code is detected and code bytes follow a `RET`, `RTS`, `RTI`, `JMP`, or `PCHL` (including a macro ending in one)
- **THEN** analysis continues linear decoding into those gray-zone bytes instead of rendering them all as data

#### Scenario: Gray-zone zero runs use .ds
- **WHEN** gray-zone traversal reaches a run of two or more zero bytes at an instruction boundary
- **THEN** the run is left as non-code data and rendered as `.ds <length>, $00` with its `; ADDR: BYTES` comment, not as `NOP` instructions

#### Scenario: Non-zero gray-zone code still decodes
- **WHEN** gray-zone traversal reaches non-zero valid instruction bytes
- **THEN** those bytes are decoded normally as instructions with labels and references, while zero operands inside decoded instructions remain part of those instructions

#### Scenario: Non-self-modifying output unchanged
- **WHEN** no self-modifying-code write is detected
- **THEN** terminator behavior is unchanged (fallthrough stops after unconditional returns/jumps), no warning is emitted, and existing `.byte`/`.ds` data handling and round-trip output are preserved

#### Scenario: Self-modifying output round-trips
- **WHEN** rendered source for a self-modifying program is assembled with RetroAssembler
- **THEN** the assembled bytes equal the original disassembled range byte-for-byte

### Requirement: Zero-run data emission
The renderer SHALL collapse runs of two or more consecutive `$00` bytes in memory areas not marked as code into a single RetroAssembler `.ds <length>, $00` directive, with the standard `; ADDR: BYTES` trace comment. Code-marked bytes, string blocks, and macro spans SHALL NOT be collapsed; isolated zero bytes SHALL remain `.byte $00`.

#### Scenario: Non-code zero run becomes .ds
- **WHEN** a non-code loaded memory area contains two or more consecutive `$00` bytes between rendered items
- **THEN** the renderer emits one `\t.ds\t<length>, $00\t; ADDR: BYTES` line instead of individual `.byte $00` lines

#### Scenario: Isolated zero stays .byte
- **WHEN** a non-code region contains a single `$00` byte followed by a non-zero byte or an item boundary
- **THEN** the single zero is emitted as `.byte $00` and not as `.ds 1`

#### Scenario: Zero run is bounded by non-zero data
- **WHEN** non-code data contains `$00 $01 $00 $00`
- **THEN** the bytes are emitted as `.byte $00`, `.byte $01`, and `.ds 2`

#### Scenario: Code-marked zero bytes are not collapsed
- **WHEN** a decoded instruction byte is `$00`, such as a `NOP` in 8080 code
- **THEN** it remains an instruction line and is not replaced by `.ds`

#### Scenario: Zero-run output reassembles
- **WHEN** rendered source containing `.ds <length>, $00` is assembled with RetroAssembler
- **THEN** the assembled bytes contain the original zero bytes and match the original range byte-for-byte

### Requirement: Additional code roots
The shared analysis API SHALL accept optional additional code entry addresses besides the start address. Each root SHALL seed decoding within the requested range even without a branch or call reference, while bytes not covered by any decoded instruction, macro, or string block SHALL remain non-code data. In-range roots SHALL receive labels using the symbol table when available, otherwise generated `Lxxxx` labels.

#### Scenario: Additional root decodes unreferenced code
- **WHEN** the requested range starts in code ending with a terminator, followed by data and another code sequence at an extra root address
- **THEN** the analysis decodes the code at the extra root and leaves the intervening bytes as non-code data

#### Scenario: Additional root gets a label
- **WHEN** an extra root points to an in-range instruction start
- **THEN** the rendered listing labels that address (symbol name or `Lxxxx`) and decodes instructions from it

#### Scenario: Multiple roots are deterministic
- **WHEN** multiple additional roots are supplied in different orders
- **THEN** the rendered listing is identical and ordered by ascending address

#### Scenario: No additional roots
- **WHEN** the additional-root list is empty
- **THEN** analysis behaves exactly as with only the existing start address

### Requirement: Terminator-aware code flow
The shared disassembly analysis SHALL NOT fall through only after unconditional return instructions (`RET`, `RTS`, `RTI`) and unconditional jumps (`JMP`, `PCHL`). Conditional returns (`RZ`, `RNZ`, `RC`, `RNC`, `RP`, `RM`, `RPE`, `RPO`) SHALL continue linear fallthrough like ordinary instructions. Bytes following a terminator SHALL be non-code data unless referenced as a code target.

#### Scenario: Data after unconditional return
- **WHEN** a disassembled function ends with `RET`, `RTS`, or `RTI` and the following loaded bytes are not referenced
- **THEN** those following bytes are emitted as data (`.byte` or `.ds <length>, $00` for zero runs) and are not decoded as instructions

#### Scenario: Conditional return falls through
- **WHEN** a decoded `RZ`, `RNZ`, `RC`, `RNC`, `RP`, `RM`, `RPE`, or `RPO` is followed by another valid instruction
- **THEN** disassembly continues linearly at the following instruction instead of treating it as data

#### Scenario: Data after unconditional jump
- **WHEN** an unconditional `JMP` or `PCHL` is decoded and the following bytes are not referenced
- **THEN** decoding does not fall through into those bytes and they are rendered as data

#### Scenario: Referenced target after terminator
- **WHEN** another decoded instruction has a branch, call, or jump target at an address following a terminator
- **THEN** that target address is decoded as code and surrounding unreferenced bytes remain data

#### Scenario: Macro ending in return
- **WHEN** a matched macro's final body instruction is an unconditional return or unconditional jump
- **THEN** decoding after the macro call treats following bytes as data unless referenced as a code target; a macro ending in a conditional return SHALL fall through

#### Scenario: Non-terminator fallthrough
- **WHEN** a `CALL`, conditional branch, or ordinary instruction is decoded
- **THEN** decoding continues linearly to the following instruction and, for branch/call targets, also decodes referenced in-range targets

#### Scenario: Post-terminator data round-trips
- **WHEN** rendered source containing data after a return or jump is assembled with RetroAssembler
- **THEN** the assembled bytes equal the original range byte-for-byte

### Requirement: Grouped byte data
When rendering a contiguous run of more than 4 non-code bytes as `.byte` directives, the renderer SHALL group them into lines of up to 8 comma-separated `$XX` values with a combined `; ADDR: BYTES` comment per line, preserving byte order and round-trip output. Runs of 4 or fewer bytes SHALL keep one byte per `.byte` line; zero runs of 2 or more SHALL continue to use `.ds <length>, $00`.

#### Scenario: Five to eight bytes grouped
- **WHEN** 5..8 consecutive non-code bytes are emitted as `.byte` data
- **THEN** they are emitted as one `.byte` line with comma-separated values in address order and a combined byte comment

#### Scenario: More than eight bytes split into groups
- **WHEN** 9 or more consecutive non-code bytes are emitted as `.byte` data
- **THEN** they are emitted as `.byte` lines of up to 8 values each, with the remainder on the final line

#### Scenario: Short runs unchanged
- **WHEN** 1..4 consecutive non-code bytes are emitted as `.byte` data
- **THEN** they remain one `.byte` value per line as before

#### Scenario: Grouped byte data round-trips
- **WHEN** source containing grouped `.byte` lines is assembled with RetroAssembler
- **THEN** the assembled bytes match the original data sequence byte-for-byte

### Requirement: Self-modifying code comment annotations
When self-modifying code is detected, the renderer SHALL emit standalone `;` comment lines immediately before each instruction that modifies code and before each rendered item whose bytes are modified. Each comment line SHALL contain `self-modifying code` and the counterpart address(es); comment emission SHALL be deterministic, deduplicated, and shall not alter generated bytes or non-SMC output.

#### Scenario: Comment before modifying instruction
- **WHEN** instruction `$0100` (`STA $0101`) writes into decoded code at `$0101`
- **THEN** the listing contains a comment line immediately before the `$0100` instruction line naming `self-modifying code` and target `$0101`

#### Scenario: Comment before modified instruction
- **WHEN** an instruction's bytes are the target of a decoded modifying store
- **THEN** the listing contains a comment line immediately before that modified instruction line naming `self-modifying code` and the modifying instruction address

#### Scenario: Modifier after modified instruction
- **WHEN** the modifying store has a higher address than the instruction whose code bytes it modifies
- **THEN** both the modifier and the earlier modified instruction still receive their comment lines in the output

#### Scenario: Multiple writes are aggregated deterministically
- **WHEN** several stores modify the same instruction or one store modifies several bytes of the same instruction
- **THEN** the emitted comments are deduplicated and sorted by address and remain reproducible for identical input

#### Scenario: Comments preserve round-trip output
- **WHEN** rendered SMC source containing comment annotations is assembled with RetroAssembler
- **THEN** the assembled bytes equal the original range byte-for-byte and comments do not change the listing's instruction/data bytes

#### Scenario: Non-SMC output has no annotations
- **WHEN** no self-modifying store is detected
- **THEN** no self-modifying comment lines are emitted

### Requirement: Code macro parameter type
The `Macros` parser SHALL accept the `code` parameter type. A `code` parameter SHALL match a 16-bit address operand in a three-byte instruction pattern and SHALL be rejected in `.byte` steps with a malformed-rule error. Macro call formatting SHALL render an in-range code target with its label (symbol name or generated `Lxxxx`) and an out-of-range target as `$XXXX`.

#### Scenario: Code parameter accepted
- **WHEN** `Macros` defines `.macro SET_HANDLER(addr: code)` with body `lxi H, addr` and `shld $0070`
- **THEN** the macro loads and matches `LXI H, $0108`

#### Scenario: Code parameter rejected in .byte
- **WHEN** a macro declares a `code` parameter and uses it in a `.byte` step
- **THEN** rule loading fails with a malformed-rule error before producing output

#### Scenario: In-range code argument uses label
- **WHEN** a matched code macro argument points to an in-range decoded code address
- **THEN** the macro call uses that target's symbol or generated `Lxxxx` label

#### Scenario: Out-of-range code argument stays numeric
- **WHEN** a matched code macro argument points outside the requested range
- **THEN** the macro call renders `$XXXX` for that argument and produces no error

### Requirement: Code macro entry points
When a reached macro match contains a `code` parameter whose value lies within the requested disassembly range and valid loaded memory, the analysis SHALL add that target address to its additional code roots and decode instructions from it, even after a terminator or in an SMC/hybrid section. Out-of-range or unloaded code arguments SHALL NOT be added as roots and SHALL NOT emit warnings.

#### Scenario: In-range code macro target is decoded
- **WHEN** a macro call at `$0100` has a `code` argument `$0108` inside the requested range and the bytes at `$0108` are valid instructions
- **THEN** the listing decodes and labels `$0108` as code even if it follows a `RET`/`JMP` or data bytes

#### Scenario: Out-of-range code target ignored
- **WHEN** the code argument points outside `[start,end]` or unloaded memory
- **THEN** no code root is added, no warning is emitted, and the listing stops at the normal range/memory boundary

#### Scenario: Multiple code parameters
- **WHEN** a reached macro has two `code` parameters with in-range targets
- **THEN** both target addresses become code roots and are decoded with labels

#### Scenario: Code macro roots round-trip
- **WHEN** rendered source containing a code macro call and decoded target is assembled with RetroAssembler
- **THEN** the assembled bytes equal the original range byte-for-byte
