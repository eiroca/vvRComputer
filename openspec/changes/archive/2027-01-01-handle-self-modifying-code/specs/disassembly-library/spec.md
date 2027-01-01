# Spec Delta

## ADDED Requirements

### Requirement: Self-modifying code detection and gray zones
The shared analysis SHALL detect decoded direct stores into bytes covered by decoded code and report a self-modifying-code warning. When detected, it SHALL continue past unconditional terminators, mark post-terminator regions as gray zones, and render gray-zone zero runs of two or more bytes as `.ds <length>, $00` rather than `NOP`, while decoding other instructions.

#### Scenario: Direct write into decoded code warns
- **WHEN** decoded code contains a direct store (`STA`, `SHLD`, `STX`, `STY`, `STZ`, or equivalent absolute/zero-page store) whose target address lies inside decoded instruction or macro bytes
- **THEN** the analysis sets self-modifying-code mode and adds a warning containing `self-modifying code` to the warnings collector

#### Scenario: Direct write to ordinary data does not warn
- **WHEN** a decoded store writes to an address that is not part of decoded code, such as a data variable
- **THEN** no self-modifying-code warning is emitted and normal terminator behavior applies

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
