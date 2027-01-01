# Spec Delta

## ADDED Requirements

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
