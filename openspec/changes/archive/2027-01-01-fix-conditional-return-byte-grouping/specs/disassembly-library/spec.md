# Spec Delta

## MODIFIED Requirements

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

## ADDED Requirements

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
