# Spec Delta

## ADDED Requirements

### Requirement: Terminator-aware code flow
The shared disassembly analysis SHALL NOT fall through after return instructions or unconditional jump instructions. Bytes following a terminator SHALL be treated as non-code data unless another decoded instruction references that address as a code target; referenced targets SHALL be decoded as code even when located after a terminator. Calls and conditional branches SHALL continue fallthrough and contribute their code targets as decode roots.

#### Scenario: Data after return
- **WHEN** a disassembled function ends with `RET` or `RZ` and the following loaded bytes are not referenced by any decoded instruction
- **THEN** those following bytes are emitted as data (`.byte` or `.ds <length>, $00` for zero runs) and are not decoded as instructions

#### Scenario: Data after unconditional jump
- **WHEN** an unconditional `JMP` is decoded and the following bytes are not referenced by any decoded instruction
- **THEN** decoding does not fall through into those bytes and they are rendered as data

#### Scenario: Referenced target after terminator
- **WHEN** another decoded instruction has a branch, call, or jump target at an address following a terminator
- **THEN** that target address is decoded as code and the surrounding unreferenced bytes remain data

#### Scenario: Macro ending in return
- **WHEN** a matched macro's final body instruction is a return or unconditional jump terminator
- **THEN** decoding after the macro call treats the following bytes as data unless they are referenced as a code target

#### Scenario: Non-terminator fallthrough
- **WHEN** a `CALL`, conditional branch, or ordinary instruction is decoded
- **THEN** decoding continues linearly to the following instruction and, for branch/call targets, also decodes referenced in-range targets

#### Scenario: Post-terminator data round-trips
- **WHEN** rendered source containing data after a return or jump is assembled with RetroAssembler
- **THEN** the assembled bytes equal the original range byte-for-byte
