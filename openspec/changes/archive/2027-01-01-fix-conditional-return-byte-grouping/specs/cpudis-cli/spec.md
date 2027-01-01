# Spec Delta

## MODIFIED Requirements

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

## ADDED Requirements

### Requirement: Grouped byte data listing
When CPUdis emits more than 4 consecutive non-code bytes as `.byte` directives, it SHALL group them into lines of up to 8 comma-separated `$XX` values with a combined `; ADDR: BYTES` comment per line; runs of 4 or fewer SHALL keep one byte per `.byte` line, and zero runs of 2 or more SHALL remain `.ds <length>, $00`.

#### Scenario: Grouped data listing
- **WHEN** CPUdis emits 10 consecutive non-code data bytes
- **THEN** the listing contains a `.byte` line with 8 comma-separated values and a second `.byte` line with the remaining 2 values

#### Scenario: Grouped data round-trip
- **WHEN** the grouped CLI listing is assembled with RetroAssembler
- **THEN** the resulting bytes equal the original data bytes
