# Spec Delta

## ADDED Requirements

### Requirement: Post-terminator data listing
CPUdis listings SHALL show non-code data after return and unconditional jump terminators using the existing data representation: `.byte` for non-zero or isolated bytes and `.ds <length>, $00` for runs of two or more zero bytes. Addresses referenced as code targets by decoded instructions SHALL remain decoded as instructions.

#### Scenario: Padding after DAI_Exit becomes data
- **WHEN** `helloworld.dai` is disassembled with `--spec DAI` and the bytes after `DAI_Exit($0000)` are unreferenced zero padding
- **THEN** the listing emits `.ds 7, $00` for that padding instead of a block of `NOP` instructions

#### Scenario: Non-zero post-terminator data
- **WHEN** unreferenced non-zero bytes follow a `RET` or `JMP`
- **THEN** they are emitted as `.byte` data lines rather than decoded instructions

#### Scenario: Jump target after terminator stays code
- **WHEN** a decoded instruction references an address located after a return or jump terminator
- **THEN** CPUdis decodes instructions at that referenced address while leaving unreferenced gaps as data
