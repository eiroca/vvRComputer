# Spec Delta

## MODIFIED Requirements

### Requirement: Self-modifying code warning and gray-zone listing
CPUdis SHALL emit the gray-zone listing and SMC comment annotations when shared analysis detects self-modifying code, without writing an SMC warning to stderr. Other stderr warnings SHALL remain unchanged. Without self-modifying code, existing stderr and listing behavior SHALL remain unchanged.

#### Scenario: miniGraph self-modifying warning
- **WHEN** CPUdis disassembles `examples/DAI/development/miniGraph.dai` with `--spec DAI`
- **THEN** stderr does not contain a self-modifying-code warning and the listing continues decoding handler code after the earlier `RET`/`JMP` regions with SMC comment annotations

#### Scenario: miniGraph gray zero run
- **WHEN** the self-modifying `miniGraph.dai` listing reaches the zero run after the last handler
- **THEN** the zero run is emitted as `.ds 8, $00` with its byte comment instead of eight `NOP` instructions

#### Scenario: Other stderr warnings remain
- **WHEN** a non-SMC warning such as out-of-range string data occurs
- **THEN** CPUdis still reports that warning on stderr

#### Scenario: Non-self-modifying listing unchanged
- **WHEN** CPUdis disassembles a program with no store into decoded code
- **THEN** no self-modifying warning appears on stderr and the existing terminator-aware listing is unchanged

## ADDED Requirements

### Requirement: Self-modifying code comment annotations in CLI listings
CPUdis listings SHALL include the shared self-modifying-code comment annotations directly before the modifying instruction and before the modified instruction, while emitting the gray-zone listing. Listings without self-modifying code SHALL contain no such comment annotations and no SMC stderr warning.

#### Scenario: miniGraph comments before modifier and modified call
- **WHEN** CPUdis disassembles `examples/DAI/development/miniGraph.dai` with `--spec DAI`
- **THEN** comments containing `self-modifying code` appear before the `STA $0474` instruction at `$046B` and before the `CALL` instruction at `$0473` whose operand is modified

#### Scenario: miniGraph comments for later modifier and earlier target
- **WHEN** the listing includes `GraphMoveTo` writing `$047F` after the `MVI L,$00` instruction at `$047E`
- **THEN** comment annotations appear before both `$047E` and the modifying store `$04D2`

#### Scenario: No stderr SMC warning
- **WHEN** CPUdis disassembles a self-modifying program
- **THEN** stderr contains no `self-modifying code` warning and CPUdis exits successfully

#### Scenario: Non-SMC listing unchanged
- **WHEN** CPUdis disassembles a program without self-modifying stores
- **THEN** no self-modifying comments are added and existing output is unchanged
