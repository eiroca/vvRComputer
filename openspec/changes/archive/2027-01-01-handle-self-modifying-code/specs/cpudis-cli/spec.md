# Spec Delta

## ADDED Requirements

### Requirement: Self-modifying code warning and gray-zone listing
CPUdis SHALL report a self-modifying-code warning on stderr (while still exiting successfully) when shared analysis detects a store into decoded code, and SHALL emit the gray-zone listing that continues past terminators and applies zero-run compaction in those zones. Without self-modifying code, existing stderr and listing behavior SHALL remain unchanged.

#### Scenario: miniGraph self-modifying warning
- **WHEN** CPUdis disassembles `examples/DAI/development/miniGraph.dai` with `--spec DAI`
- **THEN** stderr contains a warning mentioning `self-modifying code` and the listing continues decoding the handler code after the earlier `RET`/`JMP` regions

#### Scenario: miniGraph gray zero run
- **WHEN** the self-modifying `miniGraph.dai` listing reaches the zero run after the last handler
- **THEN** the zero run is emitted as `.ds 8, $00` with its byte comment instead of eight `NOP` instructions

#### Scenario: Non-self-modifying listing unchanged
- **WHEN** CPUdis disassembles a program with no store into decoded code
- **THEN** no self-modifying warning appears on stderr and the existing terminator-aware listing is unchanged
