# Spec Delta

## ADDED Requirements

### Requirement: Optional entry point list
The CPUdis CLI SHALL accept an optional repeatable `--entry <addr[,addr...]>` option supplying additional 16-bit code entry points alongside the effective start address. Values SHALL accept the same address syntax as `-a`/`-e`; malformed, out-of-range, or unloaded entries SHALL report a stderr diagnostic and exit non-zero before producing a listing. Help SHALL document the option. Without `--entry`, output SHALL remain unchanged.

#### Scenario: Single additional entry root
- **WHEN** `$0100` ends with `RET`, `$0101..$0103` are zero data, and `$0104` contains `3E 41 76` (`MVI A, $41; HLT`), disassembling with `-a 0100 -e 0106 --entry 0104`
- **THEN** `$0101..$0103` are emitted as `.ds 3, $00` data and `$0104` is decoded as code with a label and `MVI A, $41`

#### Scenario: Comma-separated and repeated entries
- **WHEN** `--entry 0104,0108 --entry 010A` is passed
- **THEN** `$0104`, `$0108`, and `$010A` are all used as code roots, with duplicate addresses deduplicated

#### Scenario: Invalid entry address
- **WHEN** `--entry xyz` is passed
- **THEN** CPUdis exits non-zero with a diagnostic on stderr and produces no listing

#### Scenario: Entry outside range or unloaded
- **WHEN** an entry address is outside the effective start/end range or is not loaded in the image
- **THEN** CPUdis exits non-zero with a diagnostic on stderr before producing partial output

#### Scenario: Hybrid DAI sections use extra entries
- **WHEN** a hybrid DAI program has `CALLM` sections and `--entry` supplies addresses within a section's range
- **THEN** those addresses are additional code roots in the section disassembly

#### Scenario: Help documents entry option
- **WHEN** CPUdis is invoked with `-h` or `--help`
- **THEN** the help text documents `--entry <addr[,addr...]>`
