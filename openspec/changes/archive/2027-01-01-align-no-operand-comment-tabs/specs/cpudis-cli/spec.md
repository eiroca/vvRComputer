# Spec Delta

## MODIFIED Requirements

### Requirement: Disassembly listing format
For machine-code input, CPUdis SHALL emit RetroAssembler-compatible source with `.target`, `.format`, `.org`, a `Main:` label, and instructions with `; ADDR: BYTES` comments; no-operand instructions SHALL use two tabs before the comment. Macro/string lines SHALL keep byte comments, string blocks SHALL stay at their original address, non-code zero runs SHALL emit `.ds <length>, $00`, and disassembly SHALL stop at the end address and decode only loaded addresses.

#### Scenario: 8080 listing
- **WHEN** bytes `3E 41 76` are disassembled at `$0100` with `-c 8080`
- **THEN** the listing contains `.target "8080"`, `.format "bin"`, `.org $0100`, `Main:`, `\tMVI\tA, $41\t; 0100: 3E 41`, and `\tHLT\t\t; 0102: 76`

#### Scenario: No-operand instruction uses two tabs before comment
- **WHEN** bytes `17` (`RAL`) are disassembled at `$052F` with `-c 8080`
- **THEN** the listing contains `\tRAL\t\t; 052F: 17`

#### Scenario: CPU selection changes decoding
- **WHEN** the same bytes are disassembled with `-c 8080` and with `-c 6502`
- **THEN** the `.target` directive and instruction mnemonics match the selected CPU

#### Scenario: End address stops listing
- **WHEN** the end address falls before the last loaded byte
- **THEN** no instruction starting after the end address appears in the listing

#### Scenario: Rule-expanded output is assembler style
- **WHEN** `--spec` enables a macro match or string data block
- **THEN** the emitted macro call and data lines are RetroAssembler-compatible lines with trailing byte comments

#### Scenario: Non-code zero run uses .ds
- **WHEN** the disassembled range contains two or more consecutive `$00` bytes in memory not marked as code
- **THEN** the listing emits `\t.ds\t<length>, $00\t; ADDR: BYTES` instead of individual `.byte $00` lines while preserving round-trip bytes
