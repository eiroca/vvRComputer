# Spec Delta

## MODIFIED Requirements

### Requirement: RetroAssembler source output
The renderer SHALL emit RetroAssembler-compatible source with `.target`, `.format`, and `.org` directives, labels, RetroAssembler instruction syntax, data directives/macros, and `;` comments. Instruction, macro, and string data lines SHALL retain `; ADDR: BYTES` trace comments, and instructions without operands SHALL place two tabs between the mnemonic and the comment.

#### Scenario: 8080 source output
- **WHEN** bytes `3E 41 76` are rendered for 8080 at `$0100` with the default `bin` format
- **THEN** the output contains `.target "8080"`, `.format "bin"`, `.org $0100`, a `Main:` label, and instruction lines for `MVI A, $41` and `HLT`

#### Scenario: No-operand instruction spacing
- **WHEN** bytes `17` (`RAL`) are rendered at `$052F`
- **THEN** the line is `\tRAL\t\t; 052F: 17` with two tabs between mnemonic and comment

#### Scenario: CPU-specific addressing syntax
- **WHEN** the same memory is rendered for 6502
- **THEN** the output uses 6502 mnemonics and RetroAssembler addressing syntax valid for `.target "6502"`

#### Scenario: Output is deterministic
- **WHEN** the same analysis input is rendered repeatedly
- **THEN** the resulting source is identical each time
