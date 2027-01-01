# Spec Delta

## ADDED Requirements

### Requirement: Disassemble action output
The GUI Disassemble action SHALL use the shared disassembly library to render the inclusive range from `iAdrStart` to `iAdrEnd` as RetroAssembler-compatible source in `mTools`. When `iAdrEnd` is not valid hexadecimal, the effective end SHALL be `iAdrStart + 20`. The output SHALL use the same directives, labels, instructions, and trace comments as CPUdis for the same CPU and memory range.

#### Scenario: Valid range is rendered as RetroAssembler source
- **WHEN** `iAdrStart` is `00000100`, `iAdrEnd` is `00000102`, the memory contains `3E 41 76` at `$0100`, and the user clicks Disassemble on 8080
- **THEN** the tool output contains `.target "8080"`, `.format "bin"`, `.org $0100`, `Main:`, `MVI A, $41` with `; 0100: 3E 41`, and `HLT` with `; 0102: 76`

#### Scenario: Default end extends by twenty bytes
- **WHEN** `iAdrStart` is valid and `iAdrEnd` is empty or invalid hexadecimal
- **THEN** disassembly covers addresses through `iAdrStart + 20` inclusive

#### Scenario: GUI matches CPUdis output
- **WHEN** the GUI and CPUdis render the same CPU, memory contents, address range, and rules
- **THEN** both produce identical RetroAssembler source output

#### Scenario: Legacy ad-hoc dump is replaced
- **WHEN** the Disassemble action produces output
- **THEN** it does not emit the legacy `; Code references`, `; Data references`, or `Memory Map:` sections
