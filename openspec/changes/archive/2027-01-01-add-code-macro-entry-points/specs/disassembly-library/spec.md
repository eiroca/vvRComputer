# Spec Delta

## ADDED Requirements

### Requirement: Code macro parameter type
The `Macros` parser SHALL accept the `code` parameter type. A `code` parameter SHALL match a 16-bit address operand in a three-byte instruction pattern and SHALL be rejected in `.byte` steps with a malformed-rule error. Macro call formatting SHALL render an in-range code target with its label (symbol name or generated `Lxxxx`) and an out-of-range target as `$XXXX`.

#### Scenario: Code parameter accepted
- **WHEN** `Macros` defines `.macro SET_HANDLER(addr: code)` with body `lxi H, addr` and `shld $0070`
- **THEN** the macro loads and matches `LXI H, $0108`

#### Scenario: Code parameter rejected in .byte
- **WHEN** a macro declares a `code` parameter and uses it in a `.byte` step
- **THEN** rule loading fails with a malformed-rule error before producing output

#### Scenario: In-range code argument uses label
- **WHEN** a matched code macro argument points to an in-range decoded code address
- **THEN** the macro call uses that target's symbol or generated `Lxxxx` label

#### Scenario: Out-of-range code argument stays numeric
- **WHEN** a matched code macro argument points outside the requested range
- **THEN** the macro call renders `$XXXX` for that argument and produces no error

### Requirement: Code macro entry points
When a reached macro match contains a `code` parameter whose value lies within the requested disassembly range and valid loaded memory, the analysis SHALL add that target address to its additional code roots and decode instructions from it, even after a terminator or in an SMC/hybrid section. Out-of-range or unloaded code arguments SHALL NOT be added as roots and SHALL NOT emit warnings.

#### Scenario: In-range code macro target is decoded
- **WHEN** a macro call at `$0100` has a `code` argument `$0108` inside the requested range and the bytes at `$0108` are valid instructions
- **THEN** the listing decodes and labels `$0108` as code even if it follows a `RET`/`JMP` or data bytes

#### Scenario: Out-of-range code target ignored
- **WHEN** the code argument points outside `[start,end]` or unloaded memory
- **THEN** no code root is added, no warning is emitted, and the listing stops at the normal range/memory boundary

#### Scenario: Multiple code parameters
- **WHEN** a reached macro has two `code` parameters with in-range targets
- **THEN** both target addresses become code roots and are decoded with labels

#### Scenario: Code macro roots round-trip
- **WHEN** rendered source containing a code macro call and decoded target is assembled with RetroAssembler
- **THEN** the assembled bytes equal the original range byte-for-byte
