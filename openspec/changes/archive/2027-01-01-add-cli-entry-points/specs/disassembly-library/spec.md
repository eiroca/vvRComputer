# Spec Delta

## ADDED Requirements

### Requirement: Additional code roots
The shared analysis API SHALL accept optional additional code entry addresses besides the start address. Each root SHALL seed decoding within the requested range even without a branch or call reference, while bytes not covered by any decoded instruction, macro, or string block SHALL remain non-code data. In-range roots SHALL receive labels using the symbol table when available, otherwise generated `Lxxxx` labels.

#### Scenario: Additional root decodes unreferenced code
- **WHEN** the requested range starts in code ending with a terminator, followed by data and another code sequence at an extra root address
- **THEN** the analysis decodes the code at the extra root and leaves the intervening bytes as non-code data

#### Scenario: Additional root gets a label
- **WHEN** an extra root points to an in-range instruction start
- **THEN** the rendered listing labels that address (symbol name or `Lxxxx`) and decodes instructions from it

#### Scenario: Multiple roots are deterministic
- **WHEN** multiple additional roots are supplied in different orders
- **THEN** the rendered listing is identical and ordered by ascending address

#### Scenario: No additional roots
- **WHEN** the additional-root list is empty
- **THEN** analysis behaves exactly as with only the existing start address
