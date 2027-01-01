# Spec Delta

## ADDED Requirements

### Requirement: Code macro entry points in listings
CPUdis SHALL handle `code` macro parameters using the shared rules: an in-range code argument SHALL become an additional entry point decoded and labelled in the listing, while an out-of-range argument SHALL remain numeric and be ignored as a code root without warning. Existing non-code-macro listings SHALL remain unchanged.

#### Scenario: In-range code macro target listed
- **WHEN** CPUdis disassembles a range with a matched `.macro SET_HANDLER(addr: code)` whose target is inside the range and valid
- **THEN** the listing decodes the target as code and the macro call references its label

#### Scenario: Out-of-range code macro target
- **WHEN** the matched code macro target lies outside the selected start/end range or loaded memory
- **THEN** CPUdis exits successfully without a warning and the call keeps `$XXXX`

#### Scenario: Existing macro listings unchanged
- **WHEN** CPUdis uses byte/character/word/string macro parameters
- **THEN** their parsing, matching, formatting, and entry-point behavior remain unchanged
