# device-commands-ui Specification

## Purpose

Defines the observable behavior of the Commands tab toolbar and the tape toolbar in the emulator GUI, including labels, address input constraints, memory dump behavior, and anchor layout.

## Requirements

### Requirement: Address and disassembly captions
The Commands toolbar SHALL display `Address Start (HEX)` for `lAdrStart`, SHALL display `Address End (HEX)` for a new `lAdrEnd` label placed immediately before `iAdrEnd`, and SHALL display `Disassemble` on `btDisassemble`.

#### Scenario: Toolbar captions are shown
- **WHEN** the Commands tab is displayed
- **THEN** `lAdrStart` shows `Address Start (HEX)`, `lAdrEnd` shows `Address End (HEX)`, and `btDisassemble` shows `Disassemble`

#### Scenario: End address label precedes the end address input
- **WHEN** the Commands toolbar is inspected in reading order
- **THEN** `lAdrEnd` appears immediately before `iAdrEnd`

### Requirement: Eight-character hexadecimal address inputs
`iAdrStart` and `iAdrEnd` SHALL accept up to 8 hexadecimal characters and SHALL be interpreted as hexadecimal address values by the existing address parsing behavior.

#### Scenario: Enter an eight-digit hexadecimal address
- **WHEN** the user enters `00000400` in `iAdrStart`
- **THEN** the field retains an 8-character hexadecimal value and address consumers parse it as `$0400`

#### Scenario: Reject non-hexadecimal input
- **WHEN** the user attempts to enter a non-hexadecimal character in `iAdrStart` or `iAdrEnd`
- **THEN** the field does not accept that character

### Requirement: Block ID input removed
The Commands toolbar SHALL NOT contain an `iBlockID` input or any anchor or code reference to it.

#### Scenario: Block ID is absent
- **WHEN** the Commands tab is displayed
- **THEN** no block ID input is visible and `btDump` does not require a block ID

### Requirement: Range-based memory dump
Clicking `btDump` SHALL dump memory for the inclusive address range from `iAdrStart` to `iAdrEnd`.

#### Scenario: Dump a valid range
- **WHEN** `iAdrStart` is `00000400`, `iAdrEnd` is `0000041F`, and the user clicks `btDump`
- **THEN** the tool output shows memory bytes covering addresses `$0400` through `$041F` inclusive

#### Scenario: Invalid range is reported
- **WHEN** `iAdrStart` or `iAdrEnd` is invalid, or the start address is greater than the end address, and the user clicks `btDump`
- **THEN** the tool output reports the invalid range and no memory dump is performed

### Requirement: Large dump warning
When the requested dump range exceeds 4096 bytes, `btDump` SHALL warn the user and ask whether to continue or cancel before producing output.

#### Scenario: User cancels a large dump
- **WHEN** the requested range is larger than 4096 bytes and the user chooses to cancel
- **THEN** no memory dump is produced

#### Scenario: User confirms a large dump
- **WHEN** the requested range is larger than 4096 bytes and the user chooses to continue
- **THEN** the full requested range is dumped

### Requirement: Commands toolbar two-row order
`pnToolsTop` SHALL arrange its controls in the following visual order: first row `lAdrStart`, `iAdrStart`, `btExecute`, `lSteps`, `iSteps`, `cbTrace`, `cbLog`; second row `lAdrEnd`, `iAdrEnd`, `btDump`, `btDisassemble`, `iProgName`, `btLoad`, `btRun`.

#### Scenario: Commands toolbar row order
- **WHEN** the Commands tab is displayed
- **THEN** row 1 contains `lAdrStart`, `iAdrStart`, `btExecute`, `lSteps`, `iSteps`, `cbTrace`, `cbLog` from left to right
- **AND** row 2 contains `lAdrEnd`, `iAdrEnd`, `btDump`, `btDisassemble`, `iProgName`, `btLoad`, `btRun` from left to right

### Requirement: Tape toolbar anchor layout
Every control on `pnTapeTop` SHALL have its top anchored to `pnTapeTop` with an 8 px top border, and its left anchored to the previous control in panel order (or to `pnTapeTop` for the first control) with 8 px left spacing.

#### Scenario: Tape controls follow the panel size
- **WHEN** `pnTapeTop` is resized or the form is laid out
- **THEN** `lTapeFile`, `iTapeFile`, `btTapeLoad`, `btTapeRewind`, `btTapeEject`, and `lTapeStatus` remain top-aligned with 8 px spacing and flow left-to-right with 8 px horizontal gaps starting at 8 px from the panel's left edge
