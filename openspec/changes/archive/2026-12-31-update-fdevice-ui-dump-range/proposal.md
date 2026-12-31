# Proposal

## Why

The Commands tab currently uses ambiguous address labels, a 4-digit address mask, a block-based dump (with a separate block ID field), and a loose toolbar layout. Users need explicit start/end address labels, 8-character hex inputs, a range-based dump with a safeguard for large ranges, and a predictable layout that also applies to the tape toolbar.

## What Changes

- Change `lAdrStart` caption to `Address Start (HEX)`.
- Add a new `lAdrEnd` label with caption `Address End (HEX)` immediately before `iAdrEnd`.
- Change `btDisassemble` caption to `Disassemble`.
- Make `iAdrStart` and `iAdrEnd` accept 8 hexadecimal characters.
- Remove the `iBlockID` input from the Commands toolbar; update anchors and code references that depend on it.
- Change `btDump` to dump the inclusive address range from `iAdrStart` to `iAdrEnd`. If the range exceeds 4096 bytes, warn the user and let them choose whether to continue or cancel.
- Reorder `pnToolsTop` controls into two rows:
  - Row 1: `lAdrStart`, `iAdrStart`, `btExecute`, `lSteps`, `iSteps`, `cbTrace`, `cbLog`
  - Row 2: `lAdrEnd`, `iAdrEnd`, `btDump`, `btDisassemble`, `iProgName`, `btLoad`, `btRun`
- Anchor all `pnTapeTop` controls to the top of the panel with an 8 px border, and anchor each control's left side to the previous control (the first to the panel), always with 8 px spacing.

## Capabilities

### New Capabilities

- `device-commands-ui`: Commands and tape toolbar controls in the emulator GUI, including address input formatting, labels, range dump behavior, and anchor layout.

### Modified Capabilities

<!-- None; no existing specs are present in the project. -->

## Impact

- `src/pascal/vvComputer/gui/FDevice.lfm`: captions, masks, component removal/addition, tab order, positions, and anchors.
- `src/pascal/vvComputer/gui/FDevice.pas`: component declarations, `btDumpClick`, dump helper(s), and removal of block-ID references.
- No changes to CPU, MMU, or emulator core behavior.
