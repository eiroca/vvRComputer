# Tasks

## 1. Captions and address inputs

- [x] 1.1 Update `FDevice.lfm` captions: `lAdrStart` to `Address Start (HEX)` and `btDisassemble` to `Disassemble`; add `lAdrEnd: TLabel` to `TfmDevice` in `FDevice.pas` and an `object lAdrEnd: TLabel` in `FDevice.lfm` with caption `Address End (HEX)` placed immediately before `iAdrEnd`; verify with grep that all three captions/objects are present in the expected order.
- [x] 1.2 Change `iAdrStart` and `iAdrEnd` in `FDevice.lfm` to an 8-character fixed hexadecimal mask (`>!HHHHHHHH;1;_`), `MaxLength = 8`, wider width, and 8-digit initial texts (`00000400`/`00000421`); update all programmatic assignments to `iAdrStart` in `FDevice.pas` to `IntToHex(..., 8)`; verify by grep and by running the GUI build and entering 8 hex digits plus trying a non-hex character.

## 2. Block ID removal and range dump

- [x] 2.1 Remove `iBlockID` from `FDevice.pas` declarations and `FDevice.lfm`, remove `DumpBlock`/`BlockRange` usage from the dump path, and fix all anchors that referenced `iBlockID`; verify `grep -n "iBlockID\|DumpBlock" src/pascal/vvComputer/gui/FDevice.*` returns no matches and the form loads.
- [x] 2.2 Implement `btDumpClick` for the inclusive range `iAdrStart`..`iAdrEnd`: parse with `getValHex`, report invalid/reversed ranges in `mTools` without dumping, compute range length as 64-bit, and when length > 4096 show a `MessageDlg` warning allowing continue or cancel; implement range output using the existing MMU read path and handle banked block reads safely; verify by building and manually testing valid, invalid/reversed, <=4096, >4096-cancel, and >4096-continue cases.

## 3. Toolbar layout

- [x] 3.1 Reorder `pnToolsTop` controls in `FDevice.lfm` into row 1 (`lAdrStart`, `iAdrStart`, `btExecute`, `lSteps`, `iSteps`, `cbTrace`, `cbLog`) and row 2 (`lAdrEnd`, `iAdrEnd`, `btDump`, `btDisassemble`, `iProgName`, `btLoad`, `btRun`), with left-to-right anchor chains, 8 px left spacing, updated `Left`/`Top`/`TabOrder`; verify visually in the running GUI and with a source check of the row member order.
- [x] 3.2 Update every `pnTapeTop` control (`lTapeFile`, `iTapeFile`, `btTapeLoad`, `btTapeRewind`, `btTapeEject`, `lTapeStatus`) to anchor top to `pnTapeTop` with `BorderSpacing.Top = 8` and left to the previous control/first to panel with `BorderSpacing.Left = 8`, updating `Left`/`Top`; verify visually in the GUI and by resizing the window to confirm 8 px spacing is preserved.

## 4. Build and integration verification

- [x] 4.1 Build the GUI with `lazbuild src/pascal/vvComputer/vvComputer.lpi` (or `BUILD_PATH=/tmp/vvbuild-ui/ lazbuild ...`) and confirm it succeeds; launch it and verify the Commands tab captions, 8-char masks, removed block ID, row order, dump confirmation behavior, and tape toolbar anchoring.
