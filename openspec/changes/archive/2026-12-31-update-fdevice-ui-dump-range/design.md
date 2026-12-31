# Design

## Context

See `proposal.md` for motivation and `specs/device-commands-ui/spec.md` for requirements. All affected UI controls live in `src/pascal/vvComputer/gui/FDevice.lfm` and are referenced from `src/pascal/vvComputer/gui/FDevice.pas` (`TfmDevice`). Addresses are 16-bit CPU/MMU addresses parsed by `getValHex` in `lib/uMisc.pas`; the current dump uses `btDump` + `iBlockID` and `DumpBlock(BlockRange)` with 4096-byte blocks. `FDevice.pas` also contains local uncommitted dump error-handling edits that must be preserved where still applicable.

## Goals / Non-Goals

**Goals:**
- Update captions and replace block-ID dump UI with a start/end address range dump.
- Make both address inputs display and edit 8 hexadecimal characters.
- Apply deterministic two-row toolbar ordering and LCL anchor chains with 8 px spacing.
- Keep the implementation confined to `FDevice.lfm` and `FDevice.pas`.

**Non-Goals:**
- No expansion of the emulated address space beyond 16-bit addresses; 8-character input is formatting, and existing parsing/range validation remains authoritative.
- No changes to CPU, MMU, disassembly, loading, or execution behavior.
- No new automated GUI test framework; verification is build plus manual UI checks.

## Decisions

- **Captions and label**: Set `lAdrStart.Caption := 'Address Start (HEX)'` and `btDisassemble.Caption := 'Disassemble'` in the `.lfm`. Add a new `lAdrEnd: TLabel` declaration in `FDevice.pas` and a matching `object lAdrEnd: TLabel` in the `.lfm` with `Caption = 'Address End (HEX)'`, placed immediately before `iAdrEnd` in both the component declaration order and visual/library order.
- **8-character hex mask**: Use a fixed 8-hex-character `TMaskEdit` mask (`>!HHHHHHHH;1;_`), `MaxLength = 8`, wider control width, and 8-digit uppercase initial/updated text values (`00000400`, `00000421`). Update all programmatic writes to `iAdrStart` in `FDevice.pas` (loaded program address, reset/autostart address) to `IntToHex(..., 8)` so the fixed mask displays them intact. Remove the old 4-character mask and space-padded text. Rationale: `H` is the Lazarus fixed-hex mask character and enforces hex input; fixed width guarantees 8 characters.
- **Remove block ID UI**: Delete `iBlockID` from `FDevice.pas` declarations and `FDevice.lfm`, remove its anchors/references, and remove `DumpBlock`/`BlockRange` usage from the dump path. `btDump` will read `iAdrStart` and `iAdrEnd` via `getValHex`.
- **Range dump**: Add a range dump routine taking inclusive 16-bit start/end addresses and emitting 16-byte hexadecimal rows using the same MMU read path as `DumpMem` (banked and non-banked). Validate both addresses with `getValHex`; report invalid or reversed ranges in `mTools` and do not dump. Compute range length with 64-bit arithmetic (`end - start + 1`). If length exceeds 4096, show a `MessageDlg` confirmation warning with continue/cancel choices (consistent with `FMain.pas` dialog usage); cancel aborts, confirm dumps the full range. Consider replacing/folding `DumpMem`/`DumpBlock` into this routine and keeping only what is used.
- **Tools panel layout**: In `.lfm`, arrange row 1 as `lAdrStart`, `iAdrStart`, `btExecute`, `lSteps`, `iSteps`, `cbTrace`, `cbLog`, and row 2 as `lAdrEnd`, `iAdrEnd`, `btDump`, `btDisassemble`, `iProgName`, `btLoad`, `btRun`. Use a left-to-right anchor chain per row (`AnchorSideLeft.Control` = previous control, `Side = asrBottom`, `BorderSpacing.Left = 8`; first control anchored to `pnToolsTop` with left border 8), fixed row top positions (row 1 top 8; row 2 top 48) with top anchors to `pnToolsTop`, and update `Left`/`Top` values and `TabOrder` to match. Labels use vertical centering (`asrCenter`) as in the existing form.
- **Tape panel anchors**: For each control in `pnTapeTop` order (`lTapeFile`, `iTapeFile`, `btTapeLoad`, `btTapeRewind`, `btTapeEject`, `lTapeStatus`), set `AnchorSideTop.Control = pnTapeTop`, `AnchorSideTop.Side = asrTop`, `BorderSpacing.Top = 8`; set first control's left anchor to `pnTapeTop` and each subsequent control's left anchor to the previous control (`Side = asrBottom`), all with `BorderSpacing.Left = 8`. Recalculate `Left`/`Top` positions to match the same 8 px spacing (replacing existing fixed positions that do not follow the chain). Keep `pnTapeTop` height sufficient for the 35-36 px controls plus 8 px top spacing.

## Risks / Trade-offs

- Fixed 8-character mask breaks programmatic assignments that still produce 4 characters or space-padded text → update every assignment and initial text, and verify loaded/reset address display.
- Existing form uses LCL anchoring with `AutoSize`; changing anchors can cause overlapping or clipped controls in GTK2 → verify by building with `lazbuild` and resizing/opening the Commands tab manually.
- The confirmation dialog blocks the GUI thread while open, which is acceptable for an explicit user action → use modal `MessageDlg` and abort on non-confirm.
- 8-character input may suggest 32-bit addresses, but `getValHex` still accepts only `$0000..$FFFF`; invalid values are reported rather than silently truncated → keep existing validation and document the 16-bit limit.
- Banked MMU dump can encounter missing blocks; guard nil block reads and report a message instead of raising an access violation.
