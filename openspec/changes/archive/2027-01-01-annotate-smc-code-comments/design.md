# Design

## Context

`AnalyzeDisassembly` in `uDisasm.pas` currently detects direct stores whose targets overlap decoded instruction/macro spans, emits one global warning `CPUdis: self-modifying code detected at $XXXX (writes $YYYY); ...` via `warnings`, and reruns traversal in gray-zone SMC mode. The traversal already collects `TDisasmWriteSite` records (modifier instruction address, target address, target length), but they are not retained in `TDisasmAnalysis` or used by the renderer. `RenderDisassemblyAnalysis` emits labels, instructions, macro calls, string blocks, and data lines in address order. CPUdis prints the shared `warnings` list to stderr.

## Goals / Non-Goals

**Goals:**
- Remove the SMC warning from the shared `warnings` collector so CPUdis writes no SMC warning to stderr; keep other warnings (out-of-range strings, symbol width) intact.
- Annotate each modifying instruction and each modified rendered instruction with deterministic `;` comment lines naming self-modifying code and the counterpart address(es).
- Preserve gray-zone traversal, `.ds`/`.byte` behavior, labels, and byte-exact round-trip.
- Support modifiers appearing before or after modified instructions and multiple/deduped write relationships.

**Non-Goals:**
- Changing the detection set (still direct statically-known stores only).
- Filtering warnings only in CPUdis: the SMC warning is removed at the shared analysis source.
- Annotating individual macro body steps or data variables not part of decoded code.
- Adding GUI UI controls; shared renderer output changes apply to GUI listings automatically.

## Decisions

### Analysis metadata and warning removal

Remove the `AddWarning` call for self-modifying code from `AnalyzeDisassembly`. Detection still sets `Result.SelfModifyingCode := True` and triggers the SMC/gray-zone rerun; the `warnings` collector remains reserved for other diagnostics (string data out-of-range, width warnings from spec loading). Thus CPUdis's existing `warnings -> stderr` flow emits no SMC line without CLI-specific filtering.

Retain self-modifying write relationships in `TDisasmAnalysis` (for example an array of records `{ModifierAddr: word; TargetAddr: word}` or reusing/adding a public write-site type). After SMC traversal and final instruction/macro spans are known, collect all direct write records whose target overlaps a decoded instruction or macro call span. Keep unique `(ModifierAddr, TargetAddr)` pairs sorted by `(ModifierAddr, TargetAddr)`; for `SHLD` include both byte targets. Store only relationships where the target lies in rendered code (instructions/macro spans), so writes to ordinary data variables never produce comments.

### Comment format and placement

Before a rendered item, gather relationships where `ModifierAddr` equals the item's start address (modifying instruction), and/or where `TargetAddr` falls inside the item's byte span `[start, start+len)` (modified item). Emit comment lines immediately before the instruction/macro line, after any label lines:

```asm
	; WARNING: self-modifying code: writes $0474, $0475
	STA	$0474	; 046B: 32 74 04
...
	; WARNING: self-modifying code: modified by $046B
	CALL	C0000	; 0473: CD 00 00
```

- Modifying-side comment starts `; WARNING: self-modifying code: writes ` followed by comma-space separated unique target addresses from that modifier's relationships.
- Modified-side comment starts `; WARNING: self-modifying code: modified by ` followed by comma-space separated unique modifier addresses targeting that item.
- If an instruction both modifies and is modified, emit both comment lines (writes then modified by) before it.
- Comments are tab-indented standalone `;` lines and contain no byte-comment suffix; they do not alter instruction/comment formatting or byte emission.
- When a target byte lies inside a macro call, annotate the macro call line (the rendered item covering it), not internal macro step lines. Modifier entries only exist for decoded direct store instructions.

Renderer implementation can query helper functions on `analysis` (`WriteTargetsForModifier`, `ModifiersForTargetSpan`) rather than duplicating logic; iteration order remains address-sorted, so output is deterministic. RetroAssembler treats standalone `;` lines as comments, so byte round-trip is unchanged.

## Risks / Trade-offs

- Multiple write relationships can create several comment lines before one instruction; aggregation keeps one line per side with sorted addresses.
- Comments add output lines to existing SMC tests/goldens; tests need updating to expect annotations while byte round-trips remain identical.
- Existing SMC tests assert the stderr warning; they must be updated to expect no SMC stderr line while preserving other warning tests.
- Write targets inside macro spans are annotated at the macro call line; this is an approximation because macro internal steps are not rendered individually.

## Migration Plan

No persistent format or API migration. Non-SMC listings are identical; SMC listings gain comment lines and lose the stderr SMC warning while other stderr warnings remain. Revert by restoring the SMC `AddWarning` call and removing analysis metadata/renderer annotations.
