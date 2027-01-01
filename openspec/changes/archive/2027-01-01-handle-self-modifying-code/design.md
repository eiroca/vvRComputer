# Design

## Context

`AnalyzeDisassembly` in `uDisasm.pas` pre-scans macro/string rules, walks code roots with a worklist, stops linear fallthrough after unconditional terminators (`RET`, `RTS`, `RTI`, `JMP`, `PCHL`, and terms ending macros), and then final-decodes contiguous instruction spans through `TCPU.Disassemble`. Bytes outside those spans render as `.byte`/`.ds`, with `.ds` for non-code zero runs >=2. This is normally correct, but self-modifying code can hide executable routines after a `RET` and can patch instruction operands/addresses at runtime, as `miniGraph.dai` does (`STA $0474`/`$0475` patch a `CALL`, `STA $047F..$0483` patch `MVI` immediates, `STA $0525` patches a ROM-call byte).

## Goals / Non-Goals

**Goals:**
- Detect direct self-modifying writes into decoded code and report a warning through the existing `warnings: TStrings` channel (CPUdis stderr).
- In SMC mode, continue linear disassembly through post-terminator regions and zero-compact runs >=2 in those gray zones as `.ds <length>, $00`.
- Keep non-SMC analysis output byte-for-byte/output-format unchanged.
- Preserve macro/string protection, valid memory boundaries, extra roots, labels/externals, and RetroAssembler round-trip.

**Non-Goals:**
- Emulating code or following runtime-patched operands/targets (for example resolving `CALL $0000` immediately after an `STA` patch).
- Detecting self-modification performed only through indirect/indexed stores (`STAX`, `MOV M,r`, `STA abs,X`) when the target cannot be statically evaluated.
- Full symbolic execution of write targets; detection is conservative for direct known-address stores.
- Changing GUI controls or warning UI beyond the shared warnings collector.

## Decisions

### Detection

After decoding, inspect each decoded instruction for direct store operations with a statically known target:
- 8080/8085: `STA` (one byte target), `SHLD` (two byte target at `addr` and `addr+1`); optionally `STAX` skipped as register-indirect.
- 6502/65C02: `STA`, `STX`, `STY`, `STZ` in absolute/zero-page (direct) addressing modes; indexed/indirect forms skipped unless their effective target is static (not required).
- A write target is self-modifying when it overlaps any byte covered by decoded instructions or matched macro spans within the requested range. Writes to ordinary data variables (for example `curCol` at `$054D`) do not trigger detection.
- Record the first offending write instruction address and target address for the warning. Emit one warning per analysis run (hybrid sections may each report):
  `CPUdis: self-modifying code detected at $XXXX (writes $YYYY); continuing disassembly after terminators with gray-zone zero compaction`
  through the existing `warnings` list so CPUdis prints it to stderr and exits 0. If no warnings list is supplied, detection still changes traversal behavior.

Two-phase traversal:
1. Run the existing terminator-aware traversal to collect normal instruction/macro spans and detect self-modifying stores.
2. If self-modifying code is detected, restart analysis in SMC/gray mode; keep the warning; otherwise keep the normal result.

Because some writes may only appear in gray code after a terminator, the initial normal pass is sufficient to trigger SMC mode when code before the first terminator writes into code (as with `miniGraph` at `$046B/$0470`). Once SMC mode is active, all decoded stores are checked for warnings/logging; iterative re-detection is not required.

### Gray-zone traversal and zero compaction

In SMC mode, reuse the worklist traversal but do not break on terminators (neither instructions nor macros), so linear fallthrough continues through valid loaded bytes and macro/string protected spans remain skipped. Regions traversed after crossing a terminator are marked as gray spans on the analysis (start/end ranges). Extra roots and branch targets still seed roots as before.

During gray-zone decoding, at an instruction boundary:
- If the current byte and the next byte are both `$00` (a run of >=2 zero bytes), do not decode that run as instructions; advance over the whole contiguous zero run and record it as non-code (no `mCode` span). The existing renderer fallback then emits `.ds <length>, $00` with the byte comment.
- Otherwise decode the instruction normally (this consumes zero bytes that are legitimate operands of instructions such as `MVI L,$00`), tracking spans/labels/references as usual.
- A single `$00` at an instruction boundary may decode normally (`NOP`) unless it is part of a subsequent handling path; the >=2 vector follows the existing `.ds` threshold.

Unreferenced non-zero bytes outside decoded roots in SMC mode remain subject to the normal worklist behavior; gray nonzero bytes reached by linear fallthrough decode as instructions. If self-modifying mode ends at a protected string/macro or memory/range boundary, traversal stops at that boundary as usual.

### Rendering and compatibility

Renderer changes are limited to using the existing data fallback; no new directive is introduced. `.byte` grouping rules and `.ds <length>, $00` syntax remain unchanged. Normal (non-SMC) programs keep current output and warnings. The warning API stays the existing optional `warnings: TStrings`; CPUdis already forwards warnings to stderr, and GUI callers can pass a collector or ignore it without API changes.

## Risks / Trade-offs

- Only direct static stores are detected; indirect or computed self-modification can be missed. This matches the observed `miniGraph` patterns and avoids false positives from arbitrary memory accesses.
- In SMC mode, data after the last terminator may decode as instructions until a zero run or invalid boundary; this is the intended consequence of continuing disassembly and remains byte-exact on round-trip.
- Warning wording/addresses are implementation-defined but must include `self-modifying code` and identify an address; tests should assert the phrase/addresses rather than full wording.
- Two-pass analysis costs extra decode work only when self-modifying code is detected.

## Migration Plan

No data or format migration. Normal listings are unchanged; SMC programs gain a stderr warning and continued gray-zone listing. Revert by removing the detection pass and gray-mode branch and restoring the single terminator-stopping traversal.
