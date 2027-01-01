# Design

## Context

`FormatInstructionText` in `src/pascal/vvComputer/lib/uDisasm.pas` builds instruction lines as `#9 + mnemonic`, appends `#9 + operands` only when operands exist, then always appends `#9 + '; ' + FormatByteComment(...)`. No-operand instructions therefore have exactly one tab between mnemonic and comment; with-operand instructions have two (mnemonic -> operand -> comment).

## Goals / Non-Goals

**Goals:**
- No-operand instruction lines use two tabs between mnemonic and comment: `\tRAL\t\t; 052F: 17`.
- All other line forms stay unchanged and round-trip output remains byte-exact.

**Non-Goals:**
- Changing macro call or data line spacing.
- Changing `.byte`/`.ds` comments or label formatting.
- Reformatting operand spacing.

## Decisions

In `FormatInstructionText`, when `operands = ''`, append `#9 + #9` before the trailing `; comment` (or equivalently append an extra tab before the comment in the no-operand branch). With operands, keep the existing single tab before operands and single tab before comment. This is a whitespace-only change accepted by RetroAssembler.

## Risks / Trade-offs

- Existing test assertions that match no-operand lines with one tab (`HLT`, `RET`, `RZ`, `RNC`, `RTS`, `RTI`, `NOP`) must be updated to two tabs; no binary/round-trip impact.

## Migration Plan

No data/format migration beyond listing whitespace; tests and docs updated. Revert by removing the extra tab in the no-operand branch.
