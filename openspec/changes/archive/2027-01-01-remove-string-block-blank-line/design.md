# Design

## Context

`EmitStringBlock` in `src/pascal/vvComputer/lib/uDisasm.pas` currently calls `Lines.Add('')` before adding the string block line. This was a leftover separator from the earlier two-line `.byte`/`.ascii` data block representation. Now that string data is rendered as one `Text_MSG`/`Text_STR` macro line, that blank line is unwanted and separates the block from preceding `.ds`, `.byte`, or instruction lines.

## Goals / Non-Goals

**Goals:**
- Remove the blank line directly before string macro blocks.
- Keep the string block at its original address, with the same label, macro call, escaping, byte comments, macro definitions, and skip behavior.

**Non-Goals:**
- Changing blank lines elsewhere (prologue `.org` separation, macro definition separation, externals, or blank lines between code sections).
- Changing string block content, macro selection, or escaping.

## Decisions

Remove the `Lines.Add('')` call in `EmitStringBlock` only. The block line becomes adjacent to whatever line preceded it (an instruction, `.ds`, `.byte`, or `Main:`). No other renderer blank-line logic is touched.

## Risks / Trade-offs

- Existing golden/position assertions that assume a blank line before the string block need updating; round-trip output remains byte-identical because whitespace lines do not affect RetroAssembler output.

## Migration Plan

No data/format migration. Tests and documentation are updated for adjacency; revert by restoring the single blank-line emission.
