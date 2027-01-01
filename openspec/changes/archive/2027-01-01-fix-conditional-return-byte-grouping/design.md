# Design

## Context

The worklist disassembler treats all return mnemonics as terminators in `IsTerminatorMnemonic` (`uDisasm.pas`), including conditional 8080/8085 returns (`RZ`, `RNZ`, `RC`, `RNC`, `RP`, `RM`, `RPE`, `RPO`). Those instructions conditionally return and otherwise fall through, so treating them as terminators misclassifies following code as data. Macro termination uses the same helper on the final macro step.

The fallback data renderer emits one `.byte` directive per unreferenced byte between items, producing long vertical listings for byte data runs. The requested output groups long `.byte` runs.

## Goals / Non-Goals

**Goals:**
- Conditional returns do not terminate linear decoding, including when they are the final step of a matched macro.
- Unconditional returns (`RET`, `RTS`, `RTI`) and unconditional jumps (`JMP`, `PCHL`) continue to terminate fallthrough.
- Consecutive fallback data runs longer than 4 bytes are emitted as `.byte` lines with up to 8 comma-separated byte values per line and combined byte comments.
- Keep `.ds <length>, $00` for zero runs of 2 or more and single-byte `.byte` lines for short runs.

**Non-Goals:**
- Changing conditional branch handling (`JZ`, etc.) or calls.
- Grouping `.byte` lines inside macro definitions or string macro definitions.
- Changing `.byte` fallback for unsupported instructions or partial instruction gaps when not part of a consecutive data run.
- Changing `.ds` threshold or syntax.

## Decisions

### Terminator mnemonics

`IsTerminatorMnemonic` retains only unconditional returns (`RET`, `RTS`, `RTI`) and unconditional jumps (`JMP`, `PCHL`). Conditional return mnemonics are removed from the terminator list, so both normal decoded instructions and macro final steps using them keep linear fallthrough. `MacroEndsWithTerminator` continues to delegate to the same helper.

### Grouped data bytes

In the renderer's fallback data loop, identify the maximal contiguous sequence of raw data bytes before the next code/macro/string item, stopping at unloaded memory/range end. Within that sequence, zero runs of >=2 continue to emit `.ds`. For non-`.ds` runs of `.byte` data:
- length <= 4: preserve existing one-line-per-byte output;
- length > 4: emit chunks of up to 8 bytes per line as `\t.byte\t$AA, $BB, ...\t; AAAA: AA BB ...` using the start address and all bytes in the line for the comment.

Byte order, loaded-range checks, and round-trip bytes remain unchanged. Labels at item starts are emitted before the data run as today.

## Risks / Trade-offs

- Grouping comments change from per-byte addresses to a per-line range start plus all bytes; tests asserting single-line `.byte` positions for runs >4 need updates while short-run tests remain valid.
- Conditional returns now cause code after them to be decoded; if a program uses a conditional return as an early exit before embedded data without a jump reference, that data would be decoded as instructions—matching the requested semantics that only unconditional terminators stop fallthrough.

## Migration Plan

No data migration. Output formatting changes for long `.byte` runs and conditional-return following code; tests/docs updated together. This delta MODIFIES requirements introduced by the completed change `treat-data-after-return-jump`, so sync/archive that change before archiving this one. Revert by restoring conditional returns to the terminator list and single-byte `.byte` emission.
