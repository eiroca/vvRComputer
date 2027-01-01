# Design

## Context

`uDisasm.pas` currently performs a pre-scan over the requested range and a final linear `TCPU.Disassemble` call per contiguous segment not protected by macro/string spans. Every valid decoded byte is marked `mCode`, so bytes that follow a `RET`/`JMP` and are actually data (padding, strings, tables) are decoded as instructions. The existing `.ds` renderer only collapses non-code zero runs, so those post-terminator zeros currently remain `NOP`s.

## Goals / Non-Goals

**Goals:**
- Stop linear fallthrough after return instructions and unconditional jumps.
- Treat unreferenced bytes after those terminators as non-code data rendered by existing `.byte`/`.ds` output.
- Decode code targets referenced by instructions (CALL/JMP/branch) even if they occur after a terminator.
- Recognize macro calls whose final body step is a terminator.
- Keep CPUdis and vvComputer identical through the shared analysis/renderer and preserve round-trip bytes.

**Non-Goals:**
- Full emulation or dynamic reachability analysis.
- Resolving indirect jump targets computed at runtime (e.g. register-based jumps).
- Changing the `.ds` directive syntax or general `.byte` formatting.
- Changing macro/string rule parsing beyond terminator detection.

## Decisions

### Terminator identification

A decoded instruction is a terminator when its mnemonic is:
- an 8080/8085 return: `RET`, `RZ`, `RNZ`, `RC`, `RNC`, `RP`, `RM`, `RPE`, `RPO`; conditional returns (`RZ`, etc.) are included because the requested rule treats all return instructions as terminators;
- a 6502/65C02 return: `RTS`, `RTI`;
- an unconditional jump: `JMP` (all addressing forms) and 8080/8085 `PCHL` (indirect unconditional jump).

Calls (`CALL`, `JSR`, `RST` where not matching a macro) and conditional jumps/branches are non-terminators: they keep linear fallthrough and add their in-range code targets as decode roots. Macros are considered terminators when their final body step is an instruction matching the same terminator mnemonic list (for example `DAI_Exit`, whose body ends in `ret`).

### Control-flow-aware analysis

Replace the single linear final decode pass with a worklist/recursive traversal of code roots:
1. Seed roots with the requested start address (and, for hybrid DAI sections, the section `CALLM` target passed to the renderer).
2. Decode instructions linearly from each seed while the address is loaded/valid, within the requested range, not inside a string block, and not inside an already matched macro call. Skip addresses already covered by decoded code; handle partial instructions before protected spans as data.
3. Register in-range code targets discovered from decoded instructions (`refCode` / branch or call targets) as additional roots; local macro call shapes remain matched as whole items.
4. After a terminator instruction or terminator macro, stop linear fallthrough; do not create a new seed for the next linear address. Decode resumes only at referenced targets from other decoded instructions.
5. Populate `TInstList` and `TMemoryMap` only for discovered instructions (with `mCode` and existing reference metadata), preserving address order for output. Unreferenced bytes between/after code items have no `mCode` and go through the existing data renderer (`.byte` or `.ds <length>, $00` for zero runs).
6. Avoid emitting entry/reference labels for unreferenced data starts; keep labels only for actual code/string targets and referenced symbols. This removes the current bogus `L0412` segment-start label after macro spans.

If a code target points inside an already decoded instruction, do not emit overlapping instructions; keep reference metadata and continue with the existing instruction boundaries. If a target lies outside the range or invalid memory, record it only as an external/reference symbol as today.

### Macros and strings

Macro pre-scan remains before final decoding so matched macro calls and string blocks keep priority. A macro match is one code item for traversal; its final step determines termination. String blocks remain protected non-code data skipped by traversal and rendered by `Text_MSG`/`Text_STR`.

### Tests and verification

Add `TestDisasm` cases for data after `RET`, `RZ`, `RTS`, `RTI`, and `JMP`; macro ending in return; fallthrough after `CALL`/conditional branch; referenced code target after a terminator; `.ds` zero-run data and `.byte` non-zero data; deterministic output and RetroAssembler round-trip. Update `TestCPUdis` expectations for `helloworld.dai` (zero padding after `DAI_Exit` emitted as `.ds 7, $00`, no `L0412` NOP block) and rerun all example round-trips.

## Risks / Trade-offs

- Treating conditional returns (`RZ`, etc.) as terminators can classify reachable fallthrough after a not-taken conditional return as data; this follows the explicit request and avoids bogus padding instructions.
- A target inside a previously decoded instruction cannot emit overlapping code; the renderer keeps the existing instruction and only adds reference metadata.
- Programs with unusual data encodings containing valid instruction bytes after terminators will now emit more data; this is the requested behavior and round-trip remains byte-exact.
- Conditional jumps remain fallthrough instructions; if they are later desired as terminators too, extend the terminator list in one place.

## Migration Plan

No persistent format migration. Listings for code with data after returns/jumps change to `.byte`/`.ds` data lines; existing tests and docs are updated together. Revert by restoring linear decoding and removing terminator handling.
