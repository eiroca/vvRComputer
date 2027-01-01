# Design

## Context

`uDisasm.pas` renders loaded bytes that are not represented by decoded instructions, macro calls, or string blocks as individual `.byte $XX` lines with `; ADDR: BYTES` comments. `TMemoryMap` classifies decoded instruction ranges with `mCode`; bytes outside decoded code/items are non-code data. RetroAssembler supports `.ds <length>` (alias of `.storage`) and emits zero bytes with an explicit `$00` filler. With the installed RetroAssembler, `.ds <length>` without filler is omitted when it ends the output (trailing storage bytes are not saved), so the renderer emits `.ds <length>, $00` to keep trailing zero runs byte-exact.

## Goals / Non-Goals

**Goals:**
- Replace runs of two or more consecutive `$00` bytes in non-code areas with a compact `.ds <length>` line.
- Preserve code-marked bytes, string macro blocks, macro calls, labels, comments, and byte-exact round-trip behavior.
- Keep CPUdis and vvComputer output identical through the shared renderer.

**Non-Goals:**
- Collapsing zero runs inside strings, macros, or code instructions.
- Changing `.byte` rendering for nonzero or isolated data bytes.
- Introducing a configurable threshold or new CLI option.

## Decisions

### Non-code zero-run detection

During `RenderDisassemblyAnalysis` address traversal, the fallback path currently emits one `.byte` for each loaded address that has no item. When that fallback byte is `$00`, scan forward while the address remains within the requested range, is loaded, has no decoded instruction/macro/string item, is not marked `mCode` in the analysis memory map, and the byte is `$00`. If the maximal run length is at least 2, emit a single line formatted as:

```asm
	.ds	<length>	; <ADDR>: 00 00 ...
```

Advance `cur` by the run length. If the run length is 1, emit the existing `.byte $00` line. Non-zero gap bytes continue to use the existing `.byte` path. This keeps code bytes (including valid `$00` opcodes decoded as instructions) and protected macro/string spans untouched.

### Round-trip semantics

`.ds <length>, $00` is emitted with an explicit zero filler so RetroAssembler serializes zero runs even at the end of the output. The trace comment lists all consumed zero bytes using the existing byte-comment formatter. RetroAssembler round-trip tests cover both standalone zero runs and an existing fixture with zero-filled data gaps; if a fixture's code decoding changes, its expected rendered output is updated while reassembled bytes must remain identical.

### Shared rendering and tests

Because both CPUdis and vvComputer call `RenderDisassembly`/`RenderDisassemblyAnalysis`, no frontend-specific logic is added. Tests in `TestDisasm.pas` cover non-code zero runs, isolated zeros, mixed data boundaries, code-marked zero opcodes, deterministic output, and RetroAssembler reassembly; `TestCPUdis.pas` covers CLI output and existing round-trip smoke checks.

## Risks / Trade-offs

- Long zero runs create long `; ADDR: BYTES` comments if every zero byte is listed. This is consistent with existing macro/data comments; the comment can remain an exhaustive byte trace for now.
- RetroAssembler omits `.ds <length>` without filler when it is the final directive, so explicit `$00` filler is required; round-trip tests cover both middle and trailing zero runs.
- Determining non-code spans from item coverage plus `mCode` could be subtle around partial instructions at macro/string boundaries; tests cover those boundaries and the existing protected-span logic.

## Migration Plan

No external format migration is required. Machine-code listings change only by replacing runs of two or more non-code zero bytes with `.ds <length>`; consumers parsing listings should accept the directive. Revert by removing the zero-run grouping branch and restoring per-byte `.byte` emission.
