# Design

## Context

CPUdis parses `-c`, `-a`, `-e`, `-o`, `--spec`, `-h`/`--help` in `uCPUdisCLI.pas` and forwards a single effective start/end range to `uDisasm`. The active `treat-data-after-return-jump` change introduces control-flow-aware decoding with a worklist of code roots: entry point plus branch/call/jump targets, stopping fallthrough after returns and unconditional jumps. Additional CLI entry points should be added as extra code roots in the same traversal without changing the primary `Main:` entry or range semantics.

## Goals / Non-Goals

**Goals:**
- Add optional repeatable `--entry <addr[,addr...]>` parsed with the existing 16-bit address syntax.
- Pass extra roots into shared analysis so they seed code decoding and produce labels/reference metadata.
- Validate entries and fail before partial output; keep `--entry` absent behavior unchanged.
- Document option in help and support hybrid DAI sections.

**Non-Goals:**
- Changing GUI controls; vvComputer keeps its existing start/end fields.
- Allowing entries outside the effective start/end range or unloaded memory.
- Treating explicit roots as overrides for protected string/macro data; protected spans keep precedence.
- Adding a new symbol/segment concept beyond generated `Lxxxx`/symbol labels.

## Decisions

### Option syntax and parsing

Add `EntryPoints: array of word` to `TCPUdisOptions` (or an equivalent list field) and accept `--entry` with any number of value tokens. The CLI parser processes one value per option occurrence; each occurrence accepts comma-separated addresses (`--entry 0104,0108 --entry 010A`). Use `ParseAddressValue` for each comma-separated part; reject empty parts, malformed addresses, and values > `$FFFF`. Duplicate addresses are deduplicated while preserving order before passing to analysis. `BuildHelpText` documents `--entry <addr[,addr...]> Additional code entry points (besides start)`.

Validation after the effective start/end are determined: each entry must be within `[startAddr,endAddr]` and loaded in the input image (or valid memory for the current adapter); invalid entries produce `CPUdis: ...` stderr and non-zero exit before rendering. For hybrid DAI sections, entries are validated against the image/program range and each section receives entries falling within its section range.

### Shared analysis API

Extend the analysis/render entry points with an optional list of extra code roots (for example an `ExtraRoots: array of word` parameter or option field with default empty). Seed the worklist with the normal start address plus every in-range extra root. Extra roots are treated as code roots even when they are not referenced by decoded instructions and even if they lie after a return/jump terminator. Root addresses become item starts and receive labels (symbol table name if resolved, otherwise `Lxxxx`), and their referenced targets continue to use existing reference metadata. No extra roots preserves the existing single-start behavior exactly.

### Interaction with terminator-aware traversal

When `treat-data-after-return-jump` is implemented, roots are added to its worklist alongside entry and branch/call targets; unreferenced bytes between roots remain non-code and flow through `.byte`/`.ds` rendering. If root points into an already decoded instruction or protected string/macro span, keep the existing/protected item and do not emit overlapping instructions; record any reference metadata as appropriate. With the earlier linear traversal, extra roots still cause decoding from those addresses and out-of-range/unloaded bytes remain data; implementation should coordinate with the worklist change to avoid duplicate decode logic.

### Hybrid DAI behavior

For each decoded `CALLM` section, pass the subset of extra entries within that section's effective address bounds to the shared analysis; entries outside all sections are rejected or reported with the same validation rules as range errors.

## Risks / Trade-offs

- Entry validation scope differs for normal files (start/end) vs hybrid sections (program image); document and test both.
- Extra roots inside code or data can overlap existing instruction boundaries; no-overlap policy prevents malformed duplicate output but may skip a root's intended decode when it lands mid-instruction.
- Adding optional parameters to shared analysis callers must keep existing GUI/CPUdis call sites source-compatible through defaults.

## Migration Plan

No data or file-format migration. Existing invocations without `--entry` remain unchanged. Tests and docs are updated in the same change.
