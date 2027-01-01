# Design

## Context

`uDisasmSpec.pas` currently supports macro parameter types `mptByte`, `mptCharacter`, `mptWord`, and `mptString`. `AddParam` rejects `code`, `MatchOperandToken` treats only `mptString`/`mptWord` as 16-bit operands, `.byte` steps reject string/word parameters, and `FormatMacroCall` renders nonzero-width arguments as numbers except for string labels. `uDisasm.pas` seeds the traversal worklist with the start address, CLI extra roots (`Result.ExtraRoots`), and decoded branch/call targets; `BuildLabelsAndExternals` labels `Result.ExtraRoots` items when they resolve to rendered item starts.

The reference fixture `spec/DAI/Macros` declares `.macro DAI_SetVSyncInt(addr: code)` with body `lxi H, addr` / `shld $0070`; macro body placeholders bind by declared parameter name `addr`.

## Goals / Non-Goals

**Goals:**
- Parse/match `code` macro parameters as 16-bit code addresses.
- Add matched in-range valid code arguments as additional traversal roots, including after terminators, in SMC gray mode, and in hybrid DAI sections.
- Label in-range code targets and reference those labels in macro calls; keep out-of-range arguments numeric and ignored.
- Preserve existing macro types, round-trip bytes, and non-code-macro listings.

**Non-Goals:**
- Inferring code addresses from arbitrary data tables or indirect stores; only macro `code` parameters are added as roots.
- Emitting warnings for out-of-range code macro arguments.
- Changing macro call definition serialization semantics for non-code parameters.
- Supporting body placeholders that differ from the declared parameter name; placeholders bind by declared name.

## Decisions

### Parser and matcher

Add `mptCode` to `TDisasmMacroParamType`. In `AddParam`, recognize `code` and set `mptCode`. In `MatchOperandToken`, treat `mptCode` like `mptWord`: require `instLen = 3` and bind/compare the full 16-bit operand. In `LoadMacrosFile` `.byte` validation and `TryMatchMacro` byte-param checks, reject `mptCode` with a malformed macro error (`.byte cannot use code parameter`). Existing byte/character behavior stays 8-bit.

### Macro call formatting and labels

A `code` argument is a code address reference, not an arbitrary data value:
- If the target is inside the requested range and becomes a labeled code item (symbol or generated `Lxxxx`), render the macro argument with that label name.
- Otherwise render `$XXXX` with four uppercase hex digits (assemble-safe numeric).

Because `TDisasmSpec.FormatMacroCall` does not currently see analysis labels, either extend its signature/callback with a label resolver or have the renderer resolve `mptCode` values using `analysis.Labels`/`FindLabelName` before formatting; keep formatting behavior deterministic and test it.

### Entry root seeding

During traversal, when a macro call is reached (matched in the pre-scan and encountered as a code item), inspect each macro parameter of type `mptCode` and its bound value:
- Mask to 16 bits; accept only if `target >= startAddr`, `target <= effEnd`, and `DisasmMemoryIsValid(memory, target, 1)`.
- Add the target via `AddRootAddress(Result.ExtraRoots, target)` (so label building treats it like an extra entry point) and `AddRootAddress(roots, target)` so the current worklist processes it; duplicates are ignored and existing `--entry` roots still compose.
- Do not add roots for out-of-range/unloaded targets, and do not emit warnings for them.
- This happens independently of terminator fallthrough and SMC mode, so the target is decoded even when located after `RET`/`JMP` or unreferenced except by the macro. In hybrid DAI sections each section's `[start,end]` limits apply naturally; in SMC mode the added root joins the gray traversal.

Because roots are discovered when a macro is reached, unreachable macro matches in data do not inject code roots; protected string/macro spans keep precedence.

### Fixture and rendering

The macro definition emission for used macros strips types to parameter names and emits body steps; `lxi H, addr` + `shld $0070` reassembles with a label/`$XXXX` argument. `spec/DAI/Macros` provides the corrected `DAI_SetVSyncInt` fixture; do not special-case the type keyword as a placeholder.

## Risks / Trade-offs

- Adding code roots can decode bytes that otherwise appear as data/`.byte`, changing listings only where a reached code-typed macro is present.
- Label-based macro arguments depend on labels being built before rendering; order `BuildLabelsAndExternals` before SSE/format resolution and verify with round-trip tests.
- Out-of-range code arguments produce numeric `$XXXX` and no warning, matching the requested range-only behavior.

## Migration Plan

No data/format migration. Existing rules without `code` parameters behave unchanged; rules using `code` now load and seed additional code roots. Revert by removing the type, root seeding, and label-resolution changes.
