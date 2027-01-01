# Design

## Context

See `proposal.md` for motivation.

CPUdis is a standalone LCL-free console program: `uCPUdisEngine.pas` decodes one instruction at a time through `TCPU.Disassemble`, formats custom `; ADDR: BYTES` lines, and delegates rule matching/symbol handling to `uCPUdisSpec.pas`, which is coupled to `TCPUdisImage`. The GUI `TfmDevice.btDisassembleClick` in `FDevice.pas` has a second, independent loop over `CPU.DisassembleCPU` and formats its own labels, references, `.equ` lines, and `Memory Map:` block; that loop has incorrect address bookkeeping. `TCPU.Disassemble` in `uCPU.pas` is the shared decode primitive, but its `TMemoryMap.AddCode`/entry-reference calls use the post-increment address and its reference classification is limited.

RetroAssembler is already the build assembler for the DAI-software projects. Its source syntax supports `.target`, `.format`, `.org`, labels, `.equ`, `.byte`, `.ascii`, `.macro`/`.endmacro`, and `;` comments. We need one library that both frontends use, with a memory abstraction, repaired analysis metadata, and a renderer that produces source RetroAssembler can assemble back to the original bytes.

## Goals / Non-Goals

**Goals:**

- One LCL-free shared library under `src/pascal/vvComputer/lib/` usable by both CPUdis and vvComputer.
- Memory-agnostic analysis over image loaded ranges and live CPU/MMU memory, driven by `TCPU.Disassemble` with corrected instruction/reference bookkeeping.
- One RetroAssembler renderer for both frontends, preserving symbols, labels, macros, string data blocks, and trace comments.
- Byte-exact round-trip verification through RetroAssembler, including DAI-software `helloworld` fixtures.
- Keep CPUdis free of LCL and `uDeviceCPU`, and preserve its CLI options/loaders/error behavior.

**Non-Goals:**

- Rewriting CPU instruction tables or adding new CPUs.
- Reconstructing original source comments, formatting, or original symbol names absent from rules.
- Decompiling BASIC programs or changing DAI BASIC source output.
- Taking a runtime dependency on RetroAssembler or Dotnet for generating disassembly output; they are verification/build tools only.
- Changing GUI toolbar layout or unrelated Commands tab behavior.

## Decisions

### Shared library boundaries

Create two LCL-free units in `src/pascal/vvComputer/lib/`:

- `uDisasm.pas`: memory abstraction, analysis orchestration, label/symbol resolution, shared render model, and RetroAssembler source renderer. It uses `uCPU` and has no LCL or `uDeviceCPU` dependency.
- `uDisasmSpec.pas`: rules parsing (symbol table and macro definitions) and matching, generalized from `uCPUdisSpec.pas` to operate on the memory abstraction instead of `TCPUdisImage`.

CPUdis keeps thin adapters: `uCPUdisEngine.pas` retains CPU name/model parsing, CPU/image construction, and adapters that call the shared library; `uCPUdisSpec.pas` either delegates to `uDisasmSpec` or is removed and its callers updated; `uCPUdisCLI.pas` handles input/DTcli/hybrid orchestration and calls the shared renderer. `FDevice.pas` creates a CPU memory adapter and calls the same renderer. Project `.lpi` search paths are updated where needed (`CPUdis.lpi`, `vvComputer.lpi`, `vvTests.lpi`).

Alternative considered: a shared library depending on LCL or `uDeviceCPU`. Rejected because CPUdis must remain console-only and testable without the GUI stack; the memory adapter boundary is small.

### Memory abstraction and analysis

`uDisasm` defines a small callback-based memory interface, for example a context pointer plus read-byte and range-validity callbacks, with helpers to read bytes and check loaded ranges. Adapters:

- CPUdis image: reads `TCPUdisImage.ReadMem` and validates with `IsLoaded`/`IsRangeLoaded`.
- GUI: reads current CPU memory using the side-effect-free peek/read callback (`ReadMemPeek`/equivalent) so disassembly does not trigger memory-mapped I/O, and treats the 16-bit address space as valid.

Fix `TCPU.Disassemble` so every `memMap.AddCode`/entry-reference uses the decoded instruction's start address (`inst^.addr`), not the incremented cursor. Preserve and complete reference classification: instructions are code, entry/first instruction and branch/call targets are code references, and absolute data operands are data references, all recorded in the existing `TMemoryMap`. Keep `Disassemble`'s current return/step semantics for existing callers; update tests for the corrected map addresses.

The shared analyzer first walks the requested range with the shared decode helper (`TCPU.Disassemble` single-step or an equivalent shared decode entry) to match rules/macros and discover skipped string data regions. It validates every macro match and string block against loaded memory and range boundaries, collects stderr-ready warnings, and stops at the first invalid address. It then calls `TCPU.Disassemble` on contiguous valid non-skipped code regions to populate the final `TInstructionList` and `TMemoryMap`, overlaying macro spans and string blocks in a render model. Macro constituent instructions remain part of the code map; the renderer prints the macro call for the matched span instead of its individual instructions. String regions are marked as data and skipped from instruction decoding. This keeps one decode/reference engine (`TCPU.Disassemble`) and one rule-matching implementation for both frontends.

Alternative considered: only call `TCPU.Disassemble` once for the whole range and post-process instructions. Rejected because string data regions must be skipped and macro matches can cross instruction boundaries; the pre-scan/segment approach keeps map generation accurate while avoiding duplicated decode logic.

### Unified RetroAssembler rendering

Both frontends call one renderer with options: CPU target, `.format` value (`bin` by default; CPUdis maps `.prg`→`prg`, `.sbin`→`sbin`, other inputs→`bin`), start/end address, optional spec, and comment toggle. Output structure:

- Prologue: `.target "<cpu>"` (map undocumented/variant models to the nearest RetroAssembler target such as `8080`, `8085`, `6502`, `65C02`), `.format "<format>"`, `.org $<start>`.
- Self-contained macro definitions for macros actually used in the emitted range, if any, emitted after the directives and before code. Definitions use RetroAssembler `.macro NAME(params)` … `.endmacro` syntax with parameter types stripped to plain names and macro step bodies serialized from the parsed macro definition.
- `Main:` before the entry instruction. In-range referenced code/data targets get labels using the symbol-table name when present, otherwise `Lxxxx` (string data keeps the existing inline `<label>` placement with a `Text_MSG`/`Text_STR` call). Out-of-range referenced symbols use the symbol-table name or `Cxxxx`/`Dxxxx` identifiers and are defined with `.equ $XXXX`. Generated identifiers are valid RetroAssembler labels/equates; symbol-table names are used with first-definition-wins semantics.
- Instructions reuse the existing CPU format strings and operand formatting (comma-space between operands), replacing 16-bit address operands that resolve to labels/symbols (8-bit immediates untouched), with trailing tab `; AAAA: BB BB` trace comments. No-operand instructions use the established `\tMNEMONIC\t; ...` shape.
- Macro calls use `\tNAME(args)\t; ADDR: BYTES` with all consumed bytes in the comment. String data blocks are emitted at their original address as `Text_MSG("<text>")` when the data ends with CR (CR stripped from the argument because the macro appends `\r`) or `Text_STR("<text>")` otherwise, with all bytes in the `; ADDR: BYTES` comment and skipped as instructions. The renderer automatically emits self-contained definitions of used `Text_MSG`/`Text_STR` macros (using `@start`/`@end` and `.byte @end-@start`). String arguments use RetroAssembler-accepted escapes (`\"`, `\\`, `\r`, `\n`, `\t`, printable ASCII); unsupported control runs retain a `.byte` fallback so round-trip remains exact.
- The legacy GUI `; Code references`, `; Data references`, and `Memory Map:` sections and the old `ADDR: BYTES  INSTRUCTION` listing prefix are removed; memory-map data is used to place labels and `.equ` definitions.

Alternative considered: keep separate formatters and only share analysis. Rejected because the request explicitly requires unified output and consistent formatting between CPUdis and vvComputer.

### GUI integration

`TfmDevice.btDisassembleClick` parses `iAdrStart`/`iAdrEnd` as before, keeps the default end `iAdrStart + 20` when `iAdrEnd` is invalid, builds the CPU memory adapter, calls the shared renderer, and writes the resulting lines to `mTools` inside the existing update block. It no longer computes labels or memory-map output itself. `TProcessorUnit.DisassembleCPU` remains available and delegates to `TCPU.Disassemble`; the GUI may use the shared renderer directly with the CPU's memory adapter or through a thin helper.

### Rule and macro compatibility

Move `SymbolTable` and `Macros` parsing/matching into `uDisasmSpec` with the same syntax, typed parameters, longest-match/file-order tie-breaking, and string label rules already specified for CPUdis. Rule loading errors raise before any source is rendered so CLI output stays empty with a stderr diagnostic and non-zero exit. For each matched macro, the renderer can reconstruct an equivalent RetroAssembler macro definition from the parsed macro steps; if a macro cannot be serialized equivalently (for example unsupported directive syntax), rendering fails with a diagnostic rather than emitting output that cannot round-trip. Macro definitions are only emitted when used.

### Round-trip verification strategy

- Unit tests cover shared analysis (fixed map addresses, reference classification), RetroAssembler source structure, labels/equates, macro definitions/calls, string escaping/position, warnings, and CPUdis/GUI sharing via the same library.
- Integration tests run RetroAssembler when available (`RETROASSEMBLER` or `~/tools/retroassembler/retroassembler.dll` via `dotnet --roll-forward Major`), assemble emitted source with `.format` selected, and compare output bytes against the original range/payload. Tests skip only the external assembler assertion when the tool is absent; all source-shape tests still run.
- Manual smoke verification builds DAI-software `helloworld` with a temporary `BUILD_PATH` (`./build.sh helloworld`), disassembles its generated program, reassembles with RetroAssembler, and compares bytes with the original payload. CPUdis smoke checks also cover `examples/8080/helloworld.com`, `examples/DAI/prog/helloworld.dai`, and `.wav`.

## Risks / Trade-offs

- [RetroAssembler syntax differences for CPU variants or 6502/65C02 undocumented instructions] → Map targets to supported RetroAssembler CPUs, generate only documented/valid forms, and verify every CPU family with round-trip tests; fail with a diagnostic on unassemblable constructs rather than emit invalid source.
- [Macro definitions serialized from the custom rule DSL may not behave identically in RetroAssembler] → Strip types to plain parameters, test the existing `spec/DAI` macros through actual RetroAssembler assembly, and error before rendering when equivalent output cannot be produced.
- [Label collisions or invalid identifiers from spec symbols] → Validate/escape generated identifiers, preserve first-definition-wins, and test duplicate/reserved-label cases.
- [Fixing `TCPU.Disassemble` map addresses changes existing map behavior] → Update affected unit tests and verify GUI and CPUdis use the corrected metadata consistently.
- [GUI analysis reading live memory may trigger side effects] → Use the CPU's non-side-effect peek/read path and treat the address space as valid up to the requested range.
- [Persistent output format change breaks existing listing consumers/tests] → Document the change in README/AGENTS and update all CPUdis tests for the RetroAssembler format; CLI options and input handling remain stable.

## Migration Plan

No data or file-format migration is required. CPUdis and GUI output switch to RetroAssembler source as one intentional format change; tests, README, and AGENTS are updated in the same change. Rollback consists of reverting to the previous CPUdis engine and `btDisassembleClick` formatting; no persisted files or external dependencies change. DAI-software is used only as an external verification fixture/toolchain and is not modified by this change.
