# Design

## Context

- The disassembly engine already exists in `lib/uCPU.pas`: `TCPU<TReg, TAddr>.Disassemble` decodes instructions using per-CPU opcode metadata (`CPUTable_*.inc`) and needs a configured `RCPUInfo` plus memory reads through `TCPU_ClassA.ReadMem` (or page tables).
- CPU implementations are standalone classes (`TCPU_8080`, `TCPU_8080U`, `TCPU_8085`, `TCPU_8085U`, `TCPU_6502`, `TCPU_6502U`, `TCPU_65C02`, `TCPU_65C02R`); `uDeviceCPU.TryParseCPUModel` defines the model names/aliases used by the emulator.
- `src/pascal/cpmemu/` is the existing pattern for a console-only Lazarus subproject (`.lpr` + `.lpi`, `BUILD_PATH` output, `LazUtils` package, no LCL forms).
- DAI cassette `.dai` files are block containers: a file-type byte (`$30` BASIC, `$31` binary, `$32` array) followed by length-prefixed blocks each ending with a one-byte DAI checksum (`checksum(cs, byte) = rol8(cs xor byte)` starting from `$56`; blocks 1-3 derive from `$56` as seen in the existing examples/tools).
- DAI BASIC tape files store name, tokenized program block, and symbol block. The program block maps to DAI memory at the BASIC program area base `$03EC`. Hybrid programs place a tokenized BASIC line (typically `CALLM #addr`) followed by a `$00` terminator and machine code; the `CALLM` target equals the absolute address of the machine code inside that image (e.g. `examples/DAI/prog/helloworld.dai` has `1 CALLM #3F7` and code at offset `$03F7 - $03EC = 11`).
- `DTcli` (DAI-Tools, installed separately, present on PATH in this environment) performs the two conversions needed:
  - WAV → raw `.dai` bytes: `DTcli --convert-file=BIN <input.wav> -o <out.dai>` (verified to reproduce `helloworld.dai` byte-for-byte).
  - DAI BASIC → source text: `DTcli --convert-file=BAS <input.dai> -o <out.bas>` (verified output: `;tapename="helloworld"` then `1      CALLM #3F7`).
  - DTcli also writes a `metadata.json` sidecar in the output directory, so conversions must run in a private temporary directory.

## Goals / Non-Goals

**Goals:**
- Provide a console-only CPUdis executable reusing the existing disassembly engine and CPU metadata.
- Support `.bin`, `.sbin`, `.prg`, `.com`, `.dai`, and `.wav` inputs with explicit address overrides.
- Decode DAI BASIC to source, and detect hybrid programs to emit BASIC source plus machine-code disassembly at `CALLM` targets.
- Keep the CLI independently testable at unit level and testable end-to-end with the bundled examples.

**Non-Goals:**
- Reworking the disassembler metadata format or CPU emulation.
- Supporting DAI array files (`$32`) or graphics formats.
- Interactive/GUI disassembly or code-vs-data heuristics beyond the requested formats.
- Reimplementing WAV decoding or BASIC token tables inside CPUdis (delegated to DTcli).

## Decisions

1. **Subproject layout**: `src/pascal/CPUdis/CPUdis.lpr` + `CPUdis.lpi`, modeled on `cpmemu.lpi` (console, `LazUtils`, all build modes, output under `$Env(BUILD_PATH)$NameOnly($(ProjFile))/$(BuildMode)/CPUdis`). Supporting units live in the same directory:
   - `uCPUdisImage.pas`: 64K image buffer, format loaders (`.bin/.sbin/.prg/.com/.dai`), DAI container parser/checksums, address range resolution.
   - `uCPUdisEngine.pas`: CPU model parsing/instantiation (reusing `TryParseCPUModel` semantics from `uDeviceCPU` without the device hub), memory callbacks into the image, and listing formatting via `TCPU.Disassemble`.
   - `uCPUdisDTcli.pas`: DTcli discovery (`PATH` and executable directory, plus optional env/test override), temporary-directory management, WAV→DAI and DAI→BAS invocation via `TProcess`, error capture and cleanup.
   - `CPUdis.lpr`: argument parsing, orchestration, output to stdout/`-o`, exit codes, and stderr diagnostics.
   - `uCPUdisBasic.pas`: extraction of `CALLM` target addresses from decoded BASIC source (supports `CALLM #HEX` and decimal targets, case-insensitive; ignores comments/`tapename` lines).

2. **CPU instantiation**: CPUdis uses the concrete CPU classes directly and wires a 64K memory image through `ReadMem`/`WriteMem` callbacks rather than the device hub/MMU. Model names/aliases are parsed with the same rules as `uDeviceCPU.TryParseCPUModel`; using `TryParseCPUModel` directly from `uDeviceCPU` is acceptable only if it stays console-safe, otherwise mirror the alias table in one local function to avoid pulling device/MMU code into CPUdis. The selected CPU's `Disassemble` method decodes the selected range.

3. **Listing format**: one line per instruction: uppercase 4-digit hex address, `:`, space-separated uppercase hex bytes for the instruction (1–3 bytes), then a tab/space and the formatted instruction from the opcode definition (`Format(def^.fmt, [operand])`, converting embedded tabs to spaces). Example: `0100: 3E 41    MVI A,$41`. This matches the project's existing GUI/format metadata while adding bytes, and makes output easy to compare in tests.

4. **Address range resolution**:
   - Format loaders produce `{image bytes, default start, default end}`. `.bin` has no default start (requires `-a`); `.sbin/.prg` parse a 2-byte little-endian start address; `.com` defaults to `$0100`; `.dai` binary (`$31`) parses blocks: name-length block, name block, address-length block (`$0002`), address block (2 bytes little-endian), content-length block (big-endian), content block; default start is embedded address, default end is start+length-1.
   - Explicit `-a`/`-e` override defaults. `-e` defaults to the last loaded byte; invalid ranges or out-of-image start/end addresses fail with diagnostics. An instruction is decoded only if its start address is within `[start, end]` and all bytes of the instruction exist in the loaded image; otherwise stop/flag at the boundary.

5. **DAI BASIC handling**:
   - Type `$30`: extract name and program block from the container for local use; invoke `DTcli --convert-file=BAS <input.dai> -o <tmp>/decoded.bas`; read the source and print it.
   - Parse the decoded source for `CALLM` targets. Pure BASIC (no `CALLM`) prints only the source.
   - Hybrid: map the program block at `$03EC` into the image and, for each distinct `CALLM` target inside the program block range, disassemble from that target to the program block end (or `-e` if provided). Primary output order: BASIC source, then a separator/header (e.g. `; Disassembly`), then each target disassembly; targets outside the loaded image produce a diagnostic on stderr and are skipped.
   - A single `CALLM` with a symbolic/variable operand or non-numeric expression (no resolvable address) is reported as skipped rather than guessed.

6. **External DTcli invocation**:
   - Discovery: environment override (for tests/diagnostics), then executable directory, then `PATH` (`DTcli` on Unix, `DTcli.exe` on Windows). Missing executable yields a clear non-zero error naming DTcli.
   - Run every conversion in a freshly created unique temporary directory (`GetTempDir` + process-unique name), invoke `DTcli` with the command syntax above, treat non-zero exit or missing output as conversion failure with captured output in the diagnostic, and delete the whole temp directory in a `finally` block so `metadata.json`/temporary `.dai`/`.bas` never remain.

7. **Testing strategy**: add `src/pascal/tests/lib/TestCPUdis.pas` and register `../CPUdis` in `vvTests.lpi` search paths. Unit tests cover CLI argument parsing, format loaders/range resolution, DAI container parsing/checksum errors, `CALLM` extraction, disassembly listing on small byte arrays, and hybrid detection. Integration tests use `examples/DAI/prog/helloworld.dai` (and `.wav` when `DTcli` is available; otherwise test the missing-converter path through an injectable executable path).

8. **Documentation/build**: add `CPUdis` build/usage notes to `README.md` and `AGENTS.md` (layout + build/verify section), and add `src/pascal/CPUdis/CPUdis/` to `.gitignore` alongside the existing per-project build directories.

## Risks / Trade-offs

- **Linear sweep over machine code** decodes trailing data (e.g. strings in `helloworld.dai`) as instructions once execution would have returned. Mitigation: document `-e` for precise end bounds; default remains end of loaded/program block, matching the requested behavior.
- **DAI format edge cases** (multiple binary blocks, unknown file types, checksum variants) may need refinement against real world files. Mitigation: implement strict block/checksum parsing, clear diagnostics, and cover the documented types (`$30`, `$31`); unsupported types fail explicitly.
- **BASE `$03EC` assumption** for mapping DAI BASIC program bytes could differ for nonstandard heap sizes; however `CALLM` targets are absolute and standard DAI BASIC programs start at `$03EC` (reference `libApp.8080.asm: PROGSTART = $03EC`). Mitigation: compute offset as `target - $03EC` and report out-of-range targets; keep the base as a named constant for easy future override.
- **DTcli availability/version differences** affect `.wav` and BASIC decode; missing or failing converter is surfaced as an explicit error, and discovery accepts a path override for tests/packaging.
- **`uDeviceCPU` coupling** if `TryParseCPUModel` is reused directly; if that drags device/threading units into a console tool, duplicate the alias table locally to keep CPUdis minimal.

## Migration Plan

New standalone subproject; no existing behavior changes. Build with `lazbuild src/pascal/CPUdis/CPUdis.lpi` (optionally `BUILD_PATH`), run on the bundled `examples/8080/*.com` and `examples/DAI/**/*.dai|*.wav` files, and run the expanded `vvTests` suite. Rollback is deleting the new subproject/tests/docs entries and reverting `.gitignore`.
