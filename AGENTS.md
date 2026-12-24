# AGENTS.md

## Build and verify
- Requires Lazarus/FPC with LCL/GTK2 (`lazbuild`). There is no CI or lint/test script.
- GUI: `lazbuild src/pascal/vvComputer/vvComputer.lpi` -> `src/pascal/vvComputer/vvComputer/Default/vvComputer`.
- Console CP/M runner: `lazbuild src/pascal/cpmemu/cpmemu.lpi` -> `src/pascal/cpmemu/cpmemu/Default/cpmemu`. Smoke test: run `cpmemu examples/8080/helloworld.com` from a writable cwd (it writes `execution.log` there).
- Unit tests: `BUILD_PATH=/tmp/vvbuild-tests/ lazbuild src/pascal/tests/vvTests.lpi` builds the FPCUnit console runner. Run it with no args (all 71 tests currently pass), `--list`, `--suite=TTestCPU6502`, or `--suite=TTestCPU6502.TestAdcBinaryFlags` for one test. Default format is `plain`; it links LCL/GTK2 so a harmless `Gtk-Message` may appear.
- `.lpi` outputs go to `$Env(BUILD_PATH)$NameOnly($(ProjFile))/$(BuildMode)/...`; when `BUILD_PATH` is unset they are written under each project's gitignored `<project>/Default/`. Use `BUILD_PATH=/tmp/vvbuild/` for throwaway builds.
- Keep unit filenames exactly as referenced (`uCPU.pas`, `uCPU_6502.pas`, capitalized `CPU`); Linux FPC is case-sensitive.

## Layout
- `src/pascal/vvComputer/vvComputer.lpr` -> `gui/FMain.pas` (loads `emulator.ini`, builds File > New menu) -> `gui/FDevice.pas` (wires device hub, MMU, CPU, VDU, SDU, terminals, optional CP/M toolkit). `src/pascal/vvComputer/0lder/` is legacy and not compiled.
- `src/pascal/vvComputer/config/emulator.ini`: every section containing a `CPU` key defines a machine. Keys: `Name`, `MMU` (`Generic`/`Banked`), `CPU` (`8080`, `8085`, `6502`, undocumented `8080U`/`8085U`/`6502U`, `R65C02`, `W65C02`; aliases in `TryParseCPUModel`), `VDU`/`SDU` (`Generic`/`None`), `CPM`, `ROMDir`, `ROM`/`ROMBank`, `ROM0..N`/`ROM0Bank..NBank`. Both `Generic` and `Banked` MMU currently create `TBankedMMUUnit`.
- `src/pascal/vvComputer/lib/` core: `uCPU.pas` (`TCPU<RegType,AddrType>`, `TCPU_ClassA`, opcode/instruction defs, tracing/disassembly, breakpoints/code hooks); `uDevice.pas` (hub and threaded `TDevice` command/register/signal bus); `uDeviceMMU.pas` (`TMemory64K`, `TMMUUnit`, `TSimpleMMUUnit`, `TBankedMMUUnit`); `uDeviceCPU.pas` (`TProcessorUnit<T>`, `T80xxProcessorUnit`/`T65xxProcessorUnit`, `CreateProcessorUnit`, `TryParseCPUModel`); `uDeviceVDU.pas`/`uDeviceSDU.pas` stubs; `uDAI.pas` DAI-specific MMU/devices (not wired to GUI config); `uConfig.pas`; `uMisc.pas` (loaders and trace formatting).
- CPU units: `uCPU_8080.pas` (`TCPU_8080`, base for `TCPU_8085`), `uCPU_8080U.pas`, `uCPU_8085.pas`, `uCPU_8085U.pas`, `uCPU_6502.pas` (`TCPU_6502`, `E65xxFamily` B6502/U6502/W65C02/R65C02), `uCPU_6502U.pas`, `uCPU_65C02R.pas`. Exception: `uCPU_65C02.pas` (WDC `TCPU_65C02`) lives in `src/pascal/vvComputer/`, not `lib/`; both directories are on project search paths.
- `src/pascal/vvComputer/toolkit/`: `uEmuCPM.pas` (`ITerminal`, `TStringTerminal`, `TScreenTerminal`, `TToolkitCPM`; intercepts reset `$0000` as HLT and BDOS `$0005` as RET, currently implementing only BDOS `$02` and `$09` console output with `$`-terminated strings) and LCL terminal forms `uTextTerminal`/`uGraphicTerminal` (+ `.lfm`).
- `src/pascal/cpmemu/cpmemu.lpr`: standalone console runner using `uCPU_8080`/`uCPU_8085` directly (keep it free of LCL and `uDeviceCPU`). No file arg runs a built-in CP/M stub; `-v`/`-vv` trace to `execution.log`; `-e` selects 8085 instead of 8080; `.COM` loads at `$0100`, `.PRG` starts with a 2-byte little-endian load address, and a path without extension defaults to `.PRG`.

## CPU dispatch codegen and device model
- `CPUTable_*.inc` (opcode metadata) generate `CPUDispatch_*.inc` via `python3 src/pascal/vvComputer/lib/gen_cpu_dispatch.py`. The generated files are included in every CPU's `ExecuteOpcode` and `Run`; do not hand-edit them. The generator requires every opcode in the 6502-family effective maps, merges `CPUTable_65C02W.inc` (WDC) or `CPUTable_65C02R.inc` (Rockwell) onto `CPUTable_65C02.inc`, and rejects a method assigned conflicting cycle values.
- Cycle accounting belongs in the `op_*` methods, not in dispatch: generated cases only call `op_*`, and `TCPU_ClassA.ExecuteOpcode` no longer adds `Result^.cycle`. Each method increments `FCycles` for its base cycles plus conditional/taken extras (conditional jumps/returns/branches use two increments). `op_IlgJmp`/`op_IlgCall`/`op_IlgRet` delegate to `op_JMP`/`op_CALL`/`op_RET`, which already increment, so do not add another. If one method needs different cycles for two opcodes (e.g. 8085 `op_NotSup3`/`op_NotSup5`), split it into separate methods instead of editing generated code.
- `Run`/`ExecuteOpcode` use the MMU's 16-entry page table (`MemPages`) when non-nil, otherwise `ReadMem`/`WriteMem` callbacks. Code hooks can rewrite `opcode` before execution; CP/M relies on this, so keep hook checks in both paths.
- `TDevice` is a `TThread` with `FreeOnTerminate := True` by default: set it to `False` (as `uDeviceCPU`/`uDeviceMMU` factories do) when owning/freeing devices manually. Under `-dUSE_LCL`, device/CPU logs are posted as `WM_DEVICE_MESSAGE`/`WM_CPU_TRACE`; without it they go to stderr. `TDevice.Wait` drives synchronous register/signal calls.
- MMU memory is 4 KB blocks (`BlockSize = 4096`): `TBankedMMUUnit` precreates RAM blocks 0..23, ROM blocks `65528..65535` (`0xFFF8..0xFFFF`), and identity pages 0..15. `LoadBanks` requires a file size that is a multiple of 4 KB and loads sequential blocks from a starting bank; `LoadPRG` reads the 2-byte LE load address; `LoadBIN` writes at a fixed address.

## Runtime gotchas
- `FindEmulatorIni` checks only exe dir, exe dir/config, then cwd/config. To use the bundled config, launch the GUI with cwd `src/pascal/vvComputer` (or copy/place `emulator.ini` beside the binary or in `config/` beside it). Relative ROM entries resolve against config dir, exe dir, then cwd.
- `ROMDir` is scanned non-recursively for `bank_????.bin`; bank is inferred from the `XXXX` hex in the filename, and `LoadBanks` loads 4 KB per bank. Missing ROMs/ROM dir only log `ROMs MISSING!` (no crash); no ROM data is checked in.
- GUI Run accepts `.PRG` (embedded load address) or `.COM` (loaded at `$0100`). `TScreenTerminal.Create` writes `crt.out` in cwd; `cpmemu` always creates/truncates `execution.log` in cwd (empty unless `-v`/`-vv`). Root `execution.log` is tracked in git, so avoid committing trace noise.
- `fonts/` holds fonts required by some video drivers; install/consult `fonts/README.md` for licenses.
- `src/assembler/808x/*.8080.asm` are RetroAssembler sources (not FPC, RetroAssembler not included); `test_FFFF.8080.asm` is the bank `$FFFF` boot loader, `mcpm_FFFF.8080.asm` produces a 4 KB HLT-filled bank.

## Conventions
- All sources use the AGPL-3.0 header (Enrico Croce, 2020-2026); keep it on new/edited files.
- Prefer `FreeAndNil(var)` over `obj.Free`. For forms, keep `.pas`/`.lfm` pairs instead of code-only forms.
- `.gitignore` ignores `backup/*`, `*.bak`, `*.lps`, `*.prg`, `**/compile.bat`, and the per-project build dirs (`src/pascal/vvComputer/vvComputer/`, `src/pascal/tests/vvTests/`, `src/pascal/cpmemu/cpmemu/`). Do not commit build artifacts.
