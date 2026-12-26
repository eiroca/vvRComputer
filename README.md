# Virtual Vintage Retro Computer

## Simulator of computer

CPU supported:
 - 8080 / 8080U / 8085 / 8085U
 - 6502 / 65C02 (Rockwell and WDC variants)

Video Card supported:
 - Generic video device stub

Audio Card supported:
 - Generic sound device stub

![vvComputer](docs/vvComputer.mp4)

## Emulator configuration

Generic emulator settings are stored in an `emulator.ini` file (for example
`Run`). Emulated computers are defined in subfolders of the configuration
directory, each containing a `config.ini` file with a section that has a `CPU`
key. Every such section defines a computer shown in **File > Start a ...**:

`config/Generic 8080/config.ini`:

```ini
[Generic 8080]
Name = Generic 8080
MMU = Generic
CPU = 8080
VDU = Generic
SDU = Generic
CPM = 1
ROMDir = ROMS
```

`emulator.ini`:

```ini
Run = DAI
Throttle = 1
```

Global settings:

- `Run`: computer started automatically at startup
- `Throttle`: limit emulated CPU to real speed globally (`Throttle = 1` for 2 MHz, default: 0 = full speed); it can be toggled at runtime with the **Throttle** checkbox in the **Tools** tab

The configuration can also be changed at runtime from **File > Load Config**.

Supported keys:

- `Name`: name shown in the menu (defaults to the section name)
- `MMU`: memory management unit type (`Generic` / `Banked`)
- `CPU`: `8080`, `8080U`, `8085`, `8085U`, `6502`, `6502U`, `R65C02`, `W65C02`
- `Speed`: CPU speed in MHz (default: 1)
- `ResetAddress`: address where the CPU starts on first boot and after reset (default: `$0000`; DAI uses `$C000`)
- `Console Mode`: if `1`, at startup skip reset and run the `AutoStart` program directly (default: `0`)
- `AutoStart`: program loaded and run when `Console Mode = 1` (default: `autostart.prg`; empty disables)
- `VDU`: video device type (`Generic` or `None`)
- `SDU` / `SPU`: sound device type (`Generic` or `None`)
- `CPM`: enable CP/M BDOS console interception where supported
- `DCE`: enable DAI DCE bus/8255 PIO and SD-card interface (default: 1)
- `SDDir`: directory mapped as DAI DCE SD-card root
- `ROMDir`: directory containing `bank_XXXX.bin` files (defaults to `ROMS`)
- `ROM` / `ROMBank` and `ROM0..N` / `ROM0Bank..NBank`: explicit ROM files
  and their banks; when the bank is omitted it is inferred from `bank_XXXX.bin`

An example configuration is provided in `src/pascal/vvComputer/config/`.

## DAI Personal Computer

The emulator includes specific support for the **DAI Personal Computer**
(8080 CPU at 2 MHz) with its own MMU, DAI video, sound and I/O devices, the
AM9511 math processor and the DCE bus/8255 PIO with SD-card interface.

![DAI Personal Computer running autostart.prg](docs/dai.png)

Example configuration in `config/DAI/config.ini`:

```ini
[DAI]
Name = DAI Personal Computer
MMU = DAI
CPU = 8080
ResetAddress = $C000
Console Mode = 0
Speed = 2
VDU = DAI
SDU = DAI
CPM = 0
DCE = 1
AutoStart = autostart.prg
ROMDir = ROMS
SDDir = Disk
```

DAI-specific notes:

- `ROMDir` defaults to `ROMS` and expects `dai.bin`, `dai00..03.bin` and
  optionally `daiio.bin`; `nch.bin` is the character font used by the DAI video
  renderer.
- With `Console Mode = 1` the reset is skipped at startup and the `AutoStart`
  program is loaded and executed directly (the screenshot shows
  `config/DAI/autostart.prg`).
- `DCE = 1` enables the DCE bus/8255 PIO and maps `SDDir` as the SD-card root.
- The DAI I/O map includes the AM9511 FPU (`TDAIFPU`), exposed as an `AM9511`
  device in the Device tab and reset through the device hub.
- `Speed = 2` sets the emulated CPU speed for the global throttle (which can be
  toggled at runtime with the **Throttle to 2 MHz** checkbox in **Tools**).

## Logging

Logs are written with Free Pascal `TEventLog` through the thread-safe rotating
wrapper `TSafeRotatingLogger` (`src/pascal/vvComputer/ext/SafeRotatingLog.pas`).
The GUI writes `vvComputer.log` in the current directory, while `cpmemu` writes
its CPU trace to `execution.log` in the current directory. Rotated backups use
numeric suffixes (`.1`, `.2`, ...).

## Display

The emulator device form has an embedded **Display** text terminal.

## Features

### Tracing

![Tracing](docs/tracing.png)

### Disassembling

![Disassembling](docs/disassemble.png)

## Building

Build the GUI application with:

```sh
lazbuild src/pascal/vvComputer/vvComputer.lpi
```

The console CP/M emulator is available in `src/pascal/cpmemu/cpmemu.lpi`, and
the unit test suite in `src/pascal/tests/vvTests.lpi`.
