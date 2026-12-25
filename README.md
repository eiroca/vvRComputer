# Virtual Vintage Retro Computer

## Simulator of computer

CPU supported:
 - 8080 / 8080U / 8085 / 8085U
 - 6502 / 65C02 (Rockwell and WDC variants)

Video Card supported:
 - Generic video device stub

Audio Card supported:
 - Generic sound device stub

## Emulator configuration

Emulated computers are defined in an `emulator.ini` file.
The configuration can also be changed at runtime from **File > Load Config**.
Each section containing a `CPU` key defines a computer shown in
**File > Start a ...**:

```ini
[Generic 8080]
Name = Generic 8080
MMU = Generic
CPU = 8080
VDU = Generic
SDU = Generic
CPM = 1
ROMDir = ROM
```

Supported keys:

- `Name`: name shown in the menu (defaults to the section name)
- `MMU`: memory management unit type (`Generic` / `Banked`)
- `CPU`: `8080`, `8080U`, `8085`, `8085U`, `6502`, `6502U`, `R65C02`, `W65C02`
- `VDU`: video device type (`Generic` or `None`)
- `SDU` / `SPU`: sound device type (`Generic` or `None`)
- `CPM`: enable CP/M BDOS console interception where supported
- `DCE`: enable DAI DCE bus/8255 PIO and SD-card interface (default: 1)
- `SDDir`: directory mapped as DAI DCE SD-card root
- `Throttle`: limit emulated CPU to real speed (`Throttle = 1` for 2 MHz, default: 0 = full speed)
- `ROMDir`: directory containing `bank_XXXX.bin` files (defaults to `ROM`)
- `ROM` / `ROMBank` and `ROM0..N` / `ROM0Bank..NBank`: explicit ROM files
  and their banks; when the bank is omitted it is inferred from `bank_XXXX.bin`

An example configuration is provided in `src/pascal/vvComputer/config/emulator.ini`.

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
