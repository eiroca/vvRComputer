# Virtual Vintage Retro Computer

## Simulator of computer

CPU supported:
 - 8080 / 8080U / 8085 / 8085U
 - 6502 / 65C02 (Rockwell and WDC variants)

Video Card supported:
 - Generic video device stub

Audio Card supported:
 - Generic sound device stub

Sound output uses the native Free Pascal `openal` unit and links against
OpenAL. Required OpenAL dependency by platform:

- **Linux**: install the OpenAL development package, which provides the
  `libopenal.so` link needed by the Pascal linker:
  - Fedora/RHEL: `sudo dnf install openal-soft-devel`
  - Debian/Ubuntu: `sudo apt install libopenal-dev`
- **Windows**: install the OpenAL Soft Windows runtime and provide
  `openal32.dll` (matching the executable architecture) next to
  `vvComputer.exe` or in `PATH`. The runtime is included in the official
  OpenAL Soft Windows binaries.
- **macOS**: no additional package is needed; macOS provides the system
  `OpenAL.framework` used by the Pascal `openal` unit.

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
CPM_emulation = 1
ROMDir = ROMs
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
- `ResetAddress`: address where the CPU starts on first boot and after reset (default: `$0000`; DAI uses `$0000` with hardware address-line inversion that fetches the ROM bootstrap from `$C000`)
- `Console Mode`: if `1`, at startup skip reset and run the `AutoStart` program directly (default: `0`)
- `AutoStart`: program loaded and run when `Console Mode = 1` (default: `autostart.prg`; empty disables; DAI uses `Progs/autostart.prg`)
- `VDU`: video device type (`Generic` or `None`)
- `SDU` / `SPU`: sound device type (`Generic` or `None`)
- `CPM_emulation`: enable CP/M BDOS console interception where supported
- `video_mode`: `graphic` (default) or `test`; shows only the Video or Terminal tab
- `DCE`: enable DAI DCE bus/8255 PIO and SD-card interface (default: 1)
- `SDDir`: directory mapped as DAI DCE SD-card root
- `ROMDir`: directory containing `bank_XXXX.bin` files (defaults to `ROMs`)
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
ResetAddress = $0000
Console Mode = 0
Speed = 2
VDU = DAI
SDU = DAI
CPM_emulation = 0
DCE = 0
AutoStart = Progs/autostart.prg
ROMDir = ROMs
SDDir = Disks
```

DAI-specific notes:

- `ROMDir` defaults to `ROMs` and expects `dai.bin`, `dai00..03.bin` and
  optionally `daiio.bin`; `nch.bin` is the character font used by the DAI video
  renderer. The DAI machine folder also contains the `Disks`, `Tapes` and
  `Progs` directories (used for `SDDir` and program storage).
- With `Console Mode = 1` the reset is skipped at startup and the `AutoStart`
  program is loaded and executed directly (the screenshot shows
  `config/DAI/Progs/autostart.prg`).
- At power-on/reset the 8080 starts at logical `$0000`, while the DAI hardware
  inverts address lines A14/A15 until the CPU first produces an address `>=
  $8000`. The first fetches therefore read the ROM bootstrap at `$C000`; the
  bundled configuration keeps `ResetAddress = $0000`.
- `DCE = 0` in the bundled configuration uses the plain DAI firmware; with
  `DCE = 1` the DCE bus/8255 PIO is enabled and maps `SDDir` as the SD-card
  root (SD-DOS).
- The DAI I/O map includes the AM9511 FPU (`TDAIFPU`), exposed as an `AM9511`
  device in the Device tab and reset through the device hub.
- `Speed = 2` sets the emulated CPU speed for the global throttle (which can be
  toggled at runtime with the **Throttle to 2 MHz** checkbox in **Tools**).

### Cassette tapes (`.dai` and `.wav`)

The DAI cassette deck is emulated through `$FD00` bit 7 (cassette input) and
`$FD06` (output bit and motor control). The emulator accepts raw `.dai` tape
images and WAV recordings in the format used by DAI-Tools (16-bit mono PCM,
44100 Hz). The firmware drives the motor and decodes the tape bit by bit.

To load `helloworld.dai`:

1. Start the emulator from `src/pascal/vvComputer` so that the bundled DAI
   configuration and ROMs are found:

   ```sh
   cd src/pascal/vvComputer
   ./vvComputer/Default/vvComputer
   ```

2. Start the DAI (with `Run = DAI` in `emulator.ini`, or from
   **File > Start a ...**). At the DAI start screen press **Space** to reach
   the BASIC prompt.
3. Open the **Commands** tab, choose `../../../examples/DAI/helloworld.dai`
   (or use the file picker) and click **Load**. The status line shows the
   loaded file and its duration.
4. With the default configuration (`DCE = 0`) the plain DAI firmware uses the
   cassette routines directly at the BASIC prompt; type `LOAD` and press
   **Return**. With `DCE = 1` and `daiio.bin` present, the DAI starts with
   SD-DOS active: type `TAP` and press **Return** to select the cassette
   routines (`SDC` switches back to the SD card) before `LOAD`.
5. The firmware starts the cassette motor, searches for the leader and reads
   the file. With the default **Fast load** option in the **Settings** tab, the
   CPU throttle is bypassed while the tape motor is running: tape timing stays
   locked to the emulated CPU cycles, so the file loads much faster and
   playback returns to 2 MHz as soon as the motor stops. Uncheck **Fast load**
   to load at real-time DAI speed.
6. When the load has finished, type `RUN` and press **Return** to execute the
   program.

**Rewind** returns the tape to the beginning, and **Eject** unloads it. Starting
a new `LOAD` also rewinds automatically if the tape is not at the beginning.
The same procedure works with `examples/DAI/helloworld.wav`.

## Features

![Small video](docs/vvComputer.mp4)

### Tracing

![Tracing](docs/tracing.png)

### Disassembling

![Disassembling](docs/disassemble.png)

The Disassemble action uses the shared LCL-free disassembly library
(`src/pascal/vvComputer/lib/uDisasm.pas` and `uDisasmSpec.pas`) and emits
RetroAssembler-compatible source in `mTools`, including `.target`, `.format`,
`.org`, the `Main:` entry label, `; ADDR: BYTES` trace comments, reference
labels/`.equ` definitions, and the same instruction/macro/string formatting as
CPUdis. The legacy reference and memory-map dump sections are no longer emitted.
The standalone CPUdis CLI and its decoding rules are documented in
[docs/CPUdis.md](docs/CPUdis.md).

## Building

Build the GUI application with:

```sh
lazbuild src/pascal/vvComputer/vvComputer.lpi
```

## CPM emu CLI

The console CP/M emulator is available in `src/pascal/cpmemu/cpmemu.lpi`, and
the unit test suite in `src/pascal/tests/vvTests.lpi`.

## CPUdis disassembler CLI

CPUdis build/usage, options, decode rules, input formats, and RetroAssembler
round-trip verification are documented in [docs/CPUdis.md](docs/CPUdis.md).
The same shared disassembly library also powers the GUI Disassemble action.

