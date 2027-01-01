# Proposal

## Why

The DAI does not reset the 8080 directly into `$C000`: the processor resets at `$0000`, while hardware briefly inverts the two high address lines so the reset fetch reads the ROM bootstrap at `$C000`. The emulator currently starts the CPU at `$C000` via configuration, which hides this hardware behavior and differs from a real DAI at power-on or after reset.

## What Changes

- Reset the DAI CPU at logical address `$0000` instead of configuring `$C000` as the reset address.
- Emulate the DAI bootstrap address latch: while armed after reset, CPU-produced addresses below `$8000` are presented to memory with the top two address bits inverted (`address xor $C000`).
- Disarm the latch on the first CPU-produced address of `$8000` or greater; that access and all later accesses use the unmodified address.
- Re-arm the latch on DAI reset.
- Keep physical memory accesses (video, debugging/memory views, device accesses) outside the CPU address latch and ensure they do not disarm it.
- Update the DAI configuration, documentation, and tests for the `$0000` reset start and bootstrap mapping.

## Capabilities

### New Capabilities

- `dai-reset-bootstrap`: DAI reset-time CPU address inversion and boot flow from logical `$0000` to the `$C000` ROM bootstrap.

### Modified Capabilities

## Impact

- DAI MMU/CPU integration (`src/pascal/vvComputer/lib/DAI/uDAIMMU.pas`, CPU memory access/reset path in `lib/uCPU*.pas` and `lib/uDeviceCPU.pas`).
- DAI reset address constant and bundled configuration (`lib/DAI/uDAI.pas`, `config/DAI/config.ini`).
- Documentation (`README.md`) and unit tests (`src/pascal/tests/lib/TestDAI.pas`, related CPU/MMU tests).
- Generic non-DAI machines and their configurable reset addresses are unaffected.
