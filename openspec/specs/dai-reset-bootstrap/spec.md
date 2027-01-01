# dai-reset-bootstrap Specification

## Purpose

Defines DAI reset-time CPU address handling: the processor starts at logical `$0000` while hardware briefly inverts the top two address lines so bootstrap fetches reach the ROM at `$C000`, until the processor first emits an address at or above `$8000`.

## Requirements

### Requirement: DAI reset starts CPU at logical zero
On DAI power-on and reset, the CPU SHALL start with `PC` at `$0000`, and the DAI default configuration SHALL use `$0000` as the reset address instead of jumping directly to `$C000`.

#### Scenario: Reset starts at zero
- **WHEN** the DAI is powered on or reset
- **THEN** the CPU starts execution with `PC` at `$0000`

#### Scenario: Bundled DAI configuration uses zero
- **WHEN** the bundled DAI configuration is loaded
- **THEN** its reset address is `$0000`

### Requirement: Bootstrap address inversion
While the DAI reset bootstrap latch is armed, every CPU-produced memory address below `$8000` SHALL address physical memory with the top two address bits inverted, mapping CPU address `A` to physical address `A xor $C000`, for instruction fetches and data reads or writes.

#### Scenario: Reset fetch reaches ROM bootstrap
- **WHEN** the CPU fetches the first instruction byte at logical `$0000` while the latch is armed
- **THEN** memory access is redirected to physical `$C000`

#### Scenario: Sequential low fetches stay redirected
- **WHEN** the CPU fetches bytes at logical `$0001` and `$0002` while the latch is armed
- **THEN** memory accesses are redirected to physical `$C001` and `$C002`

#### Scenario: Low data access is redirected
- **WHEN** the CPU reads or writes logical address `$4000` while the latch is armed
- **THEN** the access targets physical address `$8000`

### Requirement: Latch disarms on first high CPU address
On the first CPU-produced memory address of `$8000` or greater after reset, the bootstrap latch SHALL disarm before that access reaches memory, and that access and all later accesses SHALL use unmodified addresses until the next reset.

#### Scenario: Jump target disarms latch
- **WHEN** the CPU fetches its first instruction from logical `$C719` after reading the bootstrap at `$C000..$C002`
- **THEN** the fetch accesses physical `$C719` and subsequent accesses are unmapped

#### Scenario: Subsequent low access is not inverted
- **WHEN** the latch has been disarmed and the CPU next accesses logical `$0000`
- **THEN** the access targets physical `$0000`

### Requirement: Reset rearms address inversion
Every DAI reset SHALL re-arm the bootstrap latch and return the CPU reset start to logical `$0000`.

#### Scenario: Reset after latch disarmed
- **WHEN** the DAI is reset after the bootstrap latch has already disarmed
- **THEN** the CPU starts at `$0000` and its first low fetch is redirected to `$C000` again

### Requirement: Physical and debug accesses bypass bootstrap latch
Memory accesses not originating from the CPU execution bus, including debugger, memory dump, disassembly, and video/device accesses, SHALL use physical addresses directly and SHALL NOT change the bootstrap latch state.

#### Scenario: Debug read does not disarm latch
- **WHEN** a debugger reads physical `$C000` while the bootstrap latch is armed
- **THEN** the read returns ROM data and the latch remains armed

#### Scenario: Debug read is not redirected
- **WHEN** a debugger reads logical address `$0000` while the bootstrap latch is armed
- **THEN** the read returns the byte at physical `$0000` without inversion
