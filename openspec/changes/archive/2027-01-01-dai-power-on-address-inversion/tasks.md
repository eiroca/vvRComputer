# Tasks

## 1. CPU address-map plumbing

- [x] 1.1 Add an optional CPU address-map hook applied to actual execution reads, writes, and fetches before page-table lookup, plus a reset notification invoked by CPU reset paths; verify with a CPU unit test that a synthetic mapper redirects fetches/reads/writes and that non-mapped CPUs keep identity behavior.
- [x] 1.2 Add a side-effect-free peek read path for CPU status, disassembly, debugger, and export lookups so they bypass the address-map hook and latch side effects; verify existing CPU/device tests pass and add a test proving peek reads do not call the mapper.

## 2. DAI reset bootstrap

- [x] 2.1 Implement the DAI bootstrap latch in `TDAIMMU`: arm on reset, invert addresses below `$8000` with `xor $C000`, disarm before the first access at `$8000` or above, and wire the mapper/reset hooks automatically for DAI CPU+MMU pairs; verify with `TTestDAI` unit tests for low fetch/read/write mapping and disarm-on-high behavior.
- [x] 2.2 Ensure DAI reset paths re-arm the latch after it has been disarmed, covering MMU/hub reset and direct CPU Hard Reset; verify with `TTestDAI` reset tests including a second reset after a bootstrap jump.
- [x] 2.3 Update `DAI_RESET_ADDR`, `config/DAI/config.ini`, the existing DAI reset test, and README notes to use logical reset address `$0000` with hardware bootstrap; verify the test config assertions and a `grep`/review for stale `$C000` DAI reset documentation.
- [x] 2.4 Add DAI integration tests using synthetic ROM bytes (`$C3 $19 $C7` at `$C000`) and physical debug accesses proving boot from PC `$0000` reaches PC `$C719`, subsequent low accesses stay physical, and debug/video-style physical reads neither redirect nor disarm the latch; verify `BUILD_PATH=/tmp/vvbuild-tests/ lazbuild src/pascal/tests/vvTests.lpi` and run the `TTestDAI` suite.

## 3. Integration verification

- [x] 3.1 Rebuild the GUI with `BUILD_PATH=/tmp/vvbuild-ui/ lazbuild src/pascal/vvComputer/vvComputer.lpi` and run the full FPCUnit suite with no arguments; verify the build succeeds and all tests pass.
