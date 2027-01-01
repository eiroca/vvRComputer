# Design

## Context

See `proposal.md` - Why. Today `FDevice` assigns `aConfig.ResetAddress` directly to the CPU, and `config/DAI/config.ini` sets `ResetAddress = $C000`; `TCPU_8080.Reset` loads `PC` from that property. CPU memory accesses use `TCPU_ClassA.ReadMemFast` / `WriteMemFast`, which first consult the MMU page table and fall back to the MMU mapped-read/write callbacks. `TDAIMMU` currently exposes identity page tables over its physical memory map.

The real DAI reset ROM at physical `$C000` begins with `JMP $C719`: the CPU starts at `$0000`, the inverted address lines make the first three fetches read `$C000..$C002`, and the jump target `$C719` disarms the inversion latch because it is `>= $8000`.

## Goals / Non-Goals

**Goals:**
- Model the reset bootstrap with `PC = $0000` and CPU-bus address inversion.
- Keep the latch behavior on the CPU-produced address path, including fetches and data reads/writes.
- Preserve the DAI identity page-table fast path and keep non-CPU accesses physical.

**Non-Goals:**
- Changing generic reset behavior or `ResetAddress` semantics for non-DAI machines.
- Modeling analog gate delays, bus timing, or the schematic signal beyond the armed/disarmed latch behavior.
- Changing DAI video/device physical addressing or adding hardware bootstrap controls to the UI.

## Decisions

- **Reset address becomes `$0000` for DAI.** Update `DAI_RESET_ADDR`, the bundled `config/DAI/config.ini`, README, and the DAI reset test. The existing generic `ResetAddress` setting remains available for other machines.
- **Translate at the CPU memory-access boundary, before page-table lookup.** Add an optional CPU address-map callback to the 8080/class-A memory path. DAI installs a callback that keeps a latch armed after reset. While armed, an address `< $8000` is returned as `address xor $C000`; an address `>= $8000` first disarms the latch and is returned unchanged. Because translation happens before the existing physical page-table lookup, the current `TDAIMMU` read/write page tables and fast path remain valid (for example logical `$0000` maps to physical `$C000`, which page 12 resolves to ROM; logical `$4000` maps to `$8000`, which page 8 resolves to RAM). Writes that map to ROM pages still take the existing slow path and are ignored.
  - Alternative considered: swap DAI page tables while armed. Rejected because mixed pages such as `$F000-$FFFF` cannot be represented by one page entry and because detecting the first high CPU access through slow-path callbacks risks debugger reads changing latch state.
- **Side-effect-free debug/status reads.** Add/use a non-mapped peek read path for `UpdateCPUStatus`, disassembly, and debugger/export lookups; these must not run the latch callback. Physical MMU access (`readMemory`/`writeMemory`) also stays unchanged, so memory dumps, video, and devices cannot disarm or observe inversion. Actual instruction execution continues through the mapped path.
- **Reset notification.** Reset the DAI latch to armed on DAI MMU reset and on CPU reset paths used by device reset and Hard Reset; direct CPU reset must notify the mapper rather than relying only on hub reset ordering. The existing Soft Reset (`SoftResetCPU`, an IRQ/RST path) remains ordinary CPU behavior and does not re-arm the hardware bootstrap latch.
- **Callback installation.** Expose the address-map/reset hooks through the MMU/CPU wiring in `uDeviceCPU.pas` so any created DAI CPU+MMU pair gets them automatically, including unit tests; avoid DAI-specific branches in the GUI where possible.

## Risks / Trade-offs

- [Per-access mapping overhead on the CPU hot path] → Gate the callback with a simple nil/boolean check and inline translation; only DAI instances install a non-nil mapper, and page-table fast access remains unchanged.
- [Debugger or trace reads accidentally disarming the latch] → Route status/disassembly/debug reads through the side-effect-free peek path and add tests that read `$0000`/`$C000` while armed without changing latch state.
- [Reset ordering leaves the latch armed only on one reset path] → Re-arm from both the MMU reset hook and CPU reset notification, and cover power-on/device reset plus Hard Reset in tests.
- [Existing DAI tests assume `ResetAddress = $C000`] → Update those assertions and add focused bootstrap tests with synthetic ROM bytes and the real `JMP` sequence.

## Migration Plan

Not applicable: no persisted state or data migration. Existing DAI users get the corrected reset start from the bundled config and emulation code; custom DAI configs that explicitly set `ResetAddress = $C000` should be updated to `$0000`.
