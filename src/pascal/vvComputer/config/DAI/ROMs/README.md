# DAI ROMs

The original DAI ROM files are not included in this release package.
Place the following files in this directory to run the DAI Personal Computer:

- `dai.bin`    - main DAI firmware ($C000-$DFFF)
- `dai00.bin`  - banked ROM 0 ($E000-$EFFF)
- `dai01.bin`  - banked ROM 1 ($E000-$EFFF)
- `dai02.bin`  - banked ROM 2 ($E000-$EFFF)
- `dai03.bin`  - banked ROM 3 ($E000-$EFFF)
- `daiio.bin`  - optional DCE/SD-DOS I/O ROM ($F000-$F7FF); needed for DCE=1/SD-DOS
- `nch.bin`    - DAI video character font used by the video renderer

Generic/Banked machines also use this directory as ROMDir and load
`bank_XXXX.bin` files (4 KB per bank, XXXX = bank number in hex), if configured.
