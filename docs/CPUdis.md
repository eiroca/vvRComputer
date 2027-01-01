# CPUdis disassembler CLI

Build the standalone console disassembler with:

```sh
lazbuild src/pascal/CPUdis/CPUdis.lpi
```

The executable is written to `src/pascal/CPUdis/CPUdis/Default/CPUdis` (or
under `$BUILD_PATH` when set). Usage:

```sh
CPUdis -c <cpu> [-a <addr>] [-e <addr>] [-o <file>] [--spec <name|path>] [--entry <addr[,addr...]>] <input>
CPUdis -h | --help
```

- `-c <cpu>` (required): `8080`, `8085`, `8080U`, `8085U`, `6502`, `6502U`,
  `R65C02`, `W65C02` and the aliases accepted by the emulator (`intel8080`,
  `u6502`, `65c02r`, ...)
- `-a <addr>`: start address (hex, `$`/`0x` prefixes allowed); required for
  `.bin` files and overrides embedded start addresses
- `-e <addr>`: inclusive end address; defaults to the embedded end or last
  loaded byte
- `-o <file>`: write the listing to a file instead of stdout
- `--entry <addr[,addr...]>`: optional additional code entry point(s) besides
  the effective start address. The option may be repeated, accepts
  comma-separated addresses using the same syntax as `-a`/`-e`, and
  deduplicates repeated addresses. Extra entries are decoded as code roots even
  after returns/jumps or inside otherwise non-code bytes and receive a symbol
  name or `Lxxxx` label. Malformed, out-of-range, or unloaded entries report a
  diagnostic on stderr and exit non-zero before emitting a listing. Without
  `--entry` behavior is unchanged.
- `--spec <name|path>`: apply decoding rules from a spec folder. If the value is
  an existing directory it is used directly; otherwise it is resolved as
  `spec/<name>` from the current directory or next to the executable.
  - `SymbolTable`: `NAME = VALUE` entries (`$`/`0x` hex or decimal, `;`
    comments) replace matching 16-bit address operands and labels; 8-bit
    immediates are left unchanged. The literal width is significant: `$00` is
    a byte symbol and does not match a 16-bit `$0000` operand, while `$0000`
    is a word symbol and matches 16-bit operands/labels. Odd-width hex
    literals are still accepted as byte/word and reported as warnings on
    stderr (for example `$1` is treated as a warned byte and `$123` as a
    warned word). Referenced addresses outside the range are emitted as
    `.equ` definitions (for example `FILLMEM .equ $ED54` and
    `CALL	FILLMEM`).
  - `Macros`: `.macro NAME(params)` ... `.endmacro` definitions match
    instruction/`.byte` sequences and emit RetroAssembler-compatible macro calls
    with a trailing comment listing every consumed byte (for example
    `	DAI_ROMCall5($18)	; 0103: EF 18`); definitions for used macros are
    included in the output so it reassembles. Parameters may be typed
    `byte`, `character`, `word`, `string`, or `code`; `code` parameters match
    16-bit addresses, format as a symbol or label when in range (otherwise
    `$XXXX`), and add in-range loaded targets as additional code entry roots
    that are decoded even after terminators or data.
  - Comma-separated operands and multiple macro arguments use a comma followed
    by a single space (for example `	MVI	A, $41` and `	NAME($01, $02)`).
    `string` parameters render as a symbol name when available or the generated
    label `Lxxxx` (for example `	DAI_print(L0419)	; 0404: 21 19 04 CD 32 DB`),
    and address a length-prefixed string. String data is emitted with the
    built-in `Text_MSG`/`Text_STR` macros at its original address and skipped
    from instruction decoding: `Text_MSG("...")` when the text ends with `\r`
    (the CR is stripped from the argument because the macro appends it), and
    `Text_STR("...")` otherwise; the definitions of used string macros are
    included in the prologue. String blocks are emitted directly on the line
    after the preceding output without a blank separator line. For example
    `L0419	Text_MSG("Hello world!")	; 0419: 0D ... 0D` or
    `L0419	Text_STR("A")	; 0419: 01 41`.
  - Rules apply to normal machine-code listings and hybrid DAI BASIC
    machine-code sections; without `--spec` no symbol/macro rules are applied,
    but the listing still uses the RetroAssembler format below.
- `-h`, `--help`: print usage, options and supported input formats, then exit
  successfully without requiring an input file or `-c`

Decoding does not fall through after unconditional return instructions
(`RET`, `RTS`, `RTI`) or unconditional jumps (`JMP`, `PCHL`): following bytes
are emitted as data (`.byte` or `.ds`) unless they are reachable as a code
target or listed with `--entry`. Conditional returns (`RZ`, `RNZ`, `RC`,
`RNC`, `RP`, `RM`, `RPE`, `RPO`) keep linear fallthrough. When a decoded direct
store (`STA`, `SHLD`, `STX`, `STY`, `STZ`) writes into decoded instruction or
macro bytes, analysis detects self-modifying code, annotates both sides in
the listing with `; WARNING: self-modifying code: writes ...` before each
modifying instruction and `; WARNING: self-modifying code: modified by ...`
before each modified instruction, and switches to gray-zone traversal:
decoding continues past unconditional terminators, and runs of two or more
zero bytes at gray-zone instruction boundaries are emitted as `.ds` rather
than `NOP` while other instructions continue to decode. Self-modifying code
does not emit a warning on stderr; other warnings (out-of-range strings,
symbol width) remain on stderr. Non-self-modifying listings keep the normal
terminator behavior and receive no SMC comments. Non-code loaded bytes
that form runs of two or more consecutive `$00` bytes are emitted as
`	.ds	<length>, $00	; ADDR: BYTES` instead of individual `.byte $00` lines;
isolated zeros and non-zero data remain `.byte`, and code bytes (including
valid `$00` opcodes such as `NOP`) are never collapsed. Runs of more than 4
consecutive `.byte` data bytes are grouped into `.byte` lines of up to 8
comma-separated `$XX` values with a combined byte comment; runs of 4 or fewer
keep one value per line.

Machine-code listings are RetroAssembler-compatible source with `.target`,
`.format`, and `.org` directives, a `Main:` label at the entry point (the
effective start address for normal inputs or each `CALLM` target for hybrid DAI
BASIC files), labels/`.equ` definitions, and trailing byte comments:

```asm
.target "8080"
.format "bin"
.org $0100

FILLMEM .equ $ED54

Main:
	MVI	A, $41	; 0100: 3E 41
	CALL	FILLMEM	; 0102: CD 54 ED
	HLT		; 0105: 76
```

Instructions without operands use two tabs between mnemonic and the trailing
comment (for example `	RAL		; 052F: 17`). `.format` follows the input type (`.prg` uses `prg`, `.sbin` uses `sbin`,
otherwise `bin`). Unsupported opcodes and trailing partial instruction bytes
are preserved as `.byte` directives so the disassembled range round-trips
byte-for-byte when assembled with RetroAssembler.

Supported inputs:

- `.bin`: raw bytes loaded at `-a`
- `.sbin` / `.prg`: 2-byte little-endian start address header followed by the
  payload
- `.com`: loaded at `$0100`
- `.dai`: DAI cassette binary files (`$31`) use their embedded start address
  and content range; DAI BASIC files (`$30`) are decoded to BASIC source with
  `DTcli` and, for hybrid programs containing `CALLM`, the machine code is
  disassembled from each `CALLM` target (mapped at program base `$03EC`), with any `--entry` addresses inside a section used as additional code roots.
  Pure BASIC programs print source only; out-of-range `CALLM` targets are
  reported on stderr and skipped.
- `.wav`: converted to a temporary `.dai` with `DTcli` and processed like a
  `.dai` file; temporary files are removed afterwards

DAI BASIC decoding and WAV conversion require the external `DTcli` tool from
DAI-Tools on `PATH` (or next to `CPUdis`, or set `CPUDIS_DTCLI` to its path).
Without `DTcli`, machine-code formats still work but `.wav` and `.dai` BASIC
inputs report a missing-converter error. Examples:

```sh
CPUdis --help
CPUdis -c 8080 examples/8080/helloworld.com
CPUdis -c 8080 -a 0100 -e 0110 -o listing.txt program.bin
CPUdis -c 8080 examples/DAI/prog/helloworld.dai
CPUdis -c 8080 --spec DAI examples/DAI/prog/helloworld.dai
CPUdis -c 8080 --spec spec/DAI -a 0100 -e 0110 program.bin
```

The disassembly output can be reassembled with RetroAssembler to verify the
round-trip (the unit tests do this when RetroAssembler is available):

```sh
CPUdis -c 8080 examples/DAI/prog/helloworld.prg > helloworld.asm
dotnet --roll-forward Major "$HOME/tools/retroassembler/retroassembler.dll" \
  helloworld.asm helloworld.prg
cmp examples/DAI/prog/helloworld.prg helloworld.prg
```

The same library is documented in `AGENTS.md` (`uDisasm.pas`,
`uDisasmSpec.pas`) and used by both CPUdis and the GUI Disassemble action.
