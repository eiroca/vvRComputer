# Spec Delta

## Purpose

Defines the behavior of CPUdis, a command-line disassembler that turns CPU program files (raw binaries, load-address formats, CP/M programs, and DAI cassette/audio/BASIC files) into text listings on stdout or in an output file.

## ADDED Requirements

### Requirement: Command-line options
The CPUdis CLI SHALL accept one positional input file and the options `-c <cpu>` (required), `-a <addr>` (optional start address), `-e <addr>` (optional end address), and `-o <file>` (optional output file). Missing required input or `-c`, unknown options, unknown CPU models, and unreadable input files SHALL produce a diagnostic on stderr and a non-zero exit code.

#### Scenario: Successful invocation
- **WHEN** CPUdis is invoked as `CPUdis -c 8080 -a 0100 program.bin`
- **THEN** it exits with code 0 and prints the disassembly listing on stdout

#### Scenario: Missing CPU option
- **WHEN** CPUdis is invoked with an input file but without `-c`
- **THEN** it exits non-zero and reports the missing CPU option on stderr

#### Scenario: Unknown CPU model
- **WHEN** `-c` names a CPU model not supported by the emulator
- **THEN** it exits non-zero with a diagnostic naming the invalid CPU

#### Scenario: Unknown option
- **WHEN** an unrecognized option is passed
- **THEN** it exits non-zero with a usage or unknown-option diagnostic

### Requirement: Output destination
CPUdis SHALL write the listing to stdout by default, and to the file named by `-o` when provided. Invalid combinations of options SHALL fail before writing a listing.

#### Scenario: Default stdout output
- **WHEN** `-o` is omitted
- **THEN** the listing is written to stdout

#### Scenario: Output file
- **WHEN** `-o out.txt` is provided
- **THEN** the listing is written to `out.txt` and not to stdout

### Requirement: Address range selection
The start address SHALL come from `-a` when provided, otherwise from the input format metadata. A `.bin` input SHALL require `-a`. The end address SHALL come from `-e` when provided, otherwise from the input format's embedded end address or the last loaded byte. Disassembly SHALL stop once the next instruction address would exceed the end address. An end address before the start address SHALL fail.

#### Scenario: Raw binary without start address
- **WHEN** a `.bin` input is given without `-a`
- **THEN** CPUdis exits non-zero and reports that `-a` is required

#### Scenario: Default end is end of loaded data
- **WHEN** a `.com` input has no `-e`
- **THEN** disassembly continues through the last byte of the loaded file

#### Scenario: Explicit end address
- **WHEN** `-e 0102` is given for a longer program
- **THEN** only instructions starting at or before address `$0102` are listed

#### Scenario: Explicit start overrides metadata
- **WHEN** `-a 0200` is given for a `.prg` file whose header says `$03EC`
- **THEN** disassembly starts at `$0200` using the file payload

#### Scenario: Invalid range
- **WHEN** `-e` is lower than `-a`
- **THEN** CPUdis exits non-zero with a range diagnostic

### Requirement: Raw and load-address input formats
CPUdis SHALL load `.bin` files as raw bytes at the `-a` address, `.sbin` and `.prg` files as a two-byte little-endian start address followed by the payload, and `.com` files at `$0100`. An unsupported file extension SHALL be rejected with a diagnostic.

#### Scenario: SBIN start address
- **WHEN** a `.sbin` file starts with bytes `00 04`
- **THEN** its payload is loaded starting at `$0400`

#### Scenario: PRG start address
- **WHEN** a `.prg` file starts with bytes `EC 03`
- **THEN** its payload is loaded starting at `$03EC`

#### Scenario: COM load address
- **WHEN** a `.com` file is loaded
- **THEN** its payload is placed starting at `$0100`

#### Scenario: Unsupported extension
- **WHEN** an input file has an extension not listed as supported
- **THEN** CPUdis exits non-zero with an unsupported-format diagnostic

### Requirement: Disassembly listing format
For machine-code input, CPUdis SHALL emit instructions in ascending address order, one per line. Each line SHALL include the 4-hex-digit uppercase address, the instruction bytes in hexadecimal, and the disassembled instruction text for the CPU selected by `-c`. Execution SHALL stop when the next instruction address exceeds the selected end address. Only addresses within the loaded image SHALL be decoded.

#### Scenario: 8080 listing
- **WHEN** bytes `3E 41 76` are disassembled at `$0100` with `-c 8080`
- **THEN** the listing contains a line for address `0100` with instruction text `MVI A,$41` and a line for address `0102` with `HLT`

#### Scenario: CPU selection changes decoding
- **WHEN** the same bytes are disassembled with `-c 8080` and with `-c 6502`
- **THEN** the instruction mnemonics are decoded according to the selected CPU

#### Scenario: End address stops listing
- **WHEN** the end address falls before the last loaded byte
- **THEN** no instruction starting after the end address appears in the listing

### Requirement: DAI binary file disassembly
For `.dai` files whose cassette file type is binary (`$31`), CPUdis SHALL parse the cassette blocks and use the embedded start address and content as the default address range, with `-a` and `-e` overriding the embedded bounds. Malformed, truncated, checksum-invalid, or unsupported file types SHALL produce a diagnostic and non-zero exit code.

#### Scenario: Binary DAI uses embedded range
- **WHEN** a valid `.dai` binary file contains start address and content metadata
- **THEN** the listing starts at the embedded start address and ends at the embedded content end

#### Scenario: Overrides on binary DAI
- **WHEN** `-a` or `-e` is passed for a `.dai` binary file
- **THEN** the explicit option overrides the corresponding embedded bound

#### Scenario: Unsupported DAI type
- **WHEN** a `.dai` file contains an array file type (`$32`) or another unsupported type
- **THEN** CPUdis exits non-zero with a diagnostic

### Requirement: DAI BASIC source output
For `.dai` files whose cassette file type is BASIC (`$30`), CPUdis SHALL decode the tokenized program to BASIC source through the external DTcli converter and print the BASIC listing instead of a disassembly. A pure BASIC program with no `CALLM` statement SHALL produce no machine-code listing.

#### Scenario: Pure BASIC program
- **WHEN** a `.dai` BASIC file contains only BASIC statements without `CALLM`
- **THEN** the output contains the decoded BASIC source lines and no disassembly address lines

### Requirement: Hybrid BASIC and CALLM disassembly
When decoded DAI BASIC source contains `CALLM` statements, CPUdis SHALL print the BASIC listing first and then, for each `CALLM` target address, disassemble machine-code bytes starting at that address from the DAI BASIC program image mapped at `$03EC`, continuing to the program block end or to the `-e` address when provided. `CALLM` targets outside the loaded program image SHALL be reported and skipped.

#### Scenario: Hybrid CALLM program
- **WHEN** `helloworld.dai` is disassembled with `-c 8080`
- **THEN** the output contains the `CALLM #3F7` BASIC line followed by a disassembly starting at address `03F7`

#### Scenario: End address limits hybrid code
- **WHEN** `-e` is given for a hybrid `.dai` file
- **THEN** the machine-code disassembly stops at that end address

#### Scenario: Target outside program image
- **WHEN** a decoded `CALLM` address lies outside the program block range
- **THEN** CPUdis reports the target as out of range and does not decode memory for it

### Requirement: WAV conversion through external converter
For `.wav` input, CPUdis SHALL convert the WAV to a temporary `.dai` file using the external `DTcli` converter (`DTcli --convert-file=BIN <input.wav> -o <temp.dai>`) and then process the resulting `.dai` with the same DAI handling. If DTcli is missing or the conversion fails, CPUdis SHALL exit non-zero with a diagnostic. Temporary conversion files SHALL be removed after processing.

#### Scenario: WAV matches DAI output
- **WHEN** `helloworld.wav` is disassembled
- **THEN** its output matches the output produced for `helloworld.dai`

#### Scenario: Missing DTcli
- **WHEN** a `.wav` input is given and the external converter cannot be found
- **THEN** CPUdis exits non-zero with a diagnostic about the missing converter

#### Scenario: Conversion failure
- **WHEN** the WAV file is invalid or conversion fails
- **THEN** CPUdis exits non-zero with a diagnostic and does not emit a listing
