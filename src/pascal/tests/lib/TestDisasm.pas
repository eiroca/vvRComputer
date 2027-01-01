(* Copyright (C) 2020-2026 Enrico Croce - AGPL >= 3.0
*
* This program is free software: you can redistribute it and/or modify it under the terms of the
* GNU Affero General Public License as published by the Free Software Foundation, either version 3
* of the License, or (at your option) any later version.
*
* This program is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without
* even the implied warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU
* Affero General Public License for more details.
*
* You should have received a copy of the GNU Affero General Public License along with this program.
* If not, see <http://www.gnu.org/licenses/>.
*
*)
unit TestDisasm;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, Process,
  uCPU, uCPU_8080, uCPU_6502, uDisasm, uDisasmSpec, uCPUdisCLI;

type
  TTestMemory = class
  public
    Data: array[0..DISASM_MEMORY_SIZE - 1] of byte;
    Loaded: array[0..DISASM_MEMORY_SIZE - 1] of boolean;
    procedure Clear;
    procedure LoadBytes(const addr: integer; const bytes: array of byte);
    function ReadMem(const address: iSize16): iSize8;
    function IsRangeLoaded(const addr, len: integer): boolean;
  end;

  TTestDisasm = class(TTestCase)
  private
    function MakeSpecFolder(const tag: string; const symText, macroText: string): string;
    procedure DeleteSpecFolder(const dir: string);
  published
    procedure TestAnalyzeAndRenderShared;
    procedure TestSharedSpecRulesAndWarnings;
    procedure TestSymbolWidthAndWarnings;
    procedure TestMacroBoundaryResume;
    procedure TestStringMacroEmission;
    procedure TestWordMacroParameter;
    procedure TestCodeMacroParameter;
    procedure TestZeroRunDataEmission;
    procedure TestAdditionalCodeRoots;
    procedure TestTerminatorFlowAndTargets;
    procedure TestGroupedByteData;
    procedure TestSelfModifyingCodeDetection;
    procedure TestSMCCommentAnnotations;
    procedure TestNoOperandSpacing;
    procedure TestCPUdisMatchesSharedRenderer;
    procedure TestRetroAssemblerRoundTrip;
  end;

function TestMemoryReadByte(ctx: Pointer; const addr: word; out value: byte): boolean;
function TestMemoryIsRangeValid(ctx: Pointer; const addr, len: integer): boolean;
function TestMemoryAdapter(const memory: TTestMemory): TDisasmMemory;

implementation

function TestMemoryReadByte(ctx: Pointer; const addr: word; out value: byte): boolean;
begin
  value := 0;
  if (ctx = nil) or not TTestMemory(ctx).IsRangeLoaded(addr, 1) then begin
    Result := False;
    Exit;
  end;
  value := TTestMemory(ctx).ReadMem(addr) and $FF;
  Result := True;
end;

function TestMemoryIsRangeValid(ctx: Pointer; const addr, len: integer): boolean;
begin
  Result := (ctx <> nil) and TTestMemory(ctx).IsRangeLoaded(addr, len);
end;

function TestMemoryAdapter(const memory: TTestMemory): TDisasmMemory;
begin
  Result.Context := memory;
  Result.ReadByte := @TestMemoryReadByte;
  Result.IsRangeValid := @TestMemoryIsRangeValid;
end;

procedure TTestMemory.Clear;
begin
  FillChar(Data, SizeOf(Data), 0);
  FillChar(Loaded, SizeOf(Loaded), 0);
end;

procedure TTestMemory.LoadBytes(const addr: integer; const bytes: array of byte);
var
  i: integer;
begin
  for i := 0 to High(bytes) do begin
    if (addr + i >= 0) and (addr + i < DISASM_MEMORY_SIZE) then begin
      Data[addr + i] := bytes[i];
      Loaded[addr + i] := True;
    end;
  end;
end;

function TTestMemory.ReadMem(const address: iSize16): iSize8;
begin
  if (address >= 0) and (address < DISASM_MEMORY_SIZE) then begin
    Result := Data[address];
  end
  else begin
    Result := 0;
  end;
end;

function TTestMemory.IsRangeLoaded(const addr, len: integer): boolean;
var
  i: integer;
begin
  if (addr < 0) or (len <= 0) or (addr + len > DISASM_MEMORY_SIZE) then begin
    Result := False;
    Exit;
  end;
  for i := 0 to len - 1 do begin
    if not Loaded[addr + i] then begin
      Result := False;
      Exit;
    end;
  end;
  Result := True;
end;

function UniqueTempPath(const tag: string): string;
var
  base: string;
  n: integer;
begin
  base := IncludeTrailingPathDelimiter(GetTempDir) + 'vvdisasm_' + tag + '_' + IntToStr(GetProcessID) + '_';
  n := 0;
  repeat
    Result := base + IntToStr(n);
    Inc(n);
  until not FileExists(Result) and not DirectoryExists(Result);
end;

procedure WriteBytesFile(const fileName: string; const bytes: array of byte);
var
  fs: TFileStream;
begin
  fs := TFileStream.Create(fileName, fmCreate);
  try
    if Length(bytes) > 0 then begin
      fs.WriteBuffer(bytes[0], Length(bytes));
    end;
  finally
    fs.Free;
  end;
end;

function ReadBytesFile(const fileName: string): TBytes;
var
  fs: TFileStream;
begin
  Result := nil;
  fs := TFileStream.Create(fileName, fmOpenRead or fmShareDenyNone);
  try
    SetLength(Result, fs.Size);
    if Length(Result) > 0 then begin
      fs.ReadBuffer(Result[0], Length(Result));
    end;
  finally
    fs.Free;
  end;
end;

procedure WriteTextFile(const fileName, text: string);
var
  sl: TStringList;
begin
  sl := TStringList.Create;
  try
    sl.Text := text;
    sl.SaveToFile(fileName);
  finally
    sl.Free;
  end;
end;

function FindRepoPath(const relPath: string): string;
var
  dir, candidate, parent: string;
begin
  dir := GetCurrentDir;
  while dir <> '' do begin
    candidate := IncludeTrailingPathDelimiter(dir) + relPath;
    if FileExists(candidate) then begin
      Result := candidate;
      Exit;
    end;
    parent := ExtractFileDir(dir);
    if parent = dir then begin
      Break;
    end;
    dir := parent;
  end;
  Result := '';
end;

function RunRetroAssembler(const dllPath, asmPath, outPath: string; out output: string): integer;
var
  proc: TProcess;
  buf: array[0..1023] of byte;
  n: integer;
begin
  output := '';
  Result := -1;
  proc := TProcess.Create(nil);
  try
    proc.Executable := 'dotnet';
    proc.Parameters.Add('--roll-forward');
    proc.Parameters.Add('Major');
    proc.Parameters.Add(dllPath);
    proc.Parameters.Add(asmPath);
    proc.Parameters.Add(outPath);
    proc.Options := [poUsePipes, poStderrToOutPut];
    try
      proc.Execute;
    except
      on E: Exception do begin
        output := E.Message;
        Exit;
      end;
    end;
    repeat
      while proc.Output.NumBytesAvailable > 0 do begin
        n := proc.Output.Read(buf, SizeOf(buf));
        if n > 0 then begin
          SetLength(output, Length(output) + n);
          Move(buf[0], output[Length(output) - n + 1], n);
        end;
      end;
      if not proc.Running then begin
        Break;
      end;
      Sleep(10);
    until False;
    while proc.Output.NumBytesAvailable > 0 do begin
      n := proc.Output.Read(buf, SizeOf(buf));
      if n > 0 then begin
        SetLength(output, Length(output) + n);
        Move(buf[0], output[Length(output) - n + 1], n);
      end;
    end;
    if proc.Running then begin
      proc.WaitOnExit;
    end;
    if proc.ExitStatus >= 0 then begin
      Result := proc.ExitStatus;
    end;
  finally
    proc.Free;
  end;
end;

function FindRetroAssembler: string;
var
  env: string;
begin
  env := GetEnvironmentVariable('RETROASSEMBLER');
  if (env <> '') and FileExists(env) then begin
    Result := env;
    Exit;
  end;
  env := IncludeTrailingPathDelimiter(GetEnvironmentVariable('HOME')) +
    'tools' + PathDelim + 'retroassembler' + PathDelim + 'retroassembler.dll';
  if FileExists(env) then begin
    Result := env;
  end
  else begin
    Result := '';
  end;
end;

function TTestDisasm.MakeSpecFolder(const tag: string; const symText, macroText: string): string;
begin
  Result := UniqueTempPath('spec_' + tag);
  ForceDirectories(Result);
  if symText <> '' then begin
    WriteTextFile(IncludeTrailingPathDelimiter(Result) + 'SymbolTable', symText);
  end;
  if macroText <> '' then begin
    WriteTextFile(IncludeTrailingPathDelimiter(Result) + 'Macros', macroText);
  end;
end;

procedure TTestDisasm.DeleteSpecFolder(const dir: string);
begin
  DeleteFile(IncludeTrailingPathDelimiter(dir) + 'SymbolTable');
  DeleteFile(IncludeTrailingPathDelimiter(dir) + 'Macros');
  RemoveDir(dir);
end;

procedure TTestDisasm.TestAnalyzeAndRenderShared;
var
  memory: TTestMemory;
  memAdapter: TDisasmMemory;
  cpu: TCPU_8080;
  cpu2: TCPU_8080;
  cpu6502: TCPU_6502;
  spec: TDisasmSpec;
  analysis: TDisasmAnalysis;
  area: PMemoryArea;
  lines, lines2: TStringList;
  options: TDisasmOptions;
  text: string;
begin
  memory := TTestMemory.Create;
  cpu := TCPU_8080.Create;
  cpu2 := TCPU_8080.Create;
  cpu6502 := TCPU_6502.Create;
  analysis := nil;
  lines := TStringList.Create;
  lines2 := TStringList.Create;
  try
    memory.Clear;
    memory.LoadBytes($0100, [$CD, $06, $01, $3A, $00, $04, $C9]);
    cpu.ReadMem := @memory.ReadMem;
    cpu2.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);

    analysis := AnalyzeDisassembly(cpu, memAdapter, $0100, $0106, nil);
    AssertEquals('analysis start', $0100, analysis.StartAddr);
    AssertEquals('analysis end', $0106, analysis.EndAddr);
    AssertEquals('analysis instruction count', 3, analysis.InstList.Count);
    area := analysis.MemMap.FindArea($0100);
    AssertNotNull('analysis map entry', area);
    AssertTrue('analysis entry code', (mCode in area^.usage) and (refCode in area^.usage));
    AssertEquals('analysis entry len', 3, area^.len);
    area := analysis.MemMap.FindArea($0106);
    AssertNotNull('analysis map internal target', area);
    AssertTrue('analysis internal target ref', (mCode in area^.usage) and (refCode in area^.usage));
    area := analysis.MemMap.FindArea($0400);
    AssertNotNull('analysis map external data ref', area);
    AssertTrue('analysis external data ref', refData in area^.usage);

    options := DefaultDisasmOptions('8080', 'bin');
    RenderDisassemblyAnalysis(analysis, memAdapter, options, nil, lines);
    text := lines.Text;
    AssertTrue('shared target directive', Pos('.target "8080"' + LineEnding, text) > 0);
    AssertTrue('shared format directive', Pos('.format "bin"' + LineEnding, text) > 0);
    AssertTrue('shared org directive', Pos('.org $0100' + LineEnding, text) > 0);
    AssertTrue('shared entry label', Pos('Main:' + LineEnding, text) > 0);
    AssertTrue('shared call', Pos(#9 + 'CALL' + #9 + 'L0106' + #9 + '; 0100: CD 06 01', text) > 0);
    AssertTrue('shared data ref', Pos(#9 + 'LDA' + #9 + 'D0400' + #9 + '; 0103: 3A 00 04', text) > 0);
    AssertTrue('shared external equ', Pos('D0400 .equ $0400' + LineEnding, text) > 0);
    AssertTrue('shared internal label', Pos('L0106:' + LineEnding, text) > 0);
    AssertTrue('shared ret', Pos(#9 + 'RET' + #9 + #9 + '; 0106: C9', text) > 0);

    // A second caller with another CPU instance and fresh adapter must get
    // identical rendered source.
    RenderDisassembly(cpu2, TestMemoryAdapter(memory), $0100, $0106, options, nil, lines2, nil);
    AssertEquals('shared render deterministic', text, lines2.Text);

    // 6502 source shape uses 6502 addressing syntax and target.
    memory.Clear;
    memory.LoadBytes($0100, [$A9, $01, $BD, $34, $12, $4C, $00, $01]);
    cpu6502.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    lines.Clear;
    RenderDisassembly(cpu6502, memAdapter, $0100, $0107, DefaultDisasmOptions('6502', 'bin'), nil, lines, nil);
    text := lines.Text;
    AssertTrue('6502 target', Pos('.target "6502"' + LineEnding, text) > 0);
    AssertTrue('6502 main', Pos('Main:' + LineEnding, text) > 0);
    AssertTrue('6502 imm', Pos(#9 + 'LDA' + #9 + '#01' + #9 + '; 0100: A9 01', text) > 0);
    AssertTrue('6502 indexed', Pos(#9 + 'LDA' + #9 + 'D1234, X' + #9 + '; 0102: BD 34 12', text) > 0);
    AssertTrue('6502 branch label', Pos(#9 + 'JMP' + #9 + 'Main' + #9 + '; 0105: 4C 00 01', text) > 0);
  finally
    analysis.Free;
    lines.Free;
    lines2.Free;
    cpu6502.Free;
    cpu.Free;
    cpu2.Free;
    memory.Free;
  end;
end;

procedure TTestDisasm.TestSharedSpecRulesAndWarnings;
var
  specDir: string;
  spec: TDisasmSpec;
  memory: TTestMemory;
  memAdapter: TDisasmMemory;
  cpu: TCPU_8080;
  lines, warnings: TStringList;
  text: string;
  i: integer;
begin
  specDir := MakeSpecFolder('rules',
    'FILLMEM = $ED54' + LineEnding + 'MSG = $0419' + LineEnding,
    '.macro DAI_ROMCall5(f: byte)' + LineEnding +
    #9 + 'rst 5' + LineEnding + #9 + '.byte f' + LineEnding + '.endmacro' + LineEnding +
    '.macro DAI_print(msgAddr: string)' + LineEnding +
    #9 + 'lxi H, msgAddr' + LineEnding + #9 + 'call $DB32' + LineEnding + '.endmacro' + LineEnding);
  spec := nil;
  memory := TTestMemory.Create;
  cpu := TCPU_8080.Create;
  lines := TStringList.Create;
  warnings := TStringList.Create;
  try
    spec := TDisasmSpec.Create;
    spec.LoadFromDirectory(specDir);

    // Macro, string block and out-of-range string warning.
    memory.Clear;
    memory.LoadBytes($0400, [$21, $19, $04, $CD, $32, $DB]);
    for i := $0406 to $0419 do begin
      memory.LoadBytes(i, [$00]);
    end;
    memory.LoadBytes($0419, [$01, $41]);
    cpu.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    RenderDisassembly(cpu, memAdapter, $0400, $041A, DefaultDisasmOptions('8080', 'bin'),
      spec, lines, warnings);
    text := lines.Text;
    AssertTrue('spec macro definition', Pos('.macro DAI_print(msgAddr)' + LineEnding, text) > 0);
    AssertTrue('spec macro call label', Pos(#9 + 'DAI_print(MSG)' + #9 + '; 0400: 21 19 04 CD 32 DB', text) > 0);
    AssertTrue('spec string str macro definition', Pos('.macro Text_STR(message)' + LineEnding, text) > 0);
    AssertTrue('spec string macro line',
      Pos('MSG' + #9 + 'Text_STR("A")' + #9 + '; 0419: 01 41', text) > 0);
    AssertTrue('spec string no direct byte line', Pos('MSG' + #9 + '.byte', text) = 0);
    AssertEquals('spec string in range no warning', 0, warnings.Count);

    memory.Clear;
    memory.LoadBytes($0100, [$EF, $18]);
    cpu.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    lines.Clear;
    warnings.Clear;
    RenderDisassembly(cpu, memAdapter, $0100, $0101, DefaultDisasmOptions('8080', 'bin'),
      spec, lines, warnings);
    text := lines.Text;
    AssertTrue('spec rom macro definition', Pos('.macro DAI_ROMCall5(f)' + LineEnding, text) > 0);
    AssertTrue('spec rom macro call', Pos(#9 + 'DAI_ROMCall5($18)' + #9 + '; 0100: EF 18', text) > 0);
    AssertTrue('spec rom macro reassembles body',
      Pos(#9 + 'rst' + #9 + '5' + LineEnding, LowerCase(text)) > 0);

    // Out-of-range string address: warning, no data block.
    memory.Clear;
    memory.LoadBytes($0400, [$21, $00, $05, $CD, $32, $DB]);
    cpu.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    lines.Clear;
    warnings.Clear;
    RenderDisassembly(cpu, memAdapter, $0400, $0405, DefaultDisasmOptions('8080', 'bin'),
      spec, lines, warnings);
    text := lines.Text;
    AssertTrue('spec out-of-range call', Pos(#9 + 'DAI_print(L0500)' + #9 + '; 0400:', text) > 0);
    AssertTrue('spec out-of-range label equ', Pos('L0500 .equ $0500' + LineEnding, text) > 0);
    AssertEquals('spec out-of-range warning count', 1, warnings.Count);
    AssertTrue('spec out-of-range warning text', Pos('out of range', warnings[0]) > 0);
    AssertEquals('spec out-of-range no ascii', 0, Pos('.ascii', text));
  finally
    lines.Free;
    warnings.Free;
    cpu.Free;
    memory.Free;
    spec.Free;
    DeleteSpecFolder(specDir);
  end;
end;

procedure TTestDisasm.TestSymbolWidthAndWarnings;
var
  specDir, binPath, outText, errText, sym: string;
  spec: TDisasmSpec;
  memory: TTestMemory;
  memAdapter: TDisasmMemory;
  cpu: TCPU_8080;
  lines, warnings: TStringList;
  text: string;
  rc: integer;
begin
  specDir := MakeSpecFolder('width',
    'BYTE_ZERO = $00' + LineEnding +
    'WORD_MID  = $1234' + LineEnding +
    'ODD_BYTE  = $1' + LineEnding +
    'ODD_WORD  = $123' + LineEnding +
    'DEC_WORD  = 4096' + LineEnding +
    'BYTE_41   = $41' + LineEnding,
    '');
  binPath := UniqueTempPath('width') + '.bin';
  spec := TDisasmSpec.Create;
  memory := TTestMemory.Create;
  cpu := TCPU_8080.Create;
  lines := TStringList.Create;
  warnings := TStringList.Create;
  try
    spec.LoadFromDirectory(specDir, warnings);
    AssertEquals('symbol odd warnings', 2, warnings.Count);
    AssertTrue('symbol odd byte warning',
      (Pos('ODD_BYTE', warnings[0]) > 0) and (Pos('byte', LowerCase(warnings[0])) > 0));
    AssertTrue('symbol odd word warning',
      (Pos('ODD_WORD', warnings[1]) > 0) and (Pos('word', LowerCase(warnings[1])) > 0));

    AssertTrue('byte zero byte lookup', spec.FindSymbol($00, sym, 1));
    AssertEquals('byte zero byte name', 'BYTE_ZERO', sym);
    AssertFalse('byte zero word lookup', spec.FindSymbol($00, sym, 2));
    AssertTrue('odd byte byte lookup', spec.FindSymbol($0001, sym, 1));
    AssertEquals('odd byte name', 'ODD_BYTE', sym);
    AssertFalse('odd byte word lookup', spec.FindSymbol($0001, sym, 2));
    AssertTrue('word mid lookup', spec.FindSymbol($1234, sym, 2));
    AssertEquals('word mid name', 'WORD_MID', sym);
    AssertTrue('odd word lookup', spec.FindSymbol($0123, sym, 2));
    AssertEquals('odd word name', 'ODD_WORD', sym);
    AssertTrue('decimal word lookup', spec.FindSymbol($1000, sym, 2));
    AssertEquals('decimal word name', 'DEC_WORD', sym);
    AssertTrue('byte 41 byte lookup', spec.FindSymbol($41, sym, 1));

    memory.Clear;
    memory.LoadBytes($0100, [
      $21, $00, $00,       // LXI H, $0000
      $21, $34, $12,       // LXI H, $1234
      $21, $23, $01,       // LXI H, $0123
      $21, $01, $00,       // LXI H, $0001
      $3E, $41             // MVI A, $41
    ]);
    cpu.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    RenderDisassembly(cpu, memAdapter, $0100, $010D, DefaultDisasmOptions('8080', 'bin'),
      spec, lines, nil);
    text := lines.Text;
    AssertTrue('byte zero not in output', Pos('BYTE_ZERO', text) = 0);
    AssertTrue('byte zero operand untouched', Pos(#9 + 'LXI' + #9 + 'H, $0000' + #9 + '; 0100: 21 00 00', text) > 0);
    AssertTrue('word mid operand', Pos(#9 + 'LXI' + #9 + 'H, WORD_MID' + #9 + '; 0103: 21 34 12', text) > 0);
    AssertTrue('word mid equ', Pos('WORD_MID .equ $1234' + LineEnding, text) > 0);
    AssertTrue('odd word operand', Pos(#9 + 'LXI' + #9 + 'H, ODD_WORD' + #9 + '; 0106: 21 23 01', text) > 0);
    AssertTrue('odd word equ', Pos('ODD_WORD .equ $0123' + LineEnding, text) > 0);
    AssertTrue('odd byte word operand untouched', Pos(#9 + 'LXI' + #9 + 'H, $0001' + #9 + '; 0109: 21 01 00', text) > 0);
    AssertTrue('byte immediate untouched', Pos(#9 + 'MVI' + #9 + 'A, $41' + #9 + '; 010C: 3E 41', text) > 0);
    AssertTrue('byte 41 not in output', Pos('BYTE_41', text) = 0);

    // CLI reports load-time width warnings on stderr and keeps rc 0.
    WriteBytesFile(binPath, [$21, $00, $00, $76]);
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--spec', specDir, binPath], outText, errText);
    AssertEquals('width warning cli rc', 0, rc);
    AssertTrue('width warning cli stderr', Pos('ODD_BYTE', errText) > 0);
    AssertTrue('width warning cli stderr word', Pos('ODD_WORD', errText) > 0);
    AssertTrue('width warning cli no byte zero', Pos('BYTE_ZERO', outText) = 0);
    AssertTrue('width warning cli operand untouched', Pos(#9 + 'LXI' + #9 + 'H, $0000', outText) > 0);

    // Same numeric value with different literal widths are distinct symbols.
    WriteTextFile(IncludeTrailingPathDelimiter(specDir) + 'SymbolTable',
      'BYTE_ZERO = $00' + LineEnding + 'WORD_ZERO = $0000' + LineEnding);
    spec.LoadFromDirectory(specDir, nil);
    AssertTrue('byte zero width lookup', spec.FindSymbol($00, sym, 1));
    AssertEquals('byte zero width name', 'BYTE_ZERO', sym);
    AssertTrue('word zero width lookup', spec.FindSymbol($00, sym, 2));
    AssertEquals('word zero width name', 'WORD_ZERO', sym);
  finally
    DeleteFile(binPath);
    warnings.Free;
    lines.Free;
    cpu.Free;
    memory.Free;
    spec.Free;
    DeleteSpecFolder(specDir);
  end;
end;

procedure TTestDisasm.TestMacroBoundaryResume;
var
  specDir, sym: string;
  spec: TDisasmSpec;
  memory: TTestMemory;
  memAdapter: TDisasmMemory;
  cpu: TCPU_8080;
  lines: TStringList;
  text: string;
begin
  specDir := MakeSpecFolder('boundary', '',
    '.macro DAI_ROMCall5(f: byte)' + LineEnding +
    #9 + 'rst 5' + LineEnding + #9 + '.byte f' + LineEnding + '.endmacro' + LineEnding);
  spec := TDisasmSpec.Create;
  memory := TTestMemory.Create;
  cpu := TCPU_8080.Create;
  lines := TStringList.Create;
  try
    spec.LoadFromDirectory(specDir);
    memory.Clear;
    // EF D4 matches DAI_ROMCall5; the following 01 77 B2 must be decoded
    // afresh as LXI B,$B277 even though an instruction decoded at 0201 (D4 01 77)
    // would have crossed the macro end.
    memory.LoadBytes($0200, [$EF, $D4, $01, $77, $B2]);
    cpu.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    RenderDisassembly(cpu, memAdapter, $0200, $0204, DefaultDisasmOptions('8080', 'bin'),
      spec, lines, nil);
    text := lines.Text;
    AssertTrue('boundary macro call', Pos(#9 + 'DAI_ROMCall5($D4)' + #9 + '; 0200: EF D4', text) > 0);
    AssertTrue('boundary resume instruction', Pos(#9 + 'LXI' + #9 + 'B, $B277' + #9 + '; 0202: 01 77 B2', text) > 0);
    AssertTrue('boundary no skipped bytes', Pos('; 0204:', text) = 0);
    sym := '';
  finally
    lines.Free;
    cpu.Free;
    memory.Free;
    spec.Free;
    DeleteSpecFolder(specDir);
  end;
end;

procedure TTestDisasm.TestStringMacroEmission;
var
  specDir: string;
  spec: TDisasmSpec;
  memory: TTestMemory;
  memAdapter: TDisasmMemory;
  cpu: TCPU_8080;
  lines: TStringList;
  text: string;
  i: integer;
begin
  specDir := MakeSpecFolder('strmacro', '',
    '.macro DAI_print(msgAddr: string)' + LineEnding +
    #9 + 'lxi H, msgAddr' + LineEnding + #9 + 'call $DB32' + LineEnding + '.endmacro' + LineEnding);
  spec := TDisasmSpec.Create;
  memory := TTestMemory.Create;
  cpu := TCPU_8080.Create;
  lines := TStringList.Create;
  try
    spec.LoadFromDirectory(specDir);
    memory.Clear;
    memory.LoadBytes($0400, [
      $21, $19, $04, $CD, $32, $DB,
      $21, $30, $04, $CD, $32, $DB
    ]);
    for i := $040C to $0418 do begin
      memory.LoadBytes(i, [$00]);
    end;
    memory.LoadBytes($0419, [$0D, $48, $65, $6C, $6C, $6F, $20, $77, $6F, $72, $6C, $64, $21, $0D]);
    for i := $0427 to $042F do begin
      memory.LoadBytes(i, [$00]);
    end;
    memory.LoadBytes($0430, [$03, $41, $42, $43]);
    cpu.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    RenderDisassembly(cpu, memAdapter, $0400, $0433, DefaultDisasmOptions('8080', 'bin'),
      spec, lines, nil);
    text := lines.Text;
    AssertTrue('Text_MSG definition',
      Pos('.macro Text_MSG(message)' + LineEnding + #9 + '.byte @end-@start' + LineEnding +
        '@start' + #9 + '.ascii message' + LineEnding + #9 + '.ascii "\r"' + LineEnding +
        '@end' + LineEnding + '.endmacro', text) > 0);
    AssertTrue('Text_STR definition',
      Pos('.macro Text_STR(message)' + LineEnding + #9 + '.byte @end-@start' + LineEnding +
        '@start' + #9 + '.ascii message' + LineEnding + '@end' + LineEnding + '.endmacro', text) > 0);
    AssertTrue('Text_MSG call',
      Pos(#9 + 'DAI_print(L0419)' + #9 + '; 0400: 21 19 04 CD 32 DB', text) > 0);
    AssertTrue('Text_MSG block',
      Pos('L0419' + #9 + 'Text_MSG("Hello world!")' + #9 +
        '; 0419: 0D 48 65 6C 6C 6F 20 77 6F 72 6C 64 21 0D', text) > 0);
    AssertTrue('Text_STR block',
      Pos('L0430' + #9 + 'Text_STR("ABC")' + #9 + '; 0430: 03 41 42 43', text) > 0);
    AssertTrue('string block follows preceding line directly',
      Pos('; 0418: 00' + LineEnding + 'L0419' + #9 + 'Text_MSG("Hello world!")', text) > 0);
    AssertEquals('string block no blank separator', 0,
      Pos(LineEnding + LineEnding + 'L0419' + #9 + 'Text_MSG("Hello world!")', text));
    AssertTrue('string no direct byte block', Pos('L0419' + #9 + '.byte', text) = 0);
    AssertTrue('string no direct ascii message', Pos(#9 + '.ascii "Hello world!"', text) = 0);
    AssertTrue('string no direct ascii ABC', Pos(#9 + '.ascii "ABC"', text) = 0);
  finally
    DeleteSpecFolder(specDir);
    lines.Free;
    cpu.Free;
    memory.Free;
    spec.Free;
  end;
end;

procedure TTestDisasm.TestWordMacroParameter;
var
  specDir: string;
  spec: TDisasmSpec;
  memory: TTestMemory;
  memAdapter: TDisasmMemory;
  cpu: TCPU_8080;
  lines: TStringList;
  text: string;
begin
  specDir := MakeSpecFolder('wordparam', '',
    '.macro DAI_Exit(err: word)' + LineEnding +
    #9 + 'lxi H, err' + LineEnding + #9 + 'ret' + LineEnding + '.endmacro' + LineEnding);
  spec := TDisasmSpec.Create;
  memory := TTestMemory.Create;
  cpu := TCPU_8080.Create;
  lines := TStringList.Create;
  try
    spec.LoadFromDirectory(specDir);
    memory.Clear;
    memory.LoadBytes($0100, [$21, $34, $12, $C9]);
    cpu.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    RenderDisassembly(cpu, memAdapter, $0100, $0103,
      DefaultDisasmOptions('8080', 'bin'), spec, lines, nil);
    text := lines.Text;
    AssertTrue('word macro definition',
      Pos('.macro DAI_Exit(err)' + LineEnding, text) > 0);
    AssertTrue('word macro call',
      Pos(#9 + 'DAI_Exit($1234)' + #9 + '; 0100: 21 34 12 C9', text) > 0);
  finally
    DeleteSpecFolder(specDir);
    lines.Free;
    cpu.Free;
    memory.Free;
    spec.Free;
  end;
end;

procedure TTestDisasm.TestCodeMacroParameter;
var
  specDir, badDir: string;
  spec, badSpec: TDisasmSpec;
  memory: TTestMemory;
  memAdapter: TDisasmMemory;
  cpu: TCPU_8080;
  lines, lines2, warnings: TStringList;
  text, text2: string;
  caught: boolean;
begin
  specDir := MakeSpecFolder('codeparam', '',
    '.macro DAI_SetVSyncInt(addr: code)' + LineEnding +
    #9 + 'lxi H, addr' + LineEnding +
    #9 + 'shld $0070' + LineEnding +
    '.endmacro' + LineEnding +
    '.macro CALL_TWO(a: code, b: code)' + LineEnding +
    #9 + 'call a' + LineEnding +
    #9 + 'call b' + LineEnding +
    '.endmacro' + LineEnding);
  badDir := '';
  spec := TDisasmSpec.Create;
  memory := TTestMemory.Create;
  cpu := TCPU_8080.Create;
  lines := TStringList.Create;
  lines2 := TStringList.Create;
  warnings := TStringList.Create;
  try
    spec.LoadFromDirectory(specDir);
    memory.Clear;
    memory.LoadBytes($0100, [$21, $08, $01, $22, $70, $00, $C9, $00, $3E, $42, $C9]);
    cpu.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    RenderDisassembly(cpu, memAdapter, $0100, $010A,
      DefaultDisasmOptions('8080', 'bin'), spec, lines, warnings);
    text := lines.Text;
    AssertEquals('code macro no warnings', 0, warnings.Count);
    AssertTrue('code macro definition',
      Pos('.macro DAI_SetVSyncInt(addr)' + LineEnding + #9 + 'lxi' + #9 + 'H, addr' + LineEnding +
        #9 + 'shld' + #9 + '$0070' + LineEnding + '.endmacro', text) > 0);
    AssertTrue('code macro call label',
      Pos(#9 + 'DAI_SetVSyncInt(L0108)' + #9 + '; 0100: 21 08 01 22 70 00', text) > 0);
    AssertTrue('code macro root label', Pos('L0108:' + LineEnding, text) > 0);
    AssertTrue('code macro root decoded',
      Pos(#9 + 'MVI' + #9 + 'A, $42' + #9 + '; 0108: 3E 42', text) > 0);

    // Deterministic output for the same input.
    RenderDisassembly(cpu, memAdapter, $0100, $010A,
      DefaultDisasmOptions('8080', 'bin'), spec, lines2, nil);
    text2 := lines2.Text;
    AssertEquals('code macro deterministic', text, text2);

    // Multiple code parameters map to in-range roots and labels.
    memory.Clear;
    memory.LoadBytes($0200, [$CD, $08, $02, $CD, $08, $02, $C9, $00, $3E, $43, $C9]);
    cpu.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    lines.Clear;
    warnings.Clear;
    RenderDisassembly(cpu, memAdapter, $0200, $020A,
      DefaultDisasmOptions('8080', 'bin'), spec, lines, warnings);
    text := lines.Text;
    AssertTrue('code macro multi params',
      Pos(#9 + 'CALL_TWO(L0208, L0208)' + #9 + '; 0200: CD 08 02 CD 08 02', text) > 0);
    AssertTrue('code macro multi root label', Pos('L0208:' + LineEnding, text) > 0);
    AssertTrue('code macro multi root decoded',
      Pos(#9 + 'MVI' + #9 + 'A, $43' + #9 + '; 0208: 3E 43', text) > 0);
    AssertEquals('code macro multi no warnings', 0, warnings.Count);

    // Out-of-range code target stays numeric and adds no root or warning.
    memory.Clear;
    memory.LoadBytes($0300, [$21, $00, $05, $22, $70, $00]);
    cpu.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    lines.Clear;
    warnings.Clear;
    RenderDisassembly(cpu, memAdapter, $0300, $0305,
      DefaultDisasmOptions('8080', 'bin'), spec, lines, warnings);
    text := lines.Text;
    AssertTrue('code macro out-of-range numeric',
      Pos(#9 + 'DAI_SetVSyncInt($0500)' + #9 + '; 0300: 21 00 05 22 70 00', text) > 0);
    AssertEquals('code macro out-of-range no label', 0, Pos('L0500', text));
    AssertEquals('code macro out-of-range no warnings', 0, warnings.Count);

    // .byte cannot use a code parameter.
    badDir := MakeSpecFolder('codebad', '',
      '.macro BAD(x: code)' + LineEnding + #9 + '.byte x' + LineEnding + '.endmacro' + LineEnding);
    badSpec := TDisasmSpec.Create;
    caught := False;
    try
      try
        badSpec.LoadFromDirectory(badDir);
      except
        on E: Exception do begin
          caught := True;
          AssertTrue('code byte param error message',
            Pos('.byte cannot use code parameter', E.Message) > 0);
        end;
      end;
      AssertTrue('code byte param rejected', caught);
    finally
      badSpec.Free;
    end;
  finally
    if badDir <> '' then begin
      DeleteSpecFolder(badDir);
    end;
    DeleteSpecFolder(specDir);
    warnings.Free;
    lines2.Free;
    lines.Free;
    cpu.Free;
    memory.Free;
    spec.Free;
  end;
end;

procedure TTestDisasm.TestZeroRunDataEmission;
var
  specDir: string;
  spec: TDisasmSpec;
  memory: TTestMemory;
  memAdapter: TDisasmMemory;
  cpu: TCPU_8080;
  lines, lines2: TStringList;
  text, text2: string;
  i: integer;
begin
  specDir := MakeSpecFolder('dsrun', '',
    '.macro DAI_print(msgAddr: string)' + LineEnding +
    #9 + 'lxi H, msgAddr' + LineEnding + #9 + 'call $DB32' + LineEnding + '.endmacro' + LineEnding);
  spec := TDisasmSpec.Create;
  memory := TTestMemory.Create;
  cpu := TCPU_8080.Create;
  lines := TStringList.Create;
  lines2 := TStringList.Create;
  try
    spec.LoadFromDirectory(specDir);
    memory.Clear;
    // A partial instruction ($01 00 at $0406..$0407) before the string block at
    // $0408 prevents final decoding of the rest of the range, leaving zero-filled
    // non-code memory after the string block.
    memory.LoadBytes($0400, [$21, $08, $04, $CD, $32, $DB, $01, $00, $01, $41]);
    for i := $040A to $041F do begin
      memory.LoadBytes(i, [$00]);
    end;
    cpu.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    RenderDisassembly(cpu, memAdapter, $0400, $041F, DefaultDisasmOptions('8080', 'bin'),
      spec, lines, nil);
    text := lines.Text;
    AssertTrue('ds run line',
      Pos(#9 + '.ds' + #9 + '22, $00' + #9 + '; 040A: 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00', text) > 0);
    AssertTrue('ds single zero byte line',
      Pos(#9 + '.byte' + #9 + '$00' + #9 + '; 0407: 00', text) > 0);
    AssertEquals('ds no repeated fields at 040A', 0,
      Pos(#9 + '.byte' + #9 + '$00' + #9 + '; 040A:', text));
    // The same render is deterministic.
    lines2.Clear;
    RenderDisassembly(cpu, memAdapter, $0400, $041F, DefaultDisasmOptions('8080', 'bin'),
      spec, lines2, nil);
    AssertEquals('ds deterministic', text, lines2.Text);

    // Isolated zeros and non-zero boundaries avoid unnecessary .ds lines.
    memory.LoadBytes($040A, [$00, $01, $00, $00, $02, $00, $00, $00]);
    lines.Clear;
    RenderDisassembly(cpu, memAdapter, $0400, $0411, DefaultDisasmOptions('8080', 'bin'),
      spec, lines, nil);
    text2 := lines.Text;
    AssertTrue('ds isolated zero', Pos(#9 + '.byte' + #9 + '$00' + #9 + '; 040A: 00', text2) > 0);
    AssertTrue('ds non-zero boundary', Pos(#9 + '.byte' + #9 + '$01' + #9 + '; 040B: 01', text2) > 0);
    AssertTrue('ds middle run', Pos(#9 + '.ds' + #9 + '2, $00' + #9 + '; 040C: 00 00', text2) > 0);
    AssertTrue('ds trailing run', Pos(#9 + '.ds' + #9 + '3, $00' + #9 + '; 040F: 00 00 00', text2) > 0);
    AssertEquals('ds isolated zero not length 1', 0, Pos('.ds' + #9 + '1,', text2));

    // Code-marked zero opcodes (8080 NOP) are not collapsed.
    memory.Clear;
    memory.LoadBytes($0500, [$00, $00, $76]);
    cpu.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    lines.Clear;
    RenderDisassembly(cpu, memAdapter, $0500, $0502, DefaultDisasmOptions('8080', 'bin'),
      nil, lines, nil);
    text := lines.Text;
    AssertTrue('code zero first nop', Pos(#9 + 'NOP' + #9 + #9 + '; 0500: 00', text) > 0);
    AssertTrue('code zero second nop', Pos(#9 + 'NOP' + #9 + #9 + '; 0501: 00', text) > 0);
    AssertEquals('code zero no ds', 0, Pos('.ds', text));
  finally
    DeleteSpecFolder(specDir);
    lines2.Free;
    lines.Free;
    cpu.Free;
    memory.Free;
    spec.Free;
  end;
end;

procedure TTestDisasm.TestAdditionalCodeRoots;
var
  specDir: string;
  spec: TDisasmSpec;
  memory: TTestMemory;
  memAdapter: TDisasmMemory;
  cpu: TCPU_8080;
  lines, lines2: TStringList;
  roots: TDisasmRootArray;
  text, text2: string;
begin
  specDir := MakeSpecFolder('roots', 'EXTRA = $0104' + LineEnding, '');
  spec := TDisasmSpec.Create;
  memory := TTestMemory.Create;
  cpu := TCPU_8080.Create;
  lines := TStringList.Create;
  lines2 := TStringList.Create;
  try
    spec.LoadFromDirectory(specDir);
    memory.Clear;
    memory.LoadBytes($0100, [
      $C9,                         // 0100: RET
      $00, $00, $00,               // 0101..0103 data zeros
      $3E, $41, $C9,               // 0104: MVI A, $41; RET
      $00, $00, $00,               // 0107..0109 data zeros
      $3E, $42, $C9                // 010A: MVI A, $42; RET
    ]);
    cpu.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);

    // Without extra roots, post-RET bytes stay data.
    RenderDisassembly(cpu, memAdapter, $0100, $010C,
      DefaultDisasmOptions('8080', 'bin'), nil, lines, nil);
    text := lines.Text;
    AssertTrue('roots no option ret', Pos(#9 + 'RET' + #9 + #9 + '; 0100: C9', text) > 0);
    AssertTrue('roots no option ds first', Pos(#9 + '.ds' + #9 + '3, $00' + #9 + '; 0101: 00 00 00', text) > 0);
    AssertEquals('roots no option no mvi', 0, Pos('MVI', text));

    // One additional root decodes code after the zero data and labels the root.
    roots := nil;
    SetLength(roots, 1);
    roots[0] := $0104;
    lines.Clear;
    RenderDisassembly(cpu, memAdapter, $0100, $010C,
      DefaultDisasmOptions('8080', 'bin'), nil, lines, nil, roots);
    text := lines.Text;
    AssertTrue('roots label', Pos('L0104:' + LineEnding, text) > 0);
    AssertTrue('roots decoded mvi', Pos(#9 + 'MVI' + #9 + 'A, $41' + #9 + '; 0104: 3E 41', text) > 0);
    AssertTrue('roots decoded ret', Pos(#9 + 'RET' + #9 + #9 + '; 0106: C9', text) > 0);
    AssertTrue('roots leading ds', Pos(#9 + '.ds' + #9 + '3, $00' + #9 + '; 0101: 00 00 00', text) > 0);
    AssertTrue('roots trailing ds', Pos(#9 + '.ds' + #9 + '3, $00' + #9 + '; 0107: 00 00 00', text) > 0);
    AssertEquals('roots single extra not decoded', 0, Pos('MVI' + #9 + 'A, $42', text));

    // Multiple roots use symbol labels and render deterministically in address order.
    roots := nil;
    SetLength(roots, 2);
    roots[0] := $010A;
    roots[1] := $0104;
    lines.Clear;
    RenderDisassembly(cpu, memAdapter, $0100, $010C,
      DefaultDisasmOptions('8080', 'bin'), spec, lines, nil, roots);
    text := lines.Text;
    AssertTrue('roots symbol label', Pos('EXTRA:' + LineEnding, text) > 0);
    AssertTrue('roots second label', Pos('L010A:' + LineEnding, text) > 0);
    AssertEquals('roots symbol generated label absent', 0, Pos('L0104:', text));
    AssertTrue('roots second decoded', Pos(#9 + 'MVI' + #9 + 'A, $42' + #9 + '; 010A: 3E 42', text) > 0);
    AssertTrue('roots order first', Pos('EXTRA:' + LineEnding, text) < Pos('L010A:' + LineEnding, text));
    lines2.Clear;
    roots[0] := $0104;
    roots[1] := $010A;
    RenderDisassembly(cpu, memAdapter, $0100, $010C,
      DefaultDisasmOptions('8080', 'bin'), spec, lines2, nil, roots);
    text2 := lines2.Text;
    AssertEquals('roots deterministic', text, text2);
  finally
    lines.Free;
    lines2.Free;
    cpu.Free;
    memory.Free;
    spec.Free;
    DeleteSpecFolder(specDir);
  end;
end;

procedure TTestDisasm.TestTerminatorFlowAndTargets;
var
  specDir: string;
  spec: TDisasmSpec;
  memory: TTestMemory;
  memAdapter: TDisasmMemory;
  cpu: TCPU_8080;
  cpu6502: TCPU_6502;
  lines, lines2: TStringList;
  text: string;
begin
  specDir := MakeSpecFolder('termflow', '',
    '.macro FINISH()' + LineEnding +
    #9 + 'mvi A, $00' + LineEnding + #9 + 'ret' + LineEnding + '.endmacro' + LineEnding +
    '.macro MAYBE_RET()' + LineEnding +
    #9 + 'rz' + LineEnding + '.endmacro' + LineEnding);
  spec := TDisasmSpec.Create;
  memory := TTestMemory.Create;
  cpu := TCPU_8080.Create;
  cpu6502 := TCPU_6502.Create;
  lines := TStringList.Create;
  lines2 := TStringList.Create;
  try
    spec.LoadFromDirectory(specDir);

    // JMP followed by non-zero and zero data, with a referenced target at $0108.
    memory.Clear;
    memory.LoadBytes($0100, [
      $C3, $08, $01,       // 0100: JMP $0108
      $AA, $BB,            // 0103..0104 non-zero data
      $00, $00, $00,       // 0105..0107 zero data
      $3E, $41, $C9        // 0108: MVI A, $41; RET
    ]);
    cpu.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    RenderDisassembly(cpu, memAdapter, $0100, $010A,
      DefaultDisasmOptions('8080', 'bin'), nil, lines, nil);
    text := lines.Text;
    AssertTrue('term jmp target operand', Pos(#9 + 'JMP' + #9 + 'L0108' + #9 + '; 0100: C3 08 01', text) > 0);
    AssertTrue('term nonzero data byte 1', Pos(#9 + '.byte' + #9 + '$AA' + #9 + '; 0103: AA', text) > 0);
    AssertTrue('term nonzero data byte 2', Pos(#9 + '.byte' + #9 + '$BB' + #9 + '; 0104: BB', text) > 0);
    AssertTrue('term zero data ds', Pos(#9 + '.ds' + #9 + '3, $00' + #9 + '; 0105: 00 00 00', text) > 0);
    AssertTrue('term target label', Pos('L0108:' + LineEnding, text) > 0);
    AssertTrue('term target instruction', Pos(#9 + 'MVI' + #9 + 'A, $41' + #9 + '; 0108: 3E 41', text) > 0);
    AssertEquals('term data not decoded as xra', 0, Pos('XRA', text));
    lines2.Clear;
    RenderDisassembly(cpu, memAdapter, $0100, $010A,
      DefaultDisasmOptions('8080', 'bin'), nil, lines2, nil);
    AssertEquals('term deterministic', text, lines2.Text);

    // Conditional returns fall through to following instructions.
    memory.Clear;
    memory.LoadBytes($0100, [$C8, $3E, $41, $C9]);
    cpu.ReadMem := @memory.ReadMem;
    lines.Clear;
    RenderDisassembly(cpu, memAdapter, $0100, $0103,
      DefaultDisasmOptions('8080', 'bin'), nil, lines, nil);
    text := lines.Text;
    AssertTrue('term rz emitted', Pos(#9 + 'RZ' + #9 + #9 + '; 0100: C8', text) > 0);
    AssertTrue('term rz fallthrough mvi', Pos(#9 + 'MVI' + #9 + 'A, $41' + #9 + '; 0101: 3E 41', text) > 0);
    AssertTrue('term rz fallthrough ret', Pos(#9 + 'RET' + #9 + #9 + '; 0103: C9', text) > 0);
    AssertEquals('term rz no ds', 0, Pos('.ds', text));

    memory.Clear;
    memory.LoadBytes($0100, [$D0]); // RNC followed by code
    memory.LoadBytes($0101, [$3E, $43, $C9]);
    cpu.ReadMem := @memory.ReadMem;
    lines.Clear;
    RenderDisassembly(cpu, memAdapter, $0100, $0103,
      DefaultDisasmOptions('8080', 'bin'), nil, lines, nil);
    text := lines.Text;
    AssertTrue('term rnc emitted', Pos(#9 + 'RNC' + #9 + #9 + '; 0100: D0', text) > 0);
    AssertTrue('term rnc fallthrough', Pos(#9 + 'MVI' + #9 + 'A, $43' + #9 + '; 0101: 3E 43', text) > 0);

    // A macro ending in a conditional return also falls through.
    memory.Clear;
    memory.LoadBytes($0100, [$C8, $3E, $42, $C9]);
    cpu.ReadMem := @memory.ReadMem;
    lines.Clear;
    RenderDisassembly(cpu, memAdapter, $0100, $0103,
      DefaultDisasmOptions('8080', 'bin'), spec, lines, nil);
    text := lines.Text;
    AssertTrue('term cond macro call', Pos(#9 + 'MAYBE_RET()' + #9 + '; 0100: C8', text) > 0);
    AssertTrue('term cond macro fallthrough', Pos(#9 + 'MVI' + #9 + 'A, $42' + #9 + '; 0101: 3E 42', text) > 0);
    AssertTrue('term cond macro ret', Pos(#9 + 'RET' + #9 + #9 + '; 0103: C9', text) > 0);

    // Macro whose final step is RET stops fallthrough.
    memory.Clear;
    memory.LoadBytes($0100, [$3E, $00, $C9, $AA, $BB]);
    cpu.ReadMem := @memory.ReadMem;
    lines.Clear;
    RenderDisassembly(cpu, memAdapter, $0100, $0104,
      DefaultDisasmOptions('8080', 'bin'), spec, lines, nil);
    text := lines.Text;
    AssertTrue('term macro call', Pos(#9 + 'FINISH()' + #9 + '; 0100: 3E 00 C9', text) > 0);
    AssertTrue('term macro following data 1', Pos(#9 + '.byte' + #9 + '$AA' + #9 + '; 0103: AA', text) > 0);
    AssertTrue('term macro following data 2', Pos(#9 + '.byte' + #9 + '$BB' + #9 + '; 0104: BB', text) > 0);
    AssertEquals('term macro no following decode', 0, Pos('; 0103: 3E', text));

    // CALL keeps fallthrough and decodes both fallthrough and target code.
    memory.Clear;
    memory.LoadBytes($0100, [
      $CD, $08, $01,       // 0100: CALL $0108
      $3E, $41, $C9,       // 0103: MVI A, $41; RET
      $00, $00,            // 0106..0107 data zeros
      $3E, $42, $C9        // 0108: MVI A, $42; RET
    ]);
    cpu.ReadMem := @memory.ReadMem;
    lines.Clear;
    RenderDisassembly(cpu, memAdapter, $0100, $010A,
      DefaultDisasmOptions('8080', 'bin'), nil, lines, nil);
    text := lines.Text;
    AssertTrue('term call target', Pos(#9 + 'CALL' + #9 + 'L0108' + #9 + '; 0100: CD 08 01', text) > 0);
    AssertTrue('term call fallthrough', Pos(#9 + 'MVI' + #9 + 'A, $41' + #9 + '; 0103: 3E 41', text) > 0);
    AssertTrue('term call target code', Pos(#9 + 'MVI' + #9 + 'A, $42' + #9 + '; 0108: 3E 42', text) > 0);
    AssertTrue('term call data zero run', Pos(#9 + '.ds' + #9 + '2, $00' + #9 + '; 0106: 00 00', text) > 0);

    // Conditional jump keeps fallthrough and decodes its target too.
    memory.Clear;
    memory.LoadBytes($0100, [
      $CA, $08, $01,       // 0100: JZ $0108
      $3E, $43, $C9,       // 0103: MVI A, $43; RET
      $00, $00,            // 0106..0107 data zeros
      $3E, $44, $C9        // 0108: MVI A, $44; RET
    ]);
    cpu.ReadMem := @memory.ReadMem;
    lines.Clear;
    RenderDisassembly(cpu, memAdapter, $0100, $010A,
      DefaultDisasmOptions('8080', 'bin'), nil, lines, nil);
    text := lines.Text;
    AssertTrue('term cond jump operand', Pos(#9 + 'JZ' + #9 + 'L0108' + #9 + '; 0100: CA 08 01', text) > 0);
    AssertTrue('term cond jump fallthrough', Pos(#9 + 'MVI' + #9 + 'A, $43' + #9 + '; 0103: 3E 43', text) > 0);
    AssertTrue('term cond jump target code', Pos(#9 + 'MVI' + #9 + 'A, $44' + #9 + '; 0108: 3E 44', text) > 0);

    // 6502 RTS and RTI are terminators; JMP target after data is decoded.
    memory.Clear;
    memory.LoadBytes($0100, [$60, $00, $00]);
    cpu6502.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    lines.Clear;
    RenderDisassembly(cpu6502, memAdapter, $0100, $0102,
      DefaultDisasmOptions('6502', 'bin'), nil, lines, nil);
    text := lines.Text;
    AssertTrue('term 6502 rts', Pos(#9 + 'RTS' + #9 + #9 + '; 0100: 60', text) > 0);
    AssertTrue('term 6502 rts data', Pos(#9 + '.ds' + #9 + '2, $00' + #9 + '; 0101: 00 00', text) > 0);

    memory.Clear;
    memory.LoadBytes($0100, [$40, $00, $00]);
    cpu6502.ReadMem := @memory.ReadMem;
    lines.Clear;
    RenderDisassembly(cpu6502, memAdapter, $0100, $0102,
      DefaultDisasmOptions('6502', 'bin'), nil, lines, nil);
    text := lines.Text;
    AssertTrue('term 6502 rti', Pos(#9 + 'RTI' + #9 + #9 + '; 0100: 40', text) > 0);
    AssertTrue('term 6502 rti data', Pos(#9 + '.ds' + #9 + '2, $00' + #9 + '; 0101: 00 00', text) > 0);

    memory.Clear;
    memory.LoadBytes($0100, [
      $4C, $06, $01,       // 0100: JMP $0106
      $00, $00, $00,       // 0103..0105 zero data
      $A9, $42, $60        // 0106: LDA #$42; RTS
    ]);
    cpu6502.ReadMem := @memory.ReadMem;
    lines.Clear;
    RenderDisassembly(cpu6502, memAdapter, $0100, $0108,
      DefaultDisasmOptions('6502', 'bin'), nil, lines, nil);
    text := lines.Text;
    AssertTrue('term 6502 jmp target', Pos(#9 + 'JMP' + #9 + 'L0106' + #9 + '; 0100: 4C 06 01', text) > 0);
    AssertTrue('term 6502 jmp data', Pos(#9 + '.ds' + #9 + '3, $00' + #9 + '; 0103: 00 00 00', text) > 0);
    AssertTrue('term 6502 jmp target code', Pos(#9 + 'LDA' + #9 + '#42' + #9 + '; 0106: A9 42', text) > 0);
  finally
    lines2.Free;
    lines.Free;
    cpu6502.Free;
    cpu.Free;
    memory.Free;
    spec.Free;
    DeleteSpecFolder(specDir);
  end;
end;

procedure TTestDisasm.TestGroupedByteData;
var
  memory: TTestMemory;
  memAdapter: TDisasmMemory;
  cpu: TCPU_8080;
  lines: TStringList;
  text, text2: string;
  i: integer;

  procedure RenderData(const data: array of byte; out aText: string);
  var
    targetAddr, j: integer;
    bytes: TBytes;
  begin
    targetAddr := $0103 + Length(data);
    SetLength(bytes, 3 + Length(data) + 1);
    bytes[0] := $C3;
    bytes[1] := targetAddr and $FF;
    bytes[2] := (targetAddr shr 8) and $FF;
    for j := 0 to High(data) do begin
      bytes[3 + j] := data[j];
    end;
    bytes[3 + Length(data)] := $76;
    memory.Clear;
    memory.LoadBytes($0100, bytes);
    cpu.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    lines.Clear;
    RenderDisassembly(cpu, memAdapter, $0100, targetAddr,
      DefaultDisasmOptions('8080', 'bin'), nil, lines, nil);
    aText := lines.Text;
  end;

begin
  memory := TTestMemory.Create;
  cpu := TCPU_8080.Create;
  lines := TStringList.Create;
  try
    // Runs of up to 4 bytes keep one .byte line per byte.
    RenderData([$11, $22, $33, $44], text);
    for i := 0 to 3 do begin
      AssertTrue('group short line ' + IntToStr(i),
        Pos(#9 + '.byte' + #9 + Format('$%.2X', [$11 + $11 * i]) + #9 + '; ' +
          Format('%.4X: %.2X', [$0103 + i, $11 + $11 * i]), text) > 0);
    end;
    AssertEquals('group short not grouped', 0, Pos('.byte' + #9 + '$11,', text));

    // 5..8 bytes are grouped into one .byte line.
    RenderData([$01, $02, $03, $04, $05], text);
    AssertTrue('group five bytes',
      Pos(#9 + '.byte' + #9 + '$01, $02, $03, $04, $05' + #9 + '; 0103: 01 02 03 04 05', text) > 0);

    // More than 8 bytes split into groups of 8 plus remainder.
    RenderData([$01, $02, $03, $04, $05, $06, $07, $08, $09], text);
    AssertTrue('group nine first',
      Pos(#9 + '.byte' + #9 + '$01, $02, $03, $04, $05, $06, $07, $08' + #9 +
        '; 0103: 01 02 03 04 05 06 07 08', text) > 0);
    AssertTrue('group nine second',
      Pos(#9 + '.byte' + #9 + '$09' + #9 + '; 010B: 09', text) > 0);

    // An isolated zero inside a long run stays in the grouped .byte line.
    RenderData([$AA, $00, $BB, $CC, $DD, $EE], text);
    AssertTrue('group isolated zero',
      Pos(#9 + '.byte' + #9 + '$AA, $00, $BB, $CC, $DD, $EE' + #9 +
        '; 0103: AA 00 BB CC DD EE', text) > 0);
    AssertEquals('group isolated zero no ds', 0, Pos('.ds', text));

    // A run of two zeros still uses .ds and separates byte runs.
    RenderData([$AA, $BB, $00, $00, $CC, $DD], text);
    AssertTrue('group zero byte 1', Pos(#9 + '.byte' + #9 + '$AA' + #9 + '; 0103: AA', text) > 0);
    AssertTrue('group zero byte 2', Pos(#9 + '.byte' + #9 + '$BB' + #9 + '; 0104: BB', text) > 0);
    AssertTrue('group zero ds', Pos(#9 + '.ds' + #9 + '2, $00' + #9 + '; 0105: 00 00', text) > 0);
    AssertTrue('group zero byte 3', Pos(#9 + '.byte' + #9 + '$CC' + #9 + '; 0107: CC', text) > 0);
    AssertTrue('group zero byte 4', Pos(#9 + '.byte' + #9 + '$DD' + #9 + '; 0108: DD', text) > 0);

    // Grouping is deterministic.
    RenderData([$01, $02, $03, $04, $05, $06, $07, $08, $09, $0A], text);
    text2 := text;
    RenderData([$01, $02, $03, $04, $05, $06, $07, $08, $09, $0A], text);
    AssertEquals('group deterministic', text2, text);
    AssertTrue('group ten first',
      Pos(#9 + '.byte' + #9 + '$01, $02, $03, $04, $05, $06, $07, $08' + #9 +
        '; 0103: 01 02 03 04 05 06 07 08', text) > 0);
    AssertTrue('group ten second',
      Pos(#9 + '.byte' + #9 + '$09, $0A' + #9 + '; 010B: 09 0A', text) > 0);
  finally
    lines.Free;
    cpu.Free;
    memory.Free;
  end;
end;


procedure TTestDisasm.TestSelfModifyingCodeDetection;
var
  memory: TTestMemory;
  memAdapter: TDisasmMemory;
  cpu: TCPU_8080;
  cpu6502: TCPU_6502;
  lines, warnings: TStringList;
  text: string;
begin
  memory := TTestMemory.Create;
  cpu := TCPU_8080.Create;
  cpu6502 := TCPU_6502.Create;
  lines := TStringList.Create;
  warnings := TStringList.Create;
  try
    // STA $0101 writes into its own operand bytes -> self-modifying code.
    memory.Clear;
    memory.LoadBytes($0100, [
      $32, $01, $01,        // 0100: STA $0101 (self-modifying)
      $C9,                  // 0103: RET
      $3E, $42, $C9,        // 0104: MVI A, $42; RET (gray-zone code)
      $00, $00, $00,        // 0107..0109: gray-zone zero run -> .ds 3
      $3E, $43, $76         // 010A: MVI A, $43; HLT
    ]);
    cpu.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    RenderDisassembly(cpu, memAdapter, $0100, $010C,
      DefaultDisasmOptions('8080', 'bin'), nil, lines, warnings);
    text := lines.Text;
    AssertEquals('smc warning count', 0, warnings.Count);
    AssertEquals('smc no collector warning', 0, Pos('self-modifying code', LowerCase(warnings.Text)));
    AssertTrue('smc writes comment before modifier',
      Pos(#9 + '; WARNING: self-modifying code: writes $0101' + LineEnding +
        #9 + '; WARNING: self-modifying code: modified by $0100' + LineEnding +
        #9 + 'STA', text) > 0);
    AssertTrue('smc decodes after ret',
      Pos(#9 + 'MVI' + #9 + 'A, $42' + #9 + '; 0104: 3E 42', text) > 0);
    AssertTrue('smc gray zero run ds',
      Pos(#9 + '.ds' + #9 + '3, $00' + #9 + '; 0107: 00 00 00', text) > 0);
    AssertEquals('smc gray zeros not nops', 0, Pos(#9 + 'NOP', text));
    AssertTrue('smc decodes after zero run',
      Pos(#9 + 'MVI' + #9 + 'A, $43' + #9 + '; 010A: 3E 43', text) > 0);

    // A direct store to ordinary data does not trigger SMC mode.
    memory.Clear;
    memory.LoadBytes($0100, [
      $3E, $41,             // 0100: MVI A, $41
      $32, $20, $02,        // 0102: STA $0220 (outside code/range)
      $C9,                  // 0105: RET
      $00, $00, $00         // 0106..0108: post-RET data
    ]);
    cpu.ReadMem := @memory.ReadMem;
    lines.Clear;
    warnings.Clear;
    RenderDisassembly(cpu, memAdapter, $0100, $0108,
      DefaultDisasmOptions('8080', 'bin'), nil, lines, warnings);
    text := lines.Text;
    AssertEquals('non-smc warning count', 0, warnings.Count);
    AssertEquals('non-smc no comments', 0, Pos('WARNING: self-modifying code', text));
    AssertTrue('non-smc post-ret ds',
      Pos(#9 + '.ds' + #9 + '3, $00' + #9 + '; 0106: 00 00 00', text) > 0);
    AssertEquals('non-smc no decoded code after ret', 0, Pos('0106: 3E', text));

    // 6502 direct store into code also triggers SMC mode.
    memory.Clear;
    memory.LoadBytes($0100, [
      $8D, $01, $01,        // 0100: STA $0101
      $60,                  // 0103: RTS
      $A9, $05, $60         // 0104: LDA #$05; RTS
    ]);
    cpu6502.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    lines.Clear;
    warnings.Clear;
    RenderDisassembly(cpu6502, memAdapter, $0100, $0106,
      DefaultDisasmOptions('6502', 'bin'), nil, lines, warnings);
    text := lines.Text;
    AssertEquals('6502 smc warning count', 0, warnings.Count);
    AssertTrue('6502 smc comment',
      Pos('WARNING: self-modifying code: writes $0101', text) > 0);
    AssertTrue('6502 smc after rts',
      Pos(#9 + 'LDA' + #9 + '#05' + #9 + '; 0104: A9 05', text) > 0);
  finally
    warnings.Free;
    lines.Free;
    cpu6502.Free;
    cpu.Free;
    memory.Free;
  end;
end;

procedure TTestDisasm.TestSMCCommentAnnotations;
var
  memory: TTestMemory;
  memAdapter: TDisasmMemory;
  cpu: TCPU_8080;
  lines, lines2, warnings: TStringList;
  text: string;
begin
  memory := TTestMemory.Create;
  cpu := TCPU_8080.Create;
  lines := TStringList.Create;
  lines2 := TStringList.Create;
  warnings := TStringList.Create;
  try
    memory.Clear;
    memory.LoadBytes($0100, [
      $22, $07, $01,        // 0100: SHLD $0107 (writes 0107 and 0108)
      $32, $07, $01,        // 0103: STA $0107 (writes 0107)
      $00,                  // 0106: NOP
      $3E, $00,             // 0107: MVI A, $00 (target instruction)
      $C9                   // 0109: RET
    ]);
    cpu.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    RenderDisassembly(cpu, memAdapter, $0100, $0109,
      DefaultDisasmOptions('8080', 'bin'), nil, lines, warnings);
    text := lines.Text;
    AssertTrue('shld writes both targets',
      Pos(#9 + '; WARNING: self-modifying code: writes $0107, $0108' + LineEnding +
        #9 + 'SHLD', text) > 0);
    AssertTrue('sta writes target dedup',
      Pos(#9 + '; WARNING: self-modifying code: writes $0107' + LineEnding +
        #9 + 'STA', text) > 0);
    AssertTrue('target lists sorted modifiers once',
      Pos(#9 + '; WARNING: self-modifying code: modified by $0100, $0103' + LineEnding +
        #9 + 'MVI', text) > 0);
    AssertEquals('shld no collector warnings', 0, warnings.Count);
    RenderDisassembly(cpu, memAdapter, $0100, $0109,
      DefaultDisasmOptions('8080', 'bin'), nil, lines2, warnings);
    AssertEquals('smc comment output deterministic', text, lines2.Text);

    // Modifier located after the modified instruction.
    memory.Clear;
    memory.LoadBytes($0200, [
      $3E, $00,             // 0200: MVI A, $00 (target operand at 0201)
      $32, $01, $02,        // 0202: STA $0201 (modifier after target)
      $C9                   // 0205: RET
    ]);
    cpu.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    lines.Clear;
    warnings.Clear;
    RenderDisassembly(cpu, memAdapter, $0200, $0205,
      DefaultDisasmOptions('8080', 'bin'), nil, lines, warnings);
    text := lines.Text;
    AssertTrue('earlier target gets modified-by comment',
      Pos(#9 + '; WARNING: self-modifying code: modified by $0202' + LineEnding +
        #9 + 'MVI' + #9 + 'A, $00', text) > 0);
    AssertTrue('later modifier gets writes comment',
      Pos(#9 + '; WARNING: self-modifying code: writes $0201' + LineEnding +
        #9 + 'STA', text) > 0);
    AssertEquals('later modifier no collector warning', 0, warnings.Count);
  finally
    warnings.Free;
    lines2.Free;
    lines.Free;
    cpu.Free;
    memory.Free;
  end;
end;

procedure TTestDisasm.TestNoOperandSpacing;
var
  memory: TTestMemory;
  cpu: TCPU_8080;
  lines: TStringList;
  text: string;
begin
  memory := TTestMemory.Create;
  cpu := TCPU_8080.Create;
  lines := TStringList.Create;
  try
    memory.Clear;
    memory.LoadBytes($052F, [$17]);
    cpu.ReadMem := @memory.ReadMem;
    RenderDisassembly(cpu, TestMemoryAdapter(memory), $052F, $052F,
      DefaultDisasmOptions('8080', 'bin'), nil, lines, nil);
    text := lines.Text;
    AssertTrue('no-operand RAL two tabs',
      Pos(#9 + 'RAL' + #9 + #9 + '; 052F: 17', text) > 0);
    AssertEquals('no-operand RAL no single tab',
      0, Pos(#9 + 'RAL' + #9 + '; 052F: 17', text));
  finally
    lines.Free;
    cpu.Free;
    memory.Free;
  end;
end;

procedure TTestDisasm.TestCPUdisMatchesSharedRenderer;
var
  binPath, outText, errText: string;
  memory: TTestMemory;
  cpu: TCPU_8080;
  lines: TStringList;
  rc: integer;
begin
  binPath := UniqueTempPath('shared') + '.bin';
  memory := TTestMemory.Create;
  cpu := TCPU_8080.Create;
  lines := TStringList.Create;
  try
    WriteBytesFile(binPath, [$3E, $41, $76, $21, $06, $01, $C3, $00, $01]);
    memory.Clear;
    memory.LoadBytes($0100, [$3E, $41, $76, $21, $06, $01, $C3, $00, $01]);
    cpu.ReadMem := @memory.ReadMem;
    RenderDisassembly(cpu, TestMemoryAdapter(memory), $0100, $0108,
      DefaultDisasmOptions('8080', 'bin'), nil, lines, nil);
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', binPath], outText, errText);
    AssertEquals('shared/cli rc', 0, rc);
    AssertEquals('shared/cli output identical', lines.Text, outText);
    AssertEquals('shared/cli no stderr', '', errText);
  finally
    DeleteFile(binPath);
    lines.Free;
    cpu.Free;
    memory.Free;
  end;
end;

procedure TTestDisasm.TestRetroAssemblerRoundTrip;
var
  dllPath, workDir, asmPath, outPath, output, source, samplePath, specDir: string;
  memory: TTestMemory;
  memAdapter: TDisasmMemory;
  cpu8080: TCPU_8080;
  cpu6502: TCPU_6502;
  roots: TDisasmRootArray;
  spec: TDisasmSpec;
  lines: TStringList;
  raw, assembled: TBytes;
  sample, expected: TBytes;
  startAddr: word;
  payloadLen, rc, i: integer;
begin
  dllPath := FindRetroAssembler;
  if dllPath = '' then begin
    Exit;
  end;
  AssertTrue('dotnet available', FileExists('/usr/bin/dotnet') or FileExists('/usr/local/bin/dotnet'));
  workDir := UniqueTempPath('roundtrip');
  ForceDirectories(workDir);
  memory := TTestMemory.Create;
  cpu8080 := TCPU_8080.Create;
  cpu6502 := TCPU_6502.Create;
  lines := TStringList.Create;
  specDir := '';
  spec := nil;
  try
    // Raw 8080 round-trip.
    raw := nil;
    SetLength(raw, 3);
    raw[0] := $3E;
    raw[1] := $41;
    raw[2] := $76;
    memory.Clear;
    memory.LoadBytes($0100, raw);
    cpu8080.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    RenderDisassembly(cpu8080, memAdapter, $0100, $0102, DefaultDisasmOptions('8080', 'bin'), nil, lines, nil);
    asmPath := IncludeTrailingPathDelimiter(workDir) + 'raw8080.asm';
    outPath := IncludeTrailingPathDelimiter(workDir) + 'raw8080.bin';
    WriteTextFile(asmPath, lines.Text);
    rc := RunRetroAssembler(dllPath, asmPath, outPath, output);
    AssertEquals('8080 roundtrip assembler rc: ' + output, 0, rc);
    assembled := ReadBytesFile(outPath);
    AssertEquals('8080 roundtrip length', 3, Length(assembled));
    for i := 0 to 2 do begin
      AssertEquals('8080 roundtrip byte ' + IntToStr(i), raw[i], assembled[i]);
    end;

    // 6502 round-trip.
    raw := nil;
    SetLength(raw, 8);
    raw[0] := $A9; raw[1] := $01; raw[2] := $BD; raw[3] := $34;
    raw[4] := $12; raw[5] := $4C; raw[6] := $00; raw[7] := $01;
    memory.Clear;
    memory.LoadBytes($0100, raw);
    cpu6502.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    lines.Clear;
    RenderDisassembly(cpu6502, memAdapter, $0100, $0107, DefaultDisasmOptions('6502', 'bin'), nil, lines, nil);
    asmPath := IncludeTrailingPathDelimiter(workDir) + 'raw6502.asm';
    outPath := IncludeTrailingPathDelimiter(workDir) + 'raw6502.bin';
    WriteTextFile(asmPath, lines.Text);
    rc := RunRetroAssembler(dllPath, asmPath, outPath, output);
    AssertEquals('6502 roundtrip assembler rc: ' + output, 0, rc);
    assembled := ReadBytesFile(outPath);
    AssertEquals('6502 roundtrip length', 8, Length(assembled));
    for i := 0 to 7 do begin
      AssertEquals('6502 roundtrip byte ' + IntToStr(i), raw[i], assembled[i]);
    end;

    // Non-code zero run .ds round-trip (including trailing zeros).
    specDir := MakeSpecFolder('dsrt', '',
      '.macro DAI_print(msgAddr: string)' + LineEnding +
      #9 + 'lxi H, msgAddr' + LineEnding + #9 + 'call $DB32' + LineEnding + '.endmacro' + LineEnding +
      '.macro DAI_SetVSyncInt(addr: code)' + LineEnding +
      #9 + 'lxi H, addr' + LineEnding + #9 + 'shld $0070' + LineEnding + '.endmacro' + LineEnding);
    spec := TDisasmSpec.Create;
    spec.LoadFromDirectory(specDir);
    SetLength(raw, 32);
    FillChar(raw[0], Length(raw), 0);
    raw[0] := $21; raw[1] := $08; raw[2] := $04; raw[3] := $CD;
    raw[4] := $32; raw[5] := $DB; raw[6] := $01; raw[7] := $00;
    raw[8] := $01; raw[9] := $41;
    memory.Clear;
    memory.LoadBytes($0400, raw);
    cpu8080.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    lines.Clear;
    RenderDisassembly(cpu8080, memAdapter, $0400, $041F,
      DefaultDisasmOptions('8080', 'bin'), spec, lines, nil);
    AssertTrue('ds roundtrip source', Pos(#9 + '.ds' + #9 + '22, $00' + #9 + '; 040A:', lines.Text) > 0);
    asmPath := IncludeTrailingPathDelimiter(workDir) + 'zerods.asm';
    outPath := IncludeTrailingPathDelimiter(workDir) + 'zerods.bin';
    WriteTextFile(asmPath, lines.Text);
    rc := RunRetroAssembler(dllPath, asmPath, outPath, output);
    AssertEquals('ds roundtrip assembler rc: ' + output, 0, rc);
    assembled := ReadBytesFile(outPath);
    AssertEquals('ds roundtrip length', 32, Length(assembled));
    for i := 0 to 31 do begin
      AssertEquals('ds roundtrip byte ' + IntToStr(i), raw[i], assembled[i]);
    end;

    // Additional code root round-trip (post-RET data and decoded code after data).
    raw := nil;
    SetLength(raw, 7);
    raw[0] := $C9; raw[1] := $00; raw[2] := $00; raw[3] := $00;
    raw[4] := $3E; raw[5] := $41; raw[6] := $C9;
    memory.Clear;
    memory.LoadBytes($0100, raw);
    cpu8080.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    lines.Clear;
    roots := nil;
    SetLength(roots, 1);
    roots[0] := $0104;
    RenderDisassembly(cpu8080, memAdapter, $0100, $0106,
      DefaultDisasmOptions('8080', 'bin'), nil, lines, nil, roots);
    asmPath := IncludeTrailingPathDelimiter(workDir) + 'roots8080.asm';
    outPath := IncludeTrailingPathDelimiter(workDir) + 'roots8080.bin';
    WriteTextFile(asmPath, lines.Text);
    rc := RunRetroAssembler(dllPath, asmPath, outPath, output);
    AssertEquals('roots roundtrip assembler rc: ' + output, 0, rc);
    assembled := ReadBytesFile(outPath);
    AssertEquals('roots roundtrip length', 7, Length(assembled));
    for i := 0 to 6 do begin
      AssertEquals('roots roundtrip byte ' + IntToStr(i), raw[i], assembled[i]);
    end;

    // Non-zero and zero data after JMP with a referenced target round-trip.
    raw := nil;
    SetLength(raw, 11);
    raw[0] := $C3; raw[1] := $08; raw[2] := $01;
    raw[3] := $AA; raw[4] := $BB;
    raw[5] := $00; raw[6] := $00; raw[7] := $00;
    raw[8] := $3E; raw[9] := $41; raw[10] := $C9;
    memory.Clear;
    memory.LoadBytes($0100, raw);
    cpu8080.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    lines.Clear;
    RenderDisassembly(cpu8080, memAdapter, $0100, $010A,
      DefaultDisasmOptions('8080', 'bin'), nil, lines, nil);
    AssertTrue('term roundtrip source', Pos(#9 + '.byte' + #9 + '$AA' + #9 + '; 0103: AA', lines.Text) > 0);
    asmPath := IncludeTrailingPathDelimiter(workDir) + 'termdata8080.asm';
    outPath := IncludeTrailingPathDelimiter(workDir) + 'termdata8080.bin';
    WriteTextFile(asmPath, lines.Text);
    rc := RunRetroAssembler(dllPath, asmPath, outPath, output);
    AssertEquals('term data roundtrip assembler rc: ' + output, 0, rc);
    assembled := ReadBytesFile(outPath);
    AssertEquals('term data roundtrip length', 11, Length(assembled));
    for i := 0 to 10 do begin
      AssertEquals('term data roundtrip byte ' + IntToStr(i), raw[i], assembled[i]);
    end;

    // Grouped .byte data after JMP round-trip.
    raw := nil;
    SetLength(raw, 14);
    raw[0] := $C3; raw[1] := $0D; raw[2] := $01;
    for i := 0 to 9 do begin
      raw[3 + i] := i + 1;
    end;
    raw[13] := $76;
    memory.Clear;
    memory.LoadBytes($0100, raw);
    cpu8080.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    lines.Clear;
    RenderDisassembly(cpu8080, memAdapter, $0100, $010D,
      DefaultDisasmOptions('8080', 'bin'), nil, lines, nil);
    AssertTrue('group roundtrip first line',
      Pos(#9 + '.byte' + #9 + '$01, $02, $03, $04, $05, $06, $07, $08' + #9 +
        '; 0103: 01 02 03 04 05 06 07 08', lines.Text) > 0);
    AssertTrue('group roundtrip second line',
      Pos(#9 + '.byte' + #9 + '$09, $0A' + #9 + '; 010B: 09 0A', lines.Text) > 0);
    asmPath := IncludeTrailingPathDelimiter(workDir) + 'grouped8080.asm';
    outPath := IncludeTrailingPathDelimiter(workDir) + 'grouped8080.bin';
    WriteTextFile(asmPath, lines.Text);
    rc := RunRetroAssembler(dllPath, asmPath, outPath, output);
    AssertEquals('group roundtrip assembler rc: ' + output, 0, rc);
    assembled := ReadBytesFile(outPath);
    AssertEquals('group roundtrip length', 14, Length(assembled));
    for i := 0 to 13 do begin
      AssertEquals('group roundtrip byte ' + IntToStr(i), raw[i], assembled[i]);
    end;

    // Self-modifying code gray-zone round-trip.
    raw := nil;
    SetLength(raw, 13);
    raw[0] := $32; raw[1] := $01; raw[2] := $01;
    raw[3] := $C9;
    raw[4] := $3E; raw[5] := $42; raw[6] := $C9;
    raw[7] := $00; raw[8] := $00; raw[9] := $00;
    raw[10] := $3E; raw[11] := $43; raw[12] := $76;
    memory.Clear;
    memory.LoadBytes($0100, raw);
    cpu8080.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    lines.Clear;
    RenderDisassembly(cpu8080, memAdapter, $0100, $010C,
      DefaultDisasmOptions('8080', 'bin'), nil, lines, nil);
    asmPath := IncludeTrailingPathDelimiter(workDir) + 'smc8080.asm';
    outPath := IncludeTrailingPathDelimiter(workDir) + 'smc8080.bin';
    WriteTextFile(asmPath, lines.Text);
    rc := RunRetroAssembler(dllPath, asmPath, outPath, output);
    AssertEquals('smc roundtrip assembler rc: ' + output, 0, rc);
    assembled := ReadBytesFile(outPath);
    AssertEquals('smc roundtrip length', 13, Length(assembled));
    for i := 0 to 12 do begin
      AssertEquals('smc roundtrip byte ' + IntToStr(i), raw[i], assembled[i]);
    end;

    // Code macro entry root round-trip.
    raw := nil;
    SetLength(raw, 11);
    raw[0] := $21; raw[1] := $08; raw[2] := $01; raw[3] := $22;
    raw[4] := $70; raw[5] := $00; raw[6] := $C9; raw[7] := $00;
    raw[8] := $3E; raw[9] := $42; raw[10] := $C9;
    memory.Clear;
    memory.LoadBytes($0100, raw);
    cpu8080.ReadMem := @memory.ReadMem;
    memAdapter := TestMemoryAdapter(memory);
    lines.Clear;
    RenderDisassembly(cpu8080, memAdapter, $0100, $010A,
      DefaultDisasmOptions('8080', 'bin'), spec, lines, nil);
    AssertTrue('code macro roundtrip source',
      Pos(#9 + 'DAI_SetVSyncInt(L0108)' + #9 + '; 0100: 21 08 01 22 70 00', lines.Text) > 0);
    asmPath := IncludeTrailingPathDelimiter(workDir) + 'codemacro8080.asm';
    outPath := IncludeTrailingPathDelimiter(workDir) + 'codemacro8080.bin';
    WriteTextFile(asmPath, lines.Text);
    rc := RunRetroAssembler(dllPath, asmPath, outPath, output);
    AssertEquals('code macro roundtrip assembler rc: ' + output, 0, rc);
    assembled := ReadBytesFile(outPath);
    AssertEquals('code macro roundtrip length', 11, Length(assembled));
    for i := 0 to 10 do begin
      AssertEquals('code macro roundtrip byte ' + IntToStr(i), raw[i], assembled[i]);
    end;

    // DAI-software helloworld .prg round-trip (header + payload).
    samplePath := FindRepoPath('examples' + PathDelim + 'DAI' + PathDelim + 'prog' + PathDelim + 'helloworld.prg');
    if samplePath <> '' then begin
      expected := ReadBytesFile(samplePath);
      AssertTrue('prg sample size', Length(expected) > 3);
      startAddr := (expected[0] and $FF) or ((expected[1] and $FF) shl 8);
      payloadLen := Length(expected) - 2;
      SetLength(sample, payloadLen);
      for i := 0 to payloadLen - 1 do begin
        sample[i] := expected[2 + i];
      end;
      memory.Clear;
      memory.LoadBytes(startAddr, sample);
      cpu8080.ReadMem := @memory.ReadMem;
      memAdapter := TestMemoryAdapter(memory);
      lines.Clear;
      RenderDisassembly(cpu8080, memAdapter, startAddr, startAddr + payloadLen - 1,
        DefaultDisasmOptions('8080', 'prg'), nil, lines, nil);
      source := lines.Text;
      AssertTrue('prg source format', Pos('.format "prg"' + LineEnding, source) > 0);
      asmPath := IncludeTrailingPathDelimiter(workDir) + 'helloworld.asm';
      outPath := IncludeTrailingPathDelimiter(workDir) + 'helloworld.prg';
      WriteTextFile(asmPath, source);
      rc := RunRetroAssembler(dllPath, asmPath, outPath, output);
      AssertEquals('prg roundtrip assembler rc: ' + output, 0, rc);
      assembled := ReadBytesFile(outPath);
      AssertEquals('prg roundtrip size', Length(expected), Length(assembled));
      for i := 0 to Length(expected) - 1 do begin
        AssertEquals('prg roundtrip byte ' + IntToStr(i), expected[i], assembled[i]);
      end;
    end;
  finally
    DeleteFile(IncludeTrailingPathDelimiter(workDir) + 'raw8080.asm');
    DeleteFile(IncludeTrailingPathDelimiter(workDir) + 'raw8080.bin');
    DeleteFile(IncludeTrailingPathDelimiter(workDir) + 'raw6502.asm');
    DeleteFile(IncludeTrailingPathDelimiter(workDir) + 'raw6502.bin');
    DeleteFile(IncludeTrailingPathDelimiter(workDir) + 'roots8080.asm');
    DeleteFile(IncludeTrailingPathDelimiter(workDir) + 'roots8080.bin');
    DeleteFile(IncludeTrailingPathDelimiter(workDir) + 'termdata8080.asm');
    DeleteFile(IncludeTrailingPathDelimiter(workDir) + 'termdata8080.bin');
    DeleteFile(IncludeTrailingPathDelimiter(workDir) + 'zerods.asm');
    DeleteFile(IncludeTrailingPathDelimiter(workDir) + 'zerods.bin');
    DeleteFile(IncludeTrailingPathDelimiter(workDir) + 'grouped8080.asm');
    DeleteFile(IncludeTrailingPathDelimiter(workDir) + 'grouped8080.bin');
    DeleteFile(IncludeTrailingPathDelimiter(workDir) + 'smc8080.asm');
    DeleteFile(IncludeTrailingPathDelimiter(workDir) + 'smc8080.bin');
    DeleteFile(IncludeTrailingPathDelimiter(workDir) + 'codemacro8080.asm');
    DeleteFile(IncludeTrailingPathDelimiter(workDir) + 'codemacro8080.bin');
    DeleteFile(IncludeTrailingPathDelimiter(workDir) + 'helloworld.asm');
    DeleteFile(IncludeTrailingPathDelimiter(workDir) + 'helloworld.prg');
    RemoveDir(workDir);
    spec.Free;
    if specDir <> '' then begin
      DeleteSpecFolder(specDir);
    end;
    lines.Free;
    cpu6502.Free;
    cpu8080.Free;
    memory.Free;
  end;
end;

initialization
  RegisterTest(TTestDisasm);
end.
