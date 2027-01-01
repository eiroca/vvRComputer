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
unit TestCPUdis;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  {$IFDEF UNIX}
  BaseUnix,
  {$ENDIF}
  uCPU, uCPUdisCLI, uCPUdisImage, uCPUdisEngine, uCPUdisBasic, uCPUdisDTcli;

type
  TTestCPUdis = class(TTestCase)
  private
    procedure WriteFileBytes(const fileName: string; const bytes: TBytes);
  published
    procedure TestParseAddressValue;
    procedure TestCommandLineErrors;
    procedure TestCLIOutputRouting;
    procedure TestInputLoaders;
    procedure TestInvalidRangesAndExtensions;
    procedure TestDAIBinaryDirect;
    procedure TestDAIBinaryCLIAndOverrides;
    procedure TestDAIBinaryErrors;
    procedure TestCPUNameAliases;
    procedure TestEngineListingFormatAndCPU;
    procedure TestEndAddressAndUnloadedBytes;
    procedure TestExtractCallmTargets;
    procedure TestDTcliFakeConversionsAndCleanup;
    procedure TestCLIDTcliMissingAndFailure;
    procedure TestCLISyntheticBasicModes;
    procedure TestCLIHelloworldDAIAndWAV;
    procedure TestHelpOutput;
    procedure TestSpecResolutionAndErrors;
    procedure TestSpecSymbolSubstitution;
    procedure TestSpecMacroExpansion;
    procedure TestSpecStringMacroEmission;
    procedure TestZeroRunDS;
    procedure TestSpecMalformedErrors;
    procedure TestSpecDAIAndHybridIntegration;
    procedure TestEntryPointOption;
    procedure TestTerminatorTargetCLI;
    procedure TestConditionalReturnAndByteGrouping;
    procedure TestSelfModifyingCodeCLI;
    procedure TestCodeMacroCLI;
    procedure TestNoOperandSpacingCLI;
  end;

implementation

var
  TestTempSeq: integer = 0;

function UniqueTempPath(const tag: string): string;
begin
  Inc(TestTempSeq);
  Result := IncludeTrailingPathDelimiter(GetTempDir) + 'vvr_cpudis_' +
    IntToStr(GetProcessID) + '_' + IntToStr(GetTickCount64) + '_' +
    tag + '_' + IntToStr(TestTempSeq);
end;

procedure DeleteDirTree(const dir: string);
var
  sr: TSearchRec;
  path: string;
begin
  if (dir = '') or not DirectoryExists(dir) then begin
    Exit;
  end;
  if FindFirst(IncludeTrailingPathDelimiter(dir) + '*', faAnyFile, sr) = 0 then begin
    try
      repeat
        if (sr.Name <> '.') and (sr.Name <> '..') then begin
          path := IncludeTrailingPathDelimiter(dir) + sr.Name;
          if (sr.Attr and faDirectory) <> 0 then begin
            DeleteDirTree(path);
          end
          else begin
            DeleteFile(path);
          end;
        end;
      until FindNext(sr) <> 0;
    finally
      FindClose(sr);
    end;
  end;
  RemoveDir(dir);
end;

function FindRepoFile(const relPath: string): string;
var
  dir: string;
  i: integer;
begin
  if FileExists(relPath) then begin
    Result := relPath;
    Exit;
  end;
  dir := GetCurrentDir;
  for i := 1 to 8 do begin
    dir := ExtractFileDir(dir);
    if (dir = '') then begin
      Break;
    end;
    if FileExists(IncludeTrailingPathDelimiter(dir) + relPath) then begin
      Result := IncludeTrailingPathDelimiter(dir) + relPath;
      Exit;
    end;
  end;
  Result := relPath;
end;

procedure WriteTextFile(const fileName: string; const text: string);
var
  fs: TFileStream;
begin
  fs := TFileStream.Create(fileName, fmCreate);
  try
    if Length(text) > 0 then begin
      fs.WriteBuffer(text[1], Length(text));
    end;
  finally
    fs.Free;
  end;
end;

function ReadAllText(const fileName: string): string;
var
  fs: TFileStream;
  len: int64;
begin
  Result := '';
  fs := TFileStream.Create(fileName, fmOpenRead or fmShareDenyNone);
  try
    len := fs.Size;
    if len > 0 then begin
      SetLength(Result, len);
      fs.ReadBuffer(Result[1], LongInt(len));
    end;
  finally
    fs.Free;
  end;
end;

function BytesOf(const a: array of byte): TBytes;
var
  i: integer;
begin
  Result := nil;
  SetLength(Result, Length(a));
  for i := 0 to High(a) do begin
    Result[i] := a[i];
  end;
end;

function BytesFromString(const s: string): TBytes;
var
  i: integer;
begin
  Result := nil;
  SetLength(Result, Length(s));
  for i := 1 to Length(s) do begin
    Result[i - 1] := Ord(s[i]) and $FF;
  end;
end;

function CountSubstr(const text, sub: string): integer;
var
  i: integer;
begin
  Result := 0;
  if sub = '' then begin
    Exit;
  end;
  i := 1;
  while i <= Length(text) - Length(sub) + 1 do begin
    if Copy(text, i, Length(sub)) = sub then begin
      Inc(Result);
      Inc(i, Length(sub));
    end
    else begin
      Inc(i);
    end;
  end;
end;

procedure AppendDAIBlock(var data: TBytes; const body: TBytes);
var
  startPos, len, i, cs: integer;
begin
  len := Length(body);
  startPos := Length(data);
  SetLength(data, startPos + 3 + len + 1);
  data[startPos] := (len shr 8) and $FF;
  data[startPos + 1] := len and $FF;
  cs := DAI_CHECKSUM_INIT;
  cs := DAI_Checksum(cs, data[startPos]);
  cs := DAI_Checksum(cs, data[startPos + 1]);
  data[startPos + 2] := cs and $FF;
  for i := 0 to len - 1 do begin
    data[startPos + 3 + i] := body[i];
  end;
  cs := DAI_CHECKSUM_INIT;
  for i := 0 to len - 1 do begin
    cs := DAI_Checksum(cs, body[i]);
  end;
  data[startPos + 3 + len] := cs and $FF;
end;

function BuildDAIBinary(const name: string; const startAddr: word; const content: TBytes): TBytes;
var
  addrBlock: TBytes;
begin
  Result := nil;
  SetLength(Result, 1);
  Result[0] := DAI_TYPE_BINARY;
  AppendDAIBlock(Result, BytesFromString(name));
  addrBlock := BytesOf([startAddr and $FF, (startAddr shr 8) and $FF]);
  AppendDAIBlock(Result, addrBlock);
  AppendDAIBlock(Result, content);
end;

function BuildDAIBasic(const name: string; const programBytes: TBytes): TBytes;
begin
  Result := nil;
  SetLength(Result, 1);
  Result[0] := DAI_TYPE_BASIC;
  AppendDAIBlock(Result, BytesFromString(name));
  AppendDAIBlock(Result, programBytes);
  AppendDAIBlock(Result, BytesOf([0]));
end;

function ShellQuote(const s: string): string;
begin
  Result := '''' + s + '''';
end;

procedure MakeExecutable(const fileName: string);
begin
  {$IFDEF UNIX}
  fpChmod(fileName, &755);
  {$ENDIF}
end;

procedure CreateFakeDTcli(const scriptPath, logPath, binFixture, basFixture: string);
var
  script: string;
begin
  script := '#!/bin/sh' + LineEnding +
    'printf ''%s\n'' "$@" >> ' + ShellQuote(logPath) + LineEnding +
    'if [ "$1" = "--convert-file=BIN" ]; then' + LineEnding +
    '  cat ' + ShellQuote(binFixture) + ' > "$4" || exit 1' + LineEnding +
    'elif [ "$1" = "--convert-file=BAS" ]; then' + LineEnding +
    '  cat ' + ShellQuote(basFixture) + ' > "$4" || exit 1' + LineEnding +
    'else' + LineEnding +
    '  echo "unsupported mode" >&2' + LineEnding +
    '  exit 2' + LineEnding +
    'fi' + LineEnding +
    'echo ''{}'' > "${4%/*}/metadata.json"' + LineEnding +
    'exit 0' + LineEnding;
  WriteTextFile(scriptPath, script);
  MakeExecutable(scriptPath);
end;

procedure CreateFailDTcli(const scriptPath, logPath: string);
var
  script: string;
begin
  script := '#!/bin/sh' + LineEnding +
    'printf ''%s\n'' "$@" >> ' + ShellQuote(logPath) + LineEnding +
    'echo "Invalid data in WAV" >&2' + LineEnding +
    'exit 1' + LineEnding;
  WriteTextFile(scriptPath, script);
  MakeExecutable(scriptPath);
end;

{ TTestCPUdis }

procedure TTestCPUdis.WriteFileBytes(const fileName: string; const bytes: TBytes);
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

procedure TTestCPUdis.TestParseAddressValue;
var
  v: word;
begin
  AssertTrue('plain hex', ParseAddressValue('0100', v));
  AssertEquals('plain hex value', $0100, v);
  AssertTrue('dollar hex', ParseAddressValue('$03F7', v));
  AssertEquals('dollar value', $03F7, v);
  AssertTrue('0x hex', ParseAddressValue('0x1234', v));
  AssertEquals('0x value', $1234, v);
  AssertTrue('lowercase hex', ParseAddressValue('ffff', v));
  AssertEquals('lowercase value', $FFFF, v);
  AssertTrue('underscore stripped', ParseAddressValue('03_F7', v));
  AssertEquals('underscore value', $03F7, v);
  AssertFalse('empty', ParseAddressValue('', v));
  AssertFalse('too large', ParseAddressValue('10000', v));
  AssertFalse('invalid digits', ParseAddressValue('XYZ', v));
  AssertFalse('half bad', ParseAddressValue('12G4', v));
end;

procedure TTestCPUdis.TestCommandLineErrors;
var
  binPath, outText, errText: string;
  rc: integer;
begin
  binPath := UniqueTempPath('cmd') + '.bin';
  WriteFileBytes(binPath, BytesOf([$3E, $41, $76]));
  try
    rc := RunCPUdisCLI([], outText, errText);
    AssertTrue('no args rc', rc <> 0);
    AssertEquals('no args stdout', '', outText);
    AssertTrue('no args stderr', Pos('missing input file', errText) > 0);

    rc := RunCPUdisCLI([binPath], outText, errText);
    AssertTrue('missing cpu rc', rc <> 0);
    AssertTrue('missing cpu stderr', Pos('-c', errText) > 0);

    rc := RunCPUdisCLI(['-c', 'nosuchcpu', binPath], outText, errText);
    AssertTrue('unknown cpu rc', rc <> 0);
    AssertTrue('unknown cpu stderr', Pos('nosuchcpu', errText) > 0);

    rc := RunCPUdisCLI(['--bad', binPath], outText, errText);
    AssertTrue('unknown option rc', rc <> 0);
    AssertTrue('unknown option stderr', Pos('unknown option', errText) > 0);

    rc := RunCPUdisCLI(['-c', '8080', '-a', 'XYZ', binPath], outText, errText);
    AssertTrue('invalid addr rc', rc <> 0);
    AssertTrue('invalid addr stderr', Pos('invalid address', errText) > 0);

    rc := RunCPUdisCLI(['-c'], outText, errText);
    AssertTrue('missing option value rc', rc <> 0);
    AssertTrue('missing option value stderr', Pos('requires a value', errText) > 0);

    rc := RunCPUdisCLI(['-c', '8080', binPath, binPath], outText, errText);
    AssertTrue('too many inputs rc', rc <> 0);
    AssertTrue('too many inputs stderr', Pos('too many input files', errText) > 0);

    rc := RunCPUdisCLI(['-c', '8080', binPath + '.missing'], outText, errText);
    AssertTrue('missing file rc', rc <> 0);
    AssertTrue('missing file stderr', Pos('cannot read input file', errText) > 0);
  finally
    DeleteFile(binPath);
  end;
end;

procedure TTestCPUdis.TestCLIOutputRouting;
var
  binPath, outPath, outText, errText, fileText, dirPath: string;
  rc: integer;
begin
  binPath := UniqueTempPath('route') + '.bin';
  outPath := UniqueTempPath('route') + '.txt';
  dirPath := UniqueTempPath('routedir');
  WriteFileBytes(binPath, BytesOf([$3E, $41, $76]));
  CreateDir(dirPath);
  DeleteFile(outPath);
  try
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', binPath], outText, errText);
    AssertEquals('stdout rc', 0, rc);
    AssertEquals('stdout stderr empty', '', errText);
    AssertTrue('stdout main label', Pos('Main:' + LineEnding, outText) > 0);
    AssertTrue('stdout target directive', Pos('.target "8080"' + LineEnding + '.format "bin"' + LineEnding + '.org $0100', outText) = 1);
    AssertTrue('stdout listing', Pos('; 0100: 3E 41', outText) > 0);
    AssertTrue('stdout instruction', Pos(#9 + 'MVI' + #9 + 'A, $41' + #9 + '; 0100: 3E 41', outText) > 0);

    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '-o', outPath, binPath], outText, errText);
    AssertEquals('file rc', 0, rc);
    AssertEquals('file stdout empty', '', outText);
    AssertTrue('file created', FileExists(outPath));
    fileText := ReadAllText(outPath);
    AssertTrue('file listing', Pos('; 0100: 3E 41', fileText) > 0);
    AssertTrue('file instruction', Pos(#9 + 'MVI' + #9 + 'A, $41' + #9 + '; 0100: 3E 41', fileText) > 0);

    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '-o', dirPath, binPath], outText, errText);
    AssertTrue('unwritable output rc', rc <> 0);
    AssertEquals('unwritable output stdout', '', outText);
    AssertTrue('unwritable output stderr', Pos('cannot write output file', errText) > 0);
  finally
    DeleteFile(outPath);
    DeleteFile(binPath);
    RemoveDir(dirPath);
  end;
end;

procedure TTestCPUdis.TestInputLoaders;
var
  base, binPath, sbinPath, comPath, prgPath, outText, errText: string;
  rc: integer;
begin
  base := UniqueTempPath('load');
  binPath := base + '.bin';
  sbinPath := base + '.sbin';
  comPath := base + '.com';
  prgPath := base + '.prg';
  WriteFileBytes(binPath, BytesOf([$3E, $41, $76]));
  WriteFileBytes(sbinPath, BytesOf([$00, $04, $3E, $41, $76]));
  WriteFileBytes(comPath, BytesOf([$3E, $41, $76]));
  WriteFileBytes(prgPath, BytesOf([$EC, $03, $3E, $41, $76]));
  try
    rc := RunCPUdisCLI(['-c', '8080', binPath], outText, errText);
    AssertTrue('bin no -a rc', rc <> 0);
    AssertTrue('bin no -a stderr', Pos('-a', errText) > 0);

    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', binPath], outText, errText);
    AssertEquals('bin rc', 0, rc);
    AssertTrue('bin listed', Pos('0100:', outText) > 0);

    rc := RunCPUdisCLI(['-c', '8080', sbinPath], outText, errText);
    AssertEquals('sbin rc', 0, rc);
    AssertTrue('sbin start', Pos('0400:', outText) > 0);
    AssertTrue('sbin end', Pos('0402:', outText) > 0);

    rc := RunCPUdisCLI(['-c', '8080', comPath], outText, errText);
    AssertEquals('com rc', 0, rc);
    AssertTrue('com start', Pos('0100:', outText) > 0);
    AssertTrue('com end', Pos('0102:', outText) > 0);

    rc := RunCPUdisCLI(['-c', '8080', prgPath], outText, errText);
    AssertEquals('prg rc', 0, rc);
    AssertTrue('prg header start', Pos('03EC:', outText) > 0);
    AssertTrue('prg payload', Pos(#9 + 'MVI' + #9 + 'A, $41' + #9 + '; 03EC: 3E 41', outText) > 0);

    rc := RunCPUdisCLI(['-c', '8080', '-a', '0200', prgPath], outText, errText);
    AssertEquals('prg override rc', 0, rc);
    AssertTrue('prg override start', Pos('0200:', outText) > 0);
    AssertEquals('prg override old start absent', 0, Pos('03EC:', outText));

    rc := RunCPUdisCLI(['-c', '8080', FindRepoFile('examples/DAI/prog/helloworld.prg')], outText, errText);
    AssertEquals('example prg rc', 0, rc);
    AssertTrue('example prg start', Pos('03EC:', outText) > 0);
  finally
    DeleteFile(binPath);
    DeleteFile(sbinPath);
    DeleteFile(comPath);
    DeleteFile(prgPath);
  end;
end;

procedure TTestCPUdis.TestInvalidRangesAndExtensions;
var
  binPath, txtPath, outText, errText: string;
  rc: integer;
begin
  binPath := UniqueTempPath('range') + '.bin';
  txtPath := UniqueTempPath('range') + '.txt';
  WriteFileBytes(binPath, BytesOf([$3E, $41, $76]));
  WriteFileBytes(txtPath, BytesOf([$3E, $41, $76]));
  try
    rc := RunCPUdisCLI(['-c', '8080', txtPath], outText, errText);
    AssertTrue('unsupported ext rc', rc <> 0);
    AssertTrue('unsupported ext stderr', Pos('unsupported input format', errText) > 0);

    rc := RunCPUdisCLI(['-c', '8080', '-a', '0200', '-e', '0100', binPath], outText, errText);
    AssertTrue('invalid range rc', rc <> 0);
    AssertTrue('invalid range stderr', Pos('before start', errText) > 0);
  finally
    DeleteFile(binPath);
    DeleteFile(txtPath);
  end;
end;

procedure TTestCPUdis.TestDAIBinaryDirect;
var
  daiPath: string;
  image: TCPUdisImage;
  data: TBytes;
begin
  daiPath := UniqueTempPath('daibin') + '.dai';
  data := BuildDAIBinary('testbin', $0400, BytesOf([$3E, $41, $76]));
  WriteFileBytes(daiPath, data);
  image := TCPUdisImage.Create;
  try
    LoadImageFile(daiPath, False, 0, image);
    AssertTrue('dai kind binary', image.DAIKind = dkBinary);
    AssertEquals('dai name', 'testbin', image.DAIName);
    AssertTrue('has default start', image.HasDefaultStart);
    AssertEquals('dai start', $0400, image.DefaultStart);
    AssertEquals('dai end', $0402, image.DefaultEnd);
    AssertTrue('byte loaded', image.IsLoaded($0400));
    AssertEquals('byte value', $3E, image.ReadMem($0400));
    AssertFalse('byte after end not loaded', image.IsLoaded($0403));
  finally
    image.Free;
    DeleteFile(daiPath);
  end;
end;

procedure TTestCPUdis.TestDAIBinaryCLIAndOverrides;
var
  daiPath, outText, errText: string;
  rc: integer;
begin
  daiPath := UniqueTempPath('daibincli') + '.dai';
  WriteFileBytes(daiPath, BuildDAIBinary('testbin', $0400, BytesOf([$3E, $41, $76])));
  try
    rc := RunCPUdisCLI(['-c', '8080', daiPath], outText, errText);
    AssertEquals('dai bin rc', 0, rc);
    AssertTrue('dai bin main label', Pos('Main:' + LineEnding, outText) > 0);
    AssertTrue('dai bin start', Pos('; 0400: 3E 41', outText) > 0);
    AssertTrue('dai bin mid', Pos('; 0402: 76', outText) > 0);
    AssertTrue('dai bin instr', Pos(#9 + 'MVI' + #9 + 'A, $41' + #9 + '; 0400: 3E 41', outText) > 0);
    AssertEquals('dai bin no past end', 0, Pos('0403:', outText));

    rc := RunCPUdisCLI(['-c', '8080', '-a', '0500', daiPath], outText, errText);
    AssertEquals('dai -a rc', 0, rc);
    AssertTrue('dai -a start', Pos('; 0500: 3E 41', outText) > 0);
    AssertEquals('dai -a old start absent', 0, Pos('0400:', outText));

    rc := RunCPUdisCLI(['-c', '8080', '-e', '0400', daiPath], outText, errText);
    AssertEquals('dai -e rc', 0, rc);
    AssertTrue('dai -e start', Pos('; 0400: 3E 41', outText) > 0);
    AssertEquals('dai -e next absent', 0, Pos('0402:', outText));
  finally
    DeleteFile(daiPath);
  end;
end;

procedure TTestCPUdis.TestDAIBinaryErrors;
var
  daiPath, outText, errText: string;
  data: TBytes;
  rc: integer;
begin
  daiPath := UniqueTempPath('daierr') + '.dai';
  try
    // Truncated file.
    WriteFileBytes(daiPath, BytesOf([$31, $00, $04]));
    rc := RunCPUdisCLI(['-c', '8080', daiPath], outText, errText);
    AssertTrue('truncated rc', rc <> 0);
    AssertTrue('truncated stderr', Pos('truncated', errText) > 0);

    // Corrupt content checksum.
    data := BuildDAIBinary('bad', $0400, BytesOf([$3E, $41, $76]));
    data[High(data)] := data[High(data)] xor $01;
    WriteFileBytes(daiPath, data);
    rc := RunCPUdisCLI(['-c', '8080', daiPath], outText, errText);
    AssertTrue('bad checksum rc', rc <> 0);
    AssertTrue('bad checksum stderr', Pos('checksum', errText) > 0);

    // Unsupported array type.
    WriteFileBytes(daiPath, BytesOf([DAI_TYPE_ARRAY]));
    rc := RunCPUdisCLI(['-c', '8080', daiPath], outText, errText);
    AssertTrue('array type rc', rc <> 0);
    AssertTrue('array type stderr', Pos('unsupported DAI file type', errText) > 0);
  finally
    DeleteFile(daiPath);
  end;
end;

procedure TTestCPUdis.TestCPUNameAliases;
var
  m: TCPUdisModel;
begin
  AssertTrue('8080', TryParseCPUName('8080', m));
  AssertTrue('8080 model', m = cm8080);
  AssertTrue('intel8080', TryParseCPUName(' intel8080 ', m));
  AssertTrue('intel8080 model', m = cm8080);
  AssertTrue('8085', TryParseCPUName('8085', m));
  AssertTrue('8085 model', m = cm8085);
  AssertTrue('t8085', TryParseCPUName('T8085', m));
  AssertTrue('t8085 model', m = cm8085);
  AssertTrue('8080u', TryParseCPUName('8080U', m));
  AssertTrue('8080u model', m = cm8080U);
  AssertTrue('8085u', TryParseCPUName('8085undocumented', m));
  AssertTrue('8085u model', m = cm8085U);
  AssertTrue('6502', TryParseCPUName('mos6502', m));
  AssertTrue('6502 model', m = cm6502);
  AssertTrue('6502u', TryParseCPUName('u6502', m));
  AssertTrue('6502u model', m = cm6502U);
  AssertTrue('r65c02', TryParseCPUName('65c02r', m));
  AssertTrue('r65c02 model', m = cm65C02R);
  AssertTrue('w65c02', TryParseCPUName('W65C02', m));
  AssertTrue('w65c02 model', m = cm65C02);
  AssertFalse('unknown cpu', TryParseCPUName('z80', m));
end;

procedure TTestCPUdis.TestEngineListingFormatAndCPU;
var
  binPath, outText, errText, line0, line1: string;
  lines: TStringList;
  rc: integer;
begin
  binPath := UniqueTempPath('engine') + '.bin';
  WriteFileBytes(binPath, BytesOf([$3E, $41, $76]));
  try
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', binPath], outText, errText);
    AssertEquals('8080 rc', 0, rc);
    AssertEquals('8080 stderr', '', errText);
    lines := TStringList.Create;
    try
      lines.Text := outText;
      AssertEquals('line count', 7, lines.Count);
      line0 := #9 + 'MVI' + #9 + 'A, $41' + #9 + '; 0100: 3E 41';
      line1 := #9 + 'HLT' + #9 + #9 + '; 0102: 76';
      AssertEquals('target directive', '.target "8080"', lines[0]);
      AssertEquals('format directive', '.format "bin"', lines[1]);
      AssertEquals('org directive', '.org $0100', lines[2]);
      AssertEquals('directive separator', '', lines[3]);
      AssertEquals('main label', 'Main:', lines[4]);
      AssertEquals('listing line 0', line0, lines[5]);
      AssertEquals('listing line 1', line1, lines[6]);
    finally
      lines.Free;
    end;

    rc := RunCPUdisCLI(['-c', '6502', '-a', '0100', binPath], outText, errText);
    AssertEquals('6502 rc', 0, rc);
    AssertTrue('6502 decoded', Pos(#9 + 'ROL' + #9, outText) > 0);
    AssertEquals('6502 no 8080 mnemonic', 0, Pos('MVI', outText));

    WriteFileBytes(binPath, BytesOf([$BD, $34, $12]));
    rc := RunCPUdisCLI(['-c', '6502', '-a', '0100', binPath], outText, errText);
    AssertEquals('6502 operand comma rc', 0, rc);
    AssertTrue('6502 operand comma spacing',
      Pos(#9 + 'LDA' + #9 + 'D1234, X' + #9 + '; 0100: BD 34 12', outText) > 0);
    AssertTrue('6502 external data equ', Pos('D1234 .equ $1234', outText) > 0);
  finally
    DeleteFile(binPath);
  end;
end;

procedure TTestCPUdis.TestEndAddressAndUnloadedBytes;
var
  binPath, outText, errText: string;
  image: TCPUdisImage;
  cpu: TCPU_ClassA;
  lines: TStringList;
  rc: integer;
begin
  binPath := UniqueTempPath('endaddr') + '.bin';
  WriteFileBytes(binPath, BytesOf([$3E, $41, $3E, $42, $76]));
  try
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '-e', '0102', binPath], outText, errText);
    AssertEquals('end range rc', 0, rc);
    AssertTrue('end range 0100', Pos('0100:', outText) > 0);
    AssertTrue('end range 0102', Pos('0102:', outText) > 0);
    AssertEquals('end range stops', 0, Pos('0104:', outText));

    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '-e', '0101', binPath], outText, errText);
    AssertEquals('end mid rc', 0, rc);
    AssertTrue('end mid 0100', Pos('0100:', outText) > 0);
    AssertEquals('end mid stops', 0, Pos('0102:', outText));
  finally
    DeleteFile(binPath);
  end;

  image := TCPUdisImage.Create;
  cpu := CreateCPU(cm8080);
  lines := TStringList.Create;
  try
    AttachImage(cpu, image);
    image.LoadBuffer($0100, BytesOf([$3E, $41, $76]));
    image.SetDefaultRange($0100, $0102);
    DisassembleRange(image, cpu, $0100, $0200, lines);
    AssertEquals('unloaded boundary stops', 7, lines.Count);
    AssertEquals('unloaded boundary main label', 'Main:', lines[4]);
    AssertEquals('unloaded boundary first line', #9 + 'MVI' + #9 + 'A, $41' + #9 + '; 0100: 3E 41', lines[5]);

    image.Clear;
    image.LoadBuffer($0100, BytesOf([$3E]));
    image.SetDefaultRange($0100, $0100);
    lines.Clear;
    DisassembleRange(image, cpu, $0100, $0100, lines);
    AssertEquals('partial instruction skipped', 0, lines.Count);
  finally
    lines.Free;
    cpu.Free;
    image.Free;
  end;
end;

procedure TTestCPUdis.TestExtractCallmTargets;
const
  SRC = ';tapename="x"' + LineEnding +
    '10 PRINT "CALLM #111"' + LineEnding +
    '1 CALLM #3F7' + LineEnding +
    '2 callm 0256' + LineEnding +
    '3 CALLM #3F7' + LineEnding +
    '4 REM CALLM #444' + LineEnding +
    '5 CALLM 1234: PRINT' + LineEnding +
    '6 CALLM #3F7+1' + LineEnding +
    '7 CALLM foo' + LineEnding +
    '8 CALLM $ABCD' + LineEnding +
    '; 9 CALLM #555' + LineEnding;
var
  targets: TCPUdisAddressArray;
begin
  targets := ExtractCallmTargets(SRC);
  AssertEquals('target count', 4, Length(targets));
  AssertEquals('target 0', $03F7, targets[0]);
  AssertEquals('target 1', 256, targets[1]);
  AssertEquals('target 2', 1234, targets[2]);
  AssertEquals('target 3', $ABCD, targets[3]);
  AssertEquals('empty source', 0, Length(ExtractCallmTargets('10 PRINT "HI"')));
end;

procedure TTestCPUdis.TestDTcliFakeConversionsAndCleanup;
var
  root, scriptPath, failScript, logPath, binFixture, basFixture, wavPath: string;
  daiPath, basText, errMsg, tempDir, metadataPath, logText: string;
  dtcli: TCPUdisDTcli;
  ok: boolean;
begin
  {$IFNDEF UNIX}
  Exit;
  {$ENDIF}
  root := UniqueTempPath('dtfakeroot');
  CreateDir(root);
  scriptPath := IncludeTrailingPathDelimiter(root) + 'fake_dtcli.sh';
  failScript := IncludeTrailingPathDelimiter(root) + 'fail_dtcli.sh';
  logPath := IncludeTrailingPathDelimiter(root) + 'args.log';
  binFixture := IncludeTrailingPathDelimiter(root) + 'fixture.dai';
  basFixture := IncludeTrailingPathDelimiter(root) + 'fixture.bas';
  wavPath := IncludeTrailingPathDelimiter(root) + 'input.wav';
  DeleteFile(logPath);
  WriteFileBytes(binFixture, BuildDAIBinary('fixture', $0400, BytesOf([$3E, $41, $76])));
  WriteTextFile(basFixture, '10 PRINT "HI"' + LineEnding);
  WriteFileBytes(wavPath, BytesOf([1, 2, 3, 4]));
  CreateFakeDTcli(scriptPath, logPath, binFixture, basFixture);
  CreateFailDTcli(failScript, logPath);
  try
    dtcli := TCPUdisDTcli.Create(scriptPath);
    tempDir := dtcli.TempDir;
    metadataPath := IncludeTrailingPathDelimiter(tempDir) + 'metadata.json';
    try
      AssertTrue('fake executable found', FileExists(dtcli.Executable));
      AssertTrue('temp dir created', DirectoryExists(tempDir));

      ok := dtcli.ConvertWAVToDAI(wavPath, daiPath, errMsg);
      AssertTrue('wav convert ok', ok);
      AssertEquals('wav convert err', '', errMsg);
      AssertTrue('converted dai exists', FileExists(daiPath));
      AssertTrue('metadata sidecar created', FileExists(metadataPath));

      ok := dtcli.DecodeBAS(daiPath, basText, errMsg);
      AssertTrue('bas decode ok', ok);
      AssertEquals('bas decode err', '', errMsg);
      AssertEquals('bas content', '10 PRINT "HI"' + LineEnding, basText);

      logText := ReadAllText(logPath);
      AssertTrue('bin mode logged', Pos('--convert-file=BIN', logText) > 0);
      AssertTrue('wav input logged', Pos(ExpandFileName(wavPath), logText) > 0);
      AssertTrue('bas mode logged', Pos('--convert-file=BAS', logText) > 0);
    finally
      FreeAndNil(dtcli);
    end;
    AssertFalse('temp dir removed', DirectoryExists(tempDir));
    AssertFalse('metadata removed', FileExists(metadataPath));

    dtcli := TCPUdisDTcli.Create(failScript);
    tempDir := dtcli.TempDir;
    try
      ok := dtcli.ConvertWAVToDAI(wavPath, daiPath, errMsg);
      AssertFalse('failure convert false', ok);
      AssertTrue('failure diagnostic', Pos('Invalid data in WAV', errMsg) > 0);
    finally
      FreeAndNil(dtcli);
    end;
    AssertFalse('failure temp dir removed', DirectoryExists(tempDir));
  finally
    DeleteDirTree(root);
  end;
end;

procedure TTestCPUdis.TestCLIDTcliMissingAndFailure;
var
  root, wavPath, scriptPath, logPath, outText, errText: string;
  rc: integer;
begin
  {$IFNDEF UNIX}
  Exit;
  {$ENDIF}
  root := UniqueTempPath('dtclimiss');
  CreateDir(root);
  wavPath := IncludeTrailingPathDelimiter(root) + 'input.wav';
  scriptPath := IncludeTrailingPathDelimiter(root) + 'fail_dtcli.sh';
  logPath := IncludeTrailingPathDelimiter(root) + 'args.log';
  WriteFileBytes(wavPath, BytesOf([1, 2, 3, 4]));
  CreateFailDTcli(scriptPath, logPath);
  try
    rc := RunCPUdisCLI(['-c', '8080', wavPath], outText, errText,
      IncludeTrailingPathDelimiter(root) + 'missing_dtcli');
    AssertTrue('missing dtcli rc', rc <> 0);
    AssertEquals('missing dtcli stdout', '', outText);
    AssertTrue('missing dtcli stderr', Pos('DTcli', errText) > 0);

    rc := RunCPUdisCLI(['-c', '8080', wavPath], outText, errText, scriptPath);
    AssertTrue('failed conversion rc', rc <> 0);
    AssertEquals('failed conversion stdout', '', outText);
    AssertTrue('failed conversion stderr', Pos('conversion failed', errText) > 0);
    AssertTrue('failed conversion detail', Pos('Invalid data in WAV', errText) > 0);
  finally
    DeleteDirTree(root);
  end;
end;

procedure TTestCPUdis.TestCLISyntheticBasicModes;
var
  root, daiPath, basFile, binFile, logPath, scriptPath, outText, errText: string;
  programBytes: TBytes;
  rc: integer;
begin
  {$IFNDEF UNIX}
  Exit;
  {$ENDIF}
  root := UniqueTempPath('basicroot');
  CreateDir(root);
  daiPath := IncludeTrailingPathDelimiter(root) + 'synthetic.dai';
  basFile := IncludeTrailingPathDelimiter(root) + 'source.bas';
  binFile := IncludeTrailingPathDelimiter(root) + 'fixture.dai';
  logPath := IncludeTrailingPathDelimiter(root) + 'args.log';
  scriptPath := IncludeTrailingPathDelimiter(root) + 'fake_dtcli.sh';

  // Program block at $03EC..$03FB; CALLM target $03F7 has five code bytes.
  SetLength(programBytes, 16);
  FillChar(programBytes[0], 16, 0);
  programBytes[11] := $3E;
  programBytes[12] := $41;
  programBytes[13] := $3E;
  programBytes[14] := $42;
  programBytes[15] := $76;
  WriteFileBytes(daiPath, BuildDAIBasic('synthetic', programBytes));
  WriteFileBytes(binFile, BytesOf([$3E, $41, $76]));
  WriteTextFile(basFile, '10 PRINT "HI"' + LineEnding);
  CreateFakeDTcli(scriptPath, logPath, binFile, basFile);
  try
    // Hybrid with -e limiting the machine-code disassembly.
    WriteTextFile(basFile, '1 CALLM #03F7' + LineEnding);
    rc := RunCPUdisCLI(['-c', '8080', '-e', '03F9', daiPath], outText, errText, scriptPath);
    AssertEquals('hybrid -e rc', 0, rc);
    AssertEquals('hybrid -e stderr', '', errText);
    AssertTrue('hybrid bas line', Pos('CALLM #03F7', outText) > 0);
    AssertTrue('hybrid separator', Pos('; Disassembly', outText) > 0);
    AssertTrue('hybrid target line', Pos('03F7:', outText) > 0);
    AssertTrue('hybrid main label', Pos('; Disassembly' + LineEnding + '.target "8080"' + LineEnding + '.format "bin"' + LineEnding + '.org $03F7' + LineEnding + LineEnding + 'Main:' + LineEnding, outText) > 0);
    AssertTrue('hybrid first instruction',
      Pos(#9 + 'MVI' + #9 + 'A, $41' + #9 + '; 03F7: 3E 41', outText) > 0);
    AssertTrue('hybrid -e last line', Pos('03F9:', outText) > 0);
    AssertEquals('hybrid -e stops', 0, Pos('03FB:', outText));
    AssertTrue('hybrid bas before disasm',
      Pos('CALLM #03F7', outText) < Pos('; Disassembly', outText));

    // Hybrid default end reaches the program block end.
    rc := RunCPUdisCLI(['-c', '8080', daiPath], outText, errText, scriptPath);
    AssertEquals('hybrid default rc', 0, rc);
    AssertTrue('hybrid default hlt', Pos('03FB:', outText) > 0);
    AssertTrue('hybrid default hlt text', Pos(#9 + 'HLT' + #9 + #9 + '; 03FB: 76', outText) > 0);

    // Pure BASIC output contains only decoded source lines.
    WriteTextFile(basFile, '10 PRINT "HI"' + LineEnding);
    rc := RunCPUdisCLI(['-c', '8080', daiPath], outText, errText, scriptPath);
    AssertEquals('pure basic rc', 0, rc);
    AssertEquals('pure basic stderr', '', errText);
    AssertTrue('pure basic source', Pos('10 PRINT "HI"', outText) > 0);
    AssertEquals('pure basic no separator', 0, Pos('; Disassembly', outText));
    AssertEquals('pure basic no address line', 0, Pos('03EC:', outText));

    // CALLM target outside the loaded BASIC program image is reported and skipped.
    WriteTextFile(basFile, '1 CALLM #0000' + LineEnding);
    rc := RunCPUdisCLI(['-c', '8080', daiPath], outText, errText, scriptPath);
    AssertEquals('out of range rc', 0, rc);
    AssertTrue('out of range diagnostic', Pos('out of range', errText) > 0);
    AssertTrue('out of range source kept', Pos('CALLM #0000', outText) > 0);
    AssertEquals('out of range no disasm', 0, Pos('03EC:', outText));
    AssertEquals('out of range no separator', 0, Pos('; Disassembly', outText));
  finally
    DeleteDirTree(root);
  end;
end;

procedure TTestCPUdis.TestCLIHelloworldDAIAndWAV;
var
  daiPath, wavPath, outText, errText, daiDefault, outWav, errWav: string;
  rc: integer;
begin
  if FindDTcliPath('') = '' then begin
    Exit;
  end;
  daiPath := FindRepoFile('examples/DAI/prog/helloworld.dai');
  wavPath := FindRepoFile('examples/DAI/prog/helloworld.wav');
  if not FileExists(daiPath) or not FileExists(wavPath) then begin
    Exit;
  end;

  rc := RunCPUdisCLI(['-c', '8080', daiPath], outText, errText);
  AssertEquals('helloworld dai rc', 0, rc);
  AssertEquals('helloworld dai stderr', '', errText);
  AssertTrue('helloworld CALLM line', Pos('CALLM #3F7', outText) > 0);
  AssertTrue('helloworld disasm separator', Pos('; Disassembly', outText) > 0);
  AssertTrue('helloworld disasm target', Pos('03F7:', outText) > 0);
  AssertTrue('helloworld main label',
    Pos('Main:' + LineEnding + #9 + 'PUSH' + #9 + 'PSW' + #9 + '; 03F7: F5', outText) > 0);
  AssertTrue('helloworld directives',
    Pos('; Disassembly' + LineEnding + '.target "8080"' + LineEnding + '.format "bin"' + LineEnding + '.org $03F7' + LineEnding, outText) > 0);
  AssertTrue('helloworld order',
    Pos('CALLM #3F7', outText) < Pos('; Disassembly', outText));
  AssertTrue('helloworld order 2',
    Pos('; Disassembly', outText) < Pos('03F7:', outText));
  daiDefault := outText;

  AssertTrue('helloworld post-ret data pad',
    Pos(#9 + '.ds' + #9 + '7, $00' + #9 + '; 0412: 00 00 00 00 00 00 00', outText) > 0);
  AssertEquals('helloworld no segment-start label at 0412', 0, Pos('L0412:', outText));

  rc := RunCPUdisCLI(['-c', '8080', '--spec', 'DAI', daiPath], outText, errText);
  AssertEquals('helloworld spec rc', 0, rc);
  AssertEquals('helloworld spec stderr', '', errText);
  AssertTrue('helloworld spec DAI_Exit', Pos(#9 + 'DAI_Exit($0000)' + #9 + '; 040E: 21 00 00 C9', outText) > 0);
  AssertTrue('helloworld spec post-ret padding',
    Pos(#9 + '.ds' + #9 + '7, $00' + #9 + '; 0412: 00 00 00 00 00 00 00', outText) > 0);
  AssertEquals('helloworld spec no L0412', 0, Pos('L0412:', outText));
  AssertTrue('helloworld spec Text_MSG',
    Pos('L0419' + #9 + 'Text_MSG("Hello world!")' + #9 + '; 0419: 0D 48 65 6C 6C 6F 20 77 6F 72 6C 64 21 0D', outText) > 0);
  AssertTrue('helloworld spec string block directly after ds',
    Pos(#9 + '.ds' + #9 + '7, $00' + #9 + '; 0412: 00 00 00 00 00 00 00' + LineEnding +
        'L0419' + #9 + 'Text_MSG("Hello world!")', outText) > 0);

  rc := RunCPUdisCLI(['-c', '8080', '-e', '03F8', daiPath], outText, errText);
  AssertEquals('helloworld -e rc', 0, rc);
  AssertTrue('helloworld -e includes 03F8', Pos('; 03F8: C5', outText) > 0);
  AssertEquals('helloworld -e stops 03F9', 0, Pos('03F9:', outText));

  rc := RunCPUdisCLI(['-c', '8080', '--entry', '03FB', daiPath], outText, errText);
  AssertEquals('helloworld entry rc', 0, rc);
  AssertEquals('helloworld entry stderr', '', errText);
  AssertTrue('helloworld entry root label', Pos('L03FB:' + LineEnding, outText) > 0);
  AssertTrue('helloworld entry root instruction', Pos('; 03FB: 3E FF', outText) > 0);

  rc := RunCPUdisCLI(['-c', '8080', wavPath], outWav, errWav);
  AssertEquals('helloworld wav rc', 0, rc);
  AssertEquals('helloworld wav stderr', '', errWav);
  AssertEquals('wav matches dai', daiDefault, outWav);
end;

procedure TTestCPUdis.TestHelpOutput;
var
  outText, errText: string;
  rc: integer;
begin
  rc := RunCPUdisCLI(['-h'], outText, errText);
  AssertEquals('short help rc', 0, rc);
  AssertEquals('short help stderr', '', errText);
  AssertTrue('short help usage', Pos('Usage:', outText) > 0);
  AssertTrue('short help -c', Pos('-c', outText) > 0);
  AssertTrue('short help --spec', Pos('--spec', outText) > 0);
  AssertTrue('short help --entry', Pos('--entry', outText) > 0);
  AssertTrue('short help -h', Pos('-h', outText) > 0);
  AssertTrue('short help formats', Pos('.dai', outText) > 0);
  AssertTrue('short help wav', Pos('.wav', outText) > 0);

  rc := RunCPUdisCLI(['--help'], outText, errText);
  AssertEquals('long help rc', 0, rc);
  AssertEquals('long help stderr', '', errText);
  AssertTrue('long help usage', Pos('Usage:', outText) > 0);

  rc := RunCPUdisCLI(['--help', '--spec', 'DAI'], outText, errText);
  AssertEquals('help with spec rc', 0, rc);
  AssertEquals('help with spec stderr', '', errText);
  AssertTrue('help with spec usage', Pos('Usage:', outText) > 0);
end;

procedure TTestCPUdis.TestSpecResolutionAndErrors;
var
  root, specDir, emptyDir, binPath, oldDir, outText, errText: string;
  rc: integer;
begin
  root := UniqueTempPath('specrez');
  specDir := IncludeTrailingPathDelimiter(root) + 'spec' + PathDelim + 'CUSTOM';
  emptyDir := IncludeTrailingPathDelimiter(root) + 'empty';
  binPath := IncludeTrailingPathDelimiter(root) + 'prog.bin';
  ForceDirectories(specDir);
  ForceDirectories(emptyDir);
  WriteTextFile(IncludeTrailingPathDelimiter(specDir) + 'SymbolTable',
    '; test symbols' + LineEnding + LineEnding + 'ONLY = $1234' + LineEnding);
  WriteFileBytes(binPath, BytesOf([$CD, $34, $12, $76]));
  oldDir := GetCurrentDir;
  try
    SetCurrentDir(root);
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--spec', 'CUSTOM', binPath], outText, errText);
    AssertEquals('spec name rc', 0, rc);
    AssertEquals('spec name stderr', '', errText);
    AssertTrue('spec name loaded', Pos(#9 + 'CALL' + #9 + 'ONLY' + #9 + '; 0100: CD 34 12', outText) > 0);

    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--spec', specDir, binPath], outText, errText);
    AssertEquals('spec path rc', 0, rc);
    AssertTrue('spec path loaded', Pos(#9 + 'CALL' + #9 + 'ONLY' + #9 + '; 0100: CD 34 12', outText) > 0);

    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--spec', 'DOES_NOT_EXIST', binPath], outText, errText);
    AssertTrue('unknown spec rc', rc <> 0);
    AssertEquals('unknown spec stdout', '', outText);
    AssertTrue('unknown spec diagnostic', Pos('DOES_NOT_EXIST', errText) > 0);

    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--spec', emptyDir, binPath], outText, errText);
    AssertTrue('empty spec rc', rc <> 0);
    AssertEquals('empty spec stdout', '', outText);
    AssertTrue('empty spec diagnostic', Pos('neither SymbolTable nor Macros', errText) > 0);

    rc := RunCPUdisCLI(['-c', '8080', '--spec'], outText, errText);
    AssertTrue('missing spec value rc', rc <> 0);
    AssertTrue('missing spec value stderr', Pos('requires a value', errText) > 0);
  finally
    SetCurrentDir(oldDir);
    DeleteDirTree(root);
  end;
end;

procedure TTestCPUdis.TestSpecSymbolSubstitution;
var
  root, specDir, binPath, outText, errText: string;
  rc: integer;
begin
  root := UniqueTempPath('specsym');
  specDir := IncludeTrailingPathDelimiter(root) + 'rules';
  binPath := IncludeTrailingPathDelimiter(root) + 'prog.bin';
  ForceDirectories(specDir);
  WriteTextFile(IncludeTrailingPathDelimiter(specDir) + 'SymbolTable',
    '; Segment: test' + LineEnding +
    LineEnding +
    'FILLMEM  = $ED54' + LineEnding +
    'FILLMEM2 = $ED54' + LineEnding +
    'LOW      = $0041' + LineEnding +
    'DEC      = 4660' + LineEnding);
  WriteFileBytes(binPath, BytesOf([$CD, $54, $ED, $3E, $41, $21, $34, $12, $76]));
  try
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--spec', specDir, binPath], outText, errText);
    AssertEquals('symbol rc', 0, rc);
    AssertEquals('symbol stderr', '', errText);
    AssertTrue('symbol main label', Pos('Main:' + LineEnding + #9 + 'CALL', outText) > 0);
    AssertTrue('symbol equ emitted', Pos('FILLMEM .equ $ED54' + LineEnding, outText) > 0);
    AssertTrue('call symbol', Pos(#9 + 'CALL' + #9 + 'FILLMEM' + #9 + '; 0100: CD 54 ED', outText) > 0);
    AssertEquals('duplicate ignored', 0, Pos('FILLMEM2', outText));
    AssertTrue('call bytes preserved', Pos('; 0100: CD 54 ED', outText) > 0);
    AssertTrue('immediate untouched', Pos(#9 + 'MVI' + #9 + 'A, $41' + #9 + '; 0103: 3E 41', outText) > 0);
    AssertEquals('immediate symbol absent', 0, Pos('LOW', outText));
    AssertTrue('lxi decimal symbol', Pos(#9 + 'LXI' + #9 + 'H, DEC' + #9 + '; 0105: 21 34 12', outText) > 0);

    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', binPath], outText, errText);
    AssertEquals('no spec rc', 0, rc);
    AssertTrue('no spec plain call', Pos(#9 + 'CALL' + #9 + 'CED54' + #9 + '; 0100: CD 54 ED', outText) > 0);
    AssertTrue('no spec external equ', Pos('CED54 .equ $ED54', outText) > 0);
    AssertEquals('no spec no symbol', 0, Pos('FILLMEM', outText));
    AssertTrue('no spec plain lxi', Pos(#9 + 'LXI' + #9 + 'H, $1234' + #9 + '; 0105: 21 34 12', outText) > 0);
    AssertTrue('no spec main label', Pos('Main:' + LineEnding, outText) > 0);
  finally
    DeleteDirTree(root);
  end;
end;

procedure TTestCPUdis.TestSpecMacroExpansion;
var
  root, specDir, binPath, outText, errText: string;
  rc: integer;
begin
  root := UniqueTempPath('specmac');
  specDir := IncludeTrailingPathDelimiter(root) + 'rules';
  binPath := IncludeTrailingPathDelimiter(root) + 'prog.bin';
  ForceDirectories(specDir);
  WriteTextFile(IncludeTrailingPathDelimiter(specDir) + 'SymbolTable',
    'FILLMEM = $ED54' + LineEnding);
  WriteTextFile(IncludeTrailingPathDelimiter(specDir) + 'Macros',
    '; comment' + LineEnding +
    '.macro DAI_ROMCall5(f: byte)' + LineEnding +
    #9 + 'rst' + #9 + '5' + LineEnding +
    #9 + '.byte' + #9 + 'f' + LineEnding +
    '.endmacro' + LineEnding +
    LineEnding +
    '.macro DAI_modeAuto()' + LineEnding +
    #9 + 'mvi' + #9 + 'A, $FF' + LineEnding +
    #9 + 'rst' + #9 + '5' + LineEnding +
    #9 + '.byte' + #9 + '$18' + LineEnding +
    '.endmacro' + LineEnding +
    LineEnding +
    '.macro DAI_mode(md: byte)' + LineEnding +
    #9 + 'mvi' + #9 + 'A, md' + LineEnding +
    #9 + 'rst' + #9 + '5' + LineEnding +
    #9 + '.byte' + #9 + '$18' + LineEnding +
    '.endmacro' + LineEnding +
    LineEnding +
    '.macro DAI_printC(ch: character)' + LineEnding +
    #9 + 'mvi' + #9 + 'A, ch' + LineEnding +
    #9 + 'call' + #9 + '$D695' + LineEnding +
    '.endmacro' + LineEnding +
    LineEnding +
    '.macro SHORT()' + LineEnding +
    #9 + 'nop' + LineEnding +
    '.endmacro' + LineEnding +
    LineEnding +
    '.macro LONG()' + LineEnding +
    #9 + 'nop' + LineEnding +
    #9 + 'nop' + LineEnding +
    '.endmacro' + LineEnding +
    LineEnding +
    '.macro FIRST()' + LineEnding +
    #9 + 'nop' + LineEnding +
    #9 + 'nop' + LineEnding +
    #9 + 'nop' + LineEnding +
    '.endmacro' + LineEnding +
    LineEnding +
    '.macro SECOND()' + LineEnding +
    #9 + 'nop' + LineEnding +
    #9 + 'nop' + LineEnding +
    #9 + 'nop' + LineEnding +
    '.endmacro' + LineEnding +
    LineEnding +
    '.macro PAIR(first: byte, second: byte)' + LineEnding +
    #9 + 'mvi' + #9 + 'A, first' + LineEnding +
    #9 + '.byte' + #9 + 'second' + LineEnding +
    '.endmacro' + LineEnding);
  // CALL $ED54; DAI_ROMCall5($18); DAI_printC($41); DAI_mode($05);
  // DAI_modeAuto(); HLT
  WriteFileBytes(binPath, BytesOf([
    $CD, $54, $ED,
    $EF, $18,
    $3E, $41, $CD, $95, $D6,
    $3E, $05, $EF, $18,
    $3E, $FF, $EF, $18,
    $76]));
  try
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--spec', specDir, binPath], outText, errText);
    AssertEquals('macro rc', 0, rc);
    AssertEquals('macro stderr', '', errText);
    AssertTrue('macro main label', Pos('Main:' + LineEnding + #9 + 'CALL', outText) > 0);
    AssertTrue('symbol + call', Pos(#9 + 'CALL' + #9 + 'FILLMEM' + #9 + '; 0100: CD 54 ED', outText) > 0);
    AssertTrue('romcall macro', Pos(#9 + 'DAI_ROMCall5($18)' + #9 + '; 0103: EF 18', outText) > 0);
    AssertEquals('romcall no old listing prefix', 0, Pos(LineEnding + '0103:', outText));
    AssertTrue('printC macro', Pos(#9 + 'DAI_printC($41)' + #9 + '; 0105: 3E 41 CD 95 D6', outText) > 0);
    AssertTrue('mode macro', Pos(#9 + 'DAI_mode($05)' + #9 + '; 010A: 3E 05 EF 18', outText) > 0);
    AssertTrue('modeAuto tie order', Pos(#9 + 'DAI_modeAuto()' + #9 + '; 010E: 3E FF EF 18', outText) > 0);
    AssertTrue('hlt after macros', Pos(#9 + 'HLT' + #9 + #9 + '; 0112: 76', outText) > 0);

    // Longest matching macro wins.
    WriteFileBytes(binPath, BytesOf([$00, $00]));
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--spec', specDir, binPath], outText, errText);
    AssertEquals('longest rc', 0, rc);
    AssertTrue('longest macro', Pos(#9 + 'LONG()' + #9 + '; 0100: 00 00', outText) > 0);
    AssertEquals('longest short absent', 0, Pos('SHORT()', outText));

    // Equal-length matches use definition order.
    WriteFileBytes(binPath, BytesOf([$00, $00, $00]));
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--spec', specDir, binPath], outText, errText);
    AssertEquals('tie rc', 0, rc);
    AssertTrue('tie first macro', Pos(#9 + 'FIRST()' + #9 + '; 0100: 00 00 00', outText) > 0);
    AssertEquals('tie second absent', 0, Pos('SECOND()', outText));

    // Multiple macro arguments are separated by a comma and a single space.
    WriteFileBytes(binPath, BytesOf([$3E, $11, $22]));
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--spec', specDir, binPath], outText, errText);
    AssertEquals('multi-arg macro rc', 0, rc);
    AssertEquals('multi-arg macro stderr', '', errText);
    AssertTrue('multi-arg macro spacing',
      Pos(#9 + 'PAIR($11, $22)' + #9 + '; 0100: 3E 11 22', outText) > 0);

    // A macro must fit inside the selected end address.
    WriteFileBytes(binPath, BytesOf([$EF, $18]));
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '-e', '0100', '--spec', specDir, binPath], outText, errText);
    AssertEquals('macro end rc', 0, rc);
    AssertEquals('macro end truncated', 0, Pos('DAI_ROMCall5', outText));
    AssertTrue('macro end normal decode', Pos(#9 + 'RST' + #9 + '5' + #9 + '; 0100: EF', outText) > 0);
  finally
    DeleteDirTree(root);
  end;
end;

procedure TTestCPUdis.TestSpecStringMacroEmission;
var
  root, specDir, binPath, outText, errText: string;
  data: TBytes;
  rc, callPos, midPos, blockPos: integer;
begin
  root := UniqueTempPath('specstr');
  specDir := IncludeTrailingPathDelimiter(root) + 'rules';
  binPath := IncludeTrailingPathDelimiter(root) + 'prog.bin';
  ForceDirectories(specDir);
  WriteTextFile(IncludeTrailingPathDelimiter(specDir) + 'SymbolTable',
    '; empty for now' + LineEnding);
  WriteTextFile(IncludeTrailingPathDelimiter(specDir) + 'Macros',
    '.macro DAI_print(msgAddr: string)' + LineEnding +
    #9 + 'lxi' + #9 + 'H, msgAddr' + LineEnding +
    #9 + 'call' + #9 + '$DB32' + LineEnding +
    '.endmacro' + LineEnding);
  SetLength(data, 27);
  FillChar(data[0], Length(data), 0);
  data[0] := $21;
  data[1] := $19;
  data[2] := $04;
  data[3] := $CD;
  data[4] := $32;
  data[5] := $DB;
  data[25] := 1;
  data[26] := Ord('A');
  WriteFileBytes(binPath, data);
  try
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0400', '--spec', specDir, binPath], outText, errText);
    AssertEquals('string macro rc', 0, rc);
    AssertEquals('string macro stderr', '', errText);
    AssertTrue('string macro main label', Pos('Main:' + LineEnding + #9 + 'DAI_print', outText) > 0);
    AssertTrue('string macro call label', Pos(#9 + 'DAI_print(L0419)' + #9 + '; 0400: 21 19 04 CD 32 DB', outText) > 0);
    callPos := Pos(#9 + 'DAI_print(L0419)', outText);
    midPos := Pos('; 0406: 00', outText);
    blockPos := Pos('L0419' + #9 + 'Text_STR("A")' + #9 + '; 0419: 01 41', outText);
    AssertTrue('string data block at original address',
      (callPos > 0) and (midPos > callPos) and (blockPos > midPos));
    AssertTrue('string Text_STR macro definition',
      Pos('.macro Text_STR(message)' + LineEnding + #9 + '.byte @end-@start' + LineEnding +
        '@start' + #9 + '.ascii message' + LineEnding + '@end' + LineEnding + '.endmacro', outText) > 0);
    AssertTrue('string data no direct byte block', Pos('L0419' + #9 + '.byte', outText) = 0);
    AssertEquals('string block not moved after macro', 0,
      Pos(#9 + 'DAI_print(L0419)' + #9 + '; 0400: 21 19 04 CD 32 DB' + LineEnding + LineEnding + 'L0419', outText));
    AssertTrue('string data after intervening instruction', Pos('; 0418: 00', outText) < blockPos);
    AssertTrue('string block follows preceding line directly',
      Pos('; 0418: 00' + LineEnding + 'L0419' + #9 + 'Text_STR("A")', outText) > 0);
    AssertEquals('string block no blank separator', 0,
      Pos(LineEnding + LineEnding + 'L0419' + #9 + 'Text_STR("A")', outText));
    AssertEquals('string data comment once', 1, CountSubstr(outText, '; 0419:'));
    AssertEquals('string data end comment absent', 0, CountSubstr(outText, '; 041A:'));

    // Symbol label is used for both the macro call and the data block.
    WriteTextFile(IncludeTrailingPathDelimiter(specDir) + 'SymbolTable',
      'MSG = $0419' + LineEnding);
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0400', '--spec', specDir, binPath], outText, errText);
    AssertEquals('string symbol rc', 0, rc);
    AssertTrue('string symbol call', Pos(#9 + 'DAI_print(MSG)' + #9 + '; 0400: 21 19 04 CD 32 DB', outText) > 0);
    AssertTrue('string symbol label',
      Pos('MSG' + #9 + 'Text_STR("A")' + #9 + '; 0419: 01 41', outText) > 0);
    AssertEquals('string symbol generated label gone', 0, Pos('L0419', outText));

    // Out-of-range string address produces a warning and no data block.
    WriteFileBytes(binPath, BytesOf([$21, $00, $05, $CD, $32, $DB]));
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0400', '--spec', specDir, binPath], outText, errText);
    AssertEquals('string out of range rc', 0, rc);
    AssertTrue('string out of range warning', Pos('out of range', errText) > 0);
    AssertTrue('string out of range call', Pos(#9 + 'DAI_print(L0500)' + #9 + '; 0400: 21 00 05 CD 32 DB', outText) > 0);
    AssertEquals('string out of range no ascii', 0, Pos('.ascii', outText));
  finally
    DeleteDirTree(root);
  end;
end;

procedure TTestCPUdis.TestZeroRunDS;
var
  root, specDir, binPath, outText, errText: string;
  data: TBytes;
  rc: integer;
begin
  root := UniqueTempPath('dscli');
  specDir := IncludeTrailingPathDelimiter(root) + 'rules';
  binPath := IncludeTrailingPathDelimiter(root) + 'prog.bin';
  ForceDirectories(specDir);
  WriteTextFile(IncludeTrailingPathDelimiter(specDir) + 'Macros',
    '.macro DAI_print(msgAddr: string)' + LineEnding +
    #9 + 'lxi H, msgAddr' + LineEnding +
    #9 + 'call $DB32' + LineEnding +
    '.endmacro' + LineEnding);
  SetLength(data, 32);
  FillChar(data[0], Length(data), 0);
  data[0] := $21; data[1] := $08; data[2] := $04; data[3] := $CD;
  data[4] := $32; data[5] := $DB; data[6] := $01; data[7] := $00;
  data[8] := $01; data[9] := $41;
  WriteFileBytes(binPath, data);
  try
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0400', '--spec', specDir, binPath], outText, errText);
    AssertEquals('zero run rc', 0, rc);
    AssertEquals('zero run stderr', '', errText);
    AssertTrue('zero run single zero byte',
      Pos(#9 + '.byte' + #9 + '$00' + #9 + '; 0407: 00', outText) > 0);
    AssertTrue('zero run ds directive',
      Pos(#9 + '.ds' + #9 + '22, $00' + #9 + '; 040A: 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00', outText) > 0);
    AssertTrue('zero run string block label',
      Pos('L0408' + #9 + 'Text_STR("A")' + #9 + '; 0408: 01 41', outText) > 0);
    AssertEquals('zero run no per-byte zero at 040A', 0,
      Pos(#9 + '.byte' + #9 + '$00' + #9 + '; 040A:', outText));
  finally
    DeleteDirTree(root);
  end;
end;

procedure TTestCPUdis.TestSpecMalformedErrors;
var
  root, specDir, binPath, outText, errText: string;
  rc: integer;
begin
  root := UniqueTempPath('specerr');
  specDir := IncludeTrailingPathDelimiter(root) + 'rules';
  binPath := IncludeTrailingPathDelimiter(root) + 'prog.bin';
  ForceDirectories(specDir);
  WriteFileBytes(binPath, BytesOf([$76]));
  try
    WriteTextFile(IncludeTrailingPathDelimiter(specDir) + 'Macros',
      '.macro BAD()' + LineEnding + #9 + 'nop' + LineEnding);
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--spec', specDir, binPath], outText, errText);
    AssertTrue('unterminated macro rc', rc <> 0);
    AssertEquals('unterminated macro stdout', '', outText);
    AssertTrue('unterminated macro stderr', Pos('unterminated', errText) > 0);

    WriteTextFile(IncludeTrailingPathDelimiter(specDir) + 'Macros',
      '.macro BAD()' + LineEnding + '.bogus' + LineEnding + '.endmacro' + LineEnding);
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--spec', specDir, binPath], outText, errText);
    AssertTrue('bad directive rc', rc <> 0);
    AssertEquals('bad directive stdout', '', outText);
    AssertTrue('bad directive stderr', Pos('unknown directive', errText) > 0);

    DeleteFile(IncludeTrailingPathDelimiter(specDir) + 'Macros');
    WriteTextFile(IncludeTrailingPathDelimiter(specDir) + 'SymbolTable',
      'NOT VALID LINE' + LineEnding);
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--spec', specDir, binPath], outText, errText);
    AssertTrue('malformed symbol rc', rc <> 0);
    AssertEquals('malformed symbol stdout', '', outText);
    AssertTrue('malformed symbol stderr', Pos('malformed SymbolTable', errText) > 0);
  finally
    DeleteDirTree(root);
  end;
end;

procedure TTestCPUdis.TestSpecDAIAndHybridIntegration;
var
  specDir, binPath, outText, errText: string;
  rc: integer;
  {$IFDEF UNIX}
  root, daiPath, basFile, binFile, logPath, scriptPath: string;
  programBytes: TBytes;
  {$ENDIF}
begin
  specDir := FindRepoFile('spec/DAI');
  if not DirectoryExists(specDir) then begin
    Exit;
  end;
  binPath := UniqueTempPath('specdai') + '.bin';
  WriteFileBytes(binPath, BytesOf([$CD, $54, $ED, $EF, $18, $76, $3E, $41]));
  try
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--spec', specDir, binPath], outText, errText);
    AssertEquals('DAI spec normal rc', 0, rc);
    AssertEquals('DAI spec normal stderr', '', errText);
    AssertTrue('DAI main label', Pos('Main:' + LineEnding + #9 + 'CALL', outText) > 0);
    AssertTrue('DAI symbol', Pos(#9 + 'CALL' + #9 + 'FILLMEM' + #9 + '; 0100: CD 54 ED', outText) > 0);
    AssertTrue('DAI ROMCall5', Pos(#9 + 'DAI_ROMCall5($18)' + #9 + '; 0103: EF 18', outText) > 0);
    AssertTrue('DAI hlt', Pos(#9 + 'HLT' + #9 + #9 + '; 0105: 76', outText) > 0);
    AssertTrue('DAI operand comma spacing',
      Pos(#9 + 'MVI' + #9 + 'A, $41' + #9 + '; 0106: 3E 41', outText) > 0);
  finally
    DeleteFile(binPath);
  end;

  {$IFDEF UNIX}
  root := UniqueTempPath('specdaihybrid');
  CreateDir(root);
  daiPath := IncludeTrailingPathDelimiter(root) + 'synthetic.dai';
  basFile := IncludeTrailingPathDelimiter(root) + 'source.bas';
  binFile := IncludeTrailingPathDelimiter(root) + 'fixture.dai';
  logPath := IncludeTrailingPathDelimiter(root) + 'args.log';
  scriptPath := IncludeTrailingPathDelimiter(root) + 'fake_dtcli.sh';
  SetLength(programBytes, 7);
  programBytes[0] := $EF;
  programBytes[1] := $18;
  programBytes[2] := $CD;
  programBytes[3] := $54;
  programBytes[4] := $ED;
  programBytes[5] := $3E;
  programBytes[6] := $41;
  WriteFileBytes(daiPath, BuildDAIBasic('synthetic', programBytes));
  WriteFileBytes(binFile, BytesOf([$76]));
  WriteTextFile(basFile, '1 CALLM #03EC' + LineEnding);
  CreateFakeDTcli(scriptPath, logPath, binFile, basFile);
  try
    rc := RunCPUdisCLI(['-c', '8080', '--spec', specDir, daiPath], outText, errText, scriptPath);
    AssertEquals('DAI spec hybrid rc', 0, rc);
    AssertEquals('DAI spec hybrid stderr', '', errText);
    AssertTrue('DAI hybrid bas kept', Pos('CALLM #03EC', outText) > 0);
    AssertTrue('DAI hybrid separator', Pos('; Disassembly', outText) > 0);
    AssertTrue('DAI hybrid main label',
      Pos('; Disassembly' + LineEnding + '.target "8080"' + LineEnding + '.format "bin"' + LineEnding + '.org $03EC' + LineEnding, outText) > 0);
    AssertTrue('DAI hybrid main instruction',
      Pos('Main:' + LineEnding + #9 + 'DAI_ROMCall5($18)' + #9 + '; 03EC: EF 18', outText) > 0);
    AssertTrue('DAI hybrid macro', Pos(#9 + 'DAI_ROMCall5($18)' + #9 + '; 03EC: EF 18', outText) > 0);
    AssertTrue('DAI hybrid symbol', Pos(#9 + 'CALL' + #9 + 'FILLMEM' + #9 + '; 03EE: CD 54 ED', outText) > 0);
    AssertTrue('DAI hybrid operand comma spacing',
      Pos(#9 + 'MVI' + #9 + 'A, $41' + #9 + '; 03F1: 3E 41', outText) > 0);
  finally
    DeleteDirTree(root);
  end;
  {$ENDIF}
end;

procedure TTestCPUdis.TestEntryPointOption;
var
  binPath, outText, errText: string;
  rc: integer;
begin
  binPath := UniqueTempPath('entryopt') + '.bin';
  WriteFileBytes(binPath, BytesOf([$C9, $00, $00, $00, $3E, $41, $76]));
  try
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', binPath], outText, errText);
    AssertEquals('entry no option rc', 0, rc);
    AssertEquals('entry no option stderr', '', errText);
    AssertTrue('entry no option ret', Pos('; 0100: C9', outText) > 0);
    AssertTrue('entry no option data', Pos('.ds' + #9 + '3, $00' + #9 + '; 0101: 00 00 00', outText) > 0);
    AssertEquals('entry no option no mvi', 0, Pos('MVI', outText));

    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--entry', '0104', binPath], outText, errText);
    AssertEquals('entry single rc', 0, rc);
    AssertEquals('entry single stderr', '', errText);
    AssertTrue('entry single label', Pos('L0104:' + LineEnding, outText) > 0);
    AssertTrue('entry single mvi', Pos(#9 + 'MVI' + #9 + 'A, $41' + #9 + '; 0104: 3E 41', outText) > 0);
    AssertTrue('entry single hlt', Pos(#9 + 'HLT' + #9 + #9 + '; 0106: 76', outText) > 0);
    AssertTrue('entry single ds', Pos('.ds' + #9 + '3, $00' + #9 + '; 0101: 00 00 00', outText) > 0);

    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--entry', '0104,0104', '--entry', '0104', binPath], outText, errText);
    AssertEquals('entry dedup rc', 0, rc);
    AssertEquals('entry dedup stderr', '', errText);
    AssertEquals('entry dedup label once', 1, CountSubstr(outText, 'L0104:' + LineEnding));

    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--entry', 'xyz', binPath], outText, errText);
    AssertTrue('entry invalid rc', rc <> 0);
    AssertEquals('entry invalid stdout', '', outText);
    AssertTrue('entry invalid stderr', Pos('invalid entry', errText) > 0);

    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--entry', '', binPath], outText, errText);
    AssertTrue('entry empty rc', rc <> 0);
    AssertEquals('entry empty stdout', '', outText);
    AssertTrue('entry empty stderr', Pos('entry', errText) > 0);

    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--entry', '0104,', binPath], outText, errText);
    AssertTrue('entry trailing comma rc', rc <> 0);
    AssertEquals('entry trailing comma stdout', '', outText);

    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--entry', '0108', binPath], outText, errText);
    AssertTrue('entry out of range rc', rc <> 0);
    AssertEquals('entry out of range stdout', '', outText);
    AssertTrue('entry out of range stderr', Pos('outside the range', errText) > 0);
  finally
    DeleteFile(binPath);
  end;
end;

procedure TTestCPUdis.TestTerminatorTargetCLI;
var
  binPath, outText, errText: string;
  rc: integer;
begin
  binPath := UniqueTempPath('termcli') + '.bin';
  WriteFileBytes(binPath, BytesOf([$C3, $08, $01, $AA, $BB, $00, $00, $00, $3E, $41, $C9]));
  try
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', binPath], outText, errText);
    AssertEquals('term cli rc', 0, rc);
    AssertEquals('term cli stderr', '', errText);
    AssertTrue('term cli jump target',
      Pos(#9 + 'JMP' + #9 + 'L0108' + #9 + '; 0100: C3 08 01', outText) > 0);
    AssertTrue('term cli data byte 1',
      Pos(#9 + '.byte' + #9 + '$AA' + #9 + '; 0103: AA', outText) > 0);
    AssertTrue('term cli data byte 2',
      Pos(#9 + '.byte' + #9 + '$BB' + #9 + '; 0104: BB', outText) > 0);
    AssertTrue('term cli zero data',
      Pos(#9 + '.ds' + #9 + '3, $00' + #9 + '; 0105: 00 00 00', outText) > 0);
    AssertTrue('term cli target label', Pos('L0108:' + LineEnding, outText) > 0);
    AssertTrue('term cli target instruction',
      Pos(#9 + 'MVI' + #9 + 'A, $41' + #9 + '; 0108: 3E 41', outText) > 0);
    AssertEquals('term cli data not decoded', 0, Pos('XRA', outText));
  finally
    DeleteFile(binPath);
  end;
end;

procedure TTestCPUdis.TestConditionalReturnAndByteGrouping;
var
  binPath, outText, errText: string;
  rc: integer;
  data: TBytes;
begin
  binPath := UniqueTempPath('condgroup') + '.bin';
  try
    // Conditional return RZ falls through to the following instruction.
    WriteFileBytes(binPath, BytesOf([$C8, $3E, $41, $C9]));
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', binPath], outText, errText);
    AssertEquals('cond ret cli rc', 0, rc);
    AssertEquals('cond ret cli stderr', '', errText);
    AssertTrue('cond ret rz', Pos(#9 + 'RZ' + #9 + #9 + '; 0100: C8', outText) > 0);
    AssertTrue('cond ret fallthrough mvi',
      Pos(#9 + 'MVI' + #9 + 'A, $41' + #9 + '; 0101: 3E 41', outText) > 0);
    AssertTrue('cond ret fallthrough ret',
      Pos(#9 + 'RET' + #9 + #9 + '; 0103: C9', outText) > 0);
    AssertEquals('cond ret not byte data', 0, Pos(#9 + '.byte' + #9 + '$3E', outText));

    // Long non-code byte run after JMP is grouped in eights.
    SetLength(data, 14);
    data[0] := $C3;
    data[1] := $0D;
    data[2] := $01;
    data[3] := $01; data[4] := $02; data[5] := $03; data[6] := $04;
    data[7] := $05; data[8] := $06; data[9] := $07; data[10] := $08;
    data[11] := $09; data[12] := $0A;
    data[13] := $76;
    WriteFileBytes(binPath, data);
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', binPath], outText, errText);
    AssertEquals('group cli rc', 0, rc);
    AssertEquals('group cli stderr', '', errText);
    AssertTrue('group cli first line',
      Pos(#9 + '.byte' + #9 + '$01, $02, $03, $04, $05, $06, $07, $08' + #9 +
        '; 0103: 01 02 03 04 05 06 07 08', outText) > 0);
    AssertTrue('group cli second line',
      Pos(#9 + '.byte' + #9 + '$09, $0A' + #9 + '; 010B: 09 0A', outText) > 0);
  finally
    DeleteFile(binPath);
  end;
end;


procedure TTestCPUdis.TestSelfModifyingCodeCLI;
var
  binPath, outText, errText, specDir, mgPath: string;
  rc: integer;
begin
  binPath := UniqueTempPath('smc') + '.bin';
  try
    WriteFileBytes(binPath, BytesOf([
      $32, $01, $01, $C9,
      $3E, $42, $C9,
      $00, $00, $00,
      $3E, $43, $76
    ]));
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', binPath], outText, errText);
    AssertEquals('smc cli rc', 0, rc);
    AssertEquals('smc cli no stderr warning', 0, Pos('self-modifying code', LowerCase(errText)));
    AssertTrue('smc cli writes comment',
      Pos(#9 + '; WARNING: self-modifying code: writes $0101' + LineEnding +
        #9 + '; WARNING: self-modifying code: modified by $0100' + LineEnding +
        #9 + 'STA', outText) > 0);
    AssertTrue('smc cli after ret',
      Pos(#9 + 'MVI' + #9 + 'A, $42' + #9 + '; 0104: 3E 42', outText) > 0);
    AssertTrue('smc cli gray ds',
      Pos(#9 + '.ds' + #9 + '3, $00' + #9 + '; 0107: 00 00 00', outText) > 0);
    AssertTrue('smc cli after gray ds',
      Pos(#9 + 'MVI' + #9 + 'A, $43' + #9 + '; 010A: 3E 43', outText) > 0);
    AssertEquals('smc cli no nops', 0, Pos(#9 + 'NOP', outText));

    if FindDTcliPath('') <> '' then begin
      specDir := ExtractFileDir(FindRepoFile('spec/DAI/Macros'));
      mgPath := FindRepoFile('examples/DAI/development/miniGraph.dai');
      if DirectoryExists(specDir) and FileExists(mgPath) then begin
        rc := RunCPUdisCLI(['-c', '8080', '--spec', specDir, mgPath], outText, errText);
        AssertEquals('minigraph smc rc', 0, rc);
        AssertEquals('minigraph smc no stderr warning', 0,
          Pos('self-modifying code', LowerCase(errText)));
        AssertTrue('minigraph other stderr warning preserved',
          Pos('string data address $00E3 is out of range', errText) > 0);
        AssertTrue('minigraph modifier comment $046B',
          Pos(#9 + '; WARNING: self-modifying code: writes $0474' + LineEnding +
            #9 + 'STA' + #9 + 'D0474' + #9 + '; 046B: 32 74 04', outText) > 0);
        AssertTrue('minigraph modified comment $0473',
          Pos(#9 + '; WARNING: self-modifying code: modified by $046B, $0470' + LineEnding +
            #9 + 'CALL' + #9 + 'C0000' + #9 + '; 0473: CD 00 00', outText) > 0);
        AssertTrue('minigraph modified target comment $047E',
          Pos(#9 + '; WARNING: self-modifying code: modified by $04D2' + LineEnding +
            #9 + 'MVI' + #9 + 'L, $00' + #9 + '; 047E: 2E 00', outText) > 0);
        AssertTrue('minigraph modifier comment $04D2',
          Pos(#9 + '; WARNING: self-modifying code: writes $047F' + LineEnding +
            #9 + 'STA' + #9 + 'D047F' + #9 + '; 04D2: 32 7F 04', outText) > 0);
        AssertTrue('minigraph handler decoded',
          Pos(#9 + 'MVI' + #9 + 'L, $00' + #9 + '; 047E: 2E 00', outText) > 0);
        AssertTrue('minigraph gray zero run',
          Pos(#9 + '.ds' + #9 + '8, $00' + #9 + '; 0546: 00 00 00 00 00 00 00 00', outText) > 0);
      end;
    end;
  finally
    DeleteFile(binPath);
  end;
end;

procedure TTestCPUdis.TestCodeMacroCLI;
var
  root, specDir, binPath, outText, errText, daiSpec: string;
  rc: integer;
begin
  root := UniqueTempPath('codemacro');
  specDir := IncludeTrailingPathDelimiter(root) + 'rules';
  binPath := IncludeTrailingPathDelimiter(root) + 'prog.bin';
  ForceDirectories(specDir);
  WriteTextFile(IncludeTrailingPathDelimiter(specDir) + 'Macros',
    '.macro DAI_SetVSyncInt(addr: code)' + LineEnding +
    #9 + 'lxi H, addr' + LineEnding +
    #9 + 'shld $0070' + LineEnding +
    '.endmacro' + LineEnding);
  try
    WriteFileBytes(binPath, BytesOf([$21, $08, $01, $22, $70, $00, $C9, $00, $3E, $42, $C9]));
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--spec', specDir, binPath], outText, errText);
    AssertEquals('code cli rc', 0, rc);
    AssertEquals('code cli stderr', '', errText);
    AssertTrue('code cli definition',
      Pos('.macro DAI_SetVSyncInt(addr)' + LineEnding, outText) > 0);
    AssertTrue('code cli call label',
      Pos(#9 + 'DAI_SetVSyncInt(L0108)' + #9 + '; 0100: 21 08 01 22 70 00', outText) > 0);
    AssertTrue('code cli root decoded',
      Pos(#9 + 'MVI' + #9 + 'A, $42' + #9 + '; 0108: 3E 42', outText) > 0);

    WriteFileBytes(binPath, BytesOf([$21, $00, $05, $22, $70, $00]));
    rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '-e', '0105', '--spec', specDir, binPath], outText, errText);
    AssertEquals('code cli out rc', 0, rc);
    AssertEquals('code cli out stderr', '', errText);
    AssertTrue('code cli out numeric',
      Pos(#9 + 'DAI_SetVSyncInt($0500)' + #9 + '; 0100: 21 00 05 22 70 00', outText) > 0);
    AssertEquals('code cli out no label', 0, Pos('L0500', outText));

    daiSpec := FindRepoFile('spec/DAI');
    if DirectoryExists(daiSpec) then begin
      WriteFileBytes(binPath, BytesOf([$21, $08, $01, $22, $70, $00, $C9, $00, $3E, $42, $C9]));
      rc := RunCPUdisCLI(['-c', '8080', '-a', '0100', '--spec', daiSpec, binPath], outText, errText);
      AssertEquals('code daispec rc', 0, rc);
      AssertEquals('code daispec stderr', '', errText);
      AssertTrue('code daispec call label',
        Pos(#9 + 'DAI_SetVSyncInt(L0108)' + #9 + '; 0100: 21 08 01 22 70 00', outText) > 0);
      AssertTrue('code daispec root decoded',
        Pos(#9 + 'MVI' + #9 + 'A, $42' + #9 + '; 0108: 3E 42', outText) > 0);
    end;
  finally
    DeleteDirTree(root);
  end;
end;

procedure TTestCPUdis.TestNoOperandSpacingCLI;
var
  binPath, outText, errText: string;
  rc: integer;
begin
  binPath := UniqueTempPath('noop') + '.bin';
  WriteFileBytes(binPath, BytesOf([$17]));
  try
    rc := RunCPUdisCLI(['-c', '8080', '-a', '052F', binPath], outText, errText);
    AssertEquals('no-operand CLI rc', 0, rc);
    AssertEquals('no-operand CLI stderr', '', errText);
    AssertTrue('no-operand RAL two tabs',
      Pos(#9 + 'RAL' + #9 + #9 + '; 052F: 17', outText) > 0);
    AssertEquals('no-operand RAL no single tab',
      0, Pos(#9 + 'RAL' + #9 + '; 052F: 17', outText));
  finally
    DeleteFile(binPath);
  end;
end;

initialization
  RegisterTest(TTestCPUdis);

end.
