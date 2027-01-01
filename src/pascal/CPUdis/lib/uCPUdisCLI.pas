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
unit uCPUdisCLI;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils,
  uCPU, uCPUdisImage, uCPUdisEngine, uCPUdisBasic, uCPUdisDTcli, uDisasm, uDisasmSpec;

type
  TCPUdisOptions = record
    InputFile: string;
    CPUName: string;
    CPUModel: TCPUdisModel;
    HasStart: boolean;
    StartAddr: word;
    HasEnd: boolean;
    EndAddr: word;
    OutputFile: string;
    SpecValue: string;
    EntryPoints: TDisasmRootArray;
    HelpRequested: boolean;
  end;

function ParseAddressValue(const s: string; out Value: word): boolean;
function ParseCommandLine(const args: array of string; out opts: TCPUdisOptions; out errMsg: string): boolean;
function BuildHelpText: string;
function RunCPUdisCLI(const args: array of string; out stdoutText, stderrText: string; const dtcliOverride: string = ''): integer;

implementation

function ParseAddressValue(const s: string; out Value: word): boolean;
var
  t: string;
  i, digit, v: integer;
  c: char;
begin
  Result := False;
  Value := 0;
  t := Trim(s);
  if (Length(t) > 2) and ((Copy(t, 1, 2) = '0x') or (Copy(t, 1, 2) = '0X')) then begin
    Delete(t, 1, 2);
  end
  else if (Length(t) > 0) and (t[1] = '$') then begin
    Delete(t, 1, 1);
  end;
  t := StringReplace(t, '_', '', [rfReplaceAll]);
  if (t = '') or (Length(t) > 4) then begin
    Exit;
  end;
  v := 0;
  for i := 1 to Length(t) do begin
    c := t[i];
    case c of
      '0'..'9': begin
        digit := Ord(c) - Ord('0');
      end;
      'A'..'F': begin
        digit := Ord(c) - Ord('A') + 10;
      end;
      'a'..'f': begin
        digit := Ord(c) - Ord('a') + 10;
      end;
      else begin
        Exit;
      end;
    end;
    v := (v shl 4) or digit;
  end;
  if (v < 0) or (v > $FFFF) then begin
    Exit;
  end;
  Value := v;
  Result := True;
end;

function ParseEntryList(const value: string; var entryPoints: TDisasmRootArray; out errMsg: string): boolean;
var
  i, partStart: integer;
  part: string;
  addr: word;

  procedure AppendEntry(const aAddr: word);
  var
    k: integer;
  begin
    for k := 0 to High(entryPoints) do begin
      if entryPoints[k] = aAddr then begin
        Exit;
      end;
    end;
    SetLength(entryPoints, Length(entryPoints) + 1);
    entryPoints[High(entryPoints)] := aAddr;
  end;

begin
  Result := False;
  errMsg := '';
  if Trim(value) = '' then begin
    errMsg := 'option --entry requires a value';
    Exit;
  end;
  partStart := 1;
  for i := 1 to Length(value) + 1 do begin
    if (i = Length(value) + 1) or (value[i] = ',') then begin
      part := Trim(Copy(value, partStart, i - partStart));
      if part = '' then begin
        errMsg := 'invalid entry address: ' + value;
        Exit;
      end;
      if not ParseAddressValue(part, addr) then begin
        errMsg := 'invalid entry address for --entry: ' + part;
        Exit;
      end;
      AppendEntry(addr);
      partStart := i + 1;
    end;
  end;
  Result := True;
end;

procedure ValidateEntryPoints(const entries: TDisasmRootArray; const startAddr, endAddr: integer; const image: TCPUdisImage);
var
  i: integer;
begin
  for i := 0 to High(entries) do begin
    if (entries[i] < startAddr) or (entries[i] > endAddr) then begin
      raise Exception.Create(Format('entry point $%.4X is outside the range $%.4X..$%.4X', [entries[i], startAddr, endAddr]));
    end;
    if not image.IsLoaded(entries[i]) then begin
      raise Exception.Create(Format('entry point $%.4X is not loaded', [entries[i]]));
    end;
  end;
end;

function ParseCommandLine(const args: array of string; out opts: TCPUdisOptions; out errMsg: string): boolean;
var
  i, argCount, optCount: integer;
  arg, val: string;
  addr: word;
begin
  Result := False;
  errMsg := '';
  opts := Default(TCPUdisOptions);
  argCount := 0;
  optCount := 0;
  i := Low(args);
  while (i <= High(args)) do begin
    arg := args[i];
    if (arg = '-h') or (arg = '--help') then begin
      opts.HelpRequested := True;
    end
    else if (arg = '-c') or (arg = '-a') or (arg = '-e') or (arg = '-o') or (arg = '--spec') or (arg = '--entry') then begin
      if (i = High(args)) then begin
        errMsg := 'option ' + arg + ' requires a value';
        Exit;
      end;
      Inc(i);
      val := args[i];
      Inc(optCount);
      if (arg = '-c') then begin
        opts.CPUName := val;
        if not TryParseCPUName(val, opts.CPUModel) then begin
          errMsg := 'unknown CPU model: ' + val;
          Exit;
        end;
      end
      else if (arg = '-a') then begin
        if not ParseAddressValue(val, addr) then begin
          errMsg := 'invalid address for -a: ' + val;
          Exit;
        end;
        opts.HasStart := True;
        opts.StartAddr := addr;
      end
      else if (arg = '-e') then begin
        if not ParseAddressValue(val, addr) then begin
          errMsg := 'invalid address for -e: ' + val;
          Exit;
        end;
        opts.HasEnd := True;
        opts.EndAddr := addr;
      end
      else if (arg = '-o') then begin
        if (val = '') then begin
          errMsg := 'option -o requires a file name';
          Exit;
        end;
        opts.OutputFile := val;
      end
      else if (arg = '--spec') then begin
        if (val = '') then begin
          errMsg := 'option --spec requires a value';
          Exit;
        end;
        opts.SpecValue := val;
      end
      else if (arg = '--entry') then begin
        if not ParseEntryList(val, opts.EntryPoints, errMsg) then begin
          Exit;
        end;
      end;
    end
    else if (Length(arg) > 0) and (arg[1] = '-') then begin
      errMsg := 'unknown option: ' + arg;
      Exit;
    end
    else begin
      Inc(argCount);
      if (argCount > 1) then begin
        errMsg := 'too many input files: ' + arg;
        Exit;
      end;
      opts.InputFile := arg;
    end;
    Inc(i);
  end;
  if opts.HelpRequested then begin
    Result := True;
    Exit;
  end;
  if (opts.InputFile = '') then begin
    errMsg := 'missing input file';
    Exit;
  end;
  if (optCount = 0) or (opts.CPUName = '') then begin
    errMsg := 'missing required option -c';
    Exit;
  end;
  Result := True;
end;

function BuildHelpText: string;
begin
  Result :=
    'Usage: CPUdis -c <cpu> [options] <input-file>' + LineEnding + // -
    LineEnding + // -
    'Disassemble a CPU program file.' + LineEnding + // -
    LineEnding + // -
    'Options:' + LineEnding + // -
    '  -c <cpu>        CPU model (8080, 8080U, 8085, 8085U, 6502, 6502U, 65C02, R65C02)' + LineEnding + // -
    '  -a <addr>       Start address (required for .bin)' + LineEnding + // -
    '  -e <addr>       End address' + LineEnding + // -
    '  -o <file>       Write listing to file instead of stdout' + LineEnding + // -
    '  --spec <name|path>' + LineEnding + // -
    '                  Apply decode rules from a spec folder (SymbolTable, Macros)' + LineEnding + // -
    '  --entry <addr[,addr...]>' + LineEnding + // -
    '                  Additional code entry points (besides start)' + LineEnding + // -
    '  -h, --help      Show this help and exit' + LineEnding + // -
    LineEnding + // -
    'Input formats: .bin, .sbin, .prg, .com, .dai, .wav' + LineEnding;
end;

function DisassembleToText(const image: TCPUdisImage; const cpu: TCPU_ClassA; const startAddr, endAddr: integer; const options: TDisasmOptions;
  const spec: TDisasmSpec; const warnings: TStrings; const extraRoots: TDisasmRootArray): string;
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    DisassembleRangeOptions(image, cpu, startAddr, endAddr, Lines, options, spec, warnings, extraRoots);
    if (Lines.Count > 0) then begin
      Result := Lines.Text;
      if (Length(Result) > 0) and (Result[Length(Result)] <> #10) then begin
        Result := Result + LineEnding;
      end;
    end
    else begin
      Result := '';
    end;
  finally
    Lines.Free;
  end;
end;

function RunCPUdisCLI(const args: array of string; out stdoutText, stderrText: string; const dtcliOverride: string = ''): integer;
var
  opts: TCPUdisOptions;
  errMsg, emsg, ext, originalExt, effectiveInput, basText, outputText, disText, sectionText, specDir, targetName, formatName: string;
  image: TCPUdisImage;
  cpu: TCPU_ClassA;
  dtcli: TCPUdisDTcli;
  cpuNeedsFree: boolean;
  targets: TCPUdisAddressArray;
  i, startAddr, endAddr, programEnd: integer;
  warnings: TStringList;
  fs: TFileStream;
  spec: TDisasmSpec;
  options: TDisasmOptions;
  sectionEntries: TDisasmRootArray;
  entryIdx, validationEnd: integer;
begin
  Result := 1;
  stdoutText := '';
  stderrText := '';
  if not ParseCommandLine(args, opts, errMsg) then begin
    stderrText := 'CPUdis: ' + errMsg + LineEnding;
    Exit;
  end;
  if opts.HelpRequested then begin
    stdoutText := BuildHelpText;
    Result := 0;
    Exit;
  end;
  image := TCPUdisImage.Create;
  cpu := nil;
  cpuNeedsFree := False;
  dtcli := nil;
  spec := nil;
  warnings := TStringList.Create;
  try
    try
      if opts.SpecValue <> '' then begin
        specDir := ResolveSpecFolder(opts.SpecValue);
        spec := TDisasmSpec.Create;
        spec.LoadFromDirectory(specDir, warnings);
      end;
      if not FileExists(opts.InputFile) then begin
        raise Exception.Create('cannot read input file: ' + opts.InputFile);
      end;
      ext := LowerCase(ExtractFileExt(opts.InputFile));
      originalExt := ext;
      effectiveInput := opts.InputFile;
      if (ext = '.wav') then begin
        dtcli := TCPUdisDTcli.Create(dtcliOverride);
        if not dtcli.ConvertWAVToDAI(opts.InputFile, effectiveInput, emsg) then begin
          raise Exception.Create(emsg);
        end;
        ext := '.dai';
      end;
      LoadImageFile(effectiveInput, opts.HasStart, opts.StartAddr, image);
      targetName := CPUdisTargetName(opts.CPUModel);
      if originalExt = '.prg' then begin
        formatName := 'prg';
      end
      else if originalExt = '.sbin' then begin
        formatName := 'sbin';
      end
      else begin
        formatName := 'bin';
      end;
      options := DefaultDisasmOptions(targetName, formatName);
      if (image.DAIKind = dkBasic) then begin
        if (dtcli = nil) then begin
          dtcli := TCPUdisDTcli.Create(dtcliOverride);
        end;
        if not dtcli.DecodeBAS(effectiveInput, basText, emsg) then begin
          raise Exception.Create(emsg);
        end;
        outputText := basText;
        if (Length(outputText) > 0) and (outputText[Length(outputText)] <> #10) then begin
          outputText := outputText + LineEnding;
        end;
        targets := ExtractCallmTargets(basText);
        if (Length(targets) > 0) then begin
          cpu := CreateCPU(opts.CPUModel);
          cpuNeedsFree := True;
          AttachImage(cpu, image);
          programEnd := image.DefaultEnd;
          validationEnd := programEnd;
          if opts.HasEnd and (opts.EndAddr < validationEnd) then begin
            validationEnd := opts.EndAddr;
          end;
          ValidateEntryPoints(opts.EntryPoints, image.DefaultStart, validationEnd, image);
          sectionText := '';
          for i := 0 to High(targets) do begin
            if (targets[i] < image.DefaultStart) or (targets[i] > image.DefaultEnd) then begin
              warnings.Add(Format('CPUdis: CALLM target $%.4x is out of range for DAI BASIC program image ($%.4x..$%.4x); skipped', [targets[i], image.DefaultStart, image.DefaultEnd]));
              Continue;
            end;
            if opts.HasEnd then begin
              endAddr := opts.EndAddr;
            end
            else begin
              endAddr := programEnd;
            end;
            if (endAddr < targets[i]) then begin
              Continue;
            end;
            sectionEntries := nil;
            for entryIdx := 0 to High(opts.EntryPoints) do begin
              if (opts.EntryPoints[entryIdx] >= targets[i]) and (opts.EntryPoints[entryIdx] <= endAddr) then begin
                SetLength(sectionEntries, Length(sectionEntries) + 1);
                sectionEntries[High(sectionEntries)] := opts.EntryPoints[entryIdx];
              end;
            end;
            disText := DisassembleToText(image, cpu, targets[i], endAddr, options, spec, warnings, sectionEntries);
            if (disText <> '') then begin
              sectionText := sectionText + disText;
            end;
          end;
          if (sectionText <> '') then begin
            outputText := outputText + '; Disassembly' + LineEnding + sectionText;
          end;
        end;
        stdoutText := outputText;
      end
      else begin
        if not image.HasDefaultStart then begin
          raise Exception.Create('input format has no start address; use -a');
        end;
        startAddr := image.DefaultStart;
        if opts.HasEnd then begin
          endAddr := opts.EndAddr;
        end
        else begin
          endAddr := image.DefaultEnd;
        end;
        if (endAddr < startAddr) then begin
          raise Exception.Create(Format('end address $%.4x is before start address $%.4x', [endAddr, startAddr]));
        end;
        ValidateEntryPoints(opts.EntryPoints, startAddr, endAddr, image);
        cpu := CreateCPU(opts.CPUModel);
        cpuNeedsFree := True;
        AttachImage(cpu, image);
        stdoutText := DisassembleToText(image, cpu, startAddr, endAddr, options, spec, warnings, opts.EntryPoints);
      end;
      if (opts.OutputFile <> '') then begin
        try
          fs := TFileStream.Create(opts.OutputFile, fmCreate);
          try
            if (Length(stdoutText) > 0) then begin
              fs.WriteBuffer(stdoutText[1], Length(stdoutText));
            end;
          finally
            fs.Free;
          end;
        except
          on E: Exception do begin
            raise Exception.Create('cannot write output file: ' + opts.OutputFile + ' (' + E.Message + ')');
          end;
        end;
        stdoutText := '';
      end;
      if (warnings.Count > 0) then begin
        stderrText := warnings.Text;
      end;
      Result := 0;
    except
      on E: Exception do begin
        stdoutText := '';
        stderrText := 'CPUdis: ' + E.Message + LineEnding;
        Result := 1;
      end;
    end;
  finally
    if cpuNeedsFree then begin
      cpu.Free;
    end;
    dtcli.Free;
    spec.Free;
    warnings.Free;
    image.Free;
  end;
end;

end.
