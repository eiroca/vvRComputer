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
unit uCPUdisDTcli;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Process;

type
  ECPUdisDTcli = class(Exception);

  TCPUdisDTcli = class
  private
    FTempDir: string;
    FExecutable: string;
    procedure DeleteTempDir;
    function RunConversion(const args: array of string; out output: string): integer;
    function EnsureExecutable(out errMsg: string): boolean;
  public
    constructor Create(const aExecutableOverride: string = '');
    destructor Destroy; override;
    function ConvertWAVToDAI(const wavPath: string; out daiPath: string; out errMsg: string): boolean;
    function DecodeBAS(const daiPath: string; out basSource: string; out errMsg: string): boolean;
    property TempDir: string read FTempDir;
    property Executable: string read FExecutable;
  end;

function FindDTcliPath(const aOverride: string = ''): string;

implementation

const
  DTCLI_ENV_VAR = 'CPUDIS_DTCLI';
  {$IFDEF WINDOWS}
  DTCLI_NAME = 'DTcli.exe';
  DTCLI_ALT_NAME = 'DTcli';
  {$ELSE}
  DTCLI_NAME = 'DTcli';
  DTCLI_ALT_NAME = 'DTcli.exe';
  {$ENDIF}

function IsExecutableFile(const path: string): boolean;
begin
  Result := (path <> '') and FileExists(path);
end;

function FindInPath(const exeName: string): string;
var
  pathEnv, dir, candidate: string;
  sep: char;
  start, idx, len: integer;
begin
  Result := '';
  pathEnv := GetEnvironmentVariable('PATH');
  if (pathEnv = '') then begin
    Exit;
  end;
  {$IFDEF WINDOWS}
  sep := ';';
  {$ELSE}
  sep := ':';
  {$ENDIF}
  len := Length(pathEnv);
  start := 1;
  while (start <= len + 1) do begin
    idx := start;
    while (idx <= len) and (pathEnv[idx] <> sep) do begin
      Inc(idx);
    end;
    dir := Copy(pathEnv, start, idx - start);
    if (dir <> '') then begin
      candidate := IncludeTrailingPathDelimiter(dir) + exeName;
      if not IsExecutableFile(candidate) then begin
        {$IFDEF WINDOWS}
        candidate := candidate + '.exe';
        {$ENDIF}
      end;
      if IsExecutableFile(candidate) then begin
        Result := ExpandFileName(candidate);
        Exit;
      end;
    end;
    start := idx + 1;
  end;
end;

function FindDTcliPath(const aOverride: string): string;
var
  overridePath, exeDir, candidate, envPath: string;
begin
  Result := '';
  if (aOverride <> '') then begin
    if IsExecutableFile(aOverride) then begin
      Result := ExpandFileName(aOverride);
    end;
    Exit;
  end;
  envPath := GetEnvironmentVariable(DTCLI_ENV_VAR);
  if (envPath <> '') then begin
    if IsExecutableFile(envPath) then begin
      Result := ExpandFileName(envPath);
    end;
    Exit;
  end;
  exeDir := ExtractFilePath(ExpandFileName(ParamStr(0)));
  candidate := IncludeTrailingPathDelimiter(exeDir) + DTCLI_NAME;
  if IsExecutableFile(candidate) then begin
    Result := candidate;
    Exit;
  end;
  candidate := IncludeTrailingPathDelimiter(exeDir) + DTCLI_ALT_NAME;
  if IsExecutableFile(candidate) then begin
    Result := candidate;
    Exit;
  end;
  overridePath := FindInPath(DTCLI_NAME);
  if (overridePath <> '') then begin
    Result := overridePath;
    Exit;
  end;
  Result := FindInPath(DTCLI_ALT_NAME);
end;

procedure DeleteDirectoryTree(const dir: string);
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
            DeleteDirectoryTree(path);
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

procedure AppendChunk(const buf: array of byte; const n: integer; var output: string);
var
  chunk: string;
begin
  if (n <= 0) then begin
    Exit;
  end;
  SetLength(chunk, n);
  Move(buf[0], chunk[1], n);
  output := output + chunk;
end;

{ TCPUdisDTcli }

constructor TCPUdisDTcli.Create(const aExecutableOverride: string);
var
  baseDir, candidate: string;
  counter: integer;
begin
  inherited Create;
  FTempDir := '';
  FExecutable := FindDTcliPath(aExecutableOverride);
  baseDir := IncludeTrailingPathDelimiter(GetTempDir) + 'cpudis_' + IntToStr(GetProcessID);
  counter := 0;
  while (counter < 10000) do begin
    candidate := baseDir + '_' + IntToStr(counter);
    Inc(counter);
    if DirectoryExists(candidate) then begin
      Continue;
    end;
    if CreateDir(candidate) then begin
      FTempDir := candidate;
      Break;
    end;
  end;
  if (FTempDir = '') then begin
    raise ECPUdisDTcli.Create('unable to create temporary directory');
  end;
end;

destructor TCPUdisDTcli.Destroy;
begin
  DeleteTempDir;
  inherited Destroy;
end;

procedure TCPUdisDTcli.DeleteTempDir;
begin
  if (FTempDir <> '') then begin
    DeleteDirectoryTree(FTempDir);
    FTempDir := '';
  end;
end;

function TCPUdisDTcli.EnsureExecutable(out errMsg: string): boolean;
begin
  if (FExecutable = '') then begin
    errMsg := 'DTcli executable not found';
    Result := False;
  end
  else begin
    errMsg := '';
    Result := True;
  end;
end;

function TCPUdisDTcli.RunConversion(const args: array of string; out output: string): integer;
var
  proc: TProcess;
  i, n: integer;
  buf: array[0..1023] of byte;
begin
  output := '';
  Result := -1;
  proc := TProcess.Create(nil);
  try
    proc.Executable := FExecutable;
    for i := Low(args) to High(args) do begin
      proc.Parameters.Add(args[i]);
    end;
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
      while (proc.Output.NumBytesAvailable > 0) do begin
        n := proc.Output.Read(buf, SizeOf(buf));
        AppendChunk(buf, n, output);
      end;
      if not proc.Running then begin
        Break;
      end;
      Sleep(10);
    until False;
    while (proc.Output.NumBytesAvailable > 0) do begin
      n := proc.Output.Read(buf, SizeOf(buf));
      AppendChunk(buf, n, output);
    end;
    if (proc.Running) then begin
      proc.WaitOnExit;
    end;
    if (proc.ExitStatus >= 0) then begin
      Result := proc.ExitStatus;
    end;
  finally
    proc.Free;
  end;
end;

function TCPUdisDTcli.ConvertWAVToDAI(const wavPath: string; out daiPath: string; out errMsg: string): boolean;
var
  outPath, output: string;
  rc: integer;
  args: array of string;
begin
  Result := False;
  daiPath := '';
  if not EnsureExecutable(errMsg) then begin
    Exit;
  end;
  if not FileExists(wavPath) then begin
    errMsg := 'cannot read input file: ' + wavPath;
    Exit;
  end;
  outPath := IncludeTrailingPathDelimiter(FTempDir) + 'converted.dai';
  DeleteFile(outPath);
  SetLength(args, 4);
  args[0] := '--convert-file=BIN';
  args[1] := ExpandFileName(wavPath);
  args[2] := '-o';
  args[3] := outPath;
  rc := RunConversion(args, output);
  if (rc <> 0) or not FileExists(outPath) then begin
    if (Trim(output) <> '') then begin
      errMsg := 'DTcli WAV conversion failed: ' + Trim(output);
    end
    else begin
      errMsg := Format('DTcli WAV conversion failed (exit code %d)', [rc]);
    end;
    DeleteFile(outPath);
    Exit;
  end;
  daiPath := outPath;
  errMsg := '';
  Result := True;
end;

function TCPUdisDTcli.DecodeBAS(const daiPath: string; out basSource: string; out errMsg: string): boolean;
var
  outPath, output, content: string;
  rc: integer;
  args: array of string;
  fs: TFileStream;
  len: int64;
begin
  Result := False;
  basSource := '';
  if not EnsureExecutable(errMsg) then begin
    Exit;
  end;
  if not FileExists(daiPath) then begin
    errMsg := 'cannot read input file: ' + daiPath;
    Exit;
  end;
  outPath := IncludeTrailingPathDelimiter(FTempDir) + 'decoded.bas';
  DeleteFile(outPath);
  SetLength(args, 4);
  args[0] := '--convert-file=BAS';
  args[1] := ExpandFileName(daiPath);
  args[2] := '-o';
  args[3] := outPath;
  rc := RunConversion(args, output);
  if (rc <> 0) or not FileExists(outPath) then begin
    if (Trim(output) <> '') then begin
      errMsg := 'DTcli BASIC conversion failed: ' + Trim(output);
    end
    else begin
      errMsg := Format('DTcli BASIC conversion failed (exit code %d)', [rc]);
    end;
    DeleteFile(outPath);
    Exit;
  end;
  content := '';
  try
    fs := TFileStream.Create(outPath, fmOpenRead or fmShareDenyNone);
    try
      len := fs.Size;
      SetLength(content, len);
      if (len > 0) then begin
        fs.ReadBuffer(content[1], len);
      end;
    finally
      fs.Free;
    end;
  except
    on E: Exception do begin
      errMsg := 'unable to read decoded BASIC file: ' + E.Message;
      Exit;
    end;
  end;
  basSource := content;
  errMsg := '';
  Result := True;
end;

end.
