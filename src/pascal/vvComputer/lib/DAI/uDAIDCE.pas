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
unit uDAIDCE;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  Classes,
  SysUtils,
  uDevice,
  uCPU;

const
  DU_DCE_DAI: DeviceSubType = 0;

  DCESubTypeName: array[0..0] of string = ('DAI DCE');

type
  { TDAIDCEBase }

{
  TDAIDCEBase - generic DAI DCE 8255 PIO device.

  Implements the common 8255-compatible port model mapped on $FE00-$FEFF:
    $FE00/$FE01/$FE02/$FE03 : Port A, Port B, Port C and control/BSR register
                              (mirrored across $FE00-$FEFF; $FE3E aliases Port C).
  Port A/B/C latches, direction bits, BSR control writes and the external
  input/answer latches are handled here. Subclasses implement the attached
  card protocol through the Handle* hooks.
}
  TDAIDCEBase = class(TDevice)
  protected
    FControl: byte;
    FPortA: byte;
    FPortB: byte;
    FPortC: byte;
    FDataA: byte;
    FDataB: byte;
    FAnswer: byte;
    procedure ResetPorts;
    procedure HandlePortBWrite; virtual;
    procedure HandlePortCWrite; virtual;
    procedure HandlePortCRead(const aValue: byte); virtual;
    procedure HandleControlWrite(const aValue: byte); virtual;
    function SignalReset(const p1, p2: SignalValue): SignalValue; override;
  public
    constructor Create(aHub: TDeviceHub = nil);
    destructor Destroy; override;
    procedure DoTask; override;
    procedure Reset; virtual;
    function readIO(const address: iSize16): iSize8; virtual;
    procedure writeIO(const address: iSize16; const val: iSize8); virtual;
  end;

  { TDAIDCESDDOS }

{
  TDAIDCESDDOS - Arduino DCE/SD-card interface emulated on the 8255 PIO at $FE00-$FEFF.

  8255 registers selected by address bit 1..0 (mirrored across $FE00-$FEFF):
    $FE00/$FE01/$FE02/$FE03 : Port A (DATA), Port B (DATA), Port C (ORDER/ANSWER),
                              control/mode/BSR register; $FE3E aliases Port C.
  Normal mode uses control $8A: PA out (DAI -> Arduino), PB in (Arduino -> DAI),
  PC low out = ORDER, PC high in = ANSWER.
  Arduino bootstrap is triggered by control $98: DataA/DataB roles swap, the
  Arduino waits PB0, drives ANSWER1, then transfers 4 bytes (CALL/RET) using
  PC2/PC7 handshake. Afterwards normal SD-DOS protocol is active.
  Implemented SD-DOS commands: DIR(1), DELETE(2), SAVE(3), LOAD(4), INDXAUTO(5),
  COPY(6), RENAME(7), ABOUT(9); file bytes/messages use the ORDER0/ANSWER0
  handshake and FINLIGNE/ENVOIMESSAGE answer bits.
  SDRoot is a host folder mapped as the SD card root; lookups are
  case-insensitive, file names get .BAS/.BIN/.TAB/.BAD from the DAI type byte.
}
  TDCEState = (
    dceBootWaitPB0,
    dceBootWaitPC2High,
    dceBootWaitPC2Low,
    dceBootWaitEnd,
    dceBootWaitPC5High,
    dceIdle,
    dceCmdWaitOrder1,
    dceNameReceive,
    dceNameWaitOrder0,
    dceParamReceive,
    dceParamWaitOrder0,
    dceSave,
    dceLoadWaitAck,
    dceLoadWaitOrderLow,
    dceLineWaitStart,
    dceLineWaitAck,
    dceLineWaitOrderLow,
    dceLineWaitRead,
    dceDirWaitEndRead,
    dceCmdLineDone,
    dceErrorHold
    );

  TDCEPayload = (dcePayloadCommand, dcePayloadDir);

  TDAIDCESDDOS = class(TDAIDCEBase)
  private
    FSDRoot: string;
    FArduinoState: TDCEState;
    FBootIndex: integer;
    FPendingCommand: integer;
    FIndex: integer;
    FNameFileType: byte;
    FNameLong: integer;
    FNameCounter: integer;
    FNameBuffer: string;
    FNameFinal: string;
    FParamBuffer: string;
    FFileStream: TFileStream;
    FLines: TStringList;
    FLineKind: TDCEPayload;
    FLineIndex: integer;
    FLinePos: integer;
    FCommandCount: int64;
    procedure SetSDRoot(const aValue: string);
    procedure ClearFileStream;
    function NormalizeRelative(const aName: string): string;
    function RootDirPath: string;
    function FindExistingPath(const aName: string): string;
    function MapNewPath(const aName: string): string;
    function ReadIndexFile(const aName: string; const aCreate: boolean): integer;
    procedure WriteIndexFile(const aName: string; const aIndex: integer);
    function ExtensionForType(const aFileType: byte): string;
    procedure FinalizeName;
    procedure OpenSaveFile;
    procedure OpenLoadFile;
    procedure SendNextLoadByte;
    procedure FinishSave;
    procedure FinishLoad;
    procedure BuildDirLines;
    procedure BuildAboutLines;
    function DoDelete(const aParam: string): string;
    function DoCopy(const aParam: string): string;
    function DoRename(const aParam: string): string;
    function DoManageAutoIndex(const aParam: string): string;
    procedure ExecutePendingCommand;
    procedure StartLineByte;
    procedure StartCommand(const aCmd: integer);
  protected
    procedure HandlePortBWrite; override;
    procedure HandlePortCWrite; override;
    procedure HandlePortCRead(const aValue: byte); override;
    procedure HandleControlWrite(const aValue: byte); override;
  public
    constructor Create(aHub: TDeviceHub = nil; const aSDRoot: string = '');
    destructor Destroy; override;
    procedure Reset; override;
    property SDRoot: string read FSDRoot write SetSDRoot;
    property CommandCount: int64 read FCommandCount;
  end;

implementation

{ TDAIDCEBase }

constructor TDAIDCEBase.Create(aHub: TDeviceHub = nil);
begin
  inherited Create;
  FreeOnTerminate := False;
  devDef.conf.devID := DU_DCE;
  devDef.conf.devSubType := DU_DCE_DAI;
  devDef.conf.vendor := EIROCA;
  ResetPorts;
  if (aHub <> nil) then begin
    devNum := aHub.AddDevice(Self);
  end;
end;

destructor TDAIDCEBase.Destroy;
begin
  Terminate;
  if Suspended then begin
    Start;
  end;
  inherited Destroy;
end;

procedure TDAIDCEBase.DoTask;
begin
  Sleep(10);
end;

function TDAIDCEBase.SignalReset(const p1, p2: SignalValue): SignalValue;
begin
  Reset;
  Result := inherited SignalReset(p1, p2);
end;

procedure TDAIDCEBase.ResetPorts;
begin
  FControl := $8A;
  FPortA := 0;
  FPortB := 0;
  FPortC := 0;
  FDataA := 0;
  FDataB := 0;
  FAnswer := 0;
end;

procedure TDAIDCEBase.Reset;
begin
  ResetPorts;
end;

procedure TDAIDCEBase.HandlePortBWrite;
begin
end;

procedure TDAIDCEBase.HandlePortCWrite;
begin
end;

procedure TDAIDCEBase.HandlePortCRead(const aValue: byte);
begin
end;

procedure TDAIDCEBase.HandleControlWrite(const aValue: byte);
begin
end;

function TDAIDCEBase.readIO(const address: iSize16): iSize8;
var
  reg: integer;
  low, high: byte;
begin
  Result := 0;
  reg := address and 3;
  case reg of
    0: begin
      if ((FControl and $10) <> 0) then begin
        Result := FDataA;
      end
      else begin
        Result := FPortA;
      end;
    end;
    1: begin
      if ((FControl and $02) <> 0) then begin
        Result := FDataB;
      end
      else begin
        Result := FPortB;
      end;
    end;
    2: begin
      if ((FControl and $01) = 0) then begin
        low := FPortC and $0F;
      end
      else begin
        low := 0;
      end;
      if ((FControl and $08) <> 0) then begin
        high := (FAnswer and $0F) shl 4;
      end
      else begin
        high := FPortC and $F0;
      end;
      Result := low or high;
      HandlePortCRead(Result);
    end;
    3: begin
      Result := FControl;
    end;
  end;
end;

procedure TDAIDCEBase.writeIO(const address: iSize16; const val: iSize8);
var
  reg, bitNum: integer;
  v: byte;
begin
  reg := address and 3;
  v := byte(val);
  case reg of
    0: begin
      FPortA := v;
    end;
    1: begin
      FPortB := v;
      HandlePortBWrite;
    end;
    2: begin
      FPortC := v;
      HandlePortCWrite;
    end;
    3: begin
      if ((v and $80) <> 0) then begin
        FControl := v;
        HandleControlWrite(v);
      end
      else begin
        bitNum := (v shr 1) and 7;
        if ((v and $01) <> 0) then begin
          FPortC := FPortC or (1 shl bitNum);
        end
        else begin
          FPortC := FPortC and not (1 shl bitNum);
        end;
        HandlePortCWrite;
      end;
    end;
  end;
end;

{ TDAIDCESDDOS }

const
  DCE_BOOT_INSTR: array[0..3] of byte = (205, 0, 240, 201);

function DCEParseInt(const aText: string): integer;
var
  i, sign: integer;
  v: int64;
  hasDigit: boolean;
begin
  i := 1;
  sign := 1;
  v := 0;
  hasDigit := False;
  while (i <= Length(aText)) and (aText[i] = ' ') do begin
    Inc(i);
  end;
  if (i <= Length(aText)) then begin
    if (aText[i] = '-') then begin
      sign := -1;
      Inc(i);
    end
    else if (aText[i] = '+') then begin
      Inc(i);
    end;
  end;
  while (i <= Length(aText)) and (aText[i] >= '0') and (aText[i] <= '9') do begin
    hasDigit := True;
    v := v * 10 + Ord(aText[i]) - Ord('0');
    if v > MaxInt then begin
      v := MaxInt;
    end;
    Inc(i);
  end;
  if not hasDigit then begin
    Result := 0;
  end
  else begin
    Result := integer(sign * v);
  end;
end;

constructor TDAIDCESDDOS.Create(aHub: TDeviceHub = nil; const aSDRoot: string = '');
begin
  inherited Create(aHub);
  FSDRoot := aSDRoot;
  FLines := TStringList.Create;
  Reset;
end;

destructor TDAIDCESDDOS.Destroy;
begin
  ClearFileStream;
  FreeAndNil(FLines);
  inherited Destroy;
end;

procedure TDAIDCESDDOS.SetSDRoot(const aValue: string);
begin
  FSDRoot := aValue;
end;

procedure TDAIDCESDDOS.ClearFileStream;
begin
  FreeAndNil(FFileStream);
end;

procedure TDAIDCESDDOS.Reset;
begin
  inherited Reset;
  ClearFileStream;
  FLines.Clear;
  FArduinoState := dceIdle;
  FBootIndex := 0;
  FPendingCommand := 0;
  FIndex := 0;
  FNameFileType := 0;
  FNameLong := 0;
  FNameCounter := 0;
  FNameBuffer := '';
  FNameFinal := '';
  FParamBuffer := '';
  FLineKind := dcePayloadCommand;
  FLineIndex := 0;
  FLinePos := 0;
  FCommandCount := 0;
end;

function TDAIDCESDDOS.RootDirPath: string;
begin
  if (FSDRoot = '') then begin
    Result := '';
  end
  else begin
    Result := IncludeTrailingPathDelimiter(FSDRoot);
  end;
end;

function TDAIDCESDDOS.NormalizeRelative(const aName: string): string;
var
  s, part: string;
  i: integer;
begin
  Result := '';
  s := StringReplace(aName, '/', PathDelim, [rfReplaceAll]);
  while s <> '' do begin
    i := Pos(PathDelim, s);
    if (i = 0) then begin
      part := s;
      s := '';
    end
    else begin
      part := Copy(s, 1, i - 1);
      s := Copy(s, i + 1, MaxInt);
    end;
    if (part <> '') then begin
      if (part = '.') or (part = '..') then begin
        Result := '';
        Exit;
      end;
      if (Result <> '') then begin
        Result := Result + PathDelim;
      end;
      Result := Result + part;
    end;
  end;
end;

function TDAIDCESDDOS.FindExistingPath(const aName: string): string;
var
  rel, full, dir, base: string;
  sr: TSearchRec;
begin
  Result := '';
  if (FSDRoot = '') or not DirectoryExists(FSDRoot) then begin
    Exit;
  end;
  rel := NormalizeRelative(aName);
  if (rel = '') then begin
    Exit;
  end;
  full := RootDirPath + rel;
  if FileExists(full) or DirectoryExists(full) then begin
    Result := full;
    Exit;
  end;
  dir := ExtractFileDir(full);
  base := ExtractFileName(full);
  if (dir = '') or not DirectoryExists(dir) then begin
    Exit;
  end;
  if (FindFirst(IncludeTrailingPathDelimiter(dir) + '*', faAnyFile, sr) = 0) then begin
    try
      repeat
        if (sr.Name <> '.') and (sr.Name <> '..') and SameText(sr.Name, base) then begin
          Result := IncludeTrailingPathDelimiter(dir) + sr.Name;
          Break;
        end;
      until FindNext(sr) <> 0;
    finally
      FindClose(sr);
    end;
  end;
end;

function TDAIDCESDDOS.MapNewPath(const aName: string): string;
var
  rel, full: string;
begin
  Result := '';
  if (FSDRoot = '') or not DirectoryExists(FSDRoot) then begin
    Exit;
  end;
  rel := NormalizeRelative(aName);
  if (rel = '') then begin
    Exit;
  end;
  full := RootDirPath + rel;
  if not DirectoryExists(ExtractFileDir(full)) then begin
    Exit;
  end;
  Result := full;
end;

function TDAIDCESDDOS.ReadIndexFile(const aName: string; const aCreate: boolean): integer;
var
  path: string;
  fs: TFileStream;
begin
  Result := 0;
  if (FSDRoot = '') then begin
    Exit;
  end;
  path := FindExistingPath(aName);
  if (path <> '') and FileExists(path) then begin
    try
      fs := TFileStream.Create(path, fmOpenRead or fmShareDenyNone);
      try
        if fs.Size > 0 then begin
          Result := fs.ReadByte;
        end;
      finally
        fs.Free;
      end;
    except
      Result := 0;
    end;
  end
  else if aCreate then begin
    path := MapNewPath(aName);
    if (path <> '') then begin
      try
        fs := TFileStream.Create(path, fmCreate);
        try
          fs.WriteByte(0);
        finally
          fs.Free;
        end;
      except
        Result := 0;
      end;
    end;
  end;
end;

procedure TDAIDCESDDOS.WriteIndexFile(const aName: string; const aIndex: integer);
var
  path: string;
  fs: TFileStream;
begin
  if (FSDRoot = '') then begin
    Exit;
  end;
  path := FindExistingPath(aName);
  if (path = '') then begin
    path := MapNewPath(aName);
  end;
  if (path = '') then begin
    Exit;
  end;
  try
    fs := TFileStream.Create(path, fmCreate);
    try
      fs.WriteByte(byte(aIndex));
    finally
      fs.Free;
    end;
  except
    ;
  end;
end;

function TDAIDCESDDOS.ExtensionForType(const aFileType: byte): string;
begin
  case aFileType of
    48: begin
      Result := '.BAS';
    end;
    49: begin
      Result := '.BIN';
    end;
    50: begin
      Result := '.TAB';
    end;
    else begin
      Result := '.BAD';
    end;
  end;
end;

procedure TDAIDCESDDOS.FinalizeName;
var
  idxName: string;
begin
  if (FNameBuffer = '') then begin
    if (FPendingCommand = 3) then begin
      idxName := 'INDXSAVE';
    end
    else begin
      idxName := 'INDXLOAD';
    end;
    FIndex := ReadIndexFile(idxName, False);
    FNameBuffer := 'AUTO' + IntToStr(FIndex);
    Inc(FIndex);
  end;
  FNameFinal := FNameBuffer + ExtensionForType(FNameFileType);
end;

procedure TDAIDCESDDOS.OpenSaveFile;
var
  path: string;
begin
  ClearFileStream;
  if (FSDRoot = '') then begin
    Exit;
  end;
  path := FindExistingPath(FNameFinal);
  if (path = '') then begin
    path := MapNewPath(FNameFinal);
  end;
  if (path = '') or DirectoryExists(path) then begin
    Exit;
  end;
  try
    FFileStream := TFileStream.Create(path, fmCreate);
  except
    FFileStream := nil;
  end;
end;

procedure TDAIDCESDDOS.OpenLoadFile;
var
  path: string;
begin
  ClearFileStream;
  if (FSDRoot = '') then begin
    Exit;
  end;
  path := FindExistingPath(FNameFinal);
  if (path = '') or not FileExists(path) then begin
    // Also accept host DAI tape files that keep their own extension, e.g.
    // "helloworld" or "helloworld.dai" -> helloworld.dai (case-insensitive).
    path := FindExistingPath(FNameBuffer);
  end;
  if (path = '') or not FileExists(path) then begin
    path := FindExistingPath(FNameBuffer + '.DAI');
  end;
  if (path = '') or not FileExists(path) then begin
    Exit;
  end;
  try
    FFileStream := TFileStream.Create(path, fmOpenRead or fmShareDenyNone);
  except
    FFileStream := nil;
  end;
end;

procedure TDAIDCESDDOS.FinishLoad;
begin
  ClearFileStream;
  if (FIndex > 0) then begin
    WriteIndexFile('INDXLOAD', FIndex);
  end;
  FAnswer := 0;
  FDataB := 0;
  FArduinoState := dceIdle;
end;

procedure TDAIDCESDDOS.FinishSave;
begin
  ClearFileStream;
  if (FIndex > 0) then begin
    WriteIndexFile('INDXSAVE', FIndex);
  end;
  FAnswer := 0;
  FDataB := 0;
  FArduinoState := dceIdle;
end;

procedure TDAIDCESDDOS.SendNextLoadByte;
begin
  if (FFileStream <> nil) and (FFileStream.Position < FFileStream.Size) then begin
    FDataB := FFileStream.ReadByte;
    FAnswer := (FAnswer and not $01) or $01;
    FArduinoState := dceLoadWaitAck;
  end
  else begin
    FinishLoad;
  end;
end;

procedure TDAIDCESDDOS.BuildAboutLines;
begin
  FLines.Clear;
  FLines.Add(' ');
  FLines.Add('SD-DOS for DAI 1.5');
  FLines.Add('By Pierre Durant - 2019 - 2020');
  FLines.Add('(https://www.facebook.com/groups/431058947356275/)');
  FLines.Add(' ');
  FLines.Add('TESTMEM program By Bruno Vivien');
  FLines.Add('(//bruno.vivien.pagesperso-orange.fr/DAI/index.htm)');
  FLines.Add(' ');
end;

procedure TDAIDCESDDOS.BuildDirLines;
var
  sl: TStringList;
  sr: TSearchRec;
  line: string;
  i: integer;
begin
  FLines.Clear;
  FLines.Add(' ');
  if (FSDRoot = '') or not DirectoryExists(FSDRoot) then begin
    FLines.Add('Directory don''t exist !');
    Exit;
  end;
  sl := TStringList.Create;
  try
    sl.Sorted := True;
    sl.CaseSensitive := False;
    if (FindFirst(RootDirPath + '*', faAnyFile, sr) = 0) then begin
      try
        repeat
          if (sr.Name <> '.') and (sr.Name <> '..') and (sr.Name <> '') and (sr.Name[1] <> '.') then begin
            if ((sr.Attr and faDirectory) <> 0) then begin
              line := sr.Name + '/  DIR';
            end
            else begin
              line := sr.Name + '  ' + IntToStr(sr.Size);
            end;
            sl.Add(line);
          end;
        until FindNext(sr) <> 0;
      finally
        FindClose(sr);
      end;
    end;
    for i := 0 to sl.Count - 1 do begin
      FLines.Add(sl[i]);
    end;
  finally
    sl.Free;
  end;
end;

function TDAIDCESDDOS.DoDelete(const aParam: string): string;
var
  path: string;
begin
  if (aParam = '') then begin
    Result := 'ERROR, missing parameter';
    Exit;
  end;
  path := FindExistingPath(aParam);
  if (path <> '') and FileExists(path) and DeleteFile(path) then begin
    Result := 'OK, file deleted';
  end
  else begin
    Result := 'ERROR, no file deleted';
  end;
end;

function TDAIDCESDDOS.DoCopy(const aParam: string): string;
var
  sep: integer;
  p1, p2, src, dst: string;
  sfs, dfs: TFileStream;
  buf: array[0..4095] of byte;
  n: integer;
begin
  sep := Pos('>', aParam);
  p1 := aParam;
  p2 := '';
  if (sep > 0) then begin
    p1 := Copy(aParam, 1, sep - 1);
    p2 := Copy(aParam, sep + 1, MaxInt);
  end;
  if (p1 = '') or (p2 = '') then begin
    Result := 'ERROR, missing parameter(s)';
    Exit;
  end;
  src := FindExistingPath(p1);
  if (src = '') or not FileExists(src) then begin
    Result := 'ERROR: opening source file failed';
    Exit;
  end;
  if (FindExistingPath(p2) <> '') then begin
    Result := 'ERROR: a file with the same name already exist';
    Exit;
  end;
  dst := MapNewPath(p2);
  if (dst = '') then begin
    Result := 'ERROR: opening copy file for write failed';
    Exit;
  end;
  try
    sfs := TFileStream.Create(src, fmOpenRead or fmShareDenyNone);
    try
      dfs := TFileStream.Create(dst, fmCreate);
      try
        repeat
          n := sfs.Read(buf, SizeOf(buf));
          if (n > 0) then begin
            dfs.WriteBuffer(buf, n);
          end;
        until n <= 0;
      finally
        dfs.Free;
      end;
    finally
      sfs.Free;
    end;
    Result := 'OK, file copied !';
  except
    Result := 'ERROR: opening copy file for write failed';
  end;
end;

function TDAIDCESDDOS.DoRename(const aParam: string): string;
var
  sep: integer;
  p1, p2, src, dst: string;
begin
  sep := Pos('>', aParam);
  p1 := aParam;
  p2 := '';
  if (sep > 0) then begin
    p1 := Copy(aParam, 1, sep - 1);
    p2 := Copy(aParam, sep + 1, MaxInt);
  end;
  if (p1 = '') or (p2 = '') then begin
    Result := 'ERROR, missing parameter(s)';
    Exit;
  end;
  src := FindExistingPath(p1);
  if (src = '') or not FileExists(src) then begin
    Result := 'ERROR, no source file with such name';
    Exit;
  end;
  if (FindExistingPath(p2) <> '') then begin
    Result := 'ERROR: a destination file with such name already exist';
    Exit;
  end;
  dst := MapNewPath(p2);
  if (dst = '') then begin
    Result := 'ERROR: rename failed';
    Exit;
  end;
  if RenameFile(src, dst) then begin
    Result := 'OK, file renamed !';
  end
  else begin
    Result := 'ERROR: rename failed';
  end;
end;

function TDAIDCESDDOS.DoManageAutoIndex(const aParam: string): string;
var
  sep, idx, newIdx: integer;
  p1, p2, fileName, messageName: string;
begin
  sep := Pos('>', aParam);
  p1 := aParam;
  p2 := '';
  if (sep > 0) then begin
    p1 := Copy(aParam, 1, sep - 1);
    p2 := Copy(aParam, sep + 1, MaxInt);
  end;
  fileName := '';
  messageName := 'ERROR';
  if (p1 = 'L') then begin
    fileName := 'INDXLOAD';
    messageName := 'LOAD';
  end
  else if (p1 = 'S') then begin
    fileName := 'INDXSAVE';
    messageName := 'SAVE';
  end;
  if (messageName <> 'ERROR') then begin
    idx := ReadIndexFile(fileName, True);
    Result := 'INDEX for AUTO ' + messageName + ': ' + IntToStr(idx);
    if (p2 <> '') then begin
      newIdx := DCEParseInt(p2);
      if (newIdx > 0) or ((newIdx = 0) and (p2 = '0')) then begin
        WriteIndexFile(fileName, newIdx);
        Result := 'Index for AUTO ' + messageName + ' : ' + IntToStr(idx) + ' => ' + IntToStr(newIdx);
      end
      else begin
        Result := 'ERROR: second Parameter NOT numerical';
      end;
    end;
  end
  else begin
    Result := 'ERROR: parameter(s) not correct !';
  end;
end;

procedure TDAIDCESDDOS.ExecutePendingCommand;
begin
  FLines.Clear;
  case FPendingCommand of
    2: begin
      FLines.Add(DoDelete(FParamBuffer));
    end;
    5: begin
      FLines.Add(DoManageAutoIndex(FParamBuffer));
    end;
    6: begin
      FLines.Add(DoCopy(FParamBuffer));
    end;
    7: begin
      FLines.Add(DoRename(FParamBuffer));
    end;
  end;
  if (FLines.Count = 0) then begin
    FLines.Add('');
  end;
  FLineKind := dcePayloadCommand;
  FLineIndex := 0;
  FLinePos := 0;
  FAnswer := $04;
  StartLineByte;
end;

procedure TDAIDCESDDOS.StartLineByte;
var
  line: string;
begin
  if (FLineIndex < 0) or (FLineIndex >= FLines.Count) then begin
    Exit;
  end;
  line := FLines[FLineIndex];
  if (FLinePos < Length(line)) then begin
    FDataB := byte(line[FLinePos + 1]);
  end
  else begin
    FDataB := 0;
  end;
  Inc(FLinePos);
  FAnswer := FAnswer or $01;
  FArduinoState := dceLineWaitAck;
end;

procedure TDAIDCESDDOS.StartCommand(const aCmd: integer);
begin
  Inc(FCommandCount);
  FPendingCommand := aCmd;
  FIndex := 0;
  FLineIndex := 0;
  FLinePos := 0;
  case aCmd of
    2, 3, 4, 5, 6, 7: begin
      FAnswer := $01;
      FArduinoState := dceCmdWaitOrder1;
    end;
    1, 9: begin
      FAnswer := $01;
      FLineKind := dcePayloadDir;
      if (aCmd = 1) then begin
        BuildDirLines;
      end
      else begin
        BuildAboutLines;
      end;
      FArduinoState := dceLineWaitStart;
    end;
  end;
end;

procedure TDAIDCESDDOS.HandlePortBWrite;
begin
  if (FArduinoState = dceBootWaitPB0) and ((FPortB and $01) <> 0) then begin
    FAnswer := FAnswer or $02;
    FBootIndex := 0;
    FArduinoState := dceBootWaitPC2High;
  end;
end;

procedure TDAIDCESDDOS.HandlePortCWrite;
var
  order: integer;
begin
  order := FPortC and $0F;
  case FArduinoState of
    dceBootWaitPC2High: begin
      if ((order and $04) <> 0) then begin
        FDataA := DCE_BOOT_INSTR[FBootIndex];
        FAnswer := FAnswer or $08;
        FArduinoState := dceBootWaitPC2Low;
      end;
    end;
    dceBootWaitPC2Low: begin
      if ((order and $04) = 0) then begin
        FAnswer := FAnswer and not $08;
        Inc(FBootIndex);
        if (FBootIndex >= 4) then begin
          FAnswer := FAnswer and not $02;
          FArduinoState := dceBootWaitEnd;
        end
        else begin
          FArduinoState := dceBootWaitPC2High;
        end;
      end;
    end;
    dceBootWaitEnd: begin
      FDataA := 0;
      FAnswer := FAnswer or $02;
      FArduinoState := dceBootWaitPC5High;
    end;
    dceIdle: begin
      if (order = 1) or (order = 2) or (order = 3) or (order = 4) or (order = 5) or (order = 6) or (order = 7) or (order = 9) then begin
        StartCommand(order);
      end;
    end;
    dceCmdWaitOrder1: begin
      if (order = 1) then begin
        FAnswer := 0;
        if (FPendingCommand = 3) or (FPendingCommand = 4) then begin
          FNameFileType := 0;
          FNameLong := 0;
          FNameCounter := 0;
          FNameBuffer := '';
          FNameFinal := '';
          FArduinoState := dceNameReceive;
        end
        else begin
          FParamBuffer := '';
          FArduinoState := dceParamReceive;
        end;
      end;
    end;
    dceNameReceive: begin
      if (order = 14) then begin
        FAnswer := FAnswer and not $01;
        FinalizeName;
        FAnswer := FAnswer or $02;
        FArduinoState := dceNameWaitOrder0;
      end
      else if ((order and $01) <> 0) then begin
        if ((FAnswer and $01) = 0) then begin
          case FNameCounter of
            0: begin
              FNameFileType := FPortA;
            end;
            2: begin
              FNameLong := FPortA;
            end;
            else begin
              if (FNameCounter > 3) and (FNameCounter <= (3 + FNameLong)) then begin
                FNameBuffer := FNameBuffer + chr(FPortA);
              end;
            end;
          end;
          Inc(FNameCounter);
          FAnswer := FAnswer or $01;
        end;
      end
      else begin
        FAnswer := FAnswer and not $01;
      end;
    end;
    dceNameWaitOrder0: begin
      if (order = 0) then begin
        FAnswer := 0;
        if (FPendingCommand = 3) then begin
          OpenSaveFile;
          FArduinoState := dceSave;
        end
        else begin
          OpenLoadFile;
          if (FFileStream = nil) then begin
            // Keep LERROR asserted until the firmware starts a new command.
            FAnswer := $09;
            FArduinoState := dceErrorHold;
          end
          else begin
            SendNextLoadByte;
          end;
        end;
      end;
    end;
    dceParamReceive: begin
      if (order = 14) then begin
        FAnswer := FAnswer and not $01;
        FAnswer := FAnswer or $02;
        FArduinoState := dceParamWaitOrder0;
      end
      else if ((order and $01) <> 0) then begin
        if ((FAnswer and $01) = 0) then begin
          FParamBuffer := FParamBuffer + chr(FPortA);
          FAnswer := FAnswer or $01;
        end;
      end
      else begin
        FAnswer := FAnswer and not $01;
      end;
    end;
    dceParamWaitOrder0: begin
      if (order = 0) then begin
        FAnswer := 0;
        ExecutePendingCommand;
      end;
    end;
    dceSave: begin
      if (order = 14) then begin
        FinishSave;
      end
      else if ((order and $01) <> 0) then begin
        if ((FAnswer and $01) = 0) then begin
          if (FFileStream <> nil) then begin
            FFileStream.WriteByte(FPortA);
          end;
          FAnswer := FAnswer or $01;
        end;
      end
      else begin
        FAnswer := FAnswer and not $01;
      end;
    end;
    dceLoadWaitAck: begin
      if ((order and $01) <> 0) then begin
        FAnswer := FAnswer and not $01;
        FArduinoState := dceLoadWaitOrderLow;
      end;
    end;
    dceLoadWaitOrderLow: begin
      if ((order and $01) = 0) then begin
        SendNextLoadByte;
      end;
    end;
    dceLineWaitStart: begin
      if ((order and $01) = 0) then begin
        FLineIndex := 0;
        FLinePos := 0;
        StartLineByte;
      end;
    end;
    dceLineWaitAck: begin
      if ((order and $01) <> 0) then begin
        FAnswer := FAnswer and not $01;
        FArduinoState := dceLineWaitOrderLow;
      end;
    end;
    dceLineWaitOrderLow: begin
      if ((order and $01) = 0) then begin
        if (FLineIndex >= 0) and (FLineIndex < FLines.Count) then begin
          if (FLinePos <= Length(FLines[FLineIndex])) then begin
            if (FLinePos < Length(FLines[FLineIndex])) then begin
              FDataB := byte(FLines[FLineIndex][FLinePos + 1]);
            end
            else begin
              FDataB := 0;
            end;
            Inc(FLinePos);
            FAnswer := FAnswer or $01;
            FArduinoState := dceLineWaitAck;
          end
          else begin
            FAnswer := FAnswer or $02;
            if (FLineKind = dcePayloadDir) and (FLineIndex >= (FLines.Count - 1)) then begin
              FAnswer := FAnswer or $04;
            end;
            FArduinoState := dceLineWaitRead;
          end;
        end
        else begin
          FArduinoState := dceIdle;
        end;
      end;
    end;
    dceCmdLineDone: begin
      if ((order and $01) = 0) then begin
        FAnswer := 0;
        FDataB := 0;
        FArduinoState := dceIdle;
      end;
    end;
    dceErrorHold: begin
      if (order = 0) then begin
        FAnswer := 0;
        FDataB := 0;
        FArduinoState := dceIdle;
      end;
    end;
  end;
end;

procedure TDAIDCESDDOS.HandleControlWrite(const aValue: byte);
begin
  if (aValue = $98) and (FArduinoState = dceIdle) then begin
    FArduinoState := dceBootWaitPB0;
    FBootIndex := 0;
    FAnswer := 0;
    FDataA := 0;
    FDataB := 0;
  end;
end;

procedure TDAIDCESDDOS.HandlePortCRead(const aValue: byte);
begin
  case FArduinoState of
    dceBootWaitPC5High: begin
      if ((aValue and $20) <> 0) then begin
        FAnswer := 0;
        FDataA := 0;
        FDataB := 0;
        FArduinoState := dceIdle;
      end;
    end;
    dceLineWaitRead: begin
      if ((aValue and $20) <> 0) then begin
        FAnswer := FAnswer and not $02;
        if (FLineKind = dcePayloadDir) then begin
          if (FLineIndex < (FLines.Count - 1)) then begin
            Inc(FLineIndex);
            FLinePos := 0;
            StartLineByte;
          end
          else begin
            FArduinoState := dceDirWaitEndRead;
          end;
        end
        else begin
          FArduinoState := dceCmdLineDone;
        end;
      end;
    end;
    dceDirWaitEndRead: begin
      if ((aValue and $40) <> 0) then begin
        FAnswer := 0;
        FDataB := 0;
        FArduinoState := dceIdle;
      end;
    end;
    dceErrorHold: begin
      // LERROR remains asserted while the firmware retries the read.
    end;
  end;
end;

end.
