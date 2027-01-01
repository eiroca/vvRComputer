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
unit uCPUdisImage;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, uCPU;

const
  CPUdisMemorySize = $10000;
  CPUdisDAIBasicBase = $03EC;

  DAI_TYPE_BASIC = $30;
  DAI_TYPE_BINARY = $31;
  DAI_TYPE_ARRAY = $32;

  DAI_CHECKSUM_INIT = $56;

type
  ECPUdisImage = class(Exception);

  TCPUdisDAIKind = (dkNone, dkBasic, dkBinary);

  { TCPUdisImage }

  TCPUdisImage = class
  private
    FData: array[0..CPUdisMemorySize - 1] of byte;
    FLoaded: array[0..CPUdisMemorySize - 1] of boolean;
    FDefaultStart: integer;
    FDefaultEnd: integer;
    FHasDefaultStart: boolean;
    FHasDefaultEnd: boolean;
    FDAIKind: TCPUdisDAIKind;
    FDAIName: string;
    FDAIProgram: TBytes;
    procedure SetDAIInfo(const aKind: TCPUdisDAIKind; const aName: string; const aProgram: TBytes);
  public
    constructor Create;
    procedure Clear;
    procedure SetDefaultRange(const aStart, aEnd: integer);
    procedure LoadBuffer(const addr: integer; const Data: TBytes);
    function ReadMem(const address: iSize16): iSize8;
    function IsLoaded(const address: integer): boolean;
    function IsRangeLoaded(const address, len: integer): boolean;
    function HasLoadedData: boolean;
    property DefaultStart: integer read FDefaultStart;
    property DefaultEnd: integer read FDefaultEnd;
    property HasDefaultStart: boolean read FHasDefaultStart;
    property HasDefaultEnd: boolean read FHasDefaultEnd;
    property DAIKind: TCPUdisDAIKind read FDAIKind;
    property DAIName: string read FDAIName;
    property DAIProgram: TBytes read FDAIProgram;
  end;

function DAI_Checksum(const cs, Value: integer): integer;
procedure ParseDAIData(const Data: TBytes; const hasStartOverride: boolean; const startOverride: word; const image: TCPUdisImage);
procedure LoadImageFile(const fileName: string; const hasStartOverride: boolean; const startOverride: word; const image: TCPUdisImage);
function ReadFileData(const fileName: string): TBytes;

implementation

function DAI_Checksum(const cs, Value: integer): integer;
var
  x: integer;
begin
  x := cs xor (Value and $FF);
  Result := ((x shl 1) and $FF) or (x shr 7);
end;

procedure ReadDAIBlock(const Data: TBytes; var pos: integer; const blockName: string; out block: TBytes);
var
  lenHi, lenLo, len, i, cs, got: integer;
begin
  if (pos + 3 > Length(Data)) then begin
    raise ECPUdisImage.Create(Format('invalid DAI file: truncated %s length block', [blockName]));
  end;
  lenHi := Data[pos] and $FF;
  lenLo := Data[pos + 1] and $FF;
  got := Data[pos + 2] and $FF;
  Inc(pos, 3);
  cs := DAI_CHECKSUM_INIT;
  cs := DAI_Checksum(cs, lenHi);
  cs := DAI_Checksum(cs, lenLo);
  if (got <> cs) then begin
    raise ECPUdisImage.Create(Format('invalid DAI file: %s length checksum mismatch', [blockName]));
  end;
  len := (lenHi shl 8) or lenLo;
  if (pos + len + 1 > Length(Data)) then begin
    raise ECPUdisImage.Create(Format('invalid DAI file: truncated %s block', [blockName]));
  end;
  SetLength(block, len);
  if (len > 0) then begin
    Move(Data[pos], block[0], len);
  end;
  Inc(pos, len);
  got := Data[pos] and $FF;
  Inc(pos);
  cs := DAI_CHECKSUM_INIT;
  for i := 0 to len - 1 do begin
    cs := DAI_Checksum(cs, block[i]);
  end;
  if (got <> cs) then begin
    raise ECPUdisImage.Create(Format('invalid DAI file: %s checksum mismatch', [blockName]));
  end;
end;

function BlockToString(const block: TBytes): string;
var
  i: integer;
begin
  Result := '';
  for i := 0 to High(block) do begin
    Result := Result + Chr(block[i]);
  end;
end;

function ReadFileData(const fileName: string): TBytes;
var
  fs: TFileStream;
  len: int64;
begin
  Result := nil;
  if not FileExists(fileName) then begin
    raise ECPUdisImage.Create('cannot read input file: ' + fileName);
  end;
  try
    fs := TFileStream.Create(fileName, fmOpenRead or fmShareDenyNone);
    try
      len := fs.Size;
      if (len < 0) or (len > $1000000) then begin
        raise ECPUdisImage.Create('input file is too large: ' + fileName);
      end;
      SetLength(Result, len);
      if (len > 0) then begin
        fs.ReadBuffer(Result[0], len);
      end;
    finally
      fs.Free;
    end;
  except
    on E: ECPUdisImage do begin
      raise;
    end;
    on E: Exception do begin
      raise ECPUdisImage.Create('cannot read input file: ' + fileName + ' (' + E.Message + ')');
    end;
  end;
end;

procedure ParseDAIData(const Data: TBytes; const hasStartOverride: boolean; const startOverride: word; const image: TCPUdisImage);
var
  pos, startAddr, loadAddr: integer;
  fileType: byte;
  nameBlock, addrBlock, contentBlock, programBlock, symbolBlock: TBytes;
  daiName: string;
begin
  image.Clear;
  if (Length(Data) < 1) then begin
    raise ECPUdisImage.Create('invalid DAI file: empty file');
  end;
  fileType := Data[0] and $FF;
  pos := 1;
  case fileType of
    DAI_TYPE_BASIC: begin
      ReadDAIBlock(Data, pos, 'name', nameBlock);
      daiName := BlockToString(nameBlock);
      ReadDAIBlock(Data, pos, 'program', programBlock);
      ReadDAIBlock(Data, pos, 'symbol', symbolBlock);
      if (pos <> Length(Data)) then begin
        raise ECPUdisImage.Create('invalid DAI file: unexpected trailing data');
      end;
      if (Length(programBlock) > CPUdisMemorySize - CPUdisDAIBasicBase) then begin
        raise ECPUdisImage.Create('invalid DAI BASIC file: program block exceeds address space');
      end;
      image.LoadBuffer(CPUdisDAIBasicBase, programBlock);
      image.SetDefaultRange(CPUdisDAIBasicBase, CPUdisDAIBasicBase + Length(programBlock) - 1);
      image.SetDAIInfo(dkBasic, daiName, programBlock);
    end;
    DAI_TYPE_BINARY: begin
      ReadDAIBlock(Data, pos, 'name', nameBlock);
      daiName := BlockToString(nameBlock);
      ReadDAIBlock(Data, pos, 'address', addrBlock);
      if (Length(addrBlock) <> 2) then begin
        raise ECPUdisImage.Create('invalid DAI binary file: address block must be 2 bytes');
      end;
      startAddr := (addrBlock[0] and $FF) or ((addrBlock[1] and $FF) shl 8);
      ReadDAIBlock(Data, pos, 'content', contentBlock);
      if (pos <> Length(Data)) then begin
        raise ECPUdisImage.Create('invalid DAI file: unexpected trailing data');
      end;
      if (Length(contentBlock) = 0) then begin
        raise ECPUdisImage.Create('invalid DAI binary file: empty content');
      end;
      if (hasStartOverride) then begin
        loadAddr := startOverride;
      end
      else begin
        loadAddr := startAddr;
      end;
      image.LoadBuffer(loadAddr, contentBlock);
      image.SetDefaultRange(loadAddr, loadAddr + Length(contentBlock) - 1);
      image.SetDAIInfo(dkBinary, daiName, nil);
    end;
    DAI_TYPE_ARRAY: begin
      raise ECPUdisImage.Create('unsupported DAI file type: array ($32)');
    end;
    else begin
      raise ECPUdisImage.Create(Format('unsupported DAI file type: $%.2x', [fileType]));
    end;
  end;
end;

procedure LoadImageFile(const fileName: string; const hasStartOverride: boolean; const startOverride: word; const image: TCPUdisImage);
var
  ext: string;
  Data, payload: TBytes;
  startAddr, loadAddr, payloadLen: integer;
begin
  image.Clear;
  ext := LowerCase(ExtractFileExt(fileName));
  if (ext = '.bin') then begin
    if not hasStartOverride then begin
      raise ECPUdisImage.Create('.bin input requires -a');
    end;
    Data := ReadFileData(fileName);
    if (Length(Data) = 0) then begin
      raise ECPUdisImage.Create('input file contains no data: ' + fileName);
    end;
    loadAddr := startOverride;
    image.LoadBuffer(loadAddr, Data);
    image.SetDefaultRange(loadAddr, loadAddr + Length(Data) - 1);
  end
  else if (ext = '.sbin') or (ext = '.prg') then begin
    Data := ReadFileData(fileName);
    if (Length(Data) < 3) then begin
      raise ECPUdisImage.Create('invalid ' + ext + ' file: truncated header or data');
    end;
    startAddr := (Data[0] and $FF) or ((Data[1] and $FF) shl 8);
    payloadLen := Length(Data) - 2;
    SetLength(payload, payloadLen);
    Move(Data[2], payload[0], payloadLen);
    if (hasStartOverride) then begin
      loadAddr := startOverride;
    end
    else begin
      loadAddr := startAddr;
    end;
    image.LoadBuffer(loadAddr, payload);
    image.SetDefaultRange(loadAddr, loadAddr + payloadLen - 1);
  end
  else if (ext = '.com') then begin
    Data := ReadFileData(fileName);
    if (Length(Data) = 0) then begin
      raise ECPUdisImage.Create('input file contains no data: ' + fileName);
    end;
    if (hasStartOverride) then begin
      loadAddr := startOverride;
    end
    else begin
      loadAddr := $0100;
    end;
    image.LoadBuffer(loadAddr, Data);
    image.SetDefaultRange(loadAddr, loadAddr + Length(Data) - 1);
  end
  else if (ext = '.dai') then begin
    Data := ReadFileData(fileName);
    ParseDAIData(Data, hasStartOverride, startOverride, image);
  end
  else begin
    if (ext = '') then begin
      ext := '(none)';
    end;
    raise ECPUdisImage.Create('unsupported input format: ' + ext);
  end;
end;

{ TCPUdisImage }

constructor TCPUdisImage.Create;
begin
  inherited Create;
  Clear;
end;

procedure TCPUdisImage.Clear;
begin
  FillChar(FData, SizeOf(FData), 0);
  FillChar(FLoaded, SizeOf(FLoaded), 0);
  FDefaultStart := 0;
  FDefaultEnd := -1;
  FHasDefaultStart := False;
  FHasDefaultEnd := False;
  FDAIKind := dkNone;
  FDAIName := '';
  FDAIProgram := nil;
end;

procedure TCPUdisImage.LoadBuffer(const addr: integer; const Data: TBytes);
var
  i, len: integer;
begin
  len := Length(Data);
  if (len = 0) then begin
    Exit;
  end;
  if (addr < 0) or (addr + len > CPUdisMemorySize) then begin
    raise ECPUdisImage.Create(Format('loaded data exceeds 64K address space (address $%.4x, length %d)', [addr and $FFFF, len]));
  end;
  for i := 0 to len - 1 do begin
    FData[addr + i] := Data[i];
    FLoaded[addr + i] := True;
  end;
end;

procedure TCPUdisImage.SetDefaultRange(const aStart, aEnd: integer);
begin
  FDefaultStart := aStart;
  FDefaultEnd := aEnd;
  FHasDefaultStart := True;
  FHasDefaultEnd := True;
end;

procedure TCPUdisImage.SetDAIInfo(const aKind: TCPUdisDAIKind; const aName: string; const aProgram: TBytes);
begin
  FDAIKind := aKind;
  FDAIName := aName;
  FDAIProgram := aProgram;
end;

function TCPUdisImage.ReadMem(const address: iSize16): iSize8;
begin
  Result := FData[address and (CPUdisMemorySize - 1)];
end;

function TCPUdisImage.IsLoaded(const address: integer): boolean;
begin
  if (address < 0) or (address >= CPUdisMemorySize) then begin
    Result := False;
  end
  else begin
    Result := FLoaded[address];
  end;
end;

function TCPUdisImage.IsRangeLoaded(const address, len: integer): boolean;
var
  i: integer;
begin
  if (len <= 0) or (address < 0) or (address + len > CPUdisMemorySize) then begin
    Result := False;
    Exit;
  end;
  for i := 0 to len - 1 do begin
    if not FLoaded[address + i] then begin
      Result := False;
      Exit;
    end;
  end;
  Result := True;
end;

function TCPUdisImage.HasLoadedData: boolean;
var
  i: integer;
begin
  for i := 0 to CPUdisMemorySize - 1 do begin
    if FLoaded[i] then begin
      Result := True;
      Exit;
    end;
  end;
  Result := False;
end;

end.
