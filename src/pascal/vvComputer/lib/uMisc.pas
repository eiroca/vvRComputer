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
unit uMisc;

{$mode ObjFPC}
{$H+}
{$INLINE ON}

interface

uses
  Classes, SysUtils, uCPU;

function CreateTrace(const Info: RCPUInfo; const Status: RCPUStatus; readMem: Read8Memory16Call): string;
function ReadBINData(const fileName: string; out Data: TBytes): boolean;
function ReadPRGData(const fileName: string; out startAddr: integer; out Data: TBytes): integer;
function getValHex(val: string): integer;
function getVal(val: string): integer;

function NormalizeConfigName(const aName: string): string;

implementation

uses
  StrUtils;

function Is8080Info(const info: RCPUInfo): boolean;
begin
  Result := (info.numRegs = 9) and (info.numFlags = 8) and //-
    (info.regsName[0] = 'A') and //-
    (info.regsName[1] = 'B') and (info.regsName[2] = 'C') and //-
    (info.regsName[3] = 'D') and (info.regsName[4] = 'E') and //-
    (info.regsName[5] = 'H') and (info.regsName[6] = 'L') and //-
    (info.regsName[7] = 'PC') and (info.regsName[8] = 'SP');
end;

function FormatCPURegValue(const info: RCPUInfo; const status: RCPUStatus; const index: integer): string;
begin
  Result := info.regsName[index] + ': $' + IntToHex(status.regs[index], info.regsSize[index] * 2);
end;

function FormatCPUPair(const Name: string; const hi, lo: iSize32): string;
begin
  Result := Name + ': $' + IntToHex(((hi and $FF) shl 8) or (lo and $FF), 4);
end;

function FormatCPUFlags(const info: RCPUInfo; const status: RCPUStatus): string;
var
  i: integer;
  flagName: string;
begin
  Result := '';
  for i := info.numFlags - 1 downto 0 do begin
    flagName := info.flagsName[i];
    if (flagName <> '-') and (flagName <> '?') then begin
      if Result <> '' then begin
        Result := Result + ' ';
      end;
      Result := Result + UpperCase(flagName) + '=' + IntToStr(Ord(status.flags[i]));
    end;
  end;
end;

function FormatCPUState(const info: RCPUInfo; const status: RCPUStatus): string;
var
  i: integer;
begin
  if Is8080Info(info) then begin
    Result := FormatCPURegValue(info, status, 0) + ' ' + //-
      FormatCPUPair('BC', status.regs[1], status.regs[2]) + ' ' + //-
      FormatCPUPair('DE', status.regs[3], status.regs[4]) + ' ' + //-
      FormatCPUPair('HL', status.regs[5], status.regs[6]) + ' ' + //-
      FormatCPURegValue(info, status, 7) + ' ' + //-
      FormatCPURegValue(info, status, 8) + ' ' + //-
      'Flags: ' + FormatCPUFlags(info, status);
  end
  else begin
    Result := '';
    for i := 0 to info.numRegs - 1 do begin
      if i > 0 then begin
        Result := Result + ' ';
      end;
      Result := Result + FormatCPURegValue(info, status, i);
    end;
    Result := Result + ' Flags: ' + FormatCPUFlags(info, status);
  end;
end;

function CreateTrace(const Info: RCPUInfo; const Status: RCPUStatus; readMem: Read8Memory16Call): string;
var
  n: string;
  i: integer;
  PC: iSize32;
  b: iSize8;
begin
  Result := '';
  with Info, Status do begin
    PC := regs[PCreg];
    if (instr <> nil) then begin
      with instr^.def^ do begin
        Result := Format(StringReplace(fmt, TAB, ' ', [rfReplaceAll]), [instr^.operand]);
        Result := Copy(Result + '                 ', 1, 15);
        Result := IntToHex(PC, 4) + ': ' + Result;
      end;
    end
    else begin
      Result := IntToHex(PC, 4) + ':';
      if Assigned(readMem) then begin
        for i := 0 to 4 do begin
          b := ReadMem((PC + i) and $FFFF);
          Result := Result + IntToHex(b, 2) + ' ';
        end;
      end
      else begin
        Result := Result + ' interupt       ';
      end;
    end;
    Result := Result + ' ' + FormatCPUState(Info, Status);
    for i := 0 to numExtras - 1 do begin
      n := extrasName[i];
      if (Length(n) > 3) then begin
        n := RightStr(n, 3);
        if (n = '+1)') then begin
          n := '';
        end
        else if (n = '+2)') then begin
          n := '';
        end
        else if (n = '+3)') then begin
          n := '';
        end;
      end
      else begin
        n := '';
      end;
      if (n <> '') then begin
        Result := Result + ' ' + extrasName[i] + ': $' + IntToHex(extras[i], extrasSize[i] * 2);
      end
      else begin
        Result := Result + ' $' + IntToHex(extras[i], extrasSize[i] * 2);
      end;
    end;
  end;
end;

function getValHex(val: string): integer;
var
  r: integer;
begin
  Result := -1;
  try
    val := StringReplace(val, ' ', '', [rfReplaceAll]);
    val := StringReplace(val, '_', '', [rfReplaceAll]);
    if (val = '') then begin
      val := '0';
    end;
    r := Hex2Dec(val);
    if (r >= 0) and (r <= $FFFF) then begin
      Result := r;
    end;
  except
    on E: EConvertError do ;
  end;
end;

function getVal(val: string): integer;
begin
  Result := -1;
  try
    val := StringReplace(val, ' ', '', [rfReplaceAll]);
    if (val = '') then begin
      val := '0';
    end;
    Result := StrToInt(val);
  except
    on E: EConvertError do ;
  end;
end;

function ReadBINData(const fileName: string; out Data: TBytes): boolean;
var
  stream: TFileStream;
  len: integer;
begin
  Result := False;
  SetLength(Data, 0);
  if not FileExists(fileName) then begin
    Exit;
  end;
  stream := TFileStream.Create(fileName, fmOpenRead or fmShareDenyNone);
  try
    len := stream.Size;
    SetLength(Data, len);
    if len > 0 then begin
      stream.ReadBuffer(Data[0], len);
    end;
    Result := True;
  finally
    stream.Free;
  end;
end;

function ReadPRGData(const fileName: string; out startAddr: integer; out Data: TBytes): integer;
var
  stream: TFileStream;
  len, b0, b1: integer;
begin
  startAddr := 0;
  SetLength(Data, 0);
  if not FileExists(fileName) then begin
    Result := -1;
    Exit;
  end;
  stream := TFileStream.Create(fileName, fmOpenRead or fmShareDenyNone);
  try
    len := stream.Size;
    if len <= 2 then begin
      Result := -2;
      Exit;
    end;
    b0 := stream.ReadByte;
    b1 := stream.ReadByte;
    startAddr := b0 + b1 * 256;
    len := len - 2;
    SetLength(Data, len);
    if len > 0 then begin
      stream.ReadBuffer(Data[0], len);
    end;
    Result := startAddr;
  finally
    stream.Free;
  end;
end;

function NormalizeConfigName(const aName: string): string;
begin
  Result := LowerCase(Trim(aName));
end;

end.
