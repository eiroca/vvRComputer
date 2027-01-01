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
unit uCPUdisEngine;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils,
  uCPU, uCPU_8080, uCPU_8080U, uCPU_8085, uCPU_8085U,
  uCPU_6502, uCPU_6502U, uCPU_65C02, uCPU_65C02R,
  uCPUdisImage, uDisasm, uDisasmSpec;

type
  TCPUdisModel = (cm8080, cm8080U, cm8085, cm8085U, cm6502, cm6502U, cm65C02, cm65C02R);

function TryParseCPUName(const aName: string; out aModel: TCPUdisModel): boolean;
function CreateCPU(const aModel: TCPUdisModel): TCPU_ClassA;
procedure AttachImage(const cpu: TCPU_ClassA; const image: TCPUdisImage);
function CPUdisTargetName(const aModel: TCPUdisModel): string;
function ImageMemory(const image: TCPUdisImage): TDisasmMemory;
procedure DisassembleRangeOptions(const image: TCPUdisImage; const cpu: TCPU_ClassA; const startAddr, endAddr: integer; const Lines: TStrings;
  const options: TDisasmOptions; const spec: TDisasmSpec = nil; warnings: TStrings = nil; const extraRoots: TDisasmRootArray = nil);
procedure DisassembleRange(const image: TCPUdisImage; const cpu: TCPU_ClassA; const startAddr, endAddr: integer; const Lines: TStrings; const spec: TDisasmSpec = nil;
  warnings: TStrings = nil; const targetName: string = '8080'; const formatName: string = 'bin'; const extraRoots: TDisasmRootArray = nil);

implementation

function TryParseCPUName(const aName: string; out aModel: TCPUdisModel): boolean;
var
  s: string;
begin
  s := LowerCase(Trim(aName));
  Result := True;
  if (s = '8080') or (s = 'intel8080') or (s = 't8080') or (s = 'cpu8080') then begin
    aModel := cm8080;
  end
  else if (s = '8085') or (s = 'intel8085') or (s = 't8085') or (s = 'cpu8085') then begin
    aModel := cm8085;
  end
  else if (s = '8080u') or (s = 'u8080') or (s = 'cpu8080u') or (s = 't8080u') or (s = '8080undoc') or (s = '8080undocumented') then begin
    aModel := cm8080U;
  end
  else if (s = '8085u') or (s = 'u8085') or (s = 'cpu8085u') or (s = 't8085u') or (s = '8085undoc') or (s = '8085undocumented') then begin
    aModel := cm8085U;
  end
  else if (s = '6502') or (s = 'b6502') or (s = 't6502') or (s = 'cpu6502') or (s = 'mos6502') then begin
    aModel := cm6502;
  end
  else if (s = '6502u') or (s = 'u6502') or (s = '6502undoc') or (s = '6502undocumented') then begin
    aModel := cm6502U;
  end
  else if (s = 'r65c02') or (s = '65c02r') or (s = '65c02rockwell') then begin
    aModel := cm65C02R;
  end
  else if (s = 'w65c02') or (s = '65c02w') or (s = '65c02wdc') or (s = '65c02') then begin
    aModel := cm65C02;
  end
  else begin
    Result := False;
  end;
end;

function CreateCPU(const aModel: TCPUdisModel): TCPU_ClassA;
begin
  case aModel of
    cm8080: begin
      Result := TCPU_8080.Create;
    end;
    cm8080U: begin
      Result := TCPU_8080U.Create;
    end;
    cm8085: begin
      Result := TCPU_8085.Create;
    end;
    cm8085U: begin
      Result := TCPU_8085U.Create;
    end;
    cm6502: begin
      Result := TCPU_6502.Create;
    end;
    cm6502U: begin
      Result := TCPU_6502U.Create;
    end;
    cm65C02: begin
      Result := TCPU_65C02.Create;
    end;
    cm65C02R: begin
      Result := TCPU_65C02R.Create;
    end;
    else begin
      Result := nil;
    end;
  end;
end;

procedure AttachImage(const cpu: TCPU_ClassA; const image: TCPUdisImage);
begin
  cpu.ReadMem := @image.ReadMem;
end;

function CPUdisTargetName(const aModel: TCPUdisModel): string;
begin
  case aModel of
    cm8080, cm8080U: begin
      Result := '8080';
    end;
    cm8085, cm8085U: begin
      Result := '8085';
    end;
    cm6502, cm6502U: begin
      Result := '6502';
    end;
    cm65C02, cm65C02R: begin
      Result := '65C02';
    end;
    else begin
      Result := '8080';
    end;
  end;
end;

function ImageReadByte(ctx: Pointer; const addr: word; out Value: byte): boolean;
begin
  Value := 0;
  if (ctx = nil) or (addr >= CPUdisMemorySize) then begin
    Result := False;
    Exit;
  end;
  Value := TCPUdisImage(ctx).ReadMem(addr) and $FF;
  Result := True;
end;

function ImageIsRangeValid(ctx: Pointer; const addr, len: integer): boolean;
begin
  if ctx = nil then begin
    Result := False;
    Exit;
  end;
  Result := TCPUdisImage(ctx).IsRangeLoaded(addr, len);
end;

function ImageMemory(const image: TCPUdisImage): TDisasmMemory;
begin
  Result.Context := image;
  Result.ReadByte := @ImageReadByte;
  Result.IsRangeValid := @ImageIsRangeValid;
end;

procedure DisassembleRangeOptions(const image: TCPUdisImage; const cpu: TCPU_ClassA; const startAddr, endAddr: integer; const Lines: TStrings;
  const options: TDisasmOptions; const spec: TDisasmSpec; warnings: TStrings; const extraRoots: TDisasmRootArray);
var
  memory: TDisasmMemory;
begin
  memory := ImageMemory(image);
  RenderDisassembly(cpu, memory, startAddr, endAddr, options, spec, Lines, warnings, extraRoots);
end;

procedure DisassembleRange(const image: TCPUdisImage; const cpu: TCPU_ClassA; const startAddr, endAddr: integer; const Lines: TStrings; const spec: TDisasmSpec;
  warnings: TStrings; const targetName: string; const formatName: string; const extraRoots: TDisasmRootArray);
var
  options: TDisasmOptions;
begin
  options := DefaultDisasmOptions(targetName, formatName);
  DisassembleRangeOptions(image, cpu, startAddr, endAddr, Lines, options, spec, warnings, extraRoots);
end;

end.
