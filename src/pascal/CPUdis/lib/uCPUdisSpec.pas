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
unit uCPUdisSpec;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, uCPU, uDisasmSpec;

type
  ECPUdisSpec = EDisasmSpec;
  TCPUdisMacroParamType = TDisasmMacroParamType;
  TCPUdisMacroStepKind = TDisasmMacroStepKind;
  TCPUdisStringArray = TDisasmStringArray;
  TCPUdisMacroParam = TDisasmMacroParam;
  TCPUdisMacroParamArray = TDisasmMacroParamArray;
  TCPUdisMacroStep = TDisasmMacroStep;
  TCPUdisMacroStepArray = TDisasmMacroStepArray;
  TCPUdisMacroDef = TDisasmMacroDef;
  TCPUdisMacroDefArray = TDisasmMacroDefArray;
  TCPUdisMacroMatch = TDisasmMacroMatch;
  TCPUdisSymbol = TDisasmSymbol;
  TCPUdisSymbolArray = TDisasmSymbolArray;
  TCPUdisSpec = TDisasmSpec;

function ResolveSpecFolder(const Value: string): string;
function ParseUnsignedValue(const s: string; const maxVal: integer; out Value: integer): boolean;

implementation

function ResolveSpecFolder(const Value: string): string;
begin
  Result := uDisasmSpec.ResolveSpecFolder(Value);
end;

function ParseUnsignedValue(const s: string; const maxVal: integer; out Value: integer): boolean;
begin
  Result := uDisasmSpec.ParseUnsignedValue(s, maxVal, Value);
end;

end.
