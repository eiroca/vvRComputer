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
unit uCPU_65C02W;

{$mode ObjFPC}{$H+}

interface

uses
  uCPU, uCPU_6502, uCPU_65C02,
  Classes, SysUtils;

type

  { TCPU_65C02W }

  TCPU_65C02W = class(TCPU_65C02)
  protected // WDC 65C02 base opcodes
    procedure op_STP;
    procedure op_WAI;
  private
    procedure Init65C02WDC();
  public
    constructor Create;
  end;

implementation

constructor TCPU_65C02W.Create;
begin
  inherited Create;
  Init65C02WDC();
  Reset;
end;

procedure TCPU_65C02W.Init65C02WDC();
begin
  {$include CPUTable_65C02W.inc}
end;

procedure TCPU_65C02W.op_STP;
begin
  state := stop;
end;

procedure TCPU_65C02W.op_WAI;
begin
  state := wait;
end;

end.
