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
unit uCPU_6502U;

{$mode ObjFPC}{$H+}

interface

uses
  uCPU, uCPU_6502,
  Classes, SysUtils;

type

  { TCPU_6502U }

  TCPU_6502U = class(TCPU_6502)
  private
    procedure Init6502Undoc();
  public
    constructor Create;
  end;

implementation

constructor TCPU_6502U.Create;
begin
  inherited Create;
  Init6502Undoc();
  Reset;
end;

procedure TCPU_6502U.Init6502Undoc();
begin
  {$include CPUTable_6502U.inc}
end;

end.
