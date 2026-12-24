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
unit uCPU_8080U;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  uCPU, uCPU_8080,
  Classes, SysUtils;

type

  { TCPU_8080U }

  TCPU_8080U = class(TCPU_8080)
  public
    constructor Create;
  public
    function ExecuteOpcode: POpcode; override;
    function Run(var addr: iSize16; steps: integer = -1): integer; override;
  end;

implementation

constructor TCPU_8080U.Create;
begin
  inherited Create;
  {$include CPUTable_8080U.inc}
end;

function TCPU_8080U.ExecuteOpcode: POpcode;
var
  opcode: iSize8;
begin
  {$include CPUClassExecuteOpcode_Header.inc}
  {$include CPUDispatch_8080U.inc}
  {$include CPUClassExecuteOpcode_Footer.inc}
end;

function TCPU_8080U.Run(var addr: iSize16; steps: integer = -1): integer;
var
  {$ifdef USE_LCL}
  nextPump: QWord;
  {$endif}
  opcode: iSize8;
  batch, remaining: integer;
  running: boolean;
begin
  {$include CPUClassRun_Header.inc}
  {$include CPUDispatch_8080U.inc}
  {$include CPUClassRun_Footer.inc}
end;

end.
