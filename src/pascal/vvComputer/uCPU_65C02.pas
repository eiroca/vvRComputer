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
unit uCPU_65C02;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  uCPU, uCPU_6502,
  Classes, SysUtils;

type

  { TCPU_65C02 }

  TCPU_65C02 = class(TCPU_6502)
  public
    constructor CreateBase;
  protected // 65C02 base opcodes
    procedure op_ADC_dp_ind; inline;
    procedure op_AND_dp_ind; inline;
    procedure op_BIT_abs_idX; inline;
    procedure op_BIT_dp_idX; inline;
    procedure op_BIT_imm; inline;
    procedure op_BRA_rel8; inline;
    procedure op_CMP_dp_ind; inline;
    procedure op_DEC_A; inline;
    procedure op_EOR_dp_ind; inline;
    procedure op_INC_A; inline;
    procedure op_JMP_abs_ind_c; inline;
    procedure op_JMP_abs_idX_ind; inline;
    procedure op_JSR_abs_idX_ind; inline;
    procedure op_LDA_dp_ind; inline;
    procedure op_LSR_dp_idX; inline;
    procedure op_ORA_dp_ind; inline;
    procedure op_PHX; inline;
    procedure op_PHY; inline;
    procedure op_PLX; inline;
    procedure op_PLY; inline;
    procedure op_SBC_dp_ind; inline;
    procedure op_STA_dp_ind; inline;
    procedure op_STZ_abs; inline;
    procedure op_STZ_abs_idX; inline;
    procedure op_STZ_dp; inline;
    procedure op_STZ_dp_idX; inline;
    procedure op_TRB_abs; inline;
    procedure op_TRB_dp; inline;
    procedure op_TSB_abs; inline;
    procedure op_TSB_dp; inline;
  protected // WDC 65C02 opcodes
    procedure op_STP; inline;
    procedure op_WAI; inline;
  private
    procedure InitNOP();
    procedure Init65C02();
    procedure Init65C02WDC();
  public
    constructor Create;
    function ExecuteOpcode: POpcode; override;
    function Run(var addr: iSize16; steps: integer = -1): integer; override;
  end;

implementation

{ TCPU_65C02 }

constructor TCPU_65C02.CreateBase;
begin
  inherited Create;
  InitNOP();
  Init65C02();
end;

constructor TCPU_65C02.Create;
begin
  inherited Create;
  InitNOP();
  Init65C02();
  Init65C02WDC();
  Reset;
end;

procedure TCPU_65C02.InitNOP();
var
  i: integer;
  NOP: ROpcode;
begin
  with NOP do begin
    code := @op_NOP;
    inst := 'NOP';
    fmt := 'NOP';
    group := Egroup.control;
    mode := Emode.imp;
    len := 1;
    cycle := 2;
  end;
  for i := 0 to 255 do begin
    OpCodes[i] := NOP;
  end;
end;

procedure TCPU_65C02.Init65C02();
begin
  {$include CPUTable_65C02.inc}
end;

procedure TCPU_65C02.Init65C02WDC();
begin
  {$include CPUTable_65C02W.inc}
end;

procedure TCPU_65C02.op_STP; inline;
begin
  state := stop;
  Inc(FCycles, 3);
end;

procedure TCPU_65C02.op_WAI; inline;
begin
  state := wait;
  Inc(FCycles, 3);
end;

procedure TCPU_65C02.op_ADC_dp_ind; inline;
var
  addr: isize16;
  Data: iSize8;
begin
  {$include data_(dp).inc}
  int_ADC(Data);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02.op_AND_dp_ind; inline;
var
  addr: isize16;
  Data: iSize8;
begin
  {$include data_(dp).inc}
  A := A and Data;
  UpdateNZ(A);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02.op_BIT_abs_idX; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_absY.inc}
  t := A and Data;
  UpdateNZV(Data, t);
  Inc(FCycles, 4);
end;

procedure TCPU_65C02.op_BIT_dp_idX; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_dpX.inc}
  t := A and Data;
  UpdateNZV(Data, t);
  Inc(FCycles, 4);
end;

procedure TCPU_65C02.op_BIT_imm; inline;
var
  t, v: iSize8;
begin
  v := ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  t := A and v;
  F[Flag_Z] := (t and $FF) = 0;
  Inc(FCycles, 2);
end;

procedure TCPU_65C02.op_BRA_rel8; inline;
var
  rel: iSize8;
begin
  rel := int8(ReadMemFast(PC));
  PC := (PC + 1) and $FFFF;
  PC := (PC + rel) and $FFFF;
  Inc(FCycles, 3);
end;

procedure TCPU_65C02.op_CMP_dp_ind; inline;
var
  addr: isize16;
  t, Data: iSize8;
begin
  {$include data_(dp).inc}
  t := A - Data;
  UpdateNZC(t);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02.op_DEC_A; inline;
begin
  A := (A - 1) and $FF;
  UpdateNZ(A);
  Inc(FCycles, 2);
end;

procedure TCPU_65C02.op_EOR_dp_ind; inline;
var
  addr: isize16;
  Data: iSize8;
begin
  {$include data_(dp).inc}
  A := A xor Data;
  UpdateNZ(A);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02.op_INC_A; inline;
begin
  A := (A + 1) and $FF;
  UpdateNZ(A);
  Inc(FCycles, 2);
end;

procedure TCPU_65C02.op_JMP_abs_ind_c; inline;
var
  addr: iSize16;
begin
  {$include addr_(abs)_C.inc}
  PC := addr;
  Inc(FCycles, 5);
end;

procedure TCPU_65C02.op_JMP_abs_idX_ind; inline;
var
  addr: iSize16;
begin
  {$include addr_(absX).inc}
  PC := addr;
  Inc(FCycles, 6);
end;

procedure TCPU_65C02.op_JSR_abs_idX_ind; inline;
var
  addr: iSize16;
begin
  {$include addr_(absX).inc}
  PC := (PC - 1) and $FFFF;
  WriteMemFast(SP_Base + S, (PC shr 8) and $FF);
  S := (S - 1) and $FF;
  WriteMemFast(SP_Base + S, (PC and $FF) and $FF);
  S := (S - 1) and $FF;
  PC := addr;
end;

procedure TCPU_65C02.op_LDA_dp_ind; inline;
var
  addr: isize16;
  Data: iSize8;
begin
  {$include data_(dp).inc}
  A := Data;
  UpdateNZ(A);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02.op_ORA_dp_ind; inline;
var
  addr: isize16;
  Data: iSize8;
begin
  {$include data_(dp).inc}
  A := A or Data;
  UpdateNZ(A);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02.op_SBC_dp_ind; inline;
var
  addr: isize16;
  Data: iSize8;
begin
  {$include data_(dp).inc}
  int_SBC(Data);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02.op_STA_dp_ind; inline;
var
  addr: isize16;
begin
  {$include addr_(dp).inc}
  WriteMemFast(addr, A);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02.op_STZ_abs; inline;
var
  addr: iSize16;
begin
  {$include addr_abs.inc}
  WriteMemFast(addr, Z);
  Inc(FCycles, 4);
end;

procedure TCPU_65C02.op_STZ_abs_idX; inline;
var
  addr: iSize16;
begin
  {$include addr_absX.inc}
  WriteMemFast(addr, Z);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02.op_STZ_dp; inline;
var
  addr: iSize16;
begin
  {$include addr_dp.inc}
  WriteMemFast(addr, Z);
  Inc(FCycles, 4);
end;

procedure TCPU_65C02.op_STZ_dp_idX; inline;
var
  addr: iSize16;
begin
  {$include addr_dpX.inc}
  WriteMemFast(addr, Z);
  Inc(FCycles, 4);
end;

procedure TCPU_65C02.op_TRB_abs; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_abs.inc}
  F[Flag_Z] := (Data and A) = 0;
  Data := Data and (not A);
  WriteMemFast(addr, Data);
  Inc(FCycles, 6);
end;

procedure TCPU_65C02.op_TRB_dp; inline;
var
  Data: iSize8;
  addr: iSize16;
begin
  {$include data_dp.inc}
  F[Flag_Z] := (Data and A) = 0;
  Data := Data and (not A);
  WriteMemFast(addr, Data);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02.op_TSB_abs; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_abs.inc}
  F[Flag_Z] := (Data and A) = 0;
  Data := Data or A;
  WriteMemFast(addr, Data);
  Inc(FCycles, 6);
end;

procedure TCPU_65C02.op_TSB_dp; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_dp.inc}
  F[Flag_Z] := (Data and A) = 0;
  Data := Data or A;
  WriteMemFast(addr, Data);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02.op_LSR_dp_idX; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_dpX.inc}
  t := int_LSR(Data);
  WriteMemFast(addr, t);
  Inc(FCycles, 2);
end;

procedure TCPU_65C02.op_PHX; inline;
begin
  WriteMemFast(SP_Base + S, X and $FF);
  S := (S - 1) and $FF;
  Inc(FCycles, 3);
end;

procedure TCPU_65C02.op_PHY; inline;
begin
  WriteMemFast(SP_Base + S, Y and $FF);
  S := (S - 1) and $FF;
  Inc(FCycles, 3);
end;

procedure TCPU_65C02.op_PLX; inline;
begin
  S := (S + 1) and $FF;
  X := ReadMemFast(SP_Base + S);
  UpdateNZ(X);
  Inc(FCycles, 4);
end;

procedure TCPU_65C02.op_PLY; inline;
begin
  S := (S + 1) and $FF;
  Y := ReadMemFast(SP_Base + S);
  UpdateNZ(Y);
  Inc(FCycles, 4);
end;

function TCPU_65C02.ExecuteOpcode: POpcode;
var
  opcode: iSize8;
begin
  {$include CPUClassExecuteOpcode_Header.inc}
  {$include CPUDispatch_65C02.inc}
  {$include CPUClassExecuteOpcode_Footer.inc}
end;

function TCPU_65C02.Run(var addr: iSize16; steps: integer = -1): integer;
var
  {$ifdef USE_LCL}
  nextPump: QWord;
  {$endif}
  opcode: iSize8;
  batch, remaining: integer;
  running: boolean;
begin
  {$include CPUClassRun_Header.inc}
  {$include CPUDispatch_65C02.inc}
  {$include CPUClassRun_Footer.inc}
end;

end.
