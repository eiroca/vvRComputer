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

interface

uses
  uCPU, uCPU_6502,
  Classes, SysUtils;

type

  { TCPU_65C02 }

  TCPU_65C02 = class(TCPU_6502)
  protected
    function addr_abs_idx_ind(const idx: iSize8): iSize16; inline;
    function data_abs_idx_ind(const idx: iSize8): iSize16; inline;
    function addr_dp_ind(): iSize16; inline;
    function data_dp_ind(): iSize8; inline;
  protected // 65C02 base opcodes
    procedure op_ADC_dp_ind;
    procedure op_AND_dp_ind;
    procedure op_BIT_abs_idX;
    procedure op_BIT_dp_idX;
    procedure op_BIT_imm;
    procedure op_BRA_rel8;
    procedure op_CMP_dp_ind;
    procedure op_DEC_A;
    procedure op_EOR_dp_ind;
    procedure op_INC_A;
    procedure op_JMP_abs_ind_c;
    procedure op_JMP_abs_idX_ind;
    procedure op_JSR_abs_idX_ind;
    procedure op_LDA_dp_ind;
    procedure op_LSR_dp_idX;
    procedure op_ORA_dp_ind;
    procedure op_PHX;
    procedure op_PHY;
    procedure op_PLX;
    procedure op_PLY;
    procedure op_SBC_dp_ind;
    procedure op_STA_dp_ind;
    procedure op_STZ_abs;
    procedure op_STZ_abs_idX;
    procedure op_STZ_dp;
    procedure op_STZ_dp_idX;
    procedure op_TRB_abs;
    procedure op_TRB_dp;
    procedure op_TSB_abs;
    procedure op_TSB_dp;
  private
    procedure InitNOP();
    procedure Init65C02();
  public
    constructor Create;
  end;

implementation

constructor TCPU_65C02.Create;
begin
  inherited Create;
  InitNOP();
  Init65C02();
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

function TCPU_65C02.addr_abs_idx_ind(const idx: iSize8): iSize16;
var
  b1, b2: iSize8;
  addr: iSize16;
begin
  b1 := ReadMem(PC);
  PC := (PC + 1) and $FFFF;
  b2 := ReadMem(PC);
  PC := (PC + 1) and $FFFF;
  addr := (b1 + b2 shl 8 + idx) and $FFFF;
  Result := ReadMem(addr) + ReadMem((addr + 1) and $FFFF) shl 8;
end;

{ TCPU_65C02 }


function TCPU_65C02.data_abs_idx_ind(const idx: iSize8): iSize16;
var
  addr: iSize16;
begin
  addr := addr_abs_idx_ind(idx);
  Result := ReadMem(addr);
end;

function TCPU_65C02.addr_dp_ind(): iSize16;
var
  b1: iSize8;
  add1, add2: iSize16;
begin
  b1 := ReadMem(PC);
  PC := (PC + 1) and $FFFF;
  add1 := DP_Base + b1;
  add2 := (add1 and $FF00) + ((add1 + 1) and $FF);
  Result := ReadMem(add1) + ReadMem(add2) shl 8;
end;

function TCPU_65C02.data_dp_ind(): iSize8;
var
  addr: iSize16;
begin
  addr := addr_dp_ind();
  Result := ReadMem(addr);
end;

procedure TCPU_65C02.op_ADC_dp_ind;
var
  v: iSize8;
begin
  v := data_dp_ind();
  int_ADC(v);
end;

procedure TCPU_65C02.op_AND_dp_ind;
var
  v: iSize8;
begin
  v := data_dp_ind();
  A := A and v;
  UpdateNZ(A);
end;

procedure TCPU_65C02.op_BIT_abs_idX;
var
  t, v: iSize8;
begin
  v := data_abs_idx(X);
  t := A and v;
  UpdateNZV(v, t);
end;

procedure TCPU_65C02.op_BIT_dp_idX;
var
  t, v: iSize8;
begin
  v := data_dp_idx_w(X);
  t := A and v;
  UpdateNZV(v, t);
end;

procedure TCPU_65C02.op_BIT_imm;
var
  t, v: iSize8;
begin
  v := imm8();
  t := A and v;
  F[Flag_Z] := (t and $FF) = 0;
end;

procedure TCPU_65C02.op_BRA_rel8;
var
  rel: iSize8;
begin
  rel := rel8();
  PC := (PC + rel) and $FFFF;
end;

procedure TCPU_65C02.op_CMP_dp_ind;
var
  t, v: iSize8;
begin
  v := data_dp_ind();
  t := A - v;
  UpdateNZC(t);
end;

procedure TCPU_65C02.op_DEC_A;
begin
  A := (A - 1) and $FF;
  UpdateNZ(A);
end;

procedure TCPU_65C02.op_EOR_dp_ind;
var
  v: iSize8;
begin
  v := data_dp_ind();
  A := A xor v;
  UpdateNZ(A);
end;

procedure TCPU_65C02.op_INC_A;
begin
  A := (A + 1) and $FF;
  UpdateNZ(A);
end;

procedure TCPU_65C02.op_JMP_abs_ind_c;
begin
  PC := addr_abs_ind_c();
end;

procedure TCPU_65C02.op_JMP_abs_idX_ind;
begin
  PC := addr_abs_idx_ind(X);
end;

procedure TCPU_65C02.op_JSR_abs_idX_ind;
var
  addr: iSize16;
begin
  addr := addr_abs_idx_ind(X);
  PC := (PC - 1) and $FFFF;
  push_PC();
  PC := addr;
end;

procedure TCPU_65C02.op_LDA_dp_ind;
begin
  A := data_dp_ind;
  UpdateNZ(A);
end;

procedure TCPU_65C02.op_ORA_dp_ind;
var
  v: iSize8;
begin
  v := data_dp_ind();
  A := A or v;
  UpdateNZ(A);
end;

procedure TCPU_65C02.op_SBC_dp_ind;
var
  v: iSize8;
begin
  v := data_dp_ind();
  int_SBC(v);
end;

procedure TCPU_65C02.op_STA_dp_ind;
var
  addr: iSize16;
begin
  addr := addr_dp_ind();
  WriteMem(addr, A);
end;

procedure TCPU_65C02.op_STZ_abs;
var
  addr: iSize16;
begin
  addr := addr_abs();
  WriteMem(addr, Z);
end;

procedure TCPU_65C02.op_STZ_abs_idX;
var
  addr: iSize16;
begin
  addr := addr_abs_idx(X);
  WriteMem(addr, Z);
end;

procedure TCPU_65C02.op_STZ_dp;
var
  addr: iSize16;
begin
  addr := addr_dp();
  WriteMem(addr, Z);
end;

procedure TCPU_65C02.op_STZ_dp_idX;
var
  addr: iSize16;
begin
  addr := addr_dp_idx_w(X);
  WriteMem(addr, Z);
end;

procedure TCPU_65C02.op_TRB_abs;
var
  v: iSize8;
  addr: iSize16;
begin
  addr := addr_abs();
  v := ReadMem(addr);
  F[Flag_Z] := (v and A) = 0;
  v := v and (not A);
  WriteMem(addr, v);
end;

procedure TCPU_65C02.op_TRB_dp;
var
  v: iSize8;
  addr: iSize16;
begin
  addr := addr_dp();
  v := ReadMem(addr);
  F[Flag_Z] := (v and A) = 0;
  v := v and (not A);
  WriteMem(addr, v);
end;

procedure TCPU_65C02.op_TSB_abs;
var
  v: iSize8;
  addr: iSize16;
begin
  addr := addr_abs();
  v := ReadMem(addr);
  F[Flag_Z] := (v and A) = 0;
  v := v or A;
  WriteMem(addr, v);
end;

procedure TCPU_65C02.op_TSB_dp;
var
  v: iSize8;
  addr: iSize16;
begin
  addr := addr_dp();
  v := ReadMem(addr);
  F[Flag_Z] := (v and A) = 0;
  v := v or A;
  WriteMem(addr, v);
end;


procedure TCPU_65C02.op_LSR_dp_idX;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_dp_idx_w(X);
  v := ReadMem(addr);
  t := int_LSR(v);
  WriteMem(addr, t);
end;

procedure TCPU_65C02.op_PHX;
begin
  push(X);
end;

procedure TCPU_65C02.op_PHY;
begin
  push(Y);
end;

procedure TCPU_65C02.op_PLX;
begin
  X := pull();
  UpdateNZ(X);
end;

procedure TCPU_65C02.op_PLY;
begin
  Y := pull();
  UpdateNZ(Y);
end;

end.
