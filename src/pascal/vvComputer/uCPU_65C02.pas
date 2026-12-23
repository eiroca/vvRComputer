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
    constructor CreateBase;
    function addr_abs_idx_ind(const idx: iSize8): iSize16; inline;
    function data_abs_idx_ind(const idx: iSize8): iSize16; inline;
    function addr_dp_ind(): iSize16; inline;
    function data_dp_ind(): iSize8; inline;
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
  nextPump: QWord;
  opcode: iSize8;
  batch, remaining: integer;
  running: boolean;
begin
  {$include CPUClassRun_Header.inc}
  {$include CPUDispatch_65C02.inc}
  {$include CPUClassRun_Footer.inc}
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

procedure TCPU_65C02.op_STP;
begin
  state := stop;
end;

procedure TCPU_65C02.op_WAI;
begin
  state := wait;
end;

function TCPU_65C02.addr_abs_idx_ind(const idx: iSize8): iSize16;
var
  b1, b2: iSize8;
  addr: iSize16;
begin
  b1 := MemRead(PC);
  PC := (PC + 1) and $FFFF;
  b2 := MemRead(PC);
  PC := (PC + 1) and $FFFF;
  addr := (b1 + b2 shl 8 + idx) and $FFFF;
  Result := MemRead(addr) + MemRead((addr + 1) and $FFFF) shl 8;
end;

{ TCPU_65C02 }


function TCPU_65C02.data_abs_idx_ind(const idx: iSize8): iSize16;
var
  addr: iSize16;
begin
  addr := addr_abs_idx_ind(idx);
  Result := MemRead(addr);
end;

function TCPU_65C02.addr_dp_ind(): iSize16;
var
  b1: iSize8;
  add1, add2: iSize16;
begin
  b1 := MemRead(PC);
  PC := (PC + 1) and $FFFF;
  add1 := DP_Base + b1;
  add2 := (add1 and $FF00) + ((add1 + 1) and $FF);
  Result := MemRead(add1) + MemRead(add2) shl 8;
end;

function TCPU_65C02.data_dp_ind(): iSize8;
var
  addr: iSize16;
begin
  addr := addr_dp_ind();
  Result := MemRead(addr);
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
  MemWrite(addr, A);
end;

procedure TCPU_65C02.op_STZ_abs;
var
  addr: iSize16;
begin
  addr := addr_abs();
  MemWrite(addr, Z);
end;

procedure TCPU_65C02.op_STZ_abs_idX;
var
  addr: iSize16;
begin
  addr := addr_abs_idx(X);
  MemWrite(addr, Z);
end;

procedure TCPU_65C02.op_STZ_dp;
var
  addr: iSize16;
begin
  addr := addr_dp();
  MemWrite(addr, Z);
end;

procedure TCPU_65C02.op_STZ_dp_idX;
var
  addr: iSize16;
begin
  addr := addr_dp_idx_w(X);
  MemWrite(addr, Z);
end;

procedure TCPU_65C02.op_TRB_abs;
var
  v: iSize8;
  addr: iSize16;
begin
  addr := addr_abs();
  v := MemRead(addr);
  F[Flag_Z] := (v and A) = 0;
  v := v and (not A);
  MemWrite(addr, v);
end;

procedure TCPU_65C02.op_TRB_dp;
var
  v: iSize8;
  addr: iSize16;
begin
  addr := addr_dp();
  v := MemRead(addr);
  F[Flag_Z] := (v and A) = 0;
  v := v and (not A);
  MemWrite(addr, v);
end;

procedure TCPU_65C02.op_TSB_abs;
var
  v: iSize8;
  addr: iSize16;
begin
  addr := addr_abs();
  v := MemRead(addr);
  F[Flag_Z] := (v and A) = 0;
  v := v or A;
  MemWrite(addr, v);
end;

procedure TCPU_65C02.op_TSB_dp;
var
  v: iSize8;
  addr: iSize16;
begin
  addr := addr_dp();
  v := MemRead(addr);
  F[Flag_Z] := (v and A) = 0;
  v := v or A;
  MemWrite(addr, v);
end;


procedure TCPU_65C02.op_LSR_dp_idX;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_dp_idx_w(X);
  v := MemRead(addr);
  t := int_LSR(v);
  MemWrite(addr, t);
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
