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
unit uCPU_6502;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  uCPU,
  Classes, SysUtils;

type
  ReadIOCall = function(const address: byte): byte of object;
  WriteIOCall = procedure(const address: byte; const val: byte) of object;

const
  Flag_C = 0;
  Flag_Z = 1;
  Flag_I = 2;
  Flag_D = 3;
  Flag_B = 4;
  Flag_U = 5;
  Flag_V = 6;
  Flag_N = 7;

type

  E65xxFamily = (B6502, U6502, W65C02, R65C02);

  { TCPU_6502 }

  TCPU_6502 = class(TCPU_ClassA)
  protected
    DP_Base: iSize16;
    SP_Base: iSize16;
    IRQVector: iSize16;
    ResetVector: iSize16;
    NMIVector: iSize16;
  protected
    // 6502 Registers
    A: iSize8;
    X: iSize8;
    Y: iSize8;
    S: iSize8;
    Z: iSize8;
  private
    // Emulator hooks
  protected
    procedure UpdateNZ(const r: iSize8); inline;
    procedure UpdateNZC(const r: iSize8); inline;
    procedure UpdateNZV(const v, r: iSize8); inline;
  protected
  protected
    procedure int_ADC(const v: iSize8); inline;
    procedure int_SBC(const v: iSize8); inline;
    function int_LSR(const v: iSize8): iSize8; inline;
    function int_ROL(const v: iSize8): iSize8; inline;
    function int_ROR(const v: iSize8): iSize8; inline;
  protected
    procedure FlagsFromByte(const aByte: iSize8);
    function FlagsToByte: iSize8;
  protected
    procedure op_Hang; inline;
  protected // 6502 base opcodes
    procedure op_ADC_abs; inline;
    procedure op_ADC_abs_idX; inline;
    procedure op_ADC_abs_idY; inline;
    procedure op_ADC_dp; inline;
    procedure op_ADC_dp_idX; inline;
    procedure op_ADC_dp_idX_ind; inline;
    procedure op_ADC_dp_ind_idY; inline;
    procedure op_ADC_imm; inline;
    procedure op_AND_abs; inline;
    procedure op_AND_abs_idX; inline;
    procedure op_AND_abs_idY; inline;
    procedure op_AND_dp; inline;
    procedure op_AND_dp_idX; inline;
    procedure op_AND_dp_idX_ind; inline;
    procedure op_AND_dp_ind_idY; inline;
    procedure op_AND_imm; inline;
    procedure op_ASL_A; inline;
    procedure op_ASL_abs; inline;
    procedure op_ASL_abs_idX; inline;
    procedure op_ASL_dp; inline;
    procedure op_ASL_dp_idX; inline;
    procedure op_BIT_abs; inline;
    procedure op_BIT_dp; inline;
    procedure op_BCC_rel8; inline;
    procedure op_BCS_rel8; inline;
    procedure op_BEQ_rel8; inline;
    procedure op_BMI_rel8; inline;
    procedure op_BNE_rel8; inline;
    procedure op_BPL_rel8; inline;
    procedure op_BVC_rel8; inline;
    procedure op_BVS_rel8; inline;
    procedure op_BRK; inline;
    procedure op_CLC; inline;
    procedure op_CLD; inline;
    procedure op_CLI; inline;
    procedure op_CLV; inline;
    procedure op_CMP_abs; inline;
    procedure op_CMP_abs_idX; inline;
    procedure op_CMP_abs_idY; inline;
    procedure op_CMP_dp; inline;
    procedure op_CMP_dp_idX; inline;
    procedure op_CMP_dp_idX_ind; inline;
    procedure op_CMP_dp_ind_idY; inline;
    procedure op_CMP_imm; inline;
    procedure op_CPX_abs; inline;
    procedure op_CPX_dp; inline;
    procedure op_CPX_imm; inline;
    procedure op_CPY_abs; inline;
    procedure op_CPY_dp; inline;
    procedure op_CPY_imm; inline;
    procedure op_DEC_abs; inline;
    procedure op_DEC_abs_idX; inline;
    procedure op_DEC_dp; inline;
    procedure op_DEC_dp_idX; inline;
    procedure op_DEX; inline;
    procedure op_DEY; inline;
    procedure op_EOR_abs; inline;
    procedure op_EOR_abs_idX; inline;
    procedure op_EOR_abs_idY; inline;
    procedure op_EOR_dp; inline;
    procedure op_EOR_dp_idX; inline;
    procedure op_EOR_dp_idX_ind; inline;
    procedure op_EOR_dp_ind_idY; inline;
    procedure op_EOR_imm; inline;
    procedure op_INC_abs; inline;
    procedure op_INC_abs_idX; inline;
    procedure op_INC_dp; inline;
    procedure op_INC_dp_idX; inline;
    procedure op_INX; inline;
    procedure op_INY; inline;
    procedure op_JMP_abs; inline;
    procedure op_JMP_abs_ind_w; inline;
    procedure op_JSR_abs; inline;
    procedure op_LDA_abs; inline;
    procedure op_LDA_abs_idX; inline;
    procedure op_LDA_abs_idY; inline;
    procedure op_LDA_dp; inline;
    procedure op_LDA_dp_idX; inline;
    procedure op_LDA_dp_idX_ind; inline;
    procedure op_LDA_dp_ind_idY; inline;
    procedure op_LDA_imm; inline;
    procedure op_LDX_abs; inline;
    procedure op_LDX_abs_idY; inline;
    procedure op_LDX_dp; inline;
    procedure op_LDX_dp_idY; inline;
    procedure op_LDX_imm; inline;
    procedure op_LDY_abs; inline;
    procedure op_LDY_abs_idX; inline;
    procedure op_LDY_dp; inline;
    procedure op_LDY_dp_idX; inline;
    procedure op_LDY_imm; inline;
    procedure op_LSR_abs; inline;
    procedure op_LSR_abs_idX; inline;
    procedure op_LSR_dp; inline;
    procedure op_LSR; inline;
    procedure op_NOP; inline;
    procedure op_NOP_imm; inline;
    procedure op_ORA_abs; inline;
    procedure op_ORA_abs_idX; inline;
    procedure op_ORA_abs_idY; inline;
    procedure op_ORA_dp; inline;
    procedure op_ORA_dp_idX; inline;
    procedure op_ORA_dp_idX_ind; inline;
    procedure op_ORA_dp_ind_idY; inline;
    procedure op_ORA_imm; inline;
    procedure op_PHA; inline;
    procedure op_PHP; inline;
    procedure op_PLA; inline;
    procedure op_PLP; inline;
    procedure op_ROL_A; inline;
    procedure op_ROL_abs; inline;
    procedure op_ROL_abs_idX; inline;
    procedure op_ROL_dp; inline;
    procedure op_ROL_dp_idX; inline;
    procedure op_ROR_A; inline;
    procedure op_ROR_abs; inline;
    procedure op_ROR_abs_idX; inline;
    procedure op_ROR_dp; inline;
    procedure op_ROR_dp_idX; inline;
    procedure op_RTI; inline;
    procedure op_RTS; inline;
    procedure op_SBC_abs; inline;
    procedure op_SBC_abs_idX; inline;
    procedure op_SBC_abs_idY; inline;
    procedure op_SBC_dp; inline;
    procedure op_SBC_dp_idX; inline;
    procedure op_SBC_dp_idX_ind; inline;
    procedure op_SBC_dp_ind_idY; inline;
    procedure op_SBC_imm; inline;
    procedure op_SEC; inline;
    procedure op_SED; inline;
    procedure op_SEI; inline;
    procedure op_STA_abs; inline;
    procedure op_STA_abs_idX; inline;
    procedure op_STA_abs_idY; inline;
    procedure op_STA_dp; inline;
    procedure op_STA_dp_idX; inline;
    procedure op_STA_dp_idX_ind; inline;
    procedure op_STA_dp_ind_idY; inline;
    procedure op_STX_abs; inline;
    procedure op_STX_dp; inline;
    procedure op_STX_dp_idY; inline;
    procedure op_STY_abs; inline;
    procedure op_STY_dp; inline;
    procedure op_STY_dp_idX; inline;
    procedure op_TAX; inline;
    procedure op_TAY; inline;
    procedure op_TSX; inline;
    procedure op_TXA; inline;
    procedure op_TXS; inline;
    procedure op_TYA; inline;
  private
    procedure InitJAM();
    procedure Init6502();
  public
    constructor Create;
  public
    function ExecuteOpcode: POpcode; override;
    function Run(var addr: iSize16; steps: integer = -1; maxCycles: int64 = -1): integer; override;
    procedure Reset(); override;
  protected
    procedure UpdateCPUInfo(); override;
    procedure UpdateCPUStatus(fillExtra: boolean = True); override;
    procedure DoIRQ(int: integer); override;
  end;

implementation

constructor TCPU_6502.Create;
begin
  inherited Create;
  SetLength(OpCodes, 256);
  SP_Base := $0100;
  DP_Base := $0000;
  IRQVector := $FFFE;
  ResetVector := $FFFC;
  NMIVector := $FFFA;
  InitJAM();
  Init6502();
  Reset;
end;

procedure TCPU_6502.InitJAM();
var
  i: integer;
  JAM: ROpcode;
begin
  with JAM do begin
    code := @op_Hang;
    inst := 'JAM';
    fmt := 'JAM';
    group := Egroup.control;
    mode := Emode.imp;
    len := 1;
    cycle := 1;
  end;
  for i := 0 to 255 do begin
    OpCodes[i] := JAM;
  end;
end;

procedure TCPU_6502.Init6502();
begin
  {$include CPUTable_6502.inc}
end;

procedure TCPU_6502.Reset();
begin
  A := $00;
  X := $00;
  Y := $00;
  S := $00;
  Z := $00;
  PC := ResetAddress;
  F[Flag_C] := False;
  F[Flag_Z] := True;
  F[Flag_I] := True;
  F[Flag_D] := False;
  F[Flag_B] := True;
  F[Flag_U] := True;
  F[Flag_V] := False;
  F[Flag_N] := False;
  state := active;
  FIRQAllowed := False;
  FOpers := 0;
  FCycles := 0;
  NotifyReset;
end;

procedure TCPU_6502.UpdateCPUStatus(fillExtra: boolean = True);
var
  i: integer;
begin
  ;
  with FStatus do begin
    regs[0] := A;
    regs[1] := X;
    regs[2] := Y;
    regs[3] := S;
    regs[4] := PC;
    for i := 0 to 7 do begin
      flags[i] := F[i];
    end;
    if (fillExtra) then begin
      extras[0] := ReadMemPeek(PC);
      extras[1] := ReadMemPeek((PC + 1) and $FFFF);
      extras[2] := ReadMemPeek((PC + 2) and $FFFF);
      extras[3] := ReadMemPeek(SP_Base + S) + ReadMemPeek(SP_Base + ((S + 1) and $FF)) shl 8;
    end;
  end;
end;

procedure TCPU_6502.UpdateCPUInfo();
begin
  ;
  with FInfo do begin
    dataSize := 8;
    addrSize := 16;
    PCreg := 4;
    numRegs := 5;
    regsName := ['A', 'X', 'Y', 'S', 'PC'];
    regsSize := [1, 1, 1, 1, 2];
    numFlags := 8;
    flagsName := ['C', 'Z', 'I', 'D', 'B', '-', 'V', 'N'];
    numExtras := 4;
    extrasName := ['(PC)', '(PC+1)', '(PC+2)', '(S)'];
    extrasSize := [1, 1, 1, 2];
    littleEndian := True;
    numIRQs := 3;
    IRQsName := ['Reset', 'NMI', 'IRQ'];
    IRQsNMI := [True, True, False];
  end;
end;

procedure TCPU_6502.FlagsFromByte(const aByte: iSize8);
var
  i: integer;
begin
  for i := 0 to 7 do begin
    F[i] := (aByte and bit_val[i]) <> 0;
  end;
end;

function TCPU_6502.FlagsToByte: iSize8;
var
  i: integer;
begin
  Result := 0;
  for i := 0 to 7 do begin
    if F[i] then begin
      Result := Result or bit_val[i];
    end;
  end;
end;

procedure TCPU_6502.DoIRQ(int: integer);
var
  vec: iSize16;
begin
  if (state = wait) then begin
    state := active;
  end;
  ClearIRQ(int);
  WriteMemFast(SP_Base + S, (PC shr 8) and $FF);
  S := (S - 1) and $FF;
  WriteMemFast(SP_Base + S, (PC and $FF) and $FF);
  S := (S - 1) and $FF;
  WriteMemFast(SP_Base + S, FlagsToByte() and $FF);
  S := (S - 1) and $FF;
  case (int) of
    0: begin
      vec := ResetVector;
    end;
    1: begin
      vec := NMIVector;
    end;
    2: begin
      vec := IRQVector;
    end;
    else begin
      vec := ResetVector;
    end;
  end;
  PC := ReadMemFast(vec) + ReadMemFast(vec + 1) shl 8;
end;

procedure TCPU_6502.UpdateNZ(const r: iSize8); inline;
begin
  F[Flag_Z] := (r and $FF) = 0;
  F[Flag_N] := (r and $80) <> 0;
end;

procedure TCPU_6502.UpdateNZC(const r: iSize8); inline;
begin
  F[Flag_Z] := (r and $FF) = 0;
  F[Flag_N] := (r and $80) <> 0;
  F[Flag_C] := (r and $100) <> 0;
end;

procedure TCPU_6502.UpdateNZV(const v, r: iSize8); inline;
begin
  F[Flag_Z] := (r and $FF) = 0;
  F[Flag_N] := (v and $80) <> 0;
  F[Flag_V] := (v and $40) <> 0;
end;

procedure TCPU_6502.int_ADC(const v: iSize8); inline;
var
  t, c: iSize8;
begin
  c := bool_bit[F[Flag_C]];
  if not F[Flag_D] then begin
    t := A + v + c;
    F[Flag_V] := (((A xor v) and $80) = 0) and (((A xor t) and $80) <> 0);
    A := t and $FF;
    UpdateNZC(t);
  end
  else begin
    t := (A and $0F) + (v and $0F) + c;
    if t > $09 then begin
      t := t + $06;
    end;
    t := t + (A and $F0) + (v and $F0);
    F[Flag_V] := (((A xor v) and $80) = 0) and (((A xor t) and $80) <> 0);
    if t > $9F then begin
      t := t + $60;
    end;
    F[Flag_Z] := (t and $FF) = 0;
    F[Flag_N] := (t and $80) <> 0;
    F[Flag_C] := t > $FF;
    A := t and $FF;
  end;
end;

procedure TCPU_6502.int_SBC(const v: iSize8); inline;
var
  t, c: iSize8;
begin
  c := bool_not[F[Flag_C]];
  t := A - v - c;
  F[Flag_N] := (t and $80) <> 0;
  F[Flag_Z] := (t and $FF) = 0;
  F[Flag_V] := (((A xor t) and $80) <> 0) and (((A xor v) and $80) <> 0);
  F[Flag_C] := (t >= 0);
  if (F[Flag_D]) then begin
    if (((A and $0F) - c) < (v and $0F)) then begin
      t := t - $06;
    end;
    if t < 0 then begin
      t := t - $60;
    end;
  end;
  A := t and $FF;
end;

function TCPU_6502.int_LSR(const v: iSize8): iSize8; inline;
var
  t: iSize8;
begin
  F[Flag_C] := (v and $01) <> 0;
  t := v shr 1;
  F[Flag_Z] := (t and $FF) = 0;
  F[Flag_N] := False;
  Result := t;
end;

function TCPU_6502.int_ROL(const v: iSize8): iSize8; inline;
var
  t, c: iSize8;
begin
  c := bool_bit[F[Flag_C]];
  t := (v shl 1) or c;
  F[Flag_Z] := (t and $FF) = 0;
  F[Flag_N] := (t and $80) <> 0;
  F[Flag_C] := (t and $100) <> 0;
  Result := t and $FF;
end;

function TCPU_6502.int_ROR(const v: iSize8): iSize8; inline;
var
  t, c: iSize8;
begin
  c := bool_bit8[F[Flag_C]];
  F[Flag_C] := (v and $01) <> 0;
  t := (v shr 1) or c;
  F[Flag_Z] := (t and $FF) = 0;
  F[Flag_N] := (t and $80) = $80;
  Result := t;
end;

procedure TCPU_6502.op_Hang; inline;
begin
  state := stop;
  if assigned(OnHalt) then begin
    OnHalt;
  end;
  Inc(FCycles, 1);
end;

procedure TCPU_6502.op_ADC_abs; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_abs.inc}
  int_ADC(Data);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_ADC_abs_idY; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_absY.inc}
  int_ADC(Data);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_ADC_abs_idX; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_absX.inc}
  int_ADC(Data);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_ADC_dp; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_dp.inc}
  int_ADC(Data);
  Inc(FCycles, 3);
end;

procedure TCPU_6502.op_ADC_dp_idX; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_dpX.inc}
  int_ADC(Data);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_ADC_dp_idX_ind; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_(dpX).inc}
  int_ADC(Data);
  Inc(FCycles, 6);
end;


procedure TCPU_6502.op_ADC_dp_ind_idY; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_(dp)Y.inc}
  int_ADC(Data);
  Inc(FCycles, 5);
end;

procedure TCPU_6502.op_ADC_imm; inline;
var
  Data: iSize8;
begin
  {$include data_imm8.inc}
  int_ADC(Data);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_AND_abs; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_abs.inc}
  A := A and Data;
  UpdateNZ(A);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_AND_abs_idY; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_absY.inc}
  A := A and Data;
  UpdateNZ(A);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_AND_abs_idX; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_absX.inc}
  A := A and Data;
  UpdateNZ(A);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_AND_dp; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_dp.inc}
  A := A and Data;
  UpdateNZ(A);
  Inc(FCycles, 3);
end;

procedure TCPU_6502.op_AND_dp_idX; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_dpX.inc}
  A := A and Data;
  UpdateNZ(A);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_AND_dp_idX_ind; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_(dpX).inc}
  A := A and Data;
  UpdateNZ(A);
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_AND_dp_ind_idY; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_(dp)Y.inc}
  A := A and Data;
  UpdateNZ(A);
  Inc(FCycles, 5);
end;

procedure TCPU_6502.op_AND_imm; inline;
var
  Data: iSize8;
begin
  {$include data_imm8.inc}
  A := A and Data;
  UpdateNZ(A);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_ASL_A; inline;
var
  t: iSize8;
begin
  t := A shl 1;
  A := (t and $FF);
  UpdateNZC(t);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_ASL_abs; inline;
var
  addr: iSize16;
  Data: iSize8;
  t: iSize8;
begin
  {$include data_abs.inc}
  t := Data shl 1;
  WriteMemFast(addr, t and $FF);
  UpdateNZC(t);
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_ASL_abs_idX; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_absX.inc}
  t := Data shl 1;
  WriteMemFast(addr, t and $FF);
  UpdateNZC(t);
  Inc(FCycles, 7);
end;

procedure TCPU_6502.op_ASL_dp; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_dp.inc}
  t := Data shl 1;
  WriteMemFast(addr, t and $FF);
  UpdateNZC(t);
  Inc(FCycles, 5);
end;

procedure TCPU_6502.op_ASL_dp_idX; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_dpX.inc}
  t := Data shl 1;
  WriteMemFast(addr, t and $FF);
  UpdateNZC(t);
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_BIT_abs; inline;
var
  addr: iSize16;
  Data: iSize8;
  t: iSize8;
begin
  {$include data_abs.inc}
  t := A and Data;
  UpdateNZV(Data, t);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_BIT_dp; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_dp.inc}
  t := A and Data;
  UpdateNZV(Data, t);
  Inc(FCycles, 3);
end;

procedure TCPU_6502.op_BCC_rel8; inline;
var
  rel: iSize8;
begin
  rel := int8(ReadMemFast(PC));
  PC := (PC + 1) and $FFFF;
  if not F[Flag_C] then begin
    PC := (PC + rel) and $FFFF;
    Inc(FCycles, 3);
  end
  else begin
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_6502.op_BCS_rel8; inline;
var
  rel: iSize8;
begin
  rel := int8(ReadMemFast(PC));
  PC := (PC + 1) and $FFFF;
  if F[Flag_C] then begin
    PC := (PC + rel) and $FFFF;
    Inc(FCycles, 3);
  end
  else begin
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_6502.op_BEQ_rel8; inline;
var
  rel: iSize8;
begin
  rel := int8(ReadMemFast(PC));
  PC := (PC + 1) and $FFFF;
  if F[Flag_Z] then begin
    PC := (PC + rel) and $FFFF;
    Inc(FCycles, 3);
  end
  else begin
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_6502.op_BNE_rel8; inline;
var
  rel: iSize8;
begin
  rel := int8(ReadMemFast(PC));
  PC := (PC + 1) and $FFFF;
  if not F[Flag_Z] then begin
    PC := (PC + rel) and $FFFF;
    Inc(FCycles, 3);
  end
  else begin
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_6502.op_BMI_rel8; inline;
var
  rel: iSize8;
begin
  rel := int8(ReadMemFast(PC));
  PC := (PC + 1) and $FFFF;
  if F[Flag_N] then begin
    PC := (PC + rel) and $FFFF;
    Inc(FCycles, 3);
  end
  else begin
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_6502.op_BPL_rel8; inline;
var
  rel: iSize8;
begin
  rel := int8(ReadMemFast(PC));
  PC := (PC + 1) and $FFFF;
  if not F[Flag_N] then begin
    PC := (PC + rel) and $FFFF;
    Inc(FCycles, 3);
  end
  else begin
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_6502.op_BVC_rel8; inline;
var
  rel: iSize8;
begin
  rel := int8(ReadMemFast(PC));
  PC := (PC + 1) and $FFFF;
  if not F[Flag_V] then begin
    PC := (PC + rel) and $FFFF;
    Inc(FCycles, 3);
  end
  else begin
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_6502.op_BVS_rel8; inline;
var
  rel: iSize8;
begin
  rel := int8(ReadMemFast(PC));
  PC := (PC + 1) and $FFFF;
  if F[Flag_V] then begin
    PC := (PC + rel) and $FFFF;
    Inc(FCycles, 3);
  end
  else begin
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_6502.op_BRK; inline;
begin
  ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  WriteMemFast(SP_Base + S, (PC shr 8) and $FF);
  S := (S - 1) and $FF;
  WriteMemFast(SP_Base + S, (PC and $FF) and $FF);
  S := (S - 1) and $FF;
  F[Flag_B] := True;
  WriteMemFast(SP_Base + S, FlagsToByte() and $FF);
  S := (S - 1) and $FF;
  F[Flag_I] := True;
  Pc := (ReadMemFast(IRQVector + 1) shl 8) + ReadMemFast(IRQVector);
  Inc(FCycles, 7);
end;

procedure TCPU_6502.op_CLC; inline;
begin
  F[Flag_C] := False;
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_CLD; inline;
begin
  F[Flag_D] := False;
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_CLI; inline;
begin
  F[Flag_I] := False;
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_CLV; inline;
begin
  F[Flag_V] := False;
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_CMP_abs; inline;
var
  addr: iSize16;
  Data: iSize8;
  t: iSize8;
begin
  {$include data_abs.inc}
  t := A - Data;
  UpdateNZC(t);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_CMP_abs_idY; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_absY.inc}
  t := A - Data;
  UpdateNZC(t);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_CMP_abs_idX; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_absX.inc}
  t := A - Data;
  UpdateNZC(t);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_CMP_dp; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_dp.inc}
  t := A - Data;
  UpdateNZC(t);
  Inc(FCycles, 3);
end;

procedure TCPU_6502.op_CMP_dp_idX; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  t := A - Data;
  UpdateNZC(t);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_CMP_dp_idX_ind; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_(dpX).inc}
  t := A - Data;
  UpdateNZC(t);
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_CMP_dp_ind_idY; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_(dp)Y.inc}
  t := A - Data;
  UpdateNZC(t);
  Inc(FCycles, 5);
end;

procedure TCPU_6502.op_CMP_imm; inline;
var
  t, Data: iSize8;
begin
  {$include data_imm8.inc}
  t := A - Data;
  UpdateNZC(t);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_CPX_abs; inline;
var
  addr: iSize16;
  Data: iSize8;
  t: iSize8;
begin
  {$include data_abs.inc}
  t := X - Data;
  UpdateNZC(t);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_CPX_dp; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_dp.inc}
  t := X - Data;
  UpdateNZC(t);
  Inc(FCycles, 3);
end;

procedure TCPU_6502.op_CPX_imm; inline;
var
  t, Data: iSize8;
begin
  {$include data_imm8.inc}
  t := X - Data;
  UpdateNZC(t);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_CPY_abs; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_abs.inc}
  t := Y - Data;
  UpdateNZC(t);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_CPY_dp; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_dp.inc}
  t := Y - Data;
  UpdateNZC(t);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_CPY_imm; inline;
var
  t, Data: iSize8;
begin
  {$include data_imm8.inc}
  t := Y - Data;
  UpdateNZC(t);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_DEC_abs; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_abs.inc}
  t := Data - 1;
  WriteMemFast(addr, Data and $FF);
  UpdateNZ(t);
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_DEC_abs_idX; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_absX.inc}
  t := Data - 1;
  WriteMemFast(addr, t and $FF);
  UpdateNZ(t);
  Inc(FCycles, 7);
end;

procedure TCPU_6502.op_DEC_dp; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_dp.inc}
  t := Data - 1;
  WriteMemFast(addr, t and $FF);
  UpdateNZ(t);
  Inc(FCycles, 5);
end;

procedure TCPU_6502.op_DEC_dp_idX; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_dpX.inc}
  t := Data - 1;
  WriteMemFast(addr, t and $FF);
  UpdateNZ(t);
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_DEX; inline;
var
  t: iSize8;
begin
  t := X - 1;
  X := (t and $FF);
  UpdateNZ(t);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_DEY; inline;
var
  t: iSize8;
begin
  t := Y - 1;
  Y := (t and $FF);
  UpdateNZ(t);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_EOR_abs; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_abs.inc}
  A := A xor Data;
  UpdateNZ(A);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_EOR_abs_idY; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_absY.inc}
  A := A xor Data;
  UpdateNZ(A);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_EOR_abs_idX; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_absX.inc}
  A := A xor Data;
  UpdateNZ(A);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_EOR_dp; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_dp.inc}
  A := A xor Data;
  UpdateNZ(A);
  Inc(FCycles, 3);
end;

procedure TCPU_6502.op_EOR_dp_idX; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_dpX.inc}
  A := A xor Data;
  UpdateNZ(A);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_EOR_dp_idX_ind; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_(dpX).inc}
  A := A xor Data;
  UpdateNZ(A);
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_EOR_dp_ind_idY; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_(dp)Y.inc}
  A := A xor Data;
  UpdateNZ(A);
  Inc(FCycles, 5);
end;

procedure TCPU_6502.op_EOR_imm; inline;
var
  Data: iSize8;
begin
  {$include data_imm8.inc}
  A := A xor Data;
  UpdateNZ(A);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_INC_abs; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_abs.inc}
  t := Data + 1;
  WriteMemFast(addr, t and $FF);
  UpdateNZ(t);
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_INC_abs_idX; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_absX.inc}
  t := Data + 1;
  WriteMemFast(addr, t and $FF);
  UpdateNZ(t);
  Inc(FCycles, 7);
end;

procedure TCPU_6502.op_INC_dp; inline;
var
  t, Data: iSize8;
  addr: iSize16;
begin
  {$include data_dp.inc}
  t := Data + 1;
  WriteMemFast(addr, t and $FF);
  UpdateNZ(t);
  Inc(FCycles, 5);
end;

procedure TCPU_6502.op_INC_dp_idX; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_dpX.inc}
  t := Data + 1;
  WriteMemFast(addr, t and $FF);
  UpdateNZ(t);
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_INX; inline;
var
  t: iSize8;
begin
  t := X + 1;
  X := (t and $FF);
  UpdateNZ(t);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_INY; inline;
var
  t: iSize8;
begin
  t := Y + 1;
  Y := (t and $FF);
  UpdateNZ(t);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_JMP_abs; inline;
var
  addr: iSize16;
begin
  {$include PC_imm16.inc}
  Inc(FCycles, 3);
end;

procedure TCPU_6502.op_JMP_abs_ind_w; inline;
var
  addr: iSize16;
begin
  {$include addr_(abs)_W.inc}
  PC := addr;
  Inc(FCycles, 5);
end;

procedure TCPU_6502.op_JSR_abs; inline;
var
  addr: iSize16;
begin
  {$include addr_abs.inc}
  PC := (PC - 1) and $FFFF;
  WriteMemFast(SP_Base + S, (PC shr 8) and $FF);
  S := (S - 1) and $FF;
  WriteMemFast(SP_Base + S, (PC and $FF) and $FF);
  S := (S - 1) and $FF;
  PC := addr;
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_LDA_abs; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_abs.inc}
  A := Data;
  UpdateNZ(A);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_LDA_abs_idY; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_absY.inc}
  A := Data;
  UpdateNZ(A);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_LDA_abs_idX; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_absX.inc}
  A := Data;
  UpdateNZ(A);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_LDA_dp; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_dp.inc}
  A := Data;
  UpdateNZ(A);
  Inc(FCycles, 3);
end;

procedure TCPU_6502.op_LDA_dp_idX; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_dpX.inc}
  A := Data;
  UpdateNZ(A);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_LDA_dp_idX_ind; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_(dpX).inc}
  A := Data;
  UpdateNZ(A);
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_LDA_dp_ind_idY; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_(dp)Y.inc}
  A := Data;
  UpdateNZ(A);
  Inc(FCycles, 5);
end;

procedure TCPU_6502.op_LDA_imm; inline;
var
  Data: iSize8;
begin
  {$include data_imm8.inc}
  A := Data;
  UpdateNZ(A);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_LDX_abs; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_abs.inc}
  X := Data;
  UpdateNZ(X);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_LDX_abs_idY; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_absY.inc}
  X := Data;
  UpdateNZ(X);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_LDX_dp; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_dp.inc}
  addr := ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  addr := DP_Base + addr;
  X := Data;
  UpdateNZ(X);
  Inc(FCycles, 3);
end;

procedure TCPU_6502.op_LDX_dp_idY; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_dpY.inc}
  X := Data;
  UpdateNZ(X);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_LDX_imm; inline;
var
  Data: iSize8;
begin
  {$include data_imm8.inc}
  X := Data;
  UpdateNZ(X);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_LDY_abs; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_abs.inc}
  Y := Data;
  UpdateNZ(Y);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_LDY_abs_idX; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_absX.inc}
  Y := Data;
  UpdateNZ(Y);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_LDY_dp; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_dp.inc}
  Y := Data;
  UpdateNZ(Y);
  Inc(FCycles, 3);
end;

procedure TCPU_6502.op_LDY_dp_idX; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_dpX.inc}
  Y := Data;
  UpdateNZ(Y);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_LDY_imm; inline;
var
  Data: iSize8;
begin
  {$include data_imm8.inc}
  Y := Data;
  UpdateNZ(Y);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_LSR_abs; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_abs.inc}
  t := int_LSR(Data);
  WriteMemFast(addr, t);
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_LSR_abs_idX; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_absX.inc}
  t := int_LSR(Data);
  WriteMemFast(addr, t);
  Inc(FCycles, 7);
end;

procedure TCPU_6502.op_LSR_dp; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_dp.inc}
  t := int_LSR(Data);
  WriteMemFast(addr, t);
  Inc(FCycles, 5);
end;

procedure TCPU_6502.op_LSR; inline;
begin
  A := int_LSR(A);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_NOP; inline;
begin
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_NOP_imm; inline;
var
  Data: iSize8;
begin
  {$include data_imm8.inc}
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_ORA_abs; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_abs.inc}
  A := A or Data;
  UpdateNZ(A);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_ORA_abs_idY; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_absY.inc}
  A := A or Data;
  UpdateNZ(A);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_ORA_abs_idX; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_absX.inc}
  A := A or Data;
  UpdateNZ(A);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_ORA_dp; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_dp.inc}
  A := A or Data;
  UpdateNZ(A);
  Inc(FCycles, 3);
end;

procedure TCPU_6502.op_ORA_dp_idX; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_dpX.inc}
  A := A or Data;
  UpdateNZ(A);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_ORA_dp_idX_ind; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_(dpX).inc}
  A := A or Data;
  UpdateNZ(A);
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_ORA_dp_ind_idY; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_(dp)Y.inc}
  A := A or Data;
  UpdateNZ(A);
  Inc(FCycles, 5);
end;

procedure TCPU_6502.op_ORA_imm; inline;
var
  Data: iSize8;
begin
  {$include data_imm8.inc}
  A := A or Data;
  UpdateNZ(A);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_PHA; inline;
begin
  WriteMemFast(SP_Base + S, A and $FF);
  S := (S - 1) and $FF;
  Inc(FCycles, 3);
end;

procedure TCPU_6502.op_PHP; inline;
begin
  WriteMemFast(SP_Base + S, FlagsToByte() and $FF);
  S := (S - 1) and $FF;
  Inc(FCycles, 3);
end;

procedure TCPU_6502.op_PLA; inline;
begin
  S := (S + 1) and $FF;
  A := ReadMemFast(SP_Base + S);
  UpdateNZ(A);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_PLP; inline;
begin
  S := (S + 1) and $FF;
  FlagsFromByte(ReadMemFast(SP_Base + S));
  F[Flag_U] := True;
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_ROL_abs; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_abs.inc}
  t := int_ROL(Data);
  WriteMemFast(addr, t);
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_ROL_abs_idX; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_absX.inc}
  t := int_ROL(Data);
  WriteMemFast(addr, t);
  Inc(FCycles, 7);
end;

procedure TCPU_6502.op_ROL_dp; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_dp.inc}
  t := int_ROL(Data);
  WriteMemFast(addr, t);
  Inc(FCycles, 5);
end;

procedure TCPU_6502.op_ROL_dp_idX; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_dpX.inc}
  t := int_ROL(Data);
  WriteMemFast(addr, t);
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_ROL_A; inline;
begin
  A := int_ROL(A);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_ROR_abs; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_abs.inc}
  t := int_ROR(Data);
  WriteMemFast(addr, t);
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_ROR_abs_idX; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_absY.inc}
  t := int_ROR(Data);
  WriteMemFast(addr, t);
  Inc(FCycles, 7);
end;

procedure TCPU_6502.op_ROR_dp; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_dp.inc}
  t := int_ROR(Data);
  WriteMemFast(addr, t);
  Inc(FCycles, 5);
end;

procedure TCPU_6502.op_ROR_dp_idX; inline;
var
  addr: iSize16;
  t, Data: iSize8;
begin
  {$include data_dpX.inc}
  t := int_ROR(Data);
  WriteMemFast(addr, t);
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_ROR_A; inline;
begin
  A := int_ROR(A);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_RTI; inline;
begin
  S := (S + 1) and $FF;
  FlagsFromByte(ReadMemFast(SP_Base + S));
  S := (S + 1) and $FF;
  PC := ReadMemFast(SP_Base + S);
  S := (S + 1) and $FF;
  PC := PC + ReadMemFast(SP_Base + S) shl 8;
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_RTS; inline;
begin
  S := (S + 1) and $FF;
  PC := ReadMemFast(SP_Base + S);
  S := (S + 1) and $FF;
  PC := PC + ReadMemFast(SP_Base + S) shl 8;
  PC := (PC + 1) and $FFFF;
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_SBC_abs; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_abs.inc}
  int_SBC(Data);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_SBC_abs_idY; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_absY.inc}
  int_SBC(Data);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_SBC_abs_idX; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_absX.inc}
  int_SBC(Data);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_SBC_dp; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_dp.inc}
  int_SBC(Data);
  Inc(FCycles, 3);
end;

procedure TCPU_6502.op_SBC_dp_idX; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_dpX.inc}
  int_SBC(Data);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_SBC_dp_idX_ind; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_(dpX).inc}
  int_SBC(Data);
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_SBC_dp_ind_idY; inline;
var
  addr: iSize16;
  Data: iSize8;
begin
  {$include data_(dp)Y.inc}
  int_SBC(Data);
  Inc(FCycles, 5);
end;

procedure TCPU_6502.op_SBC_imm; inline;
var
  Data: iSize8;
begin
  {$include data_imm8.inc}
  int_SBC(Data);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_SEC; inline;
begin
  F[Flag_C] := True;
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_SED; inline;
begin
  F[Flag_D] := True;
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_SEI; inline;
begin
  F[Flag_I] := True;
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_STA_abs; inline;
var
  addr: iSize16;
begin
  {$include addr_abs.inc}
  WriteMemFast(addr, A);
  Inc(FCycles, 3);
end;

procedure TCPU_6502.op_STA_abs_idY; inline;
var
  addr: iSize16;
begin
  {$include addr_absY.inc}
  WriteMemFast(addr, A);
  Inc(FCycles, 5);
end;

procedure TCPU_6502.op_STA_abs_idX; inline;
var
  addr: iSize16;
begin
  {$include addr_absX.inc}
  WriteMemFast(addr, A);
  Inc(FCycles, 5);
end;

procedure TCPU_6502.op_STA_dp; inline;
var
  addr: iSize16;
begin
  {$include addr_dp.inc}
  WriteMemFast(addr, A);
  Inc(FCycles, 3);
end;

procedure TCPU_6502.op_STA_dp_idX; inline;
var
  addr: iSize16;
begin
  {$include addr_dpX.inc}
  WriteMemFast(addr, A);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_STA_dp_idX_ind; inline;
var
  addr: iSize16;
begin
  {$include addr_(dpX).inc}
  WriteMemFast(addr, A);
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_STA_dp_ind_idY; inline;
var
  addr: iSize16;
begin
  {$include addr_(dp)Y.inc}
  WriteMemFast(addr, A);
  Inc(FCycles, 6);
end;

procedure TCPU_6502.op_STX_abs; inline;
var
  addr: iSize16;
begin
  {$include addr_abs.inc}
  WriteMemFast(addr, X);
  Inc(FCycles, 3);
end;

procedure TCPU_6502.op_STX_dp; inline;
var
  addr: iSize16;
begin
  {$include addr_dp.inc}
  WriteMemFast(addr, X);
  Inc(FCycles, 3);
end;

procedure TCPU_6502.op_STX_dp_idY; inline;
var
  addr: iSize16;
begin
  {$include addr_dpY.inc}
  WriteMemFast(addr, X);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_STY_abs; inline;
var
  addr: iSize16;
begin
  {$include addr_abs.inc}
  WriteMemFast(addr, Y);
  Inc(FCycles, 3);
end;

procedure TCPU_6502.op_STY_dp; inline;
var
  addr: iSize16;
begin
  {$include addr_dp.inc}
  WriteMemFast(addr, Y);
  Inc(FCycles, 3);
end;

procedure TCPU_6502.op_STY_dp_idX; inline;
var
  addr: iSize16;
begin
  {$include addr_dpX.inc}
  WriteMemFast(addr, Y);
  Inc(FCycles, 4);
end;

procedure TCPU_6502.op_TAX; inline;
begin
  X := A;
  UpdateNZ(X);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_TAY; inline;
begin
  Y := A;
  UpdateNZ(Y);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_TSX; inline;
begin
  X := S;
  UpdateNZ(X);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_TXA; inline;
begin
  A := X;
  UpdateNZ(A);
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_TXS; inline;
begin
  S := X;
  Inc(FCycles, 2);
end;

procedure TCPU_6502.op_TYA; inline;
begin
  A := Y;
  UpdateNZ(A);
  Inc(FCycles, 2);
end;

function TCPU_6502.ExecuteOpcode: POpcode;
var
  opcode: iSize8;
begin
  {$include CPUClassExecuteOpcode_Header.inc}
  {$include CPUDispatch_6502.inc}
  {$include CPUClassExecuteOpcode_Footer.inc}
end;

function TCPU_6502.Run(var addr: iSize16; steps: integer = -1; maxCycles: int64 = -1): integer;
var
  opcode: iSize8;
  batch, remaining: integer;
  running: boolean;
begin
  {$include CPUClassRun_Header.inc}
  {$include CPUDispatch_6502.inc}
  {$include CPUClassRun_Footer.inc}
end;

end.
