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

  E6502Family = (B6502, U6502, W65C02, R65C02);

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
    function addr_abs(): iSize16; inline;
    function data_abs(): iSize8; inline;
    function addr_abs_ind_c(): iSize16; inline;
    function data_abs_ind_c(): iSize16; inline;
    function addr_abs_ind_w(): iSize16; inline;
    function data_abs_ind_w(): iSize16; inline;
    function addr_abs_idx(const idx: iSize8): iSize16; inline;
    function data_abs_idx(const idx: iSize8): iSize8; inline;
    function addr_dp(): iSize16; inline;
    function data_dp(): iSize8; inline;
    function addr_dp_ind_idx_w(const idx: iSize8): iSize16; inline;
    function data_dp_ind_idx_w(const idx: iSize8): iSize8; inline;
    function addr_dp_idx_w(const idx: iSize8): iSize16; inline;
    function data_dp_idx_w(const idx: iSize8): iSize8; inline;
    function addr_dp_idx_ind_w(const idx: iSize8): iSize16; inline;
    function data_dp_idx_ind_w(const idx: iSize8): iSize8; inline;
  protected
    procedure UpdateNZ(const r: iSize8); inline;
    procedure UpdateNZC(const r: iSize8); inline;
    procedure UpdateNZV(const v, r: iSize8); inline;
  protected
    procedure push_PC(); inline;
    procedure pull_PC(); inline;
    procedure push(v: iSize8); inline;
    function pull(): iSize8; inline;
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
    function Run(var addr: iSize16; steps: integer = -1): integer; override;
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

function TCPU_6502.ExecuteOpcode: POpcode;
var
  opcode: iSize8;
begin
  {$include CPUClassExecuteOpcode_Header.inc}
  {$include CPUDispatch_6502.inc}
  {$include CPUClassExecuteOpcode_Footer.inc}
end;

function TCPU_6502.Run(var addr: iSize16; steps: integer = -1): integer;
var
  nextPump: QWord;
  opcode: iSize8;
  batch, remaining: integer;
  running: boolean;
begin
  {$include CPUClassRun_Header.inc}
  {$include CPUDispatch_6502.inc}
  {$include CPUClassRun_Footer.inc}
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
  PC := $0000;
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
      extras[0] := MemRead(PC);
      extras[1] := MemRead((PC + 1) and $FFFF);
      extras[2] := MemRead((PC + 2) and $FFFF);
      extras[3] := MemRead(SP_Base + S) + MemRead(SP_Base + ((S + 1) and $FF)) shl 8;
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

procedure TCPU_6502.push_PC();
begin
  push(PC shr 8);
  push(PC and $FF);
end;

procedure TCPU_6502.pull_PC();
var
  b1, b2: iSize8;
begin
  b1 := pull();
  b2 := pull();
  PC := b1 + b2 shl 8;
end;

procedure TCPU_6502.push(v: iSize8);
begin
  MemWrite(SP_Base + S, v and $FF);
  S := (S - 1) and $FF;
end;

function TCPU_6502.pull(): iSize8;
begin
  S := (S + 1) and $FF;
  Result := MemRead(SP_Base + S);
end;

procedure TCPU_6502.DoIRQ(int: integer);
var
  vec: iSize16;
begin
  if (state = wait) then begin
    state := active;
  end;
  ClearIRQ(int);
  push_PC();
  push(FlagsToByte());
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
  end;
  PC := MemRead(vec) + MemRead(vec + 1) shl 8;
end;

procedure TCPU_6502.UpdateNZ(const r: iSize8);
begin
  F[Flag_Z] := (r and $FF) = 0;
  F[Flag_N] := (r and $80) <> 0;
end;

procedure TCPU_6502.UpdateNZC(const r: iSize8);
begin
  F[Flag_Z] := (r and $FF) = 0;
  F[Flag_N] := (r and $80) <> 0;
  F[Flag_C] := (r and $100) <> 0;
end;

procedure TCPU_6502.UpdateNZV(const v, r: iSize8);
begin
  F[Flag_Z] := (r and $FF) = 0;
  F[Flag_N] := (v and $80) <> 0;
  F[Flag_V] := (v and $40) <> 0;
end;

function TCPU_6502.addr_abs(): iSize16;
var
  b1, b2: iSize8;
begin
  b1 := MemRead(PC);
  PC := (PC + 1) and $FFFF;
  b2 := MemRead(PC);
  PC := (PC + 1) and $FFFF;
  Result := b1 + b2 shl 8;
end;

function TCPU_6502.data_abs(): iSize8;
var
  addr: iSize16;
begin
  addr := addr_abs();
  Result := MemRead(addr);
end;

function TCPU_6502.addr_abs_ind_c(): iSize16;
var
  b1, b2: iSize8;
  add1, add2: iSize16;
begin
  b1 := MemRead(PC);
  PC := (PC + 1) and $FFFF;
  b2 := MemRead(PC);
  PC := (PC + 1) and $FFFF;
  add1 := b2 shl 8 + b1;
  add2 := (add1 + 1) and $FFFF;
  Result := MemRead(add1) + MemRead(add2) shl 8;
end;

function TCPU_6502.data_abs_ind_c(): iSize16;
var
  addr: iSize16;
begin
  addr := addr_abs_ind_c();
  Result := MemRead(addr);
end;

function TCPU_6502.addr_abs_ind_w(): iSize16;
var
  b1, b2: iSize8;
  addr, add1, add2: iSize16;
begin
  b1 := MemRead(PC);
  PC := (PC + 1) and $FFFF;
  b2 := MemRead(PC);
  PC := (PC + 1) and $FFFF;
  addr := b2 shl 8;
  add1 := addr + b1;
  add2 := addr + ((b1 + 1) and $FF);
  Result := MemRead(add1) + MemRead(add2) shl 8;
end;

function TCPU_6502.data_abs_ind_w(): iSize16;
var
  addr: iSize16;
begin
  addr := addr_abs_ind_w();
  Result := MemRead(addr);
end;

function TCPU_6502.addr_abs_idx(const idx: iSize8): iSize16;
var
  b1, b2: iSize8;
begin
  b1 := MemRead(PC);
  PC := (PC + 1) and $FFFF;
  b2 := MemRead(PC);
  PC := (PC + 1) and $FFFF;
  Result := (b1 + b2 shl 8 + idx) and $FFFF;
end;

function TCPU_6502.data_abs_idx(const idx: iSize8): iSize8;
var
  addr: iSize16;
begin
  addr := addr_abs_idx(idx);
  Result := MemRead(addr);
end;

function TCPU_6502.addr_dp(): iSize16;
var
  b1: iSize8;
begin
  b1 := MemRead(PC);
  PC := (PC + 1) and $FFFF;
  Result := DP_Base + b1;
end;

function TCPU_6502.data_dp(): iSize8;
var
  addr: iSize16;
begin
  addr := addr_dp();
  Result := MemRead(addr);
end;

function TCPU_6502.addr_dp_ind_idx_w(const idx: iSize8): iSize16;
var
  b1: iSize8;
  add1, add2: iSize16;
begin
  b1 := MemRead(PC);
  PC := (PC + 1) and $FFFF;
  add1 := DP_Base + b1;
  add2 := (add1 and $FF00) + ((add1 + 1) and $FF);
  Result := (MemRead(add1) + MemRead(add2) shl 8 + idx) and $FFFF;
end;

function TCPU_6502.data_dp_ind_idx_w(const idx: iSize8): iSize8;
var
  addr: iSize16;
begin
  addr := addr_dp_ind_idx_w(idx);
  Result := MemRead(addr);
end;

function TCPU_6502.addr_dp_idx_w(const idx: iSize8): iSize16;
var
  b1: iSize8;
begin
  b1 := MemRead(PC);
  PC := (PC + 1) and $FFFF;
  Result := DP_Base + (b1 + idx) and $FF;
end;

function TCPU_6502.data_dp_idx_w(const idx: iSize8): iSize8;
var
  addr: iSize16;
begin
  addr := addr_dp_idx_w(idx);
  Result := MemRead(addr);
end;

function TCPU_6502.addr_dp_idx_ind_w(const idx: iSize8): iSize16;
var
  b1: iSize8;
  add1, add2: iSize16;
begin
  b1 := MemRead(PC);
  PC := (PC + 1) and $FFFF;
  add1 := DP_Base + (b1 + idx) and $FF;
  add2 := (add1 and $FF00) + ((add1 + 1) and $FF);
  Result := MemRead(add1) + MemRead(add2) shl 8;
end;

function TCPU_6502.data_dp_idx_ind_w(const idx: iSize8): iSize8;
var
  addr: iSize16;
begin
  addr := addr_dp_idx_ind_w(idx);
  Result := MemRead(addr);
end;

procedure TCPU_6502.int_ADC(const v: iSize8);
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

procedure TCPU_6502.int_SBC(const v: iSize8);
var
  t, c: iSize8;
begin
  c := negbool_bit[F[Flag_C]];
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

function TCPU_6502.int_LSR(const v: iSize8): iSize8;
var
  t: iSize8;
begin
  F[Flag_C] := (v and $01) <> 0;
  t := v shr 1;
  F[Flag_Z] := (t and $FF) = 0;
  F[Flag_N] := False;
  Result := t;
end;

function TCPU_6502.int_ROL(const v: iSize8): iSize8;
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

function TCPU_6502.int_ROR(const v: iSize8): iSize8;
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

procedure TCPU_6502.op_Hang;
begin
  state := stop;
  if assigned(OnHalt) then begin
    OnHalt;
  end;
end;

procedure TCPU_6502.op_ADC_abs;
var
  v: iSize8;
begin
  v := data_abs();
  int_ADC(v);
end;

procedure TCPU_6502.op_ADC_abs_idY;
var
  v: iSize8;
begin
  v := data_abs_idx(Y);
  int_ADC(v);
end;

procedure TCPU_6502.op_ADC_abs_idX;
var
  v: iSize8;
begin
  v := data_abs_idx(X);
  int_ADC(v);
end;

procedure TCPU_6502.op_ADC_dp;
var
  v: iSize8;
begin
  v := data_dp();
  int_ADC(v);
end;

procedure TCPU_6502.op_ADC_dp_idX;
var
  v: iSize8;
begin
  v := data_dp_idx_w(X);
  int_ADC(v);
end;

procedure TCPU_6502.op_ADC_dp_idX_ind;
var
  v: iSize8;
begin
  v := data_dp_idx_ind_w(X);
  int_ADC(v);
end;


procedure TCPU_6502.op_ADC_dp_ind_idY;
var
  v: iSize8;
begin
  v := data_dp_ind_idx_w(Y);
  int_ADC(v);
end;

procedure TCPU_6502.op_ADC_imm;
var
  v: iSize8;
begin
  v := imm8();
  int_ADC(v);
end;

procedure TCPU_6502.op_AND_abs;
var
  v: iSize8;
begin
  v := data_abs();
  A := A and v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_AND_abs_idY;
var
  v: iSize8;
begin
  v := data_abs_idx(Y);
  A := A and v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_AND_abs_idX;
var
  v: iSize8;
begin
  v := data_abs_idx(X);
  A := A and v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_AND_dp;
var
  v: iSize8;
begin
  v := data_dp();
  A := A and v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_AND_dp_idX;
var
  v: iSize8;
begin
  v := data_dp_idx_w(X);
  A := A and v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_AND_dp_idX_ind;
var
  v: iSize8;
begin
  v := data_dp_idx_ind_w(X);
  A := A and v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_AND_dp_ind_idY;
var
  v: iSize8;
begin
  v := data_dp_ind_idx_w(Y);
  A := A and v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_AND_imm;
var
  v: iSize8;
begin
  v := imm8();
  A := A and v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_ASL_A;
var
  t: iSize8;
begin
  t := A shl 1;
  A := (t and $FF);
  UpdateNZC(t);
end;

procedure TCPU_6502.op_ASL_abs;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_abs();
  v := MemRead(addr);
  t := v shl 1;
  MemWrite(addr, t and $FF);
  UpdateNZC(t);
end;

procedure TCPU_6502.op_ASL_abs_idX;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_abs_idx(X);
  v := MemRead(addr);
  t := v shl 1;
  MemWrite(addr, t and $FF);
  UpdateNZC(t);
end;

procedure TCPU_6502.op_ASL_dp;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_dp();
  v := MemRead(addr);
  t := v shl 1;
  MemWrite(addr, t and $FF);
  UpdateNZC(t);
end;

procedure TCPU_6502.op_ASL_dp_idX;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_dp_idx_w(X);
  v := MemRead(addr);
  t := v shl 1;
  MemWrite(addr, t and $FF);
  UpdateNZC(t);
end;

procedure TCPU_6502.op_BIT_abs;
var
  t, v: iSize8;
begin
  v := data_abs();
  t := A and v;
  UpdateNZV(v, t);
end;

procedure TCPU_6502.op_BIT_dp;
var
  t, v: iSize8;
begin
  v := data_dp();
  t := A and v;
  UpdateNZV(v, t);
end;

procedure TCPU_6502.op_BCC_rel8;
var
  rel: iSize8;
begin
  rel := rel8();
  if not F[Flag_C] then begin
    PC := (PC + rel) and $FFFF;
    Inc(FCycles, 1);
  end;
end;

procedure TCPU_6502.op_BCS_rel8;
var
  rel: iSize8;
begin
  rel := rel8();
  if F[Flag_C] then begin
    PC := (PC + rel) and $FFFF;
    Inc(FCycles, 1);
  end;
end;

procedure TCPU_6502.op_BEQ_rel8;
var
  rel: iSize8;
begin
  rel := rel8();
  if F[Flag_Z] then begin
    PC := (PC + rel) and $FFFF;
    Inc(FCycles, 1);
  end;
end;

procedure TCPU_6502.op_BNE_rel8;
var
  rel: iSize8;
begin
  rel := rel8();
  if not F[Flag_Z] then begin
    PC := (PC + rel) and $FFFF;
    Inc(FCycles, 1);
  end;
end;

procedure TCPU_6502.op_BMI_rel8;
var
  rel: iSize8;
begin
  rel := rel8();
  if F[Flag_N] then begin
    PC := (PC + rel) and $FFFF;
    Inc(FCycles, 1);
  end;
end;

procedure TCPU_6502.op_BPL_rel8;
var
  rel: iSize8;
begin
  rel := rel8();
  if not F[Flag_N] then begin
    PC := (PC + rel) and $FFFF;
    Inc(FCycles, 1);
  end;
end;

procedure TCPU_6502.op_BVC_rel8;
var
  rel: iSize8;
begin
  rel := rel8();
  if not F[Flag_V] then begin
    PC := (PC + rel) and $FFFF;
    Inc(FCycles, 1);
  end;
end;

procedure TCPU_6502.op_BVS_rel8;
var
  rel: iSize8;
begin
  rel := rel8();
  if F[Flag_V] then begin
    PC := (PC + rel) and $FFFF;
    Inc(FCycles, 1);
  end;
end;

procedure TCPU_6502.op_BRK;
begin
  imm8();
  push_PC();
  F[Flag_B] := True;
  push(FlagsToByte());
  F[Flag_I] := True;
  Pc := (MemRead(IRQVector + 1) shl 8) + MemRead(IRQVector);
end;

procedure TCPU_6502.op_CLC;
begin
  F[Flag_C] := False;
end;

procedure TCPU_6502.op_CLD;
begin
  F[Flag_D] := False;
end;

procedure TCPU_6502.op_CLI;
begin
  F[Flag_I] := False;
end;

procedure TCPU_6502.op_CLV;
begin
  F[Flag_V] := False;
end;

procedure TCPU_6502.op_CMP_abs;
var
  t, v: iSize8;
begin
  v := data_abs();
  t := A - v;
  UpdateNZC(t);
end;

procedure TCPU_6502.op_CMP_abs_idY;
var
  t, v: iSize8;
begin
  v := data_abs_idx(Y);
  t := A - v;
  UpdateNZC(t);
end;

procedure TCPU_6502.op_CMP_abs_idX;
var
  t, v: iSize8;
begin
  v := data_abs_idx(X);
  t := A - v;
  UpdateNZC(t);
end;

procedure TCPU_6502.op_CMP_dp;
var
  t, v: iSize8;
begin
  v := data_dp();
  t := A - v;
  UpdateNZC(t);
end;

procedure TCPU_6502.op_CMP_dp_idX;
var
  t, v: iSize8;
begin
  v := data_dp_idx_w(X);
  t := A - v;
  UpdateNZC(t);
end;

procedure TCPU_6502.op_CMP_dp_idX_ind;
var
  t, v: iSize8;
begin
  v := data_dp_idx_ind_w(X);
  t := A - v;
  UpdateNZC(t);
end;

procedure TCPU_6502.op_CMP_dp_ind_idY;
var
  t, v: iSize8;
begin
  v := data_dp_ind_idx_w(Y);
  t := A - v;
  UpdateNZC(t);
end;

procedure TCPU_6502.op_CMP_imm;
var
  t, v: iSize8;
begin
  v := imm8();
  t := A - v;
  UpdateNZC(t);
end;

procedure TCPU_6502.op_CPX_abs;
var
  t, v: iSize8;
begin
  v := data_abs();
  t := X - v;
  UpdateNZC(t);
end;

procedure TCPU_6502.op_CPX_dp;
var
  t, v: iSize8;
begin
  v := data_dp();
  t := X - v;
  UpdateNZC(t);
end;

procedure TCPU_6502.op_CPX_imm;
var
  t, v: iSize8;
begin
  v := imm8();
  t := X - v;
  UpdateNZC(t);
end;

procedure TCPU_6502.op_CPY_abs;
var
  t, v: iSize8;
begin
  v := data_abs();
  t := Y - v;
  UpdateNZC(t);
end;

procedure TCPU_6502.op_CPY_dp;
var
  t, v: iSize8;
begin
  v := data_dp();
  t := Y - v;
  UpdateNZC(t);
end;

procedure TCPU_6502.op_CPY_imm;
var
  t, v: iSize8;
begin
  v := imm8();
  t := Y - v;
  UpdateNZC(t);
end;

procedure TCPU_6502.op_DEC_abs;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_abs();
  v := MemRead(addr);
  t := v - 1;
  MemWrite(addr, t and $FF);
  UpdateNZ(t);
end;

procedure TCPU_6502.op_DEC_abs_idX;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_abs_idx(X);
  v := MemRead(addr);
  t := v - 1;
  MemWrite(addr, t and $FF);
  UpdateNZ(t);
end;

procedure TCPU_6502.op_DEC_dp;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_dp();
  v := MemRead(addr);
  t := v - 1;
  MemWrite(addr, t and $FF);
  UpdateNZ(t);
end;

procedure TCPU_6502.op_DEC_dp_idX;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_dp_idx_w(X);
  v := MemRead(addr);
  t := v - 1;
  MemWrite(addr, t and $FF);
  UpdateNZ(t);
end;

procedure TCPU_6502.op_DEX;
var
  t: iSize8;
begin
  t := X - 1;
  X := (t and $FF);
  UpdateNZ(t);
end;

procedure TCPU_6502.op_DEY;
var
  t: iSize8;
begin
  t := Y - 1;
  Y := (t and $FF);
  UpdateNZ(t);
end;

procedure TCPU_6502.op_EOR_abs;
var
  v: iSize8;
begin
  v := data_abs();
  A := A xor v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_EOR_abs_idY;
var
  v: iSize8;
begin
  v := data_abs_idx(Y);
  A := A xor v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_EOR_abs_idX;
var
  v: iSize8;
begin
  v := data_abs_idx(X);
  A := A xor v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_EOR_dp;
var
  v: iSize8;
begin
  v := data_dp();
  A := A xor v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_EOR_dp_idX;
var
  v: iSize8;
begin
  v := data_dp_idx_w(X);
  A := A xor v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_EOR_dp_idX_ind;
var
  v: iSize8;
begin
  v := data_dp_idx_ind_w(X);
  A := A xor v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_EOR_dp_ind_idY;
var
  v: iSize8;
begin
  v := data_dp_ind_idx_w(Y);
  A := A xor v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_EOR_imm;
var
  v: iSize8;
begin
  v := imm8();
  A := A xor v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_INC_abs;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_abs();
  v := MemRead(addr);
  t := v + 1;
  MemWrite(addr, t and $FF);
  UpdateNZ(t);
end;

procedure TCPU_6502.op_INC_abs_idX;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_abs_idx(X);
  v := MemRead(addr);
  t := v + 1;
  MemWrite(addr, t and $FF);
  UpdateNZ(t);
end;

procedure TCPU_6502.op_INC_dp;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_dp();
  v := MemRead(addr);
  t := v + 1;
  MemWrite(addr, t and $FF);
  UpdateNZ(t);
end;

procedure TCPU_6502.op_INC_dp_idX;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_dp_idx_w(X);
  v := MemRead(addr);
  t := v + 1;
  MemWrite(addr, t and $FF);
  UpdateNZ(t);
end;

procedure TCPU_6502.op_INX;
var
  t: iSize8;
begin
  t := X + 1;
  X := (t and $FF);
  UpdateNZ(t);
end;

procedure TCPU_6502.op_INY;
var
  t: iSize8;
begin
  t := Y + 1;
  Y := (t and $FF);
  UpdateNZ(t);
end;

procedure TCPU_6502.op_JMP_abs;
begin
  imm_PC();
end;

procedure TCPU_6502.op_JMP_abs_ind_w;
begin
  PC := addr_abs_ind_w();
end;

procedure TCPU_6502.op_JSR_abs;
var
  addr: iSize16;
begin
  addr := addr_abs();
  PC := (PC - 1) and $FFFF;
  push_PC();
  PC := addr;
end;

procedure TCPU_6502.op_LDA_abs;
begin
  A := data_abs();
  UpdateNZ(A);
end;

procedure TCPU_6502.op_LDA_abs_idY;
begin
  A := data_abs_idx(Y);
  UpdateNZ(A);
end;

procedure TCPU_6502.op_LDA_abs_idX;
begin
  A := data_abs_idx(X);
  UpdateNZ(A);
end;

procedure TCPU_6502.op_LDA_dp;
begin
  A := data_dp();
  UpdateNZ(A);
end;

procedure TCPU_6502.op_LDA_dp_idX;
begin
  A := data_dp_idx_w(X);
  UpdateNZ(A);
end;

procedure TCPU_6502.op_LDA_dp_idX_ind;
begin
  A := data_dp_idx_ind_w(X);
  UpdateNZ(A);
end;

procedure TCPU_6502.op_LDA_dp_ind_idY;
begin
  A := data_dp_ind_idx_w(Y);
  UpdateNZ(A);
end;

procedure TCPU_6502.op_LDA_imm;
begin
  A := imm8();
  UpdateNZ(A);
end;

procedure TCPU_6502.op_LDX_abs;
begin
  X := data_abs();
  UpdateNZ(X);
end;

procedure TCPU_6502.op_LDX_abs_idY;
begin
  X := data_abs_idx(Y);
  UpdateNZ(X);
end;

procedure TCPU_6502.op_LDX_dp;
begin
  X := data_dp();
  UpdateNZ(X);
end;

procedure TCPU_6502.op_LDX_dp_idY;
begin
  X := data_dp_idx_w(Y);
  UpdateNZ(X);
end;

procedure TCPU_6502.op_LDX_imm;
begin
  X := imm8();
  UpdateNZ(X);
end;

procedure TCPU_6502.op_LDY_abs;
begin
  Y := data_abs();
  UpdateNZ(Y);
end;

procedure TCPU_6502.op_LDY_abs_idX;
begin
  Y := data_abs_idx(X);
  UpdateNZ(Y);
end;

procedure TCPU_6502.op_LDY_dp;
begin
  Y := data_dp();
  UpdateNZ(Y);
end;

procedure TCPU_6502.op_LDY_dp_idX;
begin
  Y := data_dp_idx_w(X);
  UpdateNZ(Y);
end;

procedure TCPU_6502.op_LDY_imm;
begin
  Y := imm8();
  UpdateNZ(Y);
end;

procedure TCPU_6502.op_LSR_abs;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_abs();
  v := MemRead(addr);
  t := int_LSR(v);
  MemWrite(addr, t);
end;

procedure TCPU_6502.op_LSR_abs_idX;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_abs_idx(X);
  v := MemRead(addr);
  t := int_LSR(v);
  MemWrite(addr, t);
end;

procedure TCPU_6502.op_LSR_dp;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_dp();
  v := MemRead(addr);
  t := int_LSR(v);
  MemWrite(addr, t);
end;

procedure TCPU_6502.op_LSR;
begin
  A := int_LSR(A);
end;

procedure TCPU_6502.op_NOP;
begin
end;

procedure TCPU_6502.op_NOP_imm;
begin
  imm8();
end;

procedure TCPU_6502.op_ORA_abs;
var
  v: iSize8;
begin
  v := data_abs();
  A := A or v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_ORA_abs_idY;
var
  v: iSize8;
begin
  v := data_abs_idx(Y);
  A := A or v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_ORA_abs_idX;
var
  v: iSize8;
begin
  v := data_abs_idx(X);
  A := A or v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_ORA_dp;
var
  v: iSize8;
begin
  v := data_dp();
  A := A or v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_ORA_dp_idX;
var
  v: iSize8;
begin
  v := data_dp_idx_w(X);
  A := A or v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_ORA_dp_idX_ind;
var
  v: iSize8;
begin
  v := data_dp_idx_ind_w(X);
  A := A or v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_ORA_dp_ind_idY;
var
  v: iSize8;
begin
  v := data_dp_ind_idx_w(Y);
  A := A or v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_ORA_imm;
var
  v: iSize8;
begin
  v := imm8();
  A := A or v;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_PHA;
begin
  push(A);
end;

procedure TCPU_6502.op_PHP;
begin
  push(FlagsToByte());
end;

procedure TCPU_6502.op_PLA;
begin
  A := pull();
  UpdateNZ(A);
end;

procedure TCPU_6502.op_PLP;
begin
  FlagsFromByte(pull());
  F[Flag_U] := True;
end;

procedure TCPU_6502.op_ROL_abs;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_abs();
  v := MemRead(addr);
  t := int_ROL(v);
  MemWrite(addr, t);
end;

procedure TCPU_6502.op_ROL_abs_idX;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_abs_idx(X);
  v := MemRead(addr);
  t := int_ROL(v);
  MemWrite(addr, t);
end;

procedure TCPU_6502.op_ROL_dp;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_dp();
  v := MemRead(addr);
  t := int_ROL(v);
  MemWrite(addr, t);
end;

procedure TCPU_6502.op_ROL_dp_idX;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_dp_idx_w(X);
  v := MemRead(addr);
  t := int_ROL(v);
  MemWrite(addr, t);
end;

procedure TCPU_6502.op_ROL_A;
begin
  A := int_ROL(A);
end;

procedure TCPU_6502.op_ROR_abs;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_abs();
  v := MemRead(addr);
  t := int_ROR(v);
  MemWrite(addr, t);
end;

procedure TCPU_6502.op_ROR_abs_idX;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_abs_idx(X);
  v := MemRead(addr);
  t := int_ROR(v);
  MemWrite(addr, t);
end;

procedure TCPU_6502.op_ROR_dp;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_dp();
  v := MemRead(addr);
  t := int_ROR(v);
  MemWrite(addr, t);
end;

procedure TCPU_6502.op_ROR_dp_idX;
var
  t, v: iSize8;
  addr: iSize16;
begin
  addr := addr_dp_idx_w(X);
  v := MemRead(addr);
  t := int_ROR(v);
  MemWrite(addr, t);
end;

procedure TCPU_6502.op_ROR_A;
begin
  A := int_ROR(A);
end;

procedure TCPU_6502.op_RTI;
begin
  FlagsFromByte(pull());
  pull_PC();
end;

procedure TCPU_6502.op_RTS;
begin
  pull_PC();
  PC := (PC + 1) and $FFFF;
end;

procedure TCPU_6502.op_SBC_abs;
var
  v: iSize8;
begin
  v := data_abs();
  int_SBC(v);
end;

procedure TCPU_6502.op_SBC_abs_idY;
var
  v: iSize8;
begin
  v := data_abs_idx(Y);
  int_SBC(v);
end;

procedure TCPU_6502.op_SBC_abs_idX;
var
  v: iSize8;
begin
  v := data_abs_idx(X);
  int_SBC(v);
end;

procedure TCPU_6502.op_SBC_dp;
var
  v: iSize8;
begin
  v := data_dp();
  int_SBC(v);
end;

procedure TCPU_6502.op_SBC_dp_idX;
var
  v: iSize8;
begin
  v := data_dp_idx_w(X);
  int_SBC(v);
end;

procedure TCPU_6502.op_SBC_dp_idX_ind;
var
  v: iSize8;
begin
  v := data_dp_idx_ind_w(X);
  int_SBC(v);
end;

procedure TCPU_6502.op_SBC_dp_ind_idY;
var
  v: iSize8;
begin
  v := data_dp_ind_idx_w(Y);
  int_SBC(v);
end;

procedure TCPU_6502.op_SBC_imm;
var
  v: iSize8;
begin
  v := imm8();
  int_SBC(v);
end;

procedure TCPU_6502.op_SEC;
begin
  F[Flag_C] := True;
end;

procedure TCPU_6502.op_SED;
begin
  F[Flag_D] := True;
end;

procedure TCPU_6502.op_SEI;
begin
  F[Flag_I] := True;
end;

procedure TCPU_6502.op_STA_abs;
var
  addr: iSize16;
begin
  addr := addr_abs();
  MemWrite(addr, A);
end;

procedure TCPU_6502.op_STA_abs_idY;
var
  addr: iSize16;
begin
  addr := addr_abs_idx(Y);
  MemWrite(addr, A);
end;

procedure TCPU_6502.op_STA_abs_idX;
var
  addr: iSize16;
begin
  addr := addr_abs_idx(X);
  MemWrite(addr, A);
end;

procedure TCPU_6502.op_STA_dp;
var
  addr: iSize16;
begin
  addr := addr_dp();
  MemWrite(addr, A);
end;

procedure TCPU_6502.op_STA_dp_idX;
var
  addr: iSize16;
begin
  addr := addr_dp_idx_w(X);
  MemWrite(addr, A);
end;

procedure TCPU_6502.op_STA_dp_idX_ind;
var
  addr: iSize16;
begin
  addr := addr_dp_idx_ind_w(X);
  MemWrite(addr, A);
end;

procedure TCPU_6502.op_STA_dp_ind_idY;
var
  addr: iSize16;
begin
  addr := addr_dp_ind_idx_w(Y);
  MemWrite(addr, A);
end;

procedure TCPU_6502.op_STX_abs;
var
  addr: iSize16;
begin
  addr := addr_abs();
  MemWrite(addr, X);
end;

procedure TCPU_6502.op_STX_dp;
var
  addr: iSize16;
begin
  addr := addr_dp();
  MemWrite(addr, X);
end;

procedure TCPU_6502.op_STX_dp_idY;
var
  addr: iSize16;
begin
  addr := addr_dp_idx_w(Y);
  MemWrite(addr, X);
end;

procedure TCPU_6502.op_STY_abs;
var
  addr: iSize16;
begin
  addr := addr_abs();
  MemWrite(addr, Y);
end;

procedure TCPU_6502.op_STY_dp;
var
  addr: iSize16;
begin
  addr := addr_dp();
  MemWrite(addr, Y);
end;

procedure TCPU_6502.op_STY_dp_idX;
var
  addr: iSize16;
begin
  addr := addr_dp_idx_w(X);
  MemWrite(addr, Y);
end;

procedure TCPU_6502.op_TAX;
begin
  X := A;
  UpdateNZ(X);
end;

procedure TCPU_6502.op_TAY;
begin
  Y := A;
  UpdateNZ(Y);
end;

procedure TCPU_6502.op_TSX;
begin
  X := S;
  UpdateNZ(X);
end;

procedure TCPU_6502.op_TXA;
begin
  A := X;
  UpdateNZ(A);
end;

procedure TCPU_6502.op_TXS;
begin
  S := X;
end;

procedure TCPU_6502.op_TYA;
begin
  A := Y;
  UpdateNZ(A);
end;


end.
