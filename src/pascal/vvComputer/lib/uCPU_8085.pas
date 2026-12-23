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
unit uCPU_8085;

{$mode ObjFPC}{$H+}

interface

uses
  uCPU, uCPU_8080,
  Classes, SysUtils;

type
  // 8085 additional serial I/O line
  ReadSerialCall = function(): boolean of object;
  WriteSerialCall = procedure(d: boolean) of object;

const
  IRQ_RST75 = 1;
  IRQ_RST65 = 2;
  IRQ_RST55 = 3;

type

  { TCPU_8085 }

  TCPU_8085 = class(TCPU_8080)
  private
    procedure UpdateFlag_INC(const v1: iSize8); inline;
    procedure UpdateFlag_DCR(const v1: iSize8); inline;
    procedure UpdateFlag_OR(const v1: iSize8); inline;
    procedure UpdateFlag_AND(const v1: iSize8); inline;
    procedure UpdateFlag_CMP(var v1: iSize8; const v2, v3: iSize8); inline;
    procedure UpdateFlag_SUB(var v1: iSize8; const v2, v3: iSize8); inline;
    procedure UpdateFlag_ADD(var v1: iSize8; const v2, v3: iSize8); inline;
  private
    // Emulator hooks
    FReadSerial: ReadSerialCall;
    FWriteSerial: WriteSerialCall;
  public
    property ReadSerial: ReadSerialCall read FReadSerial write FReadSerial;
    property WriteSerial: WriteSerialCall read FWriteSerial write FWriteSerial;
  protected
    procedure op_DSUB; inline;
    procedure op_ARHL; inline;
    procedure op_RDEL; inline;
    procedure op_RIM; inline;
    procedure op_SIM; inline;
    procedure op_LDHI; inline;
    procedure op_LDSI; inline;
    procedure op_LHLX; inline;
    procedure op_SHLX; inline;
    procedure op_RSTV; inline;
    procedure op_JNK; inline;
    procedure op_JK; inline;
  protected
    procedure op_PUSH_PSW; inline;
    procedure op_ACI; inline;
    procedure op_ADC_A; inline;
    procedure op_ADC_B; inline;
    procedure op_ADC_C; inline;
    procedure op_ADC_D; inline;
    procedure op_ADC_E; inline;
    procedure op_ADC_H; inline;
    procedure op_ADC_L; inline;
    procedure op_ADC_M; inline;
    procedure op_ADD_A; inline;
    procedure op_ADD_B; inline;
    procedure op_ADD_C; inline;
    procedure op_ADD_D; inline;
    procedure op_ADD_E; inline;
    procedure op_ADD_H; inline;
    procedure op_ADD_L; inline;
    procedure op_ADD_M; inline;
    procedure op_ADI; inline;
    procedure op_ANA_A; inline;
    procedure op_ANA_B; inline;
    procedure op_ANA_C; inline;
    procedure op_ANA_D; inline;
    procedure op_ANA_E; inline;
    procedure op_ANA_H; inline;
    procedure op_ANA_L; inline;
    procedure op_ANA_M; inline;
    procedure op_ANI; inline;
    procedure op_CMA; inline;
    procedure op_CMP_A; inline;
    procedure op_CMP_B; inline;
    procedure op_CMP_C; inline;
    procedure op_CMP_D; inline;
    procedure op_CMP_E; inline;
    procedure op_CMP_H; inline;
    procedure op_CMP_L; inline;
    procedure op_CMP_M; inline;
    procedure op_CPI; inline;
    procedure op_CC; inline;
    procedure op_CNC; inline;
    procedure op_CZ; inline;
    procedure op_CNZ; inline;
    procedure op_CP; inline;
    procedure op_CPE; inline;
    procedure op_CPO; inline;
    procedure op_CM; inline;
    procedure op_DAA; inline;
    procedure op_DAD_B; inline;
    procedure op_DAD_D; inline;
    procedure op_DAD_H; inline;
    procedure op_DAD_SP; inline;
    procedure op_DCR_A; inline;
    procedure op_DCR_B; inline;
    procedure op_DCR_C; inline;
    procedure op_DCR_D; inline;
    procedure op_DCR_E; inline;
    procedure op_DCR_H; inline;
    procedure op_DCR_L; inline;
    procedure op_DCR_M; inline;
    procedure op_DCX_B; inline;
    procedure op_DCX_D; inline;
    procedure op_DCX_H; inline;
    procedure op_DCX_SP; inline;
    procedure op_HLT; inline;
    procedure op_INR_A; inline;
    procedure op_INR_B; inline;
    procedure op_INR_C; inline;
    procedure op_INR_D; inline;
    procedure op_INR_E; inline;
    procedure op_INR_H; inline;
    procedure op_INR_L; inline;
    procedure op_INR_M; inline;
    procedure op_INX_B; inline;
    procedure op_INX_D; inline;
    procedure op_INX_H; inline;
    procedure op_INX_SP; inline;
    procedure op_JC; inline;
    procedure op_JM; inline;
    procedure op_JNZ; inline;
    procedure op_JP; inline;
    procedure op_JPE; inline;
    procedure op_JPO; inline;
    procedure op_JZ; inline;
    procedure op_JNC; inline;
    procedure op_ORA_A; inline;
    procedure op_ORA_B; inline;
    procedure op_ORA_C; inline;
    procedure op_ORA_D; inline;
    procedure op_ORA_E; inline;
    procedure op_ORA_H; inline;
    procedure op_ORA_L; inline;
    procedure op_ORA_M; inline;
    procedure op_ORI; inline;
    procedure op_RAL; inline;
    procedure op_RAR; inline;
    procedure op_RLC; inline;
    procedure op_RM; inline;
    procedure op_RC; inline;
    procedure op_RNC; inline;
    procedure op_RZ; inline;
    procedure op_RNZ; inline;
    procedure op_RP; inline;
    procedure op_RPE; inline;
    procedure op_RPO; inline;
    procedure op_RRC; inline;
    procedure op_RST_75; inline;
    procedure op_RST_65; inline;
    procedure op_RST_55; inline;
    procedure op_RST_45; inline;
    procedure op_SBB_A; inline;
    procedure op_SBB_B; inline;
    procedure op_SBB_C; inline;
    procedure op_SBB_D; inline;
    procedure op_SBB_E; inline;
    procedure op_SBB_H; inline;
    procedure op_SBB_L; inline;
    procedure op_SBB_M; inline;
    procedure op_SBI; inline;
    procedure op_SUB_A; inline;
    procedure op_SUB_B; inline;
    procedure op_SUB_C; inline;
    procedure op_SUB_D; inline;
    procedure op_SUB_E; inline;
    procedure op_SUB_H; inline;
    procedure op_SUB_L; inline;
    procedure op_SUB_M; inline;
    procedure op_SUI; inline;
    procedure op_XRA_A; inline;
    procedure op_XRA_B; inline;
    procedure op_XRA_C; inline;
    procedure op_XRA_D; inline;
    procedure op_XRA_E; inline;
    procedure op_XRA_H; inline;
    procedure op_XRA_L; inline;
    procedure op_XRA_M; inline;
    procedure op_XRI; inline;
  public
    constructor Create;
  public
    function ExecuteOpcode: POpcode; override;
    function Run(var addr: iSize16; steps: integer = -1): integer; override;
  protected
    procedure UpdateCPUInfo(); override;
    procedure DoIRQ(int: integer); override;
  end;

implementation

constructor TCPU_8085.Create;
begin
  inherited Create;
  SetLength(OpCodes, 256);
  {$include CPUTable_8085.inc}
end;

function TCPU_8085.ExecuteOpcode: POpcode;
var
  opcode: iSize8;
begin
  {$include CPUClassExecuteOpcode_Header.inc}
  {$include CPUDispatch_8085.inc}
  {$include CPUClassExecuteOpcode_Footer.inc}
end;

function TCPU_8085.Run(var addr: iSize16; steps: integer = -1): integer;
var
  nextPump: QWord;
  opcode: iSize8;
  batch, remaining: integer;
  running: boolean;
begin
  {$include CPUClassRun_Header.inc}
  {$include CPUDispatch_8085.inc}
  {$include CPUClassRun_Footer.inc}
end;

procedure TCPU_8085.UpdateCPUInfo();
begin
  ;
  inherited;
  with FInfo do begin
    flagsName := ['c', 'v', 'p', '-', 'a', 'k', 'z', 's'];
    numIRQs := 12;
    IRQsName := ['Reset', 'RST7.5', 'RST6.5', 'RST5.5', 'TRAP', 'RST_1', 'RST_2', 'RST_3', 'RST_4', 'RST_5', 'RST_6', 'RST_7'];
    IRQsNMI := [True, False, False, False, True, False, False, False, False, False, False, False];
  end;
end;

procedure TCPU_8085.DoIRQ(int: integer);
begin
  if (state = wait) then begin
    state := active;
  end;
  ClearIRQ(int);
  push_PC();
  case (int) of
    0: begin
      PC := $0000;
    end;
    1: begin
      PC := $003C;
    end;
    2: begin
      PC := $0034;
    end;
    3: begin
      PC := $002C;
    end;
    4: begin
      PC := $0024;
    end;
    5: begin
      PC := $0008;
    end;
    6: begin
      PC := $0010;
    end;
    7: begin
      PC := $0018;
    end;
    8: begin
      PC := $0020;
    end;
    9: begin
      PC := $0028;
    end;
    10: begin
      PC := $0030;
    end;
    11: begin
      PC := $0038;
    end;
    else begin
      PC := $0000;
    end;
  end;
end;

procedure TCPU_8085.UpdateFlag_INC(const v1: iSize8);
begin
  F[Flag_Z] := (v1 = $00);
  F[Flag_P] := parity_bit[v1];
  F[Flag_S] := (v1 and $80) <> 0;
  F[Flag_A] := (v1 and $0F) = $00;
  F[Flag_V] := (v1 = $80);
  F[Flag_K] := F[Flag_V] or F[Flag_S];
end;

procedure TCPU_8085.UpdateFlag_DCR(const v1: iSize8);
begin
  F[Flag_Z] := (v1 = $00);
  F[Flag_P] := parity_bit[v1];
  F[Flag_S] := (v1 and $80) <> 0;
  F[Flag_A] := (v1 and $0F) <> $0F;
  F[Flag_V] := (v1 = $7F);
  F[Flag_K] := F[Flag_V] or F[Flag_S];
end;

procedure TCPU_8085.UpdateFlag_OR(const v1: iSize8);
begin
  F[Flag_Z] := (v1 = $00);
  F[Flag_P] := parity_bit[v1];
  F[Flag_S] := (v1 and $80) <> 0;
  F[Flag_A] := False;
  F[Flag_C] := False;
  F[Flag_V] := False;
  F[Flag_K] := F[Flag_V] or F[Flag_S];
end;

procedure TCPU_8085.UpdateFlag_AND(const v1: iSize8);
begin
  F[Flag_Z] := (v1 = $00);
  F[Flag_P] := parity_bit[v1];
  F[Flag_S] := (v1 and $80) <> 0;
  F[Flag_A] := True;
  F[Flag_C] := False;
  F[Flag_V] := False;
  F[Flag_K] := F[Flag_V] or F[Flag_S];
end;

procedure TCPU_8085.UpdateFlag_CMP(var v1: iSize8; const v2, v3: iSize8);
begin
  F[Flag_C] := (v1 < 0);
  F[Flag_V] := (((v2 xor v3) and $80) <> 0) and (((v2 xor v1) and $80) <> 0);
  v1 := v1 and $FF;
  F[Flag_A] := ((v1 xor v2 xor v3) and $10) = 0;
  F[Flag_Z] := (v1 = $00);
  F[Flag_P] := parity_bit[v1];
  F[Flag_S] := (v1 and $80) <> 0;
  F[Flag_K] := F[Flag_V] or F[Flag_S];
end;

procedure TCPU_8085.UpdateFlag_SUB(var v1: iSize8; const v2, v3: iSize8);
begin
  F[Flag_C] := (v1 < 0);
  F[Flag_V] := (((v2 xor v3) and $80) <> 0) and (((v2 xor v1) and $80) <> 0);
  v1 := v1 and $FF;
  F[Flag_A] := ((v1 xor v2 xor v3) and $10) = 0;
  F[Flag_Z] := (v1 = $00);
  F[Flag_P] := parity_bit[v1];
  F[Flag_S] := (v1 and $80) <> 0;
  F[Flag_K] := F[Flag_V] or F[Flag_S];
end;

procedure TCPU_8085.UpdateFlag_ADD(var v1: iSize8; const v2, v3: iSize8);
begin
  F[Flag_C] := (v1 > $FF);
  F[Flag_V] := (((v2 xor v3) and $80) = 0) and (((v2 xor v1) and $80) <> 0);
  v1 := v1 and $FF;
  F[Flag_A] := ((v1 xor v2 xor v3) and $10) <> 0;
  F[Flag_Z] := (v1 = $00);
  F[Flag_P] := parity_bit[v1];
  F[Flag_S] := (v1 and $80) <> 0;
  F[Flag_K] := F[Flag_V] or F[Flag_S];
end;

procedure TCPU_8085.op_DSUB;
var
  BC: iSize16;
  HL: iSize16;
begin
  // Sutracts BC from HL
  BC := B shl 8 + C;
  HL := H shl 8 + L;
  HL := (HL - BC);
  F[Flag_C] := (HL < $0000);
  F[Flag_Z] := ((HL and $FFFF) = $0000);
  F[Flag_S] := (HL and $8000) = $8000;
  F[Flag_A] := (HL and $0F) = $F;
  H := (HL shr 8) and $FF;
  L := HL and $FF;
  F[Flag_P] := (count_of_bits[H] + count_of_bits[L]) and $01 = $01;
end;

procedure TCPU_8085.op_ARHL;
var
  HL: iSize16;
  cy: boolean;
begin
  // Aritmethic shifts right HL
  cy := (H and $80) <> 0;
  HL := H shl 8 + L;
  HL := HL shr 1;
  H := HL shr 8;
  L := HL and $FF;
  if (cy) then begin
    H := H or $80;
    F[Flag_C] := True;
  end
  else begin
    F[Flag_C] := False;
  end;
end;

procedure TCPU_8085.op_RDEL;
var
  DE: iSize16;
  cy: boolean;
begin
  // Shifts DE left into carry
  DE := D shl 8 + E;
  cy := (D and $80) <> 0;
  DE := ((DE shl 1) and $FFFF);
  D := (DE shr 8) and $FF;
  E := DE and $FF;
  if (cy) then begin
    F[Flag_C] := True;
    F[Flag_V] := False;
    E := E or 1;
  end
  else begin
    F[Flag_C] := False;
    F[Flag_V] := False;
  end;
end;

procedure TCPU_8085.op_RIM;
var
  r: byte;
  s: boolean;
begin
  // Read Interrupt Mask and serial data into A
  if Assigned(ReadSerial) then begin
    s := ReadSerial();
  end
  else begin
    s := False;
  end;
  r := 0;
  if (s) then begin
    r := r or bit_val[7];
  end;
  if (FIRQs[IRQ_RST75].active) then begin
    r := r or bit_val[6];
  end;
  if (FIRQs[IRQ_RST65].active) then begin
    r := r or bit_val[5];
  end;
  if (FIRQs[IRQ_RST65].active) then begin
    r := r or bit_val[4];
  end;
  if FIRQAllowed then begin
    r := r or bit_val[3];
  end;
  if (FIRQs[IRQ_RST75].masked) then begin
    r := r or bit_val[2];
  end;
  if (FIRQs[IRQ_RST65].masked) then begin
    r := r or bit_val[1];
  end;
  if (FIRQs[IRQ_RST65].masked) then begin
    r := r or bit_val[0];
  end;
  A := r;
end;

procedure TCPU_8085.op_SIM;
var
  r: byte;
  s: boolean;
begin
  // Set Interrupt Mask and serial data from A;
  r := A;
  if (Assigned(WriteSerial)) and ((r and bit_val[6]) <> 0) then begin
    s := (r and bit_val[7]) <> 0;
    WriteSerial(s);
  end;
  if ((r and bit_val[4]) <> 0) then begin
    ClearIRQ(IRQ_RST75);
  end;
  if ((r and bit_val[3]) <> 0) then begin
    FIRQs[IRQ_RST75].masked := ((r and bit_val[2]) <> 0);
    FIRQs[IRQ_RST65].masked := ((r and bit_val[1]) <> 0);
    FIRQs[IRQ_RST55].masked := ((r and bit_val[0]) <> 0);
  end;
end;

procedure TCPU_8085.op_LDHI;
var
  DE: iSize16;
  HL: iSize16;
  b1: iSize8;
begin
  // DE = HL + offset
  HL := H shl 8 + L;
  b1 := imm8();
  DE := ((HL + b1) and $FFFF);
  D := (DE shr 8) and $FF;
  E := DE and $FF;
end;

procedure TCPU_8085.op_LDSI;
var
  DE: iSize16;
  b1: iSize8;
begin
  // Load DE with SP plus immediate value
  b1 := imm8();
  DE := ((SP + b1) and $FFFF);
  D := (DE shr 8) and $FF;
  E := DE and $FF;
end;

procedure TCPU_8085.op_LHLX;
var
  DE: iSize16;
begin
  DE := D shl 8 + E;
  L := MemRead(DE);
  H := MemRead((DE + 1) and $FFFF);
end;

procedure TCPU_8085.op_SHLX;
var
  DE: iSize16;
begin
  DE := D shl 8 + E;
  MemWrite(DE, L);
  MemWrite((DE + 1) and $FFFF, H);
end;

procedure TCPU_8085.op_RSTV;
begin
  if (F[Flag_V]) then begin
    push_PC();
    PC := $0040;
    Inc(FCycles, 2);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8085.op_JNK;
begin
  if (not F[Flag_K]) then begin
    imm_PC();
    Inc(FCycles, 1);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8085.op_JK;
begin
  if (F[Flag_K]) then begin
    imm_PC();
    Inc(FCycles, 1);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8085.op_PUSH_PSW;
begin
  push(A);
  push(FlagsToByte());
end;

procedure TCPU_8085.op_HLT;
begin
  PC := (PC - 1) and $FFFF;
  state := stop;
  if assigned(OnHalt) then begin
    OnHalt;
  end;
end;

procedure TCPU_8085.op_RST_75;
begin
  push_PC();
  PC := $003C;
end;

procedure TCPU_8085.op_RST_65;
begin
  push_PC();
  PC := $0034;
end;

procedure TCPU_8085.op_RST_55;
begin
  push_PC();
  PC := $002C;
end;

procedure TCPU_8085.op_RST_45;
begin
  push_PC();
  PC := $0024;
end;

procedure TCPU_8085.op_JC;
begin
  if (F[Flag_C]) then begin
    imm_PC();
    Inc(FCycles, 1);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8085.op_JNC;
begin
  if (not F[Flag_C]) then begin
    imm_PC();
    Inc(FCycles, 1);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8085.op_JZ;
begin
  if (F[Flag_Z]) then begin
    imm_PC();
    Inc(FCycles, 1);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8085.op_JNZ;
begin
  if (not F[Flag_Z]) then begin
    imm_PC();
    Inc(FCycles, 1);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8085.op_JM;
begin
  if (F[Flag_S]) then begin
    imm_PC();
    Inc(FCycles, 1);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8085.op_JP;
begin
  if (not F[Flag_S]) then begin
    imm_PC();
    Inc(FCycles, 1);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8085.op_JPE;
begin
  if (F[Flag_P]) then begin
    imm_PC();
    Inc(FCycles, 1);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8085.op_JPO;
begin
  if (not F[Flag_P]) then begin
    imm_PC();
    Inc(FCycles, 1);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8085.op_CZ;
begin
  if (F[Flag_Z]) then begin
    internal_call(3);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8085.op_CNZ;
begin
  if (not F[Flag_Z]) then begin
    internal_call(3);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8085.op_CC;
begin
  if (F[Flag_C]) then begin
    internal_call(3);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8085.op_CM;
begin
  if (F[Flag_S]) then begin
    internal_call(3);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8085.op_CPE;
begin
  if (F[Flag_P]) then begin
    internal_call(3);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8085.op_CNC;
begin
  if (not F[Flag_C]) then begin
    internal_call(3);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8085.op_CPO;
begin
  if (not F[Flag_P]) then begin
    internal_call(3);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8085.op_CP;
begin
  if (not F[Flag_S]) then begin
    internal_call(3);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8085.op_RM;
begin
  if (F[Flag_S]) then begin
    pull_PC();
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_8085.op_RPE;
begin
  if (F[Flag_P]) then begin
    pull_PC();
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_8085.op_RC;
begin
  if (F[Flag_C]) then begin
    pull_PC();
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_8085.op_RNC;
begin
  if (not F[Flag_C]) then begin
    pull_PC();
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_8085.op_RZ;
begin
  if (F[Flag_Z]) then begin
    pull_PC();
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_8085.op_RNZ;
begin
  if (not F[Flag_Z]) then begin
    pull_PC();
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_8085.op_RPO;
begin
  if (not F[Flag_P]) then begin
    pull_PC();
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_8085.op_RP;
begin
  if (not F[Flag_S]) then begin
    pull_PC();
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_8085.op_ADC_A;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + A + cy;
  UpdateFlag_ADD(t, A, A);
  A := t;
end;

procedure TCPU_8085.op_ADC_B;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + B + cy;
  UpdateFlag_ADD(t, A, B);
  A := t;
end;

procedure TCPU_8085.op_ADC_C;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + C + cy;
  UpdateFlag_ADD(t, A, C);
  A := t;
end;

procedure TCPU_8085.op_ADC_D;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + D + cy;
  UpdateFlag_ADD(t, A, D);
  A := t;
end;

procedure TCPU_8085.op_ADC_E;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + E + cy;
  UpdateFlag_ADD(t, A, E);
  A := t;
end;

procedure TCPU_8085.op_ADC_H;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + H + cy;
  UpdateFlag_ADD(t, A, H);
  A := t;
end;

procedure TCPU_8085.op_ADC_L;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + L + cy;
  UpdateFlag_ADD(t, A, L);
  A := t;
end;

procedure TCPU_8085.op_ADC_M;
var
  HL: iSize16;
  t, v, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  HL := H shl 8 + L;
  v := MemRead(HL);
  t := A + v + cy;
  UpdateFlag_ADD(t, A, v);
  A := t;
end;

procedure TCPU_8085.op_ACI;
var
  t, v, cy: iSize8;
begin
  v := imm8();
  cy := bool_bit[F[Flag_C]];
  t := A + v + cy;
  UpdateFlag_ADD(t, A, v);
  A := t;
end;

procedure TCPU_8085.op_ADD_A;
var
  t: iSize8;
begin
  // Add A to A
  t := A + A;
  UpdateFlag_ADD(t, A, A);
  A := t;
end;

procedure TCPU_8085.op_ADD_B;
var
  t: iSize8;
begin
  // Add B to A
  t := A + B;
  UpdateFlag_ADD(t, A, B);
  A := t;
end;

procedure TCPU_8085.op_ADD_C;
var
  t: iSize8;
begin
  // Add C to A
  t := A + C;
  UpdateFlag_ADD(t, A, C);
  A := t;
end;

procedure TCPU_8085.op_ADD_D;
var
  t: iSize8;
begin
  // Add D to A
  t := A + D;
  UpdateFlag_ADD(t, A, D);
  A := t;
end;

procedure TCPU_8085.op_ADD_E;
var
  t: iSize8;
begin
  // Add E to A
  t := A + E;
  UpdateFlag_ADD(t, A, E);
  A := t;
end;

procedure TCPU_8085.op_ADD_H;
var
  t: iSize8;
begin
  // Add H to A
  t := A + H;
  UpdateFlag_ADD(t, A, H);
  A := t;
end;

procedure TCPU_8085.op_ADD_L;
var
  t: iSize8;
begin
  // Add L to A
  t := A + L;
  UpdateFlag_ADD(t, A, L);
  A := t;
end;

procedure TCPU_8085.op_ADD_M;
var
  HL: iSize16;
  t, v: iSize8;
begin
  // Add (HL) to A
  HL := H shl 8 + L;
  v := MemRead(HL);
  t := A + v;
  UpdateFlag_ADD(t, A, v);
  A := t;
end;

procedure TCPU_8085.op_ADI;
var
  t, v: iSize8;
begin
  // Add immediate to A
  v := imm8();
  t := A + v;
  UpdateFlag_ADD(t, A, v);
  A := t;
end;

procedure TCPU_8085.op_DAD_B;
var
  BC: iSize16;
  HL: iSize16;
begin
  // Adds BC to HL
  BC := B shl 8 + C;
  HL := H shl 8 + L;
  HL := HL + BC;
  F[Flag_C] := HL > $FFFF;
  F[Flag_V] := F[Flag_C];
  H := (HL shr 8) and $FF;
  L := HL and $FF;
end;

procedure TCPU_8085.op_DAD_D;
var
  DE: iSize16;
  HL: iSize16;
begin
  // Adds DE to HL
  DE := D shl 8 + E;
  HL := H shl 8 + L;
  HL := HL + DE;
  F[Flag_C] := (HL > $FFFF);
  F[Flag_V] := F[Flag_C];
  H := (HL shr 8) and $FF;
  L := HL and $FF;
end;

procedure TCPU_8085.op_DAD_H;
var
  HL: iSize16;
begin
  // Adds HL to HL
  HL := H shl 8 + L;
  HL := HL + HL;
  F[Flag_C] := (HL > $FFFF);
  F[Flag_V] := F[Flag_C];
  H := (HL shr 8) and $FF;
  L := HL and $FF;
end;

procedure TCPU_8085.op_DAD_SP;
var
  HL: iSize16;
begin
  // Adds SP to HL
  HL := H shl 8 + L;
  HL := HL + SP;
  F[Flag_C] := (HL > $FFFF);
  F[Flag_V] := F[Flag_C];
  H := (HL shr 8) and $FF;
  L := HL and $FF;
end;

procedure TCPU_8085.op_INR_A;
begin
  // Increments A
  A := (A + 1) and $FF;
  UpdateFlag_INC(A);
end;

procedure TCPU_8085.op_INR_B;
begin
  // Increments B
  B := (B + 1) and $FF;
  UpdateFlag_INC(B);
end;

procedure TCPU_8085.op_INR_C;
begin
  // Increments C
  C := (C + 1) and $FF;
  UpdateFlag_INC(C);
end;

procedure TCPU_8085.op_INR_D;
begin
  // Increments D
  D := (D + 1) and $FF;
  UpdateFlag_INC(D);
end;

procedure TCPU_8085.op_INR_E;
begin
  // Increments E
  E := (E + 1) and $FF;
  UpdateFlag_INC(E);
end;

procedure TCPU_8085.op_INR_H;
begin
  // Increments H
  H := (H + 1) and $FF;
  UpdateFlag_INC(H);
end;

procedure TCPU_8085.op_INR_L;
begin
  // Increments L
  L := (L + 1) and $FF;
  UpdateFlag_INC(L);
end;

procedure TCPU_8085.op_INR_M;
var
  HL: iSize16;
  t: iSize8;
begin
  // Increment Memory
  HL := H shl 8 + L;
  t := (MemRead(HL) + 1) and $FF;
  MemWrite(HL, t);
  UpdateFlag_INC(t);
end;

procedure TCPU_8085.op_INX_B;
begin
  // Increments BC
  Inc(C);
  if (C > $FF) then begin
    C := $00;
    Inc(B);
    if (B > $FF) then begin
      B := 0;
      F[Flag_K] := True;
    end
    else begin
      F[Flag_K] := False;
    end;
  end;
end;

procedure TCPU_8085.op_INX_D;
begin
  // Increments DE
  Inc(E);
  if (E > $FF) then begin
    E := $00;
    Inc(D);
    if (D > $FF) then begin
      D := 0;
      F[Flag_K] := True;
    end
    else begin
      F[Flag_K] := False;
    end;
  end;
end;

procedure TCPU_8085.op_INX_H;
begin
  // Increments HL
  Inc(L);
  if (L > $FF) then begin
    L := $00;
    Inc(H);
    if (H > $FF) then begin
      H := 0;
      F[Flag_K] := True;
    end
    else begin
      F[Flag_K] := False;
    end;
  end;
end;

procedure TCPU_8085.op_INX_SP;
begin
  // Increments SP
  SP := (SP + 1) and $FFFF;
  F[Flag_K] := (SP = $0000);
end;

procedure TCPU_8085.op_SUB_A;
var
  t: iSize8;
begin
  t := 0;
  UpdateFlag_SUB(t, A, A);
  A := t;
end;

procedure TCPU_8085.op_SUB_B;
var
  t: iSize8;
begin
  t := A - B;
  UpdateFlag_SUB(t, A, B);
  A := t;
end;

procedure TCPU_8085.op_SUB_C;
var
  t: iSize8;
begin
  t := A - C;
  UpdateFlag_SUB(t, A, C);
  A := t;
end;

procedure TCPU_8085.op_SUB_D;
var
  t: iSize8;
begin
  t := A - D;
  UpdateFlag_SUB(t, A, D);
  A := t;
end;

procedure TCPU_8085.op_SUB_E;
var
  t: iSize8;
begin
  t := A - E;
  UpdateFlag_SUB(t, A, E);
  A := t;
end;

procedure TCPU_8085.op_SUB_H;
var
  t: iSize8;
begin
  t := A - H;
  UpdateFlag_SUB(t, A, H);
  A := t;
end;

procedure TCPU_8085.op_SUB_L;
var
  t: iSize8;
begin
  t := A - L;
  UpdateFlag_SUB(t, A, L);
  A := t;
end;

procedure TCPU_8085.op_SUB_M;
var
  HL: iSize16;
  v, t: iSize8;
begin
  HL := H shl 8 + L;
  v := MemRead(HL);
  t := A - v;
  UpdateFlag_SUB(t, A, v);
  A := t;
end;

procedure TCPU_8085.op_SUI;
var
  t, v: iSize8;
begin
  v := imm8();
  t := A - v;
  UpdateFlag_SUB(t, A, v);
  A := t;
end;

procedure TCPU_8085.op_SBB_A;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := -cy;
  UpdateFlag_SUB(t, A, A);
  A := t;
end;

procedure TCPU_8085.op_SBB_B;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - B - cy;
  UpdateFlag_SUB(t, A, B);
  A := t;
end;

procedure TCPU_8085.op_SBB_C;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - C - cy;
  UpdateFlag_SUB(t, A, C);
  A := t;
end;

procedure TCPU_8085.op_SBB_D;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - D - cy;
  UpdateFlag_SUB(t, A, D);
  A := t;
end;

procedure TCPU_8085.op_SBB_E;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - E - cy;
  UpdateFlag_SUB(t, A, E);
  A := t;
end;

procedure TCPU_8085.op_SBB_H;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - H - cy;
  UpdateFlag_SUB(t, A, H);
  A := t;
end;

procedure TCPU_8085.op_SBB_L;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - L - cy;
  UpdateFlag_SUB(t, A, L);
  A := t;
end;

procedure TCPU_8085.op_SBB_M;
var
  HL: iSize16;
  t, v, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  HL := H shl 8 + L;
  v := MemRead(HL);
  t := A - v - cy;
  UpdateFlag_SUB(t, A, v);
  A := t;
end;

procedure TCPU_8085.op_SBI;
var
  t, v, cy: iSize8;
begin
  v := imm8();
  cy := bool_bit[F[Flag_C]];
  t := A - v - cy;
  UpdateFlag_SUB(t, A, v);
  A := t;
end;

procedure TCPU_8085.op_DCR_A;
begin
  // Decrement A
  A := (A - 1) and $FF;
  UpdateFlag_DCR(A);
end;

procedure TCPU_8085.op_DCR_B;
begin
  // Decrement B
  B := (B - 1) and $FF;
  UpdateFlag_DCR(B);
end;

procedure TCPU_8085.op_DCR_C;
begin
  // Decrement C
  C := (C - 1) and $FF;
  UpdateFlag_DCR(C);
end;

procedure TCPU_8085.op_DCR_D;
begin
  // Decrement D
  D := (D - 1) and $FF;
  UpdateFlag_DCR(D);
end;

procedure TCPU_8085.op_DCR_E;
begin
  // Decrement E
  E := (E - 1) and $FF;
  UpdateFlag_DCR(E);
end;

procedure TCPU_8085.op_DCR_H;
begin
  // Decrement H
  H := (H - 1) and $FF;
  UpdateFlag_DCR(H);
end;

procedure TCPU_8085.op_DCR_L;
begin
  // Decrement L
  L := (L - 1) and $FF;
  UpdateFlag_DCR(L);
end;

procedure TCPU_8085.op_DCR_M;
var
  HL: iSize16;
  t: iSize8;
begin
  // Decrement Memmory
  HL := H shl 8 + L;
  t := (MemRead(HL) - 1) and $FF;
  MemWrite(HL, t);
  UpdateFlag_DCR(t);
end;

procedure TCPU_8085.op_DCX_B;
begin
  // Decrement BC
  if (C = 0) then begin
    F[Flag_K] := (B = 0);
    B := (B - 1) and $FF;
    C := $FF;
  end
  else begin
    F[Flag_K] := False;
    Dec(C);
  end;
end;

procedure TCPU_8085.op_DCX_D;
begin
  // Decrement DE
  if (E = 0) then begin
    F[Flag_K] := (D = 0);
    D := (D - 1) and $FF;
    E := $FF;
  end
  else begin
    F[Flag_K] := False;
    Dec(E);
  end;
end;

procedure TCPU_8085.op_DCX_H;
begin
  // Decrement HL
  if (L = 0) then begin
    F[Flag_K] := (H = 0);
    H := (H - 1) and $FF;
    L := $FF;
  end
  else begin
    F[Flag_K] := False;
    Dec(L);
  end;
end;

procedure TCPU_8085.op_DCX_SP;
begin
  // Decrement SP
  SP := (SP - 1) and $FFFF;
  F[Flag_K] := (SP = $FFFF);
end;

procedure TCPU_8085.op_ANA_A;
begin
  // A = A and A
  UpdateFlag_AND(A);
end;

procedure TCPU_8085.op_ANA_B;
begin
  A := A and B;
  UpdateFlag_AND(A);
end;

procedure TCPU_8085.op_ANA_C;
begin
  A := A and C;
  UpdateFlag_AND(A);
end;

procedure TCPU_8085.op_ANA_D;
begin
  A := A and D;
  UpdateFlag_AND(A);
end;

procedure TCPU_8085.op_ANA_E;
begin
  A := A and E;
  UpdateFlag_AND(A);
end;

procedure TCPU_8085.op_ANA_H;
begin
  A := A and H;
  UpdateFlag_AND(A);
end;

procedure TCPU_8085.op_ANA_L;
begin
  A := A and L;
  UpdateFlag_AND(A);
end;

procedure TCPU_8085.op_ANA_M;
var
  HL: iSize16;
  b1: iSize8;
begin
  HL := H shl 8 + L;
  b1 := MemRead(HL);
  A := A and b1;
  UpdateFlag_AND(A);
end;

procedure TCPU_8085.op_ANI;
var
  v: iSize8;
begin
  v := imm8();
  A := A and v;
  UpdateFlag_AND(A);
end;

procedure TCPU_8085.op_ORA_A;
begin
  UpdateFlag_OR(A);
end;

procedure TCPU_8085.op_ORA_B;
begin
  A := A or B;
  UpdateFlag_OR(A);
end;

procedure TCPU_8085.op_ORA_C;
begin
  A := A or C;
  UpdateFlag_OR(A);
end;

procedure TCPU_8085.op_ORA_D;
begin
  A := A or D;
  UpdateFlag_OR(A);
end;

procedure TCPU_8085.op_ORA_E;
begin
  A := A or E;
  UpdateFlag_OR(A);
end;

procedure TCPU_8085.op_ORA_H;
begin
  A := A or H;
  UpdateFlag_OR(A);
end;

procedure TCPU_8085.op_ORA_L;
begin
  A := A or L;
  UpdateFlag_OR(A);
end;

procedure TCPU_8085.op_ORA_M;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  A := A or MemRead(HL);
  UpdateFlag_OR(A);
end;

procedure TCPU_8085.op_ORI;
var
  v: iSize8;
begin
  v := imm8();
  A := A or v;
  UpdateFlag_OR(A);
end;

procedure TCPU_8085.op_XRA_A;
begin
  A := 0;
  UpdateFlag_OR(A);
end;

procedure TCPU_8085.op_XRA_B;
begin
  A := A xor B;
  UpdateFlag_OR(A);
end;

procedure TCPU_8085.op_XRA_C;
begin
  A := A xor C;
  UpdateFlag_OR(A);
end;

procedure TCPU_8085.op_XRA_D;
begin
  A := A xor D;
  UpdateFlag_OR(A);
end;

procedure TCPU_8085.op_XRA_E;
begin
  A := A xor E;
  UpdateFlag_OR(A);
end;

procedure TCPU_8085.op_XRA_H;
begin
  A := A xor H;
  UpdateFlag_OR(A);
end;

procedure TCPU_8085.op_XRA_L;
begin
  A := A xor L;
  UpdateFlag_OR(A);
end;

procedure TCPU_8085.op_XRA_M;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  A := A xor MemRead(HL);
  UpdateFlag_OR(A);
end;

procedure TCPU_8085.op_XRI;
var
  v: iSize8;
begin
  v := imm8();
  A := A xor v;
  UpdateFlag_OR(A);
end;

procedure TCPU_8085.op_CMP_A;
var
  t: iSize8;
begin
  t := 0;
  UpdateFlag_CMP(t, A, A);
end;

procedure TCPU_8085.op_CMP_B;
var
  t: iSize8;
begin
  t := A - B;
  UpdateFlag_CMP(t, A, B);
end;

procedure TCPU_8085.op_CMP_C;
var
  t: iSize8;
begin
  t := A - C;
  UpdateFlag_CMP(t, A, C);
end;

procedure TCPU_8085.op_CMP_D;
var
  t: iSize8;
begin
  t := A - D;
  UpdateFlag_CMP(t, A, D);
end;

procedure TCPU_8085.op_CMP_E;
var
  t: iSize8;
begin
  t := A - E;
  UpdateFlag_CMP(t, A, E);
end;

procedure TCPU_8085.op_CMP_H;
var
  t: iSize8;
begin
  t := A - H;
  UpdateFlag_CMP(t, A, H);
end;

procedure TCPU_8085.op_CMP_L;
var
  t: iSize8;
begin
  t := A - L;
  UpdateFlag_CMP(t, A, L);
end;

procedure TCPU_8085.op_CMP_M;
var
  HL: iSize16;
  t, v: iSize8;
begin
  HL := H shl 8 + L;
  v := MemRead(HL);
  t := A - v;
  UpdateFlag_CMP(t, A, v);
end;

procedure TCPU_8085.op_CPI;
var
  t, v: iSize8;
begin
  v := imm8();
  t := A - v;
  UpdateFlag_CMP(t, A, v);
end;

procedure TCPU_8085.op_CMA;
begin
  A := (not A) and $FF;
end;

procedure TCPU_8085.op_DAA;
var
  cy: boolean;
  correction: iSize8;
  t, lsb, msb: iSize8;
begin
  // Decimal Adjust Accumulator
  cy := F[Flag_C];
  correction := 0;
  lsb := A and $0F;
  msb := A shr 4;
  if (F[Flag_A] or (lsb > 9)) then begin
    correction += $06;
  end;
  if (F[Flag_C] or (msb > 9) or ((msb >= 9) and (lsb > 9))) then begin
    correction += $60;
    cy := True;
  end;
  t := A + correction;
  UpdateFlag_ADD(t, A, correction);
  A := t;
  F[Flag_C] := cy;
end;

procedure TCPU_8085.op_RAL;
var
  b0, b7: iSize8;
begin
  // Rotates A left
  b0 := bool_bit[F[Flag_C]];
  b7 := A and $80;
  A := ((A shl 1) and $FF) or b0;
  F[Flag_C] := b7 <> 0;
  F[Flag_V] := (b7 <> 0) <> ((A and $80) <> 0);
end;

procedure TCPU_8085.op_RAR;
var
  b0: iSize8;
  b7: iSize8;
begin
  // Arithmetic rotate right A
  b0 := A and $01;
  b7 := bool_bit[F[Flag_C]] shl 7;
  A := (A shr 1) or b7;
  F[Flag_C] := b0 <> 0;
  F[Flag_V] := False;
end;

procedure TCPU_8085.op_RLC;
var
  b0, b7: iSize8;
begin
  // Rotate A left with carry
  b0 := A shr 7;
  b7 := A and $80;
  A := ((A shl 1) or b0) and $FF;
  F[Flag_C] := b0 <> 0;
  F[Flag_V] := (b7 <> 0) <> ((A and $80) <> 0);
end;

procedure TCPU_8085.op_RRC;
var
  b0: iSize8;
begin
  // Rotate A right with carry
  b0 := (A and $01);
  A := (A shr 1);
  if (b0 <> 0) then begin
    F[Flag_C] := True;
    A := A or $80;
  end
  else begin
    F[Flag_C] := False;
  end;
  F[Flag_V] := False;
end;



end.
