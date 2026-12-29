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
{$INLINE ON}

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
    procedure op_NotSup3; inline;
    procedure op_NotSup5; inline;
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
    function Run(var addr: iSize16; steps: integer = -1; maxCycles: int64 = -1): integer; override;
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

procedure TCPU_8085.UpdateCPUInfo();
begin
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
  SP := (SP - 1) and $FFFF;
  WriteMemFast(SP, PC shr 8);
  SP := (SP - 1) and $FFFF;
  WriteMemFast(SP, PC and $FF);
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

procedure TCPU_8085.UpdateFlag_INC(const v1: iSize8); inline;
begin
  F[Flag_Z] := (v1 = $00);
  F[Flag_P] := parity_bit[v1];
  F[Flag_S] := (v1 and $80) <> 0;
  F[Flag_A] := (v1 and $0F) = $00;
  F[Flag_V] := (v1 = $80);
  F[Flag_K] := F[Flag_V] or F[Flag_S];
end;

procedure TCPU_8085.UpdateFlag_DCR(const v1: iSize8); inline;
begin
  F[Flag_Z] := (v1 = $00);
  F[Flag_P] := parity_bit[v1];
  F[Flag_S] := (v1 and $80) <> 0;
  F[Flag_A] := (v1 and $0F) <> $0F;
  F[Flag_V] := (v1 = $7F);
  F[Flag_K] := F[Flag_V] or F[Flag_S];
end;

procedure TCPU_8085.UpdateFlag_OR(const v1: iSize8); inline;
begin
  F[Flag_Z] := (v1 = $00);
  F[Flag_P] := parity_bit[v1];
  F[Flag_S] := (v1 and $80) <> 0;
  F[Flag_A] := False;
  F[Flag_C] := False;
  F[Flag_V] := False;
  F[Flag_K] := F[Flag_V] or F[Flag_S];
end;

procedure TCPU_8085.UpdateFlag_AND(const v1: iSize8); inline;
begin
  F[Flag_Z] := (v1 = $00);
  F[Flag_P] := parity_bit[v1];
  F[Flag_S] := (v1 and $80) <> 0;
  F[Flag_A] := True;
  F[Flag_C] := False;
  F[Flag_V] := False;
  F[Flag_K] := F[Flag_V] or F[Flag_S];
end;

procedure TCPU_8085.UpdateFlag_CMP(var v1: iSize8; const v2, v3: iSize8); inline;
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

procedure TCPU_8085.UpdateFlag_SUB(var v1: iSize8; const v2, v3: iSize8); inline;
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

procedure TCPU_8085.UpdateFlag_ADD(var v1: iSize8; const v2, v3: iSize8); inline;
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

procedure TCPU_8085.op_DSUB; inline;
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
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_ARHL; inline;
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
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_RDEL; inline;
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
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_RIM; inline;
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
  if (FActiveIRQs.active[IRQ_RST75]) then begin
    r := r or bit_val[6];
  end;
  if (FActiveIRQs.active[IRQ_RST65]) then begin
    r := r or bit_val[5];
  end;
  if (FActiveIRQs.active[IRQ_RST65]) then begin
    r := r or bit_val[4];
  end;
  if FIRQAllowed then begin
    r := r or bit_val[3];
  end;
  if (FMaskedIRQs.masked[IRQ_RST75]) then begin
    r := r or bit_val[2];
  end;
  if (FMaskedIRQs.masked[IRQ_RST65]) then begin
    r := r or bit_val[1];
  end;
  if (FMaskedIRQs.masked[IRQ_RST65]) then begin
    r := r or bit_val[0];
  end;
  A := r;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_SIM; inline;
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
    FMaskedIRQs.masked[IRQ_RST75] := ((r and bit_val[2]) <> 0);
    FMaskedIRQs.masked[IRQ_RST65] := ((r and bit_val[1]) <> 0);
    FMaskedIRQs.masked[IRQ_RST55] := ((r and bit_val[0]) <> 0);
  end;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_LDHI; inline;
var
  DE: iSize16;
  HL: iSize16;
  b1: iSize8;
begin
  // DE = HL + offset
  HL := H shl 8 + L;
  b1 := ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  DE := ((HL + b1) and $FFFF);
  D := (DE shr 8) and $FF;
  E := DE and $FF;
  Inc(FCycles, 10);
end;

procedure TCPU_8085.op_LDSI; inline;
var
  DE: iSize16;
  b1: iSize8;
begin
  // Load DE with SP plus immediate value
  b1 := ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  DE := ((SP + b1) and $FFFF);
  D := (DE shr 8) and $FF;
  E := DE and $FF;
  Inc(FCycles, 10);
end;

procedure TCPU_8085.op_LHLX; inline;
var
  DE: iSize16;
begin
  DE := D shl 8 + E;
  L := ReadMemFast(DE);
  H := ReadMemFast((DE + 1) and $FFFF);
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_SHLX; inline;
var
  DE: iSize16;
begin
  DE := D shl 8 + E;
  WriteMemFast(DE, L);
  WriteMemFast((DE + 1) and $FFFF, H);
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_NotSup3; inline;
begin
  // No Operation
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_NotSup5; inline;
begin
  // No Operation
  Inc(FCycles, 10);
end;

procedure TCPU_8085.op_RSTV; inline;
begin
  if (F[Flag_V]) then begin
    {$include stack_pushPC.inc}
    PC := $0040;
    Inc(FCycles, 12);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 6);
  end;
end;

procedure TCPU_8085.op_JNK; inline;
var
  addr: iSize16;
begin
  if (not F[Flag_K]) then begin
    {$include PC_imm16.inc}
    Inc(FCycles, 10);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 7);
  end;
end;

procedure TCPU_8085.op_JK; inline;
var
  addr: iSize16;
begin
  if (F[Flag_K]) then begin
    {$include PC_imm16.inc}
    Inc(FCycles, 10);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 7);
  end;
end;

procedure TCPU_8085.op_PUSH_PSW; inline;
begin
  SP := (SP - 1) and $FFFF;
  WriteMemFast(SP, A);
  SP := (SP - 1) and $FFFF;
  WriteMemFast(SP, FlagsToByte());
  Inc(FCycles, 12);
end;

procedure TCPU_8085.op_HLT; inline;
begin
  PC := (PC - 1) and $FFFF;
  state := stop;
  if assigned(OnHalt) then begin
    OnHalt;
  end;
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_RST_75; inline;
begin
  {$include stack_pushPC.inc}
  PC := $003C;
  Inc(FCycles, 12);
end;

procedure TCPU_8085.op_RST_65; inline;
begin
  {$include stack_pushPC.inc}
  PC := $0034;
  Inc(FCycles, 12);
end;

procedure TCPU_8085.op_RST_55; inline;
begin
  {$include stack_pushPC.inc}
  PC := $002C;
  Inc(FCycles, 12);
end;

procedure TCPU_8085.op_RST_45; inline;
begin
  {$include stack_pushPC.inc}
  PC := $0024;
  Inc(FCycles, 12);
end;

procedure TCPU_8085.op_JC; inline;
var
  addr: iSize16;
begin
  if (F[Flag_C]) then begin
    {$include PC_imm16.inc}
    Inc(FCycles, 10);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 7);
  end;
end;

procedure TCPU_8085.op_JNC; inline;
var
  addr: iSize16;
begin
  if (not F[Flag_C]) then begin
    {$include PC_imm16.inc}
    Inc(FCycles, 10);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 7);
  end;
end;

procedure TCPU_8085.op_JZ; inline;
var
  addr: iSize16;
begin
  if (F[Flag_Z]) then begin
    {$include PC_imm16.inc}
    Inc(FCycles, 10);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 7);
  end;
end;

procedure TCPU_8085.op_JNZ; inline;
var
  addr: iSize16;
begin
  if (not F[Flag_Z]) then begin
    {$include PC_imm16.inc}
    Inc(FCycles, 10);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 7);
  end;
end;

procedure TCPU_8085.op_JM; inline;
var
  addr: iSize16;
begin
  if (F[Flag_S]) then begin
    {$include PC_imm16.inc}
    Inc(FCycles, 10);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 7);
  end;
end;

procedure TCPU_8085.op_JP; inline;
var
  addr: iSize16;
begin
  if (not F[Flag_S]) then begin
    {$include PC_imm16.inc}
    Inc(FCycles, 10);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 7);
  end;
end;

procedure TCPU_8085.op_JPE; inline;
var
  addr: iSize16;
begin
  if (F[Flag_P]) then begin
    {$include PC_imm16.inc}
    Inc(FCycles, 10);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 7);
  end;
end;

procedure TCPU_8085.op_JPO; inline;
var
  addr: iSize16;
begin
  if (not F[Flag_P]) then begin
    {$include PC_imm16.inc}
    Inc(FCycles, 10);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 7);
  end;
end;

procedure TCPU_8085.op_CZ; inline;
var
  Data: iSize16;
begin
  if (F[Flag_Z]) then begin
    {$include data_imm16.inc}
    {$include stack_pushPC.inc}
    PC := Data;
    Inc(FCycles, 18);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 9);
  end;
end;

procedure TCPU_8085.op_CNZ; inline;
var
  Data: iSize16;
begin
  if (not F[Flag_Z]) then begin
    {$include data_imm16.inc}
    {$include stack_pushPC.inc}
    PC := Data;
    Inc(FCycles, 18);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 9);
  end;
end;

procedure TCPU_8085.op_CC; inline;
var
  Data: iSize16;
begin
  if (F[Flag_C]) then begin
    {$include data_imm16.inc}
    {$include stack_pushPC.inc}
    PC := Data;
    Inc(FCycles, 18);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 9);
  end;
end;

procedure TCPU_8085.op_CM; inline;
var
  Data: iSize16;
begin
  if (F[Flag_S]) then begin
    {$include data_imm16.inc}
    {$include stack_pushPC.inc}
    PC := Data;
    Inc(FCycles, 18);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 9);
  end;
end;

procedure TCPU_8085.op_CPE; inline;
var
  Data: iSize16;
begin
  if (F[Flag_P]) then begin
    {$include data_imm16.inc}
    {$include stack_pushPC.inc}
    PC := Data;
    Inc(FCycles, 18);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 9);
  end;
end;

procedure TCPU_8085.op_CNC; inline;
var
  Data: iSize16;
begin
  if (not F[Flag_C]) then begin
    {$include data_imm16.inc}
    {$include stack_pushPC.inc}
    PC := Data;
    Inc(FCycles, 18);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 9);
  end;
end;

procedure TCPU_8085.op_CPO; inline;
var
  Data: iSize16;
begin
  if (not F[Flag_P]) then begin
    {$include data_imm16.inc}
    {$include stack_pushPC.inc}
    PC := Data;
    Inc(FCycles, 18);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 9);
  end;
end;

procedure TCPU_8085.op_CP; inline;
var
  Data: iSize16;
begin
  if (not F[Flag_S]) then begin
    {$include data_imm16.inc}
    {$include stack_pushPC.inc}
    PC := Data;
    Inc(FCycles, 18);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 9);
  end;
end;

procedure TCPU_8085.op_RM; inline;
begin
  if (F[Flag_S]) then begin
    {$include stack_pullPC.inc}
    Inc(FCycles, 12);
  end
  else begin
    Inc(FCycles, 6);
  end;
end;

procedure TCPU_8085.op_RPE; inline;
begin
  if (F[Flag_P]) then begin
    {$include stack_pullPC.inc}
    Inc(FCycles, 12);
  end
  else begin
    Inc(FCycles, 6);
  end;
end;

procedure TCPU_8085.op_RC; inline;
begin
  if (F[Flag_C]) then begin
    {$include stack_pullPC.inc}
    Inc(FCycles, 12);
  end
  else begin
    Inc(FCycles, 6);
  end;
end;

procedure TCPU_8085.op_RNC; inline;
begin
  if (not F[Flag_C]) then begin
    {$include stack_pullPC.inc}
    Inc(FCycles, 12);
  end
  else begin
    Inc(FCycles, 6);
  end;
end;

procedure TCPU_8085.op_RZ; inline;
begin
  if (F[Flag_Z]) then begin
    {$include stack_pullPC.inc}
    Inc(FCycles, 12);
  end
  else begin
    Inc(FCycles, 6);
  end;
end;

procedure TCPU_8085.op_RNZ; inline;
begin
  if (not F[Flag_Z]) then begin
    {$include stack_pullPC.inc}
    Inc(FCycles, 12);
  end
  else begin
    Inc(FCycles, 6);
  end;
end;

procedure TCPU_8085.op_RPO; inline;
begin
  if (not F[Flag_P]) then begin
    {$include stack_pullPC.inc}
    Inc(FCycles, 12);
  end
  else begin
    Inc(FCycles, 6);
  end;
end;

procedure TCPU_8085.op_RP; inline;
begin
  if (not F[Flag_S]) then begin
    {$include stack_pullPC.inc}
    Inc(FCycles, 12);
  end
  else begin
    Inc(FCycles, 6);
  end;
end;

procedure TCPU_8085.op_ADC_A; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + A + cy;
  UpdateFlag_ADD(t, A, A);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ADC_B; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + B + cy;
  UpdateFlag_ADD(t, A, B);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ADC_C; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + C + cy;
  UpdateFlag_ADD(t, A, C);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ADC_D; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + D + cy;
  UpdateFlag_ADD(t, A, D);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ADC_E; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + E + cy;
  UpdateFlag_ADD(t, A, E);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ADC_H; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + H + cy;
  UpdateFlag_ADD(t, A, H);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ADC_L; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + L + cy;
  UpdateFlag_ADD(t, A, L);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ADC_M; inline;
var
  t, Data, cy: iSize8;
begin
  {$include data_(HL).inc}
  cy := bool_bit[F[Flag_C]];
  t := A + Data + cy;
  UpdateFlag_ADD(t, A, Data);
  A := t;
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_ACI; inline;
var
  t, Data, cy: iSize8;
begin
  {$include data_imm8.inc}
  cy := bool_bit[F[Flag_C]];
  t := A + Data + cy;
  UpdateFlag_ADD(t, A, Data);
  A := t;
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_ADD_A; inline;
var
  t: iSize8;
begin
  // Add A to A
  t := A + A;
  UpdateFlag_ADD(t, A, A);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ADD_B; inline;
var
  t: iSize8;
begin
  // Add B to A
  t := A + B;
  UpdateFlag_ADD(t, A, B);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ADD_C; inline;
var
  t: iSize8;
begin
  // Add C to A
  t := A + C;
  UpdateFlag_ADD(t, A, C);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ADD_D; inline;
var
  t: iSize8;
begin
  // Add D to A
  t := A + D;
  UpdateFlag_ADD(t, A, D);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ADD_E; inline;
var
  t: iSize8;
begin
  // Add E to A
  t := A + E;
  UpdateFlag_ADD(t, A, E);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ADD_H; inline;
var
  t: iSize8;
begin
  // Add H to A
  t := A + H;
  UpdateFlag_ADD(t, A, H);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ADD_L; inline;
var
  t: iSize8;
begin
  // Add L to A
  t := A + L;
  UpdateFlag_ADD(t, A, L);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ADD_M; inline;
var
  t, Data: iSize8;
begin
  // Add (HL) to A
  {$include data_(HL).inc}
  t := A + Data;
  UpdateFlag_ADD(t, A, Data);
  A := t;
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_ADI; inline;
var
  t, Data: iSize8;
begin
  // Add immediate to A
  {$include data_imm8.inc}
  t := A + Data;
  UpdateFlag_ADD(t, A, Data);
  A := t;
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_DAD_B; inline;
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
  Inc(FCycles, 10);
end;

procedure TCPU_8085.op_DAD_D; inline;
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
  Inc(FCycles, 10);
end;

procedure TCPU_8085.op_DAD_H; inline;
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
  Inc(FCycles, 10);
end;

procedure TCPU_8085.op_DAD_SP; inline;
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
  Inc(FCycles, 10);
end;

procedure TCPU_8085.op_INR_A; inline;
begin
  // Increments A
  A := (A + 1) and $FF;
  UpdateFlag_INC(A);
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_INR_B; inline;
begin
  // Increments B
  B := (B + 1) and $FF;
  UpdateFlag_INC(B);
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_INR_C; inline;
begin
  // Increments C
  C := (C + 1) and $FF;
  UpdateFlag_INC(C);
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_INR_D; inline;
begin
  // Increments D
  D := (D + 1) and $FF;
  UpdateFlag_INC(D);
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_INR_E; inline;
begin
  // Increments E
  E := (E + 1) and $FF;
  UpdateFlag_INC(E);
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_INR_H; inline;
begin
  // Increments H
  H := (H + 1) and $FF;
  UpdateFlag_INC(H);
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_INR_L; inline;
begin
  // Increments L
  L := (L + 1) and $FF;
  UpdateFlag_INC(L);
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_INR_M; inline;
var
  HL: iSize16;
  t: iSize8;
begin
  // Increment Memory
  HL := H shl 8 + L;
  t := (ReadMemFast(HL) + 1) and $FF;
  WriteMemFast(HL, t);
  UpdateFlag_INC(t);
  Inc(FCycles, 10);
end;

procedure TCPU_8085.op_INX_B; inline;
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
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_INX_D; inline;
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
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_INX_H; inline;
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
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_INX_SP; inline;
begin
  // Increments SP
  SP := (SP + 1) and $FFFF;
  F[Flag_K] := (SP = $0000);
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_SUB_A; inline;
var
  t: iSize8;
begin
  t := 0;
  UpdateFlag_SUB(t, A, A);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_SUB_B; inline;
var
  t: iSize8;
begin
  t := A - B;
  UpdateFlag_SUB(t, A, B);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_SUB_C; inline;
var
  t: iSize8;
begin
  t := A - C;
  UpdateFlag_SUB(t, A, C);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_SUB_D; inline;
var
  t: iSize8;
begin
  t := A - D;
  UpdateFlag_SUB(t, A, D);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_SUB_E; inline;
var
  t: iSize8;
begin
  t := A - E;
  UpdateFlag_SUB(t, A, E);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_SUB_H; inline;
var
  t: iSize8;
begin
  t := A - H;
  UpdateFlag_SUB(t, A, H);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_SUB_L; inline;
var
  t: iSize8;
begin
  t := A - L;
  UpdateFlag_SUB(t, A, L);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_SUB_M; inline;
var
  Data, t: iSize8;
begin
  {$include data_(HL).inc}
  t := A - Data;
  UpdateFlag_SUB(t, A, Data);
  A := t;
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_SUI; inline;
var
  t, Data: iSize8;
begin
  {$include data_imm8.inc}
  t := A - Data;
  UpdateFlag_SUB(t, A, Data);
  A := t;
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_SBB_A; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := -cy;
  UpdateFlag_SUB(t, A, A);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_SBB_B; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - B - cy;
  UpdateFlag_SUB(t, A, B);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_SBB_C; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - C - cy;
  UpdateFlag_SUB(t, A, C);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_SBB_D; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - D - cy;
  UpdateFlag_SUB(t, A, D);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_SBB_E; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - E - cy;
  UpdateFlag_SUB(t, A, E);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_SBB_H; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - H - cy;
  UpdateFlag_SUB(t, A, H);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_SBB_L; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - L - cy;
  UpdateFlag_SUB(t, A, L);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_SBB_M; inline;
var
  t, Data, cy: iSize8;
begin
  {$include data_(HL).inc}
  cy := bool_bit[F[Flag_C]];
  t := A - Data - cy;
  UpdateFlag_SUB(t, A, Data);
  A := t;
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_SBI; inline;
var
  t, Data, cy: iSize8;
begin
  {$include data_imm8.inc}
  cy := bool_bit[F[Flag_C]];
  t := A - Data - cy;
  UpdateFlag_SUB(t, A, Data);
  A := t;
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_DCR_A; inline;
begin
  // Decrement A
  A := (A - 1) and $FF;
  UpdateFlag_DCR(A);
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_DCR_B; inline;
begin
  // Decrement B
  B := (B - 1) and $FF;
  UpdateFlag_DCR(B);
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_DCR_C; inline;
begin
  // Decrement C
  C := (C - 1) and $FF;
  UpdateFlag_DCR(C);
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_DCR_D; inline;
begin
  // Decrement D
  D := (D - 1) and $FF;
  UpdateFlag_DCR(D);
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_DCR_E; inline;
begin
  // Decrement E
  E := (E - 1) and $FF;
  UpdateFlag_DCR(E);
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_DCR_H; inline;
begin
  // Decrement H
  H := (H - 1) and $FF;
  UpdateFlag_DCR(H);
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_DCR_L; inline;
begin
  // Decrement L
  L := (L - 1) and $FF;
  UpdateFlag_DCR(L);
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_DCR_M; inline;
var
  HL: iSize16;
  t: iSize8;
begin
  // Decrement Memmory
  HL := H shl 8 + L;
  t := (ReadMemFast(HL) - 1) and $FF;
  WriteMemFast(HL, t);
  UpdateFlag_DCR(t);
  Inc(FCycles, 10);
end;

procedure TCPU_8085.op_DCX_B; inline;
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
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_DCX_D; inline;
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
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_DCX_H; inline;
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
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_DCX_SP; inline;
begin
  // Decrement SP
  SP := (SP - 1) and $FFFF;
  F[Flag_K] := (SP = $FFFF);
  Inc(FCycles, 5);
end;

procedure TCPU_8085.op_ANA_A; inline;
begin
  // A = A and A
  UpdateFlag_AND(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ANA_B; inline;
begin
  A := A and B;
  UpdateFlag_AND(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ANA_C; inline;
begin
  A := A and C;
  UpdateFlag_AND(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ANA_D; inline;
begin
  A := A and D;
  UpdateFlag_AND(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ANA_E; inline;
begin
  A := A and E;
  UpdateFlag_AND(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ANA_H; inline;
begin
  A := A and H;
  UpdateFlag_AND(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ANA_L; inline;
begin
  A := A and L;
  UpdateFlag_AND(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ANA_M; inline;
var
  Data: iSize8;
begin
  {$include data_(HL).inc}
  A := A and Data;
  UpdateFlag_AND(A);
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_ANI; inline;
var
  Data: iSize8;
begin
  {$include data_imm8.inc}
  A := A and Data;
  UpdateFlag_AND(A);
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_ORA_A; inline;
begin
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ORA_B; inline;
begin
  A := A or B;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ORA_C; inline;
begin
  A := A or C;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ORA_D; inline;
begin
  A := A or D;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ORA_E; inline;
begin
  A := A or E;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ORA_H; inline;
begin
  A := A or H;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ORA_L; inline;
begin
  A := A or L;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_ORA_M; inline;
var
  Data: iSize16;
begin
  {$include data_(HL).inc}
  A := A or Data;
  UpdateFlag_OR(A);
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_ORI; inline;
var
  Data: iSize8;
begin
  {$include data_imm8.inc}
  A := A or Data;
  UpdateFlag_OR(A);
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_XRA_A; inline;
begin
  A := 0;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_XRA_B; inline;
begin
  A := A xor B;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_XRA_C; inline;
begin
  A := A xor C;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_XRA_D; inline;
begin
  A := A xor D;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_XRA_E; inline;
begin
  A := A xor E;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_XRA_H; inline;
begin
  A := A xor H;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_XRA_L; inline;
begin
  A := A xor L;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_XRA_M; inline;
var
  Data: iSize16;
begin
  {$include data_(HL).inc}
  A := A xor Data;
  UpdateFlag_OR(A);
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_XRI; inline;
var
  Data: iSize8;
begin
  {$include data_imm8.inc}
  A := A xor Data;
  UpdateFlag_OR(A);
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_CMP_A; inline;
var
  t: iSize8;
begin
  t := 0;
  UpdateFlag_CMP(t, A, A);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_CMP_B; inline;
var
  t: iSize8;
begin
  t := A - B;
  UpdateFlag_CMP(t, A, B);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_CMP_C; inline;
var
  t: iSize8;
begin
  t := A - C;
  UpdateFlag_CMP(t, A, C);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_CMP_D; inline;
var
  t: iSize8;
begin
  t := A - D;
  UpdateFlag_CMP(t, A, D);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_CMP_E; inline;
var
  t: iSize8;
begin
  t := A - E;
  UpdateFlag_CMP(t, A, E);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_CMP_H; inline;
var
  t: iSize8;
begin
  t := A - H;
  UpdateFlag_CMP(t, A, H);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_CMP_L; inline;
var
  t: iSize8;
begin
  t := A - L;
  UpdateFlag_CMP(t, A, L);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_CMP_M; inline;
var
  t, Data: iSize8;
begin
  {$include data_(HL).inc}
  t := A - Data;
  UpdateFlag_CMP(t, A, Data);
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_CPI; inline;
var
  t, Data: iSize8;
begin
  {$include data_imm8.inc}
  t := A - Data;
  UpdateFlag_CMP(t, A, Data);
  Inc(FCycles, 7);
end;

procedure TCPU_8085.op_CMA; inline;
begin
  A := (not A) and $FF;
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_DAA; inline;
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
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_RAL; inline;
var
  b0, b7: iSize8;
begin
  // Rotates A left
  b0 := bool_bit[F[Flag_C]];
  b7 := A and $80;
  A := ((A shl 1) and $FF) or b0;
  F[Flag_C] := b7 <> 0;
  F[Flag_V] := (b7 <> 0) <> ((A and $80) <> 0);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_RAR; inline;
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
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_RLC; inline;
var
  b0, b7: iSize8;
begin
  // Rotate A left with carry
  b0 := A shr 7;
  b7 := A and $80;
  A := ((A shl 1) or b0) and $FF;
  F[Flag_C] := b0 <> 0;
  F[Flag_V] := (b7 <> 0) <> ((A and $80) <> 0);
  Inc(FCycles, 4);
end;

procedure TCPU_8085.op_RRC; inline;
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
  Inc(FCycles, 4);
end;

function TCPU_8085.ExecuteOpcode: POpcode;
var
  opcode: iSize8;
begin
  {$include CPUClassExecuteOpcode_Header.inc}
  {$include CPUDispatch_8085.inc}
  {$include CPUClassExecuteOpcode_Footer.inc}
end;

function TCPU_8085.Run(var addr: iSize16; steps: integer = -1; maxCycles: int64 = -1): integer;
var
  opcode: iSize8;
  batch, remaining: integer;
  running: boolean;
begin
  {$include CPUClassRun_Header.inc}
  {$include CPUDispatch_8085.inc}
  {$include CPUClassRun_Footer.inc}
end;

end.
