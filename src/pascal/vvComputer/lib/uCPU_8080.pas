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
unit uCPU_8080;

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
  Flag_V = 1;  // 8085 only
  Flag_U1 = 1; // 8085 only
  Flag_P = 2;
  Flag_U2 = 3;
  Flag_A = 4;
  Flag_K = 5;  // 8085 only
  Flag_U3 = 5; // 8085 only
  Flag_Z = 6;
  Flag_S = 7;

type

  E80xxFamily = (I8080, U8080, I8085, U8085);

  { TCPU_8080 }

  TCPU_8080 = class(TCPU_ClassA)
  protected
    procedure UpdateZPS(const t: iSize8); inline;
    procedure UpdateFlag_INC(const t: iSize8); inline;
    procedure UpdateFlag_DCR(const t: iSize8); inline;
    procedure UpdateFlag_OR(const v1: iSize8); inline;
    procedure UpdateFlag_AND(const v1, v2, v3: iSize8); inline;
    procedure UpdateFlag_SUB(var v1: iSize8; const v2, v3: iSize8); inline;
    procedure UpdateFlag_ADD(var v1: iSize8; const v2, v3: iSize8); inline;
  protected
    // 8080 Registers
    A: iSize8;
    B: iSize8;
    C: iSize8;
    D: iSize8;
    E: iSize8;
    H: iSize8;
    L: iSize8;
    SP: iSize16;
  private
    // Emulator hooks
    FReadIO: ReadIOCall;
    FWriteIO: WriteIOCall;
    procedure writeBC(const BC: iSize16);
    procedure writeDE(const DE: iSize16);
    procedure writeHL(const HL: iSize16);
    function readBC: iSize16;
    function readDE: iSize16;
    function readHL: iSize16;
  public
    property rA: iSize8 read A write A;
    property rB: iSize8 read B write B;
    property rC: iSize8 read C write C;
    property rD: iSize8 read D write D;
    property rE: iSize8 read E write E;
    property rH: iSize8 read H write H;
    property rL: iSize8 read L write L;
    property rSP: iSize16 read SP write SP;
    property rBC: iSize16 read readBC write writeBC;
    property rDE: iSize16 read readDE write writeDE;
    property rHL: iSize16 read readHL write writeHL;
    property ReadIO: ReadIOCall read FReadIO write FReadIO;
    property WriteIO: WriteIOCall read FWriteIO write FWriteIO;
  protected
    procedure FlagsFromByte(const aByte: iSize8);
    function FlagsToByte: iSize8;
  protected
    procedure op_ACI; inline;
    procedure op_ADC_A; inline;
    procedure op_ADC_B; inline;
    procedure op_ADC_C; inline;
    procedure op_ADC_D; inline;
    procedure op_ADC_E; inline;
    procedure op_ADC_H; inline;
    procedure op_ADC_L; inline;
    procedure op_ADC_M; inline;
    procedure op_ADI; inline;
    procedure op_ADD_A; inline;
    procedure op_ADD_B; inline;
    procedure op_ADD_C; inline;
    procedure op_ADD_D; inline;
    procedure op_ADD_E; inline;
    procedure op_ADD_H; inline;
    procedure op_ADD_L; inline;
    procedure op_ADD_M; inline;
    procedure op_ANA_A; inline;
    procedure op_ANA_B; inline;
    procedure op_ANA_C; inline;
    procedure op_ANA_D; inline;
    procedure op_ANA_E; inline;
    procedure op_ANA_H; inline;
    procedure op_ANA_L; inline;
    procedure op_ANA_M; inline;
    procedure op_ANI; inline;
    procedure op_CALL; inline;
    procedure op_CC; inline;
    procedure op_CNC; inline;
    procedure op_CZ; inline;
    procedure op_CNZ; inline;
    procedure op_CP; inline;
    procedure op_CPE; inline;
    procedure op_CPO; inline;
    procedure op_CM; inline;
    procedure op_CMA; inline;
    procedure op_CMC; inline;
    procedure op_CMP_A; inline;
    procedure op_CMP_B; inline;
    procedure op_CMP_C; inline;
    procedure op_CMP_D; inline;
    procedure op_CMP_E; inline;
    procedure op_CMP_H; inline;
    procedure op_CMP_L; inline;
    procedure op_CMP_M; inline;
    procedure op_CPI; inline;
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
    procedure op_DI; inline;
    procedure op_EI; inline;
    procedure op_HLT; inline;
    procedure op_IN; inline;
    procedure op_OUT; inline;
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
    procedure op_JZ; inline;
    procedure op_JC; inline;
    procedure op_JM; inline;
    procedure op_JP; inline;
    procedure op_JMP; inline;
    procedure op_JNC; inline;
    procedure op_JNZ; inline;
    procedure op_JPE; inline;
    procedure op_JPO; inline;
    procedure op_LDA; inline;
    procedure op_LDAX_B; inline;
    procedure op_LDAX_D; inline;
    procedure op_LHLD; inline;
    procedure op_LXI_B; inline;
    procedure op_LXI_D; inline;
    procedure op_LXI_H; inline;
    procedure op_LXI_SP; inline;
    procedure op_MOV; inline;
    procedure op_MOV_AB; inline;
    procedure op_MOV_AC; inline;
    procedure op_MOV_AD; inline;
    procedure op_MOV_AE; inline;
    procedure op_MOV_AH; inline;
    procedure op_MOV_AL; inline;
    procedure op_MOV_AM; inline;
    procedure op_MOV_BA; inline;
    procedure op_MOV_BC; inline;
    procedure op_MOV_BD; inline;
    procedure op_MOV_BE; inline;
    procedure op_MOV_BH; inline;
    procedure op_MOV_BL; inline;
    procedure op_MOV_BM; inline;
    procedure op_MOV_CA; inline;
    procedure op_MOV_CB; inline;
    procedure op_MOV_CD; inline;
    procedure op_MOV_CE; inline;
    procedure op_MOV_CH; inline;
    procedure op_MOV_CL; inline;
    procedure op_MOV_CM; inline;
    procedure op_MOV_DA; inline;
    procedure op_MOV_DB; inline;
    procedure op_MOV_DC; inline;
    procedure op_MOV_DE; inline;
    procedure op_MOV_DH; inline;
    procedure op_MOV_DL; inline;
    procedure op_MOV_DM; inline;
    procedure op_MOV_EA; inline;
    procedure op_MOV_EB; inline;
    procedure op_MOV_EC; inline;
    procedure op_MOV_ED; inline;
    procedure op_MOV_EH; inline;
    procedure op_MOV_EL; inline;
    procedure op_MOV_EM; inline;
    procedure op_MOV_HA; inline;
    procedure op_MOV_HB; inline;
    procedure op_MOV_HC; inline;
    procedure op_MOV_HD; inline;
    procedure op_MOV_HE; inline;
    procedure op_MOV_HL; inline;
    procedure op_MOV_HM; inline;
    procedure op_MOV_LA; inline;
    procedure op_MOV_LB; inline;
    procedure op_MOV_LC; inline;
    procedure op_MOV_LD; inline;
    procedure op_MOV_LE; inline;
    procedure op_MOV_LH; inline;
    procedure op_MOV_LM; inline;
    procedure op_MOV_MA; inline;
    procedure op_MOV_MB; inline;
    procedure op_MOV_MC; inline;
    procedure op_MOV_MD; inline;
    procedure op_MOV_ME; inline;
    procedure op_MOV_MH; inline;
    procedure op_MOV_ML; inline;
    procedure op_MVI_A; inline;
    procedure op_MVI_B; inline;
    procedure op_MVI_C; inline;
    procedure op_MVI_D; inline;
    procedure op_MVI_E; inline;
    procedure op_MVI_H; inline;
    procedure op_MVI_L; inline;
    procedure op_MVI_Mi; inline;
    procedure op_NOP; inline;
    procedure op_ORA_A; inline;
    procedure op_ORA_B; inline;
    procedure op_ORA_C; inline;
    procedure op_ORA_D; inline;
    procedure op_ORA_E; inline;
    procedure op_ORA_H; inline;
    procedure op_ORA_L; inline;
    procedure op_ORA_M; inline;
    procedure op_ORI; inline;
    procedure op_PCHL; inline;
    procedure op_POP_B; inline;
    procedure op_POP_D; inline;
    procedure op_POP_H; inline;
    procedure op_POP_PSW; inline;
    procedure op_PUSH_B; inline;
    procedure op_PUSH_D; inline;
    procedure op_PUSH_H; inline;
    procedure op_PUSH_PSW; inline;
    procedure op_RAL; inline;
    procedure op_RAR; inline;
    procedure op_RC; inline;
    procedure op_RET; inline;
    procedure op_RLC; inline;
    procedure op_RM; inline;
    procedure op_RNC; inline;
    procedure op_RNZ; inline;
    procedure op_RP; inline;
    procedure op_RPE; inline;
    procedure op_RPO; inline;
    procedure op_RRC; inline;
    procedure op_RST_0; inline;
    procedure op_RST_1; inline;
    procedure op_RST_2; inline;
    procedure op_RST_3; inline;
    procedure op_RST_4; inline;
    procedure op_RST_5; inline;
    procedure op_RST_6; inline;
    procedure op_RST_7; inline;
    procedure op_RZ; inline;
    procedure op_SBB_A; inline;
    procedure op_SBB_B; inline;
    procedure op_SBB_C; inline;
    procedure op_SBB_D; inline;
    procedure op_SBB_E; inline;
    procedure op_SBB_H; inline;
    procedure op_SBB_L; inline;
    procedure op_SBB_M; inline;
    procedure op_SBI; inline;
    procedure op_SHLD; inline;
    procedure op_SPHL; inline;
    procedure op_STA; inline;
    procedure op_STAX_B; inline;
    procedure op_STAX_D; inline;
    procedure op_STC; inline;
    procedure op_SUB_A; inline;
    procedure op_SUB_B; inline;
    procedure op_SUB_C; inline;
    procedure op_SUB_D; inline;
    procedure op_SUB_E; inline;
    procedure op_SUB_H; inline;
    procedure op_SUB_L; inline;
    procedure op_SUB_M; inline;
    procedure op_SUI; inline;
    procedure op_XCHG; inline;
    procedure op_XRA_A; inline;
    procedure op_XRA_B; inline;
    procedure op_XRA_C; inline;
    procedure op_XRA_D; inline;
    procedure op_XRA_E; inline;
    procedure op_XRA_H; inline;
    procedure op_XRA_L; inline;
    procedure op_XRA_M; inline;
    procedure op_XRI; inline;
    procedure op_XTHL; inline;
  protected
    procedure op_NotSup; inline;
    procedure op_IlgJmp; inline;
    procedure op_IlgCall; inline;
    procedure op_IlgRet; inline;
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

constructor TCPU_8080.Create;
begin
  inherited Create;
  SetLength(OpCodes, 256);
  {$include CPUTable_8080.inc}
end;

procedure TCPU_8080.Reset();
begin
  A := 0;
  B := 0;
  C := 0;
  D := 0;
  E := 0;
  H := 0;
  L := 0;
  SP := 0;
  PC := ResetAddress;
  FlagsFromByte(%00000010);
  state := active;
  FIRQAllowed := False;
  FOpers := 0;
  FCycles := 0;
  NotifyReset;
end;

procedure TCPU_8080.UpdateCPUStatus(fillExtra: boolean = True);
var
  i: integer;
begin
  with FStatus do begin
    regs[0] := A;
    regs[1] := B;
    regs[2] := C;
    regs[3] := D;
    regs[4] := E;
    regs[5] := H;
    regs[6] := L;
    regs[7] := PC;
    regs[8] := SP;
    for i := 0 to 7 do begin
      flags[i] := F[i];
    end;
    if (fillExtra) then begin
      extras[0] := ReadMemPeek(PC);
      extras[1] := ReadMemPeek((PC + 1) and $FFFF);
      extras[2] := ReadMemPeek((PC + 2) and $FFFF);
      extras[3] := ReadMemPeek(B shl 8 + C);
      extras[4] := ReadMemPeek(D shl 8 + E);
      extras[5] := ReadMemPeek(H shl 8 + L);
      extras[6] := ReadMemPeek(SP) + ReadMemPeek((SP + 1) and $FFFF) shl 8;
    end;
  end;
end;

procedure TCPU_8080.UpdateCPUInfo();
begin
  ;
  with FInfo do begin
    dataSize := 8;
    addrSize := 16;
    PCreg := 7;
    numRegs := 9;
    regsName := ['A', 'B', 'C', 'D', 'E', 'H', 'L', 'PC', 'SP'];
    regsSize := [1, 1, 1, 1, 1, 1, 1, 2, 2];
    numFlags := 8;
    flagsName := ['c', '-', 'p', '-', 'a', '-', 'z', 's'];
    numExtras := 7;
    extrasName := ['(PC)', '(PC+1)', '(PC+2)', '(BC)', '(DE)', '(HL)', '(SP)'];
    extrasSize := [1, 1, 1, 1, 1, 1, 2];
    littleEndian := True;
    numIRQs := 8;
    IRQsName := ['Reset', 'RST_1', 'RST_2', 'RST_3', 'RST_4', 'RST_5', 'RST_6', 'RST_7'];
    IRQsNMI := [True, False, False, False, False, False, False, False];
  end;
end;

procedure TCPU_8080.FlagsFromByte(const aByte: iSize8);
var
  i: integer;
begin
  for i := 0 to 7 do begin
    F[i] := (aByte and bit_val[i]) <> 0;
  end;
end;

function TCPU_8080.FlagsToByte: iSize8;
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

procedure TCPU_8080.DoIRQ(int: integer);
begin
  if (state = wait) then begin
    state := active;
  end;
  ClearIRQ(int);
  {$include stack_pushPC.inc}
  case (int) of
    0: begin
      PC := $0000;
    end;
    1: begin
      PC := $0008;
    end;
    2: begin
      PC := $0010;
    end;
    3: begin
      PC := $0018;
    end;
    4: begin
      PC := $0020;
    end;
    5: begin
      PC := $0028;
    end;
    6: begin
      PC := $0030;
    end;
    7: begin
      PC := $0038;
    end;
    else begin
      PC := $0000;
    end;
  end;
end;

procedure TCPU_8080.UpdateZPS(const t: iSize8); inline;
begin
  F[Flag_Z] := (t = $00);
  F[Flag_P] := parity_bit[t];
  F[Flag_S] := (t and $80) <> 0;
end;

procedure TCPU_8080.UpdateFlag_INC(const t: iSize8); inline;
begin
  F[Flag_Z] := (t = $00);
  F[Flag_P] := parity_bit[t];
  F[Flag_S] := (t and $80) <> 0;
  F[Flag_A] := (t and $0F) = $00;
end;

procedure TCPU_8080.UpdateFlag_DCR(const t: iSize8); inline;
begin
  F[Flag_Z] := (t = $00);
  F[Flag_P] := parity_bit[t];
  F[Flag_S] := (t and $80) <> 0;
  F[Flag_A] := (t and $0F) <> $0F;
end;

procedure TCPU_8080.UpdateFlag_OR(const v1: iSize8); inline;
begin
  F[Flag_Z] := (v1 = $00);
  F[Flag_P] := parity_bit[v1];
  F[Flag_S] := (v1 and $80) <> 0;
  F[Flag_A] := False;
  F[Flag_C] := False;
end;

procedure TCPU_8080.UpdateFlag_AND(const v1, v2, v3: iSize8); inline;
begin
  F[Flag_C] := False;
  F[Flag_A] := ((v2 or v3) and $08) <> 0;
  F[Flag_Z] := (v1 = $00);
  F[Flag_P] := parity_bit[v1];
  F[Flag_S] := (v1 and $80) <> 0;
end;

procedure TCPU_8080.UpdateFlag_SUB(var v1: iSize8; const v2, v3: iSize8); inline;
begin
  F[Flag_C] := (v1 < 0);
  v1 := v1 and $FF;
  F[Flag_A] := ((v1 xor v2 xor v3) and $10) = 0;
  F[Flag_Z] := (v1 = $00);
  F[Flag_P] := parity_bit[v1];
  F[Flag_S] := (v1 and $80) <> 0;
end;

procedure TCPU_8080.UpdateFlag_ADD(var v1: iSize8; const v2, v3: iSize8); inline;
begin
  F[Flag_C] := (v1 > $FF);
  v1 := v1 and $FF;
  F[Flag_A] := ((v1 xor v2 xor v3) and $10) <> 0;
  F[Flag_Z] := (v1 = $00);
  F[Flag_P] := parity_bit[v1];
  F[Flag_S] := (v1 and $80) <> 0;
end;

procedure TCPU_8080.writeBC(const BC: iSize16);
begin
  B := (BC shr 8) and $FF;
  C := BC and $FF;
end;

procedure TCPU_8080.writeDE(const DE: iSize16);
begin
  D := (DE shr 8) and $FF;
  E := DE and $FF;
end;

procedure TCPU_8080.writeHL(const HL: iSize16);
begin
  H := (HL shr 8) and $FF;
  L := HL and $FF;
end;

function TCPU_8080.readBC: iSize16;
begin
  Result := B shl 8 + C;
end;

function TCPU_8080.readDE: iSize16;
begin
  Result := D shl 8 + E;
end;

function TCPU_8080.readHL: iSize16;
begin
  Result := H shl 8 + L;
end;

procedure TCPU_8080.op_NOP; inline;
begin
  // No Operation
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_HLT; inline;
begin
  PC := (PC - 1) and $FFFF;
  state := stop;
  if assigned(OnHalt) then begin
    OnHalt;
  end;
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_IN; inline;
var
  Data: uint8;
begin
  {$include data_imm8.inc}
  if Assigned(ReadIO) then begin
    A := ReadIO(Data);
  end;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_OUT; inline;
var
  Data: uint8;
begin
  {$include data_imm8.inc}
  if Assigned(WriteIO) then begin
    WriteIO(Data, A);
  end;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_CMC; inline;
begin
  F[Flag_C] := not F[Flag_C];
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_STC; inline;
begin
  F[Flag_C] := True;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_DI; inline;
begin
  FIRQAllowed := False;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_EI; inline;
begin
  FIRQAllowed := True;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_JMP; inline;
var
  addr: iSize16;
begin
  {$include PC_imm16.inc}
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_CALL; inline;
var
  addr: uint16;
begin
  {$include addr_imm16.inc}
  {$include stack_pushPC.inc}
  PC := addr;
  Inc(FCycles, 17);
end;

procedure TCPU_8080.op_RET; inline;
begin
  {$include stack_pullPC.inc}
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_RST_0; inline;
begin
  {$include stack_pushPC.inc}
  PC := $0000;
  Inc(FCycles, 11);
end;

procedure TCPU_8080.op_RST_1; inline;
begin
  {$include stack_pushPC.inc}
  PC := $0008;
  Inc(FCycles, 11);
end;

procedure TCPU_8080.op_RST_2; inline;
begin
  {$include stack_pushPC.inc}
  PC := $0010;
  Inc(FCycles, 11);
end;

procedure TCPU_8080.op_RST_3; inline;
begin
  {$include stack_pushPC.inc}
  PC := $0018;
  Inc(FCycles, 11);
end;

procedure TCPU_8080.op_RST_4; inline;
begin
  {$include stack_pushPC.inc}
  PC := $0020;
  Inc(FCycles, 11);
end;

procedure TCPU_8080.op_RST_5; inline;
begin
  {$include stack_pushPC.inc}
  PC := $0028;
  Inc(FCycles, 11);
end;

procedure TCPU_8080.op_RST_6; inline;
begin
  {$include stack_pushPC.inc}
  PC := $0030;
  Inc(FCycles, 11);
end;

procedure TCPU_8080.op_RST_7; inline;
begin
  {$include stack_pushPC.inc}
  PC := $0038;
  Inc(FCycles, 11);
end;

procedure TCPU_8080.op_JC; inline;
var
  addr: iSize16;
begin
  if (F[Flag_C]) then begin
    {$include PC_imm16.inc}
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_JNC; inline;
var
  addr: iSize16;
begin
  if (not F[Flag_C]) then begin
    {$include PC_imm16.inc}
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_JZ; inline;
var
  addr: iSize16;
begin
  if (F[Flag_Z]) then begin
    {$include PC_imm16.inc}
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_JNZ; inline;
var
  addr: iSize16;
begin
  if (not F[Flag_Z]) then begin
    {$include PC_imm16.inc}
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_JM; inline;
var
  addr: iSize16;
begin
  if (F[Flag_S]) then begin
    {$include PC_imm16.inc}
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_JP; inline;
var
  addr: iSize16;
begin
  if (not F[Flag_S]) then begin
    {$include PC_imm16.inc}
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_JPE; inline;
var
  addr: iSize16;
begin
  if (F[Flag_P]) then begin
    {$include PC_imm16.inc}
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_JPO; inline;
var
  addr: iSize16;
begin
  if (not F[Flag_P]) then begin
    {$include PC_imm16.inc}
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_CZ; inline;
var
  Data: iSize16;
begin
  if (F[Flag_Z]) then begin
    {$include data_imm16.inc}
    {$include stack_pushPC.inc}
    PC := Data;
    Inc(FCycles, 6);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
  Inc(FCycles, 11);
end;

procedure TCPU_8080.op_CNZ; inline;
var
  Data: iSize16;
begin
  if (not F[Flag_Z]) then begin
    {$include data_imm16.inc}
    {$include stack_pushPC.inc}
    PC := Data;
    Inc(FCycles, 6);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
  Inc(FCycles, 11);
end;

procedure TCPU_8080.op_CC; inline;
var
  Data: iSize16;
begin
  if (F[Flag_C]) then begin
    {$include data_imm16.inc}
    {$include stack_pushPC.inc}
    PC := Data;
    Inc(FCycles, 17);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 11);
  end;
end;

procedure TCPU_8080.op_CNC; inline;
var
  Data: iSize16;
begin
  if (not F[Flag_C]) then begin
    {$include data_imm16.inc}
    {$include stack_pushPC.inc}
    PC := Data;
    Inc(FCycles, 17);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 11);
  end;
end;

procedure TCPU_8080.op_CPE; inline;
var
  Data: iSize16;
begin
  if (F[Flag_P]) then begin
    {$include data_imm16.inc}
    {$include stack_pushPC.inc}
    PC := Data;
    Inc(FCycles, 17);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 11);
  end;
end;

procedure TCPU_8080.op_CPO; inline;
var
  Data: iSize16;
begin
  if (not F[Flag_P]) then begin
    {$include data_imm16.inc}
    {$include stack_pushPC.inc}
    PC := Data;
    Inc(FCycles, 17);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 11);
  end;
end;

procedure TCPU_8080.op_CM; inline;
var
  Data: iSize16;
begin
  if (F[Flag_S]) then begin
    {$include data_imm16.inc}
    {$include stack_pushPC.inc}
    PC := Data;
    Inc(FCycles, 17);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 11);
  end;
end;

procedure TCPU_8080.op_CP; inline;
var
  Data: iSize16;
begin
  if (not F[Flag_S]) then begin
    {$include data_imm16.inc}
    {$include stack_pushPC.inc}
    PC := Data;
    Inc(FCycles, 17);
  end
  else begin
    PC := (PC + 2) and $FFFF;
    Inc(FCycles, 11);
  end;
end;

procedure TCPU_8080.op_RM; inline;
begin
  if (F[Flag_S]) then begin
    {$include stack_pullPC.inc}
    Inc(FCycles, 11);
  end
  else begin
    Inc(FCycles, 5);
  end;
end;

procedure TCPU_8080.op_RPE; inline;
begin
  if (F[Flag_P]) then begin
    {$include stack_pullPC.inc}
    Inc(FCycles, 11);
  end
  else begin
    Inc(FCycles, 5);
  end;
end;

procedure TCPU_8080.op_RC; inline;
begin
  if (F[Flag_C]) then begin
    {$include stack_pullPC.inc}
    Inc(FCycles, 11);
  end
  else begin
    Inc(FCycles, 5);
  end;
end;

procedure TCPU_8080.op_RNC; inline;
begin
  if (not F[Flag_C]) then begin
    {$include stack_pullPC.inc}
    Inc(FCycles, 11);
  end
  else begin
    Inc(FCycles, 5);
  end;
end;

procedure TCPU_8080.op_RZ; inline;
begin
  if (F[Flag_Z]) then begin
    {$include stack_pullPC.inc}
    Inc(FCycles, 11);
  end
  else begin
    Inc(FCycles, 5);
  end;
end;

procedure TCPU_8080.op_RNZ; inline;
begin
  if (not F[Flag_Z]) then begin
    {$include stack_pullPC.inc}
    Inc(FCycles, 11);
  end
  else begin
    Inc(FCycles, 5);
  end;
end;

procedure TCPU_8080.op_RPO; inline;
begin
  if (not F[Flag_P]) then begin
    {$include stack_pullPC.inc}
    Inc(FCycles, 11);
  end
  else begin
    Inc(FCycles, 5);
  end;
end;

procedure TCPU_8080.op_RP; inline;
begin
  if (not F[Flag_S]) then begin
    {$include stack_pullPC.inc}
    Inc(FCycles, 11);
  end
  else begin
    Inc(FCycles, 5);
  end;
end;

procedure TCPU_8080.op_ACI; inline;
var
  Data, t, cy: iSize8;
begin
  {$include data_imm8.inc}
  cy := bool_bit[F[Flag_C]];
  t := A + Data + cy;
  UpdateFlag_ADD(t, A, Data);
  A := t;
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_ADC_A; inline;
var
  t: iSize8;
  cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + A + cy;
  UpdateFlag_ADD(t, A, A);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ADC_B; inline;
var
  t: iSize8;
  cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + B + cy;
  UpdateFlag_ADD(t, A, B);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ADC_C; inline;
var
  t: iSize8;
  cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + C + cy;
  UpdateFlag_ADD(t, A, C);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ADC_D; inline;
var
  t: iSize8;
  cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + D + cy;
  UpdateFlag_ADD(t, A, D);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ADC_E; inline;
var
  t: iSize8;
  cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + E + cy;
  UpdateFlag_ADD(t, A, E);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ADC_H; inline;
var
  t: iSize8;
  cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + H + cy;
  UpdateFlag_ADD(t, A, H);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ADC_L; inline;
var
  t: iSize8;
  cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + L + cy;
  UpdateFlag_ADD(t, A, L);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ADC_M; inline;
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

procedure TCPU_8080.op_ADI; inline;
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

procedure TCPU_8080.op_ADD_A; inline;
var
  t: iSize8;
begin
  // Add A to A
  t := A + A;
  UpdateFlag_ADD(t, A, A);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ADD_B; inline;
var
  t: iSize8;
begin
  // Add B to A
  t := A + B;
  UpdateFlag_ADD(t, A, B);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ADD_C; inline;
var
  t: iSize8;
begin
  // Add C to A
  t := A + C;
  UpdateFlag_ADD(t, A, C);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ADD_D; inline;
var
  t: iSize8;
begin
  // Add D to A
  t := A + D;
  UpdateFlag_ADD(t, A, D);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ADD_E; inline;
var
  t: iSize8;
begin
  // Add E to A
  t := A + E;
  UpdateFlag_ADD(t, A, E);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ADD_H; inline;
var
  t: iSize8;
begin
  // Add H to A
  t := A + H;
  UpdateFlag_ADD(t, A, H);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ADD_L; inline;
var
  t: iSize8;
begin
  // Add L to A
  t := A + L;
  UpdateFlag_ADD(t, A, L);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ADD_M; inline;
var
  t, Data: iSize8;
begin
  // Add (HL) to A
  {$include data_(HL)}
  t := A + Data;
  UpdateFlag_ADD(t, A, Data);
  A := t;
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_DAD_B; inline;
var
  BC: iSize16;
  HL: iSize16;
begin
  // Adds BC to HL
  BC := B shl 8 + C;
  HL := H shl 8 + L;
  HL := HL + BC;
  F[Flag_C] := HL > $FFFF;
  H := (HL shr 8) and $FF;
  L := HL and $FF;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_DAD_D; inline;
var
  DE: iSize16;
  HL: iSize16;
begin
  // Adds DE to HL
  DE := D shl 8 + E;
  HL := H shl 8 + L;
  HL := HL + DE;
  F[Flag_C] := (HL > $FFFF);
  H := (HL shr 8) and $FF;
  L := HL and $FF;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_DAD_H; inline;
var
  HL: iSize16;
begin
  // Adds HL to HL
  HL := H shl 8 + L;
  HL := HL + HL;
  F[Flag_C] := (HL > $FFFF);
  H := (HL shr 8) and $FF;
  L := HL and $FF;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_DAD_SP; inline;
var
  HL: iSize16;
begin
  // Adds SP to HL
  HL := H shl 8 + L;
  HL := HL + SP;
  F[Flag_C] := (HL > $FFFF);
  H := (HL shr 8) and $FF;
  L := HL and $FF;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_INR_A; inline;
begin
  // Increments A
  A := (A + 1) and $FF;
  UpdateFlag_INC(A);
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_INR_B; inline;
begin
  // Increments B
  B := (B + 1) and $FF;
  UpdateFlag_INC(B);
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_INR_C; inline;
begin
  // Increments C
  C := (C + 1) and $FF;
  UpdateFlag_INC(C);
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_INR_D; inline;
begin
  // Increments D
  D := (D + 1) and $FF;
  UpdateFlag_INC(D);
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_INR_E; inline;
begin
  // Increments E
  E := (E + 1) and $FF;
  UpdateFlag_INC(E);
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_INR_H; inline;
begin
  // Increments H
  H := (H + 1) and $FF;
  UpdateFlag_INC(H);
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_INR_L; inline;
begin
  // Increments L
  L := (L + 1) and $FF;
  UpdateFlag_INC(L);
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_INR_M; inline;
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

procedure TCPU_8080.op_INX_B; inline;
begin
  // Increments BC
  Inc(C);
  if (C > $FF) then begin
    C := $00;
    B := (B + 1) and $FF;
  end;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_INX_D; inline;
begin
  // Increments DE
  Inc(E);
  if (E > $FF) then begin
    E := $00;
    D := (D + 1) and $FF;
  end;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_INX_H; inline;
begin
  // Increments HL
  Inc(L);
  if (L > $FF) then begin
    L := $00;
    H := (H + 1) and $FF;
  end;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_INX_SP; inline;
begin
  // Increments SP
  SP := ((SP + 1) and $FFFF);
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_SUI; inline;
var
  t, Data: iSize8;
begin
  {$include data_imm8.inc}
  t := A - Data;
  UpdateFlag_SUB(t, A, Data);
  A := t;
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_SUB_A; inline;
var
  t: iSize8;
begin
  t := 0;
  UpdateFlag_SUB(t, A, A);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_SUB_B; inline;
var
  t: iSize8;
begin
  t := A - B;
  UpdateFlag_SUB(t, A, B);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_SUB_C; inline;
var
  t: iSize8;
begin
  t := A - C;
  UpdateFlag_SUB(t, A, C);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_SUB_D; inline;
var
  t: iSize8;
begin
  t := A - D;
  UpdateFlag_SUB(t, A, D);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_SUB_E; inline;
var
  t: iSize8;
begin
  t := A - E;
  UpdateFlag_SUB(t, A, E);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_SUB_H; inline;
var
  t: iSize8;
begin
  t := A - H;
  UpdateFlag_SUB(t, A, H);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_SUB_L; inline;
var
  t: iSize8;
begin
  t := A - L;
  UpdateFlag_SUB(t, A, L);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_SUB_M; inline;
var
  Data, t: iSize8;
begin
  {$include data_(HL)}
  t := A - Data;
  UpdateFlag_SUB(t, A, Data);
  A := t;
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_SBI; inline;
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

procedure TCPU_8080.op_SBB_A; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := -cy;
  UpdateFlag_SUB(t, A, A);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_SBB_B; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - B - cy;
  UpdateFlag_SUB(t, A, B);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_SBB_C; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - C - cy;
  UpdateFlag_SUB(t, A, C);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_SBB_D; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - D - CY;
  UpdateFlag_SUB(t, A, D);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_SBB_E; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - E - CY;
  UpdateFlag_SUB(t, A, E);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_SBB_H; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - H - CY;
  UpdateFlag_SUB(t, A, H);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_SBB_L; inline;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - L - CY;
  UpdateFlag_SUB(t, A, L);
  A := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_SBB_M; inline;
var
  t, Data, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  {$include data_(HL)}
  t := A - Data - CY;
  UpdateFlag_SUB(t, A, Data);
  A := t;
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_DCR_A; inline;
begin
  // Decrement A
  A := (A - 1) and $FF;
  UpdateFlag_DCR(A);
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_DCR_B; inline;
begin
  // Decrement B
  B := (B - 1) and $FF;
  UpdateFlag_DCR(B);
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_DCR_C; inline;
begin
  // Decrement C
  C := (C - 1) and $FF;
  UpdateFlag_DCR(C);
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_DCR_D; inline;
begin
  // Decrement D
  D := (D - 1) and $FF;
  UpdateFlag_DCR(D);
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_DCR_E; inline;
begin
  // Decrement E
  E := (E - 1) and $FF;
  UpdateFlag_DCR(E);
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_DCR_H; inline;
begin
  // Decrement H
  H := (H - 1) and $FF;
  UpdateFlag_DCR(H);
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_DCR_L; inline;
begin
  // Decrement L
  L := (L - 1) and $FF;
  UpdateFlag_DCR(L);
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_DCR_M; inline;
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

procedure TCPU_8080.op_DCX_B; inline;
begin
  // Decrement BC
  if (C = 0) then begin
    B := (B - 1) and $FF;
    C := $FF;
  end
  else begin
    Dec(C);
  end;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_DCX_D; inline;
begin
  // Decrement DE
  if (E = 0) then begin
    D := (D - 1) and $FF;
    E := $FF;
  end
  else begin
    Dec(E);
  end;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_DCX_H; inline;
begin
  // Decrement HL
  if (L = 0) then begin
    H := (H - 1) and $FF;
    L := $FF;
  end
  else begin
    Dec(L);
  end;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_DCX_SP; inline;
begin
  // Decrement SP
  SP := ((SP - 1) and $FFFF);
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_ANI; inline;
var
  t, Data: iSize8;
begin
  {$include data_imm8.inc}
  t := A;
  A := A and Data;
  UpdateFlag_AND(A, t, Data);
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_ANA_A; inline;
begin
  // A = A and A
  UpdateFlag_AND(A, A, A);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ANA_B; inline;
var
  t: iSize8;
begin
  t := A;
  A := A and B;
  UpdateFlag_AND(A, t, B);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ANA_C; inline;
var
  t: iSize8;
begin
  t := A;
  A := A and C;
  UpdateFlag_AND(A, t, C);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ANA_D; inline;
var
  t: iSize8;
begin
  t := A;
  A := A and D;
  UpdateFlag_AND(A, t, D);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ANA_E; inline;
var
  t: iSize8;
begin
  t := A;
  A := A and E;
  UpdateFlag_AND(A, t, E);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ANA_H; inline;
var
  t: iSize8;
begin
  t := A;
  A := A and H;
  UpdateFlag_AND(A, t, H);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ANA_L; inline;
var
  t: iSize8;
begin
  t := A;
  A := A and L;
  UpdateFlag_AND(A, t, L);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ANA_M; inline;
var
  t, Data: iSize8;
begin
  {$include data_(HL)}
  t := A;
  A := A and Data;
  UpdateFlag_AND(A, t, Data);
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_ORA_A; inline;
begin
  // A = A | A
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ORA_B; inline;
begin
  A := A or B;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ORA_C; inline;
begin
  A := A or C;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ORA_D; inline;
begin
  A := A or D;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ORA_E; inline;
begin
  A := A or E;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ORA_H; inline;
begin
  A := A or H;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ORA_L; inline;
begin
  A := A or L;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_ORA_M; inline;
var
  Data: iSize16;
begin
  {$include data_(HL).inc}
  A := A or Data;
  UpdateFlag_OR(A);
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_ORI; inline;
var
  Data: iSize8;
begin
  {$include data_imm8.inc}
  A := A or Data;
  UpdateFlag_OR(A);
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_XRA_A; inline;
begin
  A := 0;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_XRA_B; inline;
begin
  A := A xor B;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_XRA_C; inline;
begin
  A := A xor C;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_XRA_D; inline;
begin
  A := A xor D;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_XRA_E; inline;
begin
  A := A xor E;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_XRA_H; inline;
begin
  A := A xor H;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_XRA_L; inline;
begin
  A := A xor L;
  UpdateFlag_OR(A);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_XRA_M; inline;
var
  Data: iSize8;
begin
  {$include data_(HL).inc}
  A := A xor Data;
  UpdateFlag_OR(A);
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_XRI; inline;
var
  Data: iSize8;
begin
  {$include data_imm8.inc}
  A := A xor Data;
  UpdateFlag_OR(A);
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_CMP_A; inline;
var
  t: iSize8;
begin
  t := 0;
  UpdateFlag_SUB(t, A, A);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_CMP_B; inline;
var
  t: iSize8;
begin
  t := A - B;
  UpdateFlag_SUB(t, A, B);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_CMP_C; inline;
var
  t: iSize8;
begin
  t := A - C;
  UpdateFlag_SUB(t, A, C);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_CMP_D; inline;
var
  t: iSize8;
begin
  t := A - D;
  UpdateFlag_SUB(t, A, D);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_CMP_E; inline;
var
  t: iSize8;
begin
  t := A - E;
  UpdateFlag_SUB(t, A, E);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_CMP_H; inline;
var
  t: iSize8;
begin
  t := A - H;
  UpdateFlag_SUB(t, A, H);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_CMP_L; inline;
var
  t: iSize8;
begin
  t := A - L;
  UpdateFlag_SUB(t, A, L);
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_CMP_M; inline;
var
  t, Data: iSize8;
begin
  {$include data_(HL).inc}
  t := A - Data;
  UpdateFlag_SUB(t, A, Data);
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_CPI; inline;
var
  t, Data: iSize8;
begin
  {$include data_imm8.inc}
  t := A - Data;
  UpdateFlag_SUB(t, A, Data);
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MOV; inline;
begin
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_AB; inline;
begin
  A := B;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_AC; inline;
begin
  A := C;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_AD; inline;
begin
  A := D;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_AE; inline;
begin
  A := E;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_AH; inline;
begin
  A := H;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_AL; inline;
begin
  A := L;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_AM; inline;
var
  Data: iSize8;
begin
  {$include data_(HL).inc}
  A := Data;
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MOV_BA; inline;
begin
  B := A;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_BC; inline;
begin
  B := C;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_BD; inline;
begin
  B := D;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_BE; inline;
begin
  B := E;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_BH; inline;
begin
  B := H;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_BL; inline;
begin
  B := L;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_BM; inline;
var
  Data: iSize8;
begin
  {$include data_(HL).inc}
  B := Data;
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MOV_CA; inline;
begin
  C := A;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_CB; inline;
begin
  C := B;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_CD; inline;
begin
  C := D;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_CE; inline;
begin
  C := E;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_CH; inline;
begin
  C := H;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_CL; inline;
begin
  C := L;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_CM; inline;
var
  Data: iSize8;
begin
  {$include data_(HL).inc}
  C := Data;
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MOV_DA; inline;
begin
  D := A;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_DB; inline;
begin
  D := B;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_DC; inline;
begin
  D := C;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_DE; inline;
begin
  D := E;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_DH; inline;
begin
  D := H;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_DL; inline;
begin
  D := L;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_DM; inline;
var
  Data: iSize8;
begin
  {$include data_(HL).inc}
  D := Data;
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MOV_EA; inline;
begin
  E := A;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_EB; inline;
begin
  E := B;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_EC; inline;
begin
  E := C;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_ED; inline;
begin
  E := D;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_EH; inline;
begin
  E := H;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_EL; inline;
begin
  E := L;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_EM; inline;
var
  Data: iSize8;
begin
  {$include data_(HL).inc}
  E := Data;
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MOV_HA; inline;
begin
  H := A;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_HB; inline;
begin
  H := B;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_HC; inline;
begin
  H := C;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_HD; inline;
begin
  H := D;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_HE; inline;
begin
  H := E;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_HL; inline;
begin
  H := L;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_HM; inline;
var
  Data: iSize8;
begin
  {$include data_(HL).inc}
  H := Data;
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MOV_LA; inline;
begin
  L := A;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_LB; inline;
begin
  L := B;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_LC; inline;
begin
  L := C;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_LD; inline;
begin
  L := D;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_LE; inline;
begin
  L := E;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_LH; inline;
begin
  L := H;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_MOV_LM; inline;
var
  Data: iSize8;
begin
  {$include data_(HL).inc}
  L := Data;
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MOV_MA; inline;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  WriteMemFast(HL, A);
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MOV_MB; inline;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  WriteMemFast(HL, B);
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MOV_MC; inline;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  WriteMemFast(HL, C);
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MOV_MD; inline;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  WriteMemFast(HL, D);
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MOV_ME; inline;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  WriteMemFast(HL, E);
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MOV_MH; inline;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  WriteMemFast(HL, H);
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MOV_ML; inline;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  WriteMemFast(HL, L);
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MVI_A; inline;
var
  Data: iSize8;
begin
  // Load A with an immediate
  {$include data_imm8.inc}
  A := Data;
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MVI_B; inline;
var
  Data: iSize8;
begin
  // Load B with an immediate
  {$include data_imm8.inc}
  B := Data;
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MVI_C; inline;
var
  Data: iSize8;
begin
  // Load C with an immediate
  {$include data_imm8.inc}
  C := Data;
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MVI_D; inline;
var
  Data: iSize8;
begin
  // Load D with an immediate
  {$include data_imm8.inc}
  D := Data;
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MVI_E; inline;
var
  Data: iSize8;
begin
  // Load E with an immediate
  {$include data_imm8.inc}
  E := Data;
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MVI_H; inline;
var
  Data: iSize8;
begin
  // Load H with an immediate
  {$include data_imm8.inc}
  H := Data;
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MVI_L; inline;
var
  Data: iSize8;
begin
  // Load L with an immediate
  {$include data_imm8.inc}
  L := Data;
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_MVI_Mi; inline;
var
  HL: iSize16;
  Data: iSize8;
begin
  // Write byte to memory pointed by HL
  {$include data_imm8.inc}
  HL := H shl 8 + L;
  WriteMemFast(HL, Data);
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_POP_PSW; inline;
begin
  FlagsFromByte(ReadMemFast(SP));
  SP := (SP + 1) and $FFFF;
  A := ReadMemFast(SP);
  SP := (SP + 1) and $FFFF;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_POP_B; inline;
begin
  C := ReadMemFast(SP);
  SP := (SP + 1) and $FFFF;
  B := ReadMemFast(SP);
  SP := (SP + 1) and $FFFF;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_POP_D; inline;
begin
  E := ReadMemFast(SP);
  SP := (SP + 1) and $FFFF;
  D := ReadMemFast(SP);
  SP := (SP + 1) and $FFFF;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_POP_H; inline;
begin
  L := ReadMemFast(SP);
  SP := (SP + 1) and $FFFF;
  H := ReadMemFast(SP);
  SP := (SP + 1) and $FFFF;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_PUSH_PSW; inline;
begin
  F[Flag_U1] := True;
  F[Flag_U2] := False;
  F[Flag_U3] := False;
  SP := (SP - 1) and $FFFF;
  WriteMemFast(SP, A);
  SP := (SP - 1) and $FFFF;
  WriteMemFast(SP, FlagsToByte());
  Inc(FCycles, 11);
end;

procedure TCPU_8080.op_PUSH_B; inline;
begin
  SP := (SP - 1) and $FFFF;
  WriteMemFast(SP, B);
  SP := (SP - 1) and $FFFF;
  WriteMemFast(SP, C);
  Inc(FCycles, 11);
end;

procedure TCPU_8080.op_PUSH_D; inline;
begin
  SP := (SP - 1) and $FFFF;
  WriteMemFast(SP, D);
  SP := (SP - 1) and $FFFF;
  WriteMemFast(SP, E);
  Inc(FCycles, 11);
end;

procedure TCPU_8080.op_PUSH_H; inline;
begin
  SP := (SP - 1) and $FFFF;
  WriteMemFast(SP, H);
  SP := (SP - 1) and $FFFF;
  WriteMemFast(SP, L);
  Inc(FCycles, 11);
end;

procedure TCPU_8080.op_CMA; inline;
begin
  A := (not A) and $FF;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_DAA; inline;
var
  cy: boolean;
  t, correction: iSize8;
  lsb, msb: iSize8;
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

procedure TCPU_8080.op_RAL; inline;
var
  b0: iSize8;
begin
  // Rotates A left
  b0 := bool_bit[F[Flag_C]];
  F[Flag_C] := (A and $80) <> 0;
  A := ((A shl 1) and $FF) or b0;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_RAR; inline;
var
  b0: iSize8;
  b7: iSize8;
begin
  // Arithmetic rotate right A
  b0 := A and $01;
  b7 := bool_bit[F[Flag_C]] shl 7;
  A := (A shr 1) or b7;
  F[Flag_C] := b0 <> 0;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_RLC; inline;
var
  b0: iSize8;
begin
  // Rotate A left
  b0 := A shr 7;
  A := ((A shl 1) and $FF) or b0;
  F[Flag_C] := b0 <> 0;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_RRC; inline;
var
  b0: iSize8;
begin
  // Rotate A right
  b0 := (A and $01) shl 7;
  A := (A shr 1) or b0;
  F[Flag_C] := b0 <> 0;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_LXI_B; inline;
begin
  // Load BC with a 16 bit immediate
  C := ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  B := ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_LXI_D; inline;
begin
  // Load DE with a 16 bit immediate
  E := ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  D := ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_LXI_H; inline;
begin
  // Load HL with a 16 bit immediate
  L := ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  H := ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_LXI_SP; inline;
begin
  // Load SP with a 16 bit immediate
  SP := ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  SP := SP + ReadMemFast(PC) shl 8;
  PC := (PC + 1) and $FFFF;
  Inc(FCycles, 10);
end;

procedure TCPU_8080.op_LDA; inline;
var
  addr: iSize16;
begin
  // Load A from memory
  {$include addr_imm16.inc}
  A := ReadMemFast(addr);
  Inc(FCycles, 13);
end;

procedure TCPU_8080.op_LDAX_B; inline;
var
  BC: iSize16;
begin
  // Load A with memory pointed by BC
  BC := B shl 8 + C;
  A := ReadMemFast(BC);
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_LDAX_D; inline;
var
  DE: iSize16;
begin
  // Load A with memory pointed by DE
  DE := D shl 8 + E;
  A := ReadMemFast(DE);
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_LHLD; inline;
var
  addr: iSize16;
begin
  // Load HL from immediate address
  {$include addr_imm16.inc}
  L := ReadMemFast(addr);
  H := ReadMemFast((addr + 1) and $FFFF);
  Inc(FCycles, 16);
end;

procedure TCPU_8080.op_STA; inline;
var
  addr: iSize16;
begin
  // Store A in memory
  {$include addr_imm16.inc}
  WriteMemFast(addr, A);
  Inc(FCycles, 13);
end;

procedure TCPU_8080.op_STAX_B; inline;
var
  BC: iSize16;
begin
  // Store A in memory pointed by BC
  BC := B shl 8 + C;
  WriteMemFast(BC, A);
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_STAX_D; inline;
var
  DE: iSize16;
begin
  // Store A in memory pointed by DE
  DE := D shl 8 + E;
  WriteMemFast(DE, A);
  Inc(FCycles, 7);
end;

procedure TCPU_8080.op_SHLD; inline;
var
  addr: iSize16;
begin
  // Write HL in memory
  {$include addr_imm16.inc}
  WriteMemFast(addr, L);
  WriteMemFast((addr + 1) and $FFFF, H);
  Inc(FCycles, 16);
end;

procedure TCPU_8080.op_XCHG; inline;
var
  t: iSize8;
begin
  t := H;
  H := D;
  D := t;
  t := L;
  L := E;
  E := t;
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_SPHL; inline;
begin
  SP := H shl 8 + L;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_PCHL; inline;
begin
  PC := H shl 8 + L;
  Inc(FCycles, 5);
end;

procedure TCPU_8080.op_XTHL; inline;
var
  b1: iSize8;
  b2: iSize8;
begin
  b1 := ReadMemFast(SP);
  SP := (SP + 1) and $FFFF;
  b2 := ReadMemFast(SP);
  WriteMemFast(SP, H);
  SP := (SP - 1) and $FFFF;
  WriteMemFast(SP, L);
  L := b1;
  H := b2;
  Inc(FCycles, 16);
end;

procedure TCPU_8080.op_NotSup; inline;
begin
  // No Operation
  Inc(FCycles, 4);
end;

procedure TCPU_8080.op_IlgJmp; inline;
begin
  op_JMP;
end;

procedure TCPU_8080.op_IlgCall; inline;
begin
  op_CALL;
end;

procedure TCPU_8080.op_IlgRet; inline;
begin
  op_RET;
end;

function TCPU_8080.ExecuteOpcode: POpcode;
var
  opcode: iSize8;
begin
  {$include CPUClassExecuteOpcode_Header.inc}
  {$include CPUDispatch_8080.inc}
  {$include CPUClassExecuteOpcode_Footer.inc}
end;

function TCPU_8080.Run(var addr: iSize16; steps: integer = -1; maxCycles: int64 = -1): integer;
var
  opcode: iSize8;
  batch, remaining: integer;
  running: boolean;
begin
  {$include CPUClassRun_Header.inc}
  {$include CPUDispatch_8080.inc}
  {$include CPUClassRun_Footer.inc}
end;

end.
