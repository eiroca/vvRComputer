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

interface

uses
  uCPU,
  Classes, SysUtils;

type
  ReadIOCall = function(const address: byte): byte of object;
  WriteIOCall = procedure(const address: byte; const val: byte) of object;

const
  Flag_C = 0;
  Flag_V = 1; // 8085 only
  Flag_U1 = 1; // 8085 only
  Flag_P = 2;
  Flag_U2 = 3;
  Flag_A = 4;
  Flag_K = 5; // 8085 only
  Flag_U3 = 5; // 8085 only
  Flag_Z = 6;
  Flag_S = 7;

type

  { TCPU_8080 }

  TCPU_8080 = class(TCPU_ClassA)
  protected
    procedure internal_call(const c: integer); inline;
    procedure push_PC(); inline;
    procedure pull_PC(); inline;
    procedure push(v: iSize8); inline;
    function pull(): iSize8; inline;
  protected
    function addr_abs(): iSize16; inline;
    function data_abs(): iSize8; inline;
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
    procedure op_NotSup; inline;
    procedure op_IlgJmp; inline;
    procedure op_IlgCall; inline;
    procedure op_IlgRet; inline;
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
  public
    constructor Create;
  public
    function ExecuteOpcode: POpcode; override;
    function Run(var addr: iSize16; steps: integer = -1): integer; override;
    procedure Reset(); override;
    procedure StackPush(w: iSize16);
    function StackPull: iSize16;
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

function TCPU_8080.ExecuteOpcode: POpcode;
var
  opcode: iSize8;
begin
  {$include CPUClassExecuteOpcode_Header.inc}
  {$include CPUDispatch_8080.inc}
  {$include CPUClassExecuteOpcode_Footer.inc}
end;

function TCPU_8080.Run(var addr: iSize16; steps: integer = -1): integer;
var
  nextPump: QWord;
  opcode: iSize8;
  batch, remaining: integer;
  running: boolean;
begin
  {$include CPUClassRun_Header.inc}
  {$include CPUDispatch_8080.inc}
  {$include CPUClassRun_Footer.inc}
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
  PC := 0;
  FlagsFromByte(%00000010);
  state := active;
  FIRQAllowed := False;
  FOpers := 0;
  FCycles := 0;
end;

procedure TCPU_8080.StackPush(w: iSize16);
begin
  SP := (SP - 1) and $FFFF;
  MemWrite(SP, (w shr 8) and $FF);
  SP := (SP - 1) and $FFFF;
  MemWrite(SP, w and $FF);
end;

function TCPU_8080.StackPull: iSize16;
var
  b1, b2: iSize8;
begin
  b1 := MemRead(SP);
  SP := (SP + 1) and $FFFF;
  b2 := MemRead(SP);
  SP := (SP + 1) and $FFFF;
  Result := b1 + b2 shl 8;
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
      extras[0] := MemRead(PC);
      extras[1] := MemRead((PC + 1) and $FFFF);
      extras[2] := MemRead((PC + 2) and $FFFF);
      extras[3] := MemRead(B shl 8 + C);
      extras[4] := MemRead(D shl 8 + E);
      extras[5] := MemRead(H shl 8 + L);
      extras[6] := MemRead(SP) + MemRead((SP + 1) and $FFFF) shl 8;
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

procedure TCPU_8080.push_PC();
begin
  SP := (SP - 1) and $FFFF;
  MemWrite(SP, PC shr 8);
  SP := (SP - 1) and $FFFF;
  MemWrite(SP, PC and $FF);
end;

procedure TCPU_8080.pull_PC();
var
  b1, b2: iSize8;
begin
  b1 := MemRead(SP);
  SP := (SP + 1) and $FFFF;
  b2 := MemRead(SP);
  SP := (SP + 1) and $FFFF;
  PC := b1 + b2 shl 8;
end;

procedure TCPU_8080.push(v: iSize8);
begin
  SP := (SP - 1) and $FFFF;
  MemWrite(SP, v);
end;

function TCPU_8080.pull(): iSize8;
begin
  Result := MemRead(SP);
  SP := (SP + 1) and $FFFF;
end;

function TCPU_8080.addr_abs(): iSize16;
var
  b1, b2: iSize8;
begin
  b1 := MemRead(PC);
  PC := (PC + 1) and $FFFF;
  b2 := MemRead(PC);
  PC := (PC + 1) and $FFFF;
  Result := b1 + b2 shl 8;
end;

function TCPU_8080.data_abs(): iSize8;
var
  addr: iSize16;
begin
  addr := addr_abs();
  Result := MemRead(addr);
end;

procedure TCPU_8080.DoIRQ(int: integer);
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

procedure TCPU_8080.internal_call(const c: integer);
var
  addr: iSize16;
begin
  addr := addr_abs();
  push_PC();
  PC := addr;
  Inc(FCycles, c);
end;

procedure TCPU_8080.UpdateZPS(const t: iSize8);
begin
  F[Flag_Z] := (t = $00);
  F[Flag_P] := parity_bit[t];
  F[Flag_S] := (t and $80) <> 0;
end;

procedure TCPU_8080.UpdateFlag_INC(const t: iSize8);
begin
  F[Flag_Z] := (t = $00);
  F[Flag_P] := parity_bit[t];
  F[Flag_S] := (t and $80) <> 0;
  F[Flag_A] := (t and $0F) = $00;
end;

procedure TCPU_8080.UpdateFlag_DCR(const t: iSize8);
begin
  F[Flag_Z] := (t = $00);
  F[Flag_P] := parity_bit[t];
  F[Flag_S] := (t and $80) <> 0;
  F[Flag_A] := (t and $0F) <> $0F;
end;

procedure TCPU_8080.UpdateFlag_OR(const v1: iSize8);
begin
  F[Flag_Z] := (v1 = $00);
  F[Flag_P] := parity_bit[v1];
  F[Flag_S] := (v1 and $80) <> 0;
  F[Flag_A] := False;
  F[Flag_C] := False;
end;

procedure TCPU_8080.UpdateFlag_AND(const v1, v2, v3: iSize8);
begin
  F[Flag_C] := False;
  F[Flag_A] := ((v2 or v3) and $08) <> 0;
  F[Flag_Z] := (v1 = $00);
  F[Flag_P] := parity_bit[v1];
  F[Flag_S] := (v1 and $80) <> 0;
end;

procedure TCPU_8080.UpdateFlag_SUB(var v1: iSize8; const v2, v3: iSize8);
begin
  F[Flag_C] := (v1 < 0);
  v1 := v1 and $FF;
  F[Flag_A] := ((v1 xor v2 xor v3) and $10) = 0;
  F[Flag_Z] := (v1 = $00);
  F[Flag_P] := parity_bit[v1];
  F[Flag_S] := (v1 and $80) <> 0;
end;

procedure TCPU_8080.UpdateFlag_ADD(var v1: iSize8; const v2, v3: iSize8);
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

procedure TCPU_8080.op_NotSup;
begin
  op_NOP;
end;

procedure TCPU_8080.op_IlgJmp;
begin
  op_JMP;
end;

procedure TCPU_8080.op_IlgCall;
begin
  op_CALL;
end;

procedure TCPU_8080.op_IlgRet;
begin
  op_RET;
end;

procedure TCPU_8080.op_NOP;
begin
  // No Operation
end;

procedure TCPU_8080.op_HLT;
begin
  PC := (PC - 1) and $FFFF;
  state := stop;
  if assigned(OnHalt) then begin
    OnHalt;
  end;
end;

procedure TCPU_8080.op_IN;
var
  MV: uint8;
begin
  MV := imm8();
  if Assigned(ReadIO) then begin
    A := ReadIO(MV);
  end;
end;

procedure TCPU_8080.op_OUT;
var
  MV: uint8;
begin
  MV := imm8();
  if Assigned(WriteIO) then begin
    WriteIO(MV, A);
  end;
end;

procedure TCPU_8080.op_CMC;
begin
  F[Flag_C] := not F[Flag_C];
end;

procedure TCPU_8080.op_STC;
begin
  F[Flag_C] := True;
end;

procedure TCPU_8080.op_DI;
begin
  FIRQAllowed := False;
end;

procedure TCPU_8080.op_EI;
begin
  FIRQAllowed := True;
end;

procedure TCPU_8080.op_JMP;
begin
  imm_PC();
end;

procedure TCPU_8080.op_CALL;
var
  addr: uint16;
begin
  addr := addr_abs();
  push_PC();
  PC := addr;
end;

procedure TCPU_8080.op_RET;
begin
  pull_PC();
end;

procedure TCPU_8080.op_RST_0;
begin
  push_PC();
  PC := $0000;
end;

procedure TCPU_8080.op_RST_1;
begin
  push_PC();
  PC := $0008;
end;

procedure TCPU_8080.op_RST_2;
begin
  push_PC();
  PC := $0010;
end;

procedure TCPU_8080.op_RST_3;
begin
  push_PC();
  PC := $0018;
end;

procedure TCPU_8080.op_RST_4;
begin
  push_PC();
  PC := $0020;
end;

procedure TCPU_8080.op_RST_5;
begin
  push_PC();
  PC := $0028;
end;

procedure TCPU_8080.op_RST_6;
begin
  push_PC();
  PC := $0030;
end;

procedure TCPU_8080.op_RST_7;
begin
  push_PC();
  PC := $0038;
end;

procedure TCPU_8080.op_JC;
begin
  if (F[Flag_C]) then begin
    imm_PC();
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8080.op_JNC;
begin
  if (not F[Flag_C]) then begin
    imm_PC();
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8080.op_JZ;
begin
  if (F[Flag_Z]) then begin
    imm_PC();
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8080.op_JNZ;
begin
  if (not F[Flag_Z]) then begin
    imm_PC();
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8080.op_JM;
begin
  if (F[Flag_S]) then begin
    imm_PC();
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8080.op_JP;
begin
  if (not F[Flag_S]) then begin
    imm_PC();
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8080.op_JPE;
begin
  if (F[Flag_P]) then begin
    imm_PC();
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8080.op_JPO;
begin
  if (not F[Flag_P]) then begin
    imm_PC();
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8080.op_CZ;
begin
  if (F[Flag_Z]) then begin
    internal_call(2);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8080.op_CNZ;
begin
  if (not F[Flag_Z]) then begin
    internal_call(2);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8080.op_CC;
begin
  if (F[Flag_C]) then begin
    internal_call(2);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8080.op_CNC;
begin
  if (not F[Flag_C]) then begin
    internal_call(2);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8080.op_CPE;
begin
  if (F[Flag_P]) then begin
    internal_call(2);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8080.op_CPO;
begin
  if (not F[Flag_P]) then begin
    internal_call(2);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8080.op_CM;
begin
  if (F[Flag_S]) then begin
    internal_call(2);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8080.op_CP;
begin
  if (not F[Flag_S]) then begin
    internal_call(2);
  end
  else begin
    PC := (PC + 2) and $FFFF;
  end;
end;

procedure TCPU_8080.op_RM;
begin
  if (F[Flag_S]) then begin
    pull_PC();
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_8080.op_RPE;
begin
  if (F[Flag_P]) then begin
    pull_PC();
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_8080.op_RC;
begin
  if (F[Flag_C]) then begin
    pull_PC();
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_8080.op_RNC;
begin
  if (not F[Flag_C]) then begin
    pull_PC();
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_8080.op_RZ;
begin
  if (F[Flag_Z]) then begin
    pull_PC();
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_8080.op_RNZ;
begin
  if (not F[Flag_Z]) then begin
    pull_PC();
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_8080.op_RPO;
begin
  if (not F[Flag_P]) then begin
    pull_PC();
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_8080.op_RP;
begin
  if (not F[Flag_S]) then begin
    pull_PC();
    Inc(FCycles, 2);
  end;
end;

procedure TCPU_8080.op_ACI;
var
  t, v, cy: iSize8;
begin
  v := imm8();
  cy := bool_bit[F[Flag_C]];
  t := A + v + cy;
  UpdateFlag_ADD(t, A, v);
  A := t;
end;

procedure TCPU_8080.op_ADC_A;
var
  t: iSize8;
  cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + A + cy;
  UpdateFlag_ADD(t, A, A);
  A := t;
end;

procedure TCPU_8080.op_ADC_B;
var
  t: iSize8;
  cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + B + cy;
  UpdateFlag_ADD(t, A, B);
  A := t;
end;

procedure TCPU_8080.op_ADC_C;
var
  t: iSize8;
  cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + C + cy;
  UpdateFlag_ADD(t, A, C);
  A := t;
end;

procedure TCPU_8080.op_ADC_D;
var
  t: iSize8;
  cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + D + cy;
  UpdateFlag_ADD(t, A, D);
  A := t;
end;

procedure TCPU_8080.op_ADC_E;
var
  t: iSize8;
  cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + E + cy;
  UpdateFlag_ADD(t, A, E);
  A := t;
end;

procedure TCPU_8080.op_ADC_H;
var
  t: iSize8;
  cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + H + cy;
  UpdateFlag_ADD(t, A, H);
  A := t;
end;

procedure TCPU_8080.op_ADC_L;
var
  t: iSize8;
  cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A + L + cy;
  UpdateFlag_ADD(t, A, L);
  A := t;
end;

procedure TCPU_8080.op_ADC_M;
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

procedure TCPU_8080.op_ADI;
var
  t, v: iSize8;
begin
  // Add immediate to A
  v := imm8();
  t := A + v;
  UpdateFlag_ADD(t, A, v);
  A := t;
end;

procedure TCPU_8080.op_ADD_A;
var
  t: iSize8;
begin
  // Add A to A
  t := A + A;
  UpdateFlag_ADD(t, A, A);
  A := t;
end;

procedure TCPU_8080.op_ADD_B;
var
  t: iSize8;
begin
  // Add B to A
  t := A + B;
  UpdateFlag_ADD(t, A, B);
  A := t;
end;

procedure TCPU_8080.op_ADD_C;
var
  t: iSize8;
begin
  // Add C to A
  t := A + C;
  UpdateFlag_ADD(t, A, C);
  A := t;
end;

procedure TCPU_8080.op_ADD_D;
var
  t: iSize8;
begin
  // Add D to A
  t := A + D;
  UpdateFlag_ADD(t, A, D);
  A := t;
end;

procedure TCPU_8080.op_ADD_E;
var
  t: iSize8;
begin
  // Add E to A
  t := A + E;
  UpdateFlag_ADD(t, A, E);
  A := t;
end;

procedure TCPU_8080.op_ADD_H;
var
  t: iSize8;
begin
  // Add H to A
  t := A + H;
  UpdateFlag_ADD(t, A, H);
  A := t;
end;

procedure TCPU_8080.op_ADD_L;
var
  t: iSize8;
begin
  // Add L to A
  t := A + L;
  UpdateFlag_ADD(t, A, L);
  A := t;
end;

procedure TCPU_8080.op_ADD_M;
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

procedure TCPU_8080.op_DAD_B;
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
end;

procedure TCPU_8080.op_DAD_D;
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
end;

procedure TCPU_8080.op_DAD_H;
var
  HL: iSize16;
begin
  // Adds HL to HL
  HL := H shl 8 + L;
  HL := HL + HL;
  F[Flag_C] := (HL > $FFFF);
  H := (HL shr 8) and $FF;
  L := HL and $FF;
end;

procedure TCPU_8080.op_DAD_SP;
var
  HL: iSize16;
begin
  // Adds SP to HL
  HL := H shl 8 + L;
  HL := HL + SP;
  F[Flag_C] := (HL > $FFFF);
  H := (HL shr 8) and $FF;
  L := HL and $FF;
end;

procedure TCPU_8080.op_INR_A;
begin
  // Increments A
  A := (A + 1) and $FF;
  UpdateFlag_INC(A);
end;

procedure TCPU_8080.op_INR_B;
begin
  // Increments B
  B := (B + 1) and $FF;
  UpdateFlag_INC(B);
end;

procedure TCPU_8080.op_INR_C;
begin
  // Increments C
  C := (C + 1) and $FF;
  UpdateFlag_INC(C);
end;

procedure TCPU_8080.op_INR_D;
begin
  // Increments D
  D := (D + 1) and $FF;
  UpdateFlag_INC(D);
end;

procedure TCPU_8080.op_INR_E;
begin
  // Increments E
  E := (E + 1) and $FF;
  UpdateFlag_INC(E);
end;

procedure TCPU_8080.op_INR_H;
begin
  // Increments H
  H := (H + 1) and $FF;
  UpdateFlag_INC(H);
end;

procedure TCPU_8080.op_INR_L;
begin
  // Increments L
  L := (L + 1) and $FF;
  UpdateFlag_INC(L);
end;

procedure TCPU_8080.op_INR_M;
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

procedure TCPU_8080.op_INX_B;
begin
  // Increments BC
  Inc(C);
  if (C > $FF) then begin
    C := $00;
    B := (B + 1) and $FF;
  end;
end;

procedure TCPU_8080.op_INX_D;
begin
  // Increments DE
  Inc(E);
  if (E > $FF) then begin
    E := $00;
    D := (D + 1) and $FF;
  end;
end;

procedure TCPU_8080.op_INX_H;
begin
  // Increments HL
  Inc(L);
  if (L > $FF) then begin
    L := $00;
    H := (H + 1) and $FF;
  end;
end;

procedure TCPU_8080.op_INX_SP;
begin
  // Increments SP
  SP := ((SP + 1) and $FFFF);
end;

procedure TCPU_8080.op_SUI;
var
  t, v: iSize8;
begin
  v := imm8();
  t := A - v;
  UpdateFlag_SUB(t, A, v);
  A := t;
end;

procedure TCPU_8080.op_SUB_A;
var
  t: iSize8;
begin
  t := 0;
  UpdateFlag_SUB(t, A, A);
  A := t;
end;

procedure TCPU_8080.op_SUB_B;
var
  t: iSize8;
begin
  t := A - B;
  UpdateFlag_SUB(t, A, B);
  A := t;
end;

procedure TCPU_8080.op_SUB_C;
var
  t: iSize8;
begin
  t := A - C;
  UpdateFlag_SUB(t, A, C);
  A := t;
end;

procedure TCPU_8080.op_SUB_D;
var
  t: iSize8;
begin
  t := A - D;
  UpdateFlag_SUB(t, A, D);
  A := t;
end;

procedure TCPU_8080.op_SUB_E;
var
  t: iSize8;
begin
  t := A - E;
  UpdateFlag_SUB(t, A, E);
  A := t;
end;

procedure TCPU_8080.op_SUB_H;
var
  t: iSize8;
begin
  t := A - H;
  UpdateFlag_SUB(t, A, H);
  A := t;
end;

procedure TCPU_8080.op_SUB_L;
var
  t: iSize8;
begin
  t := A - L;
  UpdateFlag_SUB(t, A, L);
  A := t;
end;

procedure TCPU_8080.op_SUB_M;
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

procedure TCPU_8080.op_SBI;
var
  t, v, cy: iSize8;
begin
  v := imm8();
  cy := bool_bit[F[Flag_C]];
  t := A - v - cy;
  UpdateFlag_SUB(t, A, v);
  A := t;
end;

procedure TCPU_8080.op_SBB_A;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := -cy;
  UpdateFlag_SUB(t, A, A);
  A := t;
end;

procedure TCPU_8080.op_SBB_B;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - B - cy;
  UpdateFlag_SUB(t, A, B);
  A := t;
end;

procedure TCPU_8080.op_SBB_C;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - C - cy;
  UpdateFlag_SUB(t, A, C);
  A := t;
end;

procedure TCPU_8080.op_SBB_D;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - D - CY;
  UpdateFlag_SUB(t, A, D);
  A := t;
end;

procedure TCPU_8080.op_SBB_E;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - E - CY;
  UpdateFlag_SUB(t, A, E);
  A := t;
end;

procedure TCPU_8080.op_SBB_H;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - H - CY;
  UpdateFlag_SUB(t, A, H);
  A := t;
end;

procedure TCPU_8080.op_SBB_L;
var
  t, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  t := A - L - CY;
  UpdateFlag_SUB(t, A, L);
  A := t;
end;

procedure TCPU_8080.op_SBB_M;
var
  HL: iSize16;
  t, v, cy: iSize8;
begin
  cy := bool_bit[F[Flag_C]];
  HL := H shl 8 + L;
  v := MemRead(HL);
  t := A - v - CY;
  UpdateFlag_SUB(t, A, v);
  A := t;
end;

procedure TCPU_8080.op_DCR_A;
begin
  // Decrement A
  A := (A - 1) and $FF;
  UpdateFlag_DCR(A);
end;

procedure TCPU_8080.op_DCR_B;
begin
  // Decrement B
  B := (B - 1) and $FF;
  UpdateFlag_DCR(B);
end;

procedure TCPU_8080.op_DCR_C;
begin
  // Decrement C
  C := (C - 1) and $FF;
  UpdateFlag_DCR(C);
end;

procedure TCPU_8080.op_DCR_D;
begin
  // Decrement D
  D := (D - 1) and $FF;
  UpdateFlag_DCR(D);
end;

procedure TCPU_8080.op_DCR_E;
begin
  // Decrement E
  E := (E - 1) and $FF;
  UpdateFlag_DCR(E);
end;

procedure TCPU_8080.op_DCR_H;
begin
  // Decrement H
  H := (H - 1) and $FF;
  UpdateFlag_DCR(H);
end;

procedure TCPU_8080.op_DCR_L;
begin
  // Decrement L
  L := (L - 1) and $FF;
  UpdateFlag_DCR(L);
end;

procedure TCPU_8080.op_DCR_M;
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

procedure TCPU_8080.op_DCX_B;
begin
  // Decrement BC
  if (C = 0) then begin
    B := (B - 1) and $FF;
    C := $FF;
  end
  else begin
    Dec(C);
  end;
end;

procedure TCPU_8080.op_DCX_D;
begin
  // Decrement DE
  if (E = 0) then begin
    D := (D - 1) and $FF;
    E := $FF;
  end
  else begin
    Dec(E);
  end;
end;

procedure TCPU_8080.op_DCX_H;
begin
  // Decrement HL
  if (L = 0) then begin
    H := (H - 1) and $FF;
    L := $FF;
  end
  else begin
    Dec(L);
  end;
end;

procedure TCPU_8080.op_DCX_SP;
begin
  // Decrement SP
  SP := ((SP - 1) and $FFFF);
end;

procedure TCPU_8080.op_ANI;
var
  t, v: iSize8;
begin
  v := imm8();
  t := A;
  A := A and v;
  UpdateFlag_AND(A, t, v);
end;

procedure TCPU_8080.op_ANA_A;
begin
  // A = A and A
  UpdateFlag_AND(A, A, A);
end;

procedure TCPU_8080.op_ANA_B;
var
  t: iSize8;
begin
  t := A;
  A := A and B;
  UpdateFlag_AND(A, t, B);
end;

procedure TCPU_8080.op_ANA_C;
var
  t: iSize8;
begin
  t := A;
  A := A and C;
  UpdateFlag_AND(A, t, C);
end;

procedure TCPU_8080.op_ANA_D;
var
  t: iSize8;
begin
  t := A;
  A := A and D;
  UpdateFlag_AND(A, t, D);
end;

procedure TCPU_8080.op_ANA_E;
var
  t: iSize8;
begin
  t := A;
  A := A and E;
  UpdateFlag_AND(A, t, E);
end;

procedure TCPU_8080.op_ANA_H;
var
  t: iSize8;
begin
  t := A;
  A := A and H;
  UpdateFlag_AND(A, t, H);
end;

procedure TCPU_8080.op_ANA_L;
var
  t: iSize8;
begin
  t := A;
  A := A and L;
  UpdateFlag_AND(A, t, L);
end;

procedure TCPU_8080.op_ANA_M;
var
  HL: iSize16;
  t, v: iSize8;
begin
  HL := H shl 8 + L;
  t := A;
  v := MemRead(HL);
  A := A and v;
  UpdateFlag_AND(A, t, v);
end;

procedure TCPU_8080.op_ORA_A;
begin
  // A = A | A
  UpdateFlag_OR(A);
end;

procedure TCPU_8080.op_ORA_B;
begin
  A := A or B;
  UpdateFlag_OR(A);
end;

procedure TCPU_8080.op_ORA_C;
begin
  A := A or C;
  UpdateFlag_OR(A);
end;

procedure TCPU_8080.op_ORA_D;
begin
  A := A or D;
  UpdateFlag_OR(A);
end;

procedure TCPU_8080.op_ORA_E;
begin
  A := A or E;
  UpdateFlag_OR(A);
end;

procedure TCPU_8080.op_ORA_H;
begin
  A := A or H;
  UpdateFlag_OR(A);
end;

procedure TCPU_8080.op_ORA_L;
begin
  A := A or L;
  UpdateFlag_OR(A);
end;

procedure TCPU_8080.op_ORA_M;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  A := A or MemRead(HL);
  UpdateFlag_OR(A);
end;

procedure TCPU_8080.op_ORI;
var
  v: iSize8;
begin
  v := imm8();
  A := A or v;
  UpdateFlag_OR(A);
end;

procedure TCPU_8080.op_XRA_A;
begin
  A := 0;
  UpdateFlag_OR(A);
end;

procedure TCPU_8080.op_XRA_B;
begin
  A := A xor B;
  UpdateFlag_OR(A);
end;

procedure TCPU_8080.op_XRA_C;
begin
  A := A xor C;
  UpdateFlag_OR(A);
end;

procedure TCPU_8080.op_XRA_D;
begin
  A := A xor D;
  UpdateFlag_OR(A);
end;

procedure TCPU_8080.op_XRA_E;
begin
  A := A xor E;
  UpdateFlag_OR(A);
end;

procedure TCPU_8080.op_XRA_H;
begin
  A := A xor H;
  UpdateFlag_OR(A);
end;

procedure TCPU_8080.op_XRA_L;
begin
  A := A xor L;
  UpdateFlag_OR(A);
end;

procedure TCPU_8080.op_XRA_M;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  A := A xor MemRead(HL);
  UpdateFlag_OR(A);
end;

procedure TCPU_8080.op_XRI;
var
  v: iSize8;
begin
  v := imm8();
  A := A xor v;
  UpdateFlag_OR(A);
end;

procedure TCPU_8080.op_CMP_A;
var
  t: iSize8;
begin
  t := 0;
  UpdateFlag_SUB(t, A, A);
end;

procedure TCPU_8080.op_CMP_B;
var
  t: iSize8;
begin
  t := A - B;
  UpdateFlag_SUB(t, A, B);
end;

procedure TCPU_8080.op_CMP_C;
var
  t: iSize8;
begin
  t := A - C;
  UpdateFlag_SUB(t, A, C);
end;

procedure TCPU_8080.op_CMP_D;
var
  t: iSize8;
begin
  t := A - D;
  UpdateFlag_SUB(t, A, D);
end;

procedure TCPU_8080.op_CMP_E;
var
  t: iSize8;
begin
  t := A - E;
  UpdateFlag_SUB(t, A, E);
end;

procedure TCPU_8080.op_CMP_H;
var
  t: iSize8;
begin
  t := A - H;
  UpdateFlag_SUB(t, A, H);
end;

procedure TCPU_8080.op_CMP_L;
var
  t: iSize8;
begin
  t := A - L;
  UpdateFlag_SUB(t, A, L);
end;

procedure TCPU_8080.op_CMP_M;
var
  HL: iSize16;
  t, v: iSize8;
begin
  HL := H shl 8 + L;
  v := MemRead(HL);
  t := A - v;
  UpdateFlag_SUB(t, A, v);
end;

procedure TCPU_8080.op_CPI;
var
  t, v: iSize8;
begin
  v := imm8();
  t := A - v;
  UpdateFlag_SUB(t, A, v);
end;

procedure TCPU_8080.op_MOV;
begin
end;

procedure TCPU_8080.op_MOV_AB;
begin
  A := B;
end;

procedure TCPU_8080.op_MOV_AC;
begin
  A := C;
end;

procedure TCPU_8080.op_MOV_AD;
begin
  A := D;
end;

procedure TCPU_8080.op_MOV_AE;
begin
  A := E;
end;

procedure TCPU_8080.op_MOV_AH;
begin
  A := H;
end;

procedure TCPU_8080.op_MOV_AL;
begin
  A := L;
end;

procedure TCPU_8080.op_MOV_AM;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  A := MemRead(HL);
end;

procedure TCPU_8080.op_MOV_BA;
begin
  B := A;
end;

procedure TCPU_8080.op_MOV_BC;
begin
  B := C;
end;

procedure TCPU_8080.op_MOV_BD;
begin
  B := D;
end;

procedure TCPU_8080.op_MOV_BE;
begin
  B := E;
end;

procedure TCPU_8080.op_MOV_BH;
begin
  B := H;
end;

procedure TCPU_8080.op_MOV_BL;
begin
  B := L;
end;

procedure TCPU_8080.op_MOV_BM;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  B := MemRead(HL);
end;

procedure TCPU_8080.op_MOV_CA;
begin
  C := A;
end;

procedure TCPU_8080.op_MOV_CB;
begin
  C := B;
end;

procedure TCPU_8080.op_MOV_CD;
begin
  C := D;
end;

procedure TCPU_8080.op_MOV_CE;
begin
  C := E;
end;

procedure TCPU_8080.op_MOV_CH;
begin
  C := H;
end;

procedure TCPU_8080.op_MOV_CL;
begin
  C := L;
end;

procedure TCPU_8080.op_MOV_CM;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  C := MemRead(HL);
end;

procedure TCPU_8080.op_MOV_DA;
begin
  D := A;
end;

procedure TCPU_8080.op_MOV_DB;
begin
  D := B;
end;

procedure TCPU_8080.op_MOV_DC;
begin
  D := C;
end;

procedure TCPU_8080.op_MOV_DE;
begin
  D := E;
end;

procedure TCPU_8080.op_MOV_DH;
begin
  D := H;
end;

procedure TCPU_8080.op_MOV_DL;
begin
  D := L;
end;

procedure TCPU_8080.op_MOV_DM;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  D := MemRead(HL);
end;

procedure TCPU_8080.op_MOV_EA;
begin
  E := A;
end;

procedure TCPU_8080.op_MOV_EB;
begin
  E := B;
end;

procedure TCPU_8080.op_MOV_EC;
begin
  E := C;
end;

procedure TCPU_8080.op_MOV_ED;
begin
  E := D;
end;

procedure TCPU_8080.op_MOV_EH;
begin
  E := H;
end;

procedure TCPU_8080.op_MOV_EL;
begin
  E := L;
end;

procedure TCPU_8080.op_MOV_EM;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  E := MemRead(HL);
end;

procedure TCPU_8080.op_MOV_HA;
begin
  H := A;
end;

procedure TCPU_8080.op_MOV_HB;
begin
  H := B;
end;

procedure TCPU_8080.op_MOV_HC;
begin
  H := C;
end;

procedure TCPU_8080.op_MOV_HD;
begin
  H := D;
end;

procedure TCPU_8080.op_MOV_HE;
begin
  H := E;
end;

procedure TCPU_8080.op_MOV_HL;
begin
  H := L;
end;

procedure TCPU_8080.op_MOV_HM;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  H := MemRead(HL);
end;

procedure TCPU_8080.op_MOV_LA;
begin
  L := A;
end;

procedure TCPU_8080.op_MOV_LB;
begin
  L := B;
end;

procedure TCPU_8080.op_MOV_LC;
begin
  L := C;
end;

procedure TCPU_8080.op_MOV_LD;
begin
  L := D;
end;

procedure TCPU_8080.op_MOV_LE;
begin
  L := E;
end;

procedure TCPU_8080.op_MOV_LH;
begin
  L := H;
end;

procedure TCPU_8080.op_MOV_LM;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  L := MemRead(HL);
end;

procedure TCPU_8080.op_MOV_MA;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  MemWrite(HL, A);
end;

procedure TCPU_8080.op_MOV_MB;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  MemWrite(HL, B);
end;

procedure TCPU_8080.op_MOV_MC;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  MemWrite(HL, C);
end;

procedure TCPU_8080.op_MOV_MD;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  MemWrite(HL, D);
end;

procedure TCPU_8080.op_MOV_ME;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  MemWrite(HL, E);
end;

procedure TCPU_8080.op_MOV_MH;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  MemWrite(HL, H);
end;

procedure TCPU_8080.op_MOV_ML;
var
  HL: iSize16;
begin
  HL := H shl 8 + L;
  MemWrite(HL, L);
end;

procedure TCPU_8080.op_MVI_A;
begin
  // Load A with an immediate
  A := imm8();
end;

procedure TCPU_8080.op_MVI_B;
begin
  // Load B with an immediate
  B := imm8();
end;

procedure TCPU_8080.op_MVI_C;
begin
  // Load C with an immediate
  C := imm8();
end;

procedure TCPU_8080.op_MVI_D;
begin
  // Load D with an immediate
  D := imm8();
end;

procedure TCPU_8080.op_MVI_E;
begin
  // Load E with an immediate
  E := imm8();
end;

procedure TCPU_8080.op_MVI_H;
begin
  // Load H with an immediate
  H := imm8();
end;

procedure TCPU_8080.op_MVI_L;
begin
  // Load L with an immediate
  L := imm8();
end;

procedure TCPU_8080.op_MVI_Mi;
var
  HL: iSize16;
  b1: iSize8;
begin
  // Write byte to memory pointed by HL
  HL := H shl 8 + L;
  b1 := imm8();
  MemWrite(HL, b1);
end;

procedure TCPU_8080.op_POP_PSW;
begin
  FlagsFromByte(pull());
  A := pull();
end;

procedure TCPU_8080.op_POP_B;
begin
  C := pull();
  B := pull();
end;

procedure TCPU_8080.op_POP_D;
begin
  E := pull();
  D := pull();
end;

procedure TCPU_8080.op_POP_H;
begin
  L := pull();
  H := pull();
end;

procedure TCPU_8080.op_PUSH_PSW;
begin
  F[Flag_U1] := True;
  F[Flag_U2] := False;
  F[Flag_U3] := False;
  push(A);
  push(FlagsToByte());
end;

procedure TCPU_8080.op_PUSH_B;
begin
  push(B);
  push(C);
end;

procedure TCPU_8080.op_PUSH_D;
begin
  push(D);
  push(E);
end;

procedure TCPU_8080.op_PUSH_H;
begin
  push(H);
  push(L);
end;

procedure TCPU_8080.op_CMA;
begin
  A := (not A) and $FF;
end;

procedure TCPU_8080.op_DAA;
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
end;

procedure TCPU_8080.op_RAL;
var
  b0: iSize8;
begin
  // Rotates A left
  b0 := bool_bit[F[Flag_C]];
  F[Flag_C] := (A and $80) <> 0;
  A := ((A shl 1) and $FF) or b0;
end;

procedure TCPU_8080.op_RAR;
var
  b0: iSize8;
  b7: iSize8;
begin
  // Arithmetic rotate right A
  b0 := A and $01;
  b7 := bool_bit[F[Flag_C]] shl 7;
  A := (A shr 1) or b7;
  F[Flag_C] := b0 <> 0;
end;

procedure TCPU_8080.op_RLC;
var
  b0: iSize8;
begin
  // Rotate A left
  b0 := A shr 7;
  A := ((A shl 1) and $FF) or b0;
  F[Flag_C] := b0 <> 0;
end;

procedure TCPU_8080.op_RRC;
var
  b0: iSize8;
begin
  // Rotate A right
  b0 := (A and $01) shl 7;
  A := (A shr 1) or b0;
  F[Flag_C] := b0 <> 0;
end;

procedure TCPU_8080.op_LXI_B;
begin
  // Load BC with a 16 bit immediate
  C := imm8();
  B := imm8();
end;

procedure TCPU_8080.op_LXI_D;
begin
  // Load DE with a 16 bit immediate
  E := imm8();
  D := imm8();
end;

procedure TCPU_8080.op_LXI_H;
begin
  // Load HL with a 16 bit immediate
  L := imm8();
  H := imm8();
end;

procedure TCPU_8080.op_LXI_SP;
begin
  // Load SP with a 16 bit immediate
  SP := imm16();
end;

procedure TCPU_8080.op_LDA;
begin
  // Load A from memory
  A := data_abs();
end;

procedure TCPU_8080.op_LDAX_B;
var
  BC: iSize16;
begin
  // Load A with memory pointed by BC
  BC := B shl 8 + C;
  A := MemRead(BC);
end;

procedure TCPU_8080.op_LDAX_D;
var
  DE: iSize16;
begin
  // Load A with memory pointed by DE
  DE := D shl 8 + E;
  A := MemRead(DE);
end;

procedure TCPU_8080.op_LHLD;
var
  MA: iSize16;
begin
  // Load HL from immediate address
  MA := addr_abs();
  L := MemRead(MA);
  H := MemRead((MA + 1) and $FFFF);
end;

procedure TCPU_8080.op_STA;
var
  MA: iSize16;
begin
  // Store A in memory
  MA := addr_abs();
  MemWrite(MA, A);
end;

procedure TCPU_8080.op_STAX_B;
var
  BC: iSize16;
begin
  // Store A in memory pointed by BC
  BC := B shl 8 + C;
  MemWrite(BC, A);
end;

procedure TCPU_8080.op_STAX_D;
var
  DE: iSize16;
begin
  // Store A in memory pointed by DE
  DE := D shl 8 + E;
  MemWrite(DE, A);
end;

procedure TCPU_8080.op_SHLD;
var
  MA: iSize16;
begin
  // Write HL in memory
  MA := addr_abs();
  MemWrite(MA, L);
  MemWrite((MA + 1) and $FFFF, H);
end;

procedure TCPU_8080.op_XCHG;
var
  t: iSize8;
begin
  t := H;
  H := D;
  D := t;
  t := L;
  L := E;
  E := t;
end;

procedure TCPU_8080.op_SPHL;
begin
  SP := H shl 8 + L;
end;

procedure TCPU_8080.op_PCHL;
begin
  PC := H shl 8 + L;
end;

procedure TCPU_8080.op_XTHL;
var
  b1: iSize8;
  b2: iSize8;
begin
  b1 := MemRead(SP);
  SP := (SP + 1) and $FFFF;
  b2 := MemRead(SP);
  MemWrite(SP, H);
  SP := (SP - 1) and $FFFF;
  MemWrite(SP, L);
  L := b1;
  H := b2;
end;

end.
