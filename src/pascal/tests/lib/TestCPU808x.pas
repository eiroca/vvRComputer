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
unit TestCPU808x;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  uCPU, uCPU_8080, uCPU_8080U, uCPU_8085, uCPU_8085U, uMisc, uDeviceMMU, uSupport;

type
  TTestCPU808x = class(TTestCase)
  private
    fCPU: TCPU_8080;
    fMem: TMemory64K;
    fHalt: THaltCapture;
    fCycleCalls: integer;
    fLastCycle: int64;
    fMapCalls: integer;
    fResetCalls: integer;
    procedure OnCycleCallback(const cycles: int64);
    function MapMemory(const address: iSize16): iSize16;
    procedure OnCPUReset;
    procedure Use8080;
    procedure Use8085;
    procedure RunAt(const addr: word; const steps: integer);
    function Flag(const i: integer): boolean;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestCPUInfo;
    procedure TestReset;
    procedure TestResetAddress;
    procedure TestBasicProgram;
    procedure TestCallRetStack;
    procedure TestStackPushPull;
    procedure TestAluFlags8080;
    procedure TestRotates8080;
    procedure TestIOPorts;
    procedure TestInterrupt8080;
    procedure TestInterruptHighIndex;
    procedure Test8085VFlagIncDec;
    procedure Test8085VFlagArithmetic;
    procedure Test8085RotatesAndCma;
    procedure TestRunWithPageTable;
    procedure TestAddressMap;
    procedure TestPeekReadBypassesAddressMap;
    procedure TestRunCycleCallback;
    procedure Test8080InstructionTiming;
    procedure Test8080IllegalVariants;
    procedure Test8085IllegalVariants;
  end;

implementation

procedure TTestCPU808x.SetUp;
begin
  inherited;
  fMem := TMemory64K.Create;
  fMem.Clear;
  fHalt := THaltCapture.Create;
  Use8080;
end;

procedure TTestCPU808x.TearDown;
begin
  FreeAndNil(fCPU);
  FreeAndNil(fHalt);
  FreeAndNil(fMem);
  inherited;
end;

procedure TTestCPU808x.Use8080;
begin
  FreeAndNil(fCPU);
  fCPU := TCPU_8080.Create;
  fCPU.ReadMem := @fMem.ReadMem;
  fCPU.WriteMem := @fMem.WriteMem;
  fCPU.ReadIO := @fMem.ReadIO;
  fCPU.WriteIO := @fMem.WriteIO;
  fCPU.OnHalt := @fHalt.Handle;
  fCPU.Reset;
end;

procedure TTestCPU808x.Use8085;
begin
  FreeAndNil(fCPU);
  fCPU := TCPU_8085.Create;
  fCPU.ReadMem := @fMem.ReadMem;
  fCPU.WriteMem := @fMem.WriteMem;
  fCPU.ReadIO := @fMem.ReadIO;
  fCPU.WriteIO := @fMem.WriteIO;
  fCPU.OnHalt := @fHalt.Handle;
  fCPU.Reset;
end;

procedure TTestCPU808x.OnCycleCallback(const cycles: int64);
begin
  Inc(fCycleCalls);
  fLastCycle := cycles;
end;

function TTestCPU808x.MapMemory(const address: iSize16): iSize16;
begin
  Inc(fMapCalls);
  if (address and $F000) = $0000 then begin
    Result := address + $4000;
  end
  else begin
    Result := address;
  end;
end;

procedure TTestCPU808x.OnCPUReset;
begin
  Inc(fResetCalls);
end;

procedure TTestCPU808x.RunAt(const addr: word; const steps: integer);
var
  curAddr: iSize16;
begin
  curAddr := addr;
  fCPU.Run(curAddr, steps);
end;

function TTestCPU808x.Flag(const i: integer): boolean;
begin
  Result := fCPU.rF[i];
end;

procedure TTestCPU808x.TestCPUInfo;
begin
  AssertEquals('8080 PCreg', 7, fCPU.Info.PCreg);
  AssertEquals('8080 numRegs', 9, fCPU.Info.numRegs);
  AssertEquals('8080 numFlags', 8, fCPU.Info.numFlags);
  AssertEquals('8080 numIRQs', 8, fCPU.Info.numIRQs);
  AssertEquals('8080 PC name', 'PC', fCPU.Info.regsName[7]);
  AssertEquals('8080 SP name', 'SP', fCPU.Info.regsName[8]);

  Use8085;
  AssertEquals('8085 PCreg', 7, fCPU.Info.PCreg);
  AssertEquals('8085 numRegs', 9, fCPU.Info.numRegs);
  AssertEquals('8085 numFlags', 8, fCPU.Info.numFlags);
  AssertEquals('8085 numIRQs', 12, fCPU.Info.numIRQs);
  AssertEquals('8085 V flag name', 'v', fCPU.Info.flagsName[Flag_V]);
  AssertEquals('8085 K flag name', 'k', fCPU.Info.flagsName[Flag_K]);
  AssertEquals('8085 RST7.5 IRQ', 'RST7.5', fCPU.Info.IRQsName[IRQ_RST75]);
end;

procedure TTestCPU808x.TestReset;
begin
  fCPU.rA := $12;
  fCPU.rBC := $3456;
  fCPU.rDE := $789A;
  fCPU.rHL := $BCDE;
  fCPU.rSP := $8000;
  fCPU.rPC := $1234;
  fCPU.rF[Flag_C] := True;
  fCPU.IRQAllowed := True;

  fCPU.Reset;
  AssertEquals('A', 0, fCPU.rA);
  AssertEquals('B', 0, fCPU.rB);
  AssertEquals('C', 0, fCPU.rC);
  AssertEquals('D', 0, fCPU.rD);
  AssertEquals('E', 0, fCPU.rE);
  AssertEquals('H', 0, fCPU.rH);
  AssertEquals('L', 0, fCPU.rL);
  AssertEquals('SP', 0, fCPU.rSP);
  AssertEquals('PC', 0, fCPU.rPC);
  AssertFalse('C', Flag(Flag_C));
  AssertFalse('P', Flag(Flag_P));
  AssertTrue('U1/V', Flag(Flag_V));
  AssertFalse('A', Flag(Flag_A));
  AssertFalse('Z', Flag(Flag_Z));
  AssertFalse('S', Flag(Flag_S));
  AssertFalse('IRQ allowed', fCPU.IRQAllowed);
  AssertEquals('state active', Ord(ECPUState.active), Ord(fCPU.State));
end;

procedure TTestCPU808x.TestResetAddress;
begin
  fCPU.ResetAddress := $C000;
  AssertEquals('reset address property', $C000, fCPU.ResetAddress);
  fCPU.rPC := $1234;
  fCPU.Reset;
  AssertEquals('custom reset PC', $C000, fCPU.rPC);
  fCPU.ResetAddress := $0000;
  fCPU.Reset;
  AssertEquals('default reset PC', 0, fCPU.rPC);
end;

procedure TTestCPU808x.TestBasicProgram;
var
  addr: iSize16;
  steps: integer;
begin
  // LXI B,$1234; MOV A,B; ADI $01; STA $2000; LXI H,$2000;
  // MOV M,A; MVI A,$55; MOV A,M; CMA; HLT
  fMem.LoadBytes($0100, [$01, $34, $12, $78, $C6, $01, $32, $00, $20, $21, $00, $20, $77, $3E, $55, $7E, $2F, $76]);
  addr := $0100;
  steps := fCPU.Run(addr, 100);
  AssertEquals('steps', 10, steps);
  AssertEquals('HLT PC', $0111, addr);
  AssertEquals('HLT state', Ord(ECPUState.stop), Ord(fCPU.State));
  AssertEquals('HLT callback count', 1, fHalt.Count);
  AssertEquals('B', $12, fCPU.rB);
  AssertEquals('C', $34, fCPU.rC);
  AssertEquals('A', $EC, fCPU.rA);
  AssertEquals('stored memory', $13, fMem.GetByte($2000));
  AssertEquals('oper count', 10, fCPU.Opers);
  AssertTrue('cycle count', fCPU.Cycles > 0);
end;

procedure TTestCPU808x.TestCallRetStack;
begin
  // $0100: CALL $0200; MVI A,$42; HLT
  // $0200: MVI B,$77; RET
  fMem.LoadBytes($0100, [$CD, $00, $02, $3E, $42, $76]);
  fMem.LoadBytes($0200, [$06, $77, $C9]);
  RunAt($0100, 5);
  AssertEquals('A', $42, fCPU.rA);
  AssertEquals('B', $77, fCPU.rB);
  AssertEquals('SP balanced', 0, fCPU.rSP);
  AssertEquals('PC after HLT', $0105, fCPU.rPC);
  AssertEquals('HLT state', Ord(ECPUState.stop), Ord(fCPU.State));
end;

procedure TTestCPU808x.TestStackPushPull;
var
  Data: iSize16;
begin
  fCPU.rSP := 0;
  Data := $1234;
  with fCPU do begin
    rSP := (rSP - 1) and $FFFF;
    WriteMem(rSP, (Data shr 8) and $FF);
    rSP := (rSP - 1) and $FFFF;
    WriteMem(rSP, Data and $FF);
  end;
  AssertEquals('SP after push', $FFFE, fCPU.rSP);
  AssertEquals('high byte pushed first', $12, fMem.GetByte($FFFF));
  AssertEquals('low byte pushed second', $34, fMem.GetByte($FFFE));
  with fCPU do begin
    Data := ReadMem(rSP);
    rSP := (rSP + 1) and $FFFF;
    Data := Data + ReadMem(rSP) shl 8;
    rSP := (rSP + 1) and $FFFF;
  end;
  AssertEquals('pulled value', $1234, Data);
  AssertEquals('SP after pull', 0, fCPU.rSP);
end;

procedure TTestCPU808x.TestAluFlags8080;
begin
  // 7F + 01 = 80: S=1, P=0, C=0, AC=1, Z=0
  fMem.LoadBytes($0200, [$3E, $7F, $C6, $01]);
  RunAt($0200, 2);
  AssertEquals('7F+01 A', $80, fCPU.rA);
  AssertTrue('7F+01 S', Flag(Flag_S));
  AssertFalse('7F+01 P', Flag(Flag_P));
  AssertFalse('7F+01 C', Flag(Flag_C));
  AssertTrue('7F+01 AC', Flag(Flag_A));
  AssertFalse('7F+01 Z', Flag(Flag_Z));

  // FF + 01 = 00: C=1, AC=1, Z=1, P=1, S=0
  fCPU.Reset;
  fMem.LoadBytes($0210, [$3E, $FF, $C6, $01]);
  RunAt($0210, 2);
  AssertEquals('FF+01 A', $00, fCPU.rA);
  AssertTrue('FF+01 C', Flag(Flag_C));
  AssertTrue('FF+01 AC', Flag(Flag_A));
  AssertTrue('FF+01 Z', Flag(Flag_Z));
  AssertTrue('FF+01 P', Flag(Flag_P));
  AssertFalse('FF+01 S', Flag(Flag_S));

  // 01 - 02 = FF: C=1, S=1, P=1, Z=0
  fCPU.Reset;
  fMem.LoadBytes($0220, [$3E, $01, $D6, $02]);
  RunAt($0220, 2);
  AssertEquals('01-02 A', $FF, fCPU.rA);
  AssertTrue('01-02 C', Flag(Flag_C));
  AssertTrue('01-02 S', Flag(Flag_S));
  AssertTrue('01-02 P', Flag(Flag_P));
  AssertFalse('01-02 Z', Flag(Flag_Z));

  // DAA: 0x15 + 0x27 = 0x3C -> 0x42
  fCPU.Reset;
  fMem.LoadBytes($0230, [$3E, $15, $C6, $27, $27]);
  RunAt($0230, 3);
  AssertEquals('DAA A', $42, fCPU.rA);
  AssertFalse('DAA C', Flag(Flag_C));
  AssertTrue('DAA P', Flag(Flag_P));
  AssertFalse('DAA S', Flag(Flag_S));
  AssertFalse('DAA Z', Flag(Flag_Z));
end;

procedure TTestCPU808x.TestRotates8080;
begin
  // RLC: 81 -> 03, C=1
  fMem.LoadBytes($0200, [$3E, $81, $07]);
  RunAt($0200, 2);
  AssertEquals('RLC A', $03, fCPU.rA);
  AssertTrue('RLC C', Flag(Flag_C));

  // RRC: 81 -> C0, C=1
  fCPU.Reset;
  fMem.LoadBytes($0210, [$3E, $81, $0F]);
  RunAt($0210, 2);
  AssertEquals('RRC A', $C0, fCPU.rA);
  AssertTrue('RRC C', Flag(Flag_C));

  // RAL with carry: 40 + C -> 81, C=0
  fCPU.Reset;
  fMem.LoadBytes($0220, [$3E, $40, $37, $17]);
  RunAt($0220, 3);
  AssertEquals('RAL A', $81, fCPU.rA);
  AssertFalse('RAL C', Flag(Flag_C));

  // RAR with carry: 01 + C -> 80+00? 01 >> 1 with C=0 = 00, C=1
  fCPU.Reset;
  fMem.LoadBytes($0230, [$3E, $01, $1F]);
  RunAt($0230, 2);
  AssertEquals('RAR A', $00, fCPU.rA);
  AssertTrue('RAR C', Flag(Flag_C));
end;

procedure TTestCPU808x.TestIOPorts;
begin
  fMem.IO[$10] := $AB;
  // MVI A,$CD; OUT $20; IN $10; HLT
  fMem.LoadBytes($0200, [$3E, $CD, $D3, $20, $DB, $10, $76]);
  RunAt($0200, 4);
  AssertEquals('OUT value', $CD, fMem.IO[$20]);
  AssertEquals('IN value', $AB, fCPU.rA);
  AssertEquals('HLT state', Ord(ECPUState.stop), Ord(fCPU.State));
end;

procedure TTestCPU808x.TestInterrupt8080;
begin
  // IRQ 1 vector at $0008: HLT. Program at $0100: NOP.
  fMem.SetByte($0100, $00);
  fMem.SetByte($0008, $76);

  // Masked by IRQAllowed=False: NOP executes, IRQ stays pending.
  fCPU.IRQAllowed := False;
  fCPU.IRQ[1] := True;
  RunAt($0100, 1);
  AssertEquals('masked PC', $0101, fCPU.rPC);
  AssertTrue('IRQ still active', fCPU.Status.irqs_active.active[1]);

  // Enable interrupts: next step services IRQ and executes vector HLT.
  fCPU.IRQAllowed := True;
  RunAt($0100, 1);
  AssertEquals('IRQ vector PC', $0008, fCPU.rPC);
  AssertEquals('IRQ state stops', Ord(ECPUState.stop), Ord(fCPU.State));
  AssertEquals('IRQ stack SP', $FFFE, fCPU.rSP);
  AssertEquals('IRQ pushed PCH', $01, fMem.GetByte($FFFF));
  AssertEquals('IRQ pushed PCL', $00, fMem.GetByte($FFFE));
  AssertFalse('IRQ cleared', fCPU.Status.irqs_active.active[1]);

  // EI / DI instructions update interrupt enable.
  fMem.LoadBytes($0120, [$FB, $F3]);
  fCPU.Reset;
  RunAt($0120, 1);
  AssertTrue('EI', fCPU.IRQAllowed);
  RunAt($0121, 1);
  AssertFalse('DI', fCPU.IRQAllowed);
end;

procedure TTestCPU808x.TestInterruptHighIndex;
begin
  // IRQ 6 vector at $0030 (TMS5501 timer 4/keyboard on DAI).
  fMem.SetByte($0100, $00);
  fMem.SetByte($0030, $76);

  fCPU.IRQAllowed := True;
  fCPU.IRQ[6] := True;
  AssertTrue('IRQ6 active status', fCPU.Status.irqs_active.active[6]);
  RunAt($0100, 1);
  AssertEquals('IRQ6 vector PC', $0030, fCPU.rPC);
  AssertEquals('IRQ6 state stops', Ord(ECPUState.stop), Ord(fCPU.State));
  AssertEquals('IRQ6 stack SP', $FFFE, fCPU.rSP);
  AssertFalse('IRQ6 cleared', fCPU.Status.irqs_active.active[6]);
end;

procedure TTestCPU808x.Test8085VFlagIncDec;
begin
  Use8085;

  // 0x7F IN R A -> 0x80: V=1, S=1, K=1, Z=0, P=0
  fMem.LoadBytes($0200, [$3E, $7F, $3C]);
  RunAt($0200, 2);
  AssertEquals('INR A', $80, fCPU.rA);
  AssertTrue('INR V', Flag(Flag_V));
  AssertTrue('INR S', Flag(Flag_S));
  AssertTrue('INR K', Flag(Flag_K));
  AssertFalse('INR Z', Flag(Flag_Z));
  AssertFalse('INR P', Flag(Flag_P));

  // 0x80 DCR A -> 0x7F: V=1, S=0, K=1
  fCPU.Reset;
  fMem.LoadBytes($0210, [$3E, $80, $3D]);
  RunAt($0210, 2);
  AssertEquals('DCR A', $7F, fCPU.rA);
  AssertTrue('DCR V', Flag(Flag_V));
  AssertFalse('DCR S', Flag(Flag_S));
  AssertTrue('DCR K', Flag(Flag_K));
  AssertFalse('DCR Z', Flag(Flag_Z));

  // 0x81 DCR A -> 0x80: V=0, S=1, K=1
  fCPU.Reset;
  fMem.LoadBytes($0220, [$3E, $81, $3D]);
  RunAt($0220, 2);
  AssertEquals('DCR 81 A', $80, fCPU.rA);
  AssertFalse('DCR 81 V', Flag(Flag_V));
  AssertTrue('DCR 81 S', Flag(Flag_S));
  AssertTrue('DCR 81 K', Flag(Flag_K));
end;

procedure TTestCPU808x.Test8085VFlagArithmetic;
begin
  Use8085;

  // ADD overflow: 7F + 01 = 80 -> V=1, S=1, C=0, Z=0, K=1
  fMem.LoadBytes($0200, [$3E, $7F, $C6, $01]);
  RunAt($0200, 2);
  AssertEquals('ADD A', $80, fCPU.rA);
  AssertTrue('ADD V', Flag(Flag_V));
  AssertTrue('ADD S', Flag(Flag_S));
  AssertTrue('ADD K', Flag(Flag_K));
  AssertFalse('ADD C', Flag(Flag_C));
  AssertFalse('ADD Z', Flag(Flag_Z));

  // ADD no overflow: 01 + 01 = 02 -> V=0, S=0, C=0
  fCPU.Reset;
  fMem.LoadBytes($0210, [$3E, $01, $C6, $01]);
  RunAt($0210, 2);
  AssertEquals('ADD 01 A', $02, fCPU.rA);
  AssertFalse('ADD 01 V', Flag(Flag_V));
  AssertFalse('ADD 01 S', Flag(Flag_S));
  AssertFalse('ADD 01 C', Flag(Flag_C));
  AssertFalse('ADD 01 K', Flag(Flag_K));

  // ADC overflow with carry: C=1, 7F + 00 + 1 = 80 -> V=1, C=0
  fCPU.Reset;
  fMem.LoadBytes($0220, [$37, $3E, $7F, $CE, $00]);
  RunAt($0220, 3);
  AssertEquals('ADC A', $80, fCPU.rA);
  AssertTrue('ADC V', Flag(Flag_V));
  AssertFalse('ADC C', Flag(Flag_C));

  // SUB overflow: 80 - 01 = 7F -> V=1, S=0, C=0, K=1
  fCPU.Reset;
  fMem.LoadBytes($0230, [$3E, $80, $D6, $01]);
  RunAt($0230, 2);
  AssertEquals('SUB A', $7F, fCPU.rA);
  AssertTrue('SUB V', Flag(Flag_V));
  AssertFalse('SUB S', Flag(Flag_S));
  AssertTrue('SUB K', Flag(Flag_K));
  AssertFalse('SUB C', Flag(Flag_C));

  // SUB borrow no overflow: 00 - 01 = FF -> V=0, C=1, S=1
  fCPU.Reset;
  fMem.LoadBytes($0240, [$3E, $00, $D6, $01]);
  RunAt($0240, 2);
  AssertEquals('SUB 00 A', $FF, fCPU.rA);
  AssertFalse('SUB 00 V', Flag(Flag_V));
  AssertTrue('SUB 00 C', Flag(Flag_C));
  AssertTrue('SUB 00 S', Flag(Flag_S));
  AssertTrue('SUB 00 K', Flag(Flag_K));

  // SBB overflow: C=1, 80 - 00 - 1 = 7F -> V=1, C=0
  fCPU.Reset;
  fMem.LoadBytes($0250, [$37, $3E, $80, $DE, $00]);
  RunAt($0250, 3);
  AssertEquals('SBB A', $7F, fCPU.rA);
  AssertTrue('SBB V', Flag(Flag_V));
  AssertFalse('SBB C', Flag(Flag_C));

  // CMP overflow: 80 - 01 = 7F -> V=1, C=0, S=0; A unchanged
  fCPU.Reset;
  fMem.LoadBytes($0260, [$3E, $80, $FE, $01]);
  RunAt($0260, 2);
  AssertEquals('CMP A unchanged', $80, fCPU.rA);
  AssertTrue('CMP V', Flag(Flag_V));
  AssertFalse('CMP C', Flag(Flag_C));
  AssertFalse('CMP S', Flag(Flag_S));
  AssertFalse('CMP Z', Flag(Flag_Z));

  // CMP equal: 42 - 42 = 00 -> Z=1, C=0, V=0, P=1, S=0
  fCPU.Reset;
  fMem.LoadBytes($0270, [$3E, $42, $FE, $42]);
  RunAt($0270, 2);
  AssertEquals('CMP equal A unchanged', $42, fCPU.rA);
  AssertTrue('CMP equal Z', Flag(Flag_Z));
  AssertFalse('CMP equal C', Flag(Flag_C));
  AssertFalse('CMP equal V', Flag(Flag_V));
  AssertTrue('CMP equal P', Flag(Flag_P));
  AssertFalse('CMP equal S', Flag(Flag_S));
end;

procedure TTestCPU808x.Test8085RotatesAndCma;
begin
  Use8085;

  // RAL: C=1, A=40 -> 81, C=0, V=1 (bit7 changed)
  fMem.LoadBytes($0200, [$3E, $40, $37, $17]);
  RunAt($0200, 3);
  AssertEquals('RAL A', $81, fCPU.rA);
  AssertFalse('RAL C', Flag(Flag_C));
  AssertTrue('RAL V', Flag(Flag_V));

  // RLC: A=40 -> 80, C=0, V=1
  fCPU.Reset;
  fMem.LoadBytes($0210, [$3E, $40, $07]);
  RunAt($0210, 2);
  AssertEquals('RLC A', $80, fCPU.rA);
  AssertFalse('RLC C', Flag(Flag_C));
  AssertTrue('RLC V', Flag(Flag_V));

  // RAR clears V
  fCPU.Reset;
  fMem.LoadBytes($0220, [$3E, $40, $07, $1F]);
  RunAt($0220, 3);
  AssertEquals('RAR A', $40, fCPU.rA);
  AssertFalse('RAR V', Flag(Flag_V));

  // RRC clears V
  fCPU.Reset;
  fMem.LoadBytes($0230, [$3E, $40, $07, $0F]);
  RunAt($0230, 3);
  AssertEquals('RRC A', $40, fCPU.rA);
  AssertFalse('RRC V', Flag(Flag_V));

  // CMA changes A only, preserving flags (regression: must not set V/K)
  fCPU.Reset;
  fMem.LoadBytes($0240, [$3E, $0F, $C6, $00, $2F]);
  RunAt($0240, 3);
  AssertEquals('CMA A', $F0, fCPU.rA);
  AssertFalse('CMA preserves C', Flag(Flag_C));
  AssertFalse('CMA preserves Z', Flag(Flag_Z));
  AssertFalse('CMA preserves S', Flag(Flag_S));
  AssertTrue('CMA preserves P', Flag(Flag_P));
  AssertFalse('CMA preserves AC', Flag(Flag_A));
  AssertFalse('CMA preserves V', Flag(Flag_V));
  AssertFalse('CMA preserves K', Flag(Flag_K));
end;

procedure TTestCPU808x.TestRunWithPageTable;
var
  pages: TMemoryPageMap;
  i: integer;
  addr: iSize16;
  steps: integer;
begin
  for i := 0 to 15 do begin
    pages[i] := @fMem.Data[i * BlockSize];
  end;
  fCPU.ReadMemPages := @pages;
  fCPU.WriteMemPages := @pages;
  // MVI A,$42; STA $2000; HLT
  fMem.LoadBytes($0100, [$3E, $42, $32, $00, $20, $76]);
  addr := $0100;
  steps := fCPU.Run(addr, 100);
  AssertEquals('page table run steps', 3, steps);
  AssertEquals('page table A', $42, fCPU.rA);
  AssertEquals('page table stored memory', $42, fMem.GetByte($2000));
  AssertEquals('page table HLT PC', $0105, addr);
  fCPU.WriteMemPages := nil;
  fCPU.ReadMemPages := nil;
end;

procedure TTestCPU808x.TestAddressMap;
var
  addr: iSize16;
begin
  fMapCalls := 0;
  fResetCalls := 0;
  fCPU.AddressMap := @MapMemory;
  fCPU.OnReset := @OnCPUReset;
  // Logical $0000-$000A maps to physical $4000-$400A:
  // MVI A,$42; STA $0010; MVI A,$00; LDA $0010; HLT
  // (logical $0010 maps to physical $4010 for both write and read).
  fMem.LoadBytes($4000, [$3E, $42, $32, $10, $00, $3E, $00, $3A, $10, $00, $76]);
  fCPU.ResetAddress := $0000;
  fCPU.Reset;
  AssertEquals('reset callback invoked', 1, fResetCalls);
  addr := $0000;
  fCPU.Run(addr, 100);
  AssertTrue('mapper used', fMapCalls > 0);
  AssertEquals('mapped fetch A', $42, fCPU.rA);
  AssertEquals('mapped write target', $42, fMem.GetByte($4010));
  AssertEquals('unmapped write target untouched', 0, fMem.GetByte($0010));
  AssertEquals('mapped fetch HLT PC', $000A, fCPU.rPC);

  // Without an address map the CPU keeps identity behavior.
  fCPU.AddressMap := nil;
  fMem.LoadBytes($0000, [$3E, $99, $76]);
  fCPU.Reset;
  AssertEquals('second reset callback', 2, fResetCalls);
  addr := $0000;
  fCPU.Run(addr, 100);
  AssertEquals('identity fetch A', $99, fCPU.rA);
  AssertEquals('identity HLT PC', $0002, fCPU.rPC);
end;

procedure TTestCPU808x.TestPeekReadBypassesAddressMap;
var
  addr: iSize16;
  status: RCPUStatus;
  instList: TInstructionList;
  memMap: TMemoryMap;
  inst: PInstruction;
begin
  fMapCalls := 0;
  fCPU.AddressMap := @MapMemory;
  // Physical $0000 = NOP; logical $0000 would map to physical $4000.
  fMem.LoadBytes($0000, [$00, $01, $02]);
  fMem.LoadBytes($4000, [$76, $77, $78]);
  fCPU.rPC := $0000;
  status := fCPU.Status;
  AssertEquals('peek status extra 0 physical', $00, status.extras[0]);
  AssertEquals('peek status extra 1 physical', $01, status.extras[1]);
  AssertEquals('peek status does not map', 0, fMapCalls);

  instList := TInstructionList.Create;
  memMap := TMemoryMap.Create;
  try
    addr := $0000;
    fCPU.Disassemble(addr, $0002, instList, memMap, 3);
    AssertTrue('disassemble entries', instList.Count > 0);
    inst := PInstruction(instList[0]);
    AssertEquals('peek disassemble opcode physical', $00, inst^.opcode);
    AssertEquals('peek disassemble does not map', 0, fMapCalls);
  finally
    memMap.Free;
    instList.Free;
  end;
end;

procedure TTestCPU808x.TestRunCycleCallback;
var
  addr: iSize16;
begin
  // Exercise the shared concrete-CPU Run loop (CPUClassRun_Footer.inc).
  fMem.LoadBytes($0100, [$00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00,
    $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $76]);
  fCycleCalls := 0;
  fLastCycle := 0;
  fCPU.SetCycleCallback(8, @OnCycleCallback);
  addr := $0100;
  fCPU.Run(addr, -1);
  AssertTrue('cycle callback invoked', fCycleCalls >= 4);
  AssertTrue('callback cycle positive', fLastCycle > 0);
  AssertTrue('callback cycle bounded', fLastCycle <= fCPU.Cycles);
  AssertEquals('HLT reached', $0128, addr);
end;

procedure TTestCPU808x.Test8080InstructionTiming;
var
  addr: iSize16;
  startCycles: int64;
begin
  // NOP (4), LXI D,2 (10), 2x [DCX D (5) + MOV A,D (5) + ORA E (4) + JNZ (10)], HLT (7)
  fMem.LoadBytes($0100, [$00, $11, $02, $00, $1B, $7A, $B3, $C2, $04, $01, $76]);
  addr := $0100;
  startCycles := fCPU.Cycles;
  fCPU.Run(addr, 100);
  AssertEquals('8080 instruction timing cycles', 69, fCPU.Cycles - startCycles);
  AssertEquals('8080 instruction timing PC', $010A, addr);
  AssertEquals('8080 instruction timing state', Ord(ECPUState.stop), Ord(fCPU.State));

  // CALL (17) and RET (10) are T-states, not machine cycles.
  fMem.LoadBytes($0200, [$CD, $20, $02, $76]);
  fMem.LoadBytes($0220, [$C9]);
  addr := $0200;
  fCPU.Reset;
  startCycles := fCPU.Cycles;
  fCPU.Run(addr, 100);
  AssertEquals('8080 call/ret timing cycles', 34, fCPU.Cycles - startCycles);
  AssertEquals('8080 call/ret timing PC', $0203, addr);
end;

procedure TTestCPU808x.Test8080IllegalVariants;
const
  IllegalOps: array[0..11] of iSize8 = ($08, $10, $18, $20, $28, $30, $38, $CB, $D9, $DD, $ED, $FD);
  Names: array[0..11] of string = ('NOP', 'NOP', 'NOP', 'NOP', 'NOP', 'NOP', 'NOP', 'JMP', 'RET', 'CALL', 'CALL', 'CALL');
var
  addr: iSize16;
  inst: RInstuction;
  cpuU: TCPU_8080U;
  i: integer;
begin
  cpuU := TCPU_8080U.Create;
  try
    cpuU.ReadMem := @fMem.ReadMem;
    cpuU.WriteMem := @fMem.WriteMem;
    cpuU.ReadIO := @fMem.ReadIO;
    cpuU.WriteIO := @fMem.WriteIO;
    cpuU.OnHalt := @fHalt.Handle;
    cpuU.Reset;
    for i := 0 to High(IllegalOps) do begin
      fMem.SetByte($0100, IllegalOps[i]);
      addr := $0100;
      fCPU.DecodeInst(addr, inst, False);
      AssertEquals(Format('8080 $%.2x', [IllegalOps[i]]), 'NOT_SUP', inst.def^.inst);
      addr := $0100;
      cpuU.DecodeInst(addr, inst, False);
      AssertEquals(Format('8080U $%.2x', [IllegalOps[i]]), Names[i], inst.def^.inst);
    end;
    fMem.LoadBytes($0200, [$CB, $34, $12]);
    addr := $0200;
    AssertEquals('8080U $CB run', 1, cpuU.Run(addr, 1));
    AssertEquals('8080U $CB target', $1234, addr);
    addr := $0200;
    AssertEquals('8080 $CB run', 1, fCPU.Run(addr, 1));
    AssertEquals('8080 $CB target', $1234, addr);
  finally
    cpuU.Free;
  end;
end;

procedure TTestCPU808x.Test8085IllegalVariants;
const
  IllegalOps: array[0..11] of iSize8 = ($08, $10, $18, $20, $28, $30, $38, $CB, $D9, $DD, $ED, $FD);
  Names: array[0..11] of string = ('DSUB', 'ARHL', 'RDEL', 'RIM', 'LDHI', 'SIM', 'LDSI', 'RSTV', 'SHLX', 'JNK', 'LHLX', 'JK');
var
  addr: iSize16;
  inst: RInstuction;
  cpuU: TCPU_8085U;
  i: integer;
begin
  Use8085;
  cpuU := TCPU_8085U.Create;
  try
    cpuU.ReadMem := @fMem.ReadMem;
    cpuU.WriteMem := @fMem.WriteMem;
    cpuU.ReadIO := @fMem.ReadIO;
    cpuU.WriteIO := @fMem.WriteIO;
    cpuU.OnHalt := @fHalt.Handle;
    cpuU.Reset;
    for i := 0 to High(IllegalOps) do begin
      fMem.SetByte($0100, IllegalOps[i]);
      addr := $0100;
      fCPU.DecodeInst(addr, inst, False);
      AssertEquals(Format('8085 $%.2x', [IllegalOps[i]]), 'NOT_SUP', inst.def^.inst);
      addr := $0100;
      cpuU.DecodeInst(addr, inst, False);
      AssertEquals(Format('8085U $%.2x', [IllegalOps[i]]), Names[i], inst.def^.inst);
    end;
    fMem.LoadBytes($0200, [$CB]);
    addr := $0200;
    AssertEquals('8085U $CB run', 1, cpuU.Run(addr, 1));
    addr := $0200;
    AssertEquals('8085 $CB run', 1, fCPU.Run(addr, 1));
  finally
    cpuU.Free;
  end;
end;

initialization
  RegisterTest(TTestCPU808x);

end.
