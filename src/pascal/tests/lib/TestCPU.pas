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
unit TestCPU;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  uCPU, uCPU_6502, uCPU_65C02W, uMisc, uDeviceMMU, uSupport;

type

  TTestCPU = class(TTestCase)
  private
    fCPU: TCPU_6502;
    fMem: TMemory64K;
    fTrace: TTraceCapture;
    fHook: TTestOpcodeHook;
    procedure RunAt(const addr: word; const steps: integer);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestRunUntilStop;
    procedure TestRunStepLimit;
    procedure TestDisassemble;
    procedure TestCreateTrace;
    procedure TestReplaceOpcode;
    procedure TestStepStateAndIRQStatus;
    procedure TestSoftResetVector;
  end;

implementation

procedure TTestCPU.SetUp;
begin
  inherited;
  fMem := TMemory64K.Create;
  fMem.Clear;
  fTrace := TTraceCapture.Create;
  fHook := TTestOpcodeHook.Create;
  fCPU := TCPU_65C02W.Create;
  fCPU.ReadMem := @fMem.ReadMem;
  fCPU.WriteMem := @fMem.WriteMem;
end;

procedure TTestCPU.TearDown;
begin
  FreeAndNil(fCPU);
  FreeAndNil(fHook);
  FreeAndNil(fTrace);
  FreeAndNil(fMem);
  inherited;
end;

procedure TTestCPU.RunAt(const addr: word; const steps: integer);
var
  i: integer;
begin
  fCPU.rPC := addr;
  for i := 1 to steps do begin
    fCPU.Step();
  end;
end;

procedure TTestCPU.TestRunUntilStop;
var
  addr: iSize16;
  steps: integer;
begin
  // LDA #$2A; STA $0300; STP
  fMem.LoadBytes($0200, [$A9, $2A, $8D, $00, $03, $DB]);
  addr := $0200;
  steps := fCPU.Run(addr, -1);
  AssertEquals('run steps', 3, steps);
  AssertEquals('run final PC', $0206, addr);
  AssertEquals('run stored A', $2A, fMem.GetByte($0300));
  AssertEquals('run stopped state', Ord(ECPUState.stop), Ord(fCPU.State));
  AssertEquals('run Opers', 3, fCPU.Opers);
  AssertTrue('run Cycles', fCPU.Cycles > 0);
end;

procedure TTestCPU.TestRunStepLimit;
var
  addr: iSize16;
  steps: integer;
begin
  fMem.LoadBytes($0200, [$EA, $EA, $EA, $EA]);
  addr := $0200;
  steps := fCPU.Run(addr, 2);
  AssertEquals('step limit', 2, steps);
  AssertEquals('step limit PC', $0202, addr);
  AssertEquals('step limit active', Ord(ECPUState.active), Ord(fCPU.State));
end;

procedure TTestCPU.TestDisassemble;
var
  addr: iSize16;
  instList: TInstructionList;
  memMap: TMemoryMap;
  Count: integer;
  inst: PInstruction;
  area: PMemoryArea;
begin
  // LDA #$42; STA $0300; JMP $0200
  fMem.LoadBytes($0200, [$A9, $42, $8D, $00, $03, $4C, $00, $02]);
  instList := TInstructionList.Create;
  memMap := TMemoryMap.Create;
  try
    addr := $0200;
    Count := fCPU.Disassemble(addr, $0207, instList, memMap, 3);
    AssertEquals('disasm count', 3, Count);
    AssertEquals('disasm end addr', $0208, addr);
    AssertEquals('disasm list count', 3, instList.Count);

    inst := PInstruction(instList[0]);
    AssertEquals('inst0 addr', $0200, inst^.addr);
    AssertEquals('inst0 opcode', $A9, inst^.opcode);
    AssertEquals('inst0 operand', $42, inst^.operand);
    AssertEquals('inst0 name', 'LDA', inst^.def^.inst);

    inst := PInstruction(instList[1]);
    AssertEquals('inst1 addr', $0202, inst^.addr);
    AssertEquals('inst1 opcode', $8D, inst^.opcode);
    AssertEquals('inst1 operand', $0300, inst^.operand);
    AssertEquals('inst1 name', 'STA', inst^.def^.inst);

    inst := PInstruction(instList[2]);
    AssertEquals('inst2 addr', $0205, inst^.addr);
    AssertEquals('inst2 operand', $0200, inst^.operand);
    AssertEquals('inst2 name', 'JMP', inst^.def^.inst);

    area := memMap.FindArea($0200);
    AssertNotNull('memory map code area', area);
    AssertTrue('memory map mCode', mCode in area^.usage);
    AssertEquals('memory map code len', 2, area^.len);

    // Exercise MemoryMap.Pack / AddRef as well.
    memMap.AddRef($0400, [refData], 1);
    memMap.Pack();
    AssertNotNull('memory map ref area after pack', memMap.FindArea($0400));

    while instList.Count > 0 do begin
      instList.Delete(0);
    end;
  finally
    instList.Free;
    memMap.Free;
  end;
end;

procedure TTestCPU.TestCreateTrace;
var
  s: string;
begin
  // LDA #$42
  fMem.LoadBytes($0200, [$A9, $42]);
  fCPU.OnTrace := @fTrace.Handle;
  RunAt($0200, 1);
  AssertEquals('trace callback count', 1, fTrace.Count);
  AssertNotNull('trace instr', fTrace.Last.instr);
  s := CreateTrace(fCPU.Info, fTrace.Last, @fMem.ReadMem);
  AssertEquals('trace address prefix', 1, Pos('0200:', s));
  AssertTrue('trace mnemonic', Pos('LDA', s) > 0);
  AssertTrue('trace operand', Pos('#42', s) > 0);
  AssertTrue('trace registers', Pos('A: $', s) > 0);
  AssertTrue('trace flags', Pos('Flags:', s) > 0);
end;

procedure TTestCPU.TestReplaceOpcode;
var
  oldCode: OpCodeCall;
begin
  fMem.LoadBytes($0200, [$EA]); // NOP
  oldCode := fCPU.ReplaceOpCode($EA, @fHook.Execute);
  AssertTrue('old opcode handler', Assigned(oldCode));
  RunAt($0200, 1);
  AssertEquals('hook called', 1, fHook.Count);
  AssertEquals('PC advanced', $0201, fCPU.rPC);

  fCPU.ReplaceOpCode($EA, oldCode);
  RunAt($0201, 1);
  AssertEquals('hook not called after restore', 1, fHook.Count);
end;

procedure TTestCPU.TestStepStateAndIRQStatus;
var
  status: RCPUStatus;
begin
  fMem.LoadBytes($0200, [$EA]); // NOP
  fCPU.State := wait;
  fCPU.rPC := $0200;
  fCPU.Step();
  AssertEquals('wait state preserves PC', $0200, fCPU.rPC);
  AssertEquals('wait state preserved', Ord(ECPUState.wait), Ord(fCPU.State));

  fCPU.State := active;
  fCPU.IRQAllowed := True;
  fCPU.IRQ[2] := True;
  status := fCPU.Status;
  AssertTrue('status interrupt enabled', status.IntEnabled);
  AssertTrue('status IRQ pending', status.irqs[2].active);
end;

procedure TTestCPU.TestSoftResetVector;
begin
  fMem.SetByte($FFFC, $00);
  fMem.SetByte($FFFD, $05);
  fCPU.rPC := $0200;
  fCPU.SoftReset;
  AssertEquals('soft reset PC', $0500, fCPU.rPC);
  AssertEquals('soft reset SP', $FD, fCPU.Status.regs[3]);
  AssertEquals('soft reset pushed PCH', $02, fMem.GetByte($0100));
  AssertEquals('soft reset pushed PCL', $00, fMem.GetByte($01FF));
end;

initialization
  RegisterTest(TTestCPU);

end.
