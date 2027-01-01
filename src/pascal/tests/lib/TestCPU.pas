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
{$INLINE ON}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  uCPU, uCPU_6502, uCPU_65C02, uMisc, uDeviceMMU, uSupport;

type

  TTestCPU = class(TTestCase)
  private
    fCPU: TCPU_6502;
    fMem: TMemory64K;
    fTrace: TTraceCapture;
    procedure RunAt(const addr: word; const steps: integer);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestRunUntilStop;
    procedure TestRunStepLimit;
    procedure TestRunCycleLimit;
    procedure TestRunYieldCallback;
    procedure TestDisassemble;
    procedure TestCreateTrace;
    procedure TestWaitStateAndIRQStatus;
    procedure TestSoftResetVector;
    procedure TestRunBreakPoint;
    procedure TestSortedBreakPoints;
    procedure TestDuplicateBreakPointsBlocked;
    procedure TestRunCodeHookContinue;
    procedure TestRunCodeHookStop;
    procedure TestRunDebugCodeHook;
    procedure TestSortedCodeHooks;
    procedure TestManyCodeHooks;
    procedure TestDuplicateCodeHooksBlocked;
  end;

implementation

type
  TTestBreakPointHook = class
  public
    Hits: integer;
    Stop: boolean;
    function Hit(): boolean;
  end;

  TTestCodeHook = class
  public
    Hits: integer;
    NewOpcode: iSize8;
    Continue: boolean;
    function Hit(var opcode: iSize8): boolean;
  end;

  TTestYieldHook = class
  public
    Calls: integer;
    StopAfter: integer;
    function Yield: boolean;
  end;

function TTestBreakPointHook.Hit(): boolean;
begin
  Inc(Hits);
  Result := Stop;
end;

function TTestCodeHook.Hit(var opcode: iSize8): boolean;
begin
  Inc(Hits);
  opcode := NewOpcode;
  Result := Continue;
end;

function TTestYieldHook.Yield: boolean;
begin
  Inc(Calls);
  Result := Calls < StopAfter;
end;

procedure TTestCPU.SetUp;
begin
  inherited;
  fMem := TMemory64K.Create;
  fMem.Clear;
  fTrace := TTraceCapture.Create;
  fCPU := TCPU_65C02.Create;
  fCPU.ReadMem := @fMem.ReadMem;
  fCPU.WriteMem := @fMem.WriteMem;
end;

procedure TTestCPU.TearDown;
begin
  FreeAndNil(fCPU);
  FreeAndNil(fTrace);
  FreeAndNil(fMem);
  inherited;
end;

procedure TTestCPU.RunAt(const addr: word; const steps: integer);
var
  curAddr: iSize16;
begin
  curAddr := addr;
  fCPU.Run(curAddr, steps);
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

procedure TTestCPU.TestRunYieldCallback;
var
  addr: iSize16;
  steps, i: integer;
  hook: TTestYieldHook;
  Data: array of byte;
begin
  SetLength(Data, 1024);
  for i := 0 to High(Data) do begin
    Data[i] := $EA; // NOP
  end;
  fMem.LoadBytes($0200, Data);
  hook := TTestYieldHook.Create;
  try
    hook.Calls := 0;
    hook.StopAfter := 1;
    fCPU.OnYield := @hook.Yield;
    addr := $0200;
    steps := fCPU.Run(addr, -1);
    AssertEquals('yield callback calls', 1, hook.Calls);
    AssertEquals('yield callback steps', 512, steps);
    AssertEquals('yield callback PC', $0400, addr);
  finally
    fCPU.OnYield := nil;
    hook.Free;
  end;
end;

procedure TTestCPU.TestRunCycleLimit;
var
  addr: iSize16;
  steps: integer;
  startCycles: int64;
begin
  fMem.LoadBytes($0200, [$EA, $EA, $EA, $EA, $EA, $EA, $EA, $EA]);
  addr := $0200;
  startCycles := fCPU.Cycles;
  steps := fCPU.Run(addr, -1, 5);
  AssertEquals('cycle limit steps', 3, steps);
  AssertEquals('cycle limit cycles', startCycles + 6, fCPU.Cycles);
  AssertEquals('cycle limit PC', $0203, addr);
  AssertEquals('cycle limit active', Ord(ECPUState.active), Ord(fCPU.State));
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
    AssertTrue('memory map entry refCode', refCode in area^.usage);
    AssertEquals('memory map code len', 2, area^.len);
    area := memMap.FindArea($0202);
    AssertNotNull('memory map second code area', area);
    AssertTrue('memory map second mCode', mCode in area^.usage);
    AssertEquals('memory map second code len', 3, area^.len);
    area := memMap.FindArea($0205);
    AssertNotNull('memory map third code area', area);
    AssertTrue('memory map third mCode', mCode in area^.usage);
    AssertEquals('memory map third code len', 3, area^.len);
    area := memMap.FindArea($0300);
    AssertNotNull('memory map data ref area', area);
    AssertTrue('memory map data refData', refData in area^.usage);
    AssertTrue('memory map data mData', mData in area^.usage);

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
  addr: iSize16;
begin
  // LDA #$42
  fMem.LoadBytes($0200, [$A9, $42]);
  addr := $0200;
  fCPU.RunDebug(addr, 1, @fTrace.Handle);
  AssertEquals('trace callback count', 1, fTrace.Count);
  AssertNotNull('trace instr', fTrace.Last.instr);
  s := CreateTrace(fCPU.Info, fTrace.Last, @fMem.ReadMem);
  AssertEquals('trace address prefix', 1, Pos('0200:', s));
  AssertTrue('trace mnemonic', Pos('LDA', s) > 0);
  AssertTrue('trace operand', Pos('#42', s) > 0);
  AssertTrue('trace registers', Pos('A: $', s) > 0);
  AssertTrue('trace flags', Pos('Flags:', s) > 0);
end;

procedure TTestCPU.TestWaitStateAndIRQStatus;
var
  status: RCPUStatus;
  addr: iSize16;
begin
  fMem.LoadBytes($0200, [$CB, $EA]); // WAI; NOP
  addr := $0200;
  fCPU.Run(addr, 2);
  AssertEquals('wait state preserves PC', $0201, addr);
  AssertEquals('wait state preserved', Ord(ECPUState.wait), Ord(fCPU.State));

  fCPU.State := active;
  fCPU.IRQAllowed := True;
  fCPU.IRQ[2] := True;
  status := fCPU.Status;
  AssertTrue('status interrupt enabled', status.IntEnabled);
  AssertTrue('status IRQ pending', status.irqs_active.active[2]);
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

procedure TTestCPU.TestRunBreakPoint;
var
  addr: iSize16;
  steps: integer;
  hook: TTestBreakPointHook;
begin
  // NOP; NOP; NOP
  fMem.LoadBytes($0200, [$EA, $EA, $EA]);
  hook := TTestBreakPointHook.Create;
  try
    hook.Stop := True;
    fCPU.AddBreakPoint($0201, @hook.Hit);
    addr := $0200;
    steps := fCPU.Run(addr, 10);
    AssertEquals('breakpoint hits', 1, hook.Hits);
    AssertEquals('breakpoint steps', 2, steps);
    AssertEquals('breakpoint stops at address', $0201, addr);
  finally
    fCPU.ClearBreakPoints();
    hook.Free;
  end;
end;

procedure TTestCPU.TestSortedBreakPoints;
var
  addr: iSize16;
  steps: integer;
  highHook, lowHook: TTestBreakPointHook;
begin
  // NOP; NOP; NOP; NOP
  fMem.LoadBytes($0200, [$EA, $EA, $EA, $EA]);
  highHook := TTestBreakPointHook.Create;
  lowHook := TTestBreakPointHook.Create;
  try
    highHook.Stop := True;
    lowHook.Stop := False;
    // Add out of order to verify the sorted list lookup.
    fCPU.AddBreakPoint($0203, @highHook.Hit);
    fCPU.AddBreakPoint($0201, @lowHook.Hit);
    addr := $0200;
    steps := fCPU.Run(addr, 10);
    AssertEquals('sorted breakpoint high hits', 1, highHook.Hits);
    AssertEquals('sorted breakpoint low hits', 1, lowHook.Hits);
    AssertEquals('sorted breakpoint steps', 4, steps);
    AssertEquals('sorted breakpoint PC', $0203, addr);
  finally
    fCPU.ClearBreakPoints();
    highHook.Free;
    lowHook.Free;
  end;
end;

procedure TTestCPU.TestDuplicateBreakPointsBlocked;
var
  First: TBreakPoint;
  second: TBreakPoint;
  firstHook, secondHook: TTestBreakPointHook;
  addr: iSize16;
  steps: integer;
begin
  // NOP; NOP
  fMem.LoadBytes($0200, [$EA, $EA]);
  firstHook := TTestBreakPointHook.Create;
  secondHook := TTestBreakPointHook.Create;
  try
    firstHook.Stop := True;
    secondHook.Stop := True;
    First := fCPU.AddBreakPoint($0201, @firstHook.Hit);
    second := fCPU.AddBreakPoint($0201, @secondHook.Hit);
    AssertNotNull('first breakpoint added', First);
    AssertNull('duplicate breakpoint blocked', second);
    addr := $0200;
    steps := fCPU.Run(addr, 10);
    AssertEquals('duplicate breakpoint first hit', 1, firstHook.Hits);
    AssertEquals('duplicate breakpoint second ignored', 0, secondHook.Hits);
    AssertEquals('duplicate breakpoint steps', 2, steps);
    AssertEquals('duplicate breakpoint PC', $0201, addr);
  finally
    fCPU.ClearBreakPoints();
    firstHook.Free;
    secondHook.Free;
  end;
end;

procedure TTestCPU.TestRunCodeHookContinue;
var
  addr: iSize16;
  steps: integer;
  hook: TTestCodeHook;
begin
  // NOP; NOP
  fMem.LoadBytes($0200, [$EA, $EA]);
  hook := TTestCodeHook.Create;
  try
    hook.NewOpcode := $DB; // Replace NOP with STP
    hook.Continue := True;
    fCPU.AddCodeHook($0200, @hook.Hit);
    addr := $0200;
    steps := fCPU.Run(addr, 10);
    AssertEquals('codehook hits', 1, hook.Hits);
    AssertEquals('codehook continue steps', 1, steps);
    AssertEquals('codehook continue PC', $0201, addr);
    AssertEquals('codehook continue stop state', Ord(ECPUState.stop), Ord(fCPU.State));

    fCPU.ClearCodeHooks();
    addr := $0200;
    steps := fCPU.Run(addr, 1);
    AssertEquals('codehook cleared hits', 1, hook.Hits);
    AssertEquals('codehook cleared steps', 1, steps);
    AssertEquals('codehook cleared PC', $0201, addr);
  finally
    fCPU.ClearCodeHooks();
    hook.Free;
  end;
end;

procedure TTestCPU.TestRunCodeHookStop;
var
  addr: iSize16;
  steps: integer;
  hook: TTestCodeHook;
begin
  // NOP; NOP
  fMem.LoadBytes($0200, [$EA, $EA]);
  hook := TTestCodeHook.Create;
  try
    hook.NewOpcode := $DB; // Modified opcode must not execute when stopped
    hook.Continue := False;
    fCPU.AddCodeHook($0200, @hook.Hit);
    addr := $0200;
    steps := fCPU.Run(addr, 10);
    AssertEquals('codehook stop hits', 1, hook.Hits);
    AssertEquals('codehook stop steps', 1, steps);
    AssertEquals('codehook stop PC', $0200, addr);
    AssertEquals('codehook stop state', Ord(ECPUState.active), Ord(fCPU.State));
  finally
    fCPU.ClearCodeHooks();
    hook.Free;
  end;
end;

procedure TTestCPU.TestRunDebugCodeHook;
var
  addr: iSize16;
  steps: integer;
  hook: TTestCodeHook;
begin
  // NOP; NOP
  fMem.LoadBytes($0200, [$EA, $EA]);
  hook := TTestCodeHook.Create;
  try
    hook.NewOpcode := $DB; // Replace NOP with STP
    hook.Continue := True;
    fCPU.AddCodeHook($0200, @hook.Hit);
    addr := $0200;
    steps := fCPU.RunDebug(addr, 10);
    AssertEquals('runDebug codehook hits', 1, hook.Hits);
    AssertEquals('runDebug codehook steps', 1, steps);
    AssertEquals('runDebug codehook PC', $0201, addr);
    AssertEquals('runDebug codehook stop state', Ord(ECPUState.stop), Ord(fCPU.State));
  finally
    fCPU.ClearCodeHooks();
    hook.Free;
  end;
end;

procedure TTestCPU.TestSortedCodeHooks;
var
  addr: iSize16;
  steps: integer;
  highHook, lowHook: TTestCodeHook;
begin
  // NOP; NOP; NOP
  fMem.LoadBytes($0200, [$EA, $EA, $EA]);
  highHook := TTestCodeHook.Create;
  lowHook := TTestCodeHook.Create;
  try
    highHook.NewOpcode := $EA;
    highHook.Continue := False;
    lowHook.NewOpcode := $EA;
    lowHook.Continue := True;
    // Add out of order to verify the sorted list lookup.
    fCPU.AddCodeHook($0201, @highHook.Hit);
    fCPU.AddCodeHook($0200, @lowHook.Hit);
    addr := $0200;
    steps := fCPU.Run(addr, 10);
    AssertEquals('sorted codehook low hits', 1, lowHook.Hits);
    AssertEquals('sorted codehook high hits', 1, highHook.Hits);
    AssertEquals('sorted codehook steps', 2, steps);
    AssertEquals('sorted codehook PC', $0201, addr);
  finally
    fCPU.ClearCodeHooks();
    highHook.Free;
    lowHook.Free;
  end;
end;

procedure TTestCPU.TestManyCodeHooks;
var
  addr: iSize16;
  steps, i: integer;
  hooks: array[0..4] of TTestCodeHook;
begin
  // Five NOPs exercise sorted insertion and binary-search lookup.
  fMem.LoadBytes($0200, [$EA, $EA, $EA, $EA, $EA]);
  for i := 0 to High(hooks) do begin
    hooks[i] := TTestCodeHook.Create;
    hooks[i].NewOpcode := $EA;
    hooks[i].Continue := True;
  end;
  hooks[High(hooks)].Continue := False;
  try
    for i := High(hooks) downto 0 do begin
      fCPU.AddCodeHook($0200 + i, @hooks[i].Hit);
    end;
    addr := $0200;
    steps := fCPU.Run(addr, 10);
    AssertEquals('many codehooks steps', 5, steps);
    AssertEquals('many codehooks PC', $0204, addr);
    for i := 0 to High(hooks) do begin
      AssertEquals('many codehooks hits ' + IntToStr(i), 1, hooks[i].Hits);
    end;
  finally
    fCPU.ClearCodeHooks();
    for i := 0 to High(hooks) do begin
      hooks[i].Free;
    end;
  end;
end;

procedure TTestCPU.TestDuplicateCodeHooksBlocked;
var
  First: TCodeHook;
  second: TCodeHook;
  firstHook, secondHook: TTestCodeHook;
  addr: iSize16;
  steps: integer;
begin
  // NOP
  fMem.LoadBytes($0200, [$EA]);
  firstHook := TTestCodeHook.Create;
  secondHook := TTestCodeHook.Create;
  try
    firstHook.NewOpcode := $EA;
    firstHook.Continue := True;
    secondHook.NewOpcode := $EA;
    secondHook.Continue := True;
    First := fCPU.AddCodeHook($0200, @firstHook.Hit);
    second := fCPU.AddCodeHook($0200, @secondHook.Hit);
    AssertNotNull('first codehook added', First);
    AssertNull('duplicate codehook blocked', second);
    addr := $0200;
    steps := fCPU.Run(addr, 1);
    AssertEquals('duplicate codehook first hit', 1, firstHook.Hits);
    AssertEquals('duplicate codehook second ignored', 0, secondHook.Hits);
    AssertEquals('duplicate codehook steps', 1, steps);
    AssertEquals('duplicate codehook PC', $0201, addr);
  finally
    fCPU.ClearCodeHooks();
    firstHook.Free;
    secondHook.Free;
  end;
end;

initialization
  RegisterTest(TTestCPU);

end.
