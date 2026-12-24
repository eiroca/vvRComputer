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
unit TestEmuCPM;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  uCPU, uCPU_8080, uEmuCPM, uMisc, uDeviceMMU, uSupport;

type
  TTestEmuCPM = class(TTestCase)
  private
    fMem: TMemory64K;
    fCPU: TCPU_8080;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestStringTerminalOutput;
    procedure TestStringTerminalCursorAndScreenWidth;
    procedure TestToolkitCPMConsoleCalls;
    procedure TestToolkitCPMResetHook;
  end;

implementation

procedure TTestEmuCPM.SetUp;
begin
  inherited;
  fMem := TMemory64K.Create;
  fMem.Clear;
  fCPU := TCPU_8080.Create;
  fCPU.ReadMem := @fMem.ReadMem;
  fCPU.WriteMem := @fMem.WriteMem;
end;

procedure TTestEmuCPM.TearDown;
begin
  FreeAndNil(fCPU);
  FreeAndNil(fMem);
  inherited;
end;

procedure TTestEmuCPM.TestStringTerminalOutput;
var
  term: TStringTerminal;
begin
  term := TStringTerminal.Create(nil);
  try
    term.tabSize := 8;
    AssertEquals('initial curX', 1, term.curX);
    AssertEquals('initial curY', 1, term.curY);
    AssertTrue('initial screen change', term.screenChange);

    term.WriteChar(Ord('A'));
    AssertEquals('A line', 'A', term.screen[0]);
    AssertEquals('curX after A', 2, term.curX);

    term.WriteChar(Ord('B'));
    AssertEquals('AB line', 'AB', term.screen[0]);
    AssertEquals('curX after B', 3, term.curX);

    term.WriteChar(13); // CR
    AssertEquals('CR curX', 1, term.curX);
    term.WriteChar(10); // LF
    AssertEquals('LF curY', 2, term.curY);
    term.WriteChar(Ord('C'));
    AssertEquals('line count', 2, term.screen.Count);
    AssertEquals('CR/LF line', 'C', term.screen[1]);

    term.ClearScreen;
    AssertEquals('clear count', 0, term.screen.Count);
    AssertEquals('clear curX', 1, term.curX);
    AssertEquals('clear curY', 1, term.curY);

    term.WriteChar(Ord('X'));
    term.WriteChar(9); // TAB
    term.WriteChar(Ord('Y'));
    AssertEquals('tab line', 'X      Y', term.screen[0]);
    AssertEquals('tab curX', 9, term.curX);

    term.WriteChar(12); // FF clears screen
    AssertEquals('form feed clears', 0, term.screen.Count);
  finally
    term.Free;
  end;
end;

procedure TTestEmuCPM.TestStringTerminalCursorAndScreenWidth;
var
  term: TStringTerminal;
begin
  term := TStringTerminal.Create(nil);
  try
    term.ScreenWidth := 4;
    term.WriteChar(Ord('A'));
    term.WriteChar(Ord('B'));
    term.WriteChar(Ord('C'));
    term.WriteChar(Ord('D'));
    AssertEquals('wrapped line', 'ABCD', term.screen[0]);
    AssertEquals('wrap curX', 1, term.curX);
    AssertEquals('wrap curY', 2, term.curY);
  finally
    term.Free;
  end;
end;

procedure TTestEmuCPM.TestToolkitCPMConsoleCalls;
var
  term: TStringTerminal;
  toolkit: TToolkitCPM;
  addr: iSize16;
begin
  term := TStringTerminal.Create(nil);
  toolkit := TToolkitCPM.Create(fCPU, term);
  try
    // MVI C,2; MVI E,'A'; MVI D,0; CALL $0005; MVI C,9; LXI D,$0200;
    // CALL $0005; HLT
    fMem.LoadBytes($0100, [$0E, $02, $1E, Ord('A'), $16, $00, $CD, $05, $00, $0E, $09, $11, $00, $02, $CD, $05, $00, $76]);
    // Message: CR LF 'H' 'i' '$'
    fMem.LoadBytes($0200, [13, 10, Ord('H'), Ord('i'), Ord('$')]);
    addr := $0100;
    fCPU.Run(addr, 100);
    AssertEquals('CPM stopped at HLT', Ord(ECPUState.stop), Ord(fCPU.State));
    AssertEquals('CPM step PC', $0111, addr);
    AssertEquals('CPM screen lines', 2, term.screen.Count);
    AssertEquals('CPM direct output line', 'A', term.screen[0]);
    AssertEquals('CPM string output line', 'Hi', term.screen[1]);
  finally
    // toolkit owns the ITerminal reference; TStringTerminal is freed on release.
    toolkit.Free;
  end;
end;

procedure TTestEmuCPM.TestToolkitCPMResetHook;
var
  term: TStringTerminal;
  toolkit: TToolkitCPM;
  addr: iSize16;
begin
  term := TStringTerminal.Create(nil);
  toolkit := TToolkitCPM.Create(fCPU, term);
  try
    // JMP $0000; the reset hook turns the byte at $0000 into HLT.
    fMem.LoadBytes($0100, [$C3, $00, $00]);
    addr := $0100;
    fCPU.Run(addr, 10);
    AssertEquals('CPM reset hook stops', Ord(ECPUState.stop), Ord(fCPU.State));
    AssertEquals('CPM reset hook PC', $0000, addr);
  finally
    toolkit.Free;
  end;
end;

initialization
  RegisterTest(TTestEmuCPM);

end.
