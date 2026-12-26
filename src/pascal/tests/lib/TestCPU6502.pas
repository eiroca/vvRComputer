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
unit TestCPU6502;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  uCPU, uCPU_6502, uCPU_6502U, uCPU_65C02, uCPU_65C02R, uMisc, uDeviceMMU, uSupport;

type
  TTestCPU6502 = class(TTestCase)
  private
    fCPU: TCPU_6502;
    fMem: TMemory64K;
    fTrace: TTraceCapture;
    procedure UseCPU(mode: E65xxFamily);
    procedure RunAt(const addr: word; const steps: integer);
    procedure ClobberStack;
    function Reg(const i: integer): integer;
    function Flag(const i: integer): boolean;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestUpdateCPUInfo;
    procedure TestResetState;
    procedure TestResetAddress;
    procedure TestAdcBinaryFlags;
    procedure TestAdcDecimal;
    procedure TestSbcBinaryFlags;
    procedure TestSbcDecimal;
    procedure TestLsrFlags;
    procedure TestClvPreservesZeroFlag;
    procedure TestTxsPreservesFlags;
    procedure TestBitAbsoluteFlags;
    procedure TestBitImmediateOnlyAffectsZero;
    procedure TestOraZeroPageIndirectIndexedY;
    procedure TestZeroPageIndirectPointerWrap;
    procedure TestJsrRts;
    procedure TestBrkRti;
    procedure TestTraceInstructionPointerStable;
    procedure TestW65C02WaiAndStp;
  end;

implementation

procedure TTestCPU6502.SetUp;
begin
  inherited;
  fMem := TMemory64K.Create;
  fMem.Clear;
  fTrace := TTraceCapture.Create;
  UseCPU(B6502);
end;

procedure TTestCPU6502.TearDown;
begin
  FreeAndNil(fCPU);
  FreeAndNil(fTrace);
  FreeAndNil(fMem);
  inherited;
end;

procedure TTestCPU6502.UseCPU(mode: E65xxFamily);
begin
  FreeAndNil(fCPU);
  case mode of
    B6502: begin
      fCPU := TCPU_6502.Create;
    end;
    U6502: begin
      fCPU := TCPU_6502U.Create;
    end;
    W65C02: begin
      fCPU := TCPU_65C02.Create;
    end;
    R65C02: begin
      fCPU := TCPU_65C02R.Create;
    end;
  end;
  fCPU.ReadMem := @fMem.ReadMem;
  fCPU.WriteMem := @fMem.WriteMem;
end;

procedure TTestCPU6502.RunAt(const addr: word; const steps: integer);
var
  curAddr: iSize16;
begin
  curAddr := addr;
  fCPU.Run(curAddr, steps);
end;

procedure TTestCPU6502.ClobberStack;
var
  buf: array[0..2047] of byte;
begin
  FillChar(buf, SizeOf(buf), $A5);
end;

function TTestCPU6502.Reg(const i: integer): integer;
begin
  Result := fCPU.Status.regs[i];
end;

function TTestCPU6502.Flag(const i: integer): boolean;
begin
  Result := fCPU.Status.flags[i];
end;

procedure TTestCPU6502.TestUpdateCPUInfo;
begin
  AssertEquals('PC register index', 4, fCPU.Info.PCreg);
  AssertEquals('register count', 5, fCPU.Info.numRegs);
  AssertEquals('PC register name', 'PC', fCPU.Info.regsName[4]);
  AssertEquals('flag count', 8, fCPU.Info.numFlags);
end;

procedure TTestCPU6502.TestResetState;
begin
  fCPU.Reset;
  AssertEquals('A', 0, Reg(0));
  AssertEquals('X', 0, Reg(1));
  AssertEquals('Y', 0, Reg(2));
  AssertEquals('S', 0, Reg(3));
  AssertEquals('PC', 0, Reg(4));
  AssertFalse('C', Flag(Flag_C));
  AssertTrue('Z', Flag(Flag_Z));
  AssertTrue('I', Flag(Flag_I));
  AssertFalse('D', Flag(Flag_D));
  AssertTrue('B', Flag(Flag_B));
  AssertTrue('U', Flag(Flag_U));
  AssertFalse('V', Flag(Flag_V));
  AssertFalse('N', Flag(Flag_N));
end;

procedure TTestCPU6502.TestResetAddress;
begin
  fCPU.ResetAddress := $C000;
  fCPU.Reset;
  AssertEquals('custom reset PC', $C000, Reg(4));
  fCPU.ResetAddress := $0000;
  fCPU.Reset;
  AssertEquals('default reset PC', 0, Reg(4));
end;

procedure TTestCPU6502.TestAdcBinaryFlags;
begin
  // 0x50 + 0x50 = 0xA0: V=1, N=1, C=0, Z=0
  fMem.LoadBytes($0200, [$18, $A9, $50, $69, $50]);
  RunAt($0200, 3);
  AssertEquals('50+50 A', $A0, Reg(0));
  AssertTrue('50+50 V', Flag(Flag_V));
  AssertTrue('50+50 N', Flag(Flag_N));
  AssertFalse('50+50 C', Flag(Flag_C));
  AssertFalse('50+50 Z', Flag(Flag_Z));

  // 0xFF + 0x01 = 0x00: C=1, Z=1, N=0, V=0
  fCPU.Reset;
  fMem.LoadBytes($0210, [$18, $A9, $FF, $69, $01]);
  RunAt($0210, 3);
  AssertEquals('FF+01 A', $00, Reg(0));
  AssertTrue('FF+01 C', Flag(Flag_C));
  AssertTrue('FF+01 Z', Flag(Flag_Z));
  AssertFalse('FF+01 N', Flag(Flag_N));
  AssertFalse('FF+01 V', Flag(Flag_V));

  // 0x7F + 0x01 + carry = 0x81: V=1, N=1, C=0, Z=0
  fCPU.Reset;
  fMem.LoadBytes($0220, [$38, $A9, $7F, $69, $01]);
  RunAt($0220, 3);
  AssertEquals('7F+01+C A', $81, Reg(0));
  AssertTrue('7F+01+C V', Flag(Flag_V));
  AssertTrue('7F+01+C N', Flag(Flag_N));
  AssertFalse('7F+01+C C', Flag(Flag_C));
  AssertFalse('7F+01+C Z', Flag(Flag_Z));
end;

procedure TTestCPU6502.TestAdcDecimal;
begin
  // BCD 0x45 + 0x45 = 0x90, no carry
  fMem.LoadBytes($0200, [$F8, $18, $A9, $45, $69, $45]);
  RunAt($0200, 4);
  AssertEquals('BCD 45+45 A', $90, Reg(0));
  AssertFalse('BCD 45+45 C', Flag(Flag_C));

  // BCD 0x99 + 0x01 = 0x00, carry=1, zero=1
  fCPU.Reset;
  fMem.LoadBytes($0210, [$F8, $18, $A9, $99, $69, $01]);
  RunAt($0210, 4);
  AssertEquals('BCD 99+01 A', $00, Reg(0));
  AssertTrue('BCD 99+01 C', Flag(Flag_C));
  AssertTrue('BCD 99+01 Z', Flag(Flag_Z));

  // BCD 0x50 + 0x50 = 0x00, carry=1
  fCPU.Reset;
  fMem.LoadBytes($0220, [$F8, $18, $A9, $50, $69, $50]);
  RunAt($0220, 4);
  AssertEquals('BCD 50+50 A', $00, Reg(0));
  AssertTrue('BCD 50+50 C', Flag(Flag_C));
  AssertTrue('BCD 50+50 Z', Flag(Flag_Z));
  AssertFalse('BCD 50+50 N', Flag(Flag_N));
end;

procedure TTestCPU6502.TestSbcBinaryFlags;
begin
  // 0x50 - 0x10 = 0x40, carry=1 (no borrow)
  fMem.LoadBytes($0200, [$38, $A9, $50, $E9, $10]);
  RunAt($0200, 3);
  AssertEquals('50-10 A', $40, Reg(0));
  AssertTrue('50-10 C', Flag(Flag_C));

  // 0x00 - 0x01 = 0xFF, carry=0 (borrow), N=1, V=0
  fCPU.Reset;
  fMem.LoadBytes($0210, [$38, $A9, $00, $E9, $01]);
  RunAt($0210, 3);
  AssertEquals('00-01 A', $FF, Reg(0));
  AssertFalse('00-01 C', Flag(Flag_C));
  AssertTrue('00-01 N', Flag(Flag_N));
  AssertFalse('00-01 V', Flag(Flag_V));

  // 0x80 - 0x01 = 0x7F, V=1
  fCPU.Reset;
  fMem.LoadBytes($0220, [$38, $A9, $80, $E9, $01]);
  RunAt($0220, 3);
  AssertEquals('80-01 A', $7F, Reg(0));
  AssertTrue('80-01 C', Flag(Flag_C));
  AssertTrue('80-01 V', Flag(Flag_V));

  // 0x7F - 0xFF = 0x80, V=1, borrow=1
  fCPU.Reset;
  fMem.LoadBytes($0230, [$38, $A9, $7F, $E9, $FF]);
  RunAt($0230, 3);
  AssertEquals('7F-FF A', $80, Reg(0));
  AssertFalse('7F-FF C', Flag(Flag_C));
  AssertTrue('7F-FF V', Flag(Flag_V));
  AssertTrue('7F-FF N', Flag(Flag_N));
end;

procedure TTestCPU6502.TestSbcDecimal;
begin
  // BCD 0x00 - 0x01 = 0x99, borrow
  fMem.LoadBytes($0200, [$F8, $38, $A9, $00, $E9, $01]);
  RunAt($0200, 4);
  AssertEquals('BCD 00-01 A', $99, Reg(0));
  AssertFalse('BCD 00-01 C', Flag(Flag_C));

  // BCD 0x50 - 0x25 = 0x25, no borrow
  fCPU.Reset;
  fMem.LoadBytes($0210, [$F8, $38, $A9, $50, $E9, $25]);
  RunAt($0210, 4);
  AssertEquals('BCD 50-25 A', $25, Reg(0));
  AssertTrue('BCD 50-25 C', Flag(Flag_C));

  // BCD 0x45 - 0x45 = 0x00, Z=1
  fCPU.Reset;
  fMem.LoadBytes($0220, [$F8, $38, $A9, $45, $E9, $45]);
  RunAt($0220, 4);
  AssertEquals('BCD 45-45 A', $00, Reg(0));
  AssertTrue('BCD 45-45 Z', Flag(Flag_Z));
  AssertTrue('BCD 45-45 C', Flag(Flag_C));
end;

procedure TTestCPU6502.TestLsrFlags;
begin
  // 0x80 >> 1 = 0x40, C=0, N=0, Z=0
  fMem.LoadBytes($0200, [$18, $A9, $80, $4A]);
  RunAt($0200, 3);
  AssertEquals('LSR 80 A', $40, Reg(0));
  AssertFalse('LSR 80 C', Flag(Flag_C));
  AssertFalse('LSR 80 N', Flag(Flag_N));
  AssertFalse('LSR 80 Z', Flag(Flag_Z));

  // 0x01 >> 1 = 0x00, C=1, N=0, Z=1
  fCPU.Reset;
  fMem.LoadBytes($0210, [$18, $A9, $01, $4A]);
  RunAt($0210, 3);
  AssertEquals('LSR 01 A', $00, Reg(0));
  AssertTrue('LSR 01 C', Flag(Flag_C));
  AssertFalse('LSR 01 N', Flag(Flag_N));
  AssertTrue('LSR 01 Z', Flag(Flag_Z));

  // 0x00 >> 1 = 0x00, C=0, N=0, Z=1
  fCPU.Reset;
  fMem.LoadBytes($0220, [$18, $A9, $00, $4A]);
  RunAt($0220, 3);
  AssertEquals('LSR 00 A', $00, Reg(0));
  AssertFalse('LSR 00 C', Flag(Flag_C));
  AssertFalse('LSR 00 N', Flag(Flag_N));
  AssertTrue('LSR 00 Z', Flag(Flag_Z));
end;

procedure TTestCPU6502.TestClvPreservesZeroFlag;
begin
  // BIT sets N=V=1 and Z=1 (A & $C0 = 0), then CLV must only clear V.
  fMem.SetByte($10, $C0);
  fMem.LoadBytes($0200, [$A9, $00, $24, $10, $B8]);
  RunAt($0200, 2);
  AssertTrue('pre CLV V', Flag(Flag_V));
  AssertTrue('pre CLV N', Flag(Flag_N));
  AssertTrue('pre CLV Z', Flag(Flag_Z));

  RunAt($0204, 1);
  AssertFalse('CLV V', Flag(Flag_V));
  AssertTrue('CLV preserves N', Flag(Flag_N));
  AssertTrue('CLV preserves Z', Flag(Flag_Z));
end;

procedure TTestCPU6502.TestTxsPreservesFlags;
begin
  // LDX #$80 sets N, LDA #0 clears N and sets Z; TXS must not alter flags.
  fMem.LoadBytes($0200, [$A2, $80, $A9, $00, $9A]);
  RunAt($0200, 2);
  AssertFalse('pre TXS N', Flag(Flag_N));
  AssertTrue('pre TXS Z', Flag(Flag_Z));

  RunAt($0204, 1);
  AssertEquals('TXS S', $80, Reg(3));
  AssertFalse('TXS preserves N', Flag(Flag_N));
  AssertTrue('TXS preserves Z', Flag(Flag_Z));
end;

procedure TTestCPU6502.TestBitAbsoluteFlags;
begin
  // A=0; BIT $10 with mem[$10]=$C0 => Z=1 (A&M=0), N=1 (bit7), V=1 (bit6)
  fMem.SetByte($10, $C0);
  fMem.LoadBytes($0200, [$A9, $00, $24, $10]);
  RunAt($0200, 2);
  AssertTrue('BIT abs Z', Flag(Flag_Z));
  AssertTrue('BIT abs N', Flag(Flag_N));
  AssertTrue('BIT abs V', Flag(Flag_V));
end;

procedure TTestCPU6502.TestBitImmediateOnlyAffectsZero;
begin
  UseCPU(W65C02);
  // ADC 50+50 => A=A0, N=1, V=1, Z=0
  fMem.LoadBytes($0200, [$18, $A9, $50, $69, $50, $89, $01, $89, $A0]);
  RunAt($0200, 3);
  AssertEquals('pre BIT imm A', $A0, Reg(0));
  AssertTrue('pre BIT imm N', Flag(Flag_N));
  AssertTrue('pre BIT imm V', Flag(Flag_V));

  // BIT #$01: A & 1 = 0 => Z=1, N/V remain set
  RunAt($0205, 1);
  AssertTrue('BIT imm Z', Flag(Flag_Z));
  AssertTrue('BIT imm preserves N', Flag(Flag_N));
  AssertTrue('BIT imm preserves V', Flag(Flag_V));

  // BIT #$A0: A & $A0 != 0 => Z=0, N/V remain set
  RunAt($0207, 1);
  AssertFalse('BIT imm nonzero Z', Flag(Flag_Z));
  AssertTrue('BIT imm nonzero preserves N', Flag(Flag_N));
  AssertTrue('BIT imm nonzero preserves V', Flag(Flag_V));
end;

procedure TTestCPU6502.TestOraZeroPageIndirectIndexedY;
begin
  // ORA ($20),Y: pointer at $20/$21 -> $0300; Y=2 -> read $0302.
  // Put a conflicting value at $22 to catch use of (zp),Y instead of (zp),Y indirect.
  fMem.SetByte($20, $00);
  fMem.SetByte($21, $03);
  fMem.SetByte($22, $F0);
  fMem.SetByte($0302, $0F);
  fMem.LoadBytes($0200, [$A0, $02, $A9, $10, $11, $20]);
  RunAt($0200, 3);
  AssertEquals('ORA ($20),Y A', $1F, Reg(0));
end;

procedure TTestCPU6502.TestZeroPageIndirectPointerWrap;
begin
  UseCPU(W65C02);
  // LDA ($FF): pointer low at $FF, pointer high wraps to $00 -> address $0400.
  fMem.SetByte($FF, $00);
  fMem.SetByte($00, $04);
  fMem.SetByte($0400, $5A);
  fMem.LoadBytes($0200, [$B2, $FF]);
  RunAt($0200, 1);
  AssertEquals('LDA ($FF) wrapped pointer', $5A, Reg(0));
end;

procedure TTestCPU6502.TestJsrRts;
begin
  fMem.LoadBytes($0200, [$20, $00, $03, $A9, $42]);
  fMem.LoadBytes($0300, [$60]);
  RunAt($0200, 3);
  AssertEquals('JSR/RTS A', $42, Reg(0));
  AssertEquals('JSR/RTS PC', $0205, Reg(4));
  AssertEquals('JSR/RTS stack balanced', 0, Reg(3));
  AssertEquals('JSR pushed PCH', $02, fMem.GetByte($0100));
  AssertEquals('JSR pushed PCL', $02, fMem.GetByte($01FF));
end;

procedure TTestCPU6502.TestBrkRti;
begin
  fMem.SetByte($FFFE, $00);
  fMem.SetByte($FFFF, $04);
  fMem.LoadBytes($0200, [$00, $EA, $A9, $77]);
  fMem.LoadBytes($0400, [$40]); // RTI
  RunAt($0200, 3);
  AssertEquals('BRK/RTI A', $77, Reg(0));
  AssertEquals('BRK/RTI PC', $0204, Reg(4));
  AssertEquals('BRK/RTI stack balanced', 0, Reg(3));
end;

procedure TTestCPU6502.TestTraceInstructionPointerStable;
var
  addr: iSize16;
begin
  fMem.LoadBytes($0200, [$EA]); // NOP
  addr := $0200;
  fCPU.RunDebug(addr, 1, @fTrace.Handle);
  AssertEquals('trace callback count', 1, fTrace.Count);
  AssertNotNull('trace instr pointer', fTrace.Last.instr);
  ClobberStack();
  AssertEquals('trace instr survives stack reuse', 'NOP', fTrace.Last.instr^.def^.inst);
end;

procedure TTestCPU6502.TestW65C02WaiAndStp;
begin
  UseCPU(W65C02);
  fMem.LoadBytes($0200, [$CB]); // WAI
  RunAt($0200, 1);
  AssertEquals('WAI state', Ord(ECPUState.wait), Ord(fCPU.State));

  fCPU.Reset;
  fMem.LoadBytes($0210, [$DB]); // STP
  RunAt($0210, 1);
  AssertEquals('STP state', Ord(ECPUState.stop), Ord(fCPU.State));
end;

initialization
  RegisterTest(TTestCPU6502);

end.
