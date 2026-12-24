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
unit TestDAI;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  uDevice, uDAI;

type
  TTestDAI = class(TTestCase)
  private
    fDir: string;
    procedure WriteFile(const fileName: string; size: integer; const First, last: byte);
    function NewMMU: TDAIMMU;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestMemoryMap;
    procedure TestROMBankSwitch;
  end;

implementation

procedure TTestDAI.SetUp;
begin
  inherited;
  fDir := IncludeTrailingPathDelimiter(GetTempDir) + 'vvr_dai_' + IntToStr(GetProcessID);
  ForceDirectories(fDir);
  WriteFile(DAI_ROM_FILE, 8192, $A1, $B2);
  WriteFile(DAI_ROM_BANK0_FILE, 4096, $10, $11);
  WriteFile(DAI_ROM_BANK1_FILE, 4096, $20, $21);
  WriteFile(DAI_ROM_BANK2_FILE, 4096, $30, $31);
  WriteFile(DAI_ROM_BANK3_FILE, 4096, $40, $41);
  WriteFile(DAI_ROM_IO_FILE, 2048, $D1, $D2);
end;

procedure TTestDAI.TearDown;
begin
  DeleteFile(IncludeTrailingPathDelimiter(fDir) + DAI_ROM_FILE);
  DeleteFile(IncludeTrailingPathDelimiter(fDir) + DAI_ROM_BANK0_FILE);
  DeleteFile(IncludeTrailingPathDelimiter(fDir) + DAI_ROM_BANK1_FILE);
  DeleteFile(IncludeTrailingPathDelimiter(fDir) + DAI_ROM_BANK2_FILE);
  DeleteFile(IncludeTrailingPathDelimiter(fDir) + DAI_ROM_BANK3_FILE);
  DeleteFile(IncludeTrailingPathDelimiter(fDir) + DAI_ROM_IO_FILE);
  RemoveDir(fDir);
  inherited;
end;

procedure TTestDAI.WriteFile(const fileName: string; size: integer; const First, last: byte);
var
  Data: array of byte;
  stream: TFileStream;
begin
  SetLength(Data, size);
  FillChar(Data[0], size, 0);
  Data[0] := First;
  Data[size - 1] := last;
  stream := TFileStream.Create(IncludeTrailingPathDelimiter(fDir) + fileName, fmCreate);
  try
    stream.WriteBuffer(Data[0], size);
  finally
    stream.Free;
  end;
end;

function TTestDAI.NewMMU: TDAIMMU;
begin
  Result := TDAIMMU.Create(nil, fDir);
  Result.FreeOnTerminate := False;
  Result.Start;
end;

procedure TTestDAI.TestMemoryMap;
var
  mmu: TDAIMMU;
begin
  mmu := NewMMU;
  try
    mmu.writeMemory($0000, $55);
    AssertEquals('RAM low', $55, mmu.readMemory($0000));
    mmu.writeMemory($BFFF, $66);
    AssertEquals('RAM high', $66, mmu.readMemory($BFFF));

    mmu.writeMemory($F800, $77);
    AssertEquals('RAM F800 window', $77, mmu.readMemory($F800));

    AssertEquals('ROM start', $A1, mmu.readMemory($C000));
    AssertEquals('ROM end', $B2, mmu.readMemory($DFFF));
    mmu.writeMemory($C000, $99);
    AssertEquals('ROM write ignored', $A1, mmu.readMemory($C000));

    AssertEquals('ROM bank 0 start', $10, mmu.readMemory($E000));
    AssertEquals('ROM bank 0 end', $11, mmu.readMemory($EFFF));

    AssertEquals('ROM IO start', $D1, mmu.readMemory($F000));
    AssertEquals('ROM IO end', $D2, mmu.readMemory($F7FF));
    mmu.writeMemory($F000, $99);
    AssertEquals('ROM IO write ignored', $D1, mmu.readMemory($F000));

    AssertEquals('out of range read', 0, mmu.readMemory($10000));
  finally
    mmu.Free;
  end;
end;

procedure TTestDAI.TestROMBankSwitch;
var
  mmu: TDAIMMU;
begin
  mmu := NewMMU;
  try
    AssertEquals('initial bank 0', $10, mmu.readMemory($E000));
    mmu.writeMemory($FD06, $40);
    AssertEquals('bank 1', $20, mmu.readMemory($E000));
    AssertEquals('bank 1 last', $21, mmu.readMemory($EFFF));
    AssertEquals('IO latch readback', $40, mmu.readMemory($FD06));
    mmu.writeMemory($FD06, $80);
    AssertEquals('bank 2', $30, mmu.readMemory($E000));
    mmu.writeMemory($FD06, $C0);
    AssertEquals('bank 3', $40, mmu.readMemory($E000));
    AssertEquals('bank 3 last', $41, mmu.readMemory($EFFF));
    mmu.writeMemory($FD06, $00);
    AssertEquals('back to bank 0', $10, mmu.readMemory($E000));
  finally
    mmu.Free;
  end;
end;

initialization
  RegisterTest(TTestDAI);

end.
