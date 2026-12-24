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
unit TestMisc;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, uMisc, uDeviceMMU;

type
  TTestMisc = class(TTestCase)
  private
    procedure WriteFileBytes(const fileName: string; const bytes: array of byte);
  published
    procedure TestGetValHex;
    procedure TestGetVal;
    procedure TestMemory64KLoad;
  end;

implementation

procedure TTestMisc.WriteFileBytes(const fileName: string; const bytes: array of byte);
var
  stream: TFileStream;
begin
  stream := TFileStream.Create(fileName, fmCreate);
  try
    if Length(bytes) > 0 then begin
      stream.WriteBuffer(bytes[0], Length(bytes));
    end;
  finally
    stream.Free;
  end;
end;

procedure TTestMisc.TestGetValHex;
begin
  AssertEquals('empty', 0, getValHex(''));
  AssertEquals('spaces', 0, getValHex('   '));
  AssertEquals('decimal digits', $1234, getValHex('1234'));
  AssertEquals('lowercase hex', $ABCD, getValHex('abcd'));
  AssertEquals('uppercase hex', $FFFF, getValHex('FFFF'));
  AssertEquals('spaces stripped', $10, getValHex(' 1 0 '));
  AssertEquals('out of range', -1, getValHex('10000'));
  AssertEquals('invalid', -1, getValHex('XYZ'));
end;

procedure TTestMisc.TestGetVal;
begin
  AssertEquals('empty', 0, getVal(''));
  AssertEquals('spaces', 0, getVal('   '));
  AssertEquals('decimal', 42, getVal('42'));
  AssertEquals('spaces stripped', 123, getVal(' 1 2 3 '));
  AssertEquals('invalid', -1, getVal('12x'));
end;

procedure TTestMisc.TestMemory64KLoad;
var
  fileName: string;
  mem: TMemory64K;
begin
  fileName := IncludeTrailingPathDelimiter(GetTempDir) + 'vvr_mem_' + IntToStr(GetProcessID) + '.bin';
  DeleteFile(fileName);
  mem := TMemory64K.Create;
  try
    AssertFalse('missing bin', mem.LoadBIN(fileName, $1000));
    AssertEquals('missing prg', -1, mem.LoadPRG(fileName));

    WriteFileBytes(fileName, [1, 2, 3]);
    AssertFalse('bin out of range', mem.LoadBIN(fileName, $FFFE));
    AssertTrue('load bin', mem.LoadBIN(fileName, $2000));
    AssertEquals('bin byte 0', 1, mem.GetByte($2000));
    AssertEquals('bin byte 2', 3, mem.GetByte($2002));

    WriteFileBytes(fileName, [0, $30, $AA, $BB]);
    AssertEquals('load prg', $3000, mem.LoadPRG(fileName));
    AssertEquals('prg byte 0', $AA, mem.GetByte($3000));
    AssertEquals('prg byte 1', $BB, mem.GetByte($3001));

    WriteFileBytes(fileName, [0, $30]);
    AssertEquals('short prg', -2, mem.LoadPRG(fileName));

    WriteFileBytes(fileName, [$FF, $FF, $AA, $BB]);
    AssertEquals('prg overflow', -3, mem.LoadPRG(fileName));
  finally
    DeleteFile(fileName);
    mem.Free;
  end;
end;

initialization
  RegisterTest(TTestMisc);

end.
