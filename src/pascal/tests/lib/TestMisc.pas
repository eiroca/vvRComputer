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

interface

uses
  Classes, SysUtils, fpcunit, testregistry, uMisc;

type
  TTestMisc = class(TTestCase)
  published
    procedure TestGetValHex;
    procedure TestGetVal;
  end;

implementation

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

initialization
  RegisterTest(TTestMisc);

end.
