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
program vvTests;

{$mode ObjFPC}{$H+}
{$define USE_LCL}

uses
  {$ifdef unix}
  cthreads,
  {$endif}
  Interfaces,
  Classes,
  SysUtils,
  consoletestrunner,
  TestCPU,
  TestCPU6502,
  TestCPU808x,
  TestCPUdis,
  TestDisasm,
  TestConfig,
  TestDAI,
  TestDevice,
  TestEmuCPM,
  TestMisc;

type
  TvvTestRunner = class(TTestRunner)
  end;

var
  Application: TvvTestRunner;

begin
  DefaultFormat := fPlain;
  DefaultRunAllTests := True;
  Application := TvvTestRunner.Create(nil);
  Application.Initialize;
  Application.Title := 'vvRComputer Unit Tests';
  Application.Run;
  Application.Free;
end.
