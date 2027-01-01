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
program CPUdis;

{$mode ObjFPC}{$H+}

uses
  {$ifdef unix}
  cthreads,
  {$endif}
  Classes,
  SysUtils,
  uCPUdisCLI;

var
  args: array of string;
  i: integer;
  outText, errText: string;
  exitCode: integer;

begin
  SetLength(args, ParamCount);
  for i := 1 to ParamCount do begin
    args[i - 1] := ParamStr(i);
  end;
  exitCode := RunCPUdisCLI(args, outText, errText);
  if (outText <> '') then begin
    Write(outText);
  end;
  if (errText <> '') then begin
    Write(StdErr, errText);
  end;
  Flush(Output);
  Flush(StdErr);
  Halt(exitCode);
end.
