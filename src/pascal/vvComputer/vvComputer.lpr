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
program vvComputer;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  {$IFDEF HASAMIGA}
  athreads,
  {$ENDIF}
  Interfaces, // this includes the LCL widgetset
  Forms,
  uMisc,
  uCPU,
  uDevice,
  uDeviceMMU,
  uDeviceDCU,
  uDeviceCPU,
  uDeviceVDU,
  uDeviceSDU,
  uCPU_8080,
  uCPU_8085,
  uCPU_6502,
  uCPU_6502U,
  uCPU_65C02,
  uCPU_65C02W,
  uCPU_65C02R,
  uEmuCPM,
  uTextTerminal,
  uGraphicTerminal,
  FDevice,
  FMain,
  FAboutGPL,
  uLCLUtils;

  {$R *.res}

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  {$PUSH}
  {$WARN 5044 OFF}
  Application.MainFormOnTaskbar := True;
  {$POP}
  Application.Initialize;
  Application.CreateForm(TfmMain, fmMain);
  Application.Run;
end.
