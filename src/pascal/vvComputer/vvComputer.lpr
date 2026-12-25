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
{$define USE_LCL}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  {$IFDEF HASAMIGA}
  athreads,
  {$ENDIF}
  Interfaces, // this includes the LCL widgetset
  Forms,
  uConfig,
  uCPU,
  uCPU_65C02R,
  uCPU_6502,
  uCPU_6502U,
  uCPU_8080,
  uCPU_8080U,
  uCPU_8085,
  uCPU_8085U,
  uDAI,
  uDAIIO,
  uDAIDCE,
  uDAIFPU,
  uDAIMMU,
  uDAISound,
  uDAIVideo,
  uDevice,
  uDeviceCPU,
  uDeviceMMU,
  uDeviceSDU,
  uDeviceVDU,
  uMisc,
  uEmuCPM,
  uGraphicTerminal,
  uTextTerminal,
  FAboutGPL,
  uLCLUtils,
  FDevice,
  FMain;

  {$R *.res}

begin
  RequireDerivedFormResource := True;
  WriteLn('[vvComputer] startup');
  Flush(Output);
  Application.Scaled := True;
  {$PUSH}
  {$WARN 5044 OFF}
  Application.MainFormOnTaskbar := True;
  {$POP}
  WriteLn('[vvComputer] initializing LCL');
  Flush(Output);
  Application.Initialize;
  WriteLn('[vvComputer] creating main form');
  Flush(Output);
  Application.CreateForm(TfmMain, fmMain);
  WriteLn('[vvComputer] entering message loop');
  Flush(Output);
  Application.Run;
end.
