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

{$mode ObjFPC}{$H+}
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
  FAboutGPL,
  SafeRotatingLog,
  uLCLUtils,
  FDevice,
  FMain,
  uConfig,
  uCPU,
  uCPU_65C02,
  uCPU_65C02R,
  uCPU_6502,
  uCPU_6502U,
  uCPU_8080,
  uCPU_8080U,
  uCPU_8085,
  uCPU_8085U,
  uDevice,
  uDeviceCPU,
  uDeviceMMU,
  uDeviceSDU,
  uDeviceVDU,
  uLog,
  uMisc,
  uDAI,
  uDAIDCE,
  uDAIFPU,
  uDAIIO,
  uDAIMMU,
  uDAISound,
  uDAIVideo, uDAICassette,
  uEmuCPM,
  uGraphicTerminal,
  uTextTerminal;

  {$R *.res}

begin
  InitLog('vvComputer.log', 'vvComputer');
  RequireDerivedFormResource := True;
  LogInfo('startup');
  Application.Scaled := True;
  {$PUSH}
  {$WARN 5044 OFF}
  Application.MainFormOnTaskbar := True;
  {$POP}
  LogInfo('initializing LCL');
  Application.Initialize;
  LogInfo('creating main form');
  Application.CreateForm(TfmMain, fmMain);
  LogInfo('entering message loop');
  Application.Run;
end.
