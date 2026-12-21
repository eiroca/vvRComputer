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
unit uDeviceDCU;

{$mode ObjFPC}{$H+}

interface

uses
  uMisc, uDevice, uDeviceMMU,
  Classes, SysUtils;

type
  { TDeviceUnit }

  TDeviceUnit = class(TBankedMMUUnit)
  public
    constructor Create(aHub: TDeviceHub = nil);
  end;

function CreateDeviceUnit(aHub: TDeviceHub; const aName: string): TDeviceUnit;

implementation

{ TDeviceUnit }

constructor TDeviceUnit.Create(aHub: TDeviceHub);
begin
  inherited Create;
  devNum := DCU_NUM;
  with devDef.conf do begin
    devID := DU_MAIN;
    devSubType := DU_MAIN_Generic;
    vendor := EIROCA;
    p0 := 0;
    p1 := 0;
    p2 := 24; // 96KiB
    p3 := 8; // 32KiB
  end;
  if (aHub <> nil) then begin
    devNum := aHub.AddDevice(Self);
  end;
  DoSignal(SIGNAL_RESET, 0,0);
end;

function CreateDeviceUnit(aHub: TDeviceHub; const aName: string): TDeviceUnit;
begin
  Result := nil;
  if IsValidDCUName(aName) then begin
    Result := TDeviceUnit.Create(aHub);
    Result.FreeOnTerminate := False;
  end;
end;

end.
