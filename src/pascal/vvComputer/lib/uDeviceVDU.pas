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
unit uDeviceVDU;

{$mode objfpc}{$H+}

interface

uses
  uDevice, uDeviceDCU,
  Classes, SysUtils;

type

  { TVideoUnit }

  TVideoUnit = class(TDevice)
  public
    constructor Create(aDCU: TDeviceUnit = nil);
  end;

function IsValidVDUName(const aName: string): boolean;
function CreateVideoUnit(aDCU: TDeviceUnit; const aName: string): TVideoUnit;

implementation

{ TVideoUnit }

constructor TVideoUnit.Create(aDCU: TDeviceUnit);
begin
  inherited Create;
  def.conf.devID := DU_VDU;
  def.conf.devSubType := DU_VDU_Generic;
  def.conf.ramReq := 8;
  if (aDCU <> nil) then begin
    devNum := aDCU.AddDevice(Self);
  end;
end;

function IsValidVDUName(const aName: string): boolean;
var
  s: string;
begin
  s := NormalizeConfigName(aName);
  Result := (s = '') or (s = 'none') or (s = 'generic') or (s = 'default') or (s = 'vdu') or (s = 'tvideounit');
end;

function CreateVideoUnit(aDCU: TDeviceUnit; const aName: string): TVideoUnit;
var
  s: string;
begin
  Result := nil;
  s := NormalizeConfigName(aName);
  if (s = '') or (s = 'none') then begin
    Exit;
  end;
  if (s = 'generic') or (s = 'default') or (s = 'vdu') or (s = 'tvideounit') then begin
    Result := TVideoUnit.Create(aDCU);
    Result.FreeOnTerminate := False;
  end;
end;

end.
