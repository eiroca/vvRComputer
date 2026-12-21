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
unit uDeviceSDU;

{$mode objfpc}{$H+}

interface

uses
  uDevice, uDeviceDCU,
  Classes, SysUtils;

type

  { TSoundUnit }

  TSoundUnit = class(TDevice)
  public
    constructor Create(aDCU: TDeviceUnit = nil);
  end;

function IsValidSDUName(const aName: string): boolean;
function CreateSoundUnit(aDCU: TDeviceUnit; const aName: string): TSoundUnit;

implementation

{ TSoundUnit }

constructor TSoundUnit.Create(aDCU: TDeviceUnit);
begin
  inherited Create;
  def.conf.devID := DU_SDU;
  def.conf.devSubType := DU_SDU_Generic;
  def.conf.ramReq := 1;
  if (aDCU <> nil) then begin
    devNum := aDCU.AddDevice(Self);
  end;
end;

function IsValidSDUName(const aName: string): boolean;
var
  s: string;
begin
  s := NormalizeConfigName(aName);
  Result := (s = '') or (s = 'none') or (s = 'generic') or (s = 'default') or (s = 'sdu') or (s = 'spu') or (s = 'tsoundunit');
end;

function CreateSoundUnit(aDCU: TDeviceUnit; const aName: string): TSoundUnit;
var
  s: string;
begin
  Result := nil;
  s := NormalizeConfigName(aName);
  if (s = '') or (s = 'none') then begin
    Exit;
  end;
  if (s = 'generic') or (s = 'default') or (s = 'sdu') or (s = 'spu') or (s = 'tsoundunit') then begin
    Result := TSoundUnit.Create(aDCU);
    Result.FreeOnTerminate := False;
  end;
end;

end.
