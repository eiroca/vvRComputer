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
{$INLINE ON}

interface

uses
  uMisc, uDevice,
  Classes, SysUtils;

const
  DU_SDU_Generic: DeviceSubType = 0;
  DU_SDU_DAI: DeviceSubType = 1;

  SDUSubTypeName: array[0..1] of string = ('Generic', 'DAI Sound');

type

  { TSoundUnit }

  TSoundUnit = class(TDevice)
  public
    constructor Create(aHub: TDeviceHub = nil);
  end;

function IsValidSDUName(const aName: string): boolean;
function CreateSoundUnit(aHub: TDeviceHub; const aName: string): TSoundUnit;

implementation

{ TSoundUnit }

constructor TSoundUnit.Create(aHub: TDeviceHub);
begin
  inherited Create;
  devDef.conf.devID := DU_SDU;
  devDef.conf.devSubType := DU_SDU_Generic;
  devDef.conf.p1 := 1; // ramReq
  if (aHub <> nil) then begin
    devNum := aHub.AddDevice(Self);
  end;
end;

function IsValidSDUName(const aName: string): boolean;
var
  s: string;
begin
  s := NormalizeConfigName(aName);
  Result := (s = '') or (s = 'none') or (s = 'generic') or (s = 'default') or (s = 'sdu') or (s = 'spu') or (s = 'tsoundunit');
end;

function CreateSoundUnit(aHub: TDeviceHub; const aName: string): TSoundUnit;
var
  s: string;
begin
  Result := nil;
  s := NormalizeConfigName(aName);
  if (s = '') or (s = 'none') then begin
    Exit;
  end;
  if (s = 'generic') or (s = 'default') or (s = 'sdu') or (s = 'spu') or (s = 'tsoundunit') then begin
    Result := TSoundUnit.Create(aHub);
    Result.FreeOnTerminate := False;
  end;
end;

end.
