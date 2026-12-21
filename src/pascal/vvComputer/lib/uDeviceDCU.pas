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
  uDevice, uDeviceMMU,
  Classes, SysUtils;

type
  { TDeviceUnit }

  TDeviceUnit = class(TBankedMMUUnit)
  private
    devices: array[DeviceRange] of TDevice;
    function GetDevice(index: DeviceRange): TDevice;
  public
    constructor Create;
    function AddDevice(device: TDevice): DeviceRange;
  public
    property Device[idex: DeviceRange]: TDevice read GetDevice;
  public
    function Signal(const Sender, dev: DeviceRange; const cmd: SignalNum; param: SignalValue): SignalValue;
    function ReadRegister(const Sender, dev: DeviceRange; const reg: RegisterNum): RegisterValue;
    procedure WriteRegister(const Sender, dev: DeviceRange; const reg: RegisterNum; const val: RegisterValue);
  protected
    function SignalReset(p: SignalValue): SignalValue; override;
  end;

function CreateDeviceUnit(const aName: string): TDeviceUnit;

implementation

{ TDeviceUnit }

constructor TDeviceUnit.Create;
var
  d: DeviceRange;
begin
  inherited Create;
  devNum := DCU_NUM;
  with def.conf do begin
    devID := DU_MAIN;
    devSubType := DU_MAIN_Generic;
    vendor := EIROCA;
    ramReq := 0;
    ramProv := 24; // 96KiB
    romProv := 8; // 32KiB
    spec := NULLSPEC;
  end;
  for d := low(DeviceRange) to High(DeviceRange) do begin
    devices[d] := nil;
  end;
  devices[DCU_NUM] := Self;
  DoSignal(SIGNAL_RESET, 0);
end;

function TDeviceUnit.GetDevice(index: DeviceRange): TDevice;
begin
  Result := devices[index];
end;

function TDeviceUnit.AddDevice(device: TDevice): DeviceRange;
var
  d: DeviceRange;
begin
  Result := DCU_NUM;
  for d := low(DeviceRange) to High(DeviceRange) do begin
    if (devices[d] = nil) then begin
      devices[d] := device;
      Result := d;
      exit;
    end;
  end;
end;

function TDeviceUnit.Signal(const Sender, dev: DeviceRange; const cmd: SignalNum; param: SignalValue): SignalValue;
begin
  Result := devices[dev].DeviceSignal(cmd, param);
end;

function TDeviceUnit.ReadRegister(const Sender, dev: DeviceRange; const reg: RegisterNum): RegisterValue;
begin
  Result := devices[dev].DeviceReadRegister(reg);
end;

procedure TDeviceUnit.WriteRegister(const Sender, dev: DeviceRange; const reg: RegisterNum; const val: RegisterValue);
begin
  devices[dev].DeviceWriteRegister(reg, val);
end;

function TDeviceUnit.SignalReset(p: SignalValue): SignalValue;
var
  d: DeviceRange;
begin
  Result := inherited SignalReset(p);
  for d := low(DeviceRange) + 1 to High(DeviceRange) do begin
    if Assigned(devices[d]) then begin
      devices[d].DoSignal(SIGNAL_RESET, 0);
      Inc(Result);
    end;
  end;
end;

function CreateDeviceUnit(const aName: string): TDeviceUnit;
begin
  Result := nil;
  if IsValidDCUName(aName) then begin
    Result := TDeviceUnit.Create;
    Result.FreeOnTerminate := False;
  end;
end;

end.
