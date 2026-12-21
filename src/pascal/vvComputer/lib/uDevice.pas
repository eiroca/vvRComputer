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
unit uDevice;

{$mode objfpc}{$H+}

interface

uses
  {$ifdef unix}
  cthreads,
  {$endif}
  LMessages, LCLIntf, LCLType, LCLProc,
  Forms,
  Classes, SysUtils;

const
  WM_DEVICE_MESSAGE = LM_USER + 2020;
  WM_CPU_TRACE = LM_USER + 2021;

const
  MaxDevices = 16;

type
  DeviceRange = 0..(MaxDevices - 1);

const
  DCU_NUM: DeviceRange = 0;

type

  RegisterNum = 0..15;
  InterruptNum = 0..15;
  SignalNum = 0..15;

  RegisterValue = 0..65535;
  SignalValue = RegisterValue;

  DeviceIDType = 0..255;
  DeviceSubType = 0..255;
  VendorType = array [0..5] of byte;

  SignalCall = function(p: SignalValue): SignalValue of object;
  InterruptCall = procedure(id: InterruptNum) of object;
  RegisterWriteCall = procedure(reg: RegisterNum; p: RegisterValue) of object;
  RegisterReadCall = function(reg: RegisterNum): RegisterValue of object;

const
  SIGNAL_RESET: SignalNum = 0;

  DU_MAIN: DeviceIDType = 0;
  DU_MAIN_Generic: DeviceSubType = 0;

  DU_CPU: DeviceIDType = 1;
  DU_CPU_Generic: DeviceSubType = 0;
  DU_CPU_8080: DeviceSubType = 1;
  DU_CPU_8085: DeviceSubType = 2;
  DU_CPU_6502: DeviceSubType = 3;
  DU_CPU_6502U: DeviceSubType = 4;
  DU_CPU_65C02R: DeviceSubType = 5;
  DU_CPU_65C02W: DeviceSubType = 6;

  DU_VDU: DeviceIDType = 2;
  DU_VDU_Generic: DeviceSubType = 0;

  DU_SDU: DeviceIDType = 3;
  DU_SDU_Generic: DeviceSubType = 0;

  DU_MMU: DeviceIDType = 4;

  EIROCA: VendorType = (0, 0, 0, 0, 0, 0);

  SIGNAL_SCAN = 2;
  SIGNAL_COPY = 3;

  REG_SRC = 2;
  REG_DST = 3;

  CMD_COPY_BANK = 1;

  DCU_SIGNAL_SCAN: SignalNum = SIGNAL_SCAN;
  DCU_SIGNAL_COPY: SignalNum = SIGNAL_COPY;

  DCU_REG_SRC: RegisterNum = REG_SRC;
  DCU_REG_DST: RegisterNum = REG_DST;

  DCU_CMD_COPY_BANK: SignalValue = CMD_COPY_BANK;

const
  DeviceTypeName: array[0..4] of string = ('DCU', 'CPU', 'VDU', 'SDU', 'MMU');
  DPUSubTypeName: array[0..0] of string = ('Generic');
  CPUSubTypeName: array[0..6] of string = ('Generic', '8080', '8085', '6502', '6502U', '65C02R', '65C02W');
  VDUSubTypeName: array[0..0] of string = ('Generic');
  SDUSubTypeName: array[0..0] of string = ('Generic');

type
  DeviceConfType = packed record
    devID: DeviceIDType;
    devSubType: DeviceSubType;
    vendor: VendorType;
    p0: RegisterValue;
    p1: RegisterValue;
    p2: RegisterValue;
    p3: RegisterValue;
  end;

  DeviceType = record
    conf: DeviceConfType;
    interrupt: InterruptCall;
    regRead: RegisterReadCall;
    regWrite: RegisterWriteCall;
    signals: array [SignalNum] of SignalCall;
  end;

  DeviceCommandStatus = (cNew, cRunning, cDone);
  DeviceCommandType = (noop, interrupt, readReg, writeReg, signal);

  PDeviceCommand = ^DeviceCommand;

  DeviceCommand = record
    status: DeviceCommandStatus;
    RetVal: RegisterValue;
    case cmdType: DeviceCommandType of
      noop: ( // No Op
      );
      interrupt: ( // Interrupt
        int: InterruptNum;
      );
      readReg: ( // ReadReg
        regRead: RegisterNum;
      );
      writeReg: ( // WriteReg
        regWrite: RegisterNum;
        regValue: RegisterValue;
      );
      signal: ( // Signal
        signalNum: SignalNum;
        signalVal: SignalValue;
      );
  end;

type
  TStatusEvent = procedure(Status: string) of object;

const
  MAX_WAITS: integer = 100;
  WAIT_TIME: integer = 50;

type
  DeviceStatus = (dIdle, dSleep, dWait, dCommand, dBusy);

  TDevice = class;

  { TDeviceHub }

  TDeviceHub = class
  private
    devices: array[DeviceRange] of TDevice;
    function GetDevice(index: DeviceRange): TDevice;
  public
    constructor Create;
    function AddDevice(aDevice: TDevice): DeviceRange;
    property Device[index: DeviceRange]: TDevice read GetDevice;
  public
    procedure Interrupt(const dev: DeviceRange; const num: InterruptNum);
    function Signal(const dev: DeviceRange; const cmd: SignalNum; param: SignalValue): SignalValue;
    function ReadRegister(const dev: DeviceRange; const reg: RegisterNum): RegisterValue;
    procedure WriteRegister(const dev: DeviceRange; const reg: RegisterNum; const val: RegisterValue);
  public
    procedure Reset;
    procedure Start;
    procedure Stop;
  end;

  { TDevice }

  TDevice = class(TThread)
  private
    commands: TThreadList;
    maxCmd: integer;
  private
    FMessageHandler: HWND;
    FStatus: DeviceStatus;
  private
    function getDeviceConf: DeviceConfType;
    function GetIsBusy: boolean;
    procedure logDeviceStaus(Status: string);
  protected
    devNum: DeviceRange;
    def: DeviceType;
    FLocker: DeviceRange;
  public
    property MessageHandler: HWND read FMessageHandler write FMessageHandler;
    property isBusy: boolean read GetIsBusy;
    property locker: DeviceRange read FLocker;
    property Conf: DeviceConfType read getDeviceConf;
    property Status: DeviceStatus read FStatus;
  public
    constructor Create;
    procedure Execute; override;
    procedure DoTask; virtual;
    destructor Destroy; override;
  protected
    procedure logMessage(Msg: string);
  public
    function Wait: RegisterValue; virtual;
    procedure DoInterrupt(id: InterruptNum); virtual;
    procedure DoRegisterWrite(reg: RegisterNum; val: RegisterValue); virtual;
    function DoRegisterRead(reg: RegisterNum): RegisterValue; virtual;
    procedure DoSignal(s: SignalNum; p: SignalValue); virtual;
    procedure DeviceInterrupt(id: InterruptNum);
    function DeviceSignal(cmd: SignalNum; param: SignalValue): SignalValue;
    function DeviceReadRegister(reg: RegisterNum): RegisterValue;
    procedure DeviceWriteRegister(reg: RegisterNum; const val: RegisterValue);
  protected
    function SignalReset(p: SignalValue): SignalValue; virtual;
  end;

function NormalizeConfigName(const aName: string): string;
function IsValidDCUName(const aName: string): boolean;

implementation

{ TDeviceHub }

constructor TDeviceHub.Create;
var
  d: DeviceRange;
begin
  inherited Create;
  for d := low(DeviceRange) to High(DeviceRange) do begin
    devices[d] := nil;
  end;
end;

function TDeviceHub.GetDevice(index: DeviceRange): TDevice;
begin
  Result := devices[index];
end;

function TDeviceHub.AddDevice(aDevice: TDevice): DeviceRange;
var
  d: DeviceRange;
begin
  Result := DCU_NUM;
  for d := low(DeviceRange) to High(DeviceRange) do begin
    if (devices[d] = nil) then begin
      devices[d] := aDevice;
      aDevice.devNum := d;
      Result := d;
      exit;
    end;
  end;
end;

procedure TDeviceHub.Interrupt(const dev: DeviceRange; const num: InterruptNum);
begin
  if Assigned(devices[dev]) then begin
    devices[dev].DeviceInterrupt(num);
  end;
end;

function TDeviceHub.Signal(const dev: DeviceRange; const cmd: SignalNum; param: SignalValue): SignalValue;
begin
  if Assigned(devices[dev]) then begin
    Result := devices[dev].DeviceSignal(cmd, param);
  end
  else begin
    Result := 0;
  end;
end;

function TDeviceHub.ReadRegister(const dev: DeviceRange; const reg: RegisterNum): RegisterValue;
begin
  if Assigned(devices[dev]) then begin
    Result := devices[dev].DeviceReadRegister(reg);
  end
  else begin
    Result := 0;
  end;
end;

procedure TDeviceHub.WriteRegister(const dev: DeviceRange; const reg: RegisterNum; const val: RegisterValue);
begin
  if Assigned(devices[dev]) then begin
    devices[dev].DeviceWriteRegister(reg, val);
  end;
end;

procedure TDeviceHub.Reset;
var
  d: DeviceRange;
begin
  for d := low(DeviceRange) to High(DeviceRange) do begin
    if Assigned(devices[d]) then begin
      devices[d].DoSignal(SIGNAL_RESET, 0);
    end;
  end;
end;

procedure TDeviceHub.Start;
var
  d: DeviceRange;
begin
  for d := High(DeviceRange) downto low(DeviceRange) do begin
    if Assigned(devices[d]) then begin
      devices[d].Start;
    end;
  end;
end;

procedure TDeviceHub.Stop;
var
  d: DeviceRange;
begin
  for d := High(DeviceRange) downto low(DeviceRange) do begin
    if Assigned(devices[d]) then begin
      devices[d].Terminate;
    end;
  end;
end;

{ TDevice }

constructor TDevice.Create;
var
  i: SignalNum;
begin
  inherited Create(True);
  FreeOnTerminate := True;
  commands := TThreadList.Create;
  devNum := 0;
  FillByte(def, SizeOf(def), 0);
  def.regRead := nil;
  def.regWrite := nil;
  def.interrupt := nil;
  for i := low(SignalNum) to High(SignalNum) do begin
    def.signals[i] := nil;
  end;
  def.signals[SIGNAL_RESET] := @SignalReset;
  FStatus := dSleep;
  maxCmd := 1;
end;

procedure TDevice.Execute;
var
  cmds: TList;
  i, cmdDone: integer;
  cmd: PDeviceCommand;
begin
  logMessage(ClassName + ' starting...');
  try
    while (not Terminated) do begin
      cmds := commands.LockList;
      try
        cmdDone := 0;
        for i := 0 to cmds.Count - 1 do begin
          cmd := PDeviceCommand(cmds.Items[i]);
          if (cmd <> nil) and (cmd^.status = cNew) then begin
            with cmd^ do begin
              status := cRunning;
              FStatus := dCommand;
              if (cmdType <> noop) then begin
                case (cmdType) of
                  interrupt: begin
                    if Assigned(def.interrupt) then begin
                      def.interrupt(int);
                    end
                    else begin
                      logMessage(ClassName + ' Interrupt ' + IntToStr(int));
                    end;
                  end;
                  readReg: begin
                    if Assigned(def.regRead) then begin
                      RetVal := def.regRead(regRead);
                    end
                    else begin
                      logMessage(ClassName + ' RegisterRead ' + IntToStr(regRead));
                    end;
                  end;
                  writeReg: begin
                    if Assigned(def.regWrite) then begin
                      def.regWrite(regWrite, regValue);
                    end
                    else begin
                      logMessage(ClassName + ' RegisterWrite ' + IntToStr(regWrite) + ' <- $' + IntToHex(regValue, 4));
                    end;
                  end;
                  signal: begin
                    if Assigned(def.signals[signalNum]) then begin
                      RetVal := def.signals[signalNum](signalVal);
                    end
                    else begin
                      logMessage(ClassName + ' Signal ' + IntToStr(signalNum) + ' $' + IntToHex(signalVal, 4));
                    end;
                  end;
                end;
              end;
              status := cDone;
            end;
            Inc(cmdDone);
            if (cmdDone >= maxCmd) then begin
              break;
            end;
          end;
        end;
      finally
        commands.UnlockList;
      end;
      FStatus := dBusy;
      try
        DoTask;
      except
        on E: Exception do
          logMessage(ClassName + ' exception: ' + e.Message);
      end;
      FStatus := dIdle;
    end;
  except
    on E: Exception do
      logMessage(ClassName + ' fatal: ' + E.Message);
  end;
  logMessage(ClassName + ' stopping...');
end;

procedure TDevice.DoTask;
begin
  sleep(100);
end;

destructor TDevice.Destroy;
begin
  Terminate;
  if (not Finished) and (ThreadID <> GetCurrentThreadID) then begin
    WaitFor;
  end;
  commands.Free;
  inherited Destroy;
end;

procedure TDevice.logMessage(Msg: string);
var
  PMessage: pchar;
begin
  if MessageHandler = 0 then begin
    Exit;
  end;
  Msg := IntToStr(GetThreadID) + ' - ' + Msg;
  PMessage := StrAlloc(Length(Msg) + 1);
  StrCopy(PMessage, PChar(Msg));
  PostMessage(MessageHandler, WM_DEVICE_MESSAGE, WParam(PMessage), 0);
end;

function TDevice.Wait: RegisterValue;
var
  cnt: integer;
  cmds: TList;
  cmd: PDeviceCommand;
  i: integer;
  cmdPending: integer;
begin
  Result := 0;
  cnt := 0;
  cmdPending := 1;
  while (cnt < MAX_WAITS) and (cmdPending > 0) do begin
    logMessage('Waiting... ' + IntToStr(cnt));
    Inc(cnt);
    cmds := commands.LockList;
    try
      i := 0;
      while (i < cmds.Count) do begin
        cmd := PDeviceCommand(cmds.Items[i]);
        Inc(i);
        if (cmd <> nil) then begin
          with cmd^ do begin
            if (status = cDone) then begin
              Result := RetVal;
              cmds.Remove(cmd);
              Dispose(cmd);
              i := 0;
            end;
          end;
        end;
      end;
      cmdPending := cmds.Count;
    finally
      commands.UnlockList;
    end;
    if (cmdPending > 0) and (WAIT_TIME > 0) then begin
      sleep(WAIT_TIME);
    end;
  end;
  if (cnt >= MAX_WAITS) and (cmdPending > 0) then begin
    raise  EBusError.Create(ClassName + ' waiting timeout');

  end;
end;

function TDevice.getDeviceConf: DeviceConfType;
begin
  Result := def.conf;
end;

function TDevice.GetIsBusy: boolean;
begin
  Result := (FStatus = dBusy) or (FStatus = dCommand);
end;

procedure TDevice.logDeviceStaus(Status: string);
begin
  logMessage(status);
end;

procedure TDevice.DoInterrupt(id: InterruptNum);
var
  cmd: PDeviceCommand;
begin
  new(cmd);
  with cmd^ do begin
    status := cNew;
    cmdType := DeviceCommandType.interrupt;
    int := id;
  end;
  commands.Add(cmd);
end;

procedure TDevice.DoRegisterWrite(reg: RegisterNum; val: RegisterValue);
var
  cmd: PDeviceCommand;
begin
  new(cmd);
  with cmd^ do begin
    status := cNew;
    cmdType := DeviceCommandType.writeReg;
    regWrite := reg;
    regValue := val;
  end;
  commands.Add(cmd);
end;

function TDevice.DoRegisterRead(reg: RegisterNum): RegisterValue;
var
  cmd: PDeviceCommand;
begin
  new(cmd);
  with cmd^ do begin
    status := cNew;
    cmdType := DeviceCommandType.readReg;
    regRead := reg;
  end;
  commands.Add(cmd);
  Result := Wait;
end;

procedure TDevice.DoSignal(s: SignalNum; p: SignalValue);
var
  cmd: PDeviceCommand;
begin
  new(cmd);
  with cmd^ do begin
    status := cNew;
    cmdType := DeviceCommandType.signal;
    signalNum := s;
    signalVal := p;
  end;
  commands.Add(cmd);
end;

procedure TDevice.DeviceInterrupt(id: InterruptNum);
begin
  if Assigned(def.interrupt) then begin
    def.interrupt(id);
  end;
end;

function TDevice.DeviceSignal(cmd: SignalNum; param: SignalValue): SignalValue;
begin
  if Assigned(def.signals[cmd]) then begin
    Result := def.signals[cmd](param);
  end
  else begin
    Result := 0;
  end;
end;

function TDevice.DeviceReadRegister(reg: RegisterNum): RegisterValue;
begin
  if Assigned(def.regRead) then begin
    Result := def.regRead(reg);
  end
  else begin
    Result := 0;
  end;
end;

procedure TDevice.DeviceWriteRegister(reg: RegisterNum; const val: RegisterValue);
begin
  if Assigned(def.regWrite) then begin
    def.regWrite(reg, val);
  end;
end;

function TDevice.SignalReset(p: SignalValue): SignalValue;
begin
  logMessage(ClassName + ' SignalReset');
  Result := 0;
end;

function NormalizeConfigName(const aName: string): string;
begin
  Result := LowerCase(Trim(aName));
end;

function IsValidDCUName(const aName: string): boolean;
var
  s: string;
begin
  s := NormalizeConfigName(aName);
  Result := (s = '') or (s = 'generic') or (s = 'default') or (s = 'dcu') or (s = 'tdeviceunit') or (s = 'deviceunit');
end;

end.
