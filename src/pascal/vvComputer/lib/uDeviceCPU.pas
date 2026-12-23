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
unit uDeviceCPU;

{$mode objfpc}{$H+}

interface

uses
  uDevice, uDeviceMMU, uCPU, uCPU_8080, uCPU_8080U, uCPU_8085, uCPU_8085U, uCPU_6502, uCPU_6502U,
  uCPU_65C02, uCPU_65C02R, uEmuCPM, uMisc,
  LMessages, LCLIntf, LCLType, LCLProc, Forms,
  Classes, SysUtils;

const
  DU_CPU_Generic: DeviceSubType = 0;
  DU_CPU_8080: DeviceSubType = 1;
  DU_CPU_8085: DeviceSubType = 2;
  DU_CPU_6502: DeviceSubType = 3;
  DU_CPU_6502U: DeviceSubType = 4;
  DU_CPU_65C02R: DeviceSubType = 5;
  DU_CPU_65C02W: DeviceSubType = 6;
  DU_CPU_8080U: DeviceSubType = 7;
  DU_CPU_8085U: DeviceSubType = 8;

  CPUSubTypeName: array[0..8] of string = ('Generic', '8080', '8085', '6502', '6502U', '65C02R', '65C02W', '8080U', '8085U');

type

  { TProcessorUnitBase }

  TProcessorUnitBase = class(TDevice)
  private
    FTraceOn: boolean;
  public
    function GetCPUInfo: RCPUInfo; virtual; abstract;
    function GetCPUStatus: RCPUStatus; virtual; abstract;
    function GetCPUState: ECPUState; virtual; abstract;
    procedure SetCPUState(const aState: ECPUState); virtual; abstract;
    function GetCPUOpers: int64; virtual; abstract;
    function GetCPUCycles: int64; virtual; abstract;
  public
    function ReadMemoryCall(const address: iSize16): iSize8; virtual; abstract;
    function ReadMemoryByte(const address: iSize16): iSize8; virtual; abstract;
    function RunCPU(var addr: iSize16; steps: integer = -1): integer; virtual; abstract;
    procedure SoftResetCPU; virtual; abstract;
    procedure ResetCPU; virtual; abstract;
    function DisassembleCPU(var addr: iSize16; const endAddr: iSize16; instList: TInstructionList; memMap: TMemoryMap; steps: integer = -1): integer; virtual; abstract;
  protected
    procedure Reset; virtual;
  public
    procedure logTrace(Msg: string);
    procedure Trace(const traceOn: boolean); virtual;
    function CreateCPMToolkit(const aTerm: ITerminal): TToolkitCPM; virtual;
    function AddBreakPoint(const addr: integer; call: BreakPointHook): TBreakPoint; virtual; abstract;
    function AddCodeHook(const addr: integer; call: CodeHookCall): TCodeHook; virtual; abstract;
  public
    property Info: RCPUInfo read GetCPUInfo;
    property CPUStatus: RCPUStatus read GetCPUStatus;
    property CPUState: ECPUState read GetCPUState write SetCPUState;
    property Opers: int64 read GetCPUOpers;
    property Cycles: int64 read GetCPUCycles;
  end;

  TCPUModel = (cpu8080, cpu8085, cpu6502, cpu6502U, cpu65C02WDC, cpu65C02Rockwell, cpu8080U, cpu8085U);

const
  CPUModelName: array[TCPUModel] of string = (
    '8080',
    '8085',
    '6502',
    '6502 (undocumented)',
    '65C02',
    '65C02 (Rockwell)',
    '8080 (undocumented)',
    '8085 (undocumented)'
    );

type
  { TProcessorUnit }

  generic TProcessorUnit<CPUType> = class(TProcessorUnitBase)
  public
    cpu: CPUType;
  private
    FMMU: TMMUUnit;
  public
    halt: boolean;
  public
    constructor Create(aHub: TDeviceHub; aMMU: TMMUUnit);
    destructor Destroy; override;
    function GetCPUInfo: RCPUInfo; override;
    function GetCPUStatus: RCPUStatus; override;
    function GetCPUState: ECPUState; override;
    procedure SetCPUState(const aState: ECPUState); override;
    function GetCPUOpers: int64; override;
    function GetCPUCycles: int64; override;
    function ReadMemoryCall(const address: iSize16): iSize8; override;
    function ReadMemoryByte(const address: iSize16): iSize8; override;
    function RunCPU(var addr: iSize16; steps: integer = -1): integer; override;
    procedure SoftResetCPU; override;
    procedure ResetCPU; override;
    function DisassembleCPU(var addr: iSize16; const endAddr: iSize16; instList: TInstructionList; memMap: TMemoryMap; steps: integer = -1): integer; override;
  public
    procedure WriteMemoryCall(const address: iSize16; const val: iSize8);
  protected
    procedure Reset; override;
    procedure CopyBlock(const srcBank, dstBank: BlockRange);
    procedure RegisterWrite(const reg: RegisterNum; const p: RegisterValue); virtual;
    function RegisterRead(const reg: RegisterNum): RegisterValue; virtual;
  protected
    function SignalReset(const p1, p2: SignalValue): SignalValue; override;
  public
    procedure TraceCPU(const aTrace: RCPUStatus); virtual;
    function AddBreakPoint(const addr: integer; call: BreakPointHook): TBreakPoint; override;
    function AddCodeHook(const addr: integer; call: CodeHookCall): TCodeHook; override;
  end;

  { T8080ProcessorUnit }

  T8080ProcessorUnit = class(specialize TProcessorUnit<TCPU_8080>)
  public
    constructor Create(aHub: TDeviceHub; aMMU: TMMUUnit);
    function ReadIOCall(const address: byte): byte;
    procedure WriteIOCall(const address: byte; const val: byte);
    procedure HaltCall;
    function CreateCPMToolkit(const aTerm: ITerminal): TToolkitCPM; override;
  protected
    procedure Reset; override;
  end;

  { T8085ProcessorUnit }

  T8085ProcessorUnit = class(T8080ProcessorUnit)
  public
    constructor Create(aHub: TDeviceHub; aMMU: TMMUUnit);
  end;

  { T8085UProcessorUnit }

  T8085UProcessorUnit = class(T8085ProcessorUnit)
  public
    constructor Create(aHub: TDeviceHub; aMMU: TMMUUnit);
  end;

  { T8080UProcessorUnit }

  T8080UProcessorUnit = class(T8080ProcessorUnit)
  public
    constructor Create(aHub: TDeviceHub; aMMU: TMMUUnit);
  end;

  { T6502ProcessorUnit }

  T6502ProcessorUnit = class(specialize TProcessorUnit<TCPU_6502>)
  public
    constructor Create(aHub: TDeviceHub; aMMU: TMMUUnit; mode: E6502Family);
    procedure HaltCall;
  protected
    procedure Reset; override;
  end;

function CreateProcessorUnit(aHub: TDeviceHub; aMMU: TMMUUnit; const aModel: TCPUModel): TProcessorUnitBase;
function TryParseCPUModel(const aName: string; out aModel: TCPUModel): boolean;
function CreateProcessorUnitByName(aHub: TDeviceHub; aMMU: TMMUUnit; const aName: string; out aUnit: TProcessorUnitBase): boolean;

implementation

{ TProcessorUnitBase }

procedure TProcessorUnitBase.Reset;
begin

end;

procedure TProcessorUnitBase.logTrace(Msg: string);
var
  PMessage: pchar;
begin
  if MessageHandler = 0 then begin
    Exit;
  end;
  PMessage := StrAlloc(Length(Msg) + 1);
  StrCopy(PMessage, PChar(Msg));
  PostMessage(MessageHandler, WM_CPU_TRACE, WParam(PMessage), 0);
  DbgOutThreadLog(Msg + chr(13));
end;

procedure TProcessorUnitBase.Trace(const traceOn: boolean);
begin
  FTraceon := traceOn;
end;

function TProcessorUnitBase.CreateCPMToolkit(const aTerm: ITerminal): TToolkitCPM;
begin
  Result := nil;
end;

{ T8080ProcessorUnit }

constructor T8080ProcessorUnit.Create(aHub: TDeviceHub; aMMU: TMMUUnit);
begin
  inherited Create(aHub, aMMU);
  devDef.conf.devSubType := DU_CPU_8080;
  cpu := TCPU_8080.Create;
  with TCPU_8080(cpu) do begin
    ReadMem := @ReadMemoryCall;
    WriteMem := @WriteMemoryCall;
    ReadIO := @ReadIOCall;
    WriteIO := @WriteIOCall;
    OnHalt := @HaltCall;
    if FMMU <> nil then begin
      MemPages := FMMU.PageTable;
    end;
  end;
  Trace(False);
end;


function T8080ProcessorUnit.ReadIOCall(const address: byte): byte;
begin
  Result := 0;
end;

procedure T8080ProcessorUnit.WriteIOCall(const address: byte; const val: byte);
begin

end;

procedure T8080ProcessorUnit.HaltCall;
begin
  halt := True;
end;

function T8080ProcessorUnit.CreateCPMToolkit(const aTerm: ITerminal): TToolkitCPM;
begin
  Result := TToolkitCPM.Create(TCPU_8080(cpu), aTerm);
end;

procedure T8080ProcessorUnit.Reset;
begin
  inherited Reset;
  cpu.Reset;
end;

{ T8085ProcessorUnit }

constructor T8085ProcessorUnit.Create(aHub: TDeviceHub; aMMU: TMMUUnit);
begin
  inherited Create(aHub, aMMU);
  cpu.Free;
  devDef.conf.devSubType := DU_CPU_8085;
  cpu := TCPU_8085.Create;
  with TCPU_8085(cpu) do begin
    ReadMem := @ReadMemoryCall;
    WriteMem := @WriteMemoryCall;
    ReadIO := @ReadIOCall;
    WriteIO := @WriteIOCall;
    OnHalt := @HaltCall;
    if FMMU <> nil then begin
      MemPages := FMMU.PageTable;
    end;
  end;
  Trace(False);
end;

{ T8085UProcessorUnit }

constructor T8085UProcessorUnit.Create(aHub: TDeviceHub; aMMU: TMMUUnit);
begin
  inherited Create(aHub, aMMU);
  cpu.Free;
  devDef.conf.devSubType := DU_CPU_8085U;
  cpu := TCPU_8085U.Create;
  with TCPU_8085U(cpu) do begin
    ReadMem := @ReadMemoryCall;
    WriteMem := @WriteMemoryCall;
    ReadIO := @ReadIOCall;
    WriteIO := @WriteIOCall;
    OnHalt := @HaltCall;
    if FMMU <> nil then begin
      MemPages := FMMU.PageTable;
    end;
  end;
  Trace(False);
end;

{ T8080UProcessorUnit }

constructor T8080UProcessorUnit.Create(aHub: TDeviceHub; aMMU: TMMUUnit);
begin
  inherited Create(aHub, aMMU);
  cpu.Free;
  devDef.conf.devSubType := DU_CPU_8080U;
  cpu := TCPU_8080U.Create;
  with TCPU_8080U(cpu) do begin
    ReadMem := @ReadMemoryCall;
    WriteMem := @WriteMemoryCall;
    ReadIO := @ReadIOCall;
    WriteIO := @WriteIOCall;
    OnHalt := @HaltCall;
    if FMMU <> nil then begin
      MemPages := FMMU.PageTable;
    end;
  end;
  Trace(False);
end;

{ T6502ProcessorUnit }

constructor T6502ProcessorUnit.Create(aHub: TDeviceHub; aMMU: TMMUUnit; mode: E6502Family);
begin
  inherited Create(aHub, aMMU);
  case mode of
    B6502: begin
      devDef.conf.devSubType := DU_CPU_6502;
      cpu := TCPU_6502.Create;
    end;
    U6502: begin
      devDef.conf.devSubType := DU_CPU_6502U;
      cpu := TCPU_6502U.Create;
    end;
    R65C02: begin
      devDef.conf.devSubType := DU_CPU_65C02R;
      cpu := TCPU_65C02R.Create;
    end;
    W65C02: begin
      devDef.conf.devSubType := DU_CPU_65C02W;
      cpu := TCPU_65C02.Create;
    end;
  end;
  with TCPU_6502(cpu) do begin
    ReadMem := @ReadMemoryCall;
    WriteMem := @WriteMemoryCall;
    OnHalt := @HaltCall;
    if FMMU <> nil then begin
      MemPages := FMMU.PageTable;
    end;
  end;
  Trace(False);
end;

procedure T6502ProcessorUnit.HaltCall;
begin
  halt := True;
end;

procedure T6502ProcessorUnit.Reset;
begin
  inherited Reset;
  cpu.Reset;
end;

{ TProcessingUnit }

constructor TProcessorUnit.Create(aHub: TDeviceHub; aMMU: TMMUUnit);
begin
  inherited Create;
  FMMU := aMMU;
  devDef.conf.devID := DU_CPU;
  if (aHub <> nil) then begin
    devNum := aHub.AddDevice(Self);
  end;
  devDef.regRead := @RegisterRead;
  devDef.regWrite := @RegisterWrite;
  halt := False;
end;

destructor TProcessorUnit.Destroy;
begin
  if (cpu <> nil) then begin
    cpu.Free;
    cpu := nil;
  end;
  inherited Destroy;
end;

function TProcessorUnit.GetCPUInfo: RCPUInfo;
begin
  Result := cpu.Info;
end;

function TProcessorUnit.GetCPUStatus: RCPUStatus;
begin
  Result := cpu.Status;
end;

function TProcessorUnit.GetCPUState: ECPUState;
begin
  Result := cpu.State;
end;

procedure TProcessorUnit.SetCPUState(const aState: ECPUState);
begin
  cpu.State := aState;
end;

function TProcessorUnit.GetCPUOpers: int64;
begin
  Result := cpu.Opers;
end;

function TProcessorUnit.GetCPUCycles: int64;
begin
  Result := cpu.Cycles;
end;

function TProcessorUnit.ReadMemoryByte(const address: iSize16): iSize8;
begin
  Result := ReadMemoryCall(address);
end;

function TProcessorUnit.RunCPU(var addr: iSize16; steps: integer): integer;
begin
  if FTraceOn then begin
    Result := cpu.RunDebug(addr, steps, @TraceCPU);
  end
  else begin
    Result := cpu.Run(addr, steps);
  end;
end;

procedure TProcessorUnit.SoftResetCPU;
begin
  cpu.SoftReset;
end;

procedure TProcessorUnit.ResetCPU;
begin
  cpu.Reset;
end;

function TProcessorUnit.DisassembleCPU(var addr: iSize16; const endAddr: iSize16; instList: TInstructionList; memMap: TMemoryMap; steps: integer): integer;
begin
  Result := cpu.Disassemble(addr, endAddr, instList, memMap, steps);
end;

function TProcessorUnit.ReadMemoryCall(const address: iSize16): iSize8;
begin
  Result := FMMU.readMappedMemory(address);
end;

procedure TProcessorUnit.WriteMemoryCall(const address: iSize16; const val: iSize8);
begin
  FMMU.writeMappedMemory(address, val);
end;

procedure TProcessorUnit.Reset;
begin
  logMessage(ClassName + ' SignalReset');
  // Reset MMU bank mapping and bootstrap from last ROM block.
  if (FMMU <> nil) then begin
    FMMU.ResetBanks;
  end;
  CopyBlock(ROM_END, RAM_START);
end;

procedure TProcessorUnit.CopyBlock(const srcBank, dstBank: BlockRange);
begin
  if (FMMU <> nil) then begin
    FMMU.CopyBlock(srcBank, dstBank);
  end;
end;

procedure TProcessorUnit.RegisterWrite(const reg: RegisterNum; const p: RegisterValue);
begin
  if (reg > 0) and (FMMU <> nil) then begin
    FMMU.SetPage(reg, p);
  end;
end;

function TProcessorUnit.RegisterRead(const reg: RegisterNum): RegisterValue;
begin
  if (reg > 0) and (FMMU <> nil) then begin
    Result := FMMU.GetPage(reg);
  end
  else begin
    Result := 0;
  end;
end;

function TProcessorUnit.SignalReset(const p1, p2: SignalValue): SignalValue;
begin
  Reset;
  Result := 0;
end;

procedure TProcessorUnit.TraceCPU(const aTrace: RCPUStatus);
var
  s: string;
begin
  s := CreateTrace(cpu.Info, aTrace, nil);
  logTrace(s);
end;

function TProcessorUnit.AddBreakPoint(const addr: integer; call: BreakPointHook): TBreakPoint;
begin
  Result := cpu.AddBreakPoint(addr, call);
end;

function TProcessorUnit.AddCodeHook(const addr: integer; call: CodeHookCall): TCodeHook;
begin
  Result := cpu.AddCodeHook(addr, call);
end;

function CreateProcessorUnit(aHub: TDeviceHub; aMMU: TMMUUnit; const aModel: TCPUModel): TProcessorUnitBase;
begin
  case aModel of
    cpu8080: begin
      Result := T8080ProcessorUnit.Create(aHub, aMMU);
    end;
    cpu8085: begin
      Result := T8085ProcessorUnit.Create(aHub, aMMU);
    end;
    cpu8085U: begin
      Result := T8085UProcessorUnit.Create(aHub, aMMU);
    end;
    cpu8080U: begin
      Result := T8080UProcessorUnit.Create(aHub, aMMU);
    end;
    cpu6502: begin
      Result := T6502ProcessorUnit.Create(aHub, aMMU, B6502);
    end;
    cpu6502U: begin
      Result := T6502ProcessorUnit.Create(aHub, aMMU, U6502);
    end;
    cpu65C02Rockwell: begin
      Result := T6502ProcessorUnit.Create(aHub, aMMU, R65C02);
    end;
    cpu65C02WDC: begin
      Result := T6502ProcessorUnit.Create(aHub, aMMU, W65C02);
    end;
    else begin
      Result := nil;
    end;
  end;
end;

function TryParseCPUModel(const aName: string; out aModel: TCPUModel): boolean;
var
  s: string;
begin
  s := NormalizeConfigName(aName);
  if (s = '') then begin
    Exit(False);
  end;
  if (s = '8080') or (s = 'intel8080') or (s = 't8080') or (s = 'cpu8080') then begin
    aModel := cpu8080;
    Result := True;
  end
  else if (s = '8085') or (s = 'intel8085') or (s = 't8085') or (s = 'cpu8085') then begin
    aModel := cpu8085;
    Result := True;
  end
  else if (s = '8080u') or (s = 'u8080') or (s = 'cpu8080u') or (s = 't8080u') or (s = '8080undoc') or (s = '8080undocumented') then begin
    aModel := cpu8080U;
    Result := True;
  end
  else if (s = '8085u') or (s = 'u8085') or (s = 'cpu8085u') or (s = 't8085u') or (s = '8085undoc') or (s = '8085undocumented') then begin
    aModel := cpu8085U;
    Result := True;
  end
  else if (s = '6502') or (s = 'b6502') or (s = 't6502') or (s = 'cpu6502') or (s = 'mos6502') then begin
    aModel := cpu6502;
    Result := True;
  end
  else if (s = '6502u') or (s = 'u6502') or (s = '6502undoc') or (s = '6502undocumented') then begin
    aModel := cpu6502U;
    Result := True;
  end
  else if (s = 'r65c02') or (s = '65c02r') or (s = '65c02rockwell') then begin
    aModel := cpu65C02Rockwell;
    Result := True;
  end
  else if (s = 'w65c02') or (s = '65c02w') or (s = '65c02wdc') or (s = '65c02') then begin
    aModel := cpu65C02WDC;
    Result := True;
  end
  else begin
    Result := False;
  end;
end;

function CreateProcessorUnitByName(aHub: TDeviceHub; aMMU: TMMUUnit; const aName: string; out aUnit: TProcessorUnitBase): boolean;
var
  model: TCPUModel;
begin
  aUnit := nil;
  Result := TryParseCPUModel(aName, model);
  if Result then begin
    aUnit := CreateProcessorUnit(aHub, aMMU, model);
  end;
end;

end.
