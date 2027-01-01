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

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  uDevice, uDeviceMMU, uCPU, uCPU_8080, uCPU_8080U, uCPU_8085, uCPU_8085U, uCPU_6502, uCPU_6502U,
  uCPU_65C02, uCPU_65C02R, uEmuCPM, uMisc,
  Classes, SysUtils, Generics.Collections;

const
  DU_CPU_Generic: DeviceSubType = 0;
  DU_CPU_8080: DeviceSubType = 1;
  DU_CPU_8080U: DeviceSubType = 2;
  DU_CPU_8085: DeviceSubType = 3;
  DU_CPU_8085U: DeviceSubType = 4;
  DU_CPU_6502: DeviceSubType = 5;
  DU_CPU_6502U: DeviceSubType = 6;
  DU_CPU_65C02: DeviceSubType = 7;
  DU_CPU_65C02R: DeviceSubType = 8;

  CPUSubTypeName: array[0..8] of string = (//-
    'Generic', //-
    '8080',    //-
    '8080U',   //-
    '8085',    //-
    '8085U',   //-
    '6502',    //-
    '6502U',   //-
    '65C02',   //-
    '65C02R'   //-
    );

type

  { TProcessorUnitBase }

  TProcessorUnitClass = class of TProcessorUnitBase;

  TProcessorUnitBase = class(TDevice)
  private
    FTraceOn: boolean;
    FOnTrace: TLogMessageEvent;
  public
    function GetCPUInfo: RCPUInfo; virtual; abstract;
    function GetCPUStatus: RCPUStatus; virtual; abstract;
    function GetCPUState: ECPUState; virtual; abstract;
    procedure SetCPUState(const aState: ECPUState); virtual; abstract;
    function GetCPUOpers: int64; virtual; abstract;
    function GetCPUCycles: int64; virtual; abstract;
    function GetCPUClassA: TCPU_ClassA; virtual; abstract;
  public
    function ReadMemoryCall(const address: iSize16): iSize8; virtual; abstract;
    function ReadMemoryByte(const address: iSize16): iSize8; virtual; abstract;
    function RunCPU(var addr: iSize16; steps: integer = -1; maxCycles: int64 = -1): integer; virtual; abstract;
    procedure SetIRQ(const aIndex: integer; const aActive: boolean); virtual; abstract;
    procedure SetIRQCallback(const aCall: IRQCall); virtual; abstract;
    procedure SetCycleCallback(const aInterval: int64; const aCall: CycleCall); virtual; abstract;
    procedure SetYieldCallback(const aCall: YieldCall); virtual; abstract;
    procedure SoftResetCPU; virtual; abstract;
    procedure ResetCPU; virtual; abstract;
    function GetResetAddress: iSize16; virtual; abstract;
    procedure SetResetAddress(const aAddr: iSize16); virtual; abstract;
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
    property ResetAddress: iSize16 read GetResetAddress write SetResetAddress;
    property OnTrace: TLogMessageEvent read FOnTrace write FOnTrace;
  end;

  TCPUFactory = class
  private
  class var FMap: specialize TDictionary<string, TProcessorUnitClass>;
    class constructor Create;
    class destructor Destroy;
  public
    class procedure RegisterClass(const AName: string; AClass: TProcessorUnitClass);
    class function Get(const AName: string): TProcessorUnitClass;
    class function IsValid(const AName: string): boolean;
    class function TryCreate(const AName: string; out AInstance: TProcessorUnitBase): boolean;
  end;

type
  TCPUModel = (cpu8080, cpu8080U, cpu8085, cpu8085U, cpu6502, cpu6502U, cpu65C02, cpu65C02Rockwell);

const
  CPUModelName: array[TCPUModel] of string = (
    '8080',
    '8080 (undocumented)',
    '8085',
    '8085 (undocumented)',
    '6502',
    '6502 (undocumented)',
    '65C02',
    '65C02 (Rockwell)'
    );

type
  { TProcessorUnit }

  generic TProcessorUnit<CPUType> = class(TProcessorUnitBase)
  public
    cpu: CPUType;
  private
    FMMU: TMMUUnit;
  protected
    property MMU: TMMUUnit read FMMU;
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
    function GetCPUClassA: TCPU_ClassA; override;
    function ReadMemoryCall(const address: iSize16): iSize8; override;
    function ReadMemoryByte(const address: iSize16): iSize8; override;
    function RunCPU(var addr: iSize16; steps: integer = -1; maxCycles: int64 = -1): integer; override;
    procedure SetIRQ(const aIndex: integer; const aActive: boolean); override;
    procedure SetIRQCallback(const aCall: IRQCall); override;
    procedure SetCycleCallback(const aInterval: int64; const aCall: CycleCall); override;
    procedure SetYieldCallback(const aCall: YieldCall); override;
    procedure SoftResetCPU; override;
    procedure ResetCPU; override;
    function GetResetAddress: iSize16; override;
    procedure SetResetAddress(const aAddr: iSize16); override;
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

  { T80xxProcessorUnit }

  T80xxProcessorUnit = class(specialize TProcessorUnit<TCPU_8080>)
  public
    constructor Create(aHub: TDeviceHub; aMMU: TMMUUnit; mode: E80xxFamily);
    function ReadIOCall(const address: byte): byte;
    procedure WriteIOCall(const address: byte; const val: byte);
    procedure HaltCall;
    function CreateCPMToolkit(const aTerm: ITerminal): TToolkitCPM; override;
    procedure ResetCPU; override;
  protected
    procedure ApplyInitialStackPointer;
    procedure Reset; override;
  end;

  { T65xxProcessorUnit }

  T65xxProcessorUnit = class(specialize TProcessorUnit<TCPU_6502>)
  public
    constructor Create(aHub: TDeviceHub; aMMU: TMMUUnit; mode: E65xxFamily);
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
begin
  if Assigned(FOnTrace) then begin
    FOnTrace(Msg);
  end;
end;

procedure TProcessorUnitBase.Trace(const traceOn: boolean);
begin
  FTraceon := traceOn;
end;

function TProcessorUnitBase.CreateCPMToolkit(const aTerm: ITerminal): TToolkitCPM;
begin
  Result := nil;
end;

{ TCPUFactory }

class constructor TCPUFactory.Create;
begin
  FMap := specialize TDictionary<string, TProcessorUnitClass>.Create;
end;

class destructor TCPUFactory.Destroy;
begin
  FMap.Free;
end;

class procedure TCPUFactory.RegisterClass(const AName: string; AClass: TProcessorUnitClass);
begin
  FMap.AddOrSetValue(AName, AClass);
end;

class function TCPUFactory.Get(const AName: string): TProcessorUnitClass;
begin
  Result := FMap[AName];
end;

class function TCPUFactory.IsValid(const AName: string): boolean;
begin
  Result := FMap[AName] <> nil;
end;

class function TCPUFactory.TryCreate(const AName: string; out AInstance: TProcessorUnitBase): boolean;
var
  FoundClass: TProcessorUnitClass;
begin
  Result := FMap.TryGetValue(AName, FoundClass);
  if Result then begin
    AInstance := FoundClass.Create;
  end
  else begin
    AInstance := nil;
  end;
end;

{ T80xxProcessorUnit }

constructor T80xxProcessorUnit.Create(aHub: TDeviceHub; aMMU: TMMUUnit; mode: E80xxFamily);
begin
  inherited Create(aHub, aMMU);
  case mode of
    I8080: begin
      devDef.conf.devSubType := DU_CPU_8080;
      cpu := TCPU_8080.Create;
    end;
    U8080: begin
      devDef.conf.devSubType := DU_CPU_8080U;
      cpu := TCPU_8080U.Create;
    end;
    I8085: begin
      devDef.conf.devSubType := DU_CPU_8085;
      cpu := TCPU_8085.Create;
    end;
    U8085: begin
      devDef.conf.devSubType := DU_CPU_8085U;
      cpu := TCPU_8085U.Create;
    end;
  end;
  with TCPU_8080(cpu) do begin
    ReadMem := @ReadMemoryCall;
    WriteMem := @WriteMemoryCall;
    ReadIO := @ReadIOCall;
    WriteIO := @WriteIOCall;
    OnHalt := @HaltCall;
    if FMMU <> nil then begin
      ReadMemPages := FMMU.ReadPageTable;
      WriteMemPages := FMMU.WritePageTable;
      if FMMU.HasCPUAddressMap then begin
        AddressMap := @FMMU.MapCPUAddress;
      end;
      OnReset := @FMMU.ResetCPUAddressMap;
    end;
  end;
  Trace(False);
end;

function T80xxProcessorUnit.ReadIOCall(const address: byte): byte;
begin
  Result := 0;
end;

procedure T80xxProcessorUnit.WriteIOCall(const address: byte; const val: byte);
begin

end;

procedure T80xxProcessorUnit.HaltCall;
begin
  halt := True;
end;

function T80xxProcessorUnit.CreateCPMToolkit(const aTerm: ITerminal): TToolkitCPM;
begin
  Result := TToolkitCPM.Create(TCPU_8080(cpu), aTerm);
end;

procedure T80xxProcessorUnit.ApplyInitialStackPointer;
var
  sp: integer;
begin
  if (MMU = nil) then begin
    Exit;
  end;
  sp := MMU.InitialStackPointer;
  if (sp >= 0) then begin
    cpu.rSP := iSize16(sp);
  end;
end;

procedure T80xxProcessorUnit.Reset;
begin
  inherited Reset;
  cpu.Reset;
  ApplyInitialStackPointer;
end;

procedure T80xxProcessorUnit.ResetCPU;
begin
  inherited ResetCPU;
  ApplyInitialStackPointer;
end;

{ T65xxProcessorUnit }

constructor T65xxProcessorUnit.Create(aHub: TDeviceHub; aMMU: TMMUUnit; mode: E65xxFamily);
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
      devDef.conf.devSubType := DU_CPU_65C02;
      cpu := TCPU_65C02.Create;
    end;
  end;
  with TCPU_6502(cpu) do begin
    ReadMem := @ReadMemoryCall;
    WriteMem := @WriteMemoryCall;
    OnHalt := @HaltCall;
    if FMMU <> nil then begin
      ReadMemPages := FMMU.ReadPageTable;
      WriteMemPages := FMMU.WritePageTable;
      if FMMU.HasCPUAddressMap then begin
        AddressMap := @FMMU.MapCPUAddress;
      end;
      OnReset := @FMMU.ResetCPUAddressMap;
    end;
  end;
  Trace(False);
end;

procedure T65xxProcessorUnit.HaltCall;
begin
  halt := True;
end;

procedure T65xxProcessorUnit.Reset;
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

function TProcessorUnit.GetCPUClassA: TCPU_ClassA;
begin
  Result := TCPU_ClassA(cpu);
end;

function TProcessorUnit.ReadMemoryByte(const address: iSize16): iSize8;
begin
  Result := cpu.ReadMemPeek(address);
end;

function TProcessorUnit.RunCPU(var addr: iSize16; steps: integer; maxCycles: int64): integer;
begin
  if FTraceOn then begin
    Result := cpu.RunDebug(addr, steps, @TraceCPU, maxCycles);
  end
  else begin
    Result := cpu.Run(addr, steps, maxCycles);
  end;
end;

procedure TProcessorUnit.SetIRQ(const aIndex: integer; const aActive: boolean);
begin
  cpu.IRQ[aIndex] := aActive;
end;

procedure TProcessorUnit.SetIRQCallback(const aCall: IRQCall);
begin
  cpu.OnIRQ := aCall;
end;

procedure TProcessorUnit.SetCycleCallback(const aInterval: int64; const aCall: CycleCall);
begin
  cpu.SetCycleCallback(aInterval, aCall);
end;

procedure TProcessorUnit.SetYieldCallback(const aCall: YieldCall);
begin
  cpu.OnYield := aCall;
end;

procedure TProcessorUnit.SoftResetCPU;
begin
  cpu.SoftReset;
end;

procedure TProcessorUnit.ResetCPU;
begin
  cpu.Reset;
end;

function TProcessorUnit.GetResetAddress: iSize16;
begin
  Result := cpu.ResetAddress;
end;

procedure TProcessorUnit.SetResetAddress(const aAddr: iSize16);
begin
  cpu.ResetAddress := aAddr;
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
      Result := T80xxProcessorUnit.Create(aHub, aMMU, I8080);
    end;
    cpu8080U: begin
      Result := T80xxProcessorUnit.Create(aHub, aMMU, U8080);
    end;
    cpu8085: begin
      Result := T80xxProcessorUnit.Create(aHub, aMMU, I8085);
    end;
    cpu8085U: begin
      Result := T80xxProcessorUnit.Create(aHub, aMMU, U8085);
    end;
    cpu6502: begin
      Result := T65xxProcessorUnit.Create(aHub, aMMU, B6502);
    end;
    cpu6502U: begin
      Result := T65xxProcessorUnit.Create(aHub, aMMU, U6502);
    end;
    cpu65C02: begin
      Result := T65xxProcessorUnit.Create(aHub, aMMU, W65C02);
    end;
    cpu65C02Rockwell: begin
      Result := T65xxProcessorUnit.Create(aHub, aMMU, R65C02);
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
    Result := False;
  end
  else if (s = '8080') or (s = 'intel8080') or (s = 't8080') or (s = 'cpu8080') then begin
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
    aModel := cpu65C02;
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

initialization
end.
