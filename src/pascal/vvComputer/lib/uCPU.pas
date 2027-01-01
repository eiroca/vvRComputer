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
unit uCPU;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  AvgLvlTree,
  Classes, SysUtils;

type
  bit = 0..1;
  nibble = 0..15;

  _8bit = bitpacked array [0..7] of bit;
  _16bit = bitpacked array [0..15] of bit;

  iSize8 = int32; // can hold a 8 bits register + overflow (9 bits min)
  iSize16 = int32; // can hold a 16 bits register + overflow (17 bits min)
  iSize32 = int64; // can hold a 32 bits register
  PSize32 = ^iSize32;

const
  TAB = #9;

const
  CPU_RUN_BATCH = 512;

const

  bit_val: array[0..31] of iSize32 = (
    %00000000000000000000000000000001, %00000000000000000000000000000010,
    %00000000000000000000000000000100, %00000000000000000000000000001000,
    %00000000000000000000000000010000, %00000000000000000000000000100000,
    %00000000000000000000000001000000, %00000000000000000000000010000000,
    %00000000000000000000000100000000, %00000000000000000000001000000000,
    %00000000000000000000010000000000, %00000000000000000000100000000000,
    %00000000000000000001000000000000, %00000000000000000010000000000000,
    %00000000000000000100000000000000, %00000000000000001000000000000000,
    %00000000000000010000000000000000, %00000000000000100000000000000000,
    %00000000000001000000000000000000, %00000000000010000000000000000000,
    %00000000000100000000000000000000, %00000000001000000000000000000000,
    %00000000010000000000000000000000, %00000000100000000000000000000000,
    %00000001000000000000000000000000, %00000010000000000000000000000000,
    %00000100000000000000000000000000, %00001000000000000000000000000000,
    %00010000000000000000000000000000, %00100000000000000000000000000000,
    %01000000000000000000000000000000, %10000000000000000000000000000000
    );

  bit_mask: array[0..31] of iSize32 = (
    %11111111111111111111111111111110, %11111111111111111111111111111101,
    %11111111111111111111111111111011, %11111111111111111111111111110111,
    %11111111111111111111111111101111, %11111111111111111111111111011111,
    %11111111111111111111111110111111, %11111111111111111111111101111111,
    %11111111111111111111111011111111, %11111111111111111111110111111111,
    %11111111111111111111101111111111, %11111111111111111111011111111111,
    %11111111111111111110111111111111, %11111111111111111101111111111111,
    %11111111111111111011111111111111, %11111111111111110111111111111111,
    %11111111111111101111111111111111, %11111111111111011111111111111111,
    %11111111111110111111111111111111, %11111111111101111111111111111111,
    %11111111111011111111111111111111, %11111111110111111111111111111111,
    %11111111101111111111111111111111, %11111111011111111111111111111111,
    %11111110111111111111111111111111, %11111101111111111111111111111111,
    %11111011111111111111111111111111, %11110111111111111111111111111111,
    %11101111111111111111111111111111, %11011111111111111111111111111111,
    %10111111111111111111111111111111, %01111111111111111111111111111111
    );

  count_of_bits: array[0..255] of iSize8 = (
    0, 1, 1, 2, 1, 2, 2, 3, 1, 2, 2, 3, 2, 3, 3, 4,
    1, 2, 2, 3, 2, 3, 3, 4, 2, 3, 3, 4, 3, 4, 4, 5,
    1, 2, 2, 3, 2, 3, 3, 4, 2, 3, 3, 4, 3, 4, 4, 5,
    2, 3, 3, 4, 3, 4, 4, 5, 3, 4, 4, 5, 4, 5, 5, 6,
    1, 2, 2, 3, 2, 3, 3, 4, 2, 3, 3, 4, 3, 4, 4, 5,
    2, 3, 3, 4, 3, 4, 4, 5, 3, 4, 4, 5, 4, 5, 5, 6,
    2, 3, 3, 4, 3, 4, 4, 5, 3, 4, 4, 5, 4, 5, 5, 6,
    3, 4, 4, 5, 4, 5, 5, 6, 4, 5, 5, 6, 5, 6, 6, 7,
    1, 2, 2, 3, 2, 3, 3, 4, 2, 3, 3, 4, 3, 4, 4, 5,
    2, 3, 3, 4, 3, 4, 4, 5, 3, 4, 4, 5, 4, 5, 5, 6,
    2, 3, 3, 4, 3, 4, 4, 5, 3, 4, 4, 5, 4, 5, 5, 6,
    3, 4, 4, 5, 4, 5, 5, 6, 4, 5, 5, 6, 5, 6, 6, 7,
    2, 3, 3, 4, 3, 4, 4, 5, 3, 4, 4, 5, 4, 5, 5, 6,
    3, 4, 4, 5, 4, 5, 5, 6, 4, 5, 5, 6, 5, 6, 6, 7,
    3, 4, 4, 5, 4, 5, 5, 6, 4, 5, 5, 6, 5, 6, 6, 7,
    4, 5, 5, 6, 5, 6, 6, 7, 5, 6, 6, 7, 6, 7, 7, 8
    );

  parity_bit: array[0..255] of boolean = (
    True, False, False, True, False, True, True, False, False, True, True, False, True, False, False, True,
    False, True, True, False, True, False, False, True, True, False, False, True, False, True, True, False,
    False, True, True, False, True, False, False, True, True, False, False, True, False, True, True, False,
    True, False, False, True, False, True, True, False, False, True, True, False, True, False, False, True,
    False, True, True, False, True, False, False, True, True, False, False, True, False, True, True, False,
    True, False, False, True, False, True, True, False, False, True, True, False, True, False, False, True,
    True, False, False, True, False, True, True, False, False, True, True, False, True, False, False, True,
    False, True, True, False, True, False, False, True, True, False, False, True, False, True, True, False,
    False, True, True, False, True, False, False, True, True, False, False, True, False, True, True, False,
    True, False, False, True, False, True, True, False, False, True, True, False, True, False, False, True,
    True, False, False, True, False, True, True, False, False, True, True, False, True, False, False, True,
    False, True, True, False, True, False, False, True, True, False, False, True, False, True, True, False,
    True, False, False, True, False, True, True, False, False, True, True, False, True, False, False, True,
    False, True, True, False, True, False, False, True, True, False, False, True, False, True, True, False,
    False, True, True, False, True, False, False, True, True, False, False, True, False, True, True, False,
    True, False, False, True, False, True, True, False, False, True, True, False, True, False, False, True
    );

  bool_bit: array[boolean] of iSize8 = (0, 1);
  bool_not: array[boolean] of iSize8 = (1, 0);
  bool_bit8: array[boolean] of iSize8 = (0, $80);

  endian_offset: array[boolean, 0..1] of iSize8 = ((1, 0), (0, 1));

type
  OpcodeCall = procedure() of object;

  EGroup = (arith, branch, control, Data, logic, stack);
  EMode = (
    abs,
    abs_idx,
    abs_idx_ind,
    abs_ind,
    dp,
    dp_idx,
    dp_idx_ind,
    dp_ind,
    dp_ind_idx,
    dp_rel,
    imm,
    imp,
    ind_reg,
    reg,
    rel
    );

  TFlags = bitpacked array[0..31] of boolean;

  TMemoryPageMap = array[0..15] of pbyte;
  PMemoryPageMap = ^TMemoryPageMap;

  PCPUInfo = ^RCPUInfo;

  RCPUInfo = record
    dataSize: integer;
    addrSize: integer;
    PCreg: integer;
    numRegs: integer;
    regsName: array of string;
    regsSize: array of integer;
    numFlags: integer;
    flagsName: array of string;
    numExtras: integer;
    extrasName: array of string;
    extrasSize: array of integer;
    littleEndian: boolean;
    numIRQs: integer;
    IRQsName: array of string;
    IRQsNMI: array of boolean;
  end;

  POpcode = ^ROpcode;

  ROpcode = record
    code: OpcodeCall;
    inst: string;
    fmt: string;
    group: EGroup;
    mode: EMode;
    len: integer;
    cycle: integer;
  end;

  TMaskedIRQs = packed record
    case boolean of
      True: (masked: bitpacked array[0..31] of boolean);
      False: (status: DWord);
  end;

  TActiveIRQs = packed record
    case boolean of
      True: (active: bitpacked array[0..31] of boolean);
      False: (status: DWord);
  end;

  PInstruction = ^RInstuction;

  RInstuction = record
    def: POpcode;
    addr: iSize32;
    opcode: iSize32;
    operand: iSize32;
  end;

  PCPUStatus = ^RCPUStatus;

  RCPUStatus = record
    instr: PInstruction;
    regs: array of iSize32;
    extras: array of iSize32;
    flags: TFlags;
    IntEnabled: boolean;
    irqs_active: TActiveIRQs;
    irqs_masked: TMaskedIRQs;
  end;


type
  { InstructionList }

  TInstructionList = class(TList, IFPObserver)
  public
    constructor Create;
    destructor Destroy; override;
  private
    procedure FPOObservedChanged(ASender: TObject; Operation: TFPObservedOperation; Data: Pointer);
  end;

  { Memory Map }

  EMemoryUsage = (mCode, mData, refCode, refData);
  AMemoryUsage = set of EMemoryUsage;

  PMemoryArea = ^RMemoryArea;

  RMemoryArea = record
    addrStart: iSize32;
    len: iSize32;
    usage: AMemoryUsage;
  end;

  TMemoryMap = class(TAvgLvlTree)
  public
    constructor Create;
  public
    procedure DisposeNode(ANode: TAvgLvlTreeNode); override;
  public
    procedure Pack();
    function FindArea(const addr: iSize32): PMemoryArea;
    procedure AddCode(const addr: iSize32; const aLen: integer);
    procedure AddRef(const addr: iSize32; const aType: AMemoryUsage; const aLen: integer = 0);
  end;

type

  ECPUState = (active, stop, wait);

  { TCPU }

  HaltCall = procedure() of object;
  TraceCall = procedure(const trace: RCPUStatus) of object;
  IRQCall = procedure(const irq: integer) of object;
  CycleCall = procedure(const cycles: int64) of object;

  BreakPointHook = function(): boolean of object;
  CodeHookCall = function(var opcode: iSize8): boolean of object;
  { Called at the end of each instruction batch. Return False to stop Run/RunDebug. }
  YieldCall = function(): boolean of object;
  { Optional validity check used while disassembling a memory range. }
  TCPUValidRangeCall = function(const addr: iSize32; const len: integer): boolean of object;

  { TBreakPoint }

  TBreakPoint = class
    addr: uint32;
    call: BreakPointHook;
    constructor Create(aAddr: uint32; aCall: BreakPointHook);
  end;

  { TCodeHook }

  TCodeHook = class
    addr: uint32;
    call: CodeHookCall;
    constructor Create(aAddr: uint32; aCall: CodeHookCall);
  end;

  generic TCPU<RegType, AddrType> = class(IFPObserver)
  private
    procedure FPOObservedChanged(ASender: TObject; Operation: TFPObservedOperation; Data: Pointer);
  private
    // Emulator hooks
    FHaltEvent: HaltCall;
    FBreakPoints: array of TBreakPoint;
    FBreakPointBits: array of byte;
    FHasBreakPoints: boolean;
    FCodeHooks: array of TCodeHook;
    FCodeHookBits: array of byte;
    FHasCodeHooks: boolean;
    FOnIRQ: IRQCall;
    FOnCycle: CycleCall;
    FOnYield: YieldCall;
    FCycleInterval: int64;
    FNextCycleCall: int64;
  protected
    // Emulator data
    OpCodes: array of ROpcode;
    FOpers: int64;
    FCycles: int64;
  protected
    FState: ECPUState;
    FIRQAllowed: boolean;
    FInfo: RCPUInfo;
    FStatus: RCPUStatus;
    FLastInstr: RInstuction;
    FActiveIRQs: TActiveIRQs;
    FMaskedIRQs: TMaskedIRQs;
  protected
    // CPU status & Regs
    F: TFlags;
    PC: AddrType;
    procedure WriteFlag(i: integer; v: boolean); inline;
    function GetFlag(i: integer): boolean; inline;
    function GetResetAddress(): AddrType; virtual;
    procedure SetResetAddress(const addr: AddrType); virtual;
  public
    constructor Create;
  protected
    function CheckIRQs(): boolean; virtual;
    procedure DoIRQ(int: integer); virtual;
    procedure DoFirstIRQ();
    procedure ClearIRQ(int: integer);
    function FindBreakPoint(const addr: AddrType): TBreakPoint; inline;
    function HandleBreakPoint(const addr: AddrType): boolean; inline;
    function HasBreakPoints: boolean; inline;
    function HasBreakPointAt(const addr: AddrType): boolean; inline;
    function FindCodeHook(const addr: AddrType): TCodeHook; inline;
    function HandleCodeHook(const addr: AddrType; var opcode: iSize8): boolean; inline;
    function HasCodeHooks: boolean; inline;
    function HasCodeHookAt(const addr: AddrType): boolean; inline;
    procedure CheckCycleCallback(); inline;
  protected // Abstract
    procedure UpdateCPUInfo; virtual; abstract;
    procedure UpdateCPUStatus(fillExtra: boolean = True); virtual; abstract;
    function ExecuteOpcode: POpcode; virtual; abstract;
    procedure DecodeInst(var addr: AddrType; var inst: RInstuction; incAddr: boolean = True); virtual; abstract;
  protected // property Getter/Setter
    procedure SetIRQ(int: integer; active: boolean);
    function GetCPUStatus: RCPUStatus;
  public // events
    property OnHalt: HaltCall read FHaltEvent write FHaltEvent;
    property OnIRQ: IRQCall read FOnIRQ write FOnIRQ;
    property OnYield: YieldCall read FOnYield write FOnYield;
  public // properties
    property State: ECPUState read FState write FState;
    property IRQAllowed: boolean read FIRQAllowed write FIRQAllowed;
    property Info: RCPUInfo read FInfo;
    property Status: RCPUStatus read GetCPUStatus;
  public
    property IRQ[i: integer]: boolean write setIRQ;
    property rF[i: integer]: boolean read GetFlag write WriteFlag;
    property rPC: AddrType read PC write PC;
  public // Commands
    procedure SetCycleCallback(const aInterval: int64; const aCall: CycleCall);
    procedure Reset(); virtual;
    procedure SoftReset(); virtual;
    function Run(var addr: AddrType; steps: integer = -1; maxCycles: int64 = -1): integer; virtual;
    function RunDebug(var addr: AddrType; steps: integer = -1; traceCall: TraceCall = nil; maxCycles: int64 = -1): integer; virtual;
    function Disassemble(var addr: AddrType; const endAddr: AddrType; instList: TInstructionList; memMap: TMemoryMap; steps: integer = -1; validCall: TCPUValidRangeCall = nil): integer;
  public // Debug /Hooks
    procedure ClearBreakPoints();
    function AddBreakPoint(const addr: AddrType; call: BreakPointHook): TBreakPoint;
    procedure ClearCodeHooks();
    function AddCodeHook(const addr: AddrType; call: CodeHookCall): TCodeHook;
  public
    property ResetAddress: AddrType read GetResetAddress write SetResetAddress;
    property Opers: int64 read FOpers;
    property Cycles: int64 read FCycles;
  end;


type
  { TCPU_ClassA - 16 bits data address}

  Read8Memory16Call = function(const address: iSize16): iSize8 of object;
  Write8Memory16Call = procedure(const address: iSize16; const val: iSize8) of object;
  AddressMapCall = function(const address: iSize16): iSize16 of object;
  CPUResetCall = procedure() of object;

  TCPU_ClassA = class(specialize TCPU<iSize8, iSize16>)
    // 8 bits data bus
    // 16 bits address bus
  private
    // Emulator hooks
    FResetAddress: iSize16;
    FReadMem: Read8Memory16Call;
    FWriteMem: Write8Memory16Call;
    FReadMemPages: PMemoryPageMap;
    FWriteMemPages: PMemoryPageMap;
    FAddressMap: AddressMapCall;
    FOnReset: CPUResetCall;
    procedure SetReadMemPages(aValue: PMemoryPageMap);
    procedure SetWriteMemPages(aValue: PMemoryPageMap);
  protected
    procedure NotifyReset; inline;
    function ReadMemFast(const address: iSize16): iSize8; inline;
    procedure WriteMemFast(const address: iSize16; const val: iSize8); inline;
  public
    constructor Create;
    function ReadMemPeek(const address: iSize16): iSize8; inline;
    property ReadMemPages: PMemoryPageMap read FReadMemPages write SetReadMemPages;
    property WriteMemPages: PMemoryPageMap read FWriteMemPages write SetWriteMemPages;
    property ReadMem: Read8Memory16Call read FReadMem write FReadMem;
    property WriteMem: Write8Memory16Call read FWriteMem write FWriteMem;
    property AddressMap: AddressMapCall read FAddressMap write FAddressMap;
    property OnReset: CPUResetCall read FOnReset write FOnReset;
    function GetResetAddress(): iSize16; override;
    procedure SetResetAddress(const addr: iSize16); override;
  public
    function ExecuteOpcode: POpcode; override;
    procedure DecodeInst(var addr: iSize16; var inst: RInstuction; incAddr: boolean = True); override;
  end;

implementation

var
  EmptyMemPageMap: TMemoryPageMap;

{ TMemoryMap }
function AddressSorter(d1, d2: Pointer): integer;
var
  m1, m2: PMemoryArea;
  r: integer;
begin
  m1 := PMemoryArea(d1);
  m2 := PMemoryArea(d2);
  r := m1^.addrStart - m2^.addrStart;
  if (r = 0) then begin
    r := m1^.len - m2^.len;
  end;
  Result := r;
end;

function AddressRangeFinder(d1, d2: Pointer): integer;
var
  a1: iSize32;
  m2: PMemoryArea;
begin
  a1 := PSize32(d1)^;
  m2 := PMemoryArea(d2);
  if ((a1 = m2^.addrStart) or ((a1 > m2^.addrStart) and (a1 < (m2^.addrStart + m2^.len)))) then begin
    Result := 0;
  end
  else begin
    Result := a1 - m2^.addrStart;
  end;
end;

function AddressExactFinder(d1, d2: Pointer): integer;
var
  a1: iSize32;
  m2: PMemoryArea;
begin
  a1 := PSize32(d1)^;
  m2 := PMemoryArea(d2);
  if (a1 = m2^.addrStart) then begin
    Result := 0;
  end
  else begin
    Result := a1 - m2^.addrStart;
  end;
end;

{ TBreakPoint }

constructor TBreakPoint.Create(aAddr: uint32; aCall: BreakPointHook);
begin
  addr := aAddr;
  call := aCall;
end;

{ TCodeHook }

constructor TCodeHook.Create(aAddr: uint32; aCall: CodeHookCall);
begin
  addr := aAddr;
  call := aCall;
end;

constructor TMemoryMap.Create;
begin
  inherited Create(@AddressSorter);
end;

procedure TMemoryMap.DisposeNode(ANode: TAvgLvlTreeNode);
begin
  if ANode = nil then begin
    inherited DisposeNode(ANode);
    Exit;
  end;
  Dispose(PMemoryArea(ANode.Data));
  inherited DisposeNode(ANode);
end;

procedure TMemoryMap.Pack();
var
  node: TAvgLvlTreeNode;
  memoryArea: PMemoryArea;
  memoryAreaOld: PMemoryArea;
  usage: AMemoryUsage;
  usageOld: AMemoryUsage;
  unused: TList;
  i: integer;
  newBlock: boolean;
begin
  memoryAreaOld := nil;
  usageOld := [];
  unused := TList.Create;
  for Node in GetEnumerator do begin
    memoryArea := PMemoryArea(Node.Data);
    usage := memoryArea^.usage;
    newBlock := (memoryAreaOld = nil);
    if not newBlock and ((usageOld * [mCode, mData]) <> (usage * [mCode, mData])) then begin
      newBlock := True;
    end;
    if not newBlock and ((memoryAreaOld^.addrStart + memoryAreaOld^.len) <> memoryArea^.addrStart) then begin
      newBlock := True;
    end;
    if newBlock then begin
      memoryAreaOld := memoryArea;
      usageOld := usage;
    end
    else begin
      memoryAreaOld^.len := memoryAreaOld^.len + memoryArea^.len;
      if (usage * [refCode, refData] = []) then begin
        unused.Add(node);
      end
      else begin
        memoryArea^.len := 0;
        memoryArea^.usage := memoryArea^.usage - [mCode, mData];
      end;
    end;
  end;
  for i := 0 to unused.Count - 1 do begin
    Delete(TAvgLvlTreeNode(unused[i]));
  end;
  unused.Free;
end;

function TMemoryMap.FindArea(const addr: iSize32): PMemoryArea;
var
  node: TAvgLvlTreeNode;
begin
  node := FindKey(@addr, @AddressRangeFinder);
  Result := nil;
  if (node <> nil) then begin
    Result := PMemoryArea(node.Data);
  end;
end;

procedure TMemoryMap.AddCode(const addr: iSize32; const aLen: integer);
var
  node: TAvgLvlTreeNode;
  memoryArea: PMemoryArea;
  oldArea: PMemoryArea;
begin
  new(memoryArea);
  with memoryArea^ do begin
    addrStart := addr;
    len := aLen;
    usage := [mCode];
  end;
  node := FindKey(@addr, @AddressExactFinder);
  if (node = nil) then begin
    Add(memoryArea);
  end
  else begin
    oldArea := PMemoryArea(node.Data);
    with oldArea^ do begin
      if (addrStart = addr) and ((len = 0) or (len = aLen)) then begin
        len := aLen;
        include(usage, mCode);
        dispose(memoryArea);
      end
      else begin
        Add(memoryArea);
      end;
    end;
  end;
end;

procedure TMemoryMap.AddRef(const addr: iSize32; const aType: AMemoryUsage; const aLen: integer = 0);
var
  node: TAvgLvlTreeNode;
  memoryArea: PMemoryArea;
begin
  node := FindKey(@addr, @AddressRangeFinder);
  if (node = nil) then begin
    new(memoryArea);
    with memoryArea^ do begin
      addrStart := addr;
      len := aLen;
      usage := aType;
    end;
    Add(memoryArea);
  end
  else begin
    memoryArea := PMemoryArea(node.Data);
    with memoryArea^ do begin
      usage := usage + aType;
    end;
  end;
end;

{ TInstructionList }

constructor TInstructionList.Create;
begin
  inherited;
  FPOAttachObserver(Self);
end;

destructor TInstructionList.Destroy;
begin
  inherited Destroy;
end;

procedure TInstructionList.FPOObservedChanged(ASender: TObject; Operation: TFPObservedOperation; Data: Pointer);
begin
  if (Operation = ooDeleteItem) then begin
    dispose(PInstruction(Data));
  end;
end;

{ TCPU }

function TCPU.GetCPUStatus: RCPUStatus;
begin
  UpdateCPUStatus();
  FStatus.irqs_active := FActiveIRQs;
  FStatus.irqs_masked := FMaskedIRQs;
  FStatus.IntEnabled := IRQAllowed;
  Result := FStatus;
end;

procedure TCPU.FPOObservedChanged(ASender: TObject; Operation: TFPObservedOperation; Data: Pointer);
begin
  // Breakpoints and code hooks are owned directly by TCPU.
end;

procedure TCPU.WriteFlag(i: integer; v: boolean); inline;
begin
  F[i] := v;
end;

function TCPU.GetFlag(i: integer): boolean; inline;
begin
  Result := F[i];
end;

function TCPU.GetResetAddress(): AddrType;
begin
  Result := $0000;
end;

procedure TCPU.SetResetAddress(const addr: AddrType);
begin
  ;
end;

constructor TCPU.Create;
begin
  FBreakPoints := nil;
  FBreakPointBits := nil;
  FHasBreakPoints := False;
  FCodeHooks := nil;
  FCodeHookBits := nil;
  FHasCodeHooks := False;
  FOnIRQ := nil;
  FOnCycle := nil;
  FCycleInterval := 0;
  FNextCycleCall := 0;
  UpdateCPUInfo();
  with FInfo do begin
    setLength(FStatus.regs, FInfo.numRegs);
    setLength(FStatus.extras, FInfo.numExtras);
    FillChar(FActiveIRQs, SizeOf(FActiveIRQs), 0);
    FillChar(FMaskedIRQs, SizeOf(FMaskedIRQs), 0);
  end;
end;

procedure TCPU.SetIRQ(int: integer; active: boolean);
begin
  with FInfo do begin
    if (int >= 0) and (int < numIRQs) then begin
      if (FActiveIRQs.active[int] <> active) then begin
        FActiveIRQs.active[int] := active;
      end;
    end;
  end;
end;

procedure TCPU.ClearIRQ(int: integer);
begin
  if (int >= 0) and (int < FInfo.numIRQs) then begin
    if (FActiveIRQs.active[int]) then begin
      FActiveIRQs.active[int] := False;
    end;
  end;
end;

procedure TCPU.SetCycleCallback(const aInterval: int64; const aCall: CycleCall);
begin
  FOnCycle := aCall;
  FCycleInterval := aInterval;
  if (FOnCycle <> nil) and (FCycleInterval > 0) then begin
    FNextCycleCall := FCycles + FCycleInterval;
  end
  else begin
    FNextCycleCall := 0;
  end;
end;

procedure TCPU.CheckCycleCallback(); inline;
begin
  if (FOnCycle <> nil) and (FCycleInterval > 0) then begin
    if (FNextCycleCall > FCycles + FCycleInterval) then begin
      FNextCycleCall := FCycles + FCycleInterval;
    end;
    if (FCycles >= FNextCycleCall) then begin
      FOnCycle(FCycles);
      FNextCycleCall := FCycles + FCycleInterval;
    end;
  end;
end;

function TCPU.FindBreakPoint(const addr: AddrType): TBreakPoint; inline;
var
  lo, hi, mid, Count: integer;
  a: uint32;
begin
  Result := nil;
  a := uint32(addr);
  Count := Length(FBreakPoints);
  if Count < 4 then begin
    if (Count > 0) and (FBreakPoints[0].addr = a) then begin
      Result := FBreakPoints[0];
    end
    else if (Count > 1) and (FBreakPoints[1].addr = a) then begin
      Result := FBreakPoints[1];
    end
    else if (Count > 2) and (FBreakPoints[2].addr = a) then begin
      Result := FBreakPoints[2];
    end;
    Exit;
  end;
  lo := 0;
  hi := Count;
  while lo < hi do begin
    mid := (lo + hi) shr 1;
    if FBreakPoints[mid].addr < a then begin
      lo := mid + 1;
    end
    else begin
      hi := mid;
    end;
  end;
  if (lo < Count) and (FBreakPoints[lo].addr = a) then begin
    Result := FBreakPoints[lo];
  end;
end;

function TCPU.HandleBreakPoint(const addr: AddrType): boolean; inline;
var
  BP: TBreakPoint;
begin
  Result := False;
  BP := FindBreakPoint(addr);
  if (BP <> nil) then begin
    Result := BP.call();
  end;
end;

function TCPU.HasBreakPoints: boolean; inline;
begin
  Result := FHasBreakPoints;
end;

function TCPU.HasBreakPointAt(const addr: AddrType): boolean; inline;
var
  a: uint32;
begin
  if FHasBreakPoints then begin
    a := uint32(addr) and $FFFF;
    Result := (FBreakPointBits[a shr 3] and (1 shl (a and 7))) <> 0;
  end
  else begin
    Result := False;
  end;
end;

function TCPU.FindCodeHook(const addr: AddrType): TCodeHook; inline;
var
  lo, hi, mid, Count: integer;
  a: uint32;
begin
  Result := nil;
  a := uint32(addr);
  Count := Length(FCodeHooks);
  if Count < 4 then begin
    if (Count > 0) and (FCodeHooks[0].addr = a) then begin
      Result := FCodeHooks[0];
    end
    else if (Count > 1) and (FCodeHooks[1].addr = a) then begin
      Result := FCodeHooks[1];
    end
    else if (Count > 2) and (FCodeHooks[2].addr = a) then begin
      Result := FCodeHooks[2];
    end;
    Exit;
  end;
  lo := 0;
  hi := Count;
  while lo < hi do begin
    mid := (lo + hi) shr 1;
    if FCodeHooks[mid].addr < a then begin
      lo := mid + 1;
    end
    else begin
      hi := mid;
    end;
  end;
  if (lo < Count) and (FCodeHooks[lo].addr = a) then begin
    Result := FCodeHooks[lo];
  end;
end;

function TCPU.HandleCodeHook(const addr: AddrType; var opcode: iSize8): boolean; inline;
var
  Hook: TCodeHook;
begin
  Result := True;
  Hook := FindCodeHook(addr);
  if (Hook <> nil) then begin
    Result := Hook.call(opcode);
  end;
end;

function TCPU.HasCodeHooks: boolean; inline;
begin
  Result := FHasCodeHooks;
end;

function TCPU.HasCodeHookAt(const addr: AddrType): boolean; inline;
var
  a: uint32;
begin
  if FHasCodeHooks then begin
    a := uint32(addr) and $FFFF;
    Result := (FCodeHookBits[a shr 3] and (1 shl (a and 7))) <> 0;
  end
  else begin
    Result := False;
  end;
end;

procedure TCPU.Reset();
begin
  State := active;
  PC := ResetAddress;
end;

function TCPU.CheckIRQs(): boolean;
var
  NMI: boolean;
  i: integer;
begin
  Result := False;
  if FActiveIRQs.Status = 0 then begin
    Exit;
  end;
  with FInfo do begin
    for i := 0 to numIRQs - 1 do begin
      if FActiveIRQs.active[i] then begin
        NMI := IRQsNMI[i];
        if (NMI) or ((FMaskedIRQs.masked[i] = False) and FIRQAllowed) then begin
          Result := True;
        end;
      end;
    end;
  end;
end;

procedure TCPU.DoIRQ(int: integer);
begin
  if (state = wait) then begin
    state := active;
  end;
  ClearIRQ(int);
end;

procedure TCPU.DoFirstIRQ();
var
  i: integer;
begin
  with FInfo do begin
    for i := 0 to numIRQs - 1 do begin
      if FActiveIRQs.active[i] then begin
        DoIRQ(i);
        if Assigned(FOnIRQ) then begin
          FOnIRQ(i);
        end;
        Exit;
      end;
    end;
  end;
end;

function TCPU.Run(var addr: AddrType; steps: integer = -1; maxCycles: int64 = -1): integer;
var
  batch, remaining: integer;
  running: boolean;
begin
  if state <> wait then begin
    state := active;
  end;
  Result := 0;
  PC := addr;
  if maxCycles >= 0 then begin
    Inc(maxCycles, FCycles);
  end;
  running := True;
  while running and (state <> stop) and ((steps < 0) or (Result < steps)) and ((maxCycles < 0) or (FCycles < maxCycles)) do begin
    if state = wait then begin
      if FActiveIRQs.status <> 0 then begin
        if CheckIRQs() then begin
          DoFirstIRQ();
        end;
      end;
      if state = wait then begin
        break;
      end;
    end;
    batch := CPU_RUN_BATCH;
    if steps > 0 then begin
      remaining := steps - Result;
      if remaining < batch then begin
        batch := remaining;
      end;
    end;
    repeat
      Result := (Result + 1) and $8FFFFFFF;
      if HasBreakPointAt(PC) then begin
        if HandleBreakPoint(PC) then begin
          running := False;
          break;
        end;
      end;
      if FActiveIRQs.status <> 0 then begin
        if CheckIRQs() then begin
          DoFirstIRQ();
        end;
      end;
      if state = active then begin
        if ExecuteOpcode() = nil then begin
          running := False;
          break;
        end;
      end;
      CheckCycleCallback();
      if (maxCycles >= 0) and (FCycles >= maxCycles) then begin
        break;
      end;
      Dec(batch);
    until (state <> active) or (batch = 0);
    if state = wait then begin
      break;
    end;
    if running and (state = active) and Assigned(FOnYield) then begin
      if not FOnYield() then begin
        running := False;
      end;
    end;
  end;
  addr := PC;
end;

function TCPU.RunDebug(var addr: AddrType; steps: integer = -1; traceCall: TraceCall = nil; maxCycles: int64 = -1): integer;
var
  stepOpcode: POpcode;
  stepInst: RInstuction;
  stepTraceOn: boolean;
  batch, remaining: integer;
  running: boolean;
begin
  if state <> wait then begin
    state := active;
  end;
  Result := 0;
  PC := addr;
  if maxCycles >= 0 then begin
    Inc(maxCycles, FCycles);
  end;
  running := True;
  while running and (state <> stop) and ((steps < 0) or (Result < steps)) and ((maxCycles < 0) or (FCycles < maxCycles)) do begin
    if state = wait then begin
      if FActiveIRQs.Status <> 0 then begin
        if CheckIRQs() then begin
          DoFirstIRQ();
        end;
      end;
      if state = wait then begin
        break;
      end;
    end;
    batch := CPU_RUN_BATCH;
    if steps > 0 then begin
      remaining := steps - Result;
      if remaining < batch then begin
        batch := remaining;
      end;
    end;
    repeat
      Result := (Result + 1) and $8FFFFFFF;
      if HasBreakPointAt(PC) then begin
        if HandleBreakPoint(PC) then begin
          running := False;
          break;
        end;
      end;
      stepOpcode := nil;
      stepTraceOn := Assigned(traceCall);
      if stepTraceOn then begin
        stepInst.addr := 0;
        UpdateCPUStatus();
        DecodeInst(PC, stepInst, False);
      end;
      if FActiveIRQs.Status <> 0 then begin
        if CheckIRQs() = True then begin
          DoFirstIRQ();
        end;
      end;
      if state = active then begin
        // No IRQs execute a opcode
        stepOpcode := ExecuteOpcode();
        if stepOpcode = nil then begin
          running := False;
          break;
        end;
      end;
      if stepTraceOn then begin
        if (stepOpcode <> nil) then begin
          FLastInstr := stepInst;
          FStatus.instr := @FLastInstr;
        end
        else begin
          FStatus.instr := nil;
        end;
        if Assigned(traceCall) then begin
          traceCall(FStatus);
        end;
      end;
      CheckCycleCallback();
      if (maxCycles >= 0) and (FCycles >= maxCycles) then begin
        break;
      end;
      Dec(batch);
    until (state <> active) or (batch = 0);
    if state = wait then begin
      break;
    end;
    if running and (state = active) and Assigned(FOnYield) then begin
      if not FOnYield() then begin
        running := False;
      end;
    end;
  end;
  addr := PC;
end;

constructor TCPU_ClassA.Create;
begin
  inherited Create;
  FResetAddress := $0000;
  FReadMemPages := @EmptyMemPageMap;
  FWriteMemPages := @EmptyMemPageMap;
  FAddressMap := nil;
  FOnReset := nil;
end;

procedure TCPU_ClassA.NotifyReset; inline;
begin
  if Assigned(FOnReset) then begin
    FOnReset();
  end;
end;

procedure TCPU_ClassA.SetReadMemPages(aValue: PMemoryPageMap);
begin
  if aValue <> nil then begin
    FReadMemPages := aValue;
  end
  else begin
    FReadMemPages := @EmptyMemPageMap;
  end;
end;

procedure TCPU_ClassA.SetWriteMemPages(aValue: PMemoryPageMap);
begin
  if aValue <> nil then begin
    FWriteMemPages := aValue;
  end
  else begin
    FWriteMemPages := @EmptyMemPageMap;
  end;
end;

function TCPU_ClassA.ReadMemPeek(const address: iSize16): iSize8; inline;
var
  p: pbyte;
begin
  p := FReadMemPages^[(address shr 12) and $F];
  if p <> nil then begin
    Result := p[address and $0FFF];
  end
  else begin
    Result := FReadMem(address);
  end;
end;

function TCPU_ClassA.ReadMemFast(const address: iSize16): iSize8; inline;
var
  addr: iSize16;
begin
  addr := address;
  if Assigned(FAddressMap) then begin
    addr := FAddressMap(addr);
  end;
  Result := ReadMemPeek(addr);
end;

procedure TCPU_ClassA.WriteMemFast(const address: iSize16; const val: iSize8); inline;
var
  addr: iSize16;
  p: pbyte;
begin
  addr := address;
  if Assigned(FAddressMap) then begin
    addr := FAddressMap(addr);
  end;
  p := FWriteMemPages^[(addr shr 12) and $F];
  if p <> nil then begin
    p[addr and $0FFF] := val;
  end
  else begin
    FWriteMem(addr, val);
  end;
end;

function TCPU_ClassA.GetResetAddress(): iSize16;
begin
  Result := FResetAddress;
end;

procedure TCPU_ClassA.SetResetAddress(const addr: iSize16);
begin
  FResetAddress := addr;
end;

function TCPU_ClassA.ExecuteOpcode: POpcode;
var
  opcode: iSize8;
begin
  opcode := ReadMemFast(PC);
  if HasCodeHookAt(PC) then begin
    if not HandleCodeHook(PC, opcode) then begin
      Result := nil;
      Exit;
    end;
  end;
  PC := (PC + 1) and $FFFF;
  Result := @OpCodes[opcode];
  Result^.code();
  Inc(FOpers);
end;

function TCPU.Disassemble(var addr: AddrType; const endAddr: AddrType; instList: TInstructionList; memMap: TMemoryMap; steps: integer = -1; validCall: TCPUValidRangeCall = nil): integer;
var
  inst: PInstruction;
  tmpInst: RInstuction;
  instAddr: AddrType;
  len: integer;
begin
  Result := 0;
  while (addr <= endAddr) and ((steps < 0) or (Result < steps)) do begin
    instAddr := addr;
    DecodeInst(instAddr, tmpInst, False);
    len := tmpInst.def^.len;
    if (len <= 0) then begin
      Break;
    end;
    if Assigned(validCall) and not validCall(instAddr, len) then begin
      Break;
    end;
    addr := instAddr + len;
    new(inst);
    inst^ := tmpInst;
    instList.Add(inst);
    Inc(Result);
    with inst^, def^ do begin
      memMap.AddCode(instAddr, len);
      if (Result = 1) then begin
        memMap.AddRef(instAddr, [refCode]);
      end;
      if (def^.len = 3) then begin
        if (def^.mode = EMode.abs) then begin
          if (def^.group = EGroup.branch) then begin
            memMap.AddRef(operand, [refCode]);
          end
          else if (def^.group = EGroup.Data) then begin
            memMap.AddRef(operand, [mData, refData], 1);
          end;
        end;
      end;
    end;
  end;
end;

procedure TCPU.ClearBreakPoints();
var
  i: integer;
begin
  for i := 0 to High(FBreakPoints) do begin
    FBreakPoints[i].Free;
  end;
  SetLength(FBreakPoints, 0);
  SetLength(FBreakPointBits, 0);
  FHasBreakPoints := False;
end;

function TCPU.AddBreakPoint(const addr: AddrType; call: BreakPointHook): TBreakPoint;
var
  lo, hi, mid, i, Count: integer;
  a: uint32;
begin
  if FindBreakPoint(addr) <> nil then begin
    Result := nil;
    Exit;
  end;
  Result := TBreakPoint.Create(addr, call);
  a := uint32(addr);
  Count := Length(FBreakPoints);
  lo := 0;
  hi := Count;
  while lo < hi do begin
    mid := (lo + hi) shr 1;
    if FBreakPoints[mid].addr <= a then begin
      lo := mid + 1;
    end
    else begin
      hi := mid;
    end;
  end;
  SetLength(FBreakPoints, Count + 1);
  for i := Count downto lo + 1 do begin
    FBreakPoints[i] := FBreakPoints[i - 1];
  end;
  FBreakPoints[lo] := Result;
  if Length(FBreakPointBits) = 0 then begin
    SetLength(FBreakPointBits, 8192);
  end;
  FBreakPointBits[a shr 3] := FBreakPointBits[a shr 3] or (1 shl (a and 7));
  FHasBreakPoints := True;
end;

procedure TCPU.ClearCodeHooks();
var
  i: integer;
begin
  for i := 0 to High(FCodeHooks) do begin
    FCodeHooks[i].Free;
  end;
  SetLength(FCodeHooks, 0);
  SetLength(FCodeHookBits, 0);
  FHasCodeHooks := False;
end;

function TCPU.AddCodeHook(const addr: AddrType; call: CodeHookCall): TCodeHook;
var
  lo, hi, mid, i, Count: integer;
  a: uint32;
begin
  if FindCodeHook(addr) <> nil then begin
    Result := nil;
    Exit;
  end;
  Result := TCodeHook.Create(addr, call);
  a := uint32(addr);
  Count := Length(FCodeHooks);
  lo := 0;
  hi := Count;
  while lo < hi do begin
    mid := (lo + hi) shr 1;
    if FCodeHooks[mid].addr <= a then begin
      lo := mid + 1;
    end
    else begin
      hi := mid;
    end;
  end;
  SetLength(FCodeHooks, Count + 1);
  for i := Count downto lo + 1 do begin
    FCodeHooks[i] := FCodeHooks[i - 1];
  end;
  FCodeHooks[lo] := Result;
  if Length(FCodeHookBits) = 0 then begin
    SetLength(FCodeHookBits, 8192);
  end;
  FCodeHookBits[a shr 3] := FCodeHookBits[a shr 3] or (1 shl (a and 7));
  FHasCodeHooks := True;
end;

procedure TCPU.SoftReset();
begin
  DoIRQ(0);
end;

procedure TCPU_ClassA.DecodeInst(var addr: iSize16; var inst: RInstuction; incAddr: boolean);
var
  b1: iSize16;
  b2: iSize16;
  prm: iSize16;
  len: integer;
  opcode: iSize8;
begin
  prm := 0;
  opcode := ReadMemPeek(addr);
  inst.addr := addr;
  inst.opcode := opcode;
  inst.def := @OpCodes[opcode];
  len := inst.def^.len;
  if (len = 2) then begin
    prm := ReadMemPeek(addr + 1);
  end
  else if (len = 3) then begin
    b1 := ReadMemPeek(addr + 1 + endian_offset[Info.littleEndian, 0]);
    b2 := ReadMemPeek(addr + 1 + endian_offset[Info.littleEndian, 1]);
    prm := b2 shl 8 + b1;
  end;
  if (incAddr) then begin
    addr := addr + len;
  end;
  inst.operand := prm;
end;

initialization
  assert(Sizeof(byte) = 1);
  assert(Sizeof(word) = 2);
  assert(Sizeof(cardinal) = 4);
  assert(Sizeof(integer) >= 4);
  assert(Sizeof(iSize8) > 1);
  assert(Sizeof(iSize16) > 2);
  assert(Sizeof(iSize32) >= 4);
end.
