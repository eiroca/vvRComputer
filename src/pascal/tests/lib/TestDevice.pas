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
unit TestDevice;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  uDevice, uDeviceMMU, uDeviceDCU, uDeviceCPU;

type
  { TTestProbeDevice - exposes protected TDevice command handling for tests }

  TTestProbeDevice = class(TDevice)
  private
    FQueuedWriteReg: RegisterNum;
    FQueuedWriteVal: RegisterValue;
  protected
    function HandleRead(reg: RegisterNum): RegisterValue;
    procedure HandleWrite(reg: RegisterNum; val: RegisterValue);
  public
    constructor Create;
    procedure DoTask; override;
    function QueuedRead(reg: RegisterNum): RegisterValue;
    procedure QueuedWrite(reg: RegisterNum; val: RegisterValue);
    property LastWriteReg: RegisterNum read FQueuedWriteReg;
    property LastWriteVal: RegisterValue read FQueuedWriteVal;
  end;

  { TTestProcessorUnit - observes reset completion }

  TTestProcessorUnit = class(T8080ProcessorUnit)
  private
    FResetCount: integer;
  public
    property ResetCount: integer read FResetCount;
  protected
    procedure Reset; override;
  end;

  TTestDevice = class(TTestCase)
  private
    fHub: TDeviceHub;
    fDCU: TDeviceUnit;
    fTempFiles: TStringList;
    function TempFile(const suffix: string): string;
    procedure WriteRawFile(const fileName: string; const bytes: array of byte);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestBlocksAndMemory;
    procedure TestLoadBIN;
    procedure TestLoadPRG;
    procedure TestLoadBanks;
    procedure TestRegisterAndSignal;
    procedure TestQueuedRegisterAccess;
    procedure TestPageMapping;
    procedure TestMappedMemory;
    procedure TestProcessorUsesMMUBanks;
    procedure TestMMUStandalone;
  end;

implementation

{ TTestProbeDevice }

constructor TTestProbeDevice.Create;
begin
  inherited Create;
  FreeOnTerminate := False;
  def.regRead := @HandleRead;
  def.regWrite := @HandleWrite;
  Start;
end;

procedure TTestProbeDevice.DoTask;
begin
  Sleep(1);
end;

function TTestProbeDevice.HandleRead(reg: RegisterNum): RegisterValue;
begin
  Result := $A000 + reg;
end;

procedure TTestProbeDevice.HandleWrite(reg: RegisterNum; val: RegisterValue);
begin
  FQueuedWriteReg := reg;
  FQueuedWriteVal := val;
end;

function TTestProbeDevice.QueuedRead(reg: RegisterNum): RegisterValue;
begin
  Result := DoRegisterRead(reg);
end;

procedure TTestProbeDevice.QueuedWrite(reg: RegisterNum; val: RegisterValue);
begin
  DoRegisterWrite(reg, val);
  // Queue a synchronous read behind the write to ensure the write is processed.
  DoRegisterRead(0);
end;

{ TTestProcessorUnit }

procedure TTestProcessorUnit.Reset;
begin
  inherited Reset;
  InterlockedIncrement(FResetCount);
end;

{ TTestDevice }

procedure TTestDevice.SetUp;
begin
  inherited;
  fTempFiles := TStringList.Create;
  fHub := TDeviceHub.Create;
  fDCU := TDeviceUnit.Create(fHub);
  fDCU.FreeOnTerminate := False;
  fDCU.Start;
end;

procedure TTestDevice.TearDown;
var
  i: integer;
begin
  FreeAndNil(fDCU);
  FreeAndNil(fHub);
  for i := 0 to fTempFiles.Count - 1 do begin
    DeleteFile(fTempFiles[i]);
  end;
  FreeAndNil(fTempFiles);
  inherited;
end;

function TTestDevice.TempFile(const suffix: string): string;
var
  Name: string;
begin
  Name := IncludeTrailingPathDelimiter(GetTempDir) + 'vvr_test_' + IntToStr(GetProcessID) + '_' + IntToStr(fTempFiles.Count) + suffix;
  fTempFiles.Add(Name);
  DeleteFile(Name);
  Result := Name;
end;

procedure TTestDevice.WriteRawFile(const fileName: string; const bytes: array of byte);
var
  stream: TFileStream;
begin
  stream := TFileStream.Create(fileName, fmCreate);
  try
    if Length(bytes) > 0 then begin
      stream.WriteBuffer(bytes[0], Length(bytes));
    end;
  finally
    stream.Free;
  end;
end;

procedure TTestDevice.TestBlocksAndMemory;
var
  b: TBlock;
begin
  AssertNotNull('cache block 0', fDCU.getBlock(0, False));
  AssertNotNull('RAM block 23', fDCU.getBlock(23, False));
  AssertNull('block 24 initially absent', fDCU.getBlock(24, False));
  AssertEquals('missing block read returns zero', 0, fDCU.readMemory(24, 0));

  fDCU.writeMemory(24, 0, $5A);
  AssertEquals('write to missing block is ignored', 0, fDCU.readMemory(24, 0));

  fDCU.writeMemory(0, $123, $AB);
  AssertEquals('block/offset read', $AB, fDCU.readMemory(0, $123));
  AssertEquals('linear address read', $AB, fDCU.readMemory($123));

  fDCU.writeMemory((23 shl 12) + $234, $77);
  AssertEquals('linear address write', $77, fDCU.readMemory(23, $234));

  b := fDCU.getBlock(24, True);
  AssertNotNull('created block 24', b);
  AssertEquals('created block id', 24, b.id);

  fDCU.writeMemory(24, 5, $C3);
  AssertEquals('created block read', $C3, fDCU.readMemory(24 * BlockSize + 5));
end;

procedure TTestDevice.TestLoadBIN;
var
  fileName: string;
begin
  fileName := TempFile('.bin');
  AssertFalse('missing BIN', fDCU.LoadBIN(fileName, $2000));

  WriteRawFile(fileName, [1, 2, 3, 4]);
  AssertTrue('load BIN', fDCU.LoadBIN(fileName, $2000));
  AssertEquals('BIN byte 0', 1, fDCU.readMemory($2000));
  AssertEquals('BIN byte 1', 2, fDCU.readMemory($2001));
  AssertEquals('BIN byte 2', 3, fDCU.readMemory($2002));
  AssertEquals('BIN byte 3', 4, fDCU.readMemory($2003));
  AssertEquals('BIN beyond end untouched', 0, fDCU.readMemory($2004));
end;

procedure TTestDevice.TestLoadPRG;
var
  fileName: string;
begin
  fileName := TempFile('.prg');
  AssertEquals('missing PRG', -1, fDCU.LoadPRG(fileName));

  WriteRawFile(fileName, [$00, $30]); // only load address, no payload
  AssertEquals('short PRG', -2, fDCU.LoadPRG(fileName));

  WriteRawFile(fileName, [$00, $30, $AA, $BB, $CC]);
  AssertEquals('PRG load address', $3000, fDCU.LoadPRG(fileName));
  AssertEquals('PRG byte 0', $AA, fDCU.readMemory($3000));
  AssertEquals('PRG byte 1', $BB, fDCU.readMemory($3001));
  AssertEquals('PRG byte 2', $CC, fDCU.readMemory($3002));
  AssertEquals('PRG byte 3 untouched', 0, fDCU.readMemory($3003));
end;

procedure TTestDevice.TestLoadBanks;
var
  fileName: string;
  bytes: array of byte;
  i: integer;
begin
  fileName := TempFile('.bank');
  AssertFalse('missing bank file', fDCU.LoadBanks(20, fileName));

  SetLength(bytes, 2 * BlockSize);
  FillChar(bytes[0], Length(bytes), 0);
  bytes[0] := $11;
  bytes[BlockSize - 1] := $22;
  bytes[BlockSize] := $33;
  bytes[2 * BlockSize - 1] := $44;
  WriteRawFile(fileName, bytes);
  AssertTrue('load two banks', fDCU.LoadBanks(20, fileName));
  AssertEquals('bank 20 first byte', $11, fDCU.readMemory(20, 0));
  AssertEquals('bank 20 last byte', $22, fDCU.readMemory(20, BlockSize - 1));
  AssertEquals('bank 21 first byte', $33, fDCU.readMemory(21, 0));
  AssertEquals('bank 21 last byte', $44, fDCU.readMemory(21, BlockSize - 1));

  // File size must be a multiple of one block.
  WriteRawFile(fileName, [$01, $02, $03]);
  AssertFalse('non block multiple', fDCU.LoadBanks(20, fileName));

  // Starting at the last block with more than one block must fail safely.
  SetLength(bytes, 2 * BlockSize);
  FillChar(bytes[0], Length(bytes), $EE);
  WriteRawFile(fileName, bytes);
  AssertFalse('bank boundary overflow', fDCU.LoadBanks(High(BlockRange), fileName));

  // Loading exactly the last block is still allowed.
  SetLength(bytes, BlockSize);
  FillChar(bytes[0], Length(bytes), $5A);
  WriteRawFile(fileName, bytes);
  AssertTrue('load last bank', fDCU.LoadBanks(High(BlockRange), fileName));
  for i := 0 to 3 do begin
    AssertEquals('last bank byte', $5A, fDCU.readMemory(High(BlockRange), i));
  end;
end;

procedure TTestDevice.TestRegisterAndSignal;
var
  src, dst: TBlock;
  res: RegisterValue;
begin
  fHub.WriteRegister(DCU_NUM, DCU_REG_SRC, 4);
  AssertEquals('register readback', 4, fHub.ReadRegister(DCU_NUM, DCU_REG_SRC));

  res := fHub.Signal(DCU_NUM, DCU_SIGNAL_SCAN, $1234);
  AssertEquals('scan signal echoes value', $1234, res);

  src := fDCU.getBlock(0, False);
  dst := fDCU.getBlock(1, False);
  AssertNotNull('src block', src);
  AssertNotNull('dst block', dst);
  FillChar(src.Data, SizeOf(src.Data), 0);
  FillChar(dst.Data, SizeOf(dst.Data), 0);
  src.Data[0] := $77;
  src.Data[BlockSize - 1] := $88;

  fHub.WriteRegister(DCU_NUM, DCU_REG_SRC, 0);
  fHub.WriteRegister(DCU_NUM, DCU_REG_DST, 1);
  res := fHub.Signal(DCU_NUM, DCU_SIGNAL_COPY, DCU_CMD_COPY_BANK);
  AssertEquals('copy result size', SizeOf(BlockData), res);
  AssertEquals('copy first byte', $77, dst.Data[0]);
  AssertEquals('copy last byte', $88, dst.Data[BlockSize - 1]);
end;

procedure TTestDevice.TestQueuedRegisterAccess;
var
  probe: TTestProbeDevice;
begin
  probe := TTestProbeDevice.Create;
  try
    AssertEquals('queued read reg 0', $A000, probe.QueuedRead(0));
    AssertEquals('queued read reg 5', $A005, probe.QueuedRead(5));
    probe.QueuedWrite(7, $BEEF);
    AssertEquals('queued write reg', 7, probe.LastWriteReg);
    AssertEquals('queued write val', $BEEF, probe.LastWriteVal);
  finally
    probe.Free;
  end;
end;

procedure TTestDevice.TestPageMapping;
begin
  fDCU.Wait;
  fHub.WriteRegister(DCU_NUM, REG_BANK, 20);
  AssertEquals('set page returns block', 20, fHub.Signal(DCU_NUM, MMU_SIGNAL_SETPAGE, 3));
  AssertEquals('get page block', 20, fHub.Signal(DCU_NUM, MMU_SIGNAL_GETPAGE, 3));
  AssertEquals('unmapped page identity', 4, fHub.Signal(DCU_NUM, MMU_SIGNAL_GETPAGE, 4));
  AssertEquals('mapped page', 20, fDCU.GetPage(3));
  fHub.Reset;
  fDCU.Wait;
  AssertEquals('page reset to identity', 3, fDCU.GetPage(3));
end;

procedure TTestDevice.TestMappedMemory;
var
  mmu: TBankedMMUUnit;
begin
  mmu := TBankedMMUUnit.Create;
  mmu.FreeOnTerminate := False;
  mmu.Start;
  try
    mmu.writeMemory(20, 5, $A5);
    mmu.SetPage(3, 20);
    AssertEquals('mapped read uses page bank', $A5, mmu.readMappedMemory((3 shl 12) + 5));
    mmu.writeMappedMemory((3 shl 12) + 6, $5A);
    AssertEquals('mapped write uses page bank', $5A, mmu.readMemory(20, 6));
    mmu.DeviceSignal(SIGNAL_RESET, 0);
    AssertEquals('reset restores identity', 3, mmu.GetPage(3));
  finally
    mmu.Free;
  end;
end;

procedure TTestDevice.TestProcessorUsesMMUBanks;
var
  hub: TDeviceHub;
  dcu: TDeviceUnit;
  cpu: TTestProcessorUnit;
  i: integer;
begin
  hub := TDeviceHub.Create;
  dcu := TDeviceUnit.Create(hub);
  dcu.FreeOnTerminate := False;
  cpu := TTestProcessorUnit.Create(hub, dcu);
  cpu.FreeOnTerminate := False;
  try
    cpu.Start;
    dcu.Start;
    hub.Reset;
    i := 0;
    while (cpu.ResetCount = 0) and (i < 400) do begin
      Sleep(5);
      Inc(i);
    end;
    AssertEquals('processor reset executed', 1, cpu.ResetCount);
    AssertSame('processor device slot', cpu, hub.Device[1]);

    cpu.WriteMemoryCall($3005, $42);
    AssertEquals('CPU write uses bank 3', $42, dcu.readMemory(3, 5));

    dcu.writeMemory(20, 5, $99);
    hub.WriteRegister(1, 3, 20);
    AssertEquals('page map in DCU', 20, dcu.GetPage(3));
    AssertEquals('CPU read uses mapped bank', $99, cpu.ReadMemoryCall($3005));
    cpu.WriteMemoryCall($3005, $77);
    AssertEquals('CPU write mapped bank', $77, dcu.readMemory(20, 5));
  finally
    cpu.Free;
    dcu.Free;
    hub.Free;
  end;
end;

procedure TTestDevice.TestMMUStandalone;
var
  mmu: TMMUUnit;
begin
  mmu := TBankedMMUUnit.Create;
  mmu.FreeOnTerminate := False;
  mmu.Start;
  try
    mmu.writeMemory((22 shl 12) + 5, $AB);
    AssertEquals('standalone MMU write/read', $AB, mmu.readMemory((22 shl 12) + 5));
    mmu.DeviceWriteRegister(REG_BANK, 22);
    AssertEquals('standalone set page', 22, mmu.DeviceSignal(MMU_SIGNAL_SETPAGE, 5));
    AssertEquals('standalone get page', 22, mmu.DeviceSignal(MMU_SIGNAL_GETPAGE, 5));
    mmu.DeviceWriteRegister(REG_SRCBANK, 22);
    mmu.DeviceWriteRegister(REG_DSTBANK, 1);
    AssertEquals('standalone copy', SizeOf(BlockData), mmu.DeviceSignal(MMU_SIGNAL_COPYBANK, MMU_CMD_COPYBANK));
    AssertEquals('standalone copied byte', $AB, mmu.readMemory($1005));
  finally
    mmu.Free;
  end;
end;

initialization
  RegisterTest(TTestDevice);

end.
