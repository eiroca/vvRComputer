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
{$INLINE ON}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  uDevice, uDeviceMMU, uCPU_8080, uDeviceCPU;

type
  { TTestProbeDevice - exposes protected TDevice command handling for tests }

  TTestProbeDevice = class(TDevice)
  private
    FQueuedWriteReg: RegisterNum;
    FQueuedWriteVal: RegisterValue;
  protected
    function HandleRead(const reg: RegisterNum): RegisterValue;
    procedure HandleWrite(const reg: RegisterNum; const val: RegisterValue);
  public
    constructor Create;
    procedure DoTask; override;
    function QueuedRead(reg: RegisterNum): RegisterValue;
    procedure QueuedWrite(reg: RegisterNum; val: RegisterValue);
    property LastWriteReg: RegisterNum read FQueuedWriteReg;
    property LastWriteVal: RegisterValue read FQueuedWriteVal;
  end;

  { TTestProcessorUnit - observes reset completion }

  TTestProcessorUnit = class(T80xxProcessorUnit)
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
    fMMU: TBankedMMUUnit;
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
    procedure TestMMU64KMemory;
  end;

implementation

const
  MMU_SLOT: DeviceRange = 0;

  { TTestProbeDevice }

constructor TTestProbeDevice.Create;
begin
  inherited Create;
  FreeOnTerminate := False;
  devDef.regRead := @HandleRead;
  devDef.regWrite := @HandleWrite;
  Start;
end;

procedure TTestProbeDevice.DoTask;
begin
  Sleep(1);
end;

function TTestProbeDevice.HandleRead(const reg: RegisterNum): RegisterValue;
begin
  Result := $A000 + reg;
end;

procedure TTestProbeDevice.HandleWrite(const reg: RegisterNum; const val: RegisterValue);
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
  fMMU := CreateMMUUnit(fHub, 'Generic');
  fMMU.FreeOnTerminate := False;
  fMMU.Start;
end;

procedure TTestDevice.TearDown;
var
  i: integer;
begin
  FreeAndNil(fMMU);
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
  AssertNotNull('cache block 0', fMMU.getBlock(0, False));
  AssertNotNull('RAM block 23', fMMU.getBlock(23, False));
  AssertNull('block 24 initially absent', fMMU.getBlock(24, False));
  AssertEquals('missing block read returns zero', 0, fMMU.readMemory(24, 0));

  fMMU.writeMemory(24, 0, $5A);
  AssertEquals('write to missing block is ignored', 0, fMMU.readMemory(24, 0));

  fMMU.writeMemory(0, $123, $AB);
  AssertEquals('block/offset read', $AB, fMMU.readMemory(0, $123));
  AssertEquals('linear address read', $AB, fMMU.readMemory($123));

  fMMU.writeMemory((23 shl 12) + $234, $77);
  AssertEquals('linear address write', $77, fMMU.readMemory(23, $234));

  b := fMMU.getBlock(24, True);
  AssertNotNull('created block 24', b);
  AssertEquals('created block id', 24, b.id);

  fMMU.writeMemory(24, 5, $C3);
  AssertEquals('created block read', $C3, fMMU.readMemory(24 * BlockSize + 5));
end;

procedure TTestDevice.TestLoadBIN;
var
  fileName: string;
begin
  fileName := TempFile('.bin');
  AssertFalse('missing BIN', fMMU.LoadBIN(fileName, $2000));

  WriteRawFile(fileName, [1, 2, 3, 4]);
  AssertTrue('load BIN', fMMU.LoadBIN(fileName, $2000));
  AssertEquals('BIN byte 0', 1, fMMU.readMemory($2000));
  AssertEquals('BIN byte 1', 2, fMMU.readMemory($2001));
  AssertEquals('BIN byte 2', 3, fMMU.readMemory($2002));
  AssertEquals('BIN byte 3', 4, fMMU.readMemory($2003));
  AssertEquals('BIN beyond end untouched', 0, fMMU.readMemory($2004));
end;

procedure TTestDevice.TestLoadPRG;
var
  fileName: string;
begin
  fileName := TempFile('.prg');
  AssertEquals('missing PRG', -1, fMMU.LoadPRG(fileName));

  WriteRawFile(fileName, [$00, $30]); // only load address, no payload
  AssertEquals('short PRG', -2, fMMU.LoadPRG(fileName));

  WriteRawFile(fileName, [$00, $30, $AA, $BB, $CC]);
  AssertEquals('PRG load address', $3000, fMMU.LoadPRG(fileName));
  AssertEquals('PRG byte 0', $AA, fMMU.readMemory($3000));
  AssertEquals('PRG byte 1', $BB, fMMU.readMemory($3001));
  AssertEquals('PRG byte 2', $CC, fMMU.readMemory($3002));
  AssertEquals('PRG byte 3 untouched', 0, fMMU.readMemory($3003));
end;

procedure TTestDevice.TestLoadBanks;
var
  fileName: string;
  bytes: array of byte;
  i: integer;
begin
  fileName := TempFile('.bank');
  AssertFalse('missing bank file', fMMU.LoadBanks(20, fileName));

  SetLength(bytes, 2 * BlockSize);
  FillChar(bytes[0], Length(bytes), 0);
  bytes[0] := $11;
  bytes[BlockSize - 1] := $22;
  bytes[BlockSize] := $33;
  bytes[2 * BlockSize - 1] := $44;
  WriteRawFile(fileName, bytes);
  AssertTrue('load two banks', fMMU.LoadBanks(20, fileName));
  AssertEquals('bank 20 first byte', $11, fMMU.readMemory(20, 0));
  AssertEquals('bank 20 last byte', $22, fMMU.readMemory(20, BlockSize - 1));
  AssertEquals('bank 21 first byte', $33, fMMU.readMemory(21, 0));
  AssertEquals('bank 21 last byte', $44, fMMU.readMemory(21, BlockSize - 1));

  // File size must be a multiple of one block.
  WriteRawFile(fileName, [$01, $02, $03]);
  AssertFalse('non block multiple', fMMU.LoadBanks(20, fileName));

  // Starting at the last block with more than one block must fail safely.
  SetLength(bytes, 2 * BlockSize);
  FillChar(bytes[0], Length(bytes), $EE);
  WriteRawFile(fileName, bytes);
  AssertFalse('bank boundary overflow', fMMU.LoadBanks(High(BlockRange), fileName));

  // Loading exactly the last block is still allowed.
  SetLength(bytes, BlockSize);
  FillChar(bytes[0], Length(bytes), $5A);
  WriteRawFile(fileName, bytes);
  AssertTrue('load last bank', fMMU.LoadBanks(High(BlockRange), fileName));
  for i := 0 to 3 do begin
    AssertEquals('last bank byte', $5A, fMMU.readMemory(High(BlockRange), i));
  end;
end;

procedure TTestDevice.TestRegisterAndSignal;
var
  src, dst: TBlock;
  res: RegisterValue;
begin
  fHub.WriteRegister(MMU_SLOT, REG_SRCBANK, 4);
  AssertEquals('register readback', 4, fHub.ReadRegister(MMU_SLOT, REG_SRCBANK));

  res := fHub.Signal(MMU_SLOT, MMU_SIGNAL_SCAN, $1234, 0);
  AssertEquals('scan signal echoes value', $1234, res);

  src := fMMU.getBlock(0, False);
  dst := fMMU.getBlock(1, False);
  AssertNotNull('src block', src);
  AssertNotNull('dst block', dst);
  FillChar(src.Data, SizeOf(src.Data), 0);
  FillChar(dst.Data, SizeOf(dst.Data), 0);
  src.Data[0] := $77;
  src.Data[BlockSize - 1] := $88;

  fHub.WriteRegister(MMU_SLOT, REG_SRCBANK, 0);
  fHub.WriteRegister(MMU_SLOT, REG_DSTBANK, 1);
  res := fHub.Signal(MMU_SLOT, MMU_SIGNAL_COPYBANK, MMU_CMD_COPYBANK, 0);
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
  fMMU.Wait;
  fHub.WriteRegister(MMU_SLOT, REG_BANK, 20);
  AssertEquals('set page returns block', 20, fHub.Signal(MMU_SLOT, MMU_SIGNAL_SETPAGE, 3, 0));
  AssertEquals('get page block', 20, fHub.Signal(MMU_SLOT, MMU_SIGNAL_GETPAGE, 3, 0));
  AssertEquals('unmapped page identity', 4, fHub.Signal(MMU_SLOT, MMU_SIGNAL_GETPAGE, 4, 0));
  AssertEquals('mapped page', 20, fMMU.GetPage(3));
  fHub.Reset;
  fMMU.Wait;
  AssertEquals('page reset to identity', 3, fMMU.GetPage(3));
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
    mmu.DeviceSignal(SIGNAL_RESET, 0, 0);
    AssertEquals('reset restores identity', 3, mmu.GetPage(3));
  finally
    mmu.Free;
  end;
end;

procedure TTestDevice.TestProcessorUsesMMUBanks;
var
  hub: TDeviceHub;
  mmu: TBankedMMUUnit;
  cpu: TTestProcessorUnit;
  i: integer;
begin
  hub := TDeviceHub.Create;
  mmu := TBankedMMUUnit.Create(hub);
  mmu.FreeOnTerminate := False;
  cpu := TTestProcessorUnit.Create(hub, mmu, I8080);
  cpu.FreeOnTerminate := False;
  try
    cpu.Start;
    mmu.Start;
    hub.Reset;
    i := 0;
    while (cpu.ResetCount = 0) and (i < 400) do begin
      Sleep(5);
      Inc(i);
    end;
    AssertEquals('processor reset executed', 1, cpu.ResetCount);
    AssertSame('processor device slot', cpu, hub.Device[1]);

    cpu.WriteMemoryCall($3005, $42);
    AssertEquals('CPU write uses bank 3', $42, mmu.readMemory(3, 5));

    mmu.writeMemory(20, 5, $99);
    hub.WriteRegister(1, 3, 20);
    AssertEquals('page map in MMU', 20, mmu.GetPage(3));
    AssertEquals('CPU read uses mapped bank', $99, cpu.ReadMemoryCall($3005));
    cpu.WriteMemoryCall($3005, $77);
    AssertEquals('CPU write mapped bank', $77, mmu.readMemory(20, 5));
  finally
    cpu.Free;
    mmu.Free;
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
    AssertEquals('standalone set page', 22, mmu.DeviceSignal(MMU_SIGNAL_SETPAGE, 5, 0));
    AssertEquals('standalone get page', 22, mmu.DeviceSignal(MMU_SIGNAL_GETPAGE, 5, 0));
    mmu.DeviceWriteRegister(REG_SRCBANK, 22);
    mmu.DeviceWriteRegister(REG_DSTBANK, 1);
    AssertEquals('standalone copy', SizeOf(BlockData), mmu.DeviceSignal(MMU_SIGNAL_COPYBANK, MMU_CMD_COPYBANK, 0));
    AssertEquals('standalone copied byte', $AB, mmu.readMemory($1005));
  finally
    mmu.Free;
  end;
end;

procedure TTestDevice.TestMMU64KMemory;
var
  mmu: TSimpleMMUUnit;
begin
  mmu := TSimpleMMUUnit.Create;
  mmu.FreeOnTerminate := False;
  mmu.Start;
  try
    mmu.writeMemory($1234, $5A);
    AssertEquals('64K read/write', $5A, mmu.readMemory($1234));
    AssertEquals('64K mapped read', $5A, mmu.readMappedMemory($1234));
    mmu.writeMappedMemory($2001, $A5);
    AssertEquals('64K mapped write', $A5, mmu.readMemory($2001));
    mmu.writeMemory($3000, $77);
    mmu.CopyBlock(3, 4);
    AssertEquals('64K copy block', $77, mmu.readMemory($4000));
    AssertEquals('64K page identity', 5, mmu.GetPage(5));
    mmu.SetPage(5, 2);
    AssertEquals('64K page stays identity', 5, mmu.GetPage(5));
    mmu.ResetBanks;
    AssertEquals('64K reset keeps memory', $77, mmu.readMemory($4000));
  finally
    mmu.Free;
  end;
end;

initialization
  RegisterTest(TTestDevice);

end.
