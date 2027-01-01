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
unit uDeviceMMU;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  uDevice, uMisc, uCPU,
  AvgLvlTree, Classes, SysUtils;

const
  BlockSize = 4096;
  MaxBlocks = 65536;

type
  BlockRange = 0..(MaxBlocks - 1);
  DataBlockRange = 0..(BlockSize - 1);
  AddressRange = 0..(65536 * BlockSize);

  PBlockRange = ^BlockRange;
  PDataBlockRange = ^DataBlockRange;
  PAddressRange = ^AddressRange;

const
  RAM_START: BlockRange = low(BlockRange);
  ROM_END: BlockRange = high(BlockRange);

type
  EBlockPerm = (pRead, pWrite);
  BlockData = array[DataBlockRange] of byte;
  BlockPerms = set of EBlockPerm;

  TBlock = class
    id: BlockRange;
    perm: BlockPerms;
    Data: BlockData;
  end;

  NumBank = 0..15;
  CPUAddress = 0..65535;

const
  MASK_BANK = %1111000000000000;
  MASK_ADDRESS = %0000111111111111;

const
  DU_MMU_64: DeviceSubType = 0;
  DU_MMU_Banked: DeviceSubType = 1;

  MMUSubTypeName: array[0..1] of string = ('64K MMU', 'Banked MMU');

  // One parameter-signal protocol compatibility:
  // SETPAGE  : p = page index (0..15), bank/block value taken from register REG_BANK
  // GETPAGE  : p = page index (0..15), returns the mapped block
  // SCAN     : p = value, echoes p back
  // COPYBANK : p = MMU_CMD_COPYBANK, source/destination in REG_SRCBANK/REG_DSTBANK
  MMU_SIGNAL_SETPAGE: SignalNum = 4;
  MMU_SIGNAL_GETPAGE: SignalNum = 5;
  MMU_SIGNAL_SCAN: SignalNum = SIGNAL_SCAN;
  MMU_SIGNAL_COPYBANK: SignalNum = SIGNAL_COPY;

  MMU_CMD_COPYBANK: SignalValue = CMD_COPY_BANK;

  REG_SRCBANK: RegisterNum = REG_SRC;
  REG_DSTBANK: RegisterNum = REG_DST;
  REG_PAGE: RegisterNum = 4;
  REG_BANK: RegisterNum = 5;

type
  { TMemory64K - 64K memory with simple I/O backing }

  TMemory64K = class
  public
    Data: array[0..65535] of byte;
    IO: array[0..255] of byte;
    constructor Create;
    procedure Clear;
    procedure LoadBytes(const addr: word; const bytes: array of byte);
    procedure SetByte(const addr: word; const val: byte);
    function GetByte(const addr: word): byte;
    function ReadMem(const address: iSize16): iSize8;
    procedure WriteMem(const address: iSize16; const val: iSize8);
    function ReadIO(const address: byte): byte;
    procedure WriteIO(const address: byte; const val: byte);
    function LoadBIN(const fileName: string; addr: integer): boolean;
    function LoadPRG(const fileName: string): integer;
  end;

  { TMMUUnit }

  TMMUUnit = class(TDevice)
  protected
    regs: array[RegisterNum] of RegisterValue;
    FReadPageTable: TMemoryPageMap;
    function GetReadPageTable: PMemoryPageMap;
    function GetWritePageTable: PMemoryPageMap; virtual;
    function GetInitialStackPointer: integer; virtual;
  public
    constructor Create;
    procedure DoTask; override;
  public
    property ReadPageTable: PMemoryPageMap read GetReadPageTable;
    property WritePageTable: PMemoryPageMap read GetWritePageTable;
    property InitialStackPointer: integer read GetInitialStackPointer;
  public
    function LoadBIN(const filename: string; addr: integer): boolean;
    function LoadPRG(const filename: string): integer;
  public
    function readMemory(const address: AddressRange): byte; virtual; abstract;
    procedure writeMemory(const address: AddressRange; const v: byte); virtual; abstract;
    function readMappedMemory(const address: AddressRange): byte; virtual;
    procedure writeMappedMemory(const address: AddressRange; const v: byte); virtual;
    procedure CopyBlock(const srcBank, dstBank: BlockRange); virtual;
    procedure ResetBanks; virtual;
    procedure SetPage(const page: NumBank; const bank: BlockRange); virtual;
    function GetPage(const page: NumBank): BlockRange; virtual;
  public
    function HasCPUAddressMap: boolean; virtual;
    function MapCPUAddress(const address: iSize16): iSize16; virtual;
    procedure ResetCPUAddressMap; virtual;
  protected
    procedure Interrupt(const id: InterruptNum); virtual;
    procedure RegisterWrite(const reg: RegisterNum; const p: RegisterValue); virtual;
    function RegisterRead(const reg: RegisterNum): RegisterValue; virtual;
    function SignalReset(const p1, p2: SignalValue): SignalValue; override;
  end;

  { TSimpleMMUUnit }

  TSimpleMMUUnit = class(TMMUUnit)
  protected
    FMemory: TMemory64K;
  public
    constructor Create;
    destructor Destroy; override;
  public
    function readMemory(const address: AddressRange): byte; override;
    procedure writeMemory(const address: AddressRange; const v: byte); override;
  end;

  { TBankedMMUUnit }

  TBankedMMUUnit = class(TMMUUnit)
  private
    blocks: TAvgLvlTree;
    cache: array[0..15] of TBlock;
    banks: array[NumBank] of BlockRange;
  public
    constructor Create(aHub: TDeviceHub = nil);
  public
    function LoadBanks(const startBank: BlockRange; const filename: string): boolean;
  public
    function readMemory(const address: AddressRange): byte; override;
    procedure writeMemory(const address: AddressRange; const v: byte); override;
    function readMappedMemory(const address: AddressRange): byte; override;
    procedure writeMappedMemory(const address: AddressRange; const v: byte); override;
  public
    function createBlock(id: BlockRange; Clear: boolean): TBlock;
    function getBlock(id: BlockRange; createIsMissing: boolean): TBlock;
    procedure writeMemory(const block: BlockRange; const offset: DataBlockRange; const v: byte); inline;
    function readMemory(const block: BlockRange; const offset: DataBlockRange): byte; inline;
    procedure UpdatePagePtr(const page: NumBank);
    procedure RefreshPageTable;
    procedure CopyBlock(const srcBank, dstBank: BlockRange); override;
    procedure ResetBanks; override;
    procedure SetPage(const page: NumBank; const bank: BlockRange); override;
    function GetPage(const page: NumBank): BlockRange; override;
  protected
    function SignalReset(const p1, p2: SignalValue): SignalValue; override;
    function SignalScan(const p1, p2: SignalValue): SignalValue; virtual;
    function SignalCopy(const p1, p2: SignalValue): SignalValue; virtual;
    function SignalSetPage(const p1, p2: SignalValue): SignalValue; virtual;
    function SignalGetPage(const p1, p2: SignalValue): SignalValue; virtual;
  end;

function IsValidMMUName(const aName: string): boolean;
function CreateMMUUnit(aHub: TDeviceHub; const aName: string): TBankedMMUUnit;

implementation

function BlockSorter(d1, d2: Pointer): integer;
var
  id1, id2: BlockRange;
begin
  id1 := TBlock(d1).id;
  id2 := TBlock(d2).id;
  Result := id1 - id2;
end;

function BlockFinder(d1, d2: Pointer): integer;
var
  id1, id2: BlockRange;
begin
  id1 := PBlockRange(d1)^;
  id2 := TBlock(d2).id;
  Result := id1 - id2;
end;

constructor TMemory64K.Create;
begin
  inherited Create;
  Clear;
end;

procedure TMemory64K.Clear;
begin
  FillChar(Data, SizeOf(Data), 0);
  FillChar(IO, SizeOf(IO), 0);
end;

procedure TMemory64K.LoadBytes(const addr: word; const bytes: array of byte);
var
  i: integer;
begin
  for i := 0 to High(bytes) do begin
    Data[(addr + i) and $FFFF] := bytes[i];
  end;
end;

procedure TMemory64K.SetByte(const addr: word; const val: byte);
begin
  Data[addr] := val;
end;

function TMemory64K.GetByte(const addr: word): byte;
begin
  Result := Data[addr];
end;

function TMemory64K.ReadMem(const address: iSize16): iSize8;
begin
  Result := Data[address and $FFFF];
end;

procedure TMemory64K.WriteMem(const address: iSize16; const val: iSize8);
begin
  Data[address and $FFFF] := val and $FF;
end;

function TMemory64K.ReadIO(const address: byte): byte;
begin
  Result := IO[address];
end;

procedure TMemory64K.WriteIO(const address: byte; const val: byte);
begin
  IO[address] := val;
end;

function TMemory64K.LoadBIN(const fileName: string; addr: integer): boolean;
var
  buf: TBytes;
  len: integer;
begin
  Result := False;
  if (addr < 0) or (addr > $FFFF) then begin
    Exit;
  end;
  if not ReadBINData(fileName, buf) then begin
    Exit;
  end;
  len := Length(buf);
  if len > ($10000 - addr) then begin
    Exit;
  end;
  if len > 0 then begin
    Move(buf[0], Data[addr], len);
  end;
  Result := True;
end;

function TMemory64K.LoadPRG(const fileName: string): integer;
var
  buf: TBytes;
  len, startAddr: integer;
begin
  Result := ReadPRGData(fileName, startAddr, buf);
  if Result < 0 then begin
    Exit;
  end;
  len := Length(buf);
  if startAddr + len > $10000 then begin
    Result := -3;
    Exit;
  end;
  if len > 0 then begin
    Move(buf[0], Data[startAddr], len);
  end;
  Result := startAddr;
end;

{ TMMUUnit }

constructor TMMUUnit.Create;
begin
  inherited Create;
  FillChar(FReadPageTable, SizeOf(FReadPageTable), 0);
  FillByte(regs, SizeOf(regs), 0);
  devDef.regRead := @RegisterRead;
  devDef.regWrite := @RegisterWrite;
  devDef.interrupt := @Interrupt;
  with devDef.conf do begin
    devID := DU_MMU;
    devSubType := DU_MMU_64;
    vendor := EIROCA;
    p0 := 0;
    p1 := 0;
    p2 := 0;
    p3 := 0;
  end;
end;

procedure TMMUUnit.DoTask;
begin
  sleep(10);
end;

function TMMUUnit.LoadBIN(const filename: string; addr: integer): boolean;
var
  Data: TBytes;
  i: integer;
begin
  Result := ReadBINData(filename, Data);
  if (Result) then begin
    for i := 0 to High(Data) do begin
      writeMemory(addr, Data[i]);
      Inc(addr);
    end;
  end;
end;

function TMMUUnit.LoadPRG(const filename: string): integer;
var
  Data: TBytes;
  addr, i: integer;
begin
  Result := ReadPRGData(filename, addr, Data);
  if (Result >= 0) then begin
    for i := 0 to High(Data) do begin
      writeMemory(addr, Data[i]);
      Inc(addr);
    end;
  end;
end;

function TMMUUnit.GetReadPageTable: PMemoryPageMap;
begin
  Result := @FReadPageTable;
end;

function TMMUUnit.GetWritePageTable: PMemoryPageMap;
begin
  Result := @FReadPageTable;
end;

procedure TMMUUnit.Interrupt(const id: InterruptNum);
begin
  logMessage(ClassName + ' Interrupt ' + IntToStr(id));
end;

function TMMUUnit.readMappedMemory(const address: AddressRange): byte;
begin
  Result := readMemory(address);
end;

procedure TMMUUnit.writeMappedMemory(const address: AddressRange; const v: byte);
begin
  writeMemory(address, v);
end;

procedure TMMUUnit.CopyBlock(const srcBank, dstBank: BlockRange);
var
  i: integer;
  srcAddr, dstAddr: AddressRange;
begin
  if (srcBank = dstBank) then begin
    Exit;
  end;
  srcAddr := AddressRange(srcBank) shl 12;
  dstAddr := AddressRange(dstBank) shl 12;
  for i := 0 to BlockSize - 1 do begin
    writeMemory(dstAddr + AddressRange(i), readMemory(srcAddr + AddressRange(i)));
  end;
end;

procedure TMMUUnit.ResetBanks;
begin
  regs[REG_PAGE] := 0;
  regs[REG_BANK] := 0;
end;

procedure TMMUUnit.SetPage(const page: NumBank; const bank: BlockRange);
begin
  // A 64K MMU has a fixed identity page mapping.
  regs[REG_PAGE] := page;
  regs[REG_BANK] := bank;
end;

function TMMUUnit.GetPage(const page: NumBank): BlockRange;
begin
  Result := page;
end;

function TMMUUnit.GetInitialStackPointer: integer;
begin
  Result := -1;
end;

function TMMUUnit.HasCPUAddressMap: boolean;
begin
  Result := False;
end;

function TMMUUnit.MapCPUAddress(const address: iSize16): iSize16;
begin
  Result := address;
end;

procedure TMMUUnit.ResetCPUAddressMap;
begin
end;

procedure TMMUUnit.RegisterWrite(const reg: RegisterNum; const p: RegisterValue);
begin
  logMessage(ClassName + ' WREG ' + IntToStr(reg) + ' <- ' + IntToStr(p));
  regs[reg] := p;
end;

function TMMUUnit.RegisterRead(const reg: RegisterNum): RegisterValue;
begin
  Result := regs[reg];
end;

function TMMUUnit.SignalReset(const p1, p2: SignalValue): SignalValue;
begin
  logMessage(ClassName + ' SignalReset');
  ResetBanks;
  Result := 0;
end;

{ TSimpleMMUUnit }

constructor TSimpleMMUUnit.Create;
var
  i: integer;
begin
  inherited Create;
  FMemory := TMemory64K.Create;
  for i := 0 to 15 do begin
    FReadPageTable[i] := @FMemory.Data[i * 4096];
  end;
end;

destructor TSimpleMMUUnit.Destroy;
begin
  FreeAndNil(FMemory);
  inherited Destroy;
end;

function TSimpleMMUUnit.readMemory(const address: AddressRange): byte;
begin
  Result := FMemory.ReadMem(address and $FFFF);
end;

procedure TSimpleMMUUnit.writeMemory(const address: AddressRange; const v: byte);
begin
  FMemory.WriteMem(address and $FFFF, v);
end;

{ TBankedMMUUnit }

constructor TBankedMMUUnit.Create(aHub: TDeviceHub);
var
  i: integer;
begin
  inherited Create;
  FillChar(banks, SizeOf(banks), 0);
  blocks := TAvgLvlTree.Create(@BlockSorter);
  // Create RAM blocks
  for i := 0 to 23 do begin
    createBlock(RAM_START + i, True);
  end;
  // Create ROM blocks
  for i := 0 to 7 do begin
    createBlock(ROM_END - i, False);
  end;
  for i := 0 to Length(cache) - 1 do begin
    cache[i] := getBlock(i, True);
    banks[i] := i;
  end;
  RefreshPageTable();
  with devDef.conf do begin
    devID := DU_MMU;
    devSubType := DU_MMU_Banked;
    vendor := EIROCA;
    p0 := 0;
    p1 := 0;
    p2 := 24; // 96KiB
    p3 := 8; // 32KiB
  end;
  devDef.signals[MMU_SIGNAL_SETPAGE] := @SignalSetPage;
  devDef.signals[MMU_SIGNAL_GETPAGE] := @SignalGetPage;
  devDef.signals[MMU_SIGNAL_COPYBANK] := @SignalCopy;
  devDef.signals[MMU_SIGNAL_SCAN] := @SignalScan;
  if (aHub <> nil) then begin
    devNum := aHub.AddDevice(Self);
  end;
end;

function TBankedMMUUnit.LoadBanks(const startBank: BlockRange; const filename: string): boolean;
var
  b: TBlock;
  DataStream: TFilestream;
  i, lenRead: integer;
  block, numBlocks: integer;
begin
  Result := FileExists(filename);
  if (Result) then begin
    try
      block := startBank;
      dataStream := TFileStream.Create(filename, fmOpenRead);
      try
        if (DataStream.Size mod BlockSize) = 0 then begin
          numBlocks := DataStream.Size div BlockSize;
          for i := 0 to numBlocks - 1 do begin
            if (block > integer(High(BlockRange))) then begin
              Result := False;
              break;
            end;
            b := getBlock(block, True);
            lenRead := DataStream.Read(b.Data, BlockSize);
            Result := (lenRead = BlockSize);
            if (not Result) then begin
              break;
            end;
            Inc(block);
          end;
        end
        else begin
          Result := False;
        end;
      finally
        DataStream.Free;
      end;
    except
      on E: Exception do begin
        Result := False;
        Exit;
      end;
    end;
  end;
end;

function TBankedMMUUnit.createBlock(id: BlockRange; Clear: boolean): TBlock;
var
  b: TBlock;
  i: integer;
begin
  b := TBlock.Create;
  b.id := id;
  b.perm := [pRead, pWrite];
  if (Clear) then begin
    FillByte(b.Data, sizeOf(b.Data), 0);
  end;
  blocks.Add(b);
  for i := 0 to 15 do begin
    if banks[i] = id then begin
      UpdatePagePtr(i);
    end;
  end;
  Result := b;
end;

procedure TBankedMMUUnit.UpdatePagePtr(const page: NumBank);
var
  b: TBlock;
begin
  b := getBlock(banks[page], False);
  if b <> nil then begin
    FReadPageTable[page] := @b.Data[0];
  end
  else begin
    FReadPageTable[page] := nil;
  end;
end;

procedure TBankedMMUUnit.RefreshPageTable();
var
  page: NumBank;
begin
  for page := 0 to 15 do begin
    UpdatePagePtr(page);
  end;
end;

function TBankedMMUUnit.getBlock(id: BlockRange; createIsMissing: boolean): TBlock;
var
  blk: TAvgLvlTreeNode;
begin
  Result := nil;
  blk := blocks.FindKey(@id, @BlockFinder);
  if (blk <> nil) then begin
    Result := TBlock(blk.Data);
  end
  else if (createIsMissing) then begin
    Result := createBlock(id, True);
  end;
end;

function TBankedMMUUnit.readMemory(const block: BlockRange; const offset: DataBlockRange): byte; inline;
var
  b: TBlock;
begin
  if (block < Length(cache)) then begin
    b := cache[block];
  end
  else begin
    b := getBlock(block, False);
  end;
  if (b = nil) then begin
    Result := 0;
  end
  else begin
    Result := b.Data[offset];
  end;
end;

function TBankedMMUUnit.readMemory(const address: AddressRange): byte;
var
  block: BlockRange;
  offset: DataBlockRange;
begin
  block := (address shr 12) and $FFFF;
  offset := address and $0FFF;
  Result := readMemory(block, offset);
end;

procedure TBankedMMUUnit.writeMemory(const block: BlockRange; const offset: DataBlockRange; const v: byte); inline;
var
  b: TBlock;
begin
  if (block < Length(cache)) then begin
    b := cache[block];
  end
  else begin
    b := getBlock(block, False);
  end;
  if (b <> nil) then begin
    b.Data[offset] := v;
  end;
end;

procedure TBankedMMUUnit.writeMemory(const address: AddressRange; const v: byte);
var
  block: BlockRange;
  offset: DataBlockRange;
begin
  block := (address shr 12) and $FFFF;
  offset := address and $0FFF;
  writeMemory(block, offset, v);
end;

function TBankedMMUUnit.readMappedMemory(const address: AddressRange): byte;
var
  p: pbyte;
begin
  p := FReadPageTable[(address shr 12) and $000F];
  if p <> nil then begin
    Result := p[address and $0FFF];
  end
  else begin
    Result := 0;
  end;
end;

procedure TBankedMMUUnit.writeMappedMemory(const address: AddressRange; const v: byte);
var
  p: pbyte;
begin
  p := FReadPageTable[(address shr 12) and $000F];
  if p <> nil then begin
    p[address and $0FFF] := v;
  end;
end;

procedure TBankedMMUUnit.CopyBlock(const srcBank, dstBank: BlockRange);
var
  res: RegisterValue;
begin
  DoRegisterWrite(REG_SRCBANK, srcBank);
  DoRegisterWrite(REG_DSTBANK, dstBank);
  DoSignal(MMU_SIGNAL_COPYBANK, MMU_CMD_COPYBANK, 0);
  res := Wait;
  logMessage('MMU copied ' + IntToStr(res) + ' byte(s)');
end;

procedure TBankedMMUUnit.ResetBanks;
var
  i: NumBank;
begin
  for i := 0 to 15 do begin
    banks[i] := i;
  end;
  regs[REG_PAGE] := 0;
  RefreshPageTable();
end;

procedure TBankedMMUUnit.SetPage(const page: NumBank; const bank: BlockRange);
begin
  regs[REG_PAGE] := page;
  banks[page] := bank;
  UpdatePagePtr(page);
end;

function TBankedMMUUnit.GetPage(const page: NumBank): BlockRange;
begin
  Result := banks[page];
end;

function TBankedMMUUnit.SignalReset(const p1, p2: SignalValue): SignalValue;
begin
  Result := inherited SignalReset(p1, p2);
  // Reset banks
  ResetBanks;
end;

function TBankedMMUUnit.SignalScan(const p1, p2: SignalValue): SignalValue;
begin
  logMessage(ClassName + ' SignalScan');
  Result := p1;
end;

function TBankedMMUUnit.SignalCopy(const p1, p2: SignalValue): SignalValue;
var
  blkSrc, blkDst: TAvgLvlTreeNode;
  srcBlk, dstBlk: BlockRange;
begin
  Result := 0;
  if (p1 = MMU_CMD_COPYBANK) then begin
    srcBlk := regs[REG_SRCBANK];
    dstBlk := regs[REG_DSTBANK];
    blkSrc := blocks.FindKey(@srcBlk, @BlockFinder);
    blkDst := blocks.FindKey(@dstBlk, @BlockFinder);
    if (blkSrc <> nil) and (blkDst <> nil) then begin
      logMessage(ClassName + ' BlockCopy ' + IntToHex(srcBlk, 4) + ' -> ' + IntToHex(dstBlk, 4));
      TBlock(blkDst.Data).Data := TBlock(blkSrc.Data).Data;
      Result := SizeOf(TBlock(blkDst.Data).Data);
    end
    else begin
      logMessage(ClassName + ' Failed BlockCopy ' + IntToHex(srcBlk, 4) + ' -> ' + IntToHex(dstBlk, 4));
      Result := 0;
    end;
  end;
end;

function TBankedMMUUnit.SignalSetPage(const p1, p2: SignalValue): SignalValue;
var
  page: NumBank;
begin
  page := p1 and $F;
  SetPage(page, regs[REG_BANK]);
  Result := banks[page];
end;

function TBankedMMUUnit.SignalGetPage(const p1, p2: SignalValue): SignalValue;
var
  page: NumBank;
begin
  page := p1 and $F;
  Result := GetPage(page);
end;

function IsValidMMUName(const aName: string): boolean;
var
  s: string;
begin
  s := NormalizeConfigName(aName);
  Result := (s = '') or (s = 'generic') or (s = 'default') or (s = 'mmu') or (s = 'banked') or (s = 'bankedmmu') or (s = 'tmmuunit') or (s = 'tbankedmmuunit');
end;

function CreateMMUUnit(aHub: TDeviceHub; const aName: string): TBankedMMUUnit;
begin
  Result := nil;
  if IsValidMMUName(aName) then begin
    Result := TBankedMMUUnit.Create(aHub);
    Result.FreeOnTerminate := False;
  end;
end;

end.
