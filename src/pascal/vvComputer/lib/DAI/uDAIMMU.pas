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
unit uDAIMMU;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  uDevice,
  uDeviceMMU,
  uCPU,
  uDAIIO,
  uDAIDCE,
  uDAIFPU,
  uDAISound;

type
  { TDAIMMU }

{
  TDAIMMU - DAI memory map and I/O dispatcher.
  $0000-$BFFF RAM; $C000-$DFFF main ROM; $E000-$EFFF 4 banked ROMs ($FD06 bits6-7);
  $F000-$F7FF optional ROM I/O (writes pulse the stack overflow external interrupt);
  $F800-$F8FF Stack (RAM)
  $F900-$FFFF I/O:
  $FBxx AM9511 FPU (optional, config FPU);
  $FCxx 8253 PIT/audio;
  $FD00-$FD06 discrete I/O;
  $FE00-$FEFF optional 8255/DCE bus (TDAIDCEBase, SD-DOS Arduino via TDAIDCESDDOS, enabled by config DCE);
  $FF00-$FFFF TMS5501 (TDAIIO).
  Fast CPU page tables: ReadPageTable pages 0..13 (RAM + main ROM), WritePageTable
  pages 0..11 (RAM only); page 14 banked ROM is refreshed on $FD06 writes.
}
  TDAIMMU = class(TMMUUnit)
  private
    FRam: array[0..65535] of byte;
    rom: array[0..8191] of byte;
    rom_banks: array[0..3] of array[0..4095] of byte;
    rom_io: array[0..2047] of byte;
    rom_bank: integer;
    FRomDir: string;
    FLoadedROMCount: integer;
    FWritePageTable: TMemoryPageMap;
    FIO: TDAIIO;
    FDCE: TDAIDCEBase;
    FFPU: TDAIFPU;
    FSound: TDAISoundUnit;
    FBootstrapArmed: boolean;
  private
    function GetDCEEnabled: boolean;
    function GetFPUEnabled: boolean;
    function LoadROM(const filename: string; var buf: array of byte): boolean;
  protected
    function GetWritePageTable: PMemoryPageMap; override;
    function GetInitialStackPointer: integer; override;
    function SignalReset(const p1, p2: SignalValue): SignalValue; override;
  public
    constructor Create(aHub: TDeviceHub = nil; const aROMDir: string = ''; const aEnableDCE: boolean = True; const aEnableFPU: boolean = True);
    destructor Destroy; override;
  public
    function readMemory(const address: AddressRange): byte; override;
    procedure writeMemory(const address: AddressRange; const v: byte); override;
  public
    function HasCPUAddressMap: boolean; override;
    function MapCPUAddress(const address: iSize16): iSize16; override;
    procedure ResetCPUAddressMap; override;
    procedure ResetBanks; override;
  public
    function GetRAM: pbyte; inline;
    property RAM: pbyte read GetRAM;
    property LoadedROMCount: integer read FLoadedROMCount;
    property IO: TDAIIO read FIO;
    property DCE: TDAIDCEBase read FDCE;
    property DCEEnabled: boolean read GetDCEEnabled;
    property FPUEnabled: boolean read GetFPUEnabled;
    property FPU: TDAIFPU read FFPU;
    property Sound: TDAISoundUnit read FSound write FSound;
  public
    function readIO(const address: iSize16): iSize8;
    procedure writeIO(const address: iSize16; const val: iSize8);
  end;

implementation

uses
  Classes,
  SysUtils,
  uDAI;

  { TDAIMMU }

constructor TDAIMMU.Create(aHub: TDeviceHub; const aROMDir: string; const aEnableDCE: boolean; const aEnableFPU: boolean);
var
  i: integer;
begin
  inherited Create;
  FreeOnTerminate := False;
  FillChar(FRam, SizeOf(FRam), 0);
  FillChar(rom, SizeOf(rom), 0);
  FillChar(rom_banks, SizeOf(rom_banks), 0);
  FillChar(rom_io, SizeOf(rom_io), 0);
  FLoadedROMCount := 0;
  FBootstrapArmed := True;
  // Fast CPU path:
  //   ReadMemPages  -> RAM pages 0..11, main ROM pages 12..13 and banked ROM page 14.
  //   WriteMemPages -> RAM pages 0..11 only; ROM pages 12..14 fall back to writeMemory
  //                    (which ignores ROM writes). Page 15 stays on the slow path.
  FillChar(FWritePageTable, SizeOf(FWritePageTable), 0);
  if (aHub <> nil) then begin
    devNum := aHub.AddDevice(Self);
  end;
  if aEnableFPU then begin
    FFPU := TDAIFPU.Create(aHub);
  end
  else begin
    FFPU := nil;
  end;
  FIO := TDAIIO.Create(aHub);
  if aEnableDCE then begin
    FDCE := TDAIDCESDDOS.Create(aHub);
  end
  else begin
    FDCE := nil;
  end;
  for i := 0 to 11 do begin
    FReadPageTable[i] := @FRam[i * BlockSize];
    FWritePageTable[i] := @FRam[i * BlockSize];
  end;
  FReadPageTable[12] := @rom[0];
  FReadPageTable[13] := @rom[BlockSize];
  FReadPageTable[14] := @rom_banks[0][0];
  FReadPageTable[15] := nil;
  if (aROMDir = '') then begin
    FRomDir := DAI_ROM_DIR;
  end
  else begin
    FRomDir := aROMDir;
  end;
  FRomDir := IncludeTrailingPathDelimiter(ExpandFileName(FRomDir));
  LoadROM(DAI_ROM_FILE, rom);
  LoadROM(DAI_ROM_BANK0_FILE, rom_banks[0]);
  LoadROM(DAI_ROM_BANK1_FILE, rom_banks[1]);
  LoadROM(DAI_ROM_BANK2_FILE, rom_banks[2]);
  LoadROM(DAI_ROM_BANK3_FILE, rom_banks[3]);
  LoadROM(DAI_ROM_IO_FILE, rom_io);
  rom_bank := 0;
end;

destructor TDAIMMU.Destroy;
begin
  FreeAndNil(FFPU);
  FreeAndNil(FDCE);
  FreeAndNil(FIO);
  inherited Destroy;
end;

function TDAIMMU.GetDCEEnabled: boolean;
begin
  Result := (FDCE <> nil);
end;

function TDAIMMU.GetFPUEnabled: boolean;
begin
  Result := (FFPU <> nil);
end;

function TDAIMMU.GetRAM: pbyte;
begin
  Result := @FRam[0];
end;

function TDAIMMU.HasCPUAddressMap: boolean;
begin
  Result := True;
end;

function TDAIMMU.MapCPUAddress(const address: iSize16): iSize16;
var
  addr: iSize16;
begin
  addr := address and $FFFF;
  if FBootstrapArmed then begin
    if (addr >= $8000) then begin
      FBootstrapArmed := False;
    end
    else begin
      addr := addr xor $C000;
    end;
  end;
  Result := addr;
end;

procedure TDAIMMU.ResetCPUAddressMap;
begin
  FBootstrapArmed := True;
end;

procedure TDAIMMU.ResetBanks;
begin
  inherited ResetBanks;
  FBootstrapArmed := True;
end;

function TDAIMMU.GetWritePageTable: PMemoryPageMap;
begin
  Result := @FWritePageTable;
end;

function TDAIMMU.GetInitialStackPointer: integer;
begin
  Result := DAI_STACK_TOP;
end;

function TDAIMMU.SignalReset(const p1, p2: SignalValue): SignalValue;
begin
  if (FIO <> nil) then begin
    FIO.Reset;
  end;
  if (FDCE <> nil) then begin
    FDCE.Reset;
  end;
  if (FFPU <> nil) then begin
    FFPU.Reset;
  end;
  if (FSound <> nil) then begin
    FSound.Reset;
  end;
  Result := inherited SignalReset(p1, p2);
end;

function TDAIMMU.LoadROM(const filename: string; var buf: array of byte): boolean;
var
  DataStream: TFileStream;
  i, len: integer;
  fullName: string;
begin
  fullName := FRomDir + filename;
  Result := FileExists(fullName);
  if Result then begin
    DataStream := TFileStream.Create(fullName, fmOpenRead);
    try
      len := DataStream.Size;
      if (len = Length(buf)) then begin
        for i := 0 to High(buf) do begin
          buf[i] := DataStream.ReadByte;
        end;
        Inc(FLoadedROMCount);
      end
      else begin
        Result := False;
      end;
    finally
      DataStream.Free;
    end;
  end;
end;

function TDAIMMU.readMemory(const address: AddressRange): byte;
begin
  if (address > $FFFF) then begin
    Result := 0;
  end
  else if (address < $C000) then begin
    Result := FRam[address];
  end
  else if (address < $E000) then begin
    Result := rom[address - $C000];
  end
  else if (address < $F000) then begin
    Result := rom_banks[rom_bank][address - $E000];
  end
  else if (address < $F800) then begin
    Result := rom_io[address - $F000];
  end
  else if (address < $F900) then begin
    Result := FRam[address];
  end
  else begin
    Result := readIO(address);
  end;
end;

procedure TDAIMMU.writeMemory(const address: AddressRange; const v: byte);
begin
  if (address > $FFFF) then begin
    Exit;
  end;
  if (address < $C000) then begin
    FRam[address] := v;
  end
  else if (address < $E000) then begin
    // ROM
  end
  else if (address < $F000) then begin
    // ROM bank
  end
  else if (address < $F800) then begin
    // ROM I/O: writes trigger the stack overflow external interrupt (RST 2)
    if (FIO <> nil) then begin
      FIO.PulseSense;
    end;
  end
  else if (address < $F900) then begin
    FRam[address] := v;
  end
  else begin
    writeIO(address, v);
  end;
end;

function TDAIMMU.readIO(const address: iSize16): iSize8;
var
  reg: integer;
begin
  if (address >= 0) and (address <= $FFFF) then begin
    if (address >= $FB00) and (address <= $FBFF) then begin
      if (FFPU <> nil) then begin
        Result := FFPU.readIO(address);
      end
      else begin
        Result := FRam[address];
      end;
    end
    else if (address >= $FC00) and (address <= $FCFF) then begin
      if (FSound <> nil) then begin
        Result := FSound.readPIT(address);
      end
      else begin
        Result := FRam[address];
      end;
    end
    else if (address >= $FD00) and (address <= $FDFF) then begin
      if (address and $0F) = $00 then begin
        Result := FIO.readIO(address);
      end
      else begin
        Result := FRam[address];
      end;
    end
    else if (address >= $FE00) and (address <= $FEFF) then begin
      if (FDCE <> nil) then begin
        Result := FDCE.readIO(address);
      end
      else begin
        Result := FRam[address];
      end;
    end
    else if (address >= $FF00) and (address <= $FFFF) then begin
      reg := address and $0F;
      if reg <= 3 then begin
        Result := FIO.readIO(address);
      end
      else begin
        Result := FRam[address];
      end;
    end
    else begin
      Result := FRam[address];
    end;
  end
  else begin
    Result := 0;
  end;
end;

procedure TDAIMMU.writeIO(const address: iSize16; const val: iSize8);
var
  v: byte;
  reg: integer;
begin
  if (address >= 0) and (address <= $FFFF) then begin
    v := byte(val);
    FRam[address] := v;
    if (address >= $FB00) and (address <= $FBFF) then begin
      if (FFPU <> nil) then begin
        FFPU.writeIO(address, v);
      end;
      Exit;
    end;
    if (address >= $FC00) and (address <= $FCFF) then begin
      if (FSound <> nil) then begin
        FSound.writePIT(address, v);
      end;
      Exit;
    end;
    if (address >= $FE00) and (address <= $FEFF) then begin
      if (FDCE <> nil) then begin
        FDCE.writeIO(address, v);
      end;
      Exit;
    end;
    if (address >= $FD00) and (address <= $FDFF) then begin
      reg := address and $0F;
      if (reg = 4) or (reg = 5) then begin
        if (FSound <> nil) then begin
          FSound.writePort(address, v);
        end;
        Exit;
      end;
      if reg = 6 then begin
        rom_bank := (v and %11000000) shr 6;
        FReadPageTable[14] := @rom_banks[rom_bank][0];
        if (FIO <> nil) then begin
          FIO.writeIO(address, v);
        end;
        Exit;
      end;
    end
    else if (address >= $FF00) and (address <= $FFFF) then begin
      reg := address and $0F;
      if (reg >= 4) and (reg <= 13) then begin
        if (FIO <> nil) then begin
          FIO.writeIO(address, v);
        end;
        Exit;
      end;
    end;
  end;
end;

end.
