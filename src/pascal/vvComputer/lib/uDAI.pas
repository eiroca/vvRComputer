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
unit uDAI;

{$mode ObjFPC}{$H+}

interface

uses
  {$ifdef unix}
  cthreads,
  {$endif}
  uDevice, uDeviceMMU, uDeviceDCU, uDeviceVDU, uDeviceSDU, uCPU,
  Classes, SysUtils;

const
  DAI_ROM_DIR = 'DAI';
  DAI_ROM_FILE = 'DAItan-ROM.bin';
  DAI_ROM_BANK0_FILE = 'DAItan-ROM0.bin';
  DAI_ROM_BANK1_FILE = 'DAItan-ROM1.bin';
  DAI_ROM_BANK2_FILE = 'DAItan-ROM2.bin';
  DAI_ROM_BANK3_FILE = 'DAItan-ROM3.bin';
  DAI_ROM_IO_FILE = 'DAItan-ROMSD.bin';

type

  { TDAIIO }

  TDAIIO = class(TDevice)
  public
    constructor Create;
  public
    function readIO(const address: iSize16): iSize8;
    procedure writeIO(const address: iSize16; const val: iSize8);
  end;

  { TDAIDCE }

  TDAIDCE = class(TDevice)
  public
    constructor Create;
  public
    function readIO(const address: iSize16): iSize8;
    procedure writeIO(const address: iSize16; const val: iSize8);
  end;

  { TDAIFPU }

  TDAIFPU = class(TDevice)
  public
    constructor Create;
  public
    function readIO(const address: iSize16): iSize8;
    procedure writeIO(const address: iSize16; const val: iSize8);
  end;

  { TDAIMMU }

  TDAIMMU = class(TMMUUnit)
  private
    ram: array[0..65535] of byte;
    rom: array[0..8191] of byte;
    rom_banks: array[0..3] of array[0..4095] of byte;
    rom_io: array[0..2047] of byte;
    rom_bank: integer;
    FRomDir: string;
  private
    function LoadROM(const filename: string; var buf: array of byte): boolean;
  public
    constructor Create(aDCU: TDeviceUnit = nil; const aROMDir: string = '');
  public
    function readMemory(const address: AddressRange): byte; override;
    procedure writeMemory(const address: AddressRange; const v: byte); override;
  public
    function readIO(const address: iSize16): iSize8;
    procedure writeIO(const address: iSize16; const val: iSize8);
  end;

  { TDAIVideoUnit }

  TDAIVideoUnit = class(TVideoUnit)
  public
    constructor Create(aDCU: TDeviceUnit = nil);
  end;

  { TDAISoundUnit }

  TDAISoundUnit = class(TSoundUnit)
  public
    constructor Create(aDCU: TDeviceUnit = nil);
  end;

implementation

{ TDAIMMU }

constructor TDAIMMU.Create(aDCU: TDeviceUnit; const aROMDir: string);
begin
  inherited Create;
  FillChar(ram, SizeOf(ram), 0);
  FillChar(rom, SizeOf(rom), 0);
  FillChar(rom_banks, SizeOf(rom_banks), 0);
  FillChar(rom_io, SizeOf(rom_io), 0);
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
  if (aDCU <> nil) then begin
    devNum := aDCU.AddDevice(Self);
  end;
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
    Result := ram[address];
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
    Result := ram[address];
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
    ram[address] := v;
  end
  else if (address < $E000) then begin
    // ROM
  end
  else if (address < $F000) then begin
    // ROM bank
  end
  else if (address < $F800) then begin
    // ROM I/O
  end
  else if (address < $F900) then begin
    ram[address] := v;
  end
  else begin
    writeIO(address, v);
  end;
end;

function TDAIMMU.readIO(const address: iSize16): iSize8;
begin
  if (address >= 0) and (address <= $FFFF) then begin
    Result := ram[address];
  end
  else begin
    Result := 0;
  end;
end;

procedure TDAIMMU.writeIO(const address: iSize16; const val: iSize8);
var
  v: byte;
begin
  if (address >= 0) and (address <= $FFFF) then begin
    v := byte(val);
    ram[address] := v;
    case address of
      $FD06: begin
        rom_bank := (v and %11000000) shr 6;
      end;
    end;
  end;
end;

{ TDAIFPU }

constructor TDAIFPU.Create;
begin
  inherited Create;
end;

function TDAIFPU.readIO(const address: iSize16): iSize8;
begin
  Result := 0;
end;

procedure TDAIFPU.writeIO(const address: iSize16; const val: iSize8);
begin

end;

{ TDAIIO }

constructor TDAIIO.Create;
begin
  inherited Create;
end;

function TDAIIO.readIO(const address: iSize16): iSize8;
begin
  Result := 0;
end;

procedure TDAIIO.writeIO(const address: iSize16; const val: iSize8);
begin

end;

{ TDAIDCE }

constructor TDAIDCE.Create;
begin
  inherited Create;
end;

function TDAIDCE.readIO(const address: iSize16): iSize8;
begin
  Result := 0;
end;

procedure TDAIDCE.writeIO(const address: iSize16; const val: iSize8);
begin

end;

{ TDAIVideoUnit }

constructor TDAIVideoUnit.Create(aDCU: TDeviceUnit);
begin
  inherited Create(aDCU);
end;

{ TDAISoundUnit }

constructor TDAISoundUnit.Create(aDCU: TDeviceUnit);
begin
  inherited Create(aDCU);
end;

end.
