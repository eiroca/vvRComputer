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
unit TestDAI;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  uCPU, uCPU_8080, uDevice, uDeviceMMU, uDeviceCPU, uDAI;

type
  TDAITestMemory = array of byte;

  TTestDAI = class(TTestCase)
  private
    fDir: string;
    procedure WriteFile(const fileName: string; size: integer; const First, last: byte);
    function NewMMU: TDAIMMU;
    function NewMemory: TDAITestMemory;
    procedure EmitByte(var aMem: TDAITestMemory; var aAddr: integer; const aValue: byte);
    procedure EmitControlWord(var aMem: TDAITestMemory; var aAddr: integer; const aResolution, aMode, aRepLines: integer; const aEnableChange, aUnitColor: boolean;
      const aColorReg, aColorSel: integer);
    procedure EmitDataPair(var aMem: TDAITestMemory; var aAddr: integer; const aData1, aData2: byte);
    procedure EmitTail(var aMem: TDAITestMemory; var aAddr: integer);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestMemoryMap;
    procedure TestFastPageTable;
    procedure TestROMBankSwitch;
    procedure TestROMLoading;
    procedure TestRAMAccessor;
    procedure TestDecoderGraph4Fill;
    procedure TestDecoderGraph16;
    procedure TestDecoderText4;
    procedure TestDecoderText16;
    procedure TestDecoderBounds;
    procedure TestDecoderFont;
    procedure TestVideoUnitRender;
  end;

implementation

procedure TTestDAI.SetUp;
begin
  inherited;
  fDir := IncludeTrailingPathDelimiter(GetTempDir) + 'vvr_dai_' + IntToStr(GetProcessID);
  ForceDirectories(fDir);
  WriteFile(DAI_ROM_FILE, 8192, $A1, $B2);
  WriteFile(DAI_ROM_BANK0_FILE, 4096, $10, $11);
  WriteFile(DAI_ROM_BANK1_FILE, 4096, $20, $21);
  WriteFile(DAI_ROM_BANK2_FILE, 4096, $30, $31);
  WriteFile(DAI_ROM_BANK3_FILE, 4096, $40, $41);
  WriteFile(DAI_ROM_IO_FILE, 2048, $D1, $D2);
end;

procedure TTestDAI.TearDown;
begin
  DeleteFile(IncludeTrailingPathDelimiter(fDir) + DAI_ROM_FILE);
  DeleteFile(IncludeTrailingPathDelimiter(fDir) + DAI_ROM_BANK0_FILE);
  DeleteFile(IncludeTrailingPathDelimiter(fDir) + DAI_ROM_BANK1_FILE);
  DeleteFile(IncludeTrailingPathDelimiter(fDir) + DAI_ROM_BANK2_FILE);
  DeleteFile(IncludeTrailingPathDelimiter(fDir) + DAI_ROM_BANK3_FILE);
  DeleteFile(IncludeTrailingPathDelimiter(fDir) + DAI_ROM_IO_FILE);
  RemoveDir(fDir);
  inherited;
end;

procedure TTestDAI.WriteFile(const fileName: string; size: integer; const First, last: byte);
var
  Data: array of byte;
  stream: TFileStream;
begin
  SetLength(Data, size);
  FillChar(Data[0], size, 0);
  Data[0] := First;
  Data[size - 1] := last;
  stream := TFileStream.Create(IncludeTrailingPathDelimiter(fDir) + fileName, fmCreate);
  try
    stream.WriteBuffer(Data[0], size);
  finally
    stream.Free;
  end;
end;

function TTestDAI.NewMMU: TDAIMMU;
begin
  Result := TDAIMMU.Create(nil, fDir);
  Result.FreeOnTerminate := False;
  Result.Start;
end;

function TTestDAI.NewMemory: TDAITestMemory;
begin
  SetLength(Result, $C000);
  FillChar(Result[0], Length(Result), 0);
end;

procedure TTestDAI.EmitByte(var aMem: TDAITestMemory; var aAddr: integer; const aValue: byte);
begin
  aMem[aAddr] := aValue;
  Dec(aAddr);
end;

procedure TTestDAI.EmitControlWord(var aMem: TDAITestMemory; var aAddr: integer; const aResolution, aMode, aRepLines: integer; const aEnableChange, aUnitColor: boolean;
  const aColorReg, aColorSel: integer);
var
  b1, b2: byte;
begin
  b1 := byte(((aMode and 3) shl 6) or ((aResolution and 3) shl 4) or (aRepLines and $0F));
  b2 := byte((aColorSel and $0F) or ((aColorReg and 3) shl 4));
  if (not aUnitColor) then begin
    b2 := b2 or $40;
  end;
  if aEnableChange then begin
    b2 := b2 or $80;
  end;
  EmitByte(aMem, aAddr, b1);
  EmitByte(aMem, aAddr, b2);
end;

procedure TTestDAI.EmitDataPair(var aMem: TDAITestMemory; var aAddr: integer; const aData1, aData2: byte);
begin
  EmitByte(aMem, aAddr, aData1);
  EmitByte(aMem, aAddr, aData2);
end;

procedure TTestDAI.EmitTail(var aMem: TDAITestMemory; var aAddr: integer);
var
  i: integer;
begin
  for i := 1 to 20 do begin
    EmitControlWord(aMem, aAddr, 2, 0, 15, True, True, 0, 0);
    EmitDataPair(aMem, aAddr, 0, 0);
  end;
end;

procedure TTestDAI.TestMemoryMap;
var
  mmu: TDAIMMU;
begin
  mmu := NewMMU;
  try
    mmu.writeMemory($0000, $55);
    AssertEquals('RAM low', $55, mmu.readMemory($0000));
    mmu.writeMemory($BFFF, $66);
    AssertEquals('RAM high', $66, mmu.readMemory($BFFF));

    mmu.writeMemory($F800, $77);
    AssertEquals('RAM F800 window', $77, mmu.readMemory($F800));

    AssertEquals('ROM start', $A1, mmu.readMemory($C000));
    AssertEquals('ROM end', $B2, mmu.readMemory($DFFF));
    mmu.writeMemory($C000, $99);
    AssertEquals('ROM write ignored', $A1, mmu.readMemory($C000));

    AssertEquals('ROM bank 0 start', $10, mmu.readMemory($E000));
    AssertEquals('ROM bank 0 end', $11, mmu.readMemory($EFFF));

    AssertEquals('ROM IO start', $D1, mmu.readMemory($F000));
    AssertEquals('ROM IO end', $D2, mmu.readMemory($F7FF));
    mmu.writeMemory($F000, $99);
    AssertEquals('ROM IO write ignored', $D1, mmu.readMemory($F000));

    AssertEquals('out of range read', 0, mmu.readMemory($10000));
  finally
    mmu.Free;
  end;
end;

procedure TTestDAI.TestFastPageTable;
var
  mmu: TDAIMMU;
  cpu: T80xxProcessorUnit;
  addr: iSize16;
begin
  mmu := NewMMU;
  try
    AssertTrue('read page 0 mapped', mmu.ReadPageTable^[0] = mmu.RAM);
    AssertTrue('read page 11 mapped', mmu.ReadPageTable^[11] = mmu.RAM + 11 * BlockSize);
    AssertTrue('read page 12 ROM mapped', mmu.ReadPageTable^[12] <> nil);
    AssertTrue('read page 13 ROM mapped', mmu.ReadPageTable^[13] <> nil);
    AssertTrue('read page 14 banked ROM mapped', mmu.ReadPageTable^[14] <> nil);
    AssertEquals('read page 14 bank 0 byte', $10, mmu.ReadPageTable^[14][0]);
    AssertTrue('read page 15 slow path', mmu.ReadPageTable^[15] = nil);
    AssertTrue('write page 0 mapped', mmu.WritePageTable^[0] = mmu.RAM);
    AssertTrue('write page 11 mapped', mmu.WritePageTable^[11] = mmu.RAM + 11 * BlockSize);
    AssertTrue('write page 12 ROM slow path', mmu.WritePageTable^[12] = nil);
    AssertTrue('write page 13 ROM slow path', mmu.WritePageTable^[13] = nil);
    AssertTrue('write page 14 slow path', mmu.WritePageTable^[14] = nil);
    AssertTrue('write page 15 slow path', mmu.WritePageTable^[15] = nil);

    cpu := T80xxProcessorUnit.Create(nil, mmu, I8080);
    try
      cpu.FreeOnTerminate := False;
      cpu.Start;
      cpu.ResetCPU;
      // MVI A,$42; STA $C000 (ROM, ignored); STA $0200 (RAM); HLT
      mmu.writeMemory($0100, $3E);
      mmu.writeMemory($0101, $42);
      mmu.writeMemory($0102, $32);
      mmu.writeMemory($0103, $00);
      mmu.writeMemory($0104, $C0);
      mmu.writeMemory($0105, $32);
      mmu.writeMemory($0106, $00);
      mmu.writeMemory($0107, $02);
      mmu.writeMemory($0108, $76);
      addr := $0100;
      cpu.RunCPU(addr, 100);
      AssertEquals('fast path ROM write ignored', $A1, mmu.readMemory($C000));
      AssertEquals('fast path RAM write', $42, mmu.readMemory($0200));
    finally
      cpu.Free;
    end;
  finally
    mmu.Free;
  end;
end;

procedure TTestDAI.TestROMBankSwitch;
var
  mmu: TDAIMMU;
begin
  mmu := NewMMU;
  try
    AssertEquals('initial bank 0', $10, mmu.readMemory($E000));
    AssertEquals('fast bank 0', $10, mmu.ReadPageTable^[14][0]);
    mmu.writeMemory($FD06, $40);
    AssertEquals('bank 1', $20, mmu.readMemory($E000));
    AssertEquals('fast bank 1', $20, mmu.ReadPageTable^[14][0]);
    AssertEquals('bank 1 last', $21, mmu.readMemory($EFFF));
    AssertEquals('IO latch readback', $40, mmu.readMemory($FD06));
    mmu.writeMemory($FD06, $80);
    AssertEquals('bank 2', $30, mmu.readMemory($E000));
    AssertEquals('fast bank 2', $30, mmu.ReadPageTable^[14][0]);
    mmu.writeMemory($FD06, $C0);
    AssertEquals('bank 3', $40, mmu.readMemory($E000));
    AssertEquals('fast bank 3', $40, mmu.ReadPageTable^[14][0]);
    AssertEquals('bank 3 last', $41, mmu.readMemory($EFFF));
    mmu.writeMemory($FD06, $00);
    AssertEquals('back to bank 0', $10, mmu.readMemory($E000));
    AssertEquals('fast back to bank 0', $10, mmu.ReadPageTable^[14][0]);
  finally
    mmu.Free;
  end;
end;

procedure TTestDAI.TestROMLoading;
var
  mmu: TDAIMMU;
begin
  AssertEquals('main ROM file', 'dai.bin', DAI_ROM_FILE);
  AssertEquals('bank 0 ROM file', 'dai00.bin', DAI_ROM_BANK0_FILE);
  AssertEquals('bank 3 ROM file', 'dai03.bin', DAI_ROM_BANK3_FILE);
  mmu := NewMMU;
  try
    AssertEquals('loaded ROM count', 6, mmu.LoadedROMCount);
  finally
    mmu.Free;
  end;
end;

procedure TTestDAI.TestRAMAccessor;
var
  mmu: TDAIMMU;
begin
  mmu := NewMMU;
  try
    mmu.writeMemory($0000, $55);
    mmu.writeMemory($BFFF, $66);
    AssertEquals('RAM low accessor', $55, mmu.RAM[0]);
    AssertEquals('RAM high accessor', $66, mmu.RAM[DAI_FRAMEBUFFER_ADDR]);
  finally
    mmu.Free;
  end;
end;

procedure TTestDAI.TestDecoderGraph4Fill;
var
  decoder: TDAIVideoDecoder;
  mem: TDAITestMemory;
  addr: integer;
begin
  decoder := TDAIVideoDecoder.Create;
  try
    mem := NewMemory;
    addr := DAI_FRAMEBUFFER_ADDR;
    EmitControlWord(mem, addr, 2, 0, 0, True, True, 2, 5);
    EmitDataPair(mem, addr, $FF, $00);
    EmitTail(mem, addr);

    AssertTrue('decode graph4 fill', decoder.Decode(@mem[0]));
    AssertEquals('color register 2', DAI_PALETTE[5], decoder.GetPixel(0, 0));
    AssertEquals('fill replicated', DAI_PALETTE[5], decoder.GetPixel(DAI_IMAGE_WIDTH - 1, 2));
    AssertEquals('next control word', DAI_PALETTE[0], decoder.GetPixel(0, 3));
  finally
    decoder.Free;
  end;
end;

procedure TTestDAI.TestDecoderGraph16;
var
  decoder: TDAIVideoDecoder;
  mem: TDAITestMemory;
  addr, i: integer;
begin
  decoder := TDAIVideoDecoder.Create;
  try
    mem := NewMemory;
    addr := DAI_FRAMEBUFFER_ADDR;
    EmitControlWord(mem, addr, 2, 2, 0, False, False, 0, 0);
    EmitDataPair(mem, addr, $80, $35);
    for i := 1 to DAI_RES_COLS[2] - 1 do begin
      EmitDataPair(mem, addr, 0, 0);
    end;
    EmitTail(mem, addr);

    AssertTrue('decode graph16', decoder.Decode(@mem[0]));
    AssertEquals('graph16 high nibble color', DAI_PALETTE[3], decoder.GetPixel(0, 0));
    AssertEquals('graph16 low nibble color', DAI_PALETTE[5], decoder.GetPixel(3, 0));
    AssertEquals('graph16 second block', DAI_PALETTE[0], decoder.GetPixel(24, 0));
  finally
    decoder.Free;
  end;
end;

procedure TTestDAI.TestDecoderText4;
var
  decoder: TDAIVideoDecoder;
  mem: TDAITestMemory;
  addr, i: integer;
begin
  decoder := TDAIVideoDecoder.Create;
  try
    decoder.ResetFont;
    decoder.SetFontByte(16, $01);
    decoder.SetFontByte(17, $02);
    mem := NewMemory;
    addr := DAI_FRAMEBUFFER_ADDR;
    EmitControlWord(mem, addr, 2, 1, 1, True, False, 1, 15);
    for i := 0 to DAI_RES_COLS[2] - 1 do begin
      EmitDataPair(mem, addr, 1, 0);
    end;
    EmitTail(mem, addr);

    AssertTrue('decode text4', decoder.Decode(@mem[0]));
    AssertEquals('text4 first char dot', DAI_PALETTE[15], decoder.GetPixel(0, 0));
    AssertEquals('text4 first char gap', DAI_PALETTE[0], decoder.GetPixel(3, 0));
    AssertEquals('text4 second char row', DAI_PALETTE[0], decoder.GetPixel(0, 3));
    AssertEquals('text4 second char dot', DAI_PALETTE[15], decoder.GetPixel(3, 5));
  finally
    decoder.Free;
  end;
end;

procedure TTestDAI.TestDecoderText16;
var
  decoder: TDAIVideoDecoder;
  mem: TDAITestMemory;
  addr, i: integer;
begin
  decoder := TDAIVideoDecoder.Create;
  try
    decoder.ResetFont;
    decoder.SetFontByte(16, $01);
    mem := NewMemory;
    addr := DAI_FRAMEBUFFER_ADDR;
    EmitControlWord(mem, addr, 2, 3, 0, False, False, 0, 0);
    EmitDataPair(mem, addr, 1, $53);
    for i := 1 to DAI_RES_COLS[2] - 1 do begin
      EmitDataPair(mem, addr, 0, 0);
    end;
    EmitTail(mem, addr);

    AssertTrue('decode text16', decoder.Decode(@mem[0]));
    AssertEquals('text16 selected color', DAI_PALETTE[5], decoder.GetPixel(0, 0));
    AssertEquals('text16 base color', DAI_PALETTE[3], decoder.GetPixel(3, 0));
  finally
    decoder.Free;
  end;
end;

procedure TTestDAI.TestDecoderBounds;
var
  decoder: TDAIVideoDecoder;
  mem: TDAITestMemory;
begin
  decoder := TDAIVideoDecoder.Create;
  try
    mem := NewMemory;
    AssertFalse('nil memory', decoder.Decode(nil));
    AssertFalse('zero start address', decoder.Decode(@mem[0], 0));
    AssertFalse('truncated control data', decoder.Decode(@mem[0], 1));
  finally
    decoder.Free;
  end;
end;

procedure TTestDAI.TestDecoderFont;
var
  decoder: TDAIVideoDecoder;
  fileName, path: string;
begin
  decoder := TDAIVideoDecoder.Create;
  try
    decoder.ResetFont;
    fileName := 'test_font_ok.bin';
    path := IncludeTrailingPathDelimiter(fDir) + fileName;
    WriteFile(fileName, DAI_FONT_SIZE, $12, $34);
    try
      AssertTrue('load valid font', decoder.LoadFont(path));
      AssertEquals('font first byte', $12, decoder.GetFontByte(0));
      AssertEquals('font last byte', $34, decoder.GetFontByte(DAI_FONT_SIZE - 1));
    finally
      DeleteFile(path);
    end;

    fileName := 'test_font_bad.bin';
    path := IncludeTrailingPathDelimiter(fDir) + fileName;
    WriteFile(fileName, DAI_FONT_SIZE - 1, $99, $88);
    try
      AssertFalse('reject short font', decoder.LoadFont(path));
      AssertEquals('font preserved after failure', $12, decoder.GetFontByte(0));
    finally
      DeleteFile(path);
    end;
  finally
    decoder.Free;
  end;
end;

procedure TTestDAI.TestVideoUnitRender;
var
  mmu: TDAIMMU;
  vpu: TDAIVideoUnit;
begin
  mmu := NewMMU;
  vpu := nil;
  try
    vpu := TDAIVideoUnit.Create(nil, mmu);
    AssertEquals('default update interval', DAI_UPDATE_INTERVAL, vpu.UpdateInterval);
    AssertTrue('render frame', vpu.RenderFrame);
    AssertEquals('frame count', 1, vpu.FrameCount);
    AssertEquals('first pixel', DAI_PALETTE[0], vpu.Decoder.GetPixel(0, 0));
    AssertEquals('last pixel', DAI_PALETTE[0], vpu.Decoder.GetPixel(DAI_IMAGE_WIDTH - 1, DAI_IMAGE_LINES - 1));
  finally
    vpu.Free;
    mmu.Free;
  end;
end;

initialization
  RegisterTest(TTestDAI);

end.
