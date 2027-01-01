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
  uCPU, uCPU_8080, uDevice, uDeviceMMU, uDeviceCPU, uDAI,
  uDAIIO, uDAIDCE, uDAIFPU, uDAIMMU, uDAISound, uDAIVideo, uDAICassette;

type
  TDAITestMemory = array of byte;

  TTestDAI = class(TTestCase)
  private
    fDir: string;
    FSerialOut: string;
    FKeyMMU: TDAIMMU;
    FKeyCPU: T80xxProcessorUnit;
    procedure SerialOut(const aValue: byte);
    procedure SyncKeyIRQ;
    procedure KeyIRQChange;
    procedure KeyCycle(const aCycles: int64);
    procedure KeyOnIRQ(const aIrq: integer);
    procedure WriteFile(const fileName: string; size: integer; const First, last: byte);
    procedure WriteBytes(const fileName: string; const aData: array of byte);
    procedure WriteWav(const fileName: string; const aSamples: array of smallint);
    function NewMMU: TDAIMMU;
    function NewMemory: TDAITestMemory;
    procedure DCEWByte(const aIO: TDAIDCESDDOS; const aValue: byte);
    function DCERByte(const aIO: TDAIDCESDDOS): byte;
    procedure DCESendName(const aIO: TDAIDCESDDOS; const aFileType: byte; const aName: string);
    function DCELoadFile(const aIO: TDAIDCESDDOS; const aFileType: byte; const aName: string; const aSize: integer): string;
    function DCESendCommand(const aIO: TDAIDCESDDOS; const aCmd: byte; const aParam: string): string;
    procedure DCEReadLines(const aIO: TDAIDCESDDOS; const aLines: TStrings);
    procedure DCEStartDir(const aIO: TDAIDCESDDOS; const aCmd: byte);
    function DCETestDir: string;
    procedure EmitByte(var aMem: TDAITestMemory; var aAddr: integer; const aValue: byte);
    procedure EmitControlWord(var aMem: TDAITestMemory; var aAddr: integer; const aResolution, aMode, aRepLines: integer; const aEnableChange, aUnitColor: boolean;
      const aColorReg, aColorSel: integer);
    procedure EmitDataPair(var aMem: TDAITestMemory; var aAddr: integer; const aData1, aData2: byte);
    procedure EmitTail(var aMem: TDAITestMemory; var aAddr: integer);
    procedure WriteLowStartTrampoline(const aMMU: TDAIMMU; const aTarget: iSize16);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestMemoryMap;
    procedure TestDAIStackPointer;
    procedure TestDAIResetAddress;
    procedure TestDAIAddressMapping;
    procedure TestDAIResetBootstrap;
    procedure TestFastPageTable;
    procedure TestROMBankSwitch;
    procedure TestKeyboardMatrix;
    procedure TestKeyboardPorts;
    procedure TestSerialPorts;
    procedure TestRandomBit;
    procedure TestTimers;
    procedure TestTimerForwarding;
    procedure TestStackOverflowInterrupt;
    procedure TestKeyboardIRQ;
    procedure TestVBlankTiming;
    procedure TestAudio;
    procedure TestAudioOutputRing;
    procedure TestDCEDisabled;
    procedure TestDCEBoot;
    procedure TestDCEFiles;
    procedure TestDCEFileCommands;
    procedure TestDCEDirAbout;
    procedure TestFPU;
    procedure TestFPUDisabled;
    procedure TestFPUHub;
    procedure TestROMLoading;
    procedure TestRAMAccessor;
    procedure TestDecoderGraph4Fill;
    procedure TestDecoderGraph16;
    procedure TestDecoderGraph16CarryOver;
    procedure TestDecoderText4;
    procedure TestDecoderText4MediumShared;
    procedure TestDecoderText4MediumUnit;
    procedure TestDecoderText16;
    procedure TestDecoderText16MediumShared;
    procedure TestDecoderText16MediumUnit;
    procedure TestDecoderBounds;
    procedure TestDecoderFont;
    procedure TestVideoUnitRender;
    procedure TestVideoUnitSkipsStaticFrames;
    procedure TestCassetteDAI;
    procedure TestCassetteRewindOnStart;
    procedure TestCassetteWAV;
    procedure TestCassettePorts;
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

procedure TTestDAI.SerialOut(const aValue: byte);
begin
  FSerialOut := FSerialOut + chr(aValue);
end;

procedure TTestDAI.SyncKeyIRQ;
var
  mask: byte;
  i: integer;
begin
  if (FKeyMMU = nil) or (FKeyCPU = nil) then begin
    Exit;
  end;
  if FKeyMMU.IO.InterruptLineAsserted then begin
    mask := FKeyMMU.IO.PendingInterruptMask;
  end
  else begin
    mask := 0;
  end;
  for i := 0 to 7 do begin
    FKeyCPU.SetIRQ(i, (mask and (1 shl i)) <> 0);
  end;
end;

procedure TTestDAI.KeyIRQChange;
begin
  SyncKeyIRQ;
end;

procedure TTestDAI.KeyCycle(const aCycles: int64);
begin
  if (FKeyMMU <> nil) then begin
    FKeyMMU.IO.AdvanceCycles(aCycles);
  end;
  SyncKeyIRQ;
end;

procedure TTestDAI.KeyOnIRQ(const aIrq: integer);
begin
  if (FKeyMMU <> nil) then begin
    FKeyMMU.IO.AcknowledgeInterrupt(aIrq);
  end;
  SyncKeyIRQ;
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

procedure TTestDAI.WriteBytes(const fileName: string; const aData: array of byte);
var
  stream: TFileStream;
begin
  stream := TFileStream.Create(IncludeTrailingPathDelimiter(fDir) + fileName, fmCreate);
  try
    if Length(aData) > 0 then begin
      stream.WriteBuffer(aData[0], Length(aData));
    end;
  finally
    stream.Free;
  end;
end;

procedure TTestDAI.WriteWav(const fileName: string; const aSamples: array of smallint);
var
  stream: TFileStream;
  dataSize, riffSize: DWord;
  i: integer;
  v: word;

  procedure WriteTag(const aTag: string);
  begin
    stream.WriteBuffer(aTag[1], 4);
  end;

  procedure WriteLE16(const aValue: word);
  var
    b: array[0..1] of byte;
  begin
    b[0] := byte(aValue and $FF);
    b[1] := byte(aValue shr 8);
    stream.WriteBuffer(b, 2);
  end;

  procedure WriteLE32(const aValue: DWord);
  var
    b: array[0..3] of byte;
  begin
    b[0] := byte(aValue and $FF);
    b[1] := byte((aValue shr 8) and $FF);
    b[2] := byte((aValue shr 16) and $FF);
    b[3] := byte((aValue shr 24) and $FF);
    stream.WriteBuffer(b, 4);
  end;

begin
  dataSize := Length(aSamples) * 2;
  riffSize := 36 + dataSize;
  stream := TFileStream.Create(IncludeTrailingPathDelimiter(fDir) + fileName, fmCreate);
  try
    WriteTag('RIFF');
    WriteLE32(riffSize);
    WriteTag('WAVE');
    WriteTag('fmt ');
    WriteLE32(16);
    WriteLE16(1);
    WriteLE16(1);
    WriteLE32(44100);
    WriteLE32(44100 * 2);
    WriteLE16(2);
    WriteLE16(16);
    WriteTag('data');
    WriteLE32(dataSize);
    for i := low(aSamples) to high(aSamples) do begin
      v := word(aSamples[i]);
      WriteLE16(v);
    end;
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

function TTestDAI.DCETestDir: string;
begin
  Result := IncludeTrailingPathDelimiter(fDir) + 'SD';
end;

procedure TTestDAI.DCEWByte(const aIO: TDAIDCESDDOS; const aValue: byte);
var
  v: byte;
begin
  aIO.writeIO($FE00, aValue);
  aIO.writeIO($FE02, $01);
  repeat
    v := aIO.readIO($FE02);
  until (v and $10) <> 0;
  Dec(v);
  aIO.writeIO($FE02, v);
end;

function TTestDAI.DCERByte(const aIO: TDAIDCESDDOS): byte;
var
  v: byte;
begin
  repeat
    v := aIO.readIO($FE02);
  until (v and $10) <> 0;
  if (v and $80) <> 0 then begin
    raise Exception.Create('DCE error answer');
  end;
  Result := aIO.readIO($FE01);
  v := aIO.readIO($FE02);
  aIO.writeIO($FE02, v or $01);
  repeat
    v := aIO.readIO($FE02);
  until (v and $10) = 0;
  v := aIO.readIO($FE02);
  aIO.writeIO($FE02, v and $FE);
end;

procedure TTestDAI.DCESendName(const aIO: TDAIDCESDDOS; const aFileType: byte; const aName: string);
var
  i: integer;
begin
  DCEWByte(aIO, aFileType);
  DCEWByte(aIO, 0);
  DCEWByte(aIO, Length(aName));
  DCEWByte(aIO, $56);
  for i := 1 to Length(aName) do begin
    DCEWByte(aIO, Ord(aName[i]));
  end;
  DCEWByte(aIO, $5A);
  aIO.writeIO($FE02, 14);
end;

function TTestDAI.DCELoadFile(const aIO: TDAIDCESDDOS; const aFileType: byte; const aName: string; const aSize: integer): string;
var
  v: byte;
  i: integer;
begin
  aIO.writeIO($FE03, $8A);
  aIO.writeIO($FE02, $00);
  aIO.writeIO($FE02, 4);
  repeat
    v := aIO.readIO($FE02);
  until (v and $10) <> 0;
  aIO.writeIO($FE02, $01);
  DCESendName(aIO, aFileType, aName);
  repeat
    v := aIO.readIO($FE02);
  until (v and $20) <> 0;
  aIO.writeIO($FE02, $00);
  Result := '';
  for i := 1 to aSize do begin
    Result := Result + chr(DCERByte(aIO));
  end;
end;

function TTestDAI.DCESendCommand(const aIO: TDAIDCESDDOS; const aCmd: byte; const aParam: string): string;
var
  v, b: byte;
  i: integer;
begin
  aIO.writeIO($FE03, $8A);
  aIO.writeIO($FE02, $00);
  aIO.writeIO($FE02, aCmd);
  repeat
    v := aIO.readIO($FE02);
  until (v and $10) <> 0;
  aIO.writeIO($FE02, $01);
  for i := 1 to Length(aParam) do begin
    DCEWByte(aIO, Ord(aParam[i]));
  end;
  aIO.writeIO($FE02, 14);
  repeat
    v := aIO.readIO($FE02);
  until (v and $20) <> 0;
  aIO.writeIO($FE02, $00);
  repeat
    v := aIO.readIO($FE02);
  until (v and $40) <> 0;
  Result := '';
  repeat
    b := DCERByte(aIO);
    if b <> 0 then begin
      Result := Result + chr(b);
    end;
    v := aIO.readIO($FE02);
  until (v and $20) <> 0;
  aIO.writeIO($FE02, $00);
end;

procedure TTestDAI.DCEReadLines(const aIO: TDAIDCESDDOS; const aLines: TStrings);
var
  b, v: byte;
  cur: string;
begin
  cur := '';
  repeat
    b := DCERByte(aIO);
    if b <> 0 then begin
      cur := cur + chr(b);
    end;
    v := aIO.readIO($FE02);
    if (v and $20) <> 0 then begin
      aLines.Add(cur);
      cur := '';
      v := aIO.readIO($FE02);
      if (v and $40) <> 0 then begin
        Break;
      end;
    end;
  until False;
end;

procedure TTestDAI.DCEStartDir(const aIO: TDAIDCESDDOS; const aCmd: byte);
var
  v: byte;
begin
  aIO.writeIO($FE03, $8A);
  aIO.writeIO($FE02, $00);
  aIO.writeIO($FE02, aCmd);
  repeat
    v := aIO.readIO($FE02);
  until (v and $10) <> 0;
  aIO.writeIO($FE02, $00);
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

procedure TTestDAI.WriteLowStartTrampoline(const aMMU: TDAIMMU; const aTarget: iSize16);
begin
  // First fetch at $8000 disarms the reset inversion and jumps to the test program.
  aMMU.writeMemory($8000, $C3);
  aMMU.writeMemory($8001, aTarget and $FF);
  aMMU.writeMemory($8002, (aTarget shr 8) and $FF);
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

procedure TTestDAI.TestDAIStackPointer;
var
  mmu: TDAIMMU;
  cpu: T80xxProcessorUnit;
  addr: iSize16;
begin
  mmu := NewMMU;
  cpu := nil;
  try
    FSerialOut := '';
    mmu.IO.OnSerialOutput := @SerialOut;
    cpu := T80xxProcessorUnit.Create(nil, mmu, I8080);
    cpu.FreeOnTerminate := False;
    cpu.Start;
    cpu.ResetCPU;
    AssertEquals('DAI initial SP', DAI_STACK_TOP, cpu.cpu.rSP);
    // LXI B,$1234; PUSH B; HLT
    mmu.writeMemory($0100, $01);
    mmu.writeMemory($0101, $34);
    mmu.writeMemory($0102, $12);
    mmu.writeMemory($0103, $C5);
    mmu.writeMemory($0104, $76);
    WriteLowStartTrampoline(mmu, $0100);
    addr := $8000;
    cpu.RunCPU(addr, 100);
    AssertEquals('PUSH B high in stack SRAM', $12, mmu.readMemory($F8FF));
    AssertEquals('PUSH B low in stack SRAM', $34, mmu.readMemory($F8FE));
    AssertEquals('SP after PUSH B', $F8FE, cpu.cpu.rSP);
    AssertEquals('no serial output from stack', '', FSerialOut);
  finally
    mmu.IO.OnSerialOutput := nil;
    cpu.Free;
    mmu.Free;
  end;
end;

procedure TTestDAI.TestDAIResetAddress;
var
  mmu: TDAIMMU;
  cpu: T80xxProcessorUnit;
begin
  mmu := NewMMU;
  cpu := nil;
  try
    cpu := T80xxProcessorUnit.Create(nil, mmu, I8080);
    cpu.FreeOnTerminate := False;
    cpu.Start;
    AssertEquals('DAI reset constant', $0000, DAI_RESET_ADDR);
    cpu.ResetAddress := DAI_RESET_ADDR;
    AssertEquals('reset address property', DAI_RESET_ADDR, cpu.ResetAddress);
    cpu.ResetCPU;
    AssertEquals('DAI reset PC', DAI_RESET_ADDR, cpu.cpu.rPC);
    AssertEquals('DAI reset SP', DAI_STACK_TOP, cpu.cpu.rSP);
    cpu.ResetAddress := $1234;
    cpu.DeviceSignal(SIGNAL_RESET, 0, 0);
    AssertEquals('processor signal reset PC', $1234, cpu.cpu.rPC);
    AssertEquals('processor signal reset SP', DAI_STACK_TOP, cpu.cpu.rSP);
  finally
    cpu.Free;
    mmu.Free;
  end;
end;

procedure TTestDAI.TestDAIAddressMapping;
var
  mmu: TDAIMMU;
  cpu: T80xxProcessorUnit;
  addr: iSize16;
  rom: array of byte;
begin
  SetLength(rom, 8192);
  FillChar(rom[0], Length(rom), 0);
  // Physical $C000:
  //   MVI A,$5A; STA $4000; LDA $4001; STA $4002; HLT
  // While armed, low fetches map to $C000.. and logical $4000/$4001/$4002
  // map to physical RAM $8000/$8001/$8002.
  rom[0] := $3E;
  rom[1] := $5A;
  rom[2] := $32;
  rom[3] := $00;
  rom[4] := $40;
  rom[5] := $3A;
  rom[6] := $01;
  rom[7] := $40;
  rom[8] := $32;
  rom[9] := $02;
  rom[10] := $40;
  rom[11] := $76;
  WriteBytes(DAI_ROM_FILE, rom);
  mmu := NewMMU;
  cpu := nil;
  try
    mmu.writeMemory($8000, $00);
    mmu.writeMemory($8001, $A5);
    mmu.writeMemory($8002, $00);
    cpu := T80xxProcessorUnit.Create(nil, mmu, I8080);
    cpu.FreeOnTerminate := False;
    cpu.Start;
    cpu.ResetAddress := DAI_RESET_ADDR;
    cpu.ResetCPU;
    AssertEquals('reset PC at zero', $0000, cpu.cpu.rPC);
    AssertEquals('armed map low zero', $C000, mmu.MapCPUAddress($0000));
    AssertEquals('armed map low 4000', $8000, mmu.MapCPUAddress($4000));
    addr := $0000;
    cpu.RunCPU(addr, 100);
    AssertEquals('low fetch HLT PC', $000B, cpu.cpu.rPC);
    AssertEquals('low write mapped to physical 8000', $5A, mmu.readMemory($8000));
    AssertEquals('low read/write mapped to physical 8002', $A5, mmu.readMemory($8002));
    AssertEquals('still armed after low accesses', $C000, mmu.MapCPUAddress($0000));
    AssertEquals('first high address disarms', $8000, mmu.MapCPUAddress($8000));
    AssertEquals('post-disarm low address identity', $0000, mmu.MapCPUAddress($0000));
  finally
    cpu.Free;
    mmu.Free;
  end;
end;

procedure TTestDAI.TestDAIResetBootstrap;
var
  mmu: TDAIMMU;
  cpu: T80xxProcessorUnit;
  addr, disAddr: iSize16;
  rom: array of byte;
  status: RCPUStatus;
  instList: TInstructionList;
  memMap: TMemoryMap;
  inst: PInstruction;
begin
  SetLength(rom, 8192);
  FillChar(rom[0], Length(rom), 0);
  // Physical ROM bootstrap: JMP $C719; at $C719: MVI A,$42; STA $0200; HLT
  rom[0] := $C3;
  rom[1] := $19;
  rom[2] := $C7;
  rom[$719] := $3E;
  rom[$71A] := $42;
  rom[$71B] := $32;
  rom[$71C] := $00;
  rom[$71D] := $02;
  rom[$71E] := $76;
  WriteBytes(DAI_ROM_FILE, rom);
  mmu := NewMMU;
  cpu := nil;
  try
    mmu.writeMemory($0000, $11);
    mmu.writeMemory($0200, $AA);
    cpu := T80xxProcessorUnit.Create(nil, mmu, I8080);
    cpu.FreeOnTerminate := False;
    cpu.Start;
    cpu.ResetAddress := DAI_RESET_ADDR;
    cpu.ResetCPU;
    AssertEquals('bootstrap starts at PC zero', $0000, cpu.cpu.rPC);

    // Debug/status/video-style physical accesses must not redirect or disarm.
    AssertEquals('physical ROM read', $C3, mmu.readMemory($C000));
    AssertEquals('physical low RAM read', $11, mmu.readMemory($0000));
    AssertEquals('video RAM pointer physical', $11, mmu.RAM[0]);
    AssertEquals('CPU debug read physical', $11, cpu.ReadMemoryByte($0000));
    status := cpu.CPUStatus;
    AssertEquals('status extra physical', $11, status.extras[0]);
    instList := TInstructionList.Create;
    memMap := TMemoryMap.Create;
    try
      disAddr := $0000;
      cpu.DisassembleCPU(disAddr, $0002, instList, memMap, 3);
      AssertTrue('disassembly entries', instList.Count > 0);
      inst := PInstruction(instList[0]);
      AssertEquals('disassembly physical opcode', $11, inst^.opcode);
    finally
      memMap.Free;
      instList.Free;
    end;
    AssertEquals('bootstrap still armed after debug reads', $C000, mmu.MapCPUAddress($0000));

    // Execute the bootstrap JMP from logical $0000 to $C719.
    addr := $0000;
    cpu.RunCPU(addr, 1);
    AssertEquals('bootstrap jumps to C719', $C719, cpu.cpu.rPC);
    // First fetch at $C719 disarms the latch; the later low STA writes physical $0200.
    addr := cpu.cpu.rPC;
    cpu.RunCPU(addr, 10);
    AssertEquals('low access after disarm physical', $42, mmu.readMemory($0200));
    AssertEquals('boot program HLT PC', $C71E, cpu.cpu.rPC);

    // Direct CPU Hard Reset re-arms the latch.
    mmu.writeMemory($0200, $AA);
    cpu.ResetCPU;
    AssertEquals('hard reset PC zero', $0000, cpu.cpu.rPC);
    addr := $0000;
    cpu.RunCPU(addr, 10);
    AssertEquals('boot after hard reset low write', $42, mmu.readMemory($0200));
    AssertEquals('boot after hard reset HLT', $C71E, cpu.cpu.rPC);

    // Processor/device reset re-arms the latch.
    mmu.writeMemory($0200, $AA);
    cpu.DeviceSignal(SIGNAL_RESET, 0, 0);
    AssertEquals('device reset PC zero', $0000, cpu.cpu.rPC);
    addr := $0000;
    cpu.RunCPU(addr, 10);
    AssertEquals('boot after device reset low write', $42, mmu.readMemory($0200));
    AssertEquals('boot after device reset HLT', $C71E, cpu.cpu.rPC);

    // MMU reset alone also re-arms the latch.
    mmu.writeMemory($0200, $AA);
    mmu.DeviceSignal(SIGNAL_RESET, 0, 0);
    cpu.cpu.rPC := $0000;
    addr := $0000;
    cpu.RunCPU(addr, 10);
    AssertEquals('boot after MMU reset low write', $42, mmu.readMemory($0200));
    AssertEquals('boot after MMU reset HLT', $C71E, cpu.cpu.rPC);
  finally
    cpu.Free;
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
      WriteLowStartTrampoline(mmu, $0100);
      addr := $8000;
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

procedure TTestDAI.TestKeyboardMatrix;
var
  io: TDAIIO;
begin
  io := TDAIIO.Create;
  try
    AssertEquals('initial mask', 0, io.KeyboardScanMask);
    io.writeIO($FF07, $01);
    io.SetKeyPressed(0, 0, True);
    AssertEquals('col0 key0', $01, io.readIO($FF01));
    io.SetKeyPressed(0, 1, True);
    AssertEquals('col0 key0+8', $03, io.readIO($FF01));
    io.writeIO($FF07, $02);
    AssertEquals('col1 empty', $00, io.readIO($FF01));
    io.SetKeyPressed(0, 3, True);
    io.SetKeyPressed(1, 2, True);
    io.writeIO($FF07, $03);
    AssertEquals('two columns OR', $0F, io.readIO($FF01));
    io.SetKeyPressed(0, 0, False);
    AssertEquals('release 0', $0E, io.readIO($FF01));
    io.writeIO($FFF7, $80);
    io.SetKeyPressed(7, 6, True);
    AssertEquals('shift mirror', $40, io.readIO($FFF1));
    io.SetKeyPressed(2, 1, True);
    io.writeIO($FF07, $04);
    AssertEquals('column2 bit1', $02, io.readIO($FF01));
    io.SetKeyPressed(7, 6, False);
    io.writeIO($FF07, $80);
    io.SetKeyPressed(7, 5, True);
    AssertEquals('col7 delete', $20, io.readIO($FF01));
    io.SetKeyPressed(7, 5, False);
    io.writeIO($FF07, $40);
    io.SetKeyPressed(6, 6, True);
    AssertEquals('col6 break', $40, io.readIO($FF01));
    io.SetKeyPressed(6, 6, False);
    io.ClearKeys;
    io.Reset;
    AssertEquals('reset mask', 0, io.KeyboardScanMask);
    AssertEquals('reset keys', 0, io.readIO($FFF1));
  finally
    io.Free;
  end;
end;

procedure TTestDAI.TestKeyboardPorts;
var
  mmu: TDAIMMU;
begin
  mmu := NewMMU;
  try
    mmu.writeMemory($FF07, $01);
    mmu.IO.SetKeyPressed(0, 3, True);
    AssertEquals('mmu reads H', $08, mmu.readMemory($FF01));
    mmu.writeMemory($FF17, $02);
    AssertEquals('mmu mirror col1 empty', 0, mmu.readMemory($FF11));
    mmu.IO.SetKeyPressed(1, 2, True);
    AssertEquals('mmu mirror col1 A', $04, mmu.readMemory($FF11));
    mmu.IO.SetKeyPressed(0, 3, False);
    mmu.IO.SetKeyPressed(1, 2, False);
    AssertEquals('mmu keys released', 0, mmu.readMemory($FF11));
  finally
    mmu.Free;
  end;
end;

procedure TTestDAI.TestSerialPorts;
var
  io: TDAIIO;
  mmu: TDAIMMU;
begin
  io := TDAIIO.Create;
  try
    FSerialOut := '';
    io.OnSerialOutput := @SerialOut;
    AssertEquals('initial serial status', $14, io.readIO($FFF3));
    AssertEquals('PORI serial ready', $08, io.readIO($FD00) and $08);
    io.writeIO($FFF5, $C0);
    io.writeIO($FFF4, $0C);
    io.writeIO($FFF6, Ord('A'));
    AssertEquals('serial TX event', 'A', FSerialOut);
    AssertEquals('serial TX latch', Ord('A'), io.LastSerialOutput);
    io.writeIO($FFF8, $20);
    AssertTrue('TX interrupt pending', (io.readIO($FFF3) and $20) <> 0);
    io.writeIO($FFF8, 0);
    io.SerialInput(Ord('Z'));
    AssertEquals('serial input count', 1, io.SerialInputCount);
    AssertTrue('RBL set', (io.readIO($FFF3) and $08) <> 0);
    AssertEquals('serial RX byte', Ord('Z'), io.readIO($FFF0));
    AssertEquals('serial input consumed', 0, io.SerialInputCount);
    AssertEquals('RBL cleared', 0, io.readIO($FFF3) and $08);
    io.SerialInput(Ord('1'));
    io.SerialInput(Ord('2'));
    AssertTrue('overrun flag', (io.readIO($FFF3) and $02) <> 0);
    AssertEquals('queued byte 1', Ord('1'), io.readIO($FFF0));
    AssertEquals('queued byte 2', Ord('2'), io.readIO($FFF0));
    AssertEquals('overrun cleared on status read', 0, io.readIO($FFF3) and $02);
    io.SerialInput(Ord('Q'));
    io.writeIO($FFF8, 0);
    io.writeIO($FFF4, $01);
    AssertEquals('reset clears RX queue', 0, io.SerialInputCount);
    AssertEquals('reset status', $14, io.readIO($FFF3));
  finally
    io.OnSerialOutput := nil;
    io.Free;
  end;

  mmu := NewMMU;
  try
    FSerialOut := '';
    mmu.IO.OnSerialOutput := @SerialOut;
    mmu.writeMemory($FFF5, $C0);
    mmu.writeMemory($FFF4, $0C);
    mmu.writeMemory($FFF6, Ord('K'));
    AssertEquals('MMU serial TX event', 'K', FSerialOut);
    mmu.IO.SerialInput(Ord('M'));
    AssertTrue('MMU RBL set', (mmu.readMemory($FFF3) and $08) <> 0);
    AssertEquals('MMU serial RX byte', Ord('M'), mmu.readMemory($FFF0));
    AssertTrue('MMU PORI serial ready', (mmu.readMemory($FD00) and $08) <> 0);
  finally
    mmu.IO.OnSerialOutput := nil;
    mmu.Free;
  end;
end;

procedure TTestDAI.TestRandomBit;
var
  io: TDAIIO;
  i: integer;
  v: byte;
  seen0, seen1: boolean;
begin
  io := TDAIIO.Create;
  try
    seen0 := False;
    seen1 := False;
    for i := 1 to 64 do begin
      v := io.readIO($FD00);
      AssertTrue('PIDTR always set', (v and $08) <> 0);
      if (v and $40) <> 0 then begin
        seen1 := True;
      end
      else begin
        seen0 := True;
      end;
    end;
    AssertTrue('PIRPI returns both values', seen0 and seen1);
  finally
    io.Free;
  end;
end;

procedure TTestDAI.TestTimers;
var
  io: TDAIIO;
  cyc: int64;
begin
  io := TDAIIO.Create;
  try
    cyc := 0;
    io.AdvanceCycles(cyc);
    io.writeIO($FFF4, $0C);
    io.writeIO($FFF8, $08);
    io.writeIO($FFFB, 1);
    Inc(cyc, 127);
    io.AdvanceCycles(cyc);
    AssertFalse('timer3 not yet', io.InterruptLineAsserted);
    Inc(cyc);
    io.AdvanceCycles(cyc);
    AssertTrue('timer3 expired', io.InterruptLineAsserted);
    AssertEquals('timer3 status IP', $20, io.readIO($FFF3) and $20);
    AssertEquals('timer3 vector', $DF, io.readIO($FFF2));
    AssertFalse('timer3 ack line', io.InterruptLineAsserted);
    Inc(cyc, 1000);
    io.AdvanceCycles(cyc);
    AssertFalse('timer3 one-shot', io.InterruptLineAsserted);
    io.writeIO($FFF8, 0);
    io.writeIO($FFFB, 1);
    Inc(cyc, 127);
    io.AdvanceCycles(cyc);
    AssertFalse('timer masked pending', io.InterruptLineAsserted);
    Inc(cyc);
    io.AdvanceCycles(cyc);
    AssertFalse('timer masked line', io.InterruptLineAsserted);
    AssertEquals('timer masked status', 0, io.readIO($FFF3) and $20);
    io.writeIO($FFF8, $08);
    AssertTrue('timer unmasked line', io.InterruptLineAsserted);
    AssertEquals('timer unmasked vector', $DF, io.readIO($FFF2));
    AssertFalse('timer unmasked ack', io.InterruptLineAsserted);
    io.writeIO($FFF8, $01);
    io.writeIO($FFF9, 0);
    AssertTrue('timer1 immediate', io.InterruptLineAsserted);
    AssertEquals('timer1 vector', $C7, io.readIO($FFF2));
    io.writeIO($FFF8, $08);
    io.writeIO($FFFB, 5);
    io.writeIO($FFF4, $0D);
    Inc(cyc, 2000);
    io.AdvanceCycles(cyc);
    AssertFalse('cmd reset timers', io.InterruptLineAsserted);

    io.Reset;
    cyc := 0;
    io.AdvanceCycles(cyc);
    io.writeIO($FFF4, $0C);
    io.writeIO($FFF8, $80);
    AssertFalse('vblank initially off', (io.readIO($FD00) and $04) <> 0);
    io.SetVBlank(True);
    AssertTrue('xi7 vblank pulse', io.InterruptLineAsserted);
    AssertTrue('PIPGE vblank bit', (io.readIO($FD00) and $04) <> 0);
    AssertTrue('xi7 key bit7', (io.readIO($FFF1) and $80) <> 0);
    AssertEquals('xi7 vector', $FF, io.readIO($FFF2));
    AssertFalse('xi7 ack line', io.InterruptLineAsserted);
    io.SetVBlank(False);
    AssertEquals('xi7 key bit7 cleared', 0, io.readIO($FFF1) and $80);
    AssertFalse('PIPGE vblank cleared', (io.readIO($FD00) and $04) <> 0);
    // Timer 5 expiry is suppressed while CMD_XI7 is selected.
    io.writeIO($FFF8, $80);
    io.writeIO($FFFD, 1);
    Inc(cyc, 128);
    io.AdvanceCycles(cyc);
    AssertFalse('timer5 suppressed by XI7', io.InterruptLineAsserted);
  finally
    io.Free;
  end;
end;

procedure TTestDAI.TestTimerForwarding;
var
  mmu: TDAIMMU;
begin
  mmu := NewMMU;
  try
    mmu.writeMemory($FFF4, $0C); // IA enable + XI7
    mmu.writeMemory($FFF8, $40); // timer 4 interrupt mask
    mmu.writeMemory($FFF7, $01); // keyboard column 0
    mmu.IO.SetKeyPressed(0, 3, True);
    mmu.writeMemory($FFFC, $01); // timer 4 reload: 1 * 128 cycles
    mmu.IO.AdvanceCycles(128);
    AssertTrue('timer4 via MMU asserted', mmu.IO.InterruptLineAsserted);
    AssertTrue('timer4 pending mask', (mmu.IO.PendingInterruptMask and $40) <> 0);
    AssertEquals('timer4 vector', $F7, mmu.readMemory($FF02));
    AssertEquals('timer4 keyboard H', $08, mmu.readMemory($FF01));
    AssertFalse('timer4 acknowledged', mmu.IO.InterruptLineAsserted);
  finally
    mmu.Free;
  end;
end;

procedure TTestDAI.TestStackOverflowInterrupt;
var
  mmu: TDAIMMU;
  cpu: T80xxProcessorUnit;
  addr: iSize16;
begin
  mmu := NewMMU;
  cpu := nil;
  try
    mmu.writeMemory($FFF8, $04); // TIC_IM: sense/stack interrupt enabled
    mmu.writeMemory($FFF4, $0C); // TIC_CM: INTA + XI7 enabled

    // Reads in the ROM I/O window never trigger the interrupt.
    mmu.readMemory($F000);
    mmu.readMemory($F7FF);
    AssertFalse('read F000 no IRQ', mmu.IO.InterruptLineAsserted);
    AssertFalse('read F7FF no IRQ', mmu.IO.InterruptLineAsserted);

    // Writes outside $F000-$F7FF do not trigger it either.
    mmu.writeMemory($EFFF, $33);
    mmu.writeMemory($F800, $11);
    mmu.writeMemory($F8FF, $22);
    AssertFalse('write EFFF no IRQ', mmu.IO.InterruptLineAsserted);
    AssertFalse('write F800 no IRQ', mmu.IO.InterruptLineAsserted);

    // Writing $F000 pulses the external sense input (IRQ bit 2 -> RST 2).
    mmu.writeMemory($F000, $99);
    AssertTrue('write F000 IRQ asserted', mmu.IO.InterruptLineAsserted);
    AssertEquals('stack pending mask', $04, mmu.IO.PendingInterruptMask);
    AssertEquals('ROM IO read unchanged', $D1, mmu.readMemory($F000));
    AssertEquals('stack RST 2 vector', $D7, mmu.readIO($FFF2));
    AssertFalse('stack IRQ acknowledged', mmu.IO.InterruptLineAsserted);

    // The end of the window triggers as well.
    mmu.writeMemory($F7FF, $55);
    AssertTrue('write F7FF IRQ asserted', mmu.IO.InterruptLineAsserted);
    AssertEquals('stack F7FF vector', $D7, mmu.readIO($FFF2));

    // Pending sense input is latched even while masked.
    mmu.writeMemory($FFF8, $00);
    mmu.writeMemory($F100, $77);
    AssertFalse('masked stack IRQ', mmu.IO.InterruptLineAsserted);
    mmu.writeMemory($FFF8, $04);
    AssertTrue('unmasked latched stack IRQ', mmu.IO.InterruptLineAsserted);
    AssertEquals('latched stack vector', $D7, mmu.readIO($FFF2));

    // CPU integration: a stack overflow write enters RST 2 ($0010), whose
    // firmware trampoline jumps through the I2USA pointer at $0066.
    mmu.IO.Reset;
    FKeyMMU := mmu;
    cpu := T80xxProcessorUnit.Create(nil, mmu, I8080);
    cpu.FreeOnTerminate := False;
    FKeyCPU := cpu;
    mmu.IO.OnInterruptChange := @KeyIRQChange;
    cpu.SetIRQCallback(@KeyOnIRQ);
    cpu.SetCycleCallback(128, @KeyCycle);
    cpu.Start;
    cpu.ResetCPU;
    // $0010: NOP; PUSH H; LHLD $0066; PCHL (firmware RST 2 trampoline)
    mmu.writeMemory($0010, $00);
    mmu.writeMemory($0011, $E5);
    mmu.writeMemory($0012, $2A);
    mmu.writeMemory($0013, $66);
    mmu.writeMemory($0014, $00);
    mmu.writeMemory($0015, $E9);
    // $0066: handler pointer $0200
    mmu.writeMemory($0066, $00);
    mmu.writeMemory($0067, $02);
    // $0200: MVI A,$A5; STA $0300; HLT
    mmu.writeMemory($0200, $3E);
    mmu.writeMemory($0201, $A5);
    mmu.writeMemory($0202, $32);
    mmu.writeMemory($0203, $00);
    mmu.writeMemory($0204, $03);
    mmu.writeMemory($0205, $76);
    // $0100: LXI SP,$F900; MVI A,$04; STA $FFF8; MVI A,$0C; STA $FFF4;
    //        EI; MVI A,$55; STA $F7FF; HLT
    mmu.writeMemory($0100, $31);
    mmu.writeMemory($0101, $00);
    mmu.writeMemory($0102, $F9);
    mmu.writeMemory($0103, $3E);
    mmu.writeMemory($0104, $04);
    mmu.writeMemory($0105, $32);
    mmu.writeMemory($0106, $F8);
    mmu.writeMemory($0107, $FF);
    mmu.writeMemory($0108, $3E);
    mmu.writeMemory($0109, $0C);
    mmu.writeMemory($010A, $32);
    mmu.writeMemory($010B, $F4);
    mmu.writeMemory($010C, $FF);
    mmu.writeMemory($010D, $FB);
    mmu.writeMemory($010E, $3E);
    mmu.writeMemory($010F, $55);
    mmu.writeMemory($0110, $32);
    mmu.writeMemory($0111, $FF);
    mmu.writeMemory($0112, $F7);
    mmu.writeMemory($0113, $76);
    WriteLowStartTrampoline(mmu, $0100);
    addr := $8000;
    cpu.RunCPU(addr, 1000);
    AssertEquals('stack handler ran', $A5, mmu.readMemory($0300));
    AssertEquals('CPU stopped in stack handler', $0205, cpu.cpu.rPC);
  finally
    mmu.IO.OnInterruptChange := nil;
    if (cpu <> nil) then begin
      cpu.SetCycleCallback(0, nil);
      cpu.SetIRQCallback(nil);
    end;
    FKeyMMU := nil;
    FKeyCPU := nil;
    cpu.Free;
    mmu.Free;
  end;
end;

procedure TTestDAI.TestKeyboardIRQ;
var
  mmu: TDAIMMU;
  cpu: T80xxProcessorUnit;
  addr: iSize16;
  i: integer;
begin
  FKeyMMU := nil;
  FKeyCPU := nil;
  mmu := NewMMU;
  cpu := nil;
  try
    cpu := T80xxProcessorUnit.Create(nil, mmu, I8080);
    cpu.FreeOnTerminate := False;
    FKeyMMU := mmu;
    FKeyCPU := cpu;
    mmu.IO.OnInterruptChange := @KeyIRQChange;
    cpu.SetIRQCallback(@KeyOnIRQ);
    cpu.SetCycleCallback(128, @KeyCycle);
    cpu.Start;
    cpu.ResetCPU;
    // $0100: LXI SP,$F900; timer4/keyboard setup; EI; NOPs; HLT
    mmu.writeMemory($0100, $31);
    mmu.writeMemory($0101, $00);
    mmu.writeMemory($0102, $F9);
    mmu.writeMemory($0103, $3E);
    mmu.writeMemory($0104, $0C); // MVI A,$0C (IAE+XI7)
    mmu.writeMemory($0105, $32);
    mmu.writeMemory($0106, $F4);
    mmu.writeMemory($0107, $FF); // STA $FFF4
    mmu.writeMemory($0108, $3E);
    mmu.writeMemory($0109, $40); // MVI A,$40 (timer4 mask)
    mmu.writeMemory($010A, $32);
    mmu.writeMemory($010B, $F8);
    mmu.writeMemory($010C, $FF); // STA $FFF8
    mmu.writeMemory($010D, $3E);
    mmu.writeMemory($010E, $01); // MVI A,$01 (column 0)
    mmu.writeMemory($010F, $32);
    mmu.writeMemory($0110, $F7);
    mmu.writeMemory($0111, $FF); // STA $FFF7
    mmu.writeMemory($0112, $32);
    mmu.writeMemory($0113, $FC);
    mmu.writeMemory($0114, $FF); // STA $FFFC (timer4)
    mmu.writeMemory($0115, $FB); // EI
    for i := 0 to 199 do begin
      mmu.writeMemory($0116 + i, $00); // NOP
    end;
    mmu.writeMemory($01DE, $76); // HLT fallback
    // $0030 handler: LDA $FF01; STA $0200; HLT
    mmu.writeMemory($0030, $3A);
    mmu.writeMemory($0031, $01);
    mmu.writeMemory($0032, $FF);
    mmu.writeMemory($0033, $32);
    mmu.writeMemory($0034, $00);
    mmu.writeMemory($0035, $02);
    mmu.writeMemory($0036, $76);
    mmu.IO.SetKeyPressed(0, 3, True);
    WriteLowStartTrampoline(mmu, $0100);
    addr := $8000;
    cpu.RunCPU(addr, 1000);
    AssertEquals('keyboard IRQ handler read H', $08, mmu.readMemory($0200));
    AssertEquals('CPU stopped at handler HLT', $0036, cpu.cpu.rPC);
  finally
    mmu.IO.OnInterruptChange := nil;
    if (cpu <> nil) then begin
      cpu.SetCycleCallback(0, nil);
      cpu.SetIRQCallback(nil);
    end;
    FKeyMMU := nil;
    FKeyCPU := nil;
    cpu.Free;
    mmu.Free;
  end;
end;

procedure TTestDAI.TestVBlankTiming;
var
  mmu: TDAIMMU;
  vpu: TDAIVideoUnit;
begin
  mmu := NewMMU;
  vpu := nil;
  try
    vpu := TDAIVideoUnit.Create(nil, mmu);
    vpu.AdvanceCycles(0);
    AssertFalse('initial vblank off', vpu.InVBlank);
    mmu.IO.writeIO($FFF4, $0C);
    mmu.IO.writeIO($FFF8, $80);
    vpu.AdvanceCycles(DAI_FRAME_CYCLES - DAI_VBLANK_CYCLES - 1);
    AssertFalse('before vblank', vpu.InVBlank);
    AssertFalse('PIPGE before vblank', (mmu.readMemory($FD00) and $04) <> 0);
    AssertEquals('no frame yet', 0, vpu.EmulatedFrames);
    vpu.AdvanceCycles(DAI_FRAME_CYCLES - DAI_VBLANK_CYCLES);
    AssertTrue('vblank started', vpu.InVBlank);
    AssertTrue('PIPGE during vblank', (mmu.readMemory($FD00) and $04) <> 0);
    AssertTrue('XI7 IRQ asserted', mmu.IO.InterruptLineAsserted);
    AssertEquals('XI7 vector', $FF, mmu.readMemory($FFF2));
    AssertFalse('XI7 acknowledged', mmu.IO.InterruptLineAsserted);
    vpu.AdvanceCycles(DAI_FRAME_CYCLES - 1);
    AssertTrue('vblank still active', vpu.InVBlank);
    vpu.AdvanceCycles(DAI_FRAME_CYCLES);
    AssertFalse('vblank ended at frame wrap', vpu.InVBlank);
    AssertFalse('PIPGE cleared', (mmu.readMemory($FD00) and $04) <> 0);
    AssertEquals('one emulated frame', 1, vpu.EmulatedFrames);
  finally
    vpu.Free;
    mmu.Free;
  end;
end;

procedure TTestDAI.TestAudio;
var
  sound: TDAISoundUnit;
  mmu: TDAIMMU;
  left, right: integer;
begin
  sound := TDAISoundUnit.Create(nil);
  try
    sound.AdvanceCycles(0);
    sound.writePort($FD04, $21);
    sound.writePort($FD05, $43);
    AssertEquals('osc0 volume', 1, sound.OscVolume[0]);
    AssertEquals('osc1 volume', 2, sound.OscVolume[1]);
    AssertEquals('osc2 volume', 3, sound.OscVolume[2]);
    AssertEquals('noise volume', 4, sound.NoiseVolume);
    // PIT channel 0: mode 3, count = 2
    sound.writePIT($FC06, $36);
    sound.writePIT($FC00, $02);
    sound.writePIT($FC01, $00);
    sound.AdvanceCycles(0);
    sound.GetSample(left, right);
    AssertEquals('sample left ch0 high', -500, left);
    AssertEquals('sample right channels low', -2500, right);
    sound.AdvanceCycles(1);
    sound.GetSample(left, right);
    AssertEquals('sample left ch0 low', -1500, left);
    // PIT paddle-style latch read: channel 0 mode 0, count $FFFF
    sound.writePIT($FC06, $30);
    sound.AdvanceCycles(1000);
    sound.writePIT($FC00, $FF);
    sound.writePIT($FC01, $FF);
    sound.AdvanceCycles(1005);
    sound.writePIT($FC06, $00);
    AssertEquals('PIT latch low', $FA, sound.readPIT($FC00));
    AssertEquals('PIT latch high', $FF, sound.readPIT($FC01));
  finally
    sound.Free;
  end;

  mmu := NewMMU;
  sound := TDAISoundUnit.Create(nil);
  try
    TDAIMMU(mmu).Sound := sound;
    mmu.writeMemory($FD04, $21);
    mmu.writeMemory($FD05, $43);
    AssertEquals('MMU osc0 volume', 1, sound.OscVolume[0]);
    AssertEquals('MMU noise volume', 4, sound.NoiseVolume);
    mmu.writeMemory($FC06, $36);
    mmu.writeMemory($FC00, $02);
    mmu.writeMemory($FC01, $00);
    sound.AdvanceCycles(0);
    AssertEquals('MMU PIT read low', $02, mmu.readMemory($FC00));
    AssertEquals('MMU PIT read high', $00, mmu.readMemory($FC01));
  finally
    TDAIMMU(mmu).Sound := nil;
    sound.Free;
    mmu.Free;
  end;
end;

procedure TTestDAI.TestAudioOutputRing;
var
  sound: TDAISoundUnit;
begin
  // Default constructor keeps audio output disabled (used by tests/headless).
  sound := TDAISoundUnit.Create(nil);
  try
    AssertFalse('audio disabled by default', sound.AudioEnabled);
    AssertFalse('audio not opened', sound.AudioAvailable);
    sound.AdvanceCycles(0);
    sound.writePort($FD04, $11);
    sound.writePIT($FC06, $36);
    sound.writePIT($FC00, $02);
    sound.writePIT($FC01, $00);
    sound.AdvanceCycles(DAI_CPU_CLOCK * 2);
    AssertEquals('disabled audio generates no frames', 0, sound.AudioFramesGenerated);
    AssertEquals('disabled audio buffers no frames', 0, sound.AudioBufferedFrames);
  finally
    sound.Free;
  end;

  // Audio-enabled but thread not started: mix into the ring buffer only.
  sound := TDAISoundUnit.Create(nil, True);
  try
    AssertTrue('audio enabled', sound.AudioEnabled);
    AssertFalse('audio thread not started', sound.AudioAvailable);
    sound.AdvanceCycles(0);
    sound.writePort($FD04, $21);
    sound.writePort($FD05, $03);
    sound.writePIT($FC06, $36);
    sound.writePIT($FC00, $02);
    sound.writePIT($FC01, $00);
    sound.writePIT($FC02, $05);
    sound.writePIT($FC03, $00);
    sound.AdvanceCycles(DAI_CPU_CLOCK * 2);
    AssertEquals('two seconds rendered', 88200, sound.AudioFramesGenerated);
    AssertEquals('ring buffer capped', DAI_AUDIO_RING_FRAMES, sound.AudioBufferedFrames);
    sound.Reset;
    AssertEquals('reset clears generated frames', 0, sound.AudioFramesGenerated);
    AssertEquals('reset clears ring buffer', 0, sound.AudioBufferedFrames);
    sound.writePort($FD04, $11);
    sound.writePIT($FC06, $36);
    sound.writePIT($FC00, $02);
    sound.writePIT($FC01, $00);
    sound.AdvanceCycles(DAI_CPU_CLOCK);
    AssertEquals('one second rendered after reset', 44100, sound.AudioFramesGenerated);
    AssertEquals('one second buffered', DAI_AUDIO_RING_FRAMES, sound.AudioBufferedFrames);

    // Runtime toggle: disabling stops rendering; re-enabling resumes from the
    // current CPU cycle without backfilling the disabled interval.
    sound.AdvanceCycles(DAI_CPU_CLOCK);
    AssertEquals('one second rendered before toggle', 44100, sound.AudioFramesGenerated);
    sound.AudioEnabled := False;
    AssertFalse('audio disabled at runtime', sound.AudioEnabled);
    AssertEquals('disable clears ring buffer', 0, sound.AudioBufferedFrames);
    sound.AdvanceCycles(DAI_CPU_CLOCK * 2);
    AssertEquals('disabled audio generates no frames', 44100, sound.AudioFramesGenerated);
    sound.AudioEnabled := True;
    AssertTrue('audio re-enabled', sound.AudioEnabled);
    sound.AdvanceCycles(DAI_CPU_CLOCK * 2 + (DAI_CPU_CLOCK div 100));
    AssertEquals('re-enabled audio resumes in real time', 44100 + 441, sound.AudioFramesGenerated);
    AssertEquals('re-enabled audio buffers only new frames', 441, sound.AudioBufferedFrames);
  finally
    sound.Free;
  end;
end;

procedure TTestDAI.TestDCEDisabled;
var
  mmu: TDAIMMU;
begin
  mmu := TDAIMMU.Create(nil, fDir, False);
  mmu.FreeOnTerminate := False;
  mmu.Start;
  try
    AssertNull('DCE disabled', mmu.DCE);
    AssertFalse('DCEEnabled false', mmu.DCEEnabled);
    mmu.writeMemory($FE00, $A5);
    mmu.writeMemory($FE03, $98);
    mmu.writeMemory($FE02, $01);
    AssertEquals('disabled port A fallback', $A5, mmu.readMemory($FE00));
    AssertEquals('disabled port C fallback', $01, mmu.readMemory($FE02));
    AssertEquals('disabled control fallback', $98, mmu.readMemory($FE03));
  finally
    mmu.Free;
  end;
end;

procedure TTestDAI.TestDCEBoot;
const
  BOOT: array[0..3] of byte = (205, 0, 240, 201);
var
  io: TDAIDCESDDOS;
  v, b: byte;
  i: integer;
begin
  io := TDAIDCESDDOS.Create(nil, DCETestDir);
  try
    io.Reset;
    io.writeIO($FE03, $98);
    io.writeIO($FE03, $07);
    io.writeIO($FE01, $01);
    io.writeIO($FE03, $01);
    v := io.readIO($FE02);
    AssertTrue('boot present', (v and $20) <> 0);
    for i := 0 to 3 do begin
      io.writeIO($FE03, $05);
      repeat
        v := io.readIO($FE02);
      until (v and $80) <> 0;
      b := io.readIO($FE00);
      AssertEquals(Format('boot byte %d', [i]), BOOT[i], b);
      io.writeIO($FE03, $04);
      v := io.readIO($FE02);
      AssertTrue('boot strobe low', (v and $80) = 0);
      v := io.readIO($FE02);
      if (i < 3) then begin
        AssertTrue('boot loop continues', (v and $20) <> 0);
      end
      else begin
        AssertFalse('boot loop ends', (v and $20) <> 0);
      end;
    end;
    io.writeIO($FE3E, $06);
    v := io.readIO($FE02);
    AssertTrue('boot final ack', (v and $20) <> 0);
    v := io.readIO($FE02);
    AssertEquals('boot finished', 0, v and $F0);
  finally
    io.Free;
  end;
end;

procedure TTestDAI.TestDCEFiles;
const
  Data = 'ABC';
var
  io: TDAIDCESDDOS;
  sd: string;
  v: byte;
  i: integer;
  fs: TFileStream;
  content: string;
begin
  sd := DCETestDir;
  ForceDirectories(sd);
  io := TDAIDCESDDOS.Create(nil, sd);
  try
    // SAVE
    io.writeIO($FE03, $8A);
    io.writeIO($FE02, $00);
    io.writeIO($FE02, 3);
    repeat
      v := io.readIO($FE02);
    until (v and $10) <> 0;
    io.writeIO($FE02, $01);
    DCESendName(io, 48, 'TEST');
    repeat
      v := io.readIO($FE02);
    until (v and $20) <> 0;
    io.writeIO($FE02, $00);
    DCEWByte(io, 48);
    DCEWByte(io, 0);
    DCEWByte(io, 4);
    DCEWByte(io, 0);
    DCEWByte(io, Ord('T'));
    DCEWByte(io, Ord('E'));
    DCEWByte(io, Ord('S'));
    DCEWByte(io, Ord('T'));
    DCEWByte(io, 0);
    DCEWByte(io, Ord('D'));
    DCEWByte(io, Ord('A'));
    DCEWByte(io, Ord('T'));
    DCEWByte(io, Ord('A'));
    io.writeIO($FE02, 14);
    AssertTrue('save file exists', FileExists(IncludeTrailingPathDelimiter(sd) + 'TEST.BAS'));
    fs := TFileStream.Create(IncludeTrailingPathDelimiter(sd) + 'TEST.BAS', fmOpenRead);
    try
      content := '';
      for i := 0 to fs.Size - 1 do begin
        content := content + chr(fs.ReadByte);
      end;
    finally
      fs.Free;
    end;
    AssertEquals('saved content', 13, Length(content));
    AssertEquals('saved name', 'TEST', Copy(content, 5, 4));
    AssertEquals('saved data', 'DATA', Copy(content, 10, 4));

    // LOAD
    fs := TFileStream.Create(IncludeTrailingPathDelimiter(sd) + 'LOAD.BIN', fmCreate);
    try
      fs.WriteByte(Ord(Data[1]));
      fs.WriteByte(Ord(Data[2]));
      fs.WriteByte(Ord(Data[3]));
    finally
      fs.Free;
    end;
    io.writeIO($FE03, $8A);
    io.writeIO($FE02, $00);
    io.writeIO($FE02, 4);
    repeat
      v := io.readIO($FE02);
    until (v and $10) <> 0;
    io.writeIO($FE02, $01);
    DCESendName(io, 49, 'LOAD');
    repeat
      v := io.readIO($FE02);
    until (v and $20) <> 0;
    io.writeIO($FE02, $00);
    content := '';
    for i := 0 to 2 do begin
      content := content + chr(DCERByte(io));
    end;
    AssertEquals('load content', 'ABC', content);

    // SD-DOS always appends .BAS/.BIN/.TAB/.BAD to the requested name.
    // Accept host DAI tape files that already have the .dai extension, both
    // when the user types the base name and when the extension is explicit.
    fs := TFileStream.Create(IncludeTrailingPathDelimiter(sd) + 'helloworld.dai', fmCreate);
    try
      fs.WriteByte(Ord('X'));
      fs.WriteByte(Ord('Y'));
      fs.WriteByte(Ord('Z'));
    finally
      fs.Free;
    end;
    AssertEquals('load .dai by base name', 'XYZ', DCELoadFile(io, 48, 'HELLOWORLD', 3));
    AssertEquals('load .dai by full name', 'XYZ', DCELoadFile(io, 48, 'HELLOWORLD.DAI', 3));
    try
      DCELoadFile(io, 48, 'MISSING', 1);
      Fail('missing file should assert DCE error');
    except
      on E: Exception do begin
        AssertEquals('missing file error', 'DCE error answer', E.Message);
      end;
    end;
    AssertEquals('load after error', 'XYZ', DCELoadFile(io, 48, 'HELLOWORLD', 3));
  finally
    io.Free;
    DeleteFile(IncludeTrailingPathDelimiter(sd) + 'TEST.BAS');
    DeleteFile(IncludeTrailingPathDelimiter(sd) + 'LOAD.BIN');
    DeleteFile(IncludeTrailingPathDelimiter(sd) + 'helloworld.dai');
    RemoveDir(sd);
  end;
end;

procedure TTestDAI.TestDCEFileCommands;
var
  io: TDAIDCESDDOS;
  mmu: TDAIMMU;
  sd, path: string;
  fs: TFileStream;
begin
  sd := DCETestDir;
  ForceDirectories(sd);
  io := TDAIDCESDDOS.Create(nil, sd);
  try
    AssertEquals('delete missing param', 'ERROR, missing parameter', DCESendCommand(io, 2, ''));
    AssertEquals('delete missing file', 'ERROR, no file deleted', DCESendCommand(io, 2, 'NONE'));
    fs := TFileStream.Create(IncludeTrailingPathDelimiter(sd) + 'A.BAS', fmCreate);
    try
      fs.WriteByte(Ord('X'));
    finally
      fs.Free;
    end;
    AssertEquals('delete file', 'OK, file deleted', DCESendCommand(io, 2, 'A.BAS'));
    AssertFalse('deleted file gone', FileExists(IncludeTrailingPathDelimiter(sd) + 'A.BAS'));

    fs := TFileStream.Create(IncludeTrailingPathDelimiter(sd) + 'SRC.BAS', fmCreate);
    try
      fs.WriteByte(Ord('H'));
      fs.WriteByte(Ord('I'));
    finally
      fs.Free;
    end;
    AssertEquals('copy file', 'OK, file copied !', DCESendCommand(io, 6, 'SRC.BAS>DST.BAS'));
    AssertTrue('copy destination', FileExists(IncludeTrailingPathDelimiter(sd) + 'DST.BAS'));
    AssertEquals('copy existing', 'ERROR: a file with the same name already exist', DCESendCommand(io, 6, 'SRC.BAS>DST.BAS'));
    AssertEquals('copy missing source', 'ERROR: opening source file failed', DCESendCommand(io, 6, 'MISS.BAS>NEW2.BAS'));
    AssertEquals('copy missing param', 'ERROR, missing parameter(s)', DCESendCommand(io, 6, 'SRC.BAS'));

    AssertEquals('rename file', 'OK, file renamed !', DCESendCommand(io, 7, 'DST.BAS>NEW.BAS'));
    AssertTrue('rename destination', FileExists(IncludeTrailingPathDelimiter(sd) + 'NEW.BAS'));
    AssertFalse('rename source gone', FileExists(IncludeTrailingPathDelimiter(sd) + 'DST.BAS'));
    AssertEquals('rename missing source', 'ERROR, no source file with such name', DCESendCommand(io, 7, 'MISS.BAS>X.BAS'));
    AssertEquals('rename existing dest', 'ERROR: a destination file with such name already exist', DCESendCommand(io, 7, 'SRC.BAS>NEW.BAS'));

    AssertEquals('index initial', 'INDEX for AUTO LOAD: 0', DCESendCommand(io, 5, 'L'));
    AssertEquals('index set', 'Index for AUTO LOAD : 0 => 5', DCESendCommand(io, 5, 'L>5'));
    AssertEquals('index read', 'INDEX for AUTO LOAD: 5', DCESendCommand(io, 5, 'L'));
    AssertEquals('index bad name', 'ERROR: parameter(s) not correct !', DCESendCommand(io, 5, 'X'));
    AssertEquals('index bad value', 'ERROR: second Parameter NOT numerical', DCESendCommand(io, 5, 'S>abc'));

    DeleteFile(IncludeTrailingPathDelimiter(sd) + 'INDXLOAD');
    DeleteFile(IncludeTrailingPathDelimiter(sd) + 'INDXSAVE');
    path := IncludeTrailingPathDelimiter(sd) + 'SRC.BAS';
    DeleteFile(path);
    DeleteFile(IncludeTrailingPathDelimiter(sd) + 'NEW.BAS');
    RemoveDir(sd);
  finally
    io.Free;
  end;

  ForceDirectories(sd);
  mmu := NewMMU;
  try
    TDAIDCESDDOS(mmu.DCE).SDRoot := sd;
    mmu.writeMemory($FE03, $8A);
    mmu.writeMemory($FE00, $41);
    AssertEquals('MMU DCE PA latch', $41, mmu.readMemory($FE00));
    AssertEquals('MMU DCE control', $8A, mmu.readMemory($FE03));
  finally
    mmu.Free;
    RemoveDir(sd);
  end;
end;

procedure TTestDAI.TestDCEDirAbout;
var
  io: TDAIDCESDDOS;
  sd: string;
  fs: TFileStream;
  Lines: TStringList;
begin
  sd := DCETestDir;
  ForceDirectories(sd);
  fs := TFileStream.Create(IncludeTrailingPathDelimiter(sd) + 'ALPHA.BAS', fmCreate);
  try
    fs.WriteByte(Ord('1'));
    fs.WriteByte(Ord('2'));
    fs.WriteByte(Ord('3'));
  finally
    fs.Free;
  end;
  fs := TFileStream.Create(IncludeTrailingPathDelimiter(sd) + 'BETA.BIN', fmCreate);
  try
    fs.WriteByte(0);
    fs.WriteByte(0);
    fs.WriteByte(0);
    fs.WriteByte(0);
    fs.WriteByte(0);
  finally
    fs.Free;
  end;
  io := TDAIDCESDDOS.Create(nil, sd);
  Lines := TStringList.Create;
  try
    DCEStartDir(io, 1);
    DCEReadLines(io, Lines);
    AssertEquals('dir line count', 3, Lines.Count);
    AssertEquals('dir first line', ' ', Lines[0]);
    AssertEquals('dir line 1', 'ALPHA.BAS  3', Lines[1]);
    AssertEquals('dir line 2', 'BETA.BIN  5', Lines[2]);

    Lines.Clear;
    DCEStartDir(io, 9);
    DCEReadLines(io, Lines);
    AssertEquals('about line count', 8, Lines.Count);
    AssertEquals('about title', 'SD-DOS for DAI 1.5', Lines[1]);
  finally
    Lines.Free;
    io.Free;
    DeleteFile(IncludeTrailingPathDelimiter(sd) + 'ALPHA.BAS');
    DeleteFile(IncludeTrailingPathDelimiter(sd) + 'BETA.BIN');
    RemoveDir(sd);
  end;
end;

procedure TTestDAI.TestFPU;
var
  fpu: TDAIFPU;
  mmu: TDAIMMU;
begin
  fpu := TDAIFPU.Create;
  try
    AssertEquals('FPU initial status', 0, fpu.readIO($FB02));
    // FADD: 1.0 + 2.0 = 3.0 (bytes pushed LSB..MSB: mantissa lo, mid, hi, exp)
    fpu.writeIO($FB00, 0);
    fpu.writeIO($FB00, 0);
    fpu.writeIO($FB00, $80);
    fpu.writeIO($FB00, $01);
    fpu.writeIO($FB00, 0);
    fpu.writeIO($FB00, 0);
    fpu.writeIO($FB00, $80);
    fpu.writeIO($FB00, $02);
    fpu.writeIO($FB02, AM_FADD);
    AssertEquals('FADD status', 0, fpu.readIO($FB02));
    AssertEquals('FADD exp', $02, fpu.readIO($FB00));
    AssertEquals('FADD mant hi', $C0, fpu.readIO($FB00));
    AssertEquals('FADD mant mid', 0, fpu.readIO($FB00));
    AssertEquals('FADD mant lo', 0, fpu.readIO($FB00));

    // PUPI: push PI
    fpu.Reset;
    fpu.writeIO($FB02, AM_PUPI);
    AssertEquals('PUPI status', 0, fpu.readIO($FB02));
    AssertEquals('PUPI exp', $02, fpu.readIO($FB00));
    AssertEquals('PUPI mant hi', $C9, fpu.readIO($FB00));
    AssertEquals('PUPI mant mid', $0F, fpu.readIO($FB00));
    AssertEquals('PUPI mant lo', $DA, fpu.readIO($FB00));

    // double ADD ($2C): 0x10 + 0x05 = 0x15 (little-endian stack, MSB popped first)
    fpu.Reset;
    fpu.writeIO($FB00, $10);
    fpu.writeIO($FB00, 0);
    fpu.writeIO($FB00, 0);
    fpu.writeIO($FB00, 0);
    fpu.writeIO($FB00, $05);
    fpu.writeIO($FB00, 0);
    fpu.writeIO($FB00, 0);
    fpu.writeIO($FB00, 0);
    fpu.writeIO($FB02, AM_DOUBLE or AM_ADD);
    AssertEquals('DADD status', 0, fpu.readIO($FB02));
    AssertEquals('DADD msb', 0, fpu.readIO($FB00));
    AssertEquals('DADD b2', 0, fpu.readIO($FB00));
    AssertEquals('DADD b1', 0, fpu.readIO($FB00));
    AssertEquals('DADD lsb', $15, fpu.readIO($FB00));

    // single ADD ($6C)
    fpu.Reset;
    fpu.writeIO($FB00, $34);
    fpu.writeIO($FB00, $12);
    fpu.writeIO($FB00, $01);
    fpu.writeIO($FB00, $00);
    fpu.writeIO($FB02, AM_SINGLE or AM_ADD);
    AssertEquals('SADD status', 0, fpu.readIO($FB02));
    AssertEquals('SADD msb', $12, fpu.readIO($FB00));
    AssertEquals('SADD lsb', $35, fpu.readIO($FB00));

    // SQRT(4.0) = 2.0
    fpu.Reset;
    fpu.writeIO($FB00, 0);
    fpu.writeIO($FB00, 0);
    fpu.writeIO($FB00, $80);
    fpu.writeIO($FB00, $03);
    fpu.writeIO($FB02, AM_SQRT);
    AssertEquals('SQRT status', 0, fpu.readIO($FB02));
    AssertEquals('SQRT exp', $02, fpu.readIO($FB00));
    AssertEquals('SQRT mant hi', $80, fpu.readIO($FB00));
    AssertEquals('SQRT mant mid', 0, fpu.readIO($FB00));
    AssertEquals('SQRT mant lo', 0, fpu.readIO($FB00));

    // FLTS: 16-bit 2 -> float 2.0
    fpu.Reset;
    fpu.writeIO($FB00, $02);
    fpu.writeIO($FB00, $00);
    fpu.writeIO($FB02, AM_FLTS);
    AssertEquals('FLTS status', 0, fpu.readIO($FB02));
    AssertEquals('FLTS exp', $02, fpu.readIO($FB00));
    AssertEquals('FLTS mant hi', $80, fpu.readIO($FB00));
    AssertEquals('FLTS mant mid', 0, fpu.readIO($FB00));
    AssertEquals('FLTS mant lo', 0, fpu.readIO($FB00));

    // FDIV by zero: status DIV0, stack keeps NOS
    fpu.Reset;
    fpu.writeIO($FB00, 0);
    fpu.writeIO($FB00, 0);
    fpu.writeIO($FB00, $80);
    fpu.writeIO($FB00, $01);
    fpu.writeIO($FB00, 0);
    fpu.writeIO($FB00, 0);
    fpu.writeIO($FB00, 0);
    fpu.writeIO($FB00, 0);
    fpu.writeIO($FB02, AM_FDIV);
    AssertEquals('FDIV0 status', AM_ERR_DIV0, fpu.readIO($FB02));
    AssertEquals('FDIV0 exp', $01, fpu.readIO($FB00));
    AssertEquals('FDIV0 mant hi', $80, fpu.readIO($FB00));
    AssertEquals('FDIV0 mant mid', 0, fpu.readIO($FB00));
    AssertEquals('FDIV0 mant lo', 0, fpu.readIO($FB00));
  finally
    fpu.Free;
  end;

  // routing through TDAIMMU
  mmu := NewMMU;
  try
    mmu.writeMemory($FB00, 0);
    mmu.writeMemory($FB00, 0);
    mmu.writeMemory($FB00, $80);
    mmu.writeMemory($FB00, $01);
    mmu.writeMemory($FB00, 0);
    mmu.writeMemory($FB00, 0);
    mmu.writeMemory($FB00, $80);
    mmu.writeMemory($FB00, $02);
    mmu.writeMemory($FB02, AM_FADD);
    AssertEquals('MMU FPU status', 0, mmu.readMemory($FB02));
    AssertEquals('MMU FADD exp', $02, mmu.readMemory($FB00));
    AssertEquals('MMU FADD mant hi', $C0, mmu.readMemory($FB00));
    AssertEquals('MMU FADD mant mid', 0, mmu.readMemory($FB00));
    AssertEquals('MMU FADD mant lo', 0, mmu.readMemory($FB00));
  finally
    mmu.Free;
  end;
end;

procedure TTestDAI.TestFPUDisabled;
var
  mmu: TDAIMMU;
begin
  mmu := TDAIMMU.Create(nil, fDir, True, False);
  mmu.FreeOnTerminate := False;
  mmu.Start;
  try
    AssertNull('FPU disabled', mmu.FPU);
    AssertFalse('FPUEnabled false', mmu.FPUEnabled);
    mmu.writeMemory($FB00, $AA);
    AssertEquals('disabled FPU read fallback', $AA, mmu.readMemory($FB00));
    mmu.writeMemory($FB02, AM_FADD);
    AssertEquals('disabled FPU status fallback', AM_FADD, mmu.readMemory($FB02));
  finally
    mmu.Free;
  end;
end;

procedure TTestDAI.TestFPUHub;
var
  hub: TDeviceHub;
  mmu: TDAIMMU;
begin
  hub := TDeviceHub.Create;
  try
    mmu := TDAIMMU.Create(hub, fDir, False);
    try
      AssertSame('MMU hub slot', mmu, hub.Device[0]);
      AssertSame('FPU registered in hub', mmu.FPU, hub.Device[1]);
      AssertEquals('FPU type', Ord(DU_FPU), Ord(mmu.FPU.Conf.devID));
      AssertEquals('FPU subtype', Ord(DU_FPU_AM9511), Ord(mmu.FPU.Conf.devSubType));
      AssertSame('IO registered in hub', mmu.IO, hub.Device[2]);
      AssertEquals('IO type', Ord(DU_IO), Ord(mmu.IO.Conf.devID));
      AssertEquals('IO subtype', Ord(DU_IO_DAI), Ord(mmu.IO.Conf.devSubType));
      hub.Start;
      // Build a stack entry, then reset through the hub.
      mmu.writeMemory($FB00, $AA);
      AssertEquals('FPU stack before reset', 1, mmu.FPU.StackPointer);
      hub.Reset;
      AssertEquals('FPU stack after hub reset', 0, mmu.FPU.StackPointer);
      AssertEquals('FPU status after hub reset', 0, mmu.FPU.Status);
    finally
      hub.Stop;
      mmu.Free;
    end;
  finally
    hub.Free;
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
    AssertEquals('fill replicated', DAI_PALETTE[5], decoder.GetPixel(DAI_FRAME_WIDTH - 1, 0));
    AssertEquals('next control word', DAI_PALETTE[0], decoder.GetPixel(0, 1));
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
    AssertEquals('graph16 second block carries background', DAI_PALETTE[5], decoder.GetPixel(24, 0));
  finally
    decoder.Free;
  end;
end;

procedure TTestDAI.TestDecoderGraph16CarryOver;
var
  decoder: TDAIVideoDecoder;
  mem: TDAITestMemory;
  addr, i: integer;
begin
  decoder := TDAIVideoDecoder.Create;
  try
    mem := NewMemory;
    addr := DAI_FRAMEBUFFER_ADDR;
    // High resolution 16-colour graphics line.
    EmitControlWord(mem, addr, 2, 2, 0, False, False, 0, 0);
    // Field 0: foreground 3 at first dot, then background 5.
    EmitDataPair(mem, addr, $80, $35);
    // Field 1: foreground 2, background A; leading zero keeps old background 5.
    EmitDataPair(mem, addr, $40, $2A);
    // Field 2: no foreground, so background remains A despite new background 1.
    EmitDataPair(mem, addr, $00, $71);
    // Field 3: foreground 9 then new background 6.
    EmitDataPair(mem, addr, $80, $96);
    for i := 4 to DAI_RES_COLS[2] - 1 do begin
      EmitDataPair(mem, addr, 0, 0);
    end;
    // Next line must start from its own first field background, not line 0's carry.
    EmitControlWord(mem, addr, 0, 2, 0, False, False, 0, 0);
    EmitDataPair(mem, addr, $00, $21);
    for i := 1 to DAI_RES_COLS[0] - 1 do begin
      EmitDataPair(mem, addr, 0, 0);
    end;
    EmitTail(mem, addr);

    AssertTrue('decode graph16 carry-over', decoder.Decode(@mem[0]));
    AssertEquals('carry field0 foreground', DAI_PALETTE[3], decoder.GetPixel(0, 0));
    AssertEquals('carry field0 background', DAI_PALETTE[5], decoder.GetPixel(3, 0));
    AssertEquals('carry field1 leading old background', DAI_PALETTE[5], decoder.GetPixel(24, 0));
    AssertEquals('carry field1 foreground', DAI_PALETTE[2], decoder.GetPixel(27, 0));
    AssertEquals('carry field1 new background', DAI_PALETTE[10], decoder.GetPixel(30, 0));
    AssertEquals('carry field2 keeps old background', DAI_PALETTE[10], decoder.GetPixel(48, 0));
    AssertEquals('carry field2 whole field', DAI_PALETTE[10], decoder.GetPixel(69, 0));
    AssertEquals('carry field3 foreground', DAI_PALETTE[9], decoder.GetPixel(72, 0));
    AssertEquals('carry field3 new background', DAI_PALETTE[6], decoder.GetPixel(75, 0));
    AssertEquals('carry trailing fields', DAI_PALETTE[6], decoder.GetPixel(132, 0));
    AssertEquals('carry resets per line', DAI_PALETTE[1], decoder.GetPixel(0, 1));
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
    AssertEquals('text4 second char row', DAI_PALETTE[0], decoder.GetPixel(0, 1));
    AssertEquals('text4 second char dot', DAI_PALETTE[15], decoder.GetPixel(3, 1));
  finally
    decoder.Free;
  end;
end;

procedure TTestDAI.TestDecoderText4MediumShared;
var
  decoder: TDAIVideoDecoder;
  mem: TDAITestMemory;
  addr: integer;
begin
  decoder := TDAIVideoDecoder.Create;
  try
    decoder.ResetFont;
    decoder.SetFontByte(16, $01);
    decoder.SetFontByte(32, $02);
    mem := NewMemory;
    addr := DAI_FRAMEBUFFER_ADDR;
    EmitControlWord(mem, addr, 1, 1, 0, True, True, 1, 15);
    EmitDataPair(mem, addr, 1, 0);
    EmitDataPair(mem, addr, 0, 0); // low/medium-res padding
    EmitControlWord(mem, addr, 1, 1, 0, False, True, 1, 15);
    EmitDataPair(mem, addr, 2, 0);
    EmitDataPair(mem, addr, 0, 0);
    EmitTail(mem, addr);

    AssertTrue('decode text4 medium shared', decoder.Decode(@mem[0]));
    AssertEquals('text4 medium shared line1', DAI_PALETTE[15], decoder.GetPixel(0, 0));
    AssertEquals('text4 medium shared line2 low', DAI_PALETTE[0], decoder.GetPixel(0, 1));
    AssertEquals('text4 medium shared line2 high', DAI_PALETTE[15], decoder.GetPixel(6, 1));
  finally
    decoder.Free;
  end;
end;

procedure TTestDAI.TestDecoderText4MediumUnit;
var
  decoder: TDAIVideoDecoder;
  mem: TDAITestMemory;
  addr, i: integer;
begin
  decoder := TDAIVideoDecoder.Create;
  try
    decoder.ResetFont;
    decoder.SetFontByte(16, $01);
    decoder.SetFontByte(32, $02);
    mem := NewMemory;
    addr := DAI_FRAMEBUFFER_ADDR;
    EmitControlWord(mem, addr, 1, 1, 0, True, False, 1, 15);
    EmitDataPair(mem, addr, 1, 0);
    for i := 1 to DAI_RES_COLS[1] - 1 do begin
      EmitDataPair(mem, addr, 0, 0);
    end;
    EmitDataPair(mem, addr, 0, 0);
    EmitControlWord(mem, addr, 1, 1, 0, False, False, 1, 15);
    EmitDataPair(mem, addr, 2, 0);
    for i := 1 to DAI_RES_COLS[1] - 1 do begin
      EmitDataPair(mem, addr, 0, 0);
    end;
    EmitDataPair(mem, addr, 0, 0);
    EmitTail(mem, addr);

    AssertTrue('decode text4 medium unit', decoder.Decode(@mem[0]));
    AssertEquals('text4 medium unit line1', DAI_PALETTE[15], decoder.GetPixel(0, 0));
    AssertEquals('text4 medium unit line2 low', DAI_PALETTE[0], decoder.GetPixel(0, 1));
    AssertEquals('text4 medium unit line2 high', DAI_PALETTE[15], decoder.GetPixel(6, 1));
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

procedure TTestDAI.TestDecoderText16MediumShared;
var
  decoder: TDAIVideoDecoder;
  mem: TDAITestMemory;
  addr: integer;
begin
  decoder := TDAIVideoDecoder.Create;
  try
    decoder.ResetFont;
    decoder.SetFontByte(16, $01);
    decoder.SetFontByte(32, $02);
    mem := NewMemory;
    addr := DAI_FRAMEBUFFER_ADDR;
    EmitControlWord(mem, addr, 1, 3, 0, False, True, 0, 0);
    EmitDataPair(mem, addr, 1, $53);
    EmitDataPair(mem, addr, 0, 0);
    EmitControlWord(mem, addr, 1, 3, 0, False, True, 0, 0);
    EmitDataPair(mem, addr, 2, $A7);
    EmitDataPair(mem, addr, 0, 0);
    EmitTail(mem, addr);

    AssertTrue('decode text16 medium shared', decoder.Decode(@mem[0]));
    AssertEquals('text16 medium shared line1 selected', DAI_PALETTE[5], decoder.GetPixel(0, 0));
    AssertEquals('text16 medium shared line1 base', DAI_PALETTE[3], decoder.GetPixel(6, 0));
    AssertEquals('text16 medium shared line2 base', DAI_PALETTE[7], decoder.GetPixel(0, 1));
    AssertEquals('text16 medium shared line2 selected', DAI_PALETTE[10], decoder.GetPixel(6, 1));
  finally
    decoder.Free;
  end;
end;

procedure TTestDAI.TestDecoderText16MediumUnit;
var
  decoder: TDAIVideoDecoder;
  mem: TDAITestMemory;
  addr, i: integer;
begin
  decoder := TDAIVideoDecoder.Create;
  try
    decoder.ResetFont;
    decoder.SetFontByte(16, $01);
    decoder.SetFontByte(32, $02);
    mem := NewMemory;
    addr := DAI_FRAMEBUFFER_ADDR;
    EmitControlWord(mem, addr, 1, 3, 0, False, False, 0, 0);
    EmitDataPair(mem, addr, 1, $53);
    for i := 1 to DAI_RES_COLS[1] - 1 do begin
      EmitDataPair(mem, addr, 0, 0);
    end;
    EmitDataPair(mem, addr, 0, 0);
    EmitControlWord(mem, addr, 1, 3, 0, False, False, 0, 0);
    EmitDataPair(mem, addr, 2, $A7);
    for i := 1 to DAI_RES_COLS[1] - 1 do begin
      EmitDataPair(mem, addr, 0, 0);
    end;
    EmitDataPair(mem, addr, 0, 0);
    EmitTail(mem, addr);

    AssertTrue('decode text16 medium unit', decoder.Decode(@mem[0]));
    AssertEquals('text16 medium unit line1 selected', DAI_PALETTE[5], decoder.GetPixel(0, 0));
    AssertEquals('text16 medium unit line1 base', DAI_PALETTE[3], decoder.GetPixel(6, 0));
    AssertEquals('text16 medium unit line2 base', DAI_PALETTE[7], decoder.GetPixel(0, 1));
    AssertEquals('text16 medium unit line2 selected', DAI_PALETTE[10], decoder.GetPixel(6, 1));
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
    AssertEquals('last pixel', DAI_PALETTE[0], vpu.Decoder.GetPixel(DAI_FRAME_WIDTH - 1, DAI_FRAME_HEIGTH - 1));
  finally
    vpu.Free;
    mmu.Free;
  end;
end;

procedure TTestDAI.TestVideoUnitSkipsStaticFrames;
var
  mmu: TDAIMMU;
  vpu: TDAIVideoUnit;
begin
  mmu := NewMMU;
  vpu := nil;
  try
    vpu := TDAIVideoUnit.Create(nil, mmu);
    vpu.UpdateInterval := 1000;
    vpu.AdvanceCycles(0);
    vpu.AdvanceCycles(DAI_FRAME_CYCLES);
    vpu.DoTask;
    AssertEquals('first frame rendered', 1, vpu.FrameCount);
    AssertEquals('first refresh tick', 1, vpu.RefreshCount);

    // Many emulated frames arriving rapidly must not increase the wall-clock
    // refresh cadence or the rendered frame count.
    vpu.AdvanceCycles(DAI_FRAME_CYCLES * 100);
    vpu.DoTask;
    AssertEquals('burst frame count', 1, vpu.FrameCount);
    AssertEquals('burst refresh count', 1, vpu.RefreshCount);

    // A new refresh tick with identical framebuffer contents counts as a
    // refresh (for FPS) but must not re-decode/repaint.
    vpu.UpdateInterval := 1;
    Sleep(5);
    vpu.DoTask;
    AssertEquals('unchanged frame skipped', 1, vpu.FrameCount);
    AssertEquals('static refresh counted', 2, vpu.RefreshCount);

    // A changed framebuffer is rendered on the next wall-clock refresh.
    mmu.writeMemory(DAI_FRAMEBUFFER_ADDR - 1, $55);
    Sleep(5);
    vpu.DoTask;
    AssertEquals('changed frame rendered', 2, vpu.FrameCount);
    AssertEquals('changed refresh counted', 3, vpu.RefreshCount);
  finally
    vpu.Free;
    mmu.Free;
  end;
end;

procedure TTestDAI.TestCassetteDAI;
const
  Data: array[0..3] of byte = ($30, $11, $22, $33);
var
  c: TDAICassette;
  expectedSamples: int64;
begin
  WriteBytes('tape.dai', Data);
  c := TDAICassette.Create;
  try
    AssertTrue('load DAI', c.LoadFile(IncludeTrailingPathDelimiter(fDir) + 'tape.dai'));
    AssertTrue('loaded flag', c.Loaded);
    AssertEquals('kind DAI', 'DAI', c.Kind);
    AssertEquals('sample rate', DAI_TAPE_SAMPLE_RATE, c.SampleRate);
    expectedSamples := 89 + (1976 * 52) + 68 + 544 + (Length(Data) * 544) + (74 * 43) + 68;
    AssertEquals('DAI total samples', expectedSamples, c.TotalSamples);
    AssertEquals('initial position', 0, c.PositionSamples);
    AssertFalse('motor initially off', c.MotorOn);
    AssertFalse('input bit before motor', c.InputBit);
    c.SetMotor(True);
    c.AdvanceCycles(0);
    c.AdvanceCycles(4037); // 89 samples: start of the first leader high pulse
    AssertEquals('position after 4037 cycles', 89, c.PositionSamples);
    AssertTrue('leader high at sample 89', c.InputBit);
    c.AdvanceCycles(4626); // total 4626 cycles = 102 samples: leader low pulse
    AssertEquals('position after 4626 cycles', 102, c.PositionSamples);
    AssertFalse('leader low at sample 102', c.InputBit);
    c.SetMotor(False);
    c.AdvanceCycles(4626 + 1000000);
    AssertEquals('paused position', 102, c.PositionSamples);
    AssertFalse('paused input', c.InputBit);
    c.SetMotor(True);
    c.SetOutput(True);
    AssertTrue('reload DAI', c.LoadFile(IncludeTrailingPathDelimiter(fDir) + 'tape.dai'));
    AssertFalse('reload stops motor', c.MotorOn);
    AssertFalse('reload resets output', c.OutputLevel);
    AssertEquals('reload rewinds', 0, c.PositionSamples);
  finally
    c.Free;
  end;
end;

procedure TTestDAI.TestCassetteRewindOnStart;
const
  Data: array[0..0] of byte = ($30);
var
  c: TDAICassette;
begin
  WriteBytes('rewind.dai', Data);
  c := TDAICassette.Create;
  try
    AssertTrue('load DAI for rewind', c.LoadFile(IncludeTrailingPathDelimiter(fDir) + 'rewind.dai'));
    c.SetMotor(True);
    c.AdvanceCycles(0);
    c.AdvanceCycles(4037);
    AssertEquals('position advanced', 89, c.PositionSamples);
    c.SetMotor(False);
    c.SetMotor(True);
    AssertEquals('motor restart rewinds', 0, c.PositionSamples);
  finally
    c.Free;
  end;
end;

procedure TTestDAI.TestCassetteWAV;
var
  c: TDAICassette;
begin
  WriteWav('tape.wav', [-1000, -1000, -1000, -1000, -1000, 1000, 1000, 1000, 1000, 1000, -1000, -1000, -1000]);
  c := TDAICassette.Create;
  try
    AssertTrue('load WAV', c.LoadFile(IncludeTrailingPathDelimiter(fDir) + 'tape.wav'));
    AssertTrue('loaded flag', c.Loaded);
    AssertEquals('kind WAV', 'WAV', c.Kind);
    AssertEquals('wav samples', 13, c.TotalSamples);
    AssertEquals('wav run count', 3, c.RunCount);
    c.SetMotor(True);
    c.AdvanceCycles(0);
    AssertFalse('wav initial low', c.InputBit);
    c.AdvanceCycles(273); // 6 samples
    AssertEquals('wav position 6', 6, c.PositionSamples);
    AssertTrue('wav high at sample 6', c.InputBit);
    c.AdvanceCycles(727); // total 727 cycles = 16 samples (past end)
    AssertEquals('wav end position', 13, c.PositionSamples);
    AssertFalse('wav input low after end', c.InputBit);
  finally
    c.Free;
  end;
  AssertFalse('unsupported file rejected', c.LoadFile(IncludeTrailingPathDelimiter(fDir) + 'tape.txt'));
  AssertFalse('unsupported file not loaded', c.Loaded);
end;

procedure TTestDAI.TestCassettePorts;
const
  Data: array[0..0] of byte = ($30);
var
  mmu: TDAIMMU;
  c: TDAICassette;
begin
  WriteBytes('ports.dai', Data);
  mmu := NewMMU;
  try
    c := mmu.IO.Cassette;
    AssertTrue('load cassette into MMU', c.LoadFile(IncludeTrailingPathDelimiter(fDir) + 'ports.dai'));
    c.SetMotor(False);
    mmu.IO.AdvanceCycles(0);
    mmu.writeMemory($FD06, $30); // both motors off
    AssertFalse('PORO motors off', c.MotorOn);
    mmu.writeMemory($FD06, $31); // POCAS output high, motors off
    AssertTrue('PORO output high', c.OutputLevel);
    AssertFalse('PORO output high motors off', c.MotorOn);
    mmu.writeMemory($FD06, $30); // output low, motors off
    AssertFalse('PORO output low', c.OutputLevel);
    mmu.writeMemory($FD06, $F0); // bank 3, motors off
    AssertEquals('bank switch preserved', $40, mmu.readMemory($E000));
    AssertFalse('bank write motors off', c.MotorOn);
    mmu.writeMemory($FD06, $10); // motor 1 run
    AssertTrue('motor 1 run', c.MotorOn);
    mmu.IO.AdvanceCycles(4037);
    AssertEquals('PORI mirror position', 89, c.PositionSamples);
    AssertTrue('PORI bit7 high', (mmu.readMemory($FD00) and $80) <> 0);
    AssertTrue('PORI mirror bit7 high', (mmu.readMemory($FD10) and $80) <> 0);
    mmu.IO.AdvanceCycles(4626);
    AssertEquals('PORI second position', 102, c.PositionSamples);
    AssertFalse('PORI bit7 low', (mmu.readMemory($FD00) and $80) <> 0);
    mmu.writeMemory($FD06, $30);
    AssertFalse('PORO stop motors', c.MotorOn);
  finally
    mmu.Free;
  end;
end;

initialization
  RegisterTest(TTestDAI);

end.
