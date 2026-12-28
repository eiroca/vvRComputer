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
unit uDAICassette;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  Classes, SysUtils, uDAI;

const
  DAI_TAPE_SAMPLE_RATE = 44100;
  DAI_TAPE_PRELEADER = 89;
  DAI_TAPE_LEADER = 1976;
  DAI_TAPE_TRAILER = 74;

type
  TDAICassette = class
  private
    FBits: array of byte;
    FDurs: array of integer;
    FRunCount: integer;
    FRunIndex: integer;
    FRunRemaining: int64;
    FSampleRate: integer;
    FTotalSamples: int64;
    FPositionSamples: int64;
    FTimeAccum: int64;
    FLastCycle: int64;
    FLastCycleValid: boolean;
    FMotorOn: boolean;
    FOutputLevel: boolean;
    FLoaded: boolean;
    FKind: string;
    FFileName: string;
    FLastError: string;
    procedure ClearRuns;
    procedure GrowRuns(const aMinCapacity: integer);
    procedure AddRun(const aBit: boolean; const aDuration: integer);
    procedure AddSymbolP;
    procedure AddSymbolL;
    procedure AddSymbolT;
    procedure AddSymbol(const aBit: boolean);
    procedure AddByte(const aValue: byte);
    procedure RewindPlayback;
    procedure AdvanceSamples(const aCount: int64);
    function LoadDAIData(const aFileName: string): boolean;
    function LoadWAVData(const aFileName: string): boolean;
  public
    constructor Create;
    destructor Destroy; override;
    function LoadFile(const aFileName: string): boolean;
    function LoadDAI(const aFileName: string): boolean;
    function LoadWAV(const aFileName: string): boolean;
    procedure Unload;
    procedure Rewind;
    procedure SetMotor(const aRun: boolean);
    procedure SetOutput(const aLevel: boolean);
    procedure AdvanceCycles(const aCycles: int64);
    function GetInputBit: boolean;
    property Loaded: boolean read FLoaded;
    property Kind: string read FKind;
    property FileName: string read FFileName;
    property LastError: string read FLastError;
    property SampleRate: integer read FSampleRate;
    property TotalSamples: int64 read FTotalSamples;
    property PositionSamples: int64 read FPositionSamples;
    property RunCount: integer read FRunCount;
    property MotorOn: boolean read FMotorOn;
    property OutputLevel: boolean read FOutputLevel;
    property InputBit: boolean read GetInputBit;
    function DurationSeconds: double;
  end;

implementation

const
  DAI_WAV_HEADER_RIFF = 'RIFF';
  DAI_WAV_HEADER_WAVE = 'WAVE';
  DAI_WAV_HEADER_FMT = 'fmt ';
  DAI_WAV_HEADER_DATA = 'data';
  DAI_WAV_FORMAT_PCM: word = 1;
  DAI_WAV_CHANNELS_MONO: word = 1;
  DAI_WAV_BITS_16: word = 16;

function LE16(const aLo, aHi: byte): word; inline;
begin
  Result := word(aLo) or (word(aHi) shl 8);
end;

function LE32(const aB0, aB1, aB2, aB3: byte): DWord; inline;
begin
  Result := DWord(aB0) or (DWord(aB1) shl 8) or (DWord(aB2) shl 16) or (DWord(aB3) shl 24);
end;

{ TDAICassette }

constructor TDAICassette.Create;
begin
  inherited Create;
  FRunCount := 0;
  FRunIndex := 0;
  FRunRemaining := 0;
  FSampleRate := DAI_TAPE_SAMPLE_RATE;
  FTotalSamples := 0;
  FPositionSamples := 0;
  FTimeAccum := 0;
  FLastCycle := 0;
  FLastCycleValid := False;
  FMotorOn := False;
  FOutputLevel := False;
  FLoaded := False;
  FKind := '';
  FFileName := '';
  FLastError := '';
  ClearRuns;
end;

destructor TDAICassette.Destroy;
begin
  Unload;
  inherited Destroy;
end;

procedure TDAICassette.ClearRuns;
begin
  SetLength(FBits, 0);
  SetLength(FDurs, 0);
  FRunCount := 0;
  FRunIndex := 0;
  FRunRemaining := 0;
  FTotalSamples := 0;
  FPositionSamples := 0;
  FTimeAccum := 0;
end;

procedure TDAICassette.GrowRuns(const aMinCapacity: integer);
var
  newCap: integer;
begin
  newCap := Length(FBits);
  if (newCap < 1024) then begin
    newCap := 1024;
  end;
  while (newCap < aMinCapacity) do begin
    newCap := newCap * 2;
  end;
  SetLength(FBits, newCap);
  SetLength(FDurs, newCap);
end;

procedure TDAICassette.AddRun(const aBit: boolean; const aDuration: integer);
var
  b: byte;
begin
  if (aDuration <= 0) then begin
    Exit;
  end;
  b := Ord(aBit);
  if (FRunCount > 0) and (FBits[FRunCount - 1] = b) then begin
    Inc(FDurs[FRunCount - 1], aDuration);
  end
  else begin
    if (FRunCount >= Length(FBits)) then begin
      GrowRuns(FRunCount + 1);
    end;
    FBits[FRunCount] := b;
    FDurs[FRunCount] := aDuration;
    Inc(FRunCount);
  end;
  Inc(FTotalSamples, aDuration);
end;

procedure TDAICassette.AddSymbolP;
begin
  // Pre-Leader: 1 x 00-80
  AddRun(False, 1);
end;

procedure TDAICassette.AddSymbolL;
begin
  // Leader: 7 x FF-7F / 7 x 00-80 / 7 x FF-7F / 7 x 00-80 (at 44.1 kHz)
  AddRun(True, 13);
  AddRun(False, 13);
  AddRun(True, 13);
  AddRun(False, 13);
end;

procedure TDAICassette.AddSymbolT;
begin
  // Trailer: 9 x FF-7F / 9 x 00-80 / 12 x FF-7F / 13 x 00-80
  AddRun(True, 9);
  AddRun(False, 9);
  AddRun(True, 12);
  AddRun(False, 13);
end;

procedure TDAICassette.AddSymbol(const aBit: boolean);
var
  longHalf, shortHalf: integer;
begin
  // Bit 1: 21 high / 21 low / 13 high / 13 low
  // Bit 0: 13 high / 13 low / 21 high / 21 low
  if aBit then begin
    longHalf := 21;
    shortHalf := 13;
  end
  else begin
    longHalf := 13;
    shortHalf := 21;
  end;
  AddRun(True, longHalf);
  AddRun(False, longHalf);
  AddRun(True, shortHalf);
  AddRun(False, shortHalf);
end;

procedure TDAICassette.AddByte(const aValue: byte);
var
  i: integer;
begin
  for i := 7 downto 0 do begin
    AddSymbol((aValue and (1 shl i)) <> 0);
  end;
end;

procedure TDAICassette.RewindPlayback;
begin
  FRunIndex := 0;
  if (FRunCount > 0) then begin
    FRunRemaining := FDurs[0];
  end
  else begin
    FRunRemaining := 0;
  end;
  FPositionSamples := 0;
  FTimeAccum := 0;
  FLastCycleValid := False;
end;

procedure TDAICassette.AdvanceSamples(const aCount: int64);
var
  n: int64;
begin
  n := aCount;
  while (n > 0) and (FRunIndex < FRunCount) do begin
    if (FRunRemaining > 0) then begin
      if (n < FRunRemaining) then begin
        Dec(FRunRemaining, n);
        Inc(FPositionSamples, n);
        n := 0;
        Break;
      end;
      Dec(n, FRunRemaining);
      Inc(FPositionSamples, FRunRemaining);
      FRunRemaining := 0;
    end;
    Inc(FRunIndex);
    if (FRunIndex < FRunCount) then begin
      FRunRemaining := FDurs[FRunIndex];
    end;
  end;
  if (n > 0) and (FRunIndex >= FRunCount) then begin
    if (FPositionSamples < FTotalSamples) then begin
      Inc(FPositionSamples, n);
      if (FPositionSamples > FTotalSamples) then begin
        FPositionSamples := FTotalSamples;
      end;
    end;
  end;
end;

function TDAICassette.LoadDAIData(const aFileName: string): boolean;
var
  fs: TFileStream;
  Data: array of byte;
  size, i: integer;
begin
  Result := False;
  FLastError := '';
  fs := nil;
  try
    try
      fs := TFileStream.Create(aFileName, fmOpenRead or fmShareDenyNone);
      size := fs.Size;
      if (size <= 0) then begin
        FLastError := 'Empty DAI file';
        Exit;
      end;
      if (int64(size) > 256 * 1024 * 1024) then begin
        FLastError := 'DAI file too large';
        Exit;
      end;
      SetLength(Data, size);
      fs.ReadBuffer(Data[0], size);
      ClearRuns;
      // Pre-leader
      for i := 1 to DAI_TAPE_PRELEADER do begin
        AddSymbolP;
      end;
      // Leader
      for i := 1 to DAI_TAPE_LEADER do begin
        AddSymbolL;
      end;
      // Preamble bit and flag byte $55
      AddSymbol(True);
      AddByte($55);
      // File data (file type byte + blocks)
      for i := 0 to size - 1 do begin
        AddByte(Data[i]);
      end;
      // Trailer
      for i := 1 to DAI_TAPE_TRAILER do begin
        AddSymbolT;
      end;
      AddSymbol(True);
      FSampleRate := DAI_TAPE_SAMPLE_RATE;
      FKind := 'DAI';
      FLoaded := True;
      RewindPlayback;
      Result := True;
    except
      on E: Exception do begin
        FLastError := E.Message;
        ClearRuns;
        FLoaded := False;
        FKind := '';
      end;
    end;
  finally
    if (fs <> nil) then begin
      fs.Free;
    end;
  end;
end;

function TDAICassette.LoadWAVData(const aFileName: string): boolean;
var
  fs: TFileStream;
  fileSize: int64;
  riffHdr: array[0..11] of byte;
  chunkHdr: array[0..7] of byte;
  fmtBuf: array[0..15] of byte;
  chunkName: string;
  chunkSize: DWord;
  fmtOk: boolean;
  dataStart, dataSize: int64;
  formatTag, channels, bitsPerSample, blockAlign: word;
  wavRate, avgBytesPerSec: DWord;
  sample: smallint;
  buf: array[0..8191] of byte;
  bytesRead, i: integer;
  sampleCount: int64;
begin
  Result := False;
  FLastError := '';
  fs := nil;
  fmtOk := False;
  dataStart := -1;
  dataSize := 0;
  try
    try
      fs := TFileStream.Create(aFileName, fmOpenRead or fmShareDenyNone);
      fileSize := fs.Size;
      if (fileSize < 20) then begin
        FLastError := 'Invalid WAV file';
        Exit;
      end;
      if (fs.Read(riffHdr, SizeOf(riffHdr)) <> SizeOf(riffHdr)) then begin
        FLastError := 'Invalid WAV header';
        Exit;
      end;
      if (LE32(riffHdr[0], riffHdr[1], riffHdr[2], riffHdr[3]) <> $46464952) or (LE32(riffHdr[8], riffHdr[9], riffHdr[10], riffHdr[11]) <> $45564157) then begin
        // 'RIFF' and 'WAVE' little endian
        FLastError := 'Invalid RIFF/WAVE header';
        Exit;
      end;
      while (fs.Position + SizeOf(chunkHdr)) <= fileSize do begin
        if (fs.Read(chunkHdr, SizeOf(chunkHdr)) <> SizeOf(chunkHdr)) then begin
          FLastError := 'Invalid WAV chunk';
          Exit;
        end;
        chunkName := chr(chunkHdr[0]) + chr(chunkHdr[1]) + chr(chunkHdr[2]) + chr(chunkHdr[3]);
        chunkSize := LE32(chunkHdr[4], chunkHdr[5], chunkHdr[6], chunkHdr[7]);
        if (int64(chunkSize) > (fileSize - fs.Position)) then begin
          FLastError := 'Invalid WAV chunk size';
          Exit;
        end;
        if (chunkName = DAI_WAV_HEADER_FMT) then begin
          if (chunkSize < SizeOf(fmtBuf)) then begin
            FLastError := 'Invalid WAV format chunk';
            Exit;
          end;
          if (fs.Read(fmtBuf, SizeOf(fmtBuf)) <> SizeOf(fmtBuf)) then begin
            FLastError := 'Invalid WAV format chunk';
            Exit;
          end;
          formatTag := LE16(fmtBuf[0], fmtBuf[1]);
          channels := LE16(fmtBuf[2], fmtBuf[3]);
          wavRate := LE32(fmtBuf[4], fmtBuf[5], fmtBuf[6], fmtBuf[7]);
          avgBytesPerSec := LE32(fmtBuf[8], fmtBuf[9], fmtBuf[10], fmtBuf[11]);
          blockAlign := LE16(fmtBuf[12], fmtBuf[13]);
          bitsPerSample := LE16(fmtBuf[14], fmtBuf[15]);
          fmtOk := (formatTag = DAI_WAV_FORMAT_PCM) and (channels = DAI_WAV_CHANNELS_MONO) and (wavRate = DAI_TAPE_SAMPLE_RATE) and
            (avgBytesPerSec = DAI_TAPE_SAMPLE_RATE * 2) and (blockAlign = 2) and (bitsPerSample = DAI_WAV_BITS_16);
          if not fmtOk then begin
            FLastError := 'Unsupported WAV format';
            Exit;
          end;
          if (int64(chunkSize) > SizeOf(fmtBuf)) then begin
            fs.Position := fs.Position + int64(chunkSize - SizeOf(fmtBuf));
          end;
          if odd(chunkSize) then begin
            if (fs.Position < fileSize) then begin
              fs.Position := fs.Position + 1;
            end;
          end;
        end
        else if (chunkName = DAI_WAV_HEADER_DATA) then begin
          dataStart := fs.Position;
          dataSize := chunkSize;
          Break;
        end
        else begin
          fs.Position := fs.Position + int64(chunkSize);
          if odd(chunkSize) then begin
            if (fs.Position < fileSize) then begin
              fs.Position := fs.Position + 1;
            end;
          end;
        end;
      end;
      if (not fmtOk) or (dataStart < 0) then begin
        if (FLastError = '') then begin
          FLastError := 'WAV data chunk not found';
        end;
        Exit;
      end;
      if (dataStart + dataSize > fileSize) then begin
        FLastError := 'Invalid WAV data size';
        Exit;
      end;
      ClearRuns;
      fs.Position := dataStart;
      sampleCount := dataSize div 2;
      while (sampleCount > 0) do begin
        bytesRead := sampleCount * 2;
        if (bytesRead > SizeOf(buf)) then begin
          bytesRead := SizeOf(buf) and not 1;
        end;
        if (fs.Read(buf, bytesRead) <> bytesRead) then begin
          FLastError := 'Unable to read WAV data';
          ClearRuns;
          Exit;
        end;
        for i := 0 to (bytesRead div 2) - 1 do begin
          sample := smallint(LE16(buf[i * 2], buf[i * 2 + 1]));
          AddRun(sample >= 0, 1);
        end;
        Dec(sampleCount, bytesRead div 2);
      end;
      FSampleRate := DAI_TAPE_SAMPLE_RATE;
      FKind := 'WAV';
      FLoaded := True;
      RewindPlayback;
      Result := True;
    except
      on E: Exception do begin
        FLastError := E.Message;
        ClearRuns;
        FLoaded := False;
        FKind := '';
      end;
    end;
  finally
    if (fs <> nil) then begin
      fs.Free;
    end;
  end;
end;

function TDAICassette.LoadDAI(const aFileName: string): boolean;
begin
  ClearRuns;
  FLoaded := False;
  FKind := '';
  FFileName := '';
  FLastError := '';
  FMotorOn := False;
  FOutputLevel := False;
  FLastCycle := 0;
  FLastCycleValid := False;
  Result := LoadDAIData(aFileName);
  if Result then begin
    FFileName := aFileName;
  end
  else begin
    FLoaded := False;
  end;
end;

function TDAICassette.LoadWAV(const aFileName: string): boolean;
begin
  ClearRuns;
  FLoaded := False;
  FKind := '';
  FFileName := '';
  FLastError := '';
  FMotorOn := False;
  FOutputLevel := False;
  FLastCycle := 0;
  FLastCycleValid := False;
  Result := LoadWAVData(aFileName);
  if Result then begin
    FFileName := aFileName;
  end
  else begin
    FLoaded := False;
  end;
end;

function TDAICassette.LoadFile(const aFileName: string): boolean;
var
  ext: string;
begin
  ext := LowerCase(ExtractFileExt(aFileName));
  if (ext = '.wav') then begin
    Result := LoadWAV(aFileName);
  end
  else if (ext = '.dai') then begin
    Result := LoadDAI(aFileName);
  end
  else begin
    ClearRuns;
    FLoaded := False;
    FKind := '';
    FFileName := '';
    FLastError := 'Unsupported file type: ' + ext;
    FMotorOn := False;
    FOutputLevel := False;
    FLastCycle := 0;
    FLastCycleValid := False;
    Result := False;
  end;
end;

procedure TDAICassette.Unload;
begin
  ClearRuns;
  FLoaded := False;
  FKind := '';
  FFileName := '';
  FLastError := '';
  FMotorOn := False;
  FOutputLevel := False;
  FLastCycle := 0;
  FLastCycleValid := False;
end;

procedure TDAICassette.Rewind;
begin
  RewindPlayback;
end;

procedure TDAICassette.SetMotor(const aRun: boolean);
begin
  // Starting playback from a non-zero position (for example after a previous
  // LOAD stopped the deck at the end of the tape) rewinds to the beginning so
  // the firmware can find the leader again instead of waiting forever.
  if aRun and (not FMotorOn) and FLoaded and (FPositionSamples > 0) then begin
    RewindPlayback;
  end;
  FMotorOn := aRun;
end;

procedure TDAICassette.SetOutput(const aLevel: boolean);
begin
  FOutputLevel := aLevel;
end;

procedure TDAICassette.AdvanceCycles(const aCycles: int64);
var
  delta, samples: int64;
  acc: int64;
begin
  if not FLastCycleValid then begin
    FLastCycle := aCycles;
    FLastCycleValid := True;
    Exit;
  end;
  if (aCycles < FLastCycle) then begin
    // CPU cycles restarted: rebase the tape clock without moving the tape.
    FLastCycle := aCycles;
    Exit;
  end;
  if (aCycles = FLastCycle) then begin
    Exit;
  end;
  delta := aCycles - FLastCycle;
  FLastCycle := aCycles;
  if (not FLoaded) or (not FMotorOn) then begin
    Exit;
  end;
  acc := FTimeAccum + delta * FSampleRate;
  samples := acc div DAI_CPU_CLOCK;
  FTimeAccum := acc mod DAI_CPU_CLOCK;
  if (samples > 0) then begin
    AdvanceSamples(samples);
  end;
end;

function TDAICassette.GetInputBit: boolean;
begin
  Result := FLoaded and FMotorOn and (FRunIndex < FRunCount) and (FBits[FRunIndex] <> 0);
end;

function TDAICassette.DurationSeconds: double;
begin
  if (FSampleRate <= 0) then begin
    Result := 0;
  end
  else begin
    Result := FTotalSamples / FSampleRate;
  end;
end;

end.
