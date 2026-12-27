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
unit uDAISound;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  uDevice,
  uDeviceSDU,
  uCPU,
  SysUtils;

type
  { TDAISoundUnit }

{
  TDAISoundUnit - DAI sound generator: 8253 PIT at $FC00-$FCFF + discrete volumes.

  PIT registers selected by (addr >> 1) and 3: channels 0,1,2 and command.
  Three 2MHz channels produce square/modulated inputs for oscillators 0..2.
  Writes $FC06: control words ($36/$76/$B6 = binary LSB/MSB mode3 square wave);
  writes $FC00/$FC02/$FC04: 16-bit period LSB then MSB.
  Writes $FD04: low/high nibble = volume osc0/osc1 (0..15).
  Writes $FD05: low/high nibble = volume osc2/noise (0..15).
  Mixer uses reference/dai_snd.cpp tables:
    left  = ch0 + ch1 + noise; right = ch1 + ch2 + noise.
  GetSample/CurrentLeft/CurrentRight return signed 16-bit-like levels; noise is
  random per sample. AdvanceCycles() is driven by the CPU cycle callback.
}
  TDAISoundUnit = class(TSoundUnit)
  private
    FCycles: int64;
    FOscVolume: array[0..2] of byte;
    FNoiseVolume: byte;
    FPITCount: array[0..2] of word;
    FPITStart: array[0..2] of int64;
    FPITMode: array[0..2] of byte;
    FPITReadWrite: array[0..2] of byte;
    FPITReadPhase: array[0..2] of byte;
    FPITWritePhase: array[0..2] of byte;
    FPITWriteLatch: array[0..2] of byte;
    FPITLatch: array[0..2] of word;
    FPITLatchValid: array[0..2] of boolean;
    FPITRunning: array[0..2] of boolean;
    FPITBCD: array[0..2] of boolean;
    FRandomState: DWord;
    function PITClockCount(const aIndex: integer): int64;
    function PITOutput(const aIndex: integer; const aCycle: int64): boolean;
    function PITCurrentCount(const aIndex: integer; const aCycle: int64): word;
    procedure PITLoadCount(const aIndex: integer; const aCount: word);
    function NextNoiseBit: byte;
    function GetOscVolume(const aIndex: integer): byte;
  protected
    function SignalReset(const p1, p2: SignalValue): SignalValue; override;
  public
    constructor Create(aHub: TDeviceHub = nil);
    destructor Destroy; override;
    procedure DoTask; override;
  public
    procedure Reset;
    procedure AdvanceCycles(const aCycles: int64);
    function readPIT(const aAddress: iSize16): iSize8;
    procedure writePIT(const aAddress: iSize16; const aValue: iSize8);
    function readPort(const aAddress: iSize16): iSize8;
    procedure writePort(const aAddress: iSize16; const aValue: iSize8);
    procedure GetSample(out aLeft, aRight: integer);
    function CurrentLeft: integer;
    function CurrentRight: integer;
    property Cycles: int64 read FCycles;
    property OscVolume[const aIndex: integer]: byte read GetOscVolume;
    property NoiseVolume: byte read FNoiseVolume;
  end;

implementation

{ TDAISoundUnit }

const
  DAI_OSC_VOLUME_TABLE: array[0..15] of integer = (
    0, 500, 1000, 1500, 2000, 2500, 3000, 3500,
    4000, 4500, 5000, 5500, 6000, 6500, 7000, 7500);
  DAI_NOISE_VOLUME_TABLE: array[0..15] of integer = (
    0, 0, 0, 0, 0, 0, 0, 0, 500, 1000, 1500, 2000, 2500, 3000, 3500, 4000);

constructor TDAISoundUnit.Create(aHub: TDeviceHub);
begin
  inherited Create(aHub);
  FreeOnTerminate := False;
  devDef.conf.devID := DU_SDU;
  devDef.conf.devSubType := DU_SDU_DAI;
  devDef.conf.vendor := EIROCA;
  FRandomState := DWord(GetTickCount64) xor $6C8E9CF5;
  if FRandomState = 0 then begin
    FRandomState := $12345679;
  end;
  Reset;
end;

destructor TDAISoundUnit.Destroy;
begin
  Terminate;
  if Suspended then begin
    Start;
  end;
  inherited Destroy;
end;

procedure TDAISoundUnit.DoTask;
begin
  Sleep(10);
end;

procedure TDAISoundUnit.Reset;
begin
  FCycles := 0;
  FillChar(FOscVolume, SizeOf(FOscVolume), 0);
  FNoiseVolume := 0;
  FillChar(FPITCount, SizeOf(FPITCount), 0);
  FPITStart[0] := 0;
  FPITStart[1] := 0;
  FPITStart[2] := 0;
  FillChar(FPITMode, SizeOf(FPITMode), 0);
  FillChar(FPITReadWrite, SizeOf(FPITReadWrite), 0);
  FillChar(FPITReadPhase, SizeOf(FPITReadPhase), 0);
  FillChar(FPITWritePhase, SizeOf(FPITWritePhase), 0);
  FillChar(FPITWriteLatch, SizeOf(FPITWriteLatch), 0);
  FillChar(FPITLatch, SizeOf(FPITLatch), 0);
  FillChar(FPITLatchValid, SizeOf(FPITLatchValid), 0);
  FillChar(FPITRunning, SizeOf(FPITRunning), 0);
  FillChar(FPITBCD, SizeOf(FPITBCD), 0);
end;

function TDAISoundUnit.SignalReset(const p1, p2: SignalValue): SignalValue;
begin
  Reset;
  Result := inherited SignalReset(p1, p2);
end;

procedure TDAISoundUnit.AdvanceCycles(const aCycles: int64);
var
  i: integer;
begin
  if (aCycles < FCycles) then begin
    for i := 0 to 2 do begin
      if FPITStart[i] > aCycles then begin
        FPITStart[i] := aCycles;
      end;
    end;
  end;
  FCycles := aCycles;
end;

function TDAISoundUnit.PITClockCount(const aIndex: integer): int64;
begin
  Result := FPITCount[aIndex];
  if Result = 0 then begin
    Result := 65536;
  end;
end;

procedure TDAISoundUnit.PITLoadCount(const aIndex: integer; const aCount: word);
begin
  FPITCount[aIndex] := aCount;
  FPITStart[aIndex] := FCycles;
  FPITRunning[aIndex] := True;
  FPITLatchValid[aIndex] := False;
  FPITReadPhase[aIndex] := 0;
end;

function TDAISoundUnit.PITCurrentCount(const aIndex: integer; const aCycle: int64): word;
var
  Count, elapsed, rem: int64;
begin
  Count := PITClockCount(aIndex);
  if not FPITRunning[aIndex] then begin
    Result := word(Count and $FFFF);
    Exit;
  end;
  if aCycle <= FPITStart[aIndex] then begin
    elapsed := 0;
  end
  else begin
    elapsed := aCycle - FPITStart[aIndex];
  end;
  if (FPITMode[aIndex] = 2) or (FPITMode[aIndex] = 3) then begin
    elapsed := elapsed mod Count;
    rem := Count - elapsed;
  end
  else if elapsed >= Count then begin
    rem := 0;
  end
  else begin
    rem := Count - elapsed;
  end;
  Result := word(rem and $FFFF);
end;

function TDAISoundUnit.PITOutput(const aIndex: integer; const aCycle: int64): boolean;
var
  Count, elapsed, high: int64;
begin
  Result := False;
  if not FPITRunning[aIndex] then begin
    Exit;
  end;
  Count := PITClockCount(aIndex);
  if aCycle <= FPITStart[aIndex] then begin
    elapsed := 0;
  end
  else begin
    elapsed := aCycle - FPITStart[aIndex];
  end;
  case FPITMode[aIndex] of
    3: begin
      elapsed := elapsed mod Count;
      high := (Count + 1) div 2;
      Result := elapsed < high;
    end;
    2: begin
      elapsed := elapsed mod Count;
      Result := elapsed <> (Count - 1);
    end;
    0: begin
      Result := elapsed >= Count;
    end;
    1: begin
      Result := elapsed >= Count;
    end;
    4, 5: begin
      elapsed := elapsed mod Count;
      Result := elapsed <> (Count - 1);
    end;
  end;
end;

function TDAISoundUnit.NextNoiseBit: byte;
begin
  FRandomState := FRandomState xor (FRandomState shl 13);
  FRandomState := FRandomState xor (FRandomState shr 17);
  FRandomState := FRandomState xor (FRandomState shl 5);
  Result := byte((FRandomState shr 16) and 1);
end;

function TDAISoundUnit.GetOscVolume(const aIndex: integer): byte;
begin
  if (aIndex >= 0) and (aIndex <= 2) then begin
    Result := FOscVolume[aIndex];
  end
  else begin
    Result := 0;
  end;
end;

function TDAISoundUnit.readPIT(const aAddress: iSize16): iSize8;
var
  idx: integer;
  rw: byte;
  val: word;
begin
  Result := 0;
  idx := (aAddress shr 1) and 3;
  if idx > 2 then begin
    Exit;
  end;
  if FPITLatchValid[idx] then begin
    val := FPITLatch[idx];
  end
  else begin
    val := PITCurrentCount(idx, FCycles);
  end;
  rw := FPITReadWrite[idx];
  case rw of
    1: begin
      Result := byte(val and $FF);
      if FPITLatchValid[idx] then begin
        FPITLatchValid[idx] := False;
      end;
    end;
    2: begin
      Result := byte((val shr 8) and $FF);
      if FPITLatchValid[idx] then begin
        FPITLatchValid[idx] := False;
      end;
    end;
    3: begin
      if FPITReadPhase[idx] = 0 then begin
        Result := byte(val and $FF);
        FPITReadPhase[idx] := 1;
      end
      else begin
        Result := byte((val shr 8) and $FF);
        FPITReadPhase[idx] := 0;
        if FPITLatchValid[idx] then begin
          FPITLatchValid[idx] := False;
        end;
      end;
    end;
  end;
end;

procedure TDAISoundUnit.writePIT(const aAddress: iSize16; const aValue: iSize8);
var
  idx, cwidx, rw: integer;
  cw, v: byte;
begin
  idx := (aAddress shr 1) and 3;
  v := byte(aValue);
  if idx = 3 then begin
    cw := v;
    cwidx := (cw shr 6) and 3;
    if cwidx > 2 then begin
      Exit;
    end;
    rw := (cw shr 4) and 3;
    if rw = 0 then begin
      FPITLatch[cwidx] := PITCurrentCount(cwidx, FCycles);
      FPITLatchValid[cwidx] := True;
      FPITReadPhase[cwidx] := 0;
      Exit;
    end;
    FPITMode[cwidx] := (cw shr 1) and 7;
    FPITReadWrite[cwidx] := rw;
    FPITBCD[cwidx] := (cw and 1) <> 0;
    FPITWritePhase[cwidx] := 0;
    FPITReadPhase[cwidx] := 0;
    FPITLatchValid[cwidx] := False;
    FPITRunning[cwidx] := False;
    FPITCount[cwidx] := 0;
  end
  else begin
    case FPITReadWrite[idx] of
      1: begin
        PITLoadCount(idx, word(v));
      end;
      2: begin
        PITLoadCount(idx, word(v) shl 8);
      end;
      3: begin
        if FPITWritePhase[idx] = 0 then begin
          FPITWriteLatch[idx] := v;
          FPITWritePhase[idx] := 1;
        end
        else begin
          PITLoadCount(idx, word(FPITWriteLatch[idx]) or (word(v) shl 8));
          FPITWritePhase[idx] := 0;
        end;
      end;
    end;
  end;
end;

function TDAISoundUnit.readPort(const aAddress: iSize16): iSize8;
begin
  Result := 0;
  case (aAddress and $0F) of
    4: begin
      Result := FOscVolume[0] or (FOscVolume[1] shl 4);
    end;
    5: begin
      Result := FOscVolume[2] or (FNoiseVolume shl 4);
    end;
  end;
end;

procedure TDAISoundUnit.writePort(const aAddress: iSize16; const aValue: iSize8);
var
  v: byte;
begin
  v := byte(aValue);
  case (aAddress and $0F) of
    4: begin
      FOscVolume[0] := v and $0F;
      FOscVolume[1] := (v shr 4) and $0F;
    end;
    5: begin
      FOscVolume[2] := v and $0F;
      FNoiseVolume := (v shr 4) and $0F;
    end;
  end;
end;

procedure TDAISoundUnit.GetSample(out aLeft, aRight: integer);
var
  ch0, ch1, ch2, noise: integer;
begin
  if PITOutput(0, FCycles) then begin
    ch0 := DAI_OSC_VOLUME_TABLE[FOscVolume[0]];
  end
  else begin
    ch0 := -DAI_OSC_VOLUME_TABLE[FOscVolume[0]];
  end;
  if PITOutput(1, FCycles) then begin
    ch1 := DAI_OSC_VOLUME_TABLE[FOscVolume[1]];
  end
  else begin
    ch1 := -DAI_OSC_VOLUME_TABLE[FOscVolume[1]];
  end;
  if PITOutput(2, FCycles) then begin
    ch2 := DAI_OSC_VOLUME_TABLE[FOscVolume[2]];
  end
  else begin
    ch2 := -DAI_OSC_VOLUME_TABLE[FOscVolume[2]];
  end;
  if NextNoiseBit() <> 0 then begin
    noise := DAI_NOISE_VOLUME_TABLE[FNoiseVolume];
  end
  else begin
    noise := -DAI_NOISE_VOLUME_TABLE[FNoiseVolume];
  end;
  aLeft := ch0 + ch1 + noise;
  aRight := ch1 + ch2 + noise;
end;

function TDAISoundUnit.CurrentLeft: integer;
var
  right: integer;
begin
  GetSample(Result, right);
end;

function TDAISoundUnit.CurrentRight: integer;
var
  left: integer;
begin
  GetSample(left, Result);
end;

end.
