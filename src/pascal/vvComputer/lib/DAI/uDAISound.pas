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
  SyncObjs,
  uDevice,
  uDeviceSDU,
  uCPU,
  uDAI,
  openal,
  SysUtils;

const
  DAI_AUDIO_SAMPLE_RATE = 44100;
  DAI_AUDIO_BUFFER_FRAMES = 512;
  DAI_AUDIO_BUFFER_COUNT = 8;
  DAI_AUDIO_PREBUFFER_BUFFERS = 4;
  DAI_AUDIO_RING_FRAMES = 32768;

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

  When created with aEnableAudio, AdvanceCycles also renders the emulated sound
  at 44.1 kHz into a ring buffer; the device thread streams it to OpenAL as
  stereo 16-bit PCM.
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
    FLock: TCriticalSection;
    FAudioEnabled: boolean;
    FAudioOpenAttempted: boolean;
    FAudioAvailable: boolean;
    FAudioDevice: PALCdevice;
    FAudioContext: PALCcontext;
    FAudioSource: ALuint;
    FAudioBuffers: array[0..DAI_AUDIO_BUFFER_COUNT - 1] of ALuint;
    FAudioBufferBusy: array[0..DAI_AUDIO_BUFFER_COUNT - 1] of boolean;
    FAudioBusyCount: integer;
    FAudioStarted: boolean;
    FAudioMixBuf: array[0..(DAI_AUDIO_BUFFER_FRAMES * 2) - 1] of int16;
    FAudioRing: array[0..DAI_AUDIO_RING_FRAMES - 1] of record
      Left: int16;
      Right: int16;
    end;
    FAudioRingHead: integer;
    FAudioRingTail: integer;
    FAudioRingCount: integer;
    FAudioSampleIndex: int64;
    FAudioFramesGenerated: int64;
    FAudioError: string;
    function PITClockCount(const aIndex: integer): int64;
    function PITOutput(const aIndex: integer; const aCycle: int64): boolean;
    function PITCurrentCount(const aIndex: integer; const aCycle: int64): word;
    procedure PITLoadCount(const aIndex: integer; const aCount: word);
    function NextNoiseBit: byte;
    function GetOscVolume(const aIndex: integer): byte;
    procedure ComputeSample(const aCycle: int64; out aLeft, aRight: int32);
    procedure RenderAudioTo(const aCycle: int64);
    procedure EnqueueAudioSample(const aLeft, aRight: int16);
    procedure ClearAudioRing;
    function PopAudioFrames(const aCount: integer): integer;
    procedure InitAudio;
    procedure CloseAudio;
    procedure ServiceAudio;
    procedure SetAudioEnabled(const aValue: boolean);
  protected
    function SignalReset(const p1, p2: SignalValue): SignalValue; override;
  public
    constructor Create(aHub: TDeviceHub = nil; const aEnableAudio: boolean = False);
    destructor Destroy; override;
    procedure Execute; override;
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
    property AudioEnabled: boolean read FAudioEnabled write SetAudioEnabled;
    property AudioAvailable: boolean read FAudioAvailable;
    property AudioError: string read FAudioError;
    property AudioFramesGenerated: int64 read FAudioFramesGenerated;
    property AudioBufferedFrames: integer read FAudioRingCount;
  end;

implementation

{ TDAISoundUnit }

const
  DAI_OSC_VOLUME_TABLE: array[0..15] of integer = (
    0, 500, 1000, 1500, 2000, 2500, 3000, 3500,
    4000, 4500, 5000, 5500, 6000, 6500, 7000, 7500);
  DAI_NOISE_VOLUME_TABLE: array[0..15] of integer = (
    0, 0, 0, 0, 0, 0, 0, 0, 500, 1000, 1500, 2000, 2500, 3000, 3500, 4000);

constructor TDAISoundUnit.Create(aHub: TDeviceHub = nil; const aEnableAudio: boolean = False);
begin
  inherited Create(aHub);
  FreeOnTerminate := False;
  devDef.conf.devID := DU_SDU;
  devDef.conf.devSubType := DU_SDU_DAI;
  devDef.conf.vendor := EIROCA;
  FLock := TCriticalSection.Create;
  FAudioEnabled := aEnableAudio;
  FAudioOpenAttempted := False;
  FAudioAvailable := False;
  FAudioDevice := nil;
  FAudioContext := nil;
  FAudioSource := 0;
  FillChar(FAudioBuffers, SizeOf(FAudioBuffers), 0);
  FillChar(FAudioBufferBusy, SizeOf(FAudioBufferBusy), 0);
  FAudioBusyCount := 0;
  FAudioStarted := False;
  FAudioRingHead := 0;
  FAudioRingTail := 0;
  FAudioRingCount := 0;
  FAudioSampleIndex := 0;
  FAudioFramesGenerated := 0;
  FAudioError := '';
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
  if (not Finished) and (ThreadID <> GetCurrentThreadID) then begin
    WaitFor;
  end;
  FreeAndNil(FLock);
  inherited Destroy;
end;

procedure TDAISoundUnit.Execute;
begin
  inherited Execute;
  CloseAudio;
end;

procedure TDAISoundUnit.DoTask;
begin
  if not FAudioEnabled then begin
    if FAudioAvailable then begin
      CloseAudio;
    end;
    FAudioOpenAttempted := False;
    Sleep(10);
    Exit;
  end;
  if not FAudioOpenAttempted then begin
    InitAudio;
    if not FAudioAvailable then begin
      Sleep(10);
      Exit;
    end;
  end;
  if not FAudioAvailable then begin
    Sleep(10);
    Exit;
  end;
  ServiceAudio;
  Sleep(1);
end;

procedure TDAISoundUnit.SetAudioEnabled(const aValue: boolean);
begin
  FLock.Enter;
  try
    if FAudioEnabled = aValue then begin
      Exit;
    end;
    FAudioEnabled := aValue;
    ClearAudioRing;
    FAudioSampleIndex := ((FCycles + 1) * DAI_AUDIO_SAMPLE_RATE - 1) div DAI_CPU_CLOCK;
    if FAudioSampleIndex < 0 then begin
      FAudioSampleIndex := 0;
    end;
  finally
    FLock.Leave;
  end;
end;

procedure TDAISoundUnit.Reset;
begin
  FLock.Enter;
  try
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
    FAudioSampleIndex := 0;
    FAudioFramesGenerated := 0;
    ClearAudioRing;
  finally
    FLock.Leave;
  end;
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
  FLock.Enter;
  try
    if (aCycles < FCycles) then begin
      for i := 0 to 2 do begin
        if FPITStart[i] > aCycles then begin
          FPITStart[i] := aCycles;
        end;
      end;
      FAudioSampleIndex := 0;
      ClearAudioRing;
    end;
    if FAudioEnabled and (aCycles >= FCycles) then begin
      RenderAudioTo(aCycles);
    end;
    FCycles := aCycles;
  finally
    FLock.Leave;
  end;
end;

procedure TDAISoundUnit.ClearAudioRing;
begin
  FAudioRingHead := 0;
  FAudioRingTail := 0;
  FAudioRingCount := 0;
end;

procedure TDAISoundUnit.EnqueueAudioSample(const aLeft, aRight: int16);
begin
  if (FAudioRingCount >= DAI_AUDIO_RING_FRAMES) then begin
    FAudioRingHead := (FAudioRingHead + 1) mod DAI_AUDIO_RING_FRAMES;
    Dec(FAudioRingCount);
  end;
  FAudioRing[FAudioRingTail].Left := aLeft;
  FAudioRing[FAudioRingTail].Right := aRight;
  FAudioRingTail := (FAudioRingTail + 1) mod DAI_AUDIO_RING_FRAMES;
  Inc(FAudioRingCount);
end;

function TDAISoundUnit.PopAudioFrames(const aCount: integer): integer;
var
  idx, s: integer;
begin
  Result := 0;
  s := 0;
  while (Result < aCount) and (FAudioRingCount > 0) do begin
    idx := FAudioRingHead;
    FAudioRingHead := (FAudioRingHead + 1) mod DAI_AUDIO_RING_FRAMES;
    Dec(FAudioRingCount);
    FAudioMixBuf[s] := FAudioRing[idx].Left;
    FAudioMixBuf[s + 1] := FAudioRing[idx].Right;
    Inc(s, 2);
    Inc(Result);
  end;
end;

procedure TDAISoundUnit.ComputeSample(const aCycle: int64; out aLeft, aRight: int32);
var
  ch0, ch1, ch2, noise: int32;
begin
  if PITOutput(0, aCycle) then begin
    ch0 := DAI_OSC_VOLUME_TABLE[FOscVolume[0]];
  end
  else begin
    ch0 := -DAI_OSC_VOLUME_TABLE[FOscVolume[0]];
  end;
  if PITOutput(1, aCycle) then begin
    ch1 := DAI_OSC_VOLUME_TABLE[FOscVolume[1]];
  end
  else begin
    ch1 := -DAI_OSC_VOLUME_TABLE[FOscVolume[1]];
  end;
  if PITOutput(2, aCycle) then begin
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

procedure TDAISoundUnit.RenderAudioTo(const aCycle: int64);
var
  maxSamples: int64;
  sampleCycle: int64;
  l, r: int32;
begin
  if (aCycle < 0) then begin
    Exit;
  end;
  maxSamples := ((aCycle + 1) * DAI_AUDIO_SAMPLE_RATE - 1) div DAI_CPU_CLOCK;
  while (FAudioSampleIndex < maxSamples) do begin
    Inc(FAudioSampleIndex);
    sampleCycle := (FAudioSampleIndex * DAI_CPU_CLOCK) div DAI_AUDIO_SAMPLE_RATE;
    ComputeSample(sampleCycle, l, r);
    if l > High(int16) then begin
      l := High(int16);
    end
    else if l < Low(int16) then begin
      l := Low(int16);
    end;
    if r > High(int16) then begin
      r := High(int16);
    end
    else if r < Low(int16) then begin
      r := Low(int16);
    end;
    EnqueueAudioSample(int16(l), int16(r));
    Inc(FAudioFramesGenerated);
  end;
end;

procedure TDAISoundUnit.InitAudio;
var
  i: integer;
  err: string;
  devName: PALCchar;
  alErr: ALenum;
begin
  FAudioOpenAttempted := True;
  FAudioAvailable := False;
  FAudioError := '';
  FAudioDevice := alcOpenDevice(nil);
  if FAudioDevice = nil then begin
    FAudioError := 'cannot open OpenAL audio device';
    logMessage(FAudioError + '; sound output disabled');
    CloseAudio;
    Exit;
  end;
  FAudioContext := alcCreateContext(FAudioDevice, nil);
  if FAudioContext = nil then begin
    FAudioError := 'cannot create OpenAL context: ALC error $' + IntToHex(alcGetError(FAudioDevice), 4);
    logMessage(FAudioError + '; sound output disabled');
    CloseAudio;
    Exit;
  end;
  if not alcMakeContextCurrent(FAudioContext) then begin
    FAudioError := 'cannot activate OpenAL context';
    logMessage(FAudioError + '; sound output disabled');
    CloseAudio;
    Exit;
  end;
  alGetError();
  alGenSources(1, @FAudioSource);
  alSourcef(FAudioSource, AL_PITCH, 1.0);
  alSourcef(FAudioSource, AL_GAIN, 1.0);
  alSourcei(FAudioSource, AL_SOURCE_RELATIVE, AL_TRUE);
  alSource3f(FAudioSource, AL_POSITION, 0.0, 0.0, 0.0);
  alGenBuffers(DAI_AUDIO_BUFFER_COUNT, @FAudioBuffers[0]);
  alErr := alGetError();
  if (alErr <> AL_NO_ERROR) or (FAudioSource = 0) or (FAudioBuffers[0] = 0) then begin
    FAudioError := 'cannot create OpenAL objects: AL error $' + IntToHex(alErr, 4);
    logMessage(FAudioError + '; sound output disabled');
    CloseAudio;
    Exit;
  end;
  for i := 0 to DAI_AUDIO_BUFFER_COUNT - 1 do begin
    FAudioBufferBusy[i] := False;
  end;
  FAudioBusyCount := 0;
  FAudioStarted := False;
  FAudioAvailable := True;
  devName := alcGetString(FAudioDevice, ALC_DEVICE_SPECIFIER);
  if devName = nil then begin
    err := 'OpenAL';
  end
  else begin
    err := string(PAnsiChar(devName));
  end;
  logMessage('OpenAL sound output initialized: ' + err + ' ' + IntToStr(DAI_AUDIO_SAMPLE_RATE) + ' Hz stereo 16-bit');
end;

procedure TDAISoundUnit.CloseAudio;
var
  i: integer;
begin
  FAudioAvailable := False;
  if FAudioSource <> 0 then begin
    alSourceStop(FAudioSource);
    alDeleteSources(1, @FAudioSource);
    FAudioSource := 0;
  end;
  if FAudioBuffers[0] <> 0 then begin
    alDeleteBuffers(DAI_AUDIO_BUFFER_COUNT, @FAudioBuffers[0]);
  end;
  for i := 0 to DAI_AUDIO_BUFFER_COUNT - 1 do begin
    FAudioBuffers[i] := 0;
    FAudioBufferBusy[i] := False;
  end;
  FAudioBusyCount := 0;
  FAudioStarted := False;
  if FAudioContext <> nil then begin
    alcMakeContextCurrent(nil);
    alcDestroyContext(FAudioContext);
    FAudioContext := nil;
  end;
  if FAudioDevice <> nil then begin
    alcCloseDevice(FAudioDevice);
    FAudioDevice := nil;
  end;
end;

procedure TDAISoundUnit.ServiceAudio;
var
  processed, state: ALint;
  buf: ALuint;
  i, idx, frames: integer;
begin
  processed := 0;
  state := AL_STOPPED;
  alGetSourcei(FAudioSource, AL_BUFFERS_PROCESSED, processed);
  while processed > 0 do begin
    buf := 0;
    alSourceUnqueueBuffers(FAudioSource, 1, @buf);
    Dec(processed);
    if buf <> 0 then begin
      for i := 0 to DAI_AUDIO_BUFFER_COUNT - 1 do begin
        if (FAudioBuffers[i] = buf) and FAudioBufferBusy[i] then begin
          FAudioBufferBusy[i] := False;
          Dec(FAudioBusyCount);
          Break;
        end;
      end;
    end;
  end;

  repeat
    idx := -1;
    for i := 0 to DAI_AUDIO_BUFFER_COUNT - 1 do begin
      if not FAudioBufferBusy[i] then begin
        idx := i;
        Break;
      end;
    end;
    if idx < 0 then begin
      Break;
    end;
    FLock.Enter;
    try
      if FAudioRingCount >= DAI_AUDIO_BUFFER_FRAMES then begin
        frames := PopAudioFrames(DAI_AUDIO_BUFFER_FRAMES);
      end
      else begin
        frames := 0;
      end;
    finally
      FLock.Leave;
    end;
    if frames < DAI_AUDIO_BUFFER_FRAMES then begin
      Break;
    end;
    alBufferData(FAudioBuffers[idx], AL_FORMAT_STEREO16, @FAudioMixBuf[0], DAI_AUDIO_BUFFER_FRAMES * 4, DAI_AUDIO_SAMPLE_RATE);
    alSourceQueueBuffers(FAudioSource, 1, @FAudioBuffers[idx]);
    FAudioBufferBusy[idx] := True;
    Inc(FAudioBusyCount);
  until False;

  alGetSourcei(FAudioSource, AL_SOURCE_STATE, state);
  if state = AL_PLAYING then begin
    FAudioStarted := True;
  end
  else if state = AL_STOPPED then begin
    FAudioStarted := False;
  end;
  if (not FAudioStarted) and (FAudioBusyCount >= DAI_AUDIO_PREBUFFER_BUFFERS) then begin
    alSourcePlay(FAudioSource);
    FAudioStarted := True;
  end;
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
  FLock.Enter;
  try
    if FAudioEnabled then begin
      RenderAudioTo(FCycles);
    end;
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
  finally
    FLock.Leave;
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
  FLock.Enter;
  try
    if FAudioEnabled then begin
      RenderAudioTo(FCycles);
    end;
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
  finally
    FLock.Leave;
  end;
end;

procedure TDAISoundUnit.GetSample(out aLeft, aRight: integer);
var
  l, r: int32;
begin
  ComputeSample(FCycles, l, r);
  aLeft := l;
  aRight := r;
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
