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
unit uDAIVideo;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  Classes,
  SysUtils,
  GraphType,
  IntfGraphics,
  uDevice,
  uDeviceVDU,
  uGraphicTerminal,
  uDAI,
  uDAIMMU;

const
  DAI_FRAME_CYCLES = DAI_CPU_CLOCK div DAI_FRAME_RATE; // 40000 CPU cycles
  DAI_SCAN_LINES = 288 * 2;            // 2 TV scans per logical pixel row
  DAI_VBLANK_CYCLES = 5000;            // 2500 us vertical blanking at 2 MHz

  DAI_IMAGE_WIDTH = 3 * 352;
  DAI_IMAGE_LINES = 3 * DAI_SCAN_LINES div 2; // 288 visible logical rows *  3 to keep form factor
  DAI_FRAME_SIZE = DAI_IMAGE_WIDTH * DAI_IMAGE_LINES;
  DAI_FONT_SIZE = 4 * 1024;

  DAI_FRAMEBUFFER_ADDR = $BFFF;
  DAI_UPDATE_INTERVAL = 1000 div DAI_FRAME_RATE;

const
  DAI_RES_COLS: array[0..3] of integer = (11, 22, 44, 66);
  DAI_MAX_RES_COLS = 66;
  DAI_RES_DOT: array[0..3] of integer = (12, 6, 3, 2);

type
  TDAIPixel = DWord;
  PDAIPixel = ^TDAIPixel;

const
  DAI_PALETTE: array[0..15] of TDAIPixel = (
    $FF000000, $FF00008B, $FFB10095, $FFFF0000,
    $FF752E50, $FF00B238, $FF986200, $FFAE7A00,
    $FF898989, $FFA16FFF, $FFFFA500, $FFFF99FF,
    $FF9EF4FF, $FFB3FFBB, $FFFFFF28, $FFFFFFFF);

type
  TDAIFrameEvent = procedure(const aPixels: Pointer; const aWidth, aHeight: integer) of object;

type
  { TDAIVideoDecoder }

  TDAIVideoDecoder = class
  private
    FImage: TLazIntfImage;
    FFont: array[0..DAI_FONT_SIZE - 1] of byte;
    FColorReg: array[0..3] of byte;
    function GetWidth: integer; inline;
    function GetHeight: integer; inline;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Reset;
    procedure ResetFont;
    function LoadFont(const aFileName: string): boolean;
    procedure SetFontByte(const aIndex: integer; const aValue: byte);
    function GetFontByte(const aIndex: integer): byte;
    function Decode(const aMemory: pbyte; const aStartAddr: integer = DAI_FRAMEBUFFER_ADDR): boolean;
    function GetPixel(const aX, aY: integer): TDAIPixel; inline;
    property Image: TLazIntfImage read FImage;
    property Width: integer read GetWidth;
    property Height: integer read GetHeight;
  end;

  { TDAIVideoUnit }

  TDAIVideoUnit = class(TVideoUnit)
  private
    FDecoder: TDAIVideoDecoder;
    FMMU: TDAIMMU;
    FTerminal: FGraphicTerminal;
    FOnFrame: TDAIFrameEvent;
    FUpdateInterval: integer;
    FEnabled: boolean;
    FFrameCount: int64;
    FEmulatedFrames: int64;
    FMeasuredFrames: int64;
    FMeasureStartTick: QWord;
    FMeasureLastTick: QWord;
    FCycleLast: int64;
    FCycleInFrame: int64;
    FInVBlank: boolean;
    FDecodeLock: TThreadList;
    FFrameLock: TThreadList;
    FRefreshPending: boolean;
    procedure SetMMU(aValue: TDAIMMU);
    procedure SetTerminal(aValue: FGraphicTerminal);
    procedure SetOnFrame(aValue: TDAIFrameEvent);
    procedure SetUpdateInterval(const aValue: integer);
    function GetActualFrameRate: double;
    procedure ScheduleRefresh;
    procedure DoRefreshFrame;
    procedure SyncVBlank(const aActive: boolean);
  protected
    function SignalReset(const p1, p2: SignalValue): SignalValue; override;
  public
    procedure DoTask; override;
    constructor Create(aHub: TDeviceHub = nil; aMMU: TDAIMMU = nil; aTerminal: FGraphicTerminal = nil; const aFontFile: string = '');
    destructor Destroy; override;
    function LoadFont(const aFileName: string): boolean;
    function RenderFrame: boolean;
    procedure AdvanceCycles(const aCycles: int64);
    property Decoder: TDAIVideoDecoder read FDecoder;
    property MMU: TDAIMMU read FMMU write SetMMU;
    property Terminal: FGraphicTerminal read FTerminal write SetTerminal;
    property OnFrame: TDAIFrameEvent read FOnFrame write SetOnFrame;
    property UpdateInterval: integer read FUpdateInterval write SetUpdateInterval;
    property Enabled: boolean read FEnabled write FEnabled;
    property FrameCount: int64 read FFrameCount;
    property EmulatedFrames: int64 read FEmulatedFrames;
    property ActualFrameRate: double read GetActualFrameRate;
    property InVBlank: boolean read FInVBlank;
  end;

implementation

uses
  uDAIIO;

  { TDAIVideoDecoder }

constructor TDAIVideoDecoder.Create;
var
  desc: TRawImageDescription;
begin
  inherited Create;
  FImage := TLazIntfImage.Create(0, 0);
  desc.Init_BPP32_B8G8R8A8_BIO_TTB(DAI_IMAGE_WIDTH, DAI_IMAGE_LINES);
  FImage.DataDescription := desc;
  Reset;
  ResetFont;
end;

destructor TDAIVideoDecoder.Destroy;
begin
  FreeAndNil(FImage);
  inherited Destroy;
end;

procedure TDAIVideoDecoder.Reset;
begin
  FillChar(FColorReg, SizeOf(FColorReg), 0);
end;

procedure TDAIVideoDecoder.ResetFont;
begin
  FillChar(FFont, SizeOf(FFont), 0);
end;

function TDAIVideoDecoder.LoadFont(const aFileName: string): boolean;
var
  fs: TFileStream;
begin
  Result := False;
  if (aFileName = '') or (not FileExists(aFileName)) then begin
    Exit;
  end;
  try
    fs := TFileStream.Create(aFileName, fmOpenRead or fmShareDenyWrite);
    try
      if (fs.Size <> DAI_FONT_SIZE) then begin
        Exit;
      end;
      fs.ReadBuffer(FFont, DAI_FONT_SIZE);
      Result := True;
    finally
      fs.Free;
    end;
  except
    Result := False;
  end;
end;

procedure TDAIVideoDecoder.SetFontByte(const aIndex: integer; const aValue: byte);
begin
  if (aIndex >= 0) and (aIndex < DAI_FONT_SIZE) then begin
    FFont[aIndex] := aValue;
  end;
end;

function TDAIVideoDecoder.GetFontByte(const aIndex: integer): byte;
begin
  if (aIndex >= 0) and (aIndex < DAI_FONT_SIZE) then begin
    Result := FFont[aIndex];
  end
  else begin
    Result := 0;
  end;
end;

function TDAIVideoDecoder.GetWidth: integer;
begin
  Result := DAI_IMAGE_WIDTH;
end;

function TDAIVideoDecoder.GetHeight: integer;
begin
  Result := DAI_IMAGE_LINES;
end;

function TDAIVideoDecoder.GetPixel(const aX, aY: integer): TDAIPixel;
begin
  Result := PDAIPixel(FImage.GetDataLineStart(aY))[aX];
end;

function TDAIVideoDecoder.Decode(const aMemory: pbyte; const aStartAddr: integer): boolean;
var
  curAddr, curLin: integer;
  resolution, mode, repLines, colorReg, colorSel: integer;
  enableChange, unitColor, isChar: boolean;
  lineCols, lineDotWdt, lineDotHei, dataSize, rowCount: integer;
  b1, b2, byte1, charData: byte;
  d1, d2: array[0..DAI_MAX_RES_COLS - 1] of byte;
  map4: array[0..3] of TDAIPixel;
  i, j, k, s, posX, colIdx, c1, c2, charRow, rowY: integer;
  pixel: TDAIPixel;
  line, dstLine: PDAIPixel;
begin
  Result := False;
  if (aMemory = nil) then begin
    Exit;
  end;
  if (aStartAddr < 1) or (aStartAddr > $FFFF) then begin
    Exit;
  end;
  FillChar(d1, SizeOf(d1), 0);
  FillChar(d2, SizeOf(d2), 0);
  for i := 0 to DAI_IMAGE_LINES - 1 do begin
    line := PDAIPixel(FImage.GetDataLineStart(i));
    FillDWord(line[0], DAI_IMAGE_WIDTH, DAI_PALETTE[0]);
  end;
  curAddr := aStartAddr;
  curLin := 0;
  while (curLin < DAI_IMAGE_LINES) do begin
    if (curAddr < 1) then begin
      Exit;
    end;
    b1 := aMemory[curAddr];
    Dec(curAddr);
    b2 := aMemory[curAddr];
    Dec(curAddr);
    resolution := (b1 shr 4) and 3;
    mode := (b1 shr 6) and 3;
    isChar := (mode and 1) <> 0;
    repLines := b1 and $0F;
    enableChange := (b2 and $80) <> 0;
    unitColor := (b2 and $40) = 0;
    colorReg := (b2 shr 4) and 3;
    colorSel := b2 and $0F;
    if enableChange then begin
      FColorReg[colorReg] := colorSel;
    end;
    lineCols := DAI_RES_COLS[resolution];
    lineDotWdt := DAI_RES_DOT[resolution];
    lineDotHei := (repLines + 1) * 3;
    if unitColor then begin
      dataSize := 2;
    end
    else begin
      dataSize := lineCols * 2;
    end;
    if (curAddr < (dataSize - 1)) then begin
      Exit;
    end;
    if unitColor then begin
      byte1 := aMemory[curAddr];
      Dec(curAddr);
      b2 := aMemory[curAddr];
      Dec(curAddr);
      for i := 0 to lineCols - 1 do begin
        d1[i] := byte1;
        d2[i] := b2;
      end;
    end
    else begin
      for i := 0 to lineCols - 1 do begin
        d1[i] := aMemory[curAddr];
        Dec(curAddr);
        d2[i] := aMemory[curAddr];
        Dec(curAddr);
      end;
    end;
    // Low/medium resolution lines include a 2-byte padding word after the
    // character data.  Shared graphics lines have it too; high resolution
    // and per-column graphics lines do not (see MAME dai_v.cpp).
    if (resolution < 2) and (isChar or unitColor) then begin
      if (curAddr < 2) then begin
        Exit;
      end;
      Dec(curAddr, 2);
    end;
    for i := 0 to 3 do begin
      map4[i] := DAI_PALETTE[FColorReg[i]];
    end;
    if ((curLin + lineDotHei) > DAI_IMAGE_LINES) then begin
      rowCount := DAI_IMAGE_LINES - curLin;
    end
    else begin
      rowCount := lineDotHei;
    end;
    if (mode = 0) or (mode = 2) then begin
      line := PDAIPixel(FImage.GetDataLineStart(curLin));
      posX := 0;
      for i := 0 to lineCols - 1 do begin
        c1 := d2[i] and $0F;
        c2 := (d2[i] shr 4) and $0F;
        for k := 0 to 7 do begin
          if mode = 0 then begin
            colIdx := (((d1[i] shr (7 - k)) and 1) shl 1) or ((d2[i] shr (7 - k)) and 1);
            pixel := map4[colIdx];
          end
          else begin
            if ((d1[i] shr (7 - k)) and 1) <> 0 then begin
              colIdx := c2;
            end
            else begin
              colIdx := c1;
            end;
            pixel := DAI_PALETTE[colIdx];
          end;
          for s := 0 to lineDotWdt - 1 do begin
            line[posX] := pixel;
            Inc(posX);
          end;
        end;
      end;
      for j := 1 to rowCount - 1 do begin
        dstLine := PDAIPixel(FImage.GetDataLineStart(curLin + j));
        Move(line[0], dstLine[0], DAI_IMAGE_WIDTH * SizeOf(TDAIPixel));
      end;
    end
    else begin
      j := 0;
      while (j < rowCount) do begin
        charRow := j div 3;
        line := PDAIPixel(FImage.GetDataLineStart(curLin + j));
        posX := 0;
        for i := 0 to lineCols - 1 do begin
          charData := FFont[d1[i] * 16 + charRow];
          c1 := d2[i] and $0F;
          c2 := (d2[i] shr 4) and $0F;
          for k := 0 to 7 do begin
            if mode = 1 then begin
              colIdx := ((charData shr k) and 1) or (((d2[i] shr k) and 1) shl 1);
              pixel := map4[colIdx];
            end
            else begin
              if ((charData shr k) and 1) <> 0 then begin
                colIdx := c2;
              end
              else begin
                colIdx := c1;
              end;
              pixel := DAI_PALETTE[colIdx];
            end;
            for s := 0 to lineDotWdt - 1 do begin
              line[posX] := pixel;
              Inc(posX);
            end;
          end;
        end;
        rowY := j + 2;
        if (rowY >= rowCount) then begin
          rowY := rowCount - 1;
        end;
        for k := j + 1 to rowY do begin
          dstLine := PDAIPixel(FImage.GetDataLineStart(curLin + k));
          Move(line[0], dstLine[0], DAI_IMAGE_WIDTH * SizeOf(TDAIPixel));
        end;
        Inc(j, 3);
      end;
    end;
    Inc(curLin, lineDotHei);
  end;
  Result := True;
end;


{ TDAIVideoUnit }

function FindDAIFontFile: string;
var
  candidates: array[0..3] of string;
  i: integer;
begin
  Result := '';
  candidates[0] := IncludeTrailingPathDelimiter(GetCurrentDir) + 'config' + PathDelim + DAI_ROM_DIR + PathDelim + DAI_FONT_FILE;
  candidates[1] := IncludeTrailingPathDelimiter(ExtractFileDir(ParamStr(0))) + 'config' + PathDelim + DAI_ROM_DIR + PathDelim + DAI_FONT_FILE;
  candidates[2] := IncludeTrailingPathDelimiter(GetCurrentDir) + DAI_ROM_DIR + PathDelim + DAI_FONT_FILE;
  candidates[3] := IncludeTrailingPathDelimiter(ExtractFileDir(ParamStr(0))) + DAI_ROM_DIR + PathDelim + DAI_FONT_FILE;
  for i := low(candidates) to high(candidates) do begin
    if FileExists(candidates[i]) then begin
      Result := candidates[i];
      Exit;
    end;
  end;
end;

constructor TDAIVideoUnit.Create(aHub: TDeviceHub; aMMU: TDAIMMU; aTerminal: FGraphicTerminal; const aFontFile: string);
begin
  inherited Create(aHub);
  FreeOnTerminate := False;
  FDecoder := TDAIVideoDecoder.Create;
  FDecodeLock := TThreadList.Create;
  FFrameLock := TThreadList.Create;
  FUpdateInterval := DAI_UPDATE_INTERVAL;
  FEnabled := True;
  FFrameCount := 0;
  FEmulatedFrames := 0;
  FMeasuredFrames := 0;
  FMeasureStartTick := 0;
  FMeasureLastTick := 0;
  FMeasureLastTick := 0;
  FCycleLast := -1;
  FCycleInFrame := 0;
  FInVBlank := False;
  FRefreshPending := False;
  FMMU := aMMU;
  FTerminal := aTerminal;
  if (aFontFile <> '') then begin
    LoadFont(aFontFile);
  end
  else begin
    LoadFont(FindDAIFontFile);
  end;
end;

destructor TDAIVideoUnit.Destroy;
begin
  Terminate;
  if Suspended then begin
    Start;
  end;
  if (not Finished) and (ThreadID <> 0) and (ThreadID <> GetCurrentThreadID) then begin
    WaitFor;
  end;
  TThread.RemoveQueuedEvents(Self);
  if (FFrameLock <> nil) then begin
    FFrameLock.LockList;
    try
      FOnFrame := nil;
      FTerminal := nil;
    finally
      FFrameLock.UnlockList;
    end;
  end;
  FreeAndNil(FDecoder);
  FreeAndNil(FDecodeLock);
  FreeAndNil(FFrameLock);
  inherited Destroy;
end;

procedure TDAIVideoUnit.SetMMU(aValue: TDAIMMU);
begin
  if (FDecodeLock = nil) then begin
    FMMU := aValue;
    Exit;
  end;
  FDecodeLock.LockList;
  try
    FMMU := aValue;
  finally
    FDecodeLock.UnlockList;
  end;
end;

procedure TDAIVideoUnit.SetTerminal(aValue: FGraphicTerminal);
begin
  if (FFrameLock = nil) then begin
    FTerminal := aValue;
    Exit;
  end;
  FFrameLock.LockList;
  try
    FTerminal := aValue;
  finally
    FFrameLock.UnlockList;
  end;
end;

procedure TDAIVideoUnit.SetOnFrame(aValue: TDAIFrameEvent);
begin
  if (FFrameLock = nil) then begin
    FOnFrame := aValue;
    Exit;
  end;
  FFrameLock.LockList;
  try
    FOnFrame := aValue;
  finally
    FFrameLock.UnlockList;
  end;
end;

procedure TDAIVideoUnit.SetUpdateInterval(const aValue: integer);
begin
  if (aValue < 1) then begin
    FUpdateInterval := 1;
  end
  else begin
    FUpdateInterval := aValue;
  end;
end;

function TDAIVideoUnit.GetActualFrameRate: double;
var
  frames: int64;
  startTick, lastTick: QWord;
begin
  Result := 0;
  if (FFrameLock = nil) then begin
    Exit;
  end;
  FFrameLock.LockList;
  try
    frames := FMeasuredFrames;
    startTick := FMeasureStartTick;
    lastTick := FMeasureLastTick;
  finally
    FFrameLock.UnlockList;
  end;
  if (frames < 2) or (lastTick <= startTick) then begin
    Exit;
  end;
  Result := (frames - 1) * 1000.0 / (lastTick - startTick);
end;

function TDAIVideoUnit.LoadFont(const aFileName: string): boolean;
begin
  FDecodeLock.LockList;
  try
    Result := FDecoder.LoadFont(aFileName);
  finally
    FDecodeLock.UnlockList;
  end;
end;

procedure TDAIVideoUnit.ScheduleRefresh;
var
  need: boolean;
begin
  need := False;
  FFrameLock.LockList;
  try
    if (FRefreshPending) then begin
      Exit;
    end;
    if (FOnFrame = nil) and (FTerminal = nil) then begin
      Exit;
    end;
    FRefreshPending := True;
    need := True;
  finally
    FFrameLock.UnlockList;
  end;
  if need then begin
    if TThread.CurrentIsMain then begin
      DoRefreshFrame;
    end
    else begin
      TThread.Queue(Self, @DoRefreshFrame);
    end;
  end;
end;

procedure TDAIVideoUnit.DoRefreshFrame;
var
  callback: TDAIFrameEvent;
  term: FGraphicTerminal;
  image: TLazIntfImage;
begin
  FFrameLock.LockList;
  try
    callback := FOnFrame;
    term := FTerminal;
    if (FDecodeLock <> nil) and ((callback <> nil) or (term <> nil)) then begin
      FDecodeLock.LockList;
      try
        image := nil;
        if (FDecoder <> nil) then begin
          image := FDecoder.Image;
        end;
        if (image <> nil) then begin
          try
            if (callback <> nil) then begin
              callback(PDAIPixel(image.GetDataLineStart(0)), DAI_IMAGE_WIDTH, DAI_IMAGE_LINES);
            end
            else if (term <> nil) then begin
              term.UpdateImage(image);
            end;
          except
            on E: Exception do begin
              logMessage(ClassName + ' frame update error: ' + E.Message);
            end;
          end;
        end;
      finally
        FDecodeLock.UnlockList;
      end;
    end;
  finally
    FRefreshPending := False;
    FFrameLock.UnlockList;
  end;
end;

procedure TDAIVideoUnit.SyncVBlank(const aActive: boolean);
begin
  if (FMMU <> nil) and (FMMU.IO <> nil) then begin
    FMMU.IO.SetVBlank(aActive);
  end;
end;

procedure TDAIVideoUnit.AdvanceCycles(const aCycles: int64);
var
  delta: int64;
  desired: boolean;
begin
  if (FCycleLast < 0) or (aCycles < FCycleLast) then begin
    FCycleLast := aCycles;
    FCycleInFrame := 0;
    if FInVBlank then begin
      FInVBlank := False;
      SyncVBlank(False);
    end;
    Exit;
  end;
  delta := aCycles - FCycleLast;
  if (delta <= 0) then begin
    Exit;
  end;
  FCycleLast := aCycles;
  Inc(FCycleInFrame, delta);
  while (FCycleInFrame >= DAI_FRAME_CYCLES) do begin
    Dec(FCycleInFrame, DAI_FRAME_CYCLES);
    Inc(FEmulatedFrames);
    if FInVBlank then begin
      FInVBlank := False;
      SyncVBlank(False);
    end;
  end;
  desired := (FCycleInFrame >= (DAI_FRAME_CYCLES - DAI_VBLANK_CYCLES));
  if (desired <> FInVBlank) then begin
    FInVBlank := desired;
    SyncVBlank(desired);
  end;
end;

function TDAIVideoUnit.RenderFrame: boolean;
var
  frameTick: QWord;
begin
  Result := False;
  if (FDecodeLock = nil) or (FDecoder = nil) then begin
    Exit;
  end;
  FDecodeLock.LockList;
  try
    if (FMMU = nil) then begin
      Exit;
    end;
    Result := FDecoder.Decode(FMMU.RAM);
  finally
    FDecodeLock.UnlockList;
  end;
  if Result then begin
    frameTick := GetTickCount64;
    FFrameLock.LockList;
    try
      if (FMeasuredFrames = 0) then begin
        FMeasureStartTick := frameTick;
      end;
      FMeasureLastTick := frameTick;
      Inc(FMeasuredFrames);
      Inc(FFrameCount);
    finally
      FFrameLock.UnlockList;
    end;
    ScheduleRefresh;
  end;
end;

procedure TDAIVideoUnit.DoTask;
var
  startTick, elapsed: QWord;
  waitTime: cardinal;
  pending: boolean;
begin
  if (not FEnabled) then begin
    Sleep(FUpdateInterval);
    Exit;
  end;
  FFrameLock.LockList;
  try
    pending := FRefreshPending;
  finally
    FFrameLock.UnlockList;
  end;
  if pending then begin
    Sleep(FUpdateInterval);
    Exit;
  end;
  startTick := GetTickCount64;
  RenderFrame;
  if Terminated then begin
    Exit;
  end;
  elapsed := GetTickCount64 - startTick;
  if (elapsed >= QWord(FUpdateInterval)) then begin
    waitTime := 1;
  end
  else begin
    waitTime := cardinal(FUpdateInterval) - cardinal(elapsed);
  end;
  Sleep(waitTime);
end;

function TDAIVideoUnit.SignalReset(const p1, p2: SignalValue): SignalValue;
begin
  if (FDecodeLock <> nil) and (FDecoder <> nil) then begin
    FDecodeLock.LockList;
    try
      FDecoder.Reset;
    finally
      FDecodeLock.UnlockList;
    end;
  end;
  FCycleLast := -1;
  FCycleInFrame := 0;
  FEmulatedFrames := 0;
  FMeasuredFrames := 0;
  FMeasureStartTick := 0;
  FMeasureLastTick := 0;
  if FInVBlank then begin
    FInVBlank := False;
    SyncVBlank(False);
  end;
  Result := inherited SignalReset(p1, p2);
end;

end.
