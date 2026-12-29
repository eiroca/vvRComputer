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
  uConfig,
  uDAI,
  uDAIMMU;

const
  DAI_FRAME_RATE = 50;                 // PAL TV, 20 ms per frame
  DAI_FRAME_CYCLES = DAI_CPU_CLOCK div DAI_FRAME_RATE; // 40000 CPU cycles
  DAI_VBLANK_CYCLES = 5000;            // 2500 us vertical blanking at 2 MHz

  DAI_SCREEN_WIDTH = 352;
  DAI_SCREEN_HEIGHT = 288; // 288 visible logical rows
  DAI_SCAN_LINES = 302;

  DAI_FRAME_WIDTH = 3 * 352;
  DAI_FRAME_HEIGTH = DAI_SCAN_LINES;
  DAI_FRAME_SIZE = DAI_FRAME_WIDTH * DAI_FRAME_HEIGTH;

  DAI_FONT_SIZE = 4 * 1024;

  DAI_FRAMEBUFFER_ADDR = $BFFF;

  DAI_UPDATE_INTERVAL = 1000 div (DAI_FRAME_RATE);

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
    function ScreenHash(const aMemory: pbyte; const aStartAddr: integer = DAI_FRAMEBUFFER_ADDR): DWord;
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
    FLastRenderedFrame: int64;
    FLastRenderTick: QWord;
    FLastRenderedHash: DWord;
    FLastRenderedHashValid: boolean;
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
    procedure ScheduleRefresh;
    procedure DoRefreshFrame;
    procedure SyncVBlank(const aActive: boolean);
    function CurrentScreenHash: DWord;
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
  desc.Init_BPP32_B8G8R8A8_BIO_TTB(DAI_FRAME_WIDTH, DAI_FRAME_HEIGTH);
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
  Result := DAI_FRAME_WIDTH;
end;

function TDAIVideoDecoder.GetHeight: integer;
begin
  Result := DAI_FRAME_HEIGTH;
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
  i, j, k, s, posX, colIdx, cl_bk, cl_fg, carryBg, charRow: integer;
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
  for i := 0 to DAI_FRAME_HEIGTH - 1 do begin
    line := PDAIPixel(FImage.GetDataLineStart(i));
    FillDWord(line[0], DAI_FRAME_WIDTH, DAI_PALETTE[0]);
  end;
  curAddr := aStartAddr;
  curLin := 0;
  while (curLin < DAI_FRAME_HEIGTH) do begin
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
    lineDotHei := (repLines + 1);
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
    if ((curLin + lineDotHei) > DAI_FRAME_HEIGTH) then begin
      rowCount := DAI_FRAME_HEIGTH - curLin;
    end
    else begin
      rowCount := lineDotHei;
    end;
    if (mode = 0) or (mode = 2) then begin
      line := PDAIPixel(FImage.GetDataLineStart(curLin));
      posX := 0;
      carryBg := -1;
      for i := 0 to lineCols - 1 do begin
        cl_bk := d2[i] and $0F;
        cl_fg := (d2[i] shr 4) and $0F;
        if (mode = 2) and (carryBg < 0) then begin
          carryBg := cl_bk;
        end;
        for k := 0 to 7 do begin
          if mode = 0 then begin
            colIdx := (((d1[i] shr (7 - k)) and 1) shl 1) or ((d2[i] shr (7 - k)) and 1);
            pixel := map4[colIdx];
          end
          else begin
            // 16 colour graphics background carry-over: the previous field's
            // background continues until the first foreground bit of a field
            // is used; only then the new background takes effect.
            if ((d1[i] shr (7 - k)) and 1) <> 0 then begin
              colIdx := cl_fg;
              carryBg := cl_bk;
            end
            else begin
              colIdx := carryBg;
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
        Move(line[0], dstLine[0], DAI_FRAME_WIDTH * SizeOf(TDAIPixel));
      end;
    end
    else begin
      j := 0;
      while (j < rowCount) do begin
        charRow := j;
        line := PDAIPixel(FImage.GetDataLineStart(curLin + j));
        posX := 0;
        for i := 0 to lineCols - 1 do begin
          charData := FFont[d1[i] * 16 + charRow];
          cl_bk := d2[i] and $0F;
          cl_fg := (d2[i] shr 4) and $0F;
          for k := 0 to 7 do begin
            if mode = 1 then begin
              colIdx := ((charData shr k) and 1) or (((d2[i] shr k) and 1) shl 1);
              pixel := map4[colIdx];
            end
            else begin
              if ((charData shr k) and 1) <> 0 then begin
                colIdx := cl_fg;
              end
              else begin
                colIdx := cl_bk;
              end;
              pixel := DAI_PALETTE[colIdx];
            end;
            for s := 0 to lineDotWdt - 1 do begin
              line[posX] := pixel;
              Inc(posX);
            end;
          end;
        end;
        Inc(j);
      end;
    end;
    Inc(curLin, lineDotHei);
  end;
  Result := True;
end;

function TDAIVideoDecoder.ScreenHash(const aMemory: pbyte; const aStartAddr: integer): DWord;
var
  curAddr, curLin: integer;
  resolution, repLines, lineCols, dataSize, i: integer;
  b1, b2: byte;
  isChar, unitColor: boolean;
begin
  Result := $811C9DC5;
  if (aMemory = nil) or (aStartAddr < 1) or (aStartAddr > $FFFF) then begin
    Result := 0;
    Exit;
  end;
  curAddr := aStartAddr;
  curLin := 0;
  while curLin < DAI_FRAME_HEIGTH do begin
    if curAddr < 1 then begin
      Result := 0;
      Exit;
    end;
    b1 := aMemory[curAddr];
    Dec(curAddr);
    b2 := aMemory[curAddr];
    Dec(curAddr);
    Result := (Result xor b1) * 16777619;
    Result := (Result xor b2) * 16777619;
    resolution := (b1 shr 4) and 3;
    isChar := (((b1 shr 6) and 3) and 1) <> 0;
    repLines := b1 and $0F;
    unitColor := (b2 and $40) = 0;
    lineCols := DAI_RES_COLS[resolution];
    if unitColor then begin
      dataSize := 2;
    end
    else begin
      dataSize := lineCols * 2;
    end;
    if curAddr < (dataSize - 1) then begin
      Result := 0;
      Exit;
    end;
    for i := 0 to dataSize - 1 do begin
      Result := (Result xor aMemory[curAddr]) * 16777619;
      Dec(curAddr);
    end;
    if (resolution < 2) and (isChar or unitColor) then begin
      if curAddr < 2 then begin
        Result := 0;
        Exit;
      end;
      Dec(curAddr, 2);
    end;
    Inc(curLin, repLines + 1);
  end;
end;

{ TDAIVideoUnit }

function FindDAIFontFile: string;
var
  searchDirs: TStringList;
begin
  Result := '';
  searchDirs := GetDefaultConfigSearchDirs;
  try
    Result := FindFileInDirs(DAI_ROM_DIR + PathDelim + 'ROMs' + PathDelim + DAI_FONT_FILE, searchDirs);
    if (Result = '') then begin
      Result := FindFileInDirs(DAI_ROM_DIR + PathDelim + DAI_FONT_FILE, searchDirs);
    end;
  finally
    searchDirs.Free;
  end;
end;

constructor TDAIVideoUnit.Create(aHub: TDeviceHub; aMMU: TDAIMMU; aTerminal: FGraphicTerminal; const aFontFile: string);
begin
  inherited Create(aHub);
  FreeOnTerminate := False;
  devDef.conf.devID := DU_VDU;
  devDef.conf.devSubType := DU_VDU_DAI;
  devDef.conf.vendor := EIROCA;
  FDecoder := TDAIVideoDecoder.Create;
  FDecodeLock := TThreadList.Create;
  FFrameLock := TThreadList.Create;
  FUpdateInterval := DAI_UPDATE_INTERVAL;
  FEnabled := True;
  FFrameCount := 0;
  FEmulatedFrames := 0;
  FLastRenderedFrame := -1;
  FLastRenderTick := 0;
  FLastRenderedHash := 0;
  FLastRenderedHashValid := False;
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
  if (not Finished) and (PtrUInt(ThreadID) <> 0) and (ThreadID <> GetCurrentThreadID) then begin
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
    if GetCurrentThreadID = MainThreadID then begin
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
  finally
    FFrameLock.UnlockList;
  end;
  try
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
              callback(PDAIPixel(image.GetDataLineStart(0)), DAI_FRAME_WIDTH, DAI_FRAME_HEIGTH);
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
    FFrameLock.LockList;
    try
      FRefreshPending := False;
    finally
      FFrameLock.UnlockList;
    end;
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
    FFrameLock.LockList;
    try
      Inc(FFrameCount);
    finally
      FFrameLock.UnlockList;
    end;
    ScheduleRefresh;
  end;
end;

function TDAIVideoUnit.CurrentScreenHash: DWord;
begin
  Result := 0;
  if (FDecodeLock = nil) or (FDecoder = nil) then begin
    Exit;
  end;
  FDecodeLock.LockList;
  try
    if (FMMU <> nil) then begin
      Result := FDecoder.ScreenHash(FMMU.RAM);
    end;
  finally
    FDecodeLock.UnlockList;
  end;
end;

procedure TDAIVideoUnit.DoTask;
var
  nowTick: QWord;
  frames: int64;
  hash: DWord;
begin
  if (not FEnabled) then begin
    Sleep(FUpdateInterval);
    Exit;
  end;
  // Render when the emulated video has produced a new frame instead of
  // sampling the framebuffer with an independent wall-clock timer. This
  // keeps the display locked to the emulated 50 Hz timing and avoids
  // judder caused by the two clocks drifting against each other.
  frames := FEmulatedFrames;
  if (frames = FLastRenderedFrame) then begin
    Sleep(1);
    Exit;
  end;
  nowTick := GetTickCount64;
  hash := CurrentScreenHash;
  if FLastRenderedHashValid and (hash = FLastRenderedHash) then begin
    // The emulated display produced a new frame but its visible contents did
    // not change: avoid re-decoding and repainting a static screen.
    FLastRenderedFrame := frames;
    Sleep(1);
    Exit;
  end;
  if (FLastRenderTick <> 0) and ((nowTick - FLastRenderTick) < QWord(FUpdateInterval)) then begin
    // During fast-mode bursts many frames can pass between updates; cap the
    // display refresh rate and keep FLastRenderedFrame unchanged so the newest
    // contents are rendered once the interval expires.
    Sleep(1);
    Exit;
  end;
  FLastRenderedHash := hash;
  FLastRenderedHashValid := True;
  FLastRenderedFrame := frames;
  FLastRenderTick := nowTick;
  RenderFrame;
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
  FLastRenderedFrame := -1;
  FLastRenderTick := 0;
  FLastRenderedHash := 0;
  FLastRenderedHashValid := False;
  if FInVBlank then begin
    FInVBlank := False;
    SyncVBlank(False);
  end;
  Result := inherited SignalReset(p1, p2);
end;

end.
