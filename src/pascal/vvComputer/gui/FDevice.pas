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
unit FDevice;

{$mode ObjFPC}
{$H+}
{$INLINE ON}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, EditBtn,
  LMessages, LCLIntf, LCLType, LCLProc, ExtCtrls, ComCtrls, Grids, MaskEdit,
  FileUtil, DateUtils, AvgLvlTree,
  uLCLUtils,
  uTextTerminal, uGraphicTerminal, uCPU, uDevice, uDeviceMMU,
  uDeviceCPU, uDeviceVDU, uDeviceSDU, uDAI,
  uDAIIO, uDAIDCE, uDAIFPU, uDAIMMU, uDAISound, uDAIVideo, uDAICassette,
  uConfig, uLog, uEmuCPM,
  Types, TypInfo;

const
  WM_DEVICE_MESSAGE = LM_USER + 2020;
  WM_CPU_TRACE = LM_USER + 2021;

type

  { TfmDevice }

  TfmDevice = class(TForm)
    btCPU_Resume: TButton;
    btCPU_HardReset: TButton;
    btCPU_Status: TButton;
    btCPU_Halt: TButton;
    btCPU_SoftReset: TButton;
    btLoad: TButton;
    cbLog: TCheckBox;
    cbThrottle: TCheckBox;
    btRun: TButton;
    cbTrace: TCheckBox;
    dgDevices: TDrawGrid;
    tmrDeviceInfo: TTimer;
    tmrCpuSlice: TTimer;
    iProgName: TFileNameEdit;
    iAdrEnd: TMaskEdit;
    iAdrStart: TMaskEdit;
    iBlockID: TMaskEdit;
    btDisassemble: TButton;
    btDump: TButton;
    btExecute: TButton;
    iSteps: TEdit;
    lAdrStart: TLabel;
    lSteps: TLabel;
    mTools: TMemo;
    mCPU: TMemo;
    pnMenu: TPanel;
    pnToolsTop: TPanel;
    pcComputer: TPageControl;
    StatusBar1: TStatusBar;
    TabSheet2: TTabSheet;
    TabSheet3: TTabSheet;
    TabSheetCommands: TTabSheet;
    TabSheetDisplay: TTabSheet;
    TabSheetVideo: TTabSheet;
    TabSheetSerial: TTabSheet;
    pnSerialTop: TPanel;
    lSerialSend: TLabel;
    iSerialSend: TEdit;
    btSerialSend: TButton;
    cbSerialCR: TCheckBox;
    cbSerialLF: TCheckBox;
    btSerialClear: TButton;
    mSerial: TMemo;
    pnTapeTop: TPanel;
    lTapeFile: TLabel;
    iTapeFile: TFileNameEdit;
    btTapeLoad: TButton;
    btTapeRewind: TButton;
    btTapeEject: TButton;
    lTapeStatus: TLabel;
    cbTapeFast: TCheckBox;
    cbShowFrame: TCheckBox;
    cbCRTFilter: TCheckBox;
    cbAudioEnabled: TCheckBox;
    lScreenBackground: TLabel;
    cbScreenBackground: TColorButton;
    TabSheetSettings: TTabSheet;
    procedure btCPU_HardResetClick(Sender: TObject);
    procedure btCPU_ResumeClick(Sender: TObject);
    procedure btCPU_HaltClick(Sender: TObject);
    procedure btCPU_SoftResetClick(Sender: TObject);
    procedure btCPU_StatusClick(Sender: TObject);
    procedure btLoadClick(Sender: TObject);
    procedure btRunClick(Sender: TObject);
    procedure btExecuteClick(Sender: TObject);
    procedure btDisassembleClick(Sender: TObject);
    procedure btDumpClick(Sender: TObject);
    procedure btSerialSendClick(Sender: TObject);
    procedure btSerialClearClick(Sender: TObject);
    procedure btTapeLoadClick(Sender: TObject);
    procedure btTapeRewindClick(Sender: TObject);
    procedure btTapeEjectClick(Sender: TObject);
    procedure cbTapeFastChange(Sender: TObject);
    procedure cbVideoOptionsChange(Sender: TObject);
    procedure cbScreenBackgroundChange(Sender: TObject);
    procedure cbAudioEnabledChange(Sender: TObject);
    procedure cbThrottleChange(Sender: TObject);
    procedure dgDevicesDrawCell(Sender: TObject; aCol, aRow: integer; aRect: TRect; aState: TGridDrawState);
    procedure tmrDeviceInfoTimer(Sender: TObject);
    procedure tmrCpuSliceTimer(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure pcComputerEnter(Sender: TObject);
    procedure pcComputerChanging(Sender: TObject; var AllowChange: boolean);
  private
    Hub: TComputer;
    MMU: TMMUUnit;
    DAIIO: TDAIIO;
    CPU: TProcessorUnitBase;
    VPU: TVideoUnit;
    SPU: TSoundUnit;
    tlkCPM: TToolkitCPM;
    fmConsole: FTextTerminal;
    fmVideo: FGraphicTerminal;
    FThrottleEnabled: boolean;
    FThrottleSpeedMHz: double;
    FThrottleActive: boolean;
    FThrottleStartTick: QWord;
    FThrottleStartCycle: int64;
    FTapeFastEnabled: boolean;
    FFastTapeActive: boolean;
    FSerialBuffer: TMemoryStream;
    FProgramRunning: boolean;
    FInfoLastTick: QWord;
    FInfoLastCycles: int64;
    FInfoLastFrames: int64;
    FInfoCpuMHz: double;
    FInfoVideoFPS: double;
    FExecAddr: iSize16;
    FExecLabel: string;
    FExecStartTime: TDateTime;
    FExecStartCycles: int64;
    FExecStartOpers: int64;
    FExecStepsRemaining: int64;
    FExecSliceDeadline: QWord;
    FExecSliceExpired: boolean;
    FMessageWindow: HWND;
    FPageFocusActive: boolean;
    function LoadROMs(const aConfig: TComputerConfig): integer;
    function LoadROMFile(const aFileName: string; aBank: integer): boolean;
    function InferROMBank(const aFileName: string; out aBank: integer): boolean;
    procedure ShutdownEmulator;
    procedure PostDeviceMessage(const aMsg: string);
    procedure PostCPUTrace(const aMsg: string);
    procedure HandleDebug(var Msg: TLMessage); message WM_DEVICE_MESSAGE;
    procedure HandleCPUTrace(var Msg: TLMessage); message WM_CPU_TRACE;
    procedure drawLeft(const aCanvas: TCanvas; const aRect: TRect; const msg: string);
    procedure drawCentered(const aCanvas: TCanvas; const aRect: TRect; const msg: string);
    procedure drawRight(const aCanvas: TCanvas; const aRect: TRect; const msg: string);
    procedure UpdateDeviceInfo;
    function GetDeviceInfo(const aDevice: TDevice): string;
    function GetDeviceTypeText(const aDevice: TDevice): string;
    function GetDeviceSubTypeText(const aDevice: TDevice): string;
    function GetDeviceColumnText(const aDevice: TDevice; aCol, aRow: integer): string;
    procedure AutoSizeDeviceColumns;
    procedure UpdateCPU_GUI();
    function IsControlFocused(const aControl: TWinControl): boolean;
    procedure SafeSetFocus(const aControl: TWinControl);
    procedure ClearActiveFocus;
    procedure FocusActivePage;
    function getUsage(usage: AMemoryUsage): string;
  private
    procedure logStaus(Status: string);
    procedure FormKeyDown(Sender: TObject; var Key: word; Shift: TShiftState);
    procedure FormKeyUp(Sender: TObject; var Key: word; Shift: TShiftState);
    procedure DAISerialOutput(const aValue: byte);
    procedure FlushSerialOutput;
    function GetCurrentCycles: int64;
    procedure UpdateTapeInfo;
    procedure CPUOnCycle(const aCycles: int64);
    function CheckCpuYield: boolean;
    function IsTapeFastActive: boolean;
    procedure CPUOnIRQ(const aIrq: integer);
    procedure DAIInterruptChange();
    procedure SyncDAIIRQ;
    function DoLoadProgram(const aFileName: string; out aPath: string): integer;
    procedure ExecuteProgram(const aPath: string);
    procedure ExecuteAt(const aAddr: iSize16; const aLabel: string);
    procedure RunCpuSlice;
    procedure FinishExecution;
    function LoadProgramFile(const aFileName: string; out aPath: string): integer;
    function ResolveAutoStartPath(const aConfig: TComputerConfig): string;
    procedure DumpMem(addr: word; size: word);
    procedure DumpBlock(block: BlockRange);
    function breakpoint(): boolean;
  public
    procedure InitEmulator(const aConfig: TComputerConfig; const aEnableThrottle: boolean = False);
    procedure AutoStart(const aConfig: TComputerConfig);
    procedure StopProgram;
    function HandleHostKey(const aKey: word; const aPressed: boolean): boolean;
    property ProgramRunning: boolean read FProgramRunning;
  end;

var
  fmDevice: TfmDevice;

implementation

uses
  uMisc;

  {$R *.lfm}

const
  MemoryUsageName: array [EMemoryUsage] of string = ('Code', 'Data', 'reference', 'reference');
  CPU_SLICE_TIME_MS = 5;
  CPU_SLICE_INTERVAL_MS = 8;
  CPU_THROTTLE_BURST_MS = 50;
  CPU_UNTHROTTLED_SLICE_CYCLES = 1000000;

function DAIKeyToMatrix(const aKey: word; out aColumn, aBit: integer): boolean;
var
  k: word;
begin
  Result := True;
  aColumn := 0;
  aBit := 0;
  k := aKey;
  case k of
    // Column 0 (ff07 bit 0)
    Ord('0'): begin
      aColumn := 0;
      aBit := 0;
    end;
    Ord('8'): begin
      aColumn := 0;
      aBit := 1;
    end;
    VK_RETURN: begin
      aColumn := 0;
      aBit := 2;
    end;
    Ord('H'): begin
      aColumn := 0;
      aBit := 3;
    end;
    Ord('P'): begin
      aColumn := 0;
      aBit := 4;
    end;
    Ord('X'): begin
      aColumn := 0;
      aBit := 5;
    end;
    VK_UP: begin
      aColumn := 0;
      aBit := 6;
    end;
    // Column 1 (ff07 bit 1)
    Ord('1'): begin
      aColumn := 1;
      aBit := 0;
    end;
    Ord('9'): begin
      aColumn := 1;
      aBit := 1;
    end;
    Ord('A'): begin
      aColumn := 1;
      aBit := 2;
    end;
    Ord('I'): begin
      aColumn := 1;
      aBit := 3;
    end;
    Ord('Q'): begin
      aColumn := 1;
      aBit := 4;
    end;
    Ord('Y'): begin
      aColumn := 1;
      aBit := 5;
    end;
    VK_DOWN: begin
      aColumn := 1;
      aBit := 6;
    end;
    // Column 2 (ff07 bit 2)
    Ord('2'): begin
      aColumn := 2;
      aBit := 0;
    end;
    VK_OEM_MINUS: begin
      aColumn := 2;
      aBit := 1;
    end;
    Ord('B'): begin
      aColumn := 2;
      aBit := 2;
    end;
    Ord('J'): begin
      aColumn := 2;
      aBit := 3;
    end;
    Ord('R'): begin
      aColumn := 2;
      aBit := 4;
    end;
    Ord('Z'): begin
      aColumn := 2;
      aBit := 5;
    end;
    VK_LEFT: begin
      aColumn := 2;
      aBit := 6;
    end;
    // Column 3 (ff07 bit 3)
    Ord('3'): begin
      aColumn := 3;
      aBit := 0;
    end;
    VK_OEM_1: begin
      aColumn := 3;
      aBit := 1;
    end;
    Ord('C'): begin
      aColumn := 3;
      aBit := 2;
    end;
    Ord('K'): begin
      aColumn := 3;
      aBit := 3;
    end;
    Ord('S'): begin
      aColumn := 3;
      aBit := 4;
    end;
    VK_OEM_7: begin
      aColumn := 3;
      aBit := 5;
    end;
    VK_RIGHT: begin
      aColumn := 3;
      aBit := 6;
    end;
    // Column 4 (ff07 bit 4)
    Ord('4'): begin
      aColumn := 4;
      aBit := 0;
    end;
    VK_OEM_COMMA: begin
      aColumn := 4;
      aBit := 1;
    end;
    Ord('D'): begin
      aColumn := 4;
      aBit := 2;
    end;
    Ord('L'): begin
      aColumn := 4;
      aBit := 3;
    end;
    Ord('T'): begin
      aColumn := 4;
      aBit := 4;
    end;
    VK_OEM_4: begin
      aColumn := 4;
      aBit := 5;
    end;
    VK_TAB: begin
      aColumn := 4;
      aBit := 6;
    end;
    // Column 5 (ff07 bit 5)
    Ord('5'): begin
      aColumn := 5;
      aBit := 0;
    end;
    VK_OEM_PLUS: begin
      aColumn := 5;
      aBit := 1;
    end;
    Ord('E'): begin
      aColumn := 5;
      aBit := 2;
    end;
    Ord('M'): begin
      aColumn := 5;
      aBit := 3;
    end;
    Ord('U'): begin
      aColumn := 5;
      aBit := 4;
    end;
    VK_SPACE: begin
      aColumn := 5;
      aBit := 5;
    end;
    VK_CONTROL, VK_LCONTROL, VK_RCONTROL: begin
      aColumn := 5;
      aBit := 6;
    end;
    // Column 6 (ff07 bit 6)
    Ord('6'): begin
      aColumn := 6;
      aBit := 0;
    end;
    VK_OEM_PERIOD: begin
      aColumn := 6;
      aBit := 1;
    end;
    Ord('F'): begin
      aColumn := 6;
      aBit := 2;
    end;
    Ord('N'): begin
      aColumn := 6;
      aBit := 3;
    end;
    Ord('V'): begin
      aColumn := 6;
      aBit := 4;
    end;
    VK_INSERT: begin
      aColumn := 6;
      aBit := 5;
    end;
    VK_ESCAPE, VK_PAUSE, VK_CANCEL: begin
      aColumn := 6;
      aBit := 6;
    end;
    // Column 7 (ff07 bit 7)
    Ord('7'): begin
      aColumn := 7;
      aBit := 0;
    end;
    VK_OEM_2: begin
      aColumn := 7;
      aBit := 1;
    end;
    Ord('G'): begin
      aColumn := 7;
      aBit := 2;
    end;
    Ord('O'): begin
      aColumn := 7;
      aBit := 3;
    end;
    Ord('W'): begin
      aColumn := 7;
      aBit := 4;
    end;
    VK_DELETE, VK_BACK: begin
      aColumn := 7;
      aBit := 5;
    end;
    VK_SHIFT, VK_LSHIFT, VK_RSHIFT: begin
      aColumn := 7;
      aBit := 6;
    end;
    Ord('='): begin
      aColumn := 5;
      aBit := 1;
    end;
    else begin
      Result := False;
    end;
  end;
end;

procedure LogOpen(const aMsg: string);
begin
  LogInfo(aMsg);
end;

{ TfmDevice }

procedure TfmDevice.InitEmulator(const aConfig: TComputerConfig; const aEnableThrottle: boolean);
var
  model: TCPUModel;
  romCountLoaded: integer;
  romDir, sdDir, fontPath: string;
  fs: TFormatSettings;

  function IsDAIName(const aName: string): boolean;
  begin
    Result := NormalizeConfigName(aName) = 'dai';
  end;

begin
  LogOpen('InitEmulator begin: ' + aConfig.Name + ' CPU=' + aConfig.CPU + ' MMU=' + aConfig.MMU + ' VDU=' + aConfig.VDU + ' SDU=' + aConfig.SDU);
  FMessageWindow := Handle;
  tmrCpuSlice.Enabled := False;
  FProgramRunning := False;
  FExecSliceExpired := False;
  DAIIO := nil;
  FInfoLastTick := 0;
  FInfoLastCycles := 0;
  FInfoLastFrames := 0;
  FInfoCpuMHz := 0;
  FInfoVideoFPS := 0;
  FThrottleEnabled := aEnableThrottle;
  cbThrottle.Checked := FThrottleEnabled;
  FThrottleSpeedMHz := aConfig.SpeedMHz;
  if (FThrottleSpeedMHz <= 0) then begin
    FThrottleSpeedMHz := 1.0;
  end;
  fs := DefaultFormatSettings;
  fs.DecimalSeparator := '.';
  cbThrottle.Caption := 'Throttle to ' + FormatFloat('0.###', FThrottleSpeedMHz, fs) + ' MHz';
  romCountLoaded := 0;
  if not TryParseCPUModel(aConfig.CPU, model) then begin
    LogOpen('InitEmulator fail: unsupported CPU ' + aConfig.CPU);
    mTools.Lines.Add('Unsupported CPU: ' + aConfig.CPU);
    Exit;
  end;
  LogOpen('InitEmulator CPU model OK');
  if not (IsDAIName(aConfig.MMU) or IsValidMMUName(aConfig.MMU)) then begin
    LogOpen('InitEmulator fail: unsupported MMU ' + aConfig.MMU);
    mTools.Lines.Add('Unsupported MMU: ' + aConfig.MMU);
    Exit;
  end;
  if not (IsDAIName(aConfig.VDU) or IsValidVDUName(aConfig.VDU)) then begin
    LogOpen('InitEmulator fail: unsupported VDU ' + aConfig.VDU);
    mTools.Lines.Add('Unsupported VDU: ' + aConfig.VDU);
    Exit;
  end;
  if IsDAIName(aConfig.VDU) and not IsDAIName(aConfig.MMU) then begin
    LogOpen('InitEmulator fail: DAI VDU requires DAI MMU');
    mTools.Lines.Add('DAI VDU requires DAI MMU');
    Exit;
  end;
  if not (IsDAIName(aConfig.SDU) or IsValidSDUName(aConfig.SDU)) then begin
    LogOpen('InitEmulator fail: unsupported SDU ' + aConfig.SDU);
    mTools.Lines.Add('Unsupported SDU: ' + aConfig.SDU);
    Exit;
  end;
  if IsDAIName(aConfig.SDU) and not IsDAIName(aConfig.MMU) then begin
    LogOpen('InitEmulator fail: DAI SDU requires DAI MMU');
    mTools.Lines.Add('DAI SDU requires DAI MMU');
    Exit;
  end;
  if (aConfig.VideoMode <> 'graphic') and (aConfig.VideoMode <> 'test') then begin
    LogOpen('InitEmulator fail: unsupported video_mode ' + aConfig.VideoMode);
    mTools.Lines.Add('Unsupported video_mode: ' + aConfig.VideoMode);
    Exit;
  end;
  // Switching tabs in InitEmulator must not try to restore focus to a page
  // child while this embedded device form is still hidden.
  FPageFocusActive := False;
  ClearActiveFocus;
  if aConfig.VideoMode = 'test' then begin
    TabSheetDisplay.TabVisible := True;
    TabSheetVideo.TabVisible := False;
    pcComputer.ActivePage := TabSheetDisplay;
  end
  else begin
    TabSheetDisplay.TabVisible := False;
    TabSheetVideo.TabVisible := True;
    pcComputer.ActivePage := TabSheetVideo;
  end;
  LogOpen('InitEmulator config validated, video_mode=' + aConfig.VideoMode);
  fmConsole := FTextTerminal.Create(Self);
  fmConsole.Parent := TabSheetDisplay;
  fmConsole.BorderStyle := bsNone;
  fmConsole.Align := alClient;
  fmConsole.Show;
  LogOpen('InitEmulator text terminal created');
  fmVideo := FGraphicTerminal.Create(Self);
  fmVideo.Parent := TabSheetVideo;
  fmVideo.BorderStyle := bsNone;
  fmVideo.Align := alClient;
  fmVideo.KeyPreview := True;
  fmVideo.OnKeyDown := @FormKeyDown;
  fmVideo.OnKeyUp := @FormKeyUp;
  fmVideo.ShowFrame := cbShowFrame.Checked;
  fmVideo.CRTFilter := cbCRTFilter.Checked;
  fmVideo.BackgroundColor := cbScreenBackground.ButtonColor;
  cbCRTFilter.Enabled := not cbShowFrame.Checked;
  fmVideo.Show;
  LogOpen('InitEmulator graphic terminal created');
  Hub := TComputer.Create;
  LogOpen('InitEmulator device hub created');
  if IsDAIName(aConfig.MMU) then begin
    romDir := aConfig.ROMDir;
    if (Trim(romDir) = '') then begin
      romDir := DAI_ROM_DIR;
    end;
    romDir := ResolveConfigPath(aConfig, romDir, True);
    LogOpen('InitEmulator DAI ROM dir: ' + romDir);
    if not DirectoryExists(romDir) then begin
      LogOpen('InitEmulator DAI ROM dir missing: ' + romDir);
      mTools.Lines.Add('ROM directory not found: ' + romDir);
    end;
    MMU := TDAIMMU.Create(Hub, romDir, aConfig.EnableDCE, aConfig.EnableFPU);
    MMU.FreeOnTerminate := False;
    DAIIO := TDAIMMU(MMU).IO;
    if (DAIIO <> nil) then begin
      DAIIO.OnSerialOutput := @DAISerialOutput;
      DAIIO.OnGetCycles := @GetCurrentCycles;
    end;
    if TDAIMMU(MMU).DCEEnabled then begin
      sdDir := aConfig.SDDir;
      if (Trim(sdDir) = '') then begin
        sdDir := DAI_SD_DIR;
      end;
      sdDir := ResolveConfigPath(aConfig, sdDir, True);
      LogOpen('InitEmulator DAI SD dir: ' + sdDir);
      if not DirectoryExists(sdDir) then begin
        LogOpen('InitEmulator DAI SD dir missing: ' + sdDir);
        mTools.Lines.Add('SD directory not found: ' + sdDir);
      end;
      if (TDAIMMU(MMU).DCE is TDAIDCESDDOS) then begin
        TDAIDCESDDOS(TDAIMMU(MMU).DCE).SDRoot := sdDir;
      end;
    end
    else begin
      LogOpen('InitEmulator DAI DCE bus disabled');
    end;
    if TDAIMMU(MMU).FPUEnabled then begin
      LogOpen('InitEmulator DAI AM9511A FPU enabled');
    end
    else begin
      LogOpen('InitEmulator DAI AM9511A FPU disabled');
    end;
    romCountLoaded := TDAIMMU(MMU).LoadedROMCount;
    LogOpen('InitEmulator DAI MMU created, loaded ROMs=' + IntToStr(romCountLoaded));
  end
  else begin
    LogOpen('InitEmulator creating generic MMU: ' + aConfig.MMU);
    MMU := CreateMMUUnit(Hub, aConfig.MMU);
    if MMU <> nil then begin
      romCountLoaded := LoadROMs(aConfig);
    end;
    LogOpen('InitEmulator generic MMU created, loaded ROMs=' + IntToStr(romCountLoaded));
  end;
  if MMU = nil then begin
    LogOpen('InitEmulator fail: unable to create MMU');
    mTools.Lines.Add('Unable to create MMU');
    Exit;
  end;
  MMU.OnLogMessage := @PostDeviceMessage;
  if romCountLoaded = 0 then begin
    LogOpen('InitEmulator warning: ROMs MISSING!');
    mTools.Lines.Add('ROMs MISSING!');
  end;
  LogOpen('InitEmulator creating CPU');
  CPU := CreateProcessorUnit(Hub, MMU, model);
  if (CPU = nil) then begin
    LogOpen('InitEmulator fail: unable to create CPU');
    mTools.Lines.Add('Unable to create CPU');
    Exit;
  end;
  CPU.FreeOnTerminate := False;
  CPU.ResetAddress := aConfig.ResetAddress;
  CPU.OnLogMessage := @PostDeviceMessage;
  CPU.OnTrace := @PostCPUTrace;
  if aConfig.EnableCPM then begin
    tlkCPM := CPU.CreateCPMToolkit(fmConsole.term);
  end
  else begin
    tlkCPM := nil;
  end;
  CPU.AddBreakPoint($0000, @breakpoint);
  CPU.SetYieldCallback(@CheckCpuYield);
  LogOpen('InitEmulator CPU created');
  if (DAIIO <> nil) then begin
    DAIIO.OnInterruptChange := @DAIInterruptChange;
    CPU.SetIRQCallback(@CPUOnIRQ);
    CPU.SetCycleCallback(128, @CPUOnCycle);
    SyncDAIIRQ();
  end;
  if IsDAIName(aConfig.VDU) then begin
    if (Trim(aConfig.ROMDir) <> '') then begin
      fontPath := ResolveConfigPath(aConfig, IncludeTrailingPathDelimiter(aConfig.ROMDir) + DAI_FONT_FILE, False);
    end
    else begin
      fontPath := ResolveConfigPath(aConfig, DAI_ROM_DIR + PathDelim + DAI_FONT_FILE, False);
    end;
    if not FileExists(fontPath) then begin
      LogOpen('InitEmulator DAI font not found at ' + fontPath + ', using auto-search');
      fontPath := '';
    end
    else begin
      LogOpen('InitEmulator DAI font: ' + fontPath);
    end;
    LogOpen('InitEmulator creating DAI video unit');
    VPU := TDAIVideoUnit.Create(Hub, TDAIMMU(MMU), fmVideo, fontPath);
  end
  else begin
    LogOpen('InitEmulator creating generic video unit');
    VPU := CreateVideoUnit(Hub, aConfig.VDU);
  end;
  if VPU <> nil then begin
    VPU.FreeOnTerminate := False;
    VPU.OnLogMessage := @PostDeviceMessage;
  end;
  LogOpen('InitEmulator video unit created: ' + BoolToStr(VPU <> nil, True));
  LogOpen('InitEmulator creating sound unit');
  if IsDAIName(aConfig.SDU) then begin
    SPU := TDAISoundUnit.Create(Hub, True);
    if (MMU is TDAIMMU) then begin
      TDAIMMU(MMU).Sound := TDAISoundUnit(SPU);
    end;
  end
  else begin
    SPU := CreateSoundUnit(Hub, aConfig.SDU);
  end;
  if SPU <> nil then begin
    SPU.FreeOnTerminate := False;
    SPU.OnLogMessage := @PostDeviceMessage;
  end;
  if SPU is TDAISoundUnit then begin
    cbAudioEnabled.Enabled := True;
    cbAudioEnabled.Checked := TDAISoundUnit(SPU).AudioEnabled;
  end
  else begin
    cbAudioEnabled.Enabled := False;
    cbAudioEnabled.Checked := False;
  end;
  LogOpen('InitEmulator sound unit created: ' + BoolToStr(SPU <> nil, True));
  Caption := 'Virtual Vintage Computer - ' + aConfig.Name;
  LogOpen('InitEmulator starting device hub');
  Hub.Start;
  if aConfig.ConsoleMode then begin
    LogOpen('InitEmulator console mode: skipping reset');
  end
  else begin
    LogOpen('InitEmulator resetting device hub (reset address $' + IntToHex(aConfig.ResetAddress, 4) + ')');
    Hub.Reset;
  end;
  UpdateTapeInfo;
  LogOpen('InitEmulator done: ' + aConfig.Name);
end;

function TfmDevice.InferROMBank(const aFileName: string; out aBank: integer): boolean;
var
  s: string;
begin
  aBank := -1;
  s := LowerCase(ExtractFileName(aFileName));
  if (Length(s) >= 9) and (Copy(s, 1, 5) = 'bank_') then begin
    s := Copy(s, 6, 4);
    aBank := StrToIntDef('$' + s, -1);
  end;
  Result := (aBank >= 0);
end;

function TfmDevice.LoadROMFile(const aFileName: string; aBank: integer): boolean;
var
  bank: integer;
  fileName: string;
begin
  Result := False;
  fileName := aFileName;
  bank := aBank;
  if (bank < 0) then begin
    if not InferROMBank(fileName, bank) then begin
      mTools.Lines.Add('ROM bank missing for ' + fileName);
      Exit;
    end;
  end;
  if not FileExists(fileName) then begin
    mTools.Lines.Add('ROM not found: ' + fileName);
    Exit;
  end;
  if not (MMU is TBankedMMUUnit) then begin
    mTools.Lines.Add('Banked ROM loading requires a banked MMU');
    Exit;
  end;
  Result := TBankedMMUUnit(MMU).LoadBanks(bank, fileName);
  if not Result then begin
    mTools.Lines.Add('Unable to load ROM ' + fileName);
  end;
end;

function TfmDevice.LoadROMs(const aConfig: TComputerConfig): integer;
var
  roms: TStrings;
  romName, path: string;
  bankId: integer;
  i: integer;
begin
  Result := 0;
  if not (MMU is TBankedMMUUnit) then begin
    Exit;
  end;
  if aConfig.HasROMDir and (aConfig.ROMDir <> '') then begin
    path := ResolveConfigPath(aConfig, aConfig.ROMDir, True);
    if DirectoryExists(path) then begin
      roms := FindAllFiles(path, 'bank_????.bin', False);
      try
        for i := 0 to roms.Count - 1 do begin
          romName := roms[i];
          if InferROMBank(romName, bankId) and TBankedMMUUnit(MMU).LoadBanks(bankId, romName) then begin
            Inc(Result);
          end;
        end;
      finally
        roms.Free;
      end;
    end
    else begin
      mTools.Lines.Add('ROM directory not found: ' + path);
    end;
  end;
  for i := 0 to aConfig.ROMCount - 1 do begin
    path := ResolveConfigPath(aConfig, aConfig.ROM[i].FileName, False);
    if LoadROMFile(path, aConfig.ROM[i].Bank) then begin
      Inc(Result);
    end;
  end;
end;

procedure TfmDevice.ShutdownEmulator;
begin
  LogOpen('ShutdownEmulator begin');
  ClearActiveFocus;
  if (tmrCpuSlice <> nil) then begin
    tmrCpuSlice.Enabled := False;
  end;
  FProgramRunning := False;
  FExecSliceExpired := False;
  FlushSerialOutput;
  if (DAIIO <> nil) then begin
    DAIIO.OnSerialOutput := nil;
    DAIIO.OnInterruptChange := nil;
    DAIIO.OnGetCycles := nil;
  end;
  DAIIO := nil;
  if (MMU <> nil) then begin
    MMU.OnLogMessage := nil;
  end;
  if (CPU <> nil) then begin
    CPU.OnLogMessage := nil;
    CPU.OnTrace := nil;
    CPU.SetYieldCallback(nil);
    CPU.SetCycleCallback(0, nil);
    CPU.SetIRQCallback(nil);
  end;
  if (VPU <> nil) then begin
    VPU.OnLogMessage := nil;
  end;
  if (SPU <> nil) then begin
    SPU.OnLogMessage := nil;
  end;
  FMessageWindow := 0;
  FreeAndNil(tlkCPM);
  if (Hub <> nil) then begin
    Hub.Stop;
  end;
  if (MMU is TDAIMMU) then begin
    TDAIMMU(MMU).Sound := nil;
  end;
  if (CPU <> nil) then begin
    FreeAndNil(CPU);
  end;
  if (VPU <> nil) then begin
    FreeAndNil(VPU);
  end;
  if (SPU <> nil) then begin
    FreeAndNil(SPU);
  end;
  if (MMU <> nil) then begin
    FreeAndNil(MMU);
  end;
  FreeAndNil(Hub);
  FreeAndNil(FSerialBuffer);
  FreeAndNil(fmVideo);
  FreeAndNil(fmConsole);
  LogOpen('ShutdownEmulator done');
end;

procedure TfmDevice.FormCreate(Sender: TObject);
var
  fn: string;
begin
  FProgramRunning := False;
  FTapeFastEnabled := cbTapeFast.Checked;
  FFastTapeActive := False;
  FInfoLastTick := 0;
  FInfoLastCycles := 0;
  FInfoLastFrames := 0;
  FInfoCpuMHz := 0;
  FInfoVideoFPS := 0;
  FExecAddr := 0;
  FExecLabel := '';
  FExecStartCycles := 0;
  FExecStartOpers := 0;
  FExecStepsRemaining := -1;
  FExecSliceDeadline := 0;
  FExecSliceExpired := False;
  FPageFocusActive := False;
  tmrCpuSlice.Interval := CPU_SLICE_INTERVAL_MS;
  tmrCpuSlice.Enabled := False;
  tmrDeviceInfo.Enabled := True;
  pcComputer.ActivePage := TabSheetDisplay;
  KeyPreview := True;
  OnKeyDown := @FormKeyDown;
  OnKeyUp := @FormKeyUp;
  fn := SystemMonospaceFont();
  mTools.Font.Name := fn;
  mCPU.Font.Name := fn;
  mTools.Clear;
end;

function TfmDevice.HandleHostKey(const aKey: word; const aPressed: boolean): boolean;
var
  column, bit: integer;
begin
  Result := False;
  if (DAIIO <> nil) and (pcComputer.ActivePage = TabSheetVideo) then begin
    if DAIKeyToMatrix(aKey, column, bit) then begin
      DAIIO.SetKeyPressed(column, bit, aPressed);
      Result := True;
    end;
  end;
end;

procedure TfmDevice.FormKeyDown(Sender: TObject; var Key: word; Shift: TShiftState);
begin
  if HandleHostKey(Key, True) then begin
    Key := 0;
  end;
end;

procedure TfmDevice.FormKeyUp(Sender: TObject; var Key: word; Shift: TShiftState);
begin
  if HandleHostKey(Key, False) then begin
    Key := 0;
  end;
end;

function TfmDevice.IsTapeFastActive: boolean;
begin
  Result := FTapeFastEnabled and FProgramRunning and (DAIIO <> nil) and (DAIIO.Cassette <> nil) and DAIIO.Cassette.Loaded and DAIIO.Cassette.MotorOn;
end;

function TfmDevice.CheckCpuYield: boolean;
begin
  Result := True;
  if FProgramRunning then begin
    if (GetTickCount64 >= FExecSliceDeadline) then begin
      FExecSliceExpired := True;
      Result := False;
    end;
  end
  else begin
    Result := False;
  end;
end;

procedure TfmDevice.CPUOnCycle(const aCycles: int64);
begin
  if (VPU is TDAIVideoUnit) then begin
    TDAIVideoUnit(VPU).AdvanceCycles(aCycles);
  end;
  if (DAIIO <> nil) then begin
    DAIIO.AdvanceCycles(aCycles);
  end;
  if (SPU is TDAISoundUnit) then begin
    TDAISoundUnit(SPU).AdvanceCycles(aCycles);
  end;
end;

procedure TfmDevice.SyncDAIIRQ;
var
  mask: byte;
  i: integer;
begin
  if (CPU = nil) or (DAIIO = nil) then begin
    Exit;
  end;
  if DAIIO.InterruptLineAsserted then begin
    mask := DAIIO.PendingInterruptMask;
  end
  else begin
    mask := 0;
  end;
  for i := 0 to 7 do begin
    CPU.SetIRQ(i, (mask and (1 shl i)) <> 0);
  end;
end;

procedure TfmDevice.DAIInterruptChange();
begin
  SyncDAIIRQ();
end;

procedure TfmDevice.CPUOnIRQ(const aIrq: integer);
begin
  if (DAIIO <> nil) then begin
    DAIIO.AcknowledgeInterrupt(aIrq);
  end;
end;

procedure TfmDevice.FlushSerialOutput;
var
  buf, segment: string;
  i, start: integer;

  procedure AppendToLastLine(const aText: string);
  begin
    if (aText = '') or (mSerial = nil) then begin
      Exit;
    end;
    if (mSerial.Lines.Count = 0) then begin
      mSerial.Lines.Add(aText);
    end
    else begin
      mSerial.Lines[mSerial.Lines.Count - 1] := mSerial.Lines[mSerial.Lines.Count - 1] + aText;
    end;
  end;

begin
  if (FSerialBuffer = nil) or (FSerialBuffer.Size = 0) then begin
    Exit;
  end;
  SetLength(buf, FSerialBuffer.Size);
  FSerialBuffer.Position := 0;
  FSerialBuffer.ReadBuffer(buf[1], FSerialBuffer.Size);
  FSerialBuffer.Clear;
  if (mSerial = nil) then begin
    Exit;
  end;
  mSerial.Lines.BeginUpdate;
  try
    start := 1;
    for i := 1 to Length(buf) do begin
      if (buf[i] = #10) then begin
        if (i > start) then begin
          segment := Copy(buf, start, i - start);
          AppendToLastLine(segment);
        end;
        mSerial.Lines.Add('');
        start := i + 1;
      end;
    end;
    if (start <= Length(buf)) then begin
      segment := Copy(buf, start, Length(buf) - start + 1);
      AppendToLastLine(segment);
    end;
  finally
    mSerial.Lines.EndUpdate;
  end;
end;

procedure TfmDevice.DAISerialOutput(const aValue: byte);
begin
  if (mSerial = nil) then begin
    Exit;
  end;
  if (aValue = $0A) then begin
    if (FSerialBuffer = nil) then begin
      FSerialBuffer := TMemoryStream.Create;
    end;
    FSerialBuffer.WriteBuffer(aValue, 1);
    FlushSerialOutput;
  end
  else if (aValue <> $0D) and (aValue >= 32) and (aValue <= 126) then begin
    if (FSerialBuffer = nil) then begin
      FSerialBuffer := TMemoryStream.Create;
    end;
    FSerialBuffer.WriteBuffer(aValue, 1);
  end;
end;

procedure TfmDevice.btSerialSendClick(Sender: TObject);
var
  i: integer;
begin
  if (DAIIO = nil) then begin
    Exit;
  end;
  for i := 1 to Length(iSerialSend.Text) do begin
    DAIIO.SerialInput(byte(iSerialSend.Text[i]));
  end;
  if cbSerialCR.Checked then begin
    DAIIO.SerialInput($0D);
  end;
  if cbSerialLF.Checked then begin
    DAIIO.SerialInput($0A);
  end;
  iSerialSend.Text := '';
end;

procedure TfmDevice.btSerialClearClick(Sender: TObject);
begin
  mSerial.Clear;
  iSerialSend.Clear;
end;

function TfmDevice.GetCurrentCycles: int64;
begin
  if (CPU <> nil) then begin
    Result := CPU.Cycles;
  end
  else begin
    Result := 0;
  end;
end;

procedure TfmDevice.UpdateTapeInfo;
var
  status: string;
begin
  if (lTapeStatus = nil) then begin
    Exit;
  end;
  if (DAIIO = nil) or (DAIIO.Cassette = nil) or not DAIIO.Cassette.Loaded then begin
    lTapeStatus.Caption := 'No tape loaded';
    Exit;
  end;
  status := Format('Loaded %s (%s, %.2f s)', [ExtractFileName(DAIIO.Cassette.FileName), DAIIO.Cassette.Kind, DAIIO.Cassette.DurationSeconds]);
  lTapeStatus.Caption := status;
end;

procedure TfmDevice.btTapeLoadClick(Sender: TObject);
var
  path: string;
  wasMotorOn: boolean;
begin
  if (DAIIO = nil) or (DAIIO.Cassette = nil) then begin
    mTools.Lines.Add('Cassette device unavailable');
    Exit;
  end;
  path := Trim(iTapeFile.FileName);
  if (path = '') then begin
    mTools.Lines.Add('No tape file selected');
    Exit;
  end;
  wasMotorOn := DAIIO.Cassette.MotorOn;
  if (DAIIO.Cassette.LoadFile(path)) then begin
    if wasMotorOn then begin
      // The firmware may already be waiting for the tape with the motor on:
      // keep the deck running so the new tape is picked up immediately.
      DAIIO.Cassette.SetMotor(True);
    end;
    mTools.Lines.Add(Format('Cassette loaded %s (%s, %.2f s)', [ExtractFileName(path), DAIIO.Cassette.Kind, DAIIO.Cassette.DurationSeconds]));
    LogInfo('Cassette loaded: ' + path);
  end
  else begin
    mTools.Lines.Add(Format('Error loading tape %s: %s', [path, DAIIO.Cassette.LastError]));
    LogWarning('Cassette load failed: ' + path + ' - ' + DAIIO.Cassette.LastError);
  end;
  UpdateTapeInfo;
end;

procedure TfmDevice.btTapeRewindClick(Sender: TObject);
begin
  if (DAIIO = nil) or (DAIIO.Cassette = nil) then begin
    Exit;
  end;
  DAIIO.Cassette.Rewind;
  mTools.Lines.Add('Cassette rewound');
  UpdateTapeInfo;
end;

procedure TfmDevice.cbVideoOptionsChange(Sender: TObject);
begin
  if cbShowFrame.Checked and IsControlFocused(cbCRTFilter) then begin
    SafeSetFocus(cbShowFrame);
  end;
  cbCRTFilter.Enabled := not cbShowFrame.Checked;
  if fmVideo <> nil then begin
    fmVideo.ShowFrame := cbShowFrame.Checked;
    fmVideo.CRTFilter := cbCRTFilter.Checked;
  end;
end;

procedure TfmDevice.cbScreenBackgroundChange(Sender: TObject);
begin
  if fmVideo <> nil then begin
    fmVideo.BackgroundColor := cbScreenBackground.ButtonColor;
  end;
end;

procedure TfmDevice.cbTapeFastChange(Sender: TObject);
begin
  FTapeFastEnabled := cbTapeFast.Checked;
  FFastTapeActive := False;
  if FThrottleActive and FProgramRunning and (CPU <> nil) then begin
    FThrottleStartTick := GetTickCount64;
    FThrottleStartCycle := CPU.Cycles;
  end;
end;

procedure TfmDevice.btTapeEjectClick(Sender: TObject);
begin
  if (DAIIO = nil) or (DAIIO.Cassette = nil) then begin
    Exit;
  end;
  DAIIO.Cassette.Unload;
  mTools.Lines.Add('Cassette ejected');
  UpdateTapeInfo;
end;

procedure TfmDevice.cbAudioEnabledChange(Sender: TObject);
begin
  if SPU is TDAISoundUnit then begin
    TDAISoundUnit(SPU).AudioEnabled := cbAudioEnabled.Checked;
    if cbAudioEnabled.Checked then begin
      LogOpen('Audio output enabled');
    end
    else begin
      LogOpen('Audio output disabled');
    end;
  end;
end;

procedure TfmDevice.cbThrottleChange(Sender: TObject);
begin
  FThrottleEnabled := cbThrottle.Checked;
  FFastTapeActive := False;
  FThrottleActive := FThrottleEnabled and FProgramRunning and (CPU <> nil);
  if FThrottleActive then begin
    FThrottleStartTick := GetTickCount64;
    FThrottleStartCycle := CPU.Cycles;
  end;
end;

procedure TfmDevice.btExecuteClick(Sender: TObject);
begin
  ExecuteProgram(iProgName.FileName);
end;

procedure TfmDevice.ExecuteProgram(const aPath: string);
var
  adrStart: integer;
begin
  adrStart := getValHex(iAdrStart.Text);
  if (adrStart = -1) then begin
    Exit;
  end;
  ExecuteAt(adrStart, aPath);
end;

procedure TfmDevice.ExecuteAt(const aAddr: iSize16; const aLabel: string);
var
  trace: boolean;
begin
  if (CPU = nil) then begin
    Exit;
  end;
  if FProgramRunning then begin
    FinishExecution;
  end;
  FExecAddr := aAddr;
  FExecLabel := aLabel;
  FExecStartTime := Now;
  FExecStartCycles := CPU.Cycles;
  FExecStartOpers := CPU.Opers;
  FExecStepsRemaining := getVal(iSteps.Text);
  if FExecStepsRemaining < 0 then begin
    FExecStepsRemaining := -1;
  end;
  trace := cbTrace.Checked;
  CPU.Trace(trace);
  CPU.CPUState := ECPUState.active;
  FThrottleStartTick := GetTickCount64;
  FThrottleStartCycle := CPU.Cycles;
  FThrottleActive := FThrottleEnabled;
  FFastTapeActive := False;
  if (MMU is TDAIMMU) and (CPU is T80xxProcessorUnit) then begin
    T80xxProcessorUnit(CPU).cpu.rSP := DAI_STACK_TOP;
  end;
  FExecSliceExpired := False;
  FProgramRunning := True;
  tmrCpuSlice.Enabled := True;
  RunCpuSlice;
end;

procedure TfmDevice.RunCpuSlice;
var
  nowTick: QWord;
  sliceCycles, sliceStartCycles, deficit, allowed, maxThrottleSlice, elapsedMs: int64;
  sliceSteps, stepsDone: integer;
  fastTape, throttled: boolean;
begin
  if (not FProgramRunning) or (CPU = nil) then begin
    if (tmrCpuSlice <> nil) then begin
      tmrCpuSlice.Enabled := False;
    end;
    Exit;
  end;
  if CPU.CPUState = ECPUState.stop then begin
    FinishExecution;
    Exit;
  end;
  if FExecStepsRemaining = 0 then begin
    FinishExecution;
    Exit;
  end;
  nowTick := GetTickCount64;
  fastTape := IsTapeFastActive;
  if fastTape then begin
    if not FFastTapeActive then begin
      FFastTapeActive := True;
      FThrottleStartTick := nowTick;
      FThrottleStartCycle := CPU.Cycles;
    end;
  end
  else if FFastTapeActive then begin
    FFastTapeActive := False;
    FThrottleStartTick := nowTick;
    FThrottleStartCycle := CPU.Cycles;
  end;
  throttled := FThrottleActive and FThrottleEnabled and (not fastTape);
  if throttled then begin
    elapsedMs := int64(nowTick - FThrottleStartTick);
    allowed := Round(elapsedMs * FThrottleSpeedMHz * 1000.0);
    deficit := allowed - (CPU.Cycles - FThrottleStartCycle);
    if deficit <= 0 then begin
      Exit;
    end;
    maxThrottleSlice := Round(CPU_THROTTLE_BURST_MS * FThrottleSpeedMHz * 1000.0);
    if maxThrottleSlice < 1 then begin
      maxThrottleSlice := 1;
    end;
    if deficit > maxThrottleSlice * 4 then begin
      FThrottleStartTick := nowTick;
      FThrottleStartCycle := CPU.Cycles;
      sliceCycles := maxThrottleSlice;
    end
    else if deficit > maxThrottleSlice then begin
      sliceCycles := maxThrottleSlice;
    end
    else begin
      sliceCycles := deficit;
    end;
  end
  else begin
    sliceCycles := CPU_UNTHROTTLED_SLICE_CYCLES;
  end;
  if FExecStepsRemaining < 0 then begin
    sliceSteps := -1;
  end
  else if FExecStepsRemaining > MaxInt then begin
    sliceSteps := MaxInt;
  end
  else begin
    sliceSteps := integer(FExecStepsRemaining);
  end;
  sliceStartCycles := CPU.Cycles;
  FExecSliceExpired := False;
  FExecSliceDeadline := GetTickCount64 + CPU_SLICE_TIME_MS;
  stepsDone := CPU.RunCPU(FExecAddr, sliceSteps, sliceCycles);
  if FExecStepsRemaining >= 0 then begin
    Dec(FExecStepsRemaining, stepsDone);
  end;
  if CPU.CPUState = ECPUState.stop then begin
    FinishExecution;
    Exit;
  end;
  if CPU.CPUState = ECPUState.wait then begin
    Exit;
  end;
  if FExecStepsRemaining = 0 then begin
    FinishExecution;
    Exit;
  end;
  if FExecSliceExpired then begin
    Exit;
  end;
  if (sliceCycles >= 0) and ((CPU.Cycles - sliceStartCycles) >= sliceCycles) then begin
    Exit;
  end;
  FinishExecution;
end;

procedure TfmDevice.tmrCpuSliceTimer(Sender: TObject);
begin
  RunCpuSlice;
end;

procedure TfmDevice.FinishExecution;
var
  tEnd: TDateTime;
  elapsed, mhz, mip: double;
  ope, cyc: int64;
begin
  if not FProgramRunning then begin
    Exit;
  end;
  if (tmrCpuSlice <> nil) then begin
    tmrCpuSlice.Enabled := False;
  end;
  FProgramRunning := False;
  FThrottleActive := False;
  FFastTapeActive := False;
  FlushSerialOutput;
  tEnd := Now;
  elapsed := MilliSecondsBetween(tEnd, FExecStartTime) / 1000;
  if (elapsed > 0) and (CPU <> nil) then begin
    ope := CPU.Opers - FExecStartOpers;
    cyc := CPU.Cycles - FExecStartCycles;
    mhz := (cyc / elapsed) / 1000000;
    mip := (ope / elapsed) / 1000000;
  end
  else begin
    mhz := 0;
    mip := 0;
  end;
  mTools.Lines.Add(Format(ExtractFileName(FExecLabel) + ' executed in %.3fs %.3fMhz %.3fMIPS', [elapsed, mhz, mip]));
  UpdateCPU_GUI();
end;

procedure TfmDevice.StopProgram;
begin
  if (CPU <> nil) then begin
    CPU.CPUState := ECPUState.stop;
  end;
  if FProgramRunning then begin
    FinishExecution;
  end;
end;

procedure TfmDevice.btCPU_StatusClick(Sender: TObject);
var
  i: integer;
  s: string;
  status: RCPUStatus;
  info: RCPUInfo;
begin
  mCPU.Lines.Clear;
  status := CPU.CPUStatus;
  info := CPU.Info;
  mCPU.Lines.Add(CreateTrace(info, status, @CPU.ReadMemoryCall));
  with info, status do begin
    mCPU.Lines.Add('Interrupts are ' + BoolToStr(IntEnabled, 'enabled', 'disabled'));
    for i := 0 to numIRQs - 1 do begin
      s := IRQsName[i] + ' is ' + BoolToStr(irqs_active.active[i], 'on', 'off');
      if not IRQsNMI[i] then begin
        s := s + ' and ' + BoolToStr(irqs_masked.masked[i], '', 'not ') + 'masked';
      end;
      mCPU.Lines.Add(s);
    end;
  end;
  UpdateCPU_GUI();
end;

procedure TfmDevice.btLoadClick(Sender: TObject);
var
  path: string;
begin
  DoLoadProgram(iProgName.FileName, path);
end;

function TfmDevice.DoLoadProgram(const aFileName: string; out aPath: string): integer;
begin
  Result := LoadProgramFile(aFileName, aPath);
  if (Result >= 0) then begin
    iAdrStart.Text := IntToHex(Result, 4);
    mTools.Lines.Add(Format('Loaded %s at $%s', [ExtractFileName(aPath), IntToHex(Result, 4)]));
  end
  else begin
    mTools.Lines.Add(Format('Error %d loading file %s', [Result, aPath]));
  end;
end;

function TfmDevice.LoadProgramFile(const aFileName: string; out aPath: string): integer;
var
  addr: integer;
  ext: string;
begin
  aPath := aFileName;
  if (ExtractFileExt(aPath) = '') then begin
    aPath := aPath + '.prg';
  end;
  ext := LowerCase(ExtractFileExt(aPath));
  if (ext = '.prg') then begin
    addr := MMU.LoadPRG(aPath);
  end
  else if (ext = '.com') then begin
    addr := $0100;
    if not MMU.LoadBIN(aPath, addr) then begin
      addr := -1;
    end;
  end
  else begin
    addr := -3;
  end;
  Result := addr;
end;

function TfmDevice.ResolveAutoStartPath(const aConfig: TComputerConfig): string;
var
  path: string;
begin
  Result := '';
  if (aConfig = nil) or (Trim(aConfig.AutoStart) = '') then begin
    Exit;
  end;
  path := ResolveConfigPath(aConfig, aConfig.AutoStart, False);
  if FileExists(path) then begin
    Result := path;
    Exit;
  end;
  if (Trim(aConfig.ROMDir) <> '') then begin
    path := ResolveConfigPath(aConfig, IncludeTrailingPathDelimiter(aConfig.ROMDir) + aConfig.AutoStart, False);
    if FileExists(path) then begin
      Result := path;
    end;
  end;
end;

procedure TfmDevice.AutoStart(const aConfig: TComputerConfig);
var
  path, loadPath: string;
  addr: integer;
begin
  if (CPU = nil) or (MMU = nil) or (aConfig = nil) then begin
    Exit;
  end;
  if TabSheetVideo.TabVisible then begin
    pcComputer.ActivePage := TabSheetVideo;
  end
  else begin
    pcComputer.ActivePage := TabSheetDisplay;
  end;
  if (fmVideo <> nil) and fmVideo.CanFocus then begin
    SafeSetFocus(fmVideo);
  end
  else if (fmConsole <> nil) and fmConsole.CanFocus then begin
    SafeSetFocus(fmConsole);
  end;
  if aConfig.ConsoleMode then begin
    path := ResolveAutoStartPath(aConfig);
    if (path = '') or not FileExists(path) then begin
      LogOpen('AutoStart: console mode enabled but no autostart program found');
      Exit;
    end;
    LogOpen('AutoStart: console mode, loading ' + path);
    addr := DoLoadProgram(path, loadPath);
    if (addr < 0) then begin
      Exit;
    end;
    iProgName.FileName := loadPath;
    ExecuteProgram(loadPath);
  end
  else begin
    LogOpen('AutoStart: starting from reset address $' + IntToHex(aConfig.ResetAddress, 4));
    iAdrStart.Text := IntToHex(aConfig.ResetAddress, 4);
    ExecuteAt(aConfig.ResetAddress, 'reset');
  end;
end;

procedure TfmDevice.btRunClick(Sender: TObject);
var
  path: string;
begin
  if (DoLoadProgram(iProgName.FileName, path) >= 0) then begin
    ExecuteProgram(path);
  end;
end;

procedure TfmDevice.btCPU_HaltClick(Sender: TObject);
begin
  if FProgramRunning then begin
    StopProgram;
  end
  else begin
    CPU.CPUState := ECPUState.stop;
    UpdateCPU_GUI();
  end;
end;

procedure TfmDevice.btCPU_ResumeClick(Sender: TObject);
begin
  CPU.CPUState := ECPUState.active;
  UpdateCPU_GUI();
end;

procedure TfmDevice.btCPU_SoftResetClick(Sender: TObject);
begin
  CPU.SoftResetCPU;
  UpdateCPU_GUI();
end;

procedure TfmDevice.btCPU_HardResetClick(Sender: TObject);
begin
  CPU.ResetCPU;
  UpdateCPU_GUI();
end;

function TfmDevice.IsControlFocused(const aControl: TWinControl): boolean;
begin
  Result := (aControl <> nil) and aControl.HandleAllocated and
    ((Screen.ActiveControl = aControl) or aControl.Focused);
end;

procedure TfmDevice.SafeSetFocus(const aControl: TWinControl);
var
  topForm: TCustomForm;
begin
  if (aControl = nil) or (not aControl.Enabled) or (not aControl.Visible) then begin
    Exit;
  end;
  topForm := GetParentForm(aControl);
  if (topForm = nil) or (not topForm.Showing) or (not topForm.Enabled) then begin
    Exit;
  end;
  if not aControl.CanFocus then begin
    Exit;
  end;
  try
    aControl.SetFocus;
  except
    on E: EInvalidOperation do begin
      LogOpen('SafeSetFocus ignored: ' + E.Message);
    end;
  end;
end;

procedure TfmDevice.ClearActiveFocus;
var
  topForm: TCustomForm;
begin
  topForm := GetParentForm(Self);
  if topForm <> nil then begin
    topForm.ActiveControl := nil;
  end;
  if Self.ActiveControl <> nil then begin
    Self.ActiveControl := nil;
  end;
end;

procedure TfmDevice.FocusActivePage;
var
  c: TWinControl;
begin
  c := nil;
  if (pcComputer <> nil) and (pcComputer.ActivePage <> nil) then begin
    if (pcComputer.ActivePage = TabSheetVideo) and (fmVideo <> nil) then begin
      c := fmVideo;
    end
    else if (pcComputer.ActivePage = TabSheetDisplay) and (fmConsole <> nil) then begin
      c := fmConsole;
    end
    else if pcComputer.ActivePage = TabSheetCommands then begin
      c := iTapeFile;
    end
    else if pcComputer.ActivePage = TabSheetSerial then begin
      c := iSerialSend;
    end
    else if pcComputer.ActivePage = TabSheet2 then begin
      c := btCPU_Status;
    end
    else if pcComputer.ActivePage = TabSheet3 then begin
      c := dgDevices;
    end
    else if pcComputer.ActivePage = TabSheetSettings then begin
      c := cbShowFrame;
    end;
  end;
  if c <> nil then begin
    SafeSetFocus(c);
  end;
end;

procedure TfmDevice.UpdateCPU_GUI();
var
  halted: boolean;
begin
  halted := CPU.CPUState = ECPUState.stop;
  if (halted and IsControlFocused(btCPU_Halt)) or
    ((not halted) and (IsControlFocused(btCPU_Resume) or IsControlFocused(btCPU_HardReset))) then begin
    // Move focus before disabling the currently focused button; GTK/LCL can
    // otherwise try to focus a disabled control and raise EInvalidOperation.
    SafeSetFocus(btCPU_Status);
  end;
  btCPU_Halt.Enabled := not halted;
  btCPU_Resume.Enabled := halted;
  btCPU_HardReset.Enabled := halted;
end;

function TfmDevice.getUsage(usage: AMemoryUsage): string;
var
  mu: EMemoryUsage;
begin
  Result := '';
  for mu in (usage * [mData, mCode]) do begin
    if (Result <> '') then begin
      Result := Result + ' ';
    end;
    Result := Result + MemoryUsageName[mu];
  end;
end;

procedure TfmDevice.btDisassembleClick(Sender: TObject);
var
  node: TAvgLvlTreeNode;
  addr: iSize16;
  adrStart, adrEnd: iSize16;
  instList: TInstructionList;
  memMap: TMemoryMap;
  memInfo: PMemoryArea;
  i, cnt: integer;
  inst: PInstruction;
  s, cmt: string;
begin
  adrStart := getValHex(iAdrStart.Text);
  if (adrStart <> -1) then begin
    adrEnd := getValHex(iAdrEnd.Text);
    if (adrEnd = -1) then begin
      adrEnd := adrStart + 20;
    end;
    instList := TInstructionList.Create;
    memMap := TMemoryMap.Create;
    try
      mTools.Lines.BeginUpdate;
      addr := adrStart;
      cnt := CPU.DisassembleCPU(addr, adrEnd, instList, memMap);
      // Code Entries
      mTools.Lines.Add(';');
      mTools.Lines.Add('; Code references');
      mTools.Lines.Add(';');
      for Node in memMap do begin
        memInfo := PMemoryArea(Node.Data);
        with memInfo^ do begin
          if (refCode in usage) then begin
            s := IntToHex(addrStart, 4);
            s := 'C' + s + TAB + '.equ' + TAB + '$' + s;
            mTools.Lines.Add(s);
          end;
        end;
      end;
      // Data Entries
      mTools.Lines.Add(';');
      mTools.Lines.Add('; Data references');
      mTools.Lines.Add(';');
      for Node in memMap do begin
        memInfo := PMemoryArea(Node.Data);
        with memInfo^ do begin
          if (refData in usage) then begin
            s := IntToHex(addrStart, 4);
            s := 'D' + s + TAB + '.equ' + TAB + '$' + s + TAB + TAB + '; ' + IntToHex(addrStart, 4) + ': ' + IntToHex(CPU.ReadMemoryByte(addrStart), 2);
            mTools.Lines.Add(s);
          end;
        end;
      end;
      mTools.Lines.Add(';');
      mTools.Lines.Add('; Code');
      mTools.Lines.Add(';');
      mTools.Lines.Add(#9 + '.org' + #9 + '$' + IntToHex(adrStart, 4));
      if (cnt > 0) then begin
        for i := 0 to cnt - 1 do begin
          inst := instList[i];
          with inst^ do begin
            memInfo := memMap.FindArea(addr);
            cmt := '; ' + IntToHex(addr, 4) + ': ' + IntToHex(opcode, 2);
            if (def^.len = 1) then begin
              if (Pos(TAB, def^.fmt) <> 0) then begin
                cmt := cmt;
              end
              else begin
                cmt := TAB + cmt;
              end;
            end
            else if (def^.len = 2) then begin
              cmt := cmt + ' ' + IntToHeX(operand, 2);
            end
            else if (def^.len = 3) then begin
              s := IntToHeX(operand, 4);
              cmt := cmt + ' ' + Copy(s, 3, 2) + ' ' + Copy(s, 1, 2);
            end;
            if (memInfo = nil) then begin
              s := 'L' + IntToHex(addr, 4) + ':';
            end
            else if (refCode in memInfo^.usage) then begin
              s := 'L' + IntToHex(addr, 4);
            end
            else begin
              s := '';
            end;
            s := s + TAB + Format(def^.fmt, [operand]) + TAB + TAB + cmt;
            mTools.Lines.Add(s);
          end;
        end;
      end;
      // Memory Map
      memMap.Pack;
      mTools.Lines.Add('');
      mTools.Lines.Add('Memory Map:');
      for Node in memMap do begin
        s := '';
        memInfo := PMemoryArea(Node.Data);
        with memInfo^ do begin
          if (len > 1) then begin
            s := Format('%.4x - %.4x %s', [addrStart, addrStart + len - 1, getUsage(usage)]);
          end
          else if (len > 0) then begin
            s := Format('%.4x %s', [addrStart, getUsage(usage)]);
          end;
          if (s <> '') then begin
            mTools.Lines.Add(s);
          end;
        end;
      end;
    finally
      mTools.Lines.EndUpdate;
      FreeAndNil(instList);
      FreeAndNil(memMap);
    end;
  end;
end;


procedure TfmDevice.btDumpClick(Sender: TObject);
var
  block: integer;
begin
  block := getValHex(iBlockID.Text);
  if (block <> -1) then begin
    DumpBlock(block);
  end;
end;

procedure TfmDevice.drawCentered(const aCanvas: TCanvas; const aRect: TRect; const msg: string);
var
  ww, hh: integer;
begin
  ww := Canvas.TextWidth(msg);
  hh := Canvas.TextHeight(msg);
  aCanvas.TextOut(aRect.Left + (aRect.Width - ww) div 2, aRect.Top + (aRect.Height - hh) div 2, msg);
end;

procedure TfmDevice.drawRight(const aCanvas: TCanvas; const aRect: TRect; const msg: string);
var
  ww, hh: integer;
begin
  ww := Canvas.TextWidth(msg);
  hh := Canvas.TextHeight(msg);
  aCanvas.TextOut(aRect.Left - 3 + (aRect.Width - ww), aRect.Top + (aRect.Height - hh) div 2, msg);
end;

procedure TfmDevice.drawLeft(const aCanvas: TCanvas; const aRect: TRect; const msg: string);
var
  hh: integer;
begin
  hh := Canvas.TextHeight(msg);
  aCanvas.TextOut(aRect.Left + 3, aRect.Top + (aRect.Height - hh) div 2, msg);
end;

procedure TfmDevice.UpdateDeviceInfo;
var
  nowTick: QWord;
  elapsedMs: double;
  cycles, frames, delta: int64;
begin
  nowTick := GetTickCount64;
  if FInfoLastTick = 0 then begin
    FInfoLastTick := nowTick;
    if CPU <> nil then begin
      FInfoLastCycles := CPU.Cycles;
    end
    else begin
      FInfoLastCycles := 0;
    end;
    if VPU is TDAIVideoUnit then begin
      FInfoLastFrames := TDAIVideoUnit(VPU).RefreshCount;
    end
    else begin
      FInfoLastFrames := 0;
    end;
    FInfoCpuMHz := 0;
    FInfoVideoFPS := 0;
    Exit;
  end;
  if nowTick <= FInfoLastTick then begin
    Exit;
  end;
  elapsedMs := nowTick - FInfoLastTick;
  if elapsedMs < 100 then begin
    Exit;
  end;
  if CPU <> nil then begin
    cycles := CPU.Cycles;
    if cycles >= FInfoLastCycles then begin
      delta := cycles - FInfoLastCycles;
    end
    else begin
      delta := 0;
    end;
    FInfoCpuMHz := delta / (elapsedMs * 1000.0);
    FInfoLastCycles := cycles;
  end
  else begin
    FInfoCpuMHz := 0;
  end;
  if VPU is TDAIVideoUnit then begin
    frames := TDAIVideoUnit(VPU).RefreshCount;
    if frames >= FInfoLastFrames then begin
      delta := frames - FInfoLastFrames;
    end
    else begin
      delta := 0;
    end;
    FInfoVideoFPS := delta * 1000.0 / elapsedMs;
    FInfoLastFrames := frames;
  end
  else begin
    FInfoVideoFPS := 0;
  end;
  FInfoLastTick := nowTick;
end;

function TfmDevice.GetDeviceInfo(const aDevice: TDevice): string;
var
  devType: DeviceIDType;
  activeOsc: integer;
  sdu: TDAISoundUnit;
begin
  Result := '';
  if aDevice = nil then begin
    Exit;
  end;
  devType := aDevice.Conf.devID;
  if devType = DU_CPU then begin
    Result := FormatFloat('0.00', FInfoCpuMHz) + ' MHz';
  end
  else if devType = DU_VDU then begin
    if aDevice is TDAIVideoUnit then begin
      Result := FormatFloat('0.0', FInfoVideoFPS) + ' fps';
    end;
  end
  else if devType = DU_MMU then begin
    if aDevice is TDAIMMU then begin
      Result := 'ROM ' + IntToStr(TDAIMMU(aDevice).LoadedROMCount);
    end;
  end
  else if devType = DU_SDU then begin
    if aDevice is TDAISoundUnit then begin
      sdu := TDAISoundUnit(aDevice);
      activeOsc := 0;
      if sdu.OscVolume[0] > 0 then begin
        Inc(activeOsc);
      end;
      if sdu.OscVolume[1] > 0 then begin
        Inc(activeOsc);
      end;
      if sdu.OscVolume[2] > 0 then begin
        Inc(activeOsc);
      end;
      Result := Format('Osc %d/3', [activeOsc]);
      if sdu.NoiseVolume > 0 then begin
        Result := Result + ' +N';
      end;
    end;
  end
  else if devType = DU_IO then begin
    if aDevice is TDAIIO then begin
      Result := 'RX ' + IntToStr(TDAIIO(aDevice).SerialInputCount) + ' IRQ $' + IntToHex(TDAIIO(aDevice).PendingInterruptMask, 2);
    end;
  end
  else if devType = DU_FPU then begin
    if aDevice is TDAIFPU then begin
      Result := 'SP ' + IntToStr(TDAIFPU(aDevice).StackPointer);
    end;
  end
  else if devType = DU_DCE then begin
    if aDevice is TDAIDCESDDOS then begin
      Result := 'CMD ' + IntToStr(TDAIDCESDDOS(aDevice).CommandCount);
    end;
  end;
end;

function TfmDevice.GetDeviceTypeText(const aDevice: TDevice): string;
var
  devType: DeviceIDType;
begin
  devType := aDevice.Conf.devID;
  if (devType <= high(DeviceTypeName)) then begin
    Result := DeviceTypeName[devType];
  end
  else begin
    Result := IntToHex(devType, 2);
  end;
end;

function TfmDevice.GetDeviceSubTypeText(const aDevice: TDevice): string;
var
  devType: DeviceIDType;
  devSubType: DeviceSubType;
begin
  devType := aDevice.Conf.devID;
  devSubType := aDevice.Conf.devSubType;
  if ((devType = DU_MMU) and (devSubType <= high(MMUSubTypeName))) then begin
    Result := MMUSubTypeName[devSubType];
  end
  else if ((devType = DU_CPU) and (devSubType <= high(CPUSubTypeName))) then begin
    Result := CPUSubTypeName[devSubType];
  end
  else if ((devType = DU_VDU) and (devSubType <= high(VDUSubTypeName))) then begin
    Result := VDUSubTypeName[devSubType];
  end
  else if ((devType = DU_SDU) and (devSubType <= high(SDUSubTypeName))) then begin
    Result := SDUSubTypeName[devSubType];
  end
  else if ((devType = DU_FPU) and (devSubType <= high(FPUSubTypeName))) then begin
    Result := FPUSubTypeName[devSubType];
  end
  else if ((devType = DU_IO) and (devSubType <= high(IOSubTypeName))) then begin
    Result := IOSubTypeName[devSubType];
  end
  else if ((devType = DU_DCE) and (devSubType <= high(DCESubTypeName))) then begin
    Result := DCESubTypeName[devSubType];
  end
  else begin
    Result := IntToHex(devSubType, 2);
  end;
end;

function TfmDevice.GetDeviceColumnText(const aDevice: TDevice; aCol, aRow: integer): string;
begin
  Result := '';
  if (aCol = 0) then begin
    Result := IntToHex(aRow, 2);
    Exit;
  end;
  if (aDevice = nil) then begin
    Exit;
  end;
  case (aCol) of
    1: begin
      Result := GetDeviceTypeText(aDevice);
    end;
    2: begin
      Result := GetDeviceSubTypeText(aDevice);
    end;
    3: begin
      Result := IntToHex(aDevice.Conf.p2, 4);
    end;
    4: begin
      Result := IntToHex(aDevice.Conf.p3, 4);
    end;
    5: begin
      Result := IntToHex(aDevice.Conf.p1, 4);
    end;
    6: begin
      Result := GetEnumName(TypeInfo(aDevice.Status), Ord(aDevice.Status));
    end;
    7: begin
      Result := GetDeviceInfo(aDevice);
    end;
    8: begin
      if (PtrUInt(aDevice.ThreadID) <> 0) then begin
        Result := aDevice.ClassName + ' [' + IntToStr(QWord(PtrUInt(aDevice.ThreadID))) + ']';
      end
      else begin
        Result := aDevice.ClassName;
      end;
    end;
  end;
end;

procedure TfmDevice.AutoSizeDeviceColumns;
const
  CELL_PADDING = 12;
  MIN_COL_WIDTH = 64;
  MAX_COL_WIDTH = 600;
var
  gridCanvas: TCanvas;
  col, row, w, textWidth: integer;
  d: TDevice;
  s: string;

  procedure ApplyWidth(aCol, aWidth: integer);
  var
    width: integer;
  begin
    width := aWidth + CELL_PADDING;
    if (width < MIN_COL_WIDTH) then begin
      width := MIN_COL_WIDTH;
    end;
    if (width > MAX_COL_WIDTH) then begin
      width := MAX_COL_WIDTH;
    end;
    if (dgDevices.ColWidths[aCol] <> width) then begin
      dgDevices.ColWidths[aCol] := width;
    end;
  end;

begin
  if (dgDevices = nil) or not dgDevices.HandleAllocated then begin
    Exit;
  end;
  gridCanvas := dgDevices.Canvas;
  if (gridCanvas = nil) then begin
    Exit;
  end;
  for col := 0 to dgDevices.ColCount - 1 do begin
    if (col < dgDevices.Columns.Count) then begin
      gridCanvas.Font.Assign(dgDevices.Columns[col].Title.Font);
      textWidth := gridCanvas.TextWidth(dgDevices.Columns[col].Title.Caption);
    end
    else begin
      textWidth := 0;
    end;
    gridCanvas.Font.Assign(dgDevices.Font);
    for row := 0 to 15 do begin
      if (Hub <> nil) and (col <> 0) then begin
        d := Hub.Device[row];
      end
      else begin
        d := nil;
      end;
      s := GetDeviceColumnText(d, col, row);
      if (s <> '') then begin
        w := gridCanvas.TextWidth(s);
        if (w > textWidth) then begin
          textWidth := w;
        end;
      end;
    end;
    ApplyWidth(col, textWidth);
  end;
end;

procedure TfmDevice.tmrDeviceInfoTimer(Sender: TObject);
begin
  UpdateDeviceInfo;
  if (dgDevices <> nil) and (pcComputer <> nil) and (pcComputer.ActivePage = TabSheet3) then begin
    AutoSizeDeviceColumns;
    dgDevices.Invalidate;
  end;
end;

procedure TfmDevice.dgDevicesDrawCell(Sender: TObject; aCol, aRow: integer; aRect: TRect; aState: TGridDrawState);
var
  d: TDevice;
  s: string;
begin
  if (aRow <> 0) then begin
    aRow := ARow - 1;
    if ((aRow >= 0) and (aRow <= 15)) then begin
      if (aCol = 0) then begin
        drawCentered(dgDevices.Canvas, aRect, GetDeviceColumnText(nil, aCol, aRow));
      end
      else begin
        if (Hub <> nil) then begin
          d := Hub.Device[aRow];
        end
        else begin
          d := nil;
        end;
        if (d <> nil) then begin
          s := GetDeviceColumnText(d, aCol, aRow);
          if ((aCol >= 3) and (aCol <= 5)) then begin
            drawRight(dgDevices.Canvas, aRect, s);
          end
          else begin
            drawLeft(dgDevices.Canvas, aRect, s);
          end;
        end;
      end;
    end;
  end;
end;

procedure TfmDevice.FormDestroy(Sender: TObject);
begin
  ShutdownEmulator;
end;

procedure TfmDevice.pcComputerChanging(Sender: TObject; var AllowChange: boolean);
var
  topForm: TCustomForm;
  activeCtl: TWinControl;
begin
  AllowChange := True;
  topForm := GetParentForm(Self);
  if topForm <> nil then begin
    activeCtl := topForm.ActiveControl;
  end
  else begin
    activeCtl := nil;
  end;
  if activeCtl = nil then begin
    activeCtl := Screen.ActiveControl;
  end;
  FPageFocusActive := (activeCtl <> nil) and
    ((activeCtl = pcComputer) or pcComputer.ContainsControl(activeCtl));
  ClearActiveFocus;
end;

procedure TfmDevice.pcComputerEnter(Sender: TObject);
begin
  if FPageFocusActive then begin
    FPageFocusActive := False;
    FocusActivePage;
  end;
  if (pcComputer.ActivePage = TabSheet3) then begin
    AutoSizeDeviceColumns;
  end;
  if (CPU = nil) then begin
    Exit;
  end;
  UpdateCPU_GUI();
  if (pcComputer.ActivePage = TabSheet2) then begin
    btCPU_StatusClick(nil);
  end;
end;

procedure TfmDevice.PostDeviceMessage(const aMsg: string);
var
  PMessage: PChar;
begin
  if (FMessageWindow = 0) then begin
    Exit;
  end;
  PMessage := StrAlloc(Length(aMsg) + 1);
  StrCopy(PMessage, PChar(aMsg));
  PostMessage(FMessageWindow, WM_DEVICE_MESSAGE, WParam(PMessage), 0);
end;

procedure TfmDevice.PostCPUTrace(const aMsg: string);
var
  PMessage: PChar;
begin
  if (FMessageWindow = 0) then begin
    Exit;
  end;
  PMessage := StrAlloc(Length(aMsg) + 1);
  StrCopy(PMessage, PChar(aMsg));
  PostMessage(FMessageWindow, WM_CPU_TRACE, WParam(PMessage), 0);
end;

procedure TfmDevice.HandleDebug(var Msg: TLMessage);
var
  MsgStr: pchar;
  MsgPasStr: string;
begin
  MsgStr := PChar(Msg.wparam);
  MsgPasStr := StrPas(MsgStr);
  mTools.Lines.Add(MsgPasStr);
  StrDispose(MsgStr);
end;

procedure TfmDevice.HandleCPUTrace(var Msg: TLMessage);
var
  MsgStr: pchar;
  MsgPasStr: string;
begin
  MsgStr := PChar(Msg.wparam);
  MsgPasStr := StrPas(MsgStr);
  if not cbLog.Checked then begin
    mTools.Lines.Add(MsgPasStr);
  end
  else begin
    LogDebug(MsgPasStr);
  end;
  StrDispose(MsgStr);
end;

procedure TfmDevice.logStaus(Status: string);
begin
  mTools.Lines.Add(Status);
end;

procedure TfmDevice.DumpMem(addr: word; size: word);
var
  B: TBLock;
  r, i: integer;
  bank, base: integer;
  sb: string;
begin
  size := size + addr and $000F - 1;
  addr := addr and $FFF0;
  size := (size div 16) + 1;
  if MMU is TBankedMMUUnit then begin
    for r := 1 to size do begin
      bank := (addr and $F000) shr 12;
      base := (addr and $0FF0);
      B := TBankedMMUUnit(MMU).getBlock(bank, False);
      sb := IntToHex(addr, 4) + ':';
      for i := 0 to 15 do begin
        sb := sb + ' ' + IntToHex(b.Data[base], 2);
        Inc(base);
        Inc(addr);
      end;
      mTools.Lines.Add(sb);
    end;
  end
  else begin
    for r := 1 to size do begin
      sb := IntToHex(addr, 4) + ':';
      for i := 0 to 15 do begin
        sb := sb + ' ' + IntToHex(MMU.readMemory(addr), 2);
        Inc(addr);
      end;
      mTools.Lines.Add(sb);
    end;
  end;
end;

procedure TfmDevice.DumpBlock(block: BlockRange);
var
  B: TBLock;
  size: integer;
  base, addr: integer;
  r, i: integer;
  sb: string;
begin
  if MMU is TBankedMMUUnit then begin
    B := TBankedMMUUnit(MMU).getBlock(block, False);
    if (B <> nil) then begin
      size := SizeOf(BlockData) div 32;
      addr := block shl 12;
      base := 0;
      for r := 1 to size do begin
        sb := IntToHex(addr, 8) + ':';
        for i := 0 to 31 do begin
          sb := sb + ' ' + IntToHex(b.Data[base], 2);
          Inc(addr);
          Inc(Base);
        end;
        mTools.Lines.Add(sb);
      end;
    end;
  end
  else begin
    if block > $F then begin
      Exit;
    end;
    size := SizeOf(BlockData) div 32;
    addr := block shl 12;
    for r := 1 to size do begin
      sb := IntToHex(addr, 8) + ':';
      for i := 0 to 31 do begin
        sb := sb + ' ' + IntToHex(MMU.readMemory(addr), 2);
        Inc(addr);
      end;
      mTools.Lines.Add(sb);
    end;
  end;
end;

function TfmDevice.breakpoint(): boolean;
begin
  Result := True;
end;

end.
