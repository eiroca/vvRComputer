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
unit TestConfig;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  uConfig, uDevice, uDeviceMMU, uDeviceCPU, uDeviceVDU, uDeviceSDU;

type
  TTestConfig = class(TTestCase)
  private
    fFiles: TStringList;
    fDirs: TStringList;
    function TempFile(const suffix: string): string;
    function TempDir(const suffix: string): string;
    function TempSubDir(const aParent, aName: string): string;
    procedure WriteText(const fileName, content: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestLoadConfig;
    procedure TestLoadConfigFolders;
    procedure TestMissingConfig;
    procedure TestCPUModelNames;
    procedure TestOptionalDevices;
  end;

implementation

procedure RemoveTree(const aDir: string);
var
  sr: TSearchRec;
  path: string;
begin
  if FindFirst(IncludeTrailingPathDelimiter(aDir) + '*', faAnyFile, sr) = 0 then begin
    try
      repeat
        if (sr.Name = '.') or (sr.Name = '..') then begin
          Continue;
        end;
        path := IncludeTrailingPathDelimiter(aDir) + sr.Name;
        if ((sr.Attr and faDirectory) <> 0) then begin
          RemoveTree(path);
        end
        else begin
          DeleteFile(path);
        end;
      until FindNext(sr) <> 0;
    finally
      FindClose(sr);
    end;
  end;
  RemoveDir(aDir);
end;

procedure TTestConfig.SetUp;
begin
  inherited;
  fFiles := TStringList.Create;
  fDirs := TStringList.Create;
end;

procedure TTestConfig.TearDown;
var
  i: integer;
begin
  for i := 0 to fFiles.Count - 1 do begin
    DeleteFile(fFiles[i]);
  end;
  for i := fDirs.Count - 1 downto 0 do begin
    RemoveTree(fDirs[i]);
  end;
  FreeAndNil(fFiles);
  FreeAndNil(fDirs);
  inherited;
end;

function TTestConfig.TempFile(const suffix: string): string;
begin
  Result := IncludeTrailingPathDelimiter(GetTempDir) + 'vvr_cfg_' + IntToStr(GetProcessID) + '_' + IntToStr(fFiles.Count) + suffix;
  fFiles.Add(Result);
  DeleteFile(Result);
end;

function TTestConfig.TempDir(const suffix: string): string;
begin
  Result := IncludeTrailingPathDelimiter(GetTempDir) + 'vvr_dir_' + IntToStr(GetProcessID) + '_' + IntToStr(fDirs.Count) + suffix;
  fDirs.Add(Result);
  RemoveTree(Result);
  if not CreateDir(Result) then begin
    raise Exception.Create('Unable to create temp dir: ' + Result);
  end;
end;

function TTestConfig.TempSubDir(const aParent, aName: string): string;
begin
  Result := IncludeTrailingPathDelimiter(aParent) + aName;
  fDirs.Add(Result);
  if not CreateDir(Result) then begin
    raise Exception.Create('Unable to create temp dir: ' + Result);
  end;
end;

procedure TTestConfig.WriteText(const fileName, content: string);
var
  sl: TStringList;
begin
  sl := TStringList.Create;
  try
    sl.Text := content;
    sl.SaveToFile(fileName);
  finally
    sl.Free;
  end;
end;

procedure TTestConfig.TestLoadConfig;
var
  rootDir, emulatorFile, machineDir, fileName, err: string;
  list: TComputerConfigList;
  cfg: TComputerConfig;
begin
  rootDir := TempDir('.cfg');
  emulatorFile := IncludeTrailingPathDelimiter(rootDir) + 'emulator.ini';
  fFiles.Add(emulatorFile);
  WriteText(emulatorFile,
    'Run = MachineA' + LineEnding + //-
    'Throttle = 1' + LineEnding + //-
    '; global comment' + LineEnding);
  machineDir := TempSubDir(rootDir, 'MachineA');
  fileName := IncludeTrailingPathDelimiter(machineDir) + 'config.ini';
  fFiles.Add(fileName);
  WriteText(fileName,
    '[MachineA]' + LineEnding + //-
    'Name=Machine A' + LineEnding + //-
    'MMU=Banked' + LineEnding + //-
    'CPU=8080' + LineEnding + //-
    'Speed=2.5' + LineEnding + //-
    'ResetAddress=$C000' + LineEnding + //-
    'Console Mode=1' + LineEnding + //-
    'VDU=None' + LineEnding + //-
    'SDU=Generic' + LineEnding + //-
    'CPM_emulation=0' + LineEnding + //-
    'DCE=0' + LineEnding + //-
    'FPU=0' + LineEnding + //-
    'video_mode=test' + LineEnding + //-
    'AutoStart=start.prg' + LineEnding + //-
    'ROMDir=roms' + LineEnding);
  machineDir := TempSubDir(rootDir, 'MachineB');
  fileName := IncludeTrailingPathDelimiter(machineDir) + 'config.ini';
  fFiles.Add(fileName);
  WriteText(fileName,
    '[MachineB]' + LineEnding + //-
    'CPU=6502' + LineEnding + //-
    'ROM=bank_0004.bin' + LineEnding + //-
    'ROM0=bank_0001.bin' + LineEnding + //-
    'ROM0Bank=0001' + LineEnding + //-
    'ROM1=other.bin' + LineEnding + //-
    'ROM1Bank=$0002' + LineEnding);
  list := LoadComputerConfigList(emulatorFile, err);
  try
    AssertEquals('config error', '', err);
    AssertEquals('computer count', 2, list.Count);
    AssertEquals('run setting', 'MachineA', list.Run);
    AssertTrue('throttle global', list.EnableThrottle);
    cfg := list[0];
    AssertEquals('section', 'MachineA', cfg.Section);
    AssertEquals('name', 'Machine A', cfg.Name);
    AssertEquals('mmu', 'Banked', cfg.MMU);
    AssertEquals('cpu', '8080', cfg.CPU);
    AssertEquals('speed', 2.5, cfg.SpeedMHz, 0.0001);
    AssertEquals('reset address', $C000, cfg.ResetAddress);
    AssertTrue('console mode', cfg.ConsoleMode);
    AssertEquals('vdu', 'None', cfg.VDU);
    AssertEquals('sdu', 'Generic', cfg.SDU);
    AssertFalse('cpm', cfg.EnableCPM);
    AssertFalse('dce', cfg.EnableDCE);
    AssertFalse('fpu', cfg.EnableFPU);
    AssertEquals('video mode', 'test', cfg.VideoMode);
    AssertEquals('auto start', 'start.prg', cfg.AutoStart);
    AssertTrue('has rom dir', cfg.HasROMDir);
    AssertEquals('rom dir', 'roms', cfg.ROMDir);
    AssertEquals('rom count', 0, cfg.ROMCount);
    cfg := list[1];
    AssertEquals('section b', 'MachineB', cfg.Section);
    AssertEquals('name default', 'MachineB', cfg.Name);
    AssertEquals('mmu default', 'Generic', cfg.MMU);
    AssertEquals('cpu b', '6502', cfg.CPU);
    AssertEquals('speed default', 1.0, cfg.SpeedMHz, 0.0001);
    AssertEquals('reset address default', 0, cfg.ResetAddress);
    AssertFalse('console mode default', cfg.ConsoleMode);
    AssertTrue('cpm default', cfg.EnableCPM);
    AssertTrue('dce default', cfg.EnableDCE);
    AssertTrue('fpu default', cfg.EnableFPU);
    AssertEquals('video mode default', 'graphic', cfg.VideoMode);
    AssertEquals('auto start default', 'autostart.prg', cfg.AutoStart);
    AssertFalse('explicit roms no dir', cfg.HasROMDir);
    AssertEquals('rom count b', 3, cfg.ROMCount);
    AssertEquals('rom file 0', 'bank_0004.bin', cfg[0].FileName);
    AssertEquals('rom bank 0 inferred', -1, cfg[0].Bank);
    AssertEquals('rom file 1', 'bank_0001.bin', cfg[1].FileName);
    AssertEquals('rom bank 1', 1, cfg[1].Bank);
    AssertEquals('rom file 2', 'other.bin', cfg[2].FileName);
    AssertEquals('rom bank 2', 2, cfg[2].Bank);
  finally
    list.Free;
  end;
end;

procedure TTestConfig.TestLoadConfigFolders;
var
  rootDir, emulatorFile, machineDir, fileName, err: string;
  list: TComputerConfigList;
  cfg: TComputerConfig;
begin
  rootDir := TempDir('.cfg');
  emulatorFile := IncludeTrailingPathDelimiter(rootDir) + 'emulator.ini';
  fFiles.Add(emulatorFile);
  WriteText(emulatorFile,
    'Run = DAI' + LineEnding + //-
    'Throttle = 1' + LineEnding + //-
    '[InlineIgnored]' + LineEnding + //-
    'CPU = 8080' + LineEnding);
  // Folder without config.ini must be ignored.
  TempSubDir(rootDir, 'Empty');
  machineDir := TempSubDir(rootDir, 'DAI');
  fileName := IncludeTrailingPathDelimiter(machineDir) + 'config.ini';
  fFiles.Add(fileName);
  WriteText(fileName,
    '[DAI]' + LineEnding + //-
    'Name = DAI Personal Computer' + LineEnding + //-
    'MMU = DAI' + LineEnding + //-
    'CPU = 8080' + LineEnding + //-
    'Speed = 2' + LineEnding + //-
    'ResetAddress = $C000' + LineEnding + //-
    'ConsoleMode = 1' + LineEnding + //-
    'VDU = DAI' + LineEnding + //-
    'SDU = DAI' + LineEnding + //-
    'ROMDir = DAI' + LineEnding);
  machineDir := TempSubDir(rootDir, 'MachineB');
  fileName := IncludeTrailingPathDelimiter(machineDir) + 'config.ini';
  fFiles.Add(fileName);
  WriteText(fileName,
    '[MachineB]' + LineEnding + //-
    'CPU = 6502' + LineEnding);
  list := LoadComputerConfigList(emulatorFile, err);
  try
    AssertEquals('folder config error', '', err);
    AssertEquals('folder computer count', 2, list.Count);
    AssertEquals('folder run setting', 'DAI', list.Run);
    AssertTrue('folder throttle global', list.EnableThrottle);
    cfg := list[0];
    AssertEquals('folder DAI section', 'DAI', cfg.Section);
    AssertEquals('folder DAI name', 'DAI Personal Computer', cfg.Name);
    AssertEquals('folder DAI cpu', '8080', cfg.CPU);
    AssertEquals('folder DAI speed', 2.0, cfg.SpeedMHz, 0.0001);
    AssertEquals('folder DAI reset address', $C000, cfg.ResetAddress);
    AssertTrue('folder DAI console mode alias', cfg.ConsoleMode);
    AssertEquals('folder DAI file', ExpandFileName(IncludeTrailingPathDelimiter(rootDir) + 'DAI' + PathDelim + 'config.ini'), cfg.ConfigFile);
    AssertEquals('folder DAI root', ExpandFileName(rootDir), cfg.ConfigRoot);
    cfg := list[1];
    AssertEquals('folder MachineB section', 'MachineB', cfg.Section);
    AssertEquals('folder MachineB name', 'MachineB', cfg.Name);
    AssertEquals('folder MachineB cpu', '6502', cfg.CPU);
  finally
    list.Free;
  end;
end;

procedure TTestConfig.TestMissingConfig;
var
  err: string;
  list: TComputerConfigList;
begin
  list := LoadComputerConfigList(TempFile('.ini'), err);
  try
    AssertEquals('missing config count', 0, list.Count);
    AssertFalse('missing throttle default', list.EnableThrottle);
    AssertTrue('missing config error', err <> '');
  finally
    list.Free;
  end;
end;

procedure TTestConfig.TestCPUModelNames;
var
  model: TCPUModel;
begin
  AssertTrue('8080', TryParseCPUModel('8080', model));
  AssertEquals('8080 model', Ord(cpu8080), Ord(model));
  AssertTrue('8085', TryParseCPUModel('Intel8085', model));
  AssertEquals('8085 model', Ord(cpu8085), Ord(model));
  AssertTrue('8080U', TryParseCPUModel('8080U', model));
  AssertEquals('8080U model', Ord(cpu8080U), Ord(model));
  AssertTrue('8085U', TryParseCPUModel('8085U', model));
  AssertEquals('8085U model', Ord(cpu8085U), Ord(model));
  AssertTrue('6502', TryParseCPUModel('6502', model));
  AssertEquals('6502 model', Ord(cpu6502), Ord(model));
  AssertTrue('6502U', TryParseCPUModel('U6502', model));
  AssertEquals('6502U model', Ord(cpu6502U), Ord(model));
  AssertTrue('R65C02', TryParseCPUModel('R65C02', model));
  AssertEquals('R65C02 model', Ord(cpu65C02Rockwell), Ord(model));
  AssertTrue('W65C02', TryParseCPUModel('W65C02', model));
  AssertEquals('W65C02 model', Ord(cpu65C02), Ord(model));
  AssertFalse('unknown CPU', TryParseCPUModel('Z80', model));
  AssertTrue('mmu generic', IsValidMMUName('Generic'));
  AssertTrue('mmu banked', IsValidMMUName('Banked'));
  AssertFalse('mmu invalid', IsValidMMUName('Unknown'));
  AssertTrue('vdu none', IsValidVDUName('None'));
  AssertFalse('vdu invalid', IsValidVDUName('Unknown'));
  AssertTrue('sdu none', IsValidSDUName('None'));
  AssertFalse('sdu invalid', IsValidSDUName('Unknown'));
end;

procedure TTestConfig.TestOptionalDevices;
var
  mmu: TBankedMMUUnit;
  vdu: TVideoUnit;
  sdu: TSoundUnit;
begin
  mmu := CreateMMUUnit(nil, 'Generic');
  AssertNotNull('mmu generic', mmu);
  mmu.FreeOnTerminate := False;
  mmu.Start;
  try
    AssertEquals('mmu id', Ord(DU_MMU), Ord(mmu.Conf.devID));
    AssertEquals('mmu subtype', Ord(DU_MMU_Banked), Ord(mmu.Conf.devSubType));
    AssertEquals('mmu ramProv', 24, mmu.Conf.p2);
    AssertEquals('mmu romProv', 8, mmu.Conf.p3);
  finally
    mmu.Free;
  end;

  vdu := TVideoUnit.Create(nil);
  vdu.FreeOnTerminate := False;
  vdu.Start;
  try
    AssertEquals('vdu ramReq', 8, vdu.Conf.p1);
    AssertEquals('vdu ramProv', 0, vdu.Conf.p2);
  finally
    vdu.Free;
  end;

  sdu := TSoundUnit.Create(nil);
  sdu.FreeOnTerminate := False;
  sdu.Start;
  try
    AssertEquals('sdu ramReq', 1, sdu.Conf.p1);
    AssertEquals('sdu ramProv', 0, sdu.Conf.p2);
  finally
    sdu.Free;
  end;
end;

initialization
  RegisterTest(TTestConfig);

end.
