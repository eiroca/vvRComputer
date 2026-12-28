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
unit uConfig;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  Classes, SysUtils, IniFiles, Contnrs,
  uLog;

type
  TROMConfig = record
    Bank: integer;
    FileName: string;
  end;

  { TComputerConfig }

  TComputerConfig = class
  private
    FConfigFile: string;
    FConfigRoot: string;
    FSection: string;
    FName: string;
    FMMU: string;
    FCPU: string;
    FSpeedMHz: double;
    FResetAddress: word;
    FConsoleMode: boolean;
    FVDU: string;
    FSDU: string;
    FEnableCPM: boolean;
    FEnableDCE: boolean;
    FEnableFPU: boolean;
    FVideoMode: string;
    FAutoStart: string;
    FHasROMDir: boolean;
    FROMDir: string;
    FSDDir: string;
    FROMS: array of TROMConfig;
    function GetROMCount: integer;
    function GetROM(index: integer): TROMConfig;
  public
    constructor Create;
    procedure AddROM(const aBank: integer; const aFileName: string);
    property ConfigFile: string read FConfigFile write FConfigFile;
    property ConfigRoot: string read FConfigRoot write FConfigRoot;
    property Section: string read FSection write FSection;
    property Name: string read FName write FName;
    property MMU: string read FMMU write FMMU;
    property CPU: string read FCPU write FCPU;
    property SpeedMHz: double read FSpeedMHz write FSpeedMHz;
    property ResetAddress: word read FResetAddress write FResetAddress;
    property ConsoleMode: boolean read FConsoleMode write FConsoleMode;
    property VDU: string read FVDU write FVDU;
    property SDU: string read FSDU write FSDU;
    property EnableCPM: boolean read FEnableCPM write FEnableCPM;
    property EnableDCE: boolean read FEnableDCE write FEnableDCE;
    property EnableFPU: boolean read FEnableFPU write FEnableFPU;
    property VideoMode: string read FVideoMode write FVideoMode;
    property AutoStart: string read FAutoStart write FAutoStart;
    property HasROMDir: boolean read FHasROMDir write FHasROMDir;
    property ROMDir: string read FROMDir write FROMDir;
    property SDDir: string read FSDDir write FSDDir;
    property ROMCount: integer read GetROMCount;
    property ROM[index: integer]: TROMConfig read GetROM; default;
  end;

  { TComputerConfigList }

  TComputerConfigList = class(TObjectList)
  private
    FRun: string;
    FEnableThrottle: boolean;
  public
    constructor Create;
    function GetConfig(index: integer): TComputerConfig;
    property Run: string read FRun write FRun;
    property EnableThrottle: boolean read FEnableThrottle write FEnableThrottle;
    property Config[index: integer]: TComputerConfig read GetConfig; default;
  end;

function GetUserConfigDir: string;
procedure EnsureMachineDirs(const aConfigDir: string);
function GetConfigSearchDirs(const aConfig: TComputerConfig): TStringList;
function GetDefaultConfigSearchDirs: TStringList;
function FindFileInDirs(const aFileName: string; const aDirs: TStrings): string;
function FindDirInDirs(const aDirName: string; const aDirs: TStrings): string;
function ResolveConfigPath(const aConfig: TComputerConfig; const aPath: string; const aDirectory: boolean): string;
function FindEmulatorIni: string;
function LoadComputerConfigList(const aFileName: string; out aError: string): TComputerConfigList;

implementation

const
  EMULATOR_INI_NAME = 'emulator.ini';
  CONFIG_INI_NAME = 'config.ini';

function GetUserConfigDir: string;
begin
  Result := IncludeTrailingPathDelimiter(GetUserDir) + '.config' + PathDelim + 'vvComputer' + PathDelim;
end;

procedure EnsureMachineDirs(const aConfigDir: string);
const
  MACHINE_DIRS: array[0..3] of string = ('ROMs', 'Disks', 'Tapes', 'Progs');
  PLACEHOLDER_NAME = '.gitkeep';
var
  i: integer;
  dirPath, placeholder: string;
  fs: TFileStream;
begin
  if (Trim(aConfigDir) = '') then begin
    Exit;
  end;
  for i := low(MACHINE_DIRS) to high(MACHINE_DIRS) do begin
    dirPath := IncludeTrailingPathDelimiter(aConfigDir) + MACHINE_DIRS[i];
    if DirectoryExists(dirPath) then begin
      Continue;
    end;
    if not ForceDirectories(dirPath) then begin
      Continue;
    end;
    placeholder := IncludeTrailingPathDelimiter(dirPath) + PLACEHOLDER_NAME;
    try
      fs := TFileStream.Create(placeholder, fmCreate);
      fs.Free;
    except
      // A placeholder failure must not prevent loading the configuration.
    end;
  end;
end;

function GetConfigSearchDirs(const aConfig: TComputerConfig): TStringList;
var
  rootDir: string;
begin
  Result := TStringList.Create;
  rootDir := Trim(aConfig.ConfigRoot);
  if (rootDir = '') then begin
    rootDir := ExtractFileDir(aConfig.ConfigFile);
  end;
  if (rootDir <> '') then begin
    Result.Add(IncludeTrailingPathDelimiter(rootDir));
  end;
  if (aConfig.ConfigFile <> '') then begin
    Result.Add(IncludeTrailingPathDelimiter(ExtractFileDir(aConfig.ConfigFile)));
  end;
  Result.Add(IncludeTrailingPathDelimiter(ExtractFileDir(ParamStr(0))));
  Result.Add(IncludeTrailingPathDelimiter(GetCurrentDir));
  Result.Add(GetUserConfigDir);
end;

function GetDefaultConfigSearchDirs: TStringList;
var
  cwd, exeDir: string;
begin
  Result := TStringList.Create;
  cwd := IncludeTrailingPathDelimiter(GetCurrentDir);
  exeDir := IncludeTrailingPathDelimiter(ExtractFileDir(ParamStr(0)));
  Result.Add(cwd + 'config' + PathDelim);
  Result.Add(exeDir + 'config' + PathDelim);
  Result.Add(cwd);
  Result.Add(exeDir);
  Result.Add(GetUserConfigDir);
end;

function FindFileInDirs(const aFileName: string; const aDirs: TStrings): string;
var
  i: integer;
  candidate: string;
begin
  Result := '';
  if (Trim(aFileName) = '') then begin
    Exit;
  end;
  for i := 0 to aDirs.Count - 1 do begin
    if (Trim(aDirs[i]) = '') then begin
      Continue;
    end;
    candidate := IncludeTrailingPathDelimiter(aDirs[i]) + aFileName;
    if FileExists(candidate) then begin
      Result := ExpandFileName(candidate);
      Exit;
    end;
  end;
end;

function FindDirInDirs(const aDirName: string; const aDirs: TStrings): string;
var
  i: integer;
  candidate: string;
begin
  Result := '';
  if (Trim(aDirName) = '') then begin
    Exit;
  end;
  for i := 0 to aDirs.Count - 1 do begin
    if (Trim(aDirs[i]) = '') then begin
      Continue;
    end;
    candidate := IncludeTrailingPathDelimiter(aDirs[i]) + aDirName;
    if DirectoryExists(candidate) then begin
      Result := ExpandFileName(candidate);
      Exit;
    end;
  end;
end;

function ResolveConfigPath(const aConfig: TComputerConfig; const aPath: string; const aDirectory: boolean): string;
var
  searchDirs: TStringList;
begin
  Result := '';
  if (aPath = '') then begin
    Exit;
  end;
  if (aPath[1] = PathDelim) or ((Length(aPath) > 1) and (aPath[2] = ':')) then begin
    Result := aPath;
    Exit;
  end;
  searchDirs := GetConfigSearchDirs(aConfig);
  try
    if aDirectory then begin
      Result := FindDirInDirs(aPath, searchDirs);
    end
    else begin
      Result := FindFileInDirs(aPath, searchDirs);
    end;
    if (Result = '') and (searchDirs.Count > 0) then begin
      Result := searchDirs[0] + aPath;
    end;
  finally
    searchDirs.Free;
  end;
end;

function FindEmulatorIni: string;
var
  exeDir, candidate: string;
begin
  Result := '';
  exeDir := IncludeTrailingPathDelimiter(ExpandFileName(ExtractFileDir(ParamStr(0))));
  candidate := exeDir + EMULATOR_INI_NAME;
  if FileExists(candidate) then begin
    Result := ExpandFileName(candidate);
    LogInfo('configuration file: ' + Result);
    Exit;
  end;
  candidate := ExpandFileName('config' + PathDelim + EMULATOR_INI_NAME);
  if FileExists(candidate) then begin
    Result := candidate;
    LogInfo('configuration file: ' + Result);
    Exit;
  end;
  candidate := exeDir + 'config' + PathDelim + EMULATOR_INI_NAME;
  if FileExists(candidate) then begin
    Result := ExpandFileName(candidate);
    LogInfo('configuration file: ' + Result);
    Exit;
  end;
  candidate := GetUserConfigDir + EMULATOR_INI_NAME;
  if FileExists(candidate) then begin
    Result := ExpandFileName(candidate);
    LogInfo('configuration file: ' + Result);
  end
  else begin
    LogInfo('configuration file not found');
  end;
end;

function ParseSpeedValue(const aValue: string): double;
var
  s: string;
  fs: TFormatSettings;
begin
  Result := 1.0;
  s := Trim(aValue);
  if (s = '') then begin
    Exit;
  end;
  s := StringReplace(s, ',', '.', [rfReplaceAll]);
  fs := DefaultFormatSettings;
  fs.DecimalSeparator := '.';
  Result := StrToFloatDef(s, 1.0, fs);
  if (Result <= 0) then begin
    Result := 1.0;
  end;
end;

function ParseHexValue(const aValue: string): integer;
var
  s: string;
begin
  Result := -1;
  s := Trim(aValue);
  if (s = '') then begin
    Exit;
  end;
  if (s[1] = '$') then begin
    Delete(s, 1, 1);
  end
  else if (Length(s) > 2) and (s[1] = '0') and (LowerCase(s[2]) = 'x') then begin
    Delete(s, 1, 2);
  end;
  if (s = '') then begin
    Exit;
  end;
  Result := StrToIntDef('$' + s, -1);
end;

function ParseBoolValue(const aValue: string; const aDefault: boolean): boolean;
var
  s: string;
begin
  s := LowerCase(Trim(aValue));
  if (s = '') then begin
    Result := aDefault;
  end
  else if (s = '1') or (s = 'true') or (s = 'yes') or (s = 'on') or (s = 'si') then begin
    Result := True;
  end
  else if (s = '0') or (s = 'false') or (s = 'no') or (s = 'off') then begin
    Result := False;
  end
  else begin
    Result := aDefault;
  end;
end;

function ReadBoolValue(Ini: TCustomIniFile; const aSection, aIdent: string; const aDefault: boolean): boolean;
begin
  Result := ParseBoolValue(Ini.ReadString(aSection, aIdent, ''), aDefault);
end;

function ReadGlobalIniValue(const aFileName, aIdent: string): string;
var
  Lines: TStringList;
  i, sep: integer;
  line, key, Value: string;
begin
  Result := '';
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(aFileName);
    for i := 0 to Lines.Count - 1 do begin
      line := Trim(Lines[i]);
      if (line = '') or (line[1] = ';') or (line[1] = '#') then begin
        Continue;
      end;
      if (line[1] = '[') then begin
        Break;
      end;
      sep := Pos('=', line);
      if (sep = 0) then begin
        Continue;
      end;
      key := Trim(Copy(line, 1, sep - 1));
      if SameText(key, aIdent) then begin
        Value := Trim(Copy(line, sep + 1, MaxInt));
        if (Length(Value) > 1) and ((Value[1] = '"') or (Value[1] = '''')) and (Value[Length(Value)] = Value[1]) then begin
          Value := Copy(Value, 2, Length(Value) - 2);
        end;
        Result := Value;
      end;
    end;
  finally
    Lines.Free;
  end;
end;

function ParseROMEntries(Ini: TCustomIniFile; const aSection: string; aConfig: TComputerConfig): integer;
var
  i, Count, bank: integer;
  key, fileName: string;
begin
  Result := 0;
  if (Ini.ValueExists(aSection, 'ROM')) then begin
    fileName := Trim(Ini.ReadString(aSection, 'ROM', ''));
    if (fileName <> '') then begin
      bank := -1;
      if (Ini.ValueExists(aSection, 'ROMBank')) then begin
        bank := ParseHexValue(Ini.ReadString(aSection, 'ROMBank', ''));
      end;
      aConfig.AddROM(bank, fileName);
      Inc(Result);
    end;
  end;
  Count := -1;
  if (Ini.ValueExists(aSection, 'ROMCount')) then begin
    Count := StrToIntDef(Trim(Ini.ReadString(aSection, 'ROMCount', '0')), -1);
  end;
  i := 0;
  while (Count < 0) or (i < Count) do begin
    key := 'ROM' + IntToStr(i);
    if not Ini.ValueExists(aSection, key) then begin
      if (Count < 0) then begin
        Break;
      end;
      Inc(i);
      Continue;
    end;
    fileName := Trim(Ini.ReadString(aSection, key, ''));
    if (fileName <> '') then begin
      bank := -1;
      key := 'ROM' + IntToStr(i) + 'Bank';
      if (Ini.ValueExists(aSection, key)) then begin
        bank := ParseHexValue(Ini.ReadString(aSection, key, ''));
      end;
      aConfig.AddROM(bank, fileName);
      Inc(Result);
    end;
    Inc(i);
  end;
end;

procedure LoadSectionsFromFile(const aFileName, aRootDir: string; aList: TComputerConfigList; var aError: string);
var
  Ini: TIniFile;
  sectionList: TStringList;
  i, romCount, resetAddress: integer;
  section: string;
  cfg: TComputerConfig;
begin
  Ini := nil;
  sectionList := TStringList.Create;
  try
    EnsureMachineDirs(ExtractFileDir(ExpandFileName(aFileName)));
    try
      Ini := TIniFile.Create(aFileName);
      Ini.ReadSections(sectionList);
      for i := 0 to sectionList.Count - 1 do begin
        section := sectionList[i];
        if not Ini.ValueExists(section, 'CPU') then begin
          Continue;
        end;
        cfg := TComputerConfig.Create;
        try
          cfg.ConfigFile := ExpandFileName(aFileName);
          cfg.ConfigRoot := ExpandFileName(aRootDir);
          LogInfo('machine config file: ' + cfg.ConfigFile + ' root: ' + cfg.ConfigRoot);
          cfg.Section := section;
          cfg.Name := Trim(Ini.ReadString(section, 'Name', section));
          if (cfg.Name = '') then begin
            cfg.Name := section;
          end;
          cfg.MMU := Trim(Ini.ReadString(section, 'MMU', 'Generic'));
          cfg.CPU := Trim(Ini.ReadString(section, 'CPU', ''));
          cfg.SpeedMHz := ParseSpeedValue(Ini.ReadString(section, 'Speed', ''));
          resetAddress := ParseHexValue(Ini.ReadString(section, 'ResetAddress', ''));
          if (resetAddress >= 0) then begin
            cfg.ResetAddress := word(resetAddress and $FFFF);
          end;
          if Ini.ValueExists(section, 'Console Mode') then begin
            cfg.ConsoleMode := ParseBoolValue(Ini.ReadString(section, 'Console Mode', ''), False);
          end
          else begin
            cfg.ConsoleMode := ParseBoolValue(Ini.ReadString(section, 'ConsoleMode', ''), False);
          end;
          cfg.VDU := Trim(Ini.ReadString(section, 'VDU', 'Generic'));
          cfg.SDU := Trim(Ini.ReadString(section, 'SDU', Ini.ReadString(section, 'SPU', 'Generic')));
          cfg.EnableCPM := ReadBoolValue(Ini, section, 'CPM_emulation', True);
          cfg.EnableDCE := ReadBoolValue(Ini, section, 'DCE', True);
          cfg.EnableFPU := ReadBoolValue(Ini, section, 'FPU', True);
          cfg.VideoMode := LowerCase(Trim(Ini.ReadString(section, 'video_mode', 'graphic')));
          if (cfg.VideoMode = '') then begin
            cfg.VideoMode := 'graphic';
          end;
          if Ini.ValueExists(section, 'AutoStart') then begin
            cfg.AutoStart := Trim(Ini.ReadString(section, 'AutoStart', ''));
          end;
          cfg.HasROMDir := Ini.ValueExists(section, 'ROMDir');
          if (cfg.HasROMDir) then begin
            cfg.ROMDir := Trim(Ini.ReadString(section, 'ROMDir', ''));
          end;
          if Ini.ValueExists(section, 'SDDir') then begin
            cfg.SDDir := Trim(Ini.ReadString(section, 'SDDir', ''));
          end
          else if Ini.ValueExists(section, 'SDPath') then begin
            cfg.SDDir := Trim(Ini.ReadString(section, 'SDPath', ''));
          end;
          romCount := ParseROMEntries(Ini, section, cfg);
          if (not cfg.HasROMDir) and (romCount = 0) then begin
            cfg.HasROMDir := True;
            cfg.ROMDir := 'ROMs';
          end;
          if (cfg.CPU = '') then begin
            aError := aError + 'Section [' + section + '] has no CPU.' + LineEnding;
            cfg.Free;
          end
          else begin
            aList.Add(cfg);
          end;
        except
          on E: Exception do begin
            aError := aError + 'Section [' + section + ']: ' + E.Message + LineEnding;
            cfg.Free;
          end;
        end;
      end;
    except
      on E: Exception do begin
        aError := aError + 'Unable to read ' + aFileName + ': ' + E.Message + LineEnding;
      end;
    end;
  finally
    Ini.Free;
    sectionList.Free;
  end;
end;

function FindMachineConfigFiles(const aDir: string): TStringList;
var
  sr: TSearchRec;
  candidate: string;
begin
  Result := TStringList.Create;
  try
    if FindFirst(IncludeTrailingPathDelimiter(aDir) + '*', faDirectory, sr) = 0 then begin
      try
        repeat
          if ((sr.Attr and faDirectory) = 0) or (sr.Name = '.') or (sr.Name = '..') then begin
            Continue;
          end;
          candidate := IncludeTrailingPathDelimiter(aDir) + sr.Name + PathDelim + CONFIG_INI_NAME;
          if FileExists(candidate) then begin
            Result.Add(candidate);
          end;
        until FindNext(sr) <> 0;
      finally
        FindClose(sr);
      end;
    end;
    Result.Sort;
  except
    Result.Free;
    raise;
  end;
end;

function LoadComputerConfigList(const aFileName: string; out aError: string): TComputerConfigList;
var
  rootDir: string;
  configFiles: TStringList;
  i: integer;
begin
  aError := '';
  Result := TComputerConfigList.Create;
  LogInfo('load config: ' + aFileName);
  if (Trim(aFileName) = '') or not FileExists(aFileName) then begin
    LogInfo('config file not found: ' + aFileName);
    aError := 'emulator.ini not found';
    Exit;
  end;
  rootDir := ExtractFileDir(ExpandFileName(aFileName));
  LogInfo('config root: ' + rootDir);
  try
    Result.Run := ReadGlobalIniValue(aFileName, 'Run');
    Result.EnableThrottle := ParseBoolValue(ReadGlobalIniValue(aFileName, 'Throttle'), False);
  except
    on E: Exception do begin
      aError := aError + 'Unable to read ' + aFileName + ': ' + E.Message + LineEnding;
    end;
  end;
  // Each machine is stored in a subfolder containing a config.ini file.
  configFiles := nil;
  try
    try
      configFiles := FindMachineConfigFiles(rootDir);
      for i := 0 to configFiles.Count - 1 do begin
        LoadSectionsFromFile(configFiles[i], rootDir, Result, aError);
      end;
    except
      on E: Exception do begin
        aError := aError + 'Unable to scan ' + rootDir + ': ' + E.Message + LineEnding;
      end;
    end;
  finally
    configFiles.Free;
  end;
end;

{ TComputerConfig }

constructor TComputerConfig.Create;
begin
  inherited Create;
  FMMU := 'Generic';
  FVDU := 'Generic';
  FSDU := 'Generic';
  FSpeedMHz := 1.0;
  FResetAddress := $0000;
  FConsoleMode := False;
  FEnableCPM := True;
  FEnableDCE := True;
  FEnableFPU := True;
  FVideoMode := 'graphic';
  FAutoStart := 'autostart.prg';
  FHasROMDir := True;
  FROMDir := 'ROMs';
  FSDDir := 'Disks';
end;

procedure TComputerConfig.AddROM(const aBank: integer; const aFileName: string);
begin
  SetLength(FROMS, Length(FROMS) + 1);
  FROMS[High(FROMS)].Bank := aBank;
  FROMS[High(FROMS)].FileName := aFileName;
end;

function TComputerConfig.GetROMCount: integer;
begin
  Result := Length(FROMS);
end;

function TComputerConfig.GetROM(index: integer): TROMConfig;
begin
  Result := FROMS[index];
end;

{ TComputerConfigList }

constructor TComputerConfigList.Create;
begin
  inherited Create(True);
  FEnableThrottle := False;
end;

function TComputerConfigList.GetConfig(index: integer): TComputerConfig;
begin
  Result := TComputerConfig(Items[index]);
end;

end.
