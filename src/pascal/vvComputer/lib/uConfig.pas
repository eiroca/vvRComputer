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

{$mode objfpc}{$H+}
{$INLINE ON}

interface

uses
  Classes, SysUtils, IniFiles, Contnrs;

type
  TROMConfig = record
    Bank: integer;
    FileName: string;
  end;

  { TComputerConfig }

  TComputerConfig = class
  private
    FConfigFile: string;
    FSection: string;
    FName: string;
    FMMU: string;
    FCPU: string;
    FVDU: string;
    FSDU: string;
    FEnableCPM: boolean;
    FEnableDCE: boolean;
    FEnableThrottle: boolean;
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
    property Section: string read FSection write FSection;
    property Name: string read FName write FName;
    property MMU: string read FMMU write FMMU;
    property CPU: string read FCPU write FCPU;
    property VDU: string read FVDU write FVDU;
    property SDU: string read FSDU write FSDU;
    property EnableCPM: boolean read FEnableCPM write FEnableCPM;
    property EnableDCE: boolean read FEnableDCE write FEnableDCE;
    property EnableThrottle: boolean read FEnableThrottle write FEnableThrottle;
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
  public
    constructor Create;
    function GetConfig(index: integer): TComputerConfig;
    property Run: string read FRun write FRun;
    property Config[index: integer]: TComputerConfig read GetConfig; default;
  end;

function FindEmulatorIni: string;
function LoadComputerConfigList(const aFileName: string; out aError: string): TComputerConfigList;

implementation

const
  EMULATOR_INI_NAME = 'emulator.ini';

function FindEmulatorIni: string;
var
  exeDir, candidate: string;
begin
  Result := '';
  exeDir := IncludeTrailingPathDelimiter(ExpandFileName(ExtractFileDir(ParamStr(0))));
  candidate := exeDir + EMULATOR_INI_NAME;
  if FileExists(candidate) then begin
    Result := candidate;
    Exit;
  end;
  candidate := exeDir + 'config' + PathDelim + EMULATOR_INI_NAME;
  if FileExists(candidate) then begin
    Result := candidate;
    Exit;
  end;
  candidate := ExpandFileName('config' + PathDelim + EMULATOR_INI_NAME);
  if FileExists(candidate) then begin
    Result := candidate;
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

function ReadBoolValue(Ini: TCustomIniFile; const aSection, aIdent: string; const aDefault: boolean): boolean;
var
  s: string;
begin
  s := LowerCase(Trim(Ini.ReadString(aSection, aIdent, '')));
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

function LoadComputerConfigList(const aFileName: string; out aError: string): TComputerConfigList;
var
  Ini: TIniFile;
  sectionList: TStringList;
  i, romCount: integer;
  section: string;
  cfg: TComputerConfig;
begin
  aError := '';
  Result := TComputerConfigList.Create;
  if (Trim(aFileName) = '') or not FileExists(aFileName) then begin
    aError := 'emulator.ini not found';
    Exit;
  end;
  try
    Result.Run := ReadGlobalIniValue(aFileName, 'Run');
  except
    on E: Exception do begin
      aError := aError + 'Unable to read ' + aFileName + ': ' + E.Message + LineEnding;
    end;
  end;
  Ini := nil;
  sectionList := TStringList.Create;
  try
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
          cfg.Section := section;
          cfg.Name := Trim(Ini.ReadString(section, 'Name', section));
          if (cfg.Name = '') then begin
            cfg.Name := section;
          end;
          cfg.MMU := Trim(Ini.ReadString(section, 'MMU', 'Generic'));
          cfg.CPU := Trim(Ini.ReadString(section, 'CPU', ''));
          cfg.VDU := Trim(Ini.ReadString(section, 'VDU', 'Generic'));
          cfg.SDU := Trim(Ini.ReadString(section, 'SDU', Ini.ReadString(section, 'SPU', 'Generic')));
          cfg.EnableCPM := ReadBoolValue(Ini, section, 'CPM', True);
          cfg.EnableDCE := ReadBoolValue(Ini, section, 'DCE', True);
          cfg.EnableThrottle := ReadBoolValue(Ini, section, 'Throttle', False);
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
            cfg.ROMDir := 'ROM';
          end;
          if (cfg.CPU = '') then begin
            aError := aError + 'Section [' + section + '] has no CPU.' + LineEnding;
            cfg.Free;
          end
          else begin
            Result.Add(cfg);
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

{ TComputerConfig }

constructor TComputerConfig.Create;
begin
  inherited Create;
  FMMU := 'Generic';
  FVDU := 'Generic';
  FSDU := 'Generic';
  FEnableCPM := True;
  FEnableDCE := True;
  FEnableThrottle := False;
  FAutoStart := 'autostart.prg';
  FHasROMDir := True;
  FROMDir := 'ROM';
  FSDDir := 'SD';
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
end;

function TComputerConfigList.GetConfig(index: integer): TComputerConfig;
begin
  Result := TComputerConfig(Items[index]);
end;

end.
