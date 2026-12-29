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
unit FMain;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, FAboutGPL, Menus,
  uConfig, uLog, FDevice;

type

  { TfmMain }

  TfmMain = class(TForm)
    MainMenu1: TMainMenu;
    miFile: TMenuItem;
    miNew: TMenuItem;
    miLoadConfig: TMenuItem;
    miSep1: TMenuItem;
    miAbout: TMenuItem;
    miSep2: TMenuItem;
    miExit: TMenuItem;
    procedure FormCloseQuery(Sender: TObject; var CanClose: boolean);
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: word; Shift: TShiftState);
    procedure FormKeyUp(Sender: TObject; var Key: word; Shift: TShiftState);
    procedure miAboutClick(Sender: TObject);
    procedure miExitClick(Sender: TObject);
    procedure miLoadConfigClick(Sender: TObject);
    procedure miComputerClick(Sender: TObject);
    procedure miNewClick(Sender: TObject);
  private
    FDevice: TfmDevice;
    FConfigs: TComputerConfigList;
    FPendingStartConfig: TComputerConfig;
    procedure AsyncStartDevice(Data: PtrInt);
    procedure CreateComputerMenu(const aError: string);
    procedure LoadConfig(const aFileName: string; const aInteractive: boolean);
    procedure OpenDevice(const aConfig: TComputerConfig);
    procedure OpenRunConfig(const aName: string);
  public

  end;

var
  fmMain: TfmMain;

implementation

{$R *.lfm}

procedure LogOpen(const aMsg: string);
begin
  LogInfo(aMsg);
end;

{ TfmMain }

procedure TfmMain.FormCreate(Sender: TObject);
var
  configFile: string;
begin
  configFile := FindEmulatorIni();
  LoadConfig(configFile, False);
  if (FConfigs <> nil) then begin
    OpenRunConfig(FConfigs.Run);
  end;
  LogOpen('main form created');
end;

procedure TfmMain.FormCloseQuery(Sender: TObject; var CanClose: boolean);
begin
  CanClose := True;
  if (FDevice = nil) or not FDevice.ProgramRunning then begin
    Exit;
  end;
  if MessageDlg('Emulated program', 'The emulated program is still running. Stop the CPU and exit?', mtConfirmation, [mbYes, mbNo], 0) <> mrYes then begin
    CanClose := False;
    Exit;
  end;
  FDevice.StopProgram;
end;

procedure TfmMain.FormDestroy(Sender: TObject);
begin
  FPendingStartConfig := nil;
  FreeAndNil(FDevice);
  FreeAndNil(FConfigs);
end;

procedure TfmMain.FormKeyDown(Sender: TObject; var Key: word; Shift: TShiftState);
begin
  if (FDevice <> nil) and FDevice.HandleHostKey(Key, True) then begin
    Key := 0;
  end;
end;

procedure TfmMain.FormKeyUp(Sender: TObject; var Key: word; Shift: TShiftState);
begin
  if (FDevice <> nil) and FDevice.HandleHostKey(Key, False) then begin
    Key := 0;
  end;
end;

procedure TfmMain.LoadConfig(const aFileName: string; const aInteractive: boolean);
var
  err: string;
  configs: TComputerConfigList;
begin
  if (Trim(aFileName) = '') or not FileExists(aFileName) then begin
    configs := TComputerConfigList.Create;
    err := 'emulator.ini not found';
  end
  else begin
    configs := LoadComputerConfigList(aFileName, err);
  end;
  if (err <> '') then begin
    LogError('load config error: ' + Trim(err));
  end;
  if aInteractive and (err <> '') then begin
    MessageDlg('Load Config', Trim(err), mtError, [mbOK], 0);
  end;
  if aInteractive and (configs.Count = 0) and (err <> '') then begin
    configs.Free;
    Exit;
  end;
  FreeAndNil(FConfigs);
  FConfigs := configs;
  LogOpen('loaded configs: ' + IntToStr(FConfigs.Count));
  CreateComputerMenu(err);
  LogOpen('computer menu updated');
end;

procedure TfmMain.miLoadConfigClick(Sender: TObject);
var
  dlg: TOpenDialog;
  initialFile: string;
begin
  dlg := TOpenDialog.Create(Self);
  try
    dlg.Title := 'Load emulator.ini';
    dlg.Filter := 'Emulator configuration (emulator.ini)|emulator.ini|INI files (*.ini)|*.ini|All files (*.*)|*.*';
    dlg.Options := [ofFileMustExist, ofEnableSizing];
    initialFile := FindEmulatorIni();
    if (initialFile <> '') then begin
      dlg.InitialDir := ExtractFileDir(initialFile);
      dlg.FileName := ExtractFileName(initialFile);
    end
    else begin
      dlg.InitialDir := GetCurrentDir;
    end;
    if dlg.Execute then begin
      LoadConfig(dlg.FileName, True);
    end;
  finally
    dlg.Free;
  end;
end;

procedure TfmMain.CreateComputerMenu(const aError: string);
var
  i: integer;
  item: TMenuItem;
  cfg: TComputerConfig;
begin
  miNew.Clear;
  if (FConfigs = nil) or (FConfigs.Count = 0) then begin
    item := TMenuItem.Create(miNew);
    if (aError <> '') then begin
      item.Caption := Trim(StringReplace(aError, LineEnding, ' ', [rfReplaceAll]));
    end
    else begin
      item.Caption := '(no computers configured)';
    end;
    item.Enabled := False;
    miNew.Add(item);
    Exit;
  end;
  for i := 0 to FConfigs.Count - 1 do begin
    cfg := FConfigs[i];
    item := TMenuItem.Create(miNew);
    item.Caption := cfg.Name;
    item.Tag := i;
    item.OnClick := @miComputerClick;
    miNew.Add(item);
  end;
end;

procedure TfmMain.OpenDevice(const aConfig: TComputerConfig);
begin
  LogOpen('opening computer: ' + aConfig.Name);
  if ActiveControl <> nil then begin
    ActiveControl := nil;
  end;
  if FDevice <> nil then begin
    FDevice.ActiveControl := nil;
  end;
  FreeAndNil(FDevice);
  FDevice := TfmDevice.Create(Self);
  LogOpen('device form created');
  FDevice.Parent := Self;
  FDevice.BorderStyle := bsNone;
  FDevice.Align := alClient;
  LogOpen('initializing emulator: ' + aConfig.Name);
  FDevice.InitEmulator(aConfig, (FConfigs <> nil) and FConfigs.EnableThrottle);
  LogOpen('showing device form');
  FDevice.Show;
  FPendingStartConfig := aConfig;
  Application.QueueAsyncCall(@AsyncStartDevice, 0);
  LogOpen('computer opened: ' + aConfig.Name);
end;

procedure TfmMain.AsyncStartDevice(Data: PtrInt);
var
  cfg: TComputerConfig;
begin
  cfg := FPendingStartConfig;
  FPendingStartConfig := nil;
  if (FDevice <> nil) and (cfg <> nil) then begin
    LogOpen('starting computer: ' + cfg.Name);
    FDevice.AutoStart(cfg);
  end;
end;

procedure TfmMain.OpenRunConfig(const aName: string);
var
  i: integer;
  runName: string;
  cfg: TComputerConfig;
begin
  runName := Trim(aName);
  if (runName = '') or (FConfigs = nil) then begin
    Exit;
  end;
  cfg := nil;
  for i := 0 to FConfigs.Count - 1 do begin
    if SameText(Trim(FConfigs[i].Section), runName) then begin
      cfg := FConfigs[i];
      Break;
    end;
  end;
  if (cfg = nil) then begin
    for i := 0 to FConfigs.Count - 1 do begin
      if SameText(Trim(FConfigs[i].Name), runName) then begin
        cfg := FConfigs[i];
        Break;
      end;
    end;
  end;
  if (cfg = nil) then begin
    LogWarning('Run computer not found: ' + runName);
    Exit;
  end;
  OpenDevice(cfg);
end;

procedure TfmMain.miComputerClick(Sender: TObject);
var
  idx: integer;
begin
  if (Sender is TMenuItem) then begin
    idx := TMenuItem(Sender).Tag;
    if (idx >= 0) and (idx < FConfigs.Count) then begin
      OpenDevice(FConfigs[idx]);
    end;
  end;
end;

procedure TfmMain.miNewClick(Sender: TObject);
begin

end;

procedure TfmMain.miAboutClick(Sender: TObject);
begin
  AboutGPL(Application.Title);
end;

procedure TfmMain.miExitClick(Sender: TObject);
begin
  Close;
end;

end.
