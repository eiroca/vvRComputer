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
unit SafeRotatingLog;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, SyncObjs, eventlog;

type
  TSafeRotatingLogger = class
  private
    FLogger: TEventLog;
    FLock: TCriticalSection;
    FMaxBytes: int64;
    FMaxBackups: integer;
    procedure RotateIfNeeded;
  public
    constructor Create(const AFileName, AIdent: string; AMaxBytes: int64 = 50 * 1024 * 1024; AMaxBackups: integer = 5);
    destructor Destroy; override;
    procedure Log(AEventType: TEventType; const AMsg: string); overload;
    procedure Log(AEventType: TEventType; const AFmt: string; const Args: array of const); overload;
    procedure Info(const AMsg: string);
    procedure Warning(const AMsg: string);
    procedure Error(const AMsg: string);
    procedure Debug(const AMsg: string);
  end;

implementation

constructor TSafeRotatingLogger.Create(const AFileName, AIdent: string; AMaxBytes: int64; AMaxBackups: integer);
begin
  inherited Create;
  FLock := TCriticalSection.Create;
  FMaxBytes := AMaxBytes;
  FMaxBackups := AMaxBackups;
  FLogger := TEventLog.Create(nil);
  FLogger.Identification := AIdent;
  FLogger.LogType := ltFile;
  FLogger.FileName := AFileName;
  FLogger.AppendContent := True;
  FLogger.Active := True;
end;

destructor TSafeRotatingLogger.Destroy;
begin
  FLock.Acquire;
  try
    FLogger.Free;
  finally
    FLock.Release;
  end;
  FLock.Free;
  inherited Destroy;
end;

procedure TSafeRotatingLogger.RotateIfNeeded;
var
  SR: TSearchRec;
  I: integer;
  BaseName, OldFile, NewFile: string;
begin
  if (FLogger.LogType <> ltFile) or (FMaxBytes <= 0) then begin
    Exit;
  end;
  // Check current file size without opening a separate file handle
  if FindFirst(FLogger.FileName, faAnyFile, SR) = 0 then begin
    try
      if SR.Size < FMaxBytes then begin
        Exit;
      end;
    finally
      FindClose(SR);
    end;
  end
  else begin
    Exit;
  end;
  // Deactivate to release the file lock before renaming
  FLogger.Active := False;
  try
    BaseName := FLogger.FileName;
    // Delete oldest backup if it exists
    OldFile := Format('%s.%d', [BaseName, FMaxBackups]);
    if FileExists(OldFile) then begin
      DeleteFile(OldFile);
    end;
    // Shift existing backups: .4 -> .5, .3 -> .4, etc.
    for I := FMaxBackups - 1 downto 1 do begin
      OldFile := Format('%s.%d', [BaseName, I]);
      NewFile := Format('%s.%d', [BaseName, I + 1]);
      if FileExists(OldFile) then begin
        RenameFile(OldFile, NewFile);
      end;
    end;
    // Move current active log to .1
    if FileExists(BaseName) then begin
      RenameFile(BaseName, BaseName + '.1');
    end;
  finally
    // Re-activate to create a fresh log file
    FLogger.Active := True;
  end;
end;

procedure TSafeRotatingLogger.Log(AEventType: TEventType; const AMsg: string);
begin
  FLock.Acquire;
  try
    RotateIfNeeded;
    FLogger.Log(AEventType, AMsg);
  finally
    FLock.Release;
  end;
end;

procedure TSafeRotatingLogger.Log(AEventType: TEventType; const AFmt: string; const Args: array of const);
begin
  Log(AEventType, Format(AFmt, Args));
end;

procedure TSafeRotatingLogger.Info(const AMsg: string);
begin
  Log(etInfo, AMsg);
end;

procedure TSafeRotatingLogger.Warning(const AMsg: string);
begin
  Log(etWarning, AMsg);
end;

procedure TSafeRotatingLogger.Error(const AMsg: string);
begin
  Log(etError, AMsg);
end;

procedure TSafeRotatingLogger.Debug(const AMsg: string);
begin
  Log(etDebug, AMsg);
end;

end.
