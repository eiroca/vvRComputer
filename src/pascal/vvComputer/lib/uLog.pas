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
unit uLog;

{$mode ObjFPC}{$H+}

interface

uses
  SysUtils, SyncObjs, eventlog;

procedure InitLog(const aFileName, aIdent: string; const aAppend: boolean = True; const aMaxBytes: int64 = 50 * 1024 * 1024; const aMaxBackups: integer = 5);
procedure DoneLog;
function IsLogActive: boolean;
procedure LogEvent(const aEventType: TEventType; const aMsg: string);
procedure LogInfo(const aMsg: string);
procedure LogWarning(const aMsg: string);
procedure LogError(const aMsg: string);
procedure LogDebug(const aMsg: string);

implementation

uses
  SafeRotatingLog;

var
  GLogger: TSafeRotatingLogger = nil;
  GLogLock: TCriticalSection = nil;

procedure InitLog(const aFileName, aIdent: string; const aAppend: boolean = True; const aMaxBytes: int64 = 50 * 1024 * 1024; const aMaxBackups: integer = 5);
begin
  if (GLogLock = nil) then begin
    Exit;
  end;
  GLogLock.Acquire;
  try
    FreeAndNil(GLogger);
    if (not aAppend) and FileExists(aFileName) then begin
      DeleteFile(aFileName);
    end;
    GLogger := TSafeRotatingLogger.Create(aFileName, aIdent, aMaxBytes, aMaxBackups);
  finally
    GLogLock.Release;
  end;
end;

procedure DoneLog;
begin
  if (GLogLock = nil) then begin
    Exit;
  end;
  GLogLock.Acquire;
  try
    FreeAndNil(GLogger);
  finally
    GLogLock.Release;
  end;
end;

function IsLogActive: boolean;
begin
  Result := False;
  if (GLogLock = nil) then begin
    Exit;
  end;
  GLogLock.Acquire;
  try
    Result := (GLogger <> nil);
  finally
    GLogLock.Release;
  end;
end;

procedure LogEvent(const aEventType: TEventType; const aMsg: string);
begin
  if (GLogLock = nil) then begin
    Exit;
  end;
  GLogLock.Acquire;
  try
    if (GLogger <> nil) then begin
      GLogger.Log(aEventType, aMsg);
    end;
  finally
    GLogLock.Release;
  end;
end;

procedure LogInfo(const aMsg: string);
begin
  LogEvent(etInfo, aMsg);
end;

procedure LogWarning(const aMsg: string);
begin
  LogEvent(etWarning, aMsg);
end;

procedure LogError(const aMsg: string);
begin
  LogEvent(etError, aMsg);
end;

procedure LogDebug(const aMsg: string);
begin
  LogEvent(etDebug, aMsg);
end;

initialization
  GLogLock := TCriticalSection.Create;

finalization
  DoneLog;
  FreeAndNil(GLogLock);

end.
