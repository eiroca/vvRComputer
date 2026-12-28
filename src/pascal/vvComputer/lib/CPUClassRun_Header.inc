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
  if state <> wait then begin
    state := active;
  end;
  Result := 0;
  PC := addr;
  if maxCycles >= 0 then begin
    Inc(maxCycles, FCycles);
  end;
  running := True;
  while running and (state <> stop) and ((steps < 0) or (Result < steps)) and ((maxCycles < 0) or (FCycles < maxCycles)) do begin
    if state = wait then begin
      if FActiveIRQs.Status <> 0 then begin
        if CheckIRQs() then begin
          DoFirstIRQ();
        end;
      end;
      if state = wait then begin
        break;
      end;
    end;
    batch := CPU_RUN_BATCH;
    if steps > 0 then begin
      remaining := steps - Result;
      if remaining < batch then begin
        batch := remaining;
      end;
    end;
    repeat
      Result := (Result + 1) and $8FFFFFFF;
      if HasBreakPointAt(PC) then begin
        if HandleBreakPoint(PC) then begin
          running := False;
          break;
        end;
      end;
      if FActiveIRQs.Status <> 0 then begin
        if CheckIRQs() then begin
          DoFirstIRQ();
        end;
      end;
      if state = active then begin
        opcode := ReadMemFast(PC);
        if HasCodeHookAt(PC) then begin
          if not HandleCodeHook(PC, opcode) then begin
            running := False;
            break;
          end;
        end;
        PC := (PC + 1) and $FFFF;
