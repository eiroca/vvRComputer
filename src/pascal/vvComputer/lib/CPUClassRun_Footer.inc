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
      end;
      CheckCycleCallback();
      if (maxCycles >= 0) and (FCycles >= maxCycles) then begin
        break;
      end;
      Dec(batch);
    until (state <> active) or (batch = 0);
    if state = wait then begin
      break;
    end;
    if running and (state = active) and Assigned(OnYield) then begin
      if not OnYield() then begin
        running := False;
      end;
    end;
  end;
  addr := PC;
