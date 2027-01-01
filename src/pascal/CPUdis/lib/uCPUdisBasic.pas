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
unit uCPUdisBasic;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils;

type
  TCPUdisAddressArray = array of integer;

function ExtractCallmTargets(const Source: string): TCPUdisAddressArray;

implementation

function IsIdentChar(const c: char): boolean;
begin
  Result := (c in ['A'..'Z', 'a'..'z', '0'..'9', '_']);
end;

function HexValue(const c: char): integer;
begin
  case c of
    '0'..'9': begin
      Result := Ord(c) - Ord('0');
    end;
    'A'..'F': begin
      Result := Ord(c) - Ord('A') + 10;
    end;
    'a'..'f': begin
      Result := Ord(c) - Ord('a') + 10;
    end;
    else begin
      Result := -1;
    end;
  end;
end;

procedure AddTarget(var targets: TCPUdisAddressArray; const Value: integer);
var
  i: integer;
begin
  for i := 0 to High(targets) do begin
    if (targets[i] = Value) then begin
      Exit;
    end;
  end;
  SetLength(targets, Length(targets) + 1);
  targets[High(targets)] := Value;
end;

procedure ParseLineCallm(const line: string; var targets: TCPUdisAddressArray);
var
  up: string;
  i, j, k, Value, base, digits: integer;
  c: char;
  inString: boolean;
begin
  up := UpperCase(line);
  i := 1;
  inString := False;
  while i <= Length(up) do begin
    c := up[i];
    if c = '"' then begin
      inString := not inString;
      Inc(i);
      Continue;
    end;
    if inString then begin
      Inc(i);
      Continue;
    end;
    if c = ';' then begin
      // DAI BASIC output comment line (e.g. ;tapename="...")
      Exit;
    end;
    if (up[i] = 'R') and (Copy(up, i, 3) = 'REM') and ((i = 1) or not IsIdentChar(up[i - 1])) and ((i + 3 > Length(up)) or not IsIdentChar(up[i + 3])) then begin
      Exit;
    end;
    if (up[i] = 'C') and (Copy(up, i, 5) = 'CALLM') then begin
      if ((i = 1) or not IsIdentChar(up[i - 1])) and ((i + 5 > Length(up)) or not IsIdentChar(up[i + 5])) then begin
        j := i + 5;
        while (j <= Length(up)) and (up[j] in [' ', #9]) do begin
          Inc(j);
        end;
        if (j <= Length(up)) and (up[j] = '#') then begin
          base := 16;
          Inc(j);
        end
        else if (j <= Length(up)) and (up[j] = '$') then begin
          base := 16;
          Inc(j);
        end
        else begin
          base := 10;
        end;
        Value := 0;
        digits := 0;
        if (base = 16) then begin
          while (j <= Length(up)) do begin
            k := HexValue(up[j]);
            if (k < 0) then begin
              Break;
            end;
            if (Value <= $FFFF) then begin
              Value := (Value shl 4) or k;
            end;
            Inc(j);
            Inc(digits);
          end;
        end
        else begin
          while (j <= Length(up)) and (up[j] in ['0'..'9']) do begin
            Value := Value * 10 + (Ord(up[j]) - Ord('0'));
            Inc(j);
            Inc(digits);
          end;
        end;
        if (digits > 0) and (Value <= $FFFF) then begin
          // Reject expressions such as CALLM #3F7+1; only a single literal is resolved.
          if (j <= Length(up)) and not (up[j] in [' ', #9, ':', ',', ')', ';']) then begin
            // Unresolvable expression, skip
          end
          else begin
            AddTarget(targets, Value);
          end;
        end;
        i := j;
        Continue;
      end;
    end;
    Inc(i);
  end;
end;

function ExtractCallmTargets(const Source: string): TCPUdisAddressArray;
var
  Lines: TStringList;
  i: integer;
begin
  Result := nil;
  Lines := TStringList.Create;
  try
    Lines.Text := Source;
    for i := 0 to Lines.Count - 1 do begin
      ParseLineCallm(Lines[i], Result);
    end;
  finally
    Lines.Free;
  end;
end;

end.
