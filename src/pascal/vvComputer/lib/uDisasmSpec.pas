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
unit uDisasmSpec;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, uCPU;

const
  DISASM_MEMORY_SIZE = $10000;

type
  TDisasmReadByteFunc = function(ctx: Pointer; const addr: word; out Value: byte): boolean;
  TDisasmRangeValidFunc = function(ctx: Pointer; const addr, len: integer): boolean;

  TDisasmMemory = record
    Context: Pointer;
    ReadByte: TDisasmReadByteFunc;
    IsRangeValid: TDisasmRangeValidFunc;
  end;

  EDisasmSpec = class(Exception);

  TDisasmMacroParamType = (mptByte, mptCharacter, mptWord, mptString, mptCode);
  TDisasmCodeLabelCallback = function(const addr: word; out labelName: string): boolean of object;
  TDisasmMacroStepKind = (msInstruction, msByte);

  TDisasmStringArray = array of string;

  TDisasmMacroParam = record
    Name: string;
    ParamType: TDisasmMacroParamType;
  end;
  TDisasmMacroParamArray = array of TDisasmMacroParam;

  TDisasmMacroStep = record
    Kind: TDisasmMacroStepKind;
    Mnemonic: string;
    Operands: TDisasmStringArray;
    ByteIsParam: boolean;
    ByteParamName: string;
    ByteValue: byte;
  end;
  TDisasmMacroStepArray = array of TDisasmMacroStep;

  TDisasmMacroDef = record
    Name: string;
    Params: TDisasmMacroParamArray;
    Steps: TDisasmMacroStepArray;
  end;
  TDisasmMacroDefArray = array of TDisasmMacroDef;

  TDisasmMacroMatch = record
    MacroIndex: integer;
    ByteCount: integer;
    Values: array of word;
  end;

  TDisasmSymbol = record
    Name: string;
    Addr: word;
    Size: byte;
  end;
  TDisasmSymbolArray = array of TDisasmSymbol;

  { TDisasmSpec }

  TDisasmSpec = class
  private
    FSymbols: TDisasmSymbolArray;
    FMacros: TDisasmMacroDefArray;
  public
    constructor Create;
    procedure LoadFromDirectory(const dir: string; warnings: TStrings = nil);
    function FindSymbol(const addr: word; out symbolName: string; const expectedSize: byte = 0): boolean;
    function GetMacroCount: integer;
    property Macros: TDisasmMacroDefArray read FMacros;
    property MacroCount: integer read GetMacroCount;
    function FindBestMacro(const memory: TDisasmMemory; const cpu: TCPU_ClassA; const startAddr, endAddr: integer; out match: TDisasmMacroMatch): integer;
    function TryMatchMacro(const memory: TDisasmMemory; const cpu: TCPU_ClassA; const startAddr, endAddr, macroIndex: integer; out match: TDisasmMacroMatch): boolean;
    function FormatMacroCall(const macroIndex: integer; const match: TDisasmMacroMatch): string;
    function FormatMacroCallEx(const macroIndex: integer; const match: TDisasmMacroMatch;
      const codeLabel: TDisasmCodeLabelCallback): string;
  end;

function ResolveSpecFolder(const Value: string): string;
function ParseUnsignedValue(const s: string; const maxVal: integer; out Value: integer): boolean;
function DisasmMemoryIsValid(const memory: TDisasmMemory; const addr, len: integer): boolean;
function DisasmMemoryReadByte(const memory: TDisasmMemory; const addr: word; out Value: byte): boolean;
function DisasmMemoryRead(const memory: TDisasmMemory; const addr: word): byte;

implementation

type
  TCPUdisDecoded = record
    Mnemonic: string;
    Rendered: string;
    Len: integer;
    Operand: word;
  end;

function ResolveSpecFolder(const Value: string): string;
var
  Name, candidate, exeDir: string;

  function TryCandidate(const path: string): boolean;
  begin
    Result := DirectoryExists(path);
    if Result then begin
      candidate := ExpandFileName(path);
    end;
  end;

begin
  Result := '';
  candidate := '';
  Name := Trim(Value);
  if Name = '' then begin
    raise EDisasmSpec.Create('empty --spec value');
  end;
  if TryCandidate(Name) then begin
    Result := candidate;
    Exit;
  end;
  Name := IncludeTrailingPathDelimiter(GetCurrentDir) + 'spec' + PathDelim + ExcludeTrailingPathDelimiter(Name);
  if TryCandidate(Name) then begin
    Result := candidate;
    Exit;
  end;
  exeDir := ExtractFileDir(ParamStr(0));
  if exeDir <> '' then begin
    Name := IncludeTrailingPathDelimiter(exeDir) + 'spec' + PathDelim + ExcludeTrailingPathDelimiter(Trim(Value));
    if TryCandidate(Name) then begin
      Result := candidate;
      Exit;
    end;
  end;
  raise EDisasmSpec.Create('cannot resolve spec: ' + Value);
end;

function ParseUnsignedValue(const s: string; const maxVal: integer; out Value: integer): boolean;
var
  t: string;
  i, digit, base, v: integer;
  c: char;
begin
  Result := False;
  Value := 0;
  t := Trim(s);
  if t = '' then begin
    Exit;
  end;
  if t[1] = '$' then begin
    base := 16;
    Delete(t, 1, 1);
  end
  else if (Length(t) > 2) and (t[1] = '0') and ((t[2] = 'x') or (t[2] = 'X')) then begin
    base := 16;
    Delete(t, 1, 2);
  end
  else begin
    base := 10;
  end;
  if t = '' then begin
    Exit;
  end;
  v := 0;
  for i := 1 to Length(t) do begin
    c := t[i];
    if c = '_' then begin
      Continue;
    end;
    case c of
      '0'..'9': begin
        digit := Ord(c) - Ord('0');
      end;
      'A'..'F': begin
        if base <> 16 then begin
          Exit;
        end;
        digit := Ord(c) - Ord('A') + 10;
      end;
      'a'..'f': begin
        if base <> 16 then begin
          Exit;
        end;
        digit := Ord(c) - Ord('a') + 10;
      end;
      else begin
        Exit;
      end;
    end;
    v := v * base + digit;
    if (v < 0) or (v > maxVal) then begin
      Exit;
    end;
  end;
  Value := v;
  Result := True;
end;

function ParseSymbolValue(const s: string; out Value: integer; out size: byte; out oddHexDigits: boolean): boolean;
var
  t: string;
  i, hexDigits: integer;
  isHex: boolean;
begin
  Result := False;
  Value := 0;
  size := 2;
  oddHexDigits := False;
  if not ParseUnsignedValue(s, $FFFF, Value) then begin
    Exit;
  end;
  t := Trim(s);
  isHex := False;
  if (t <> '') and (t[1] = '$') then begin
    isHex := True;
  end
  else if (Length(t) > 2) and (t[1] = '0') and ((t[2] = 'x') or (t[2] = 'X')) then begin
    isHex := True;
  end;
  if isHex then begin
    if t[1] = '$' then begin
      Delete(t, 1, 1);
    end
    else begin
      Delete(t, 1, 2);
    end;
    hexDigits := 0;
    for i := 1 to Length(t) do begin
      if t[i] <> '_' then begin
        Inc(hexDigits);
      end;
    end;
    if hexDigits <= 2 then begin
      size := 1;
    end
    else begin
      size := 2;
    end;
    oddHexDigits := (hexDigits mod 2) = 1;
  end
  else begin
    if Value <= $FF then begin
      size := 1;
    end
    else begin
      size := 2;
    end;
  end;
  Result := True;
end;

function DisasmMemoryIsValid(const memory: TDisasmMemory; const addr, len: integer): boolean;
begin
  Result := False;
  if (addr < 0) or (len <= 0) or (addr + len > DISASM_MEMORY_SIZE) then begin
    Exit;
  end;
  if not Assigned(memory.IsRangeValid) then begin
    Exit;
  end;
  Result := memory.IsRangeValid(memory.Context, addr, len);
end;

function DisasmMemoryReadByte(const memory: TDisasmMemory; const addr: word; out Value: byte): boolean;
begin
  Value := 0;
  Result := False;
  if Assigned(memory.ReadByte) then begin
    Result := memory.ReadByte(memory.Context, addr, Value);
  end;
end;

function DisasmMemoryRead(const memory: TDisasmMemory; const addr: word): byte;
begin
  if not DisasmMemoryReadByte(memory, addr, Result) then begin
    Result := 0;
  end;
end;

function IsValidIdentifier(const s: string): boolean;
var
  i: integer;
  c: char;
begin
  Result := False;
  if s = '' then begin
    Exit;
  end;
  c := s[1];
  if not (c in ['A'..'Z', 'a'..'z', '_', '.']) then begin
    Exit;
  end;
  for i := 2 to Length(s) do begin
    c := s[i];
    if not (c in ['A'..'Z', 'a'..'z', '0'..'9', '_', '.']) then begin
      Exit;
    end;
  end;
  Result := True;
end;

function StripComment(const line: string): string;
var
  i: integer;
  ch, quote: char;
begin
  Result := '';
  quote := #0;
  for i := 1 to Length(line) do begin
    ch := line[i];
    if quote <> #0 then begin
      Result := Result + ch;
      if ch = quote then begin
        quote := #0;
      end;
    end
    else if (ch = '''') or (ch = '"') then begin
      quote := ch;
      Result := Result + ch;
    end
    else if ch = ';' then begin
      Break;
    end
    else begin
      Result := Result + ch;
    end;
  end;
end;

function SplitFirstWord(const Text: string; out firstWord, rest: string): boolean;
var
  s: string;
  i: integer;
begin
  Result := False;
  firstWord := '';
  rest := '';
  s := TrimLeft(Text);
  if s = '' then begin
    Exit;
  end;
  i := 1;
  while (i <= Length(s)) and not (s[i] in [#9, ' ']) do begin
    Inc(i);
  end;
  firstWord := Copy(s, 1, i - 1);
  rest := Trim(Copy(s, i, Length(s)));
  Result := firstWord <> '';
end;

function TokenizeOperands(const Text: string): TDisasmStringArray;
var
  s, token: string;
  i, Count: integer;

  procedure AddToken(const t: string);
  begin
    if t = '' then begin
      Exit;
    end;
    SetLength(Result, Count + 1);
    Result[Count] := t;
    Inc(Count);
  end;

begin
  Result := nil;
  Count := 0;
  s := Text;
  token := '';
  for i := 1 to Length(s) do begin
    if (s[i] = ',') or (s[i] in [#9, ' ']) then begin
      AddToken(token);
      token := '';
    end
    else begin
      token := token + s[i];
    end;
  end;
  AddToken(token);
end;

function FindParamIndex(const macro: TDisasmMacroDef; const Name: string): integer;
var
  i: integer;
begin
  for i := 0 to High(macro.Params) do begin
    if SameText(macro.Params[i].Name, Name) then begin
      Result := i;
      Exit;
    end;
  end;
  Result := -1;
end;

procedure DecodeInstruction(const memory: TDisasmMemory; const cpu: TCPU_ClassA; const addr: integer; out decoded: TCPUdisDecoded; out ok: boolean);
var
  addrVar: iSize16;
  instList: TInstructionList;
  memMap: TMemoryMap;
  inst: PInstruction;
  cnt, len: integer;
begin
  ok := False;
  decoded.Mnemonic := '';
  decoded.Rendered := '';
  decoded.Len := 0;
  decoded.Operand := 0;
  if (addr < 0) or (addr > $FFFF) then begin
    Exit;
  end;
  instList := TInstructionList.Create;
  memMap := TMemoryMap.Create;
  try
    addrVar := addr;
    cnt := cpu.Disassemble(addrVar, addr, instList, memMap, 1);
    if (cnt <= 0) or (instList.Count <= 0) then begin
      Exit;
    end;
    inst := PInstruction(instList[0]);
    len := inst^.def^.len;
    if (len <= 0) or not DisasmMemoryIsValid(memory, addr, len) then begin
      Exit;
    end;
    decoded.Mnemonic := inst^.def^.inst;
    decoded.Rendered := Format(StringReplace(inst^.def^.fmt, TAB, ' ', [rfReplaceAll]), [inst^.operand]);
    decoded.Len := len;
    decoded.Operand := inst^.operand and $FFFF;
    ok := True;
  finally
    memMap.Free;
    instList.Free;
  end;
end;

function TryBindParam(const macro: TDisasmMacroDef; const paramIndex: integer; const Value: word; var bound: array of boolean; var values: array of word): boolean;
begin
  if bound[paramIndex] then begin
    Result := values[paramIndex] = Value;
  end
  else begin
    bound[paramIndex] := True;
    values[paramIndex] := Value;
    Result := True;
  end;
end;

function MatchOperandToken(const macro: TDisasmMacroDef; const patToken, renderedToken: string; const instLen: integer; var bound: array of boolean; var values: array of word): boolean;
var
  pv, rv: integer;
  patParam: integer;
begin
  Result := False;
  patParam := FindParamIndex(macro, patToken);
  if patParam >= 0 then begin
    if not ParseUnsignedValue(renderedToken, $FFFF, rv) then begin
      Exit;
    end;
    if macro.Params[patParam].ParamType in [mptString, mptWord, mptCode] then begin
      if instLen <> 3 then begin
        Exit;
      end;
    end
    else begin
      if rv > $FF then begin
        Exit;
      end;
    end;
    Result := TryBindParam(macro, patParam, word(rv and $FFFF), bound, values);
    Exit;
  end;
  if ParseUnsignedValue(patToken, $FFFF, pv) and ParseUnsignedValue(renderedToken, $FFFF, rv) then begin
    Result := pv = rv;
  end
  else begin
    Result := SameText(patToken, renderedToken);
  end;
end;

function TDisasmSpec.GetMacroCount: integer;
begin
  Result := Length(FMacros);
end;

constructor TDisasmSpec.Create;
begin
  inherited Create;
  FSymbols := nil;
  FMacros := nil;
end;

procedure TDisasmSpec.LoadFromDirectory(const dir: string; warnings: TStrings = nil);
var
  symFile, macroFile: string;

  procedure LoadSymbolTable(const fileName: string);
  var
    sl: TStringList;
    i, lineNo, eqPos, Value: integer;
    line, Name, valueText: string;
    idx, j: integer;
    symSize: byte;
    oddHex: boolean;
    duplicate: boolean;
  begin
    sl := TStringList.Create;
    try
      try
        sl.LoadFromFile(fileName);
      except
        on E: Exception do begin
          raise EDisasmSpec.Create('cannot read SymbolTable: ' + fileName + ' (' + E.Message + ')');
        end;
      end;
      for i := 0 to sl.Count - 1 do begin
        lineNo := i + 1;
        line := StripComment(sl[i]);
        line := Trim(line);
        if line = '' then begin
          Continue;
        end;
        eqPos := Pos('=', line);
        if eqPos <= 1 then begin
          raise EDisasmSpec.Create(Format('%s:%d: malformed SymbolTable entry', [ExtractFileName(fileName), lineNo]));
        end;
        Name := Trim(Copy(line, 1, eqPos - 1));
        valueText := Trim(Copy(line, eqPos + 1, Length(line)));
        if not IsValidIdentifier(Name) then begin
          raise EDisasmSpec.Create(Format('%s:%d: invalid symbol name: %s', [ExtractFileName(fileName), lineNo, Name]));
        end;
        if not ParseSymbolValue(valueText, Value, symSize, oddHex) then begin
          raise EDisasmSpec.Create(Format('%s:%d: invalid symbol value: %s', [ExtractFileName(fileName), lineNo, valueText]));
        end;
        if oddHex and (warnings <> nil) then begin
          if symSize = 1 then begin
            warnings.Add(Format('CPUdis: warning: %s:%d: symbol %s value %s has an odd number of hex digits; interpreted as byte', [ExtractFileName(fileName), lineNo, Name, valueText]));
          end
          else begin
            warnings.Add(Format('CPUdis: warning: %s:%d: symbol %s value %s has an odd number of hex digits; interpreted as word', [ExtractFileName(fileName), lineNo, Name, valueText]));
          end;
        end;
        duplicate := False;
        for j := 0 to High(FSymbols) do begin
          if (FSymbols[j].Addr = word(Value)) and (FSymbols[j].Size = symSize) then begin
            duplicate := True;
            Break;
          end;
        end;
        if not duplicate then begin
          idx := Length(FSymbols);
          SetLength(FSymbols, idx + 1);
          FSymbols[idx].Name := Name;
          FSymbols[idx].Addr := word(Value);
          FSymbols[idx].Size := symSize;
        end;
      end;
    finally
      sl.Free;
    end;
  end;

  procedure LoadMacrosFile(const fileName: string);
  var
    sl: TStringList;
    i, lineNo, p, colonPos, j: integer;
    line, trimmed, lineLower, Name, rest, paramText, part, pname, ptype: string;
    inMacro: boolean;
    curMacro: TDisasmMacroDef;
    step: TDisasmMacroStep;
    byteTok: string;
    byteVal: integer;
    paramIdx: integer;

    procedure AddParam(const paramSpec: string);
    var
      cpos, k: integer;
      n, t: string;
      pt: TDisasmMacroParamType;
    begin
      cpos := Pos(':', paramSpec);
      if cpos > 0 then begin
        n := Trim(Copy(paramSpec, 1, cpos - 1));
        t := LowerCase(Trim(Copy(paramSpec, cpos + 1, Length(paramSpec))));
      end
      else begin
        n := Trim(paramSpec);
        t := '';
      end;
      if not IsValidIdentifier(n) then begin
        raise EDisasmSpec.Create(Format('%s:%d: invalid macro parameter name: %s', [ExtractFileName(fileName), lineNo, n]));
      end;
      if (t = '') or (t = 'byte') then begin
        pt := mptByte;
      end
      else if t = 'character' then begin
        pt := mptCharacter;
      end
      else if t = 'word' then begin
        pt := mptWord;
      end
      else if t = 'string' then begin
        pt := mptString;
      end
      else if t = 'code' then begin
        pt := mptCode;
      end
      else begin
        raise EDisasmSpec.Create(Format('%s:%d: unknown macro parameter type: %s', [ExtractFileName(fileName), lineNo, t]));
      end;
      for k := 0 to High(curMacro.Params) do begin
        if SameText(curMacro.Params[k].Name, n) then begin
          raise EDisasmSpec.Create(Format('%s:%d: duplicate macro parameter: %s', [ExtractFileName(fileName), lineNo, n]));
        end;
      end;
      SetLength(curMacro.Params, Length(curMacro.Params) + 1);
      curMacro.Params[High(curMacro.Params)].Name := n;
      curMacro.Params[High(curMacro.Params)].ParamType := pt;
    end;

  begin
    sl := TStringList.Create;
    try
      try
        sl.LoadFromFile(fileName);
      except
        on E: Exception do begin
          raise EDisasmSpec.Create('cannot read Macros: ' + fileName + ' (' + E.Message + ')');
        end;
      end;
      inMacro := False;
      curMacro := Default(TDisasmMacroDef);
      for i := 0 to sl.Count - 1 do begin
        lineNo := i + 1;
        line := StripComment(sl[i]);
        trimmed := Trim(line);
        if trimmed = '' then begin
          Continue;
        end;
        lineLower := LowerCase(trimmed);
        if (lineLower = '.endmacro') then begin
          if not inMacro then begin
            raise EDisasmSpec.Create(Format('%s:%d: .endmacro without .macro', [ExtractFileName(fileName), lineNo]));
          end;
          if Length(curMacro.Steps) = 0 then begin
            raise EDisasmSpec.Create(Format('%s:%d: macro %s has no body', [ExtractFileName(fileName), lineNo, curMacro.Name]));
          end;
          SetLength(FMacros, Length(FMacros) + 1);
          FMacros[High(FMacros)] := curMacro;
          curMacro := Default(TDisasmMacroDef);
          inMacro := False;
          Continue;
        end;
        if (Length(lineLower) >= 6) and (Copy(lineLower, 1, 6) = '.macro') and ((Length(lineLower) = 6) or (lineLower[7] in [#9, ' '])) then begin
          if inMacro then begin
            raise EDisasmSpec.Create(Format('%s:%d: nested .macro is not supported', [ExtractFileName(fileName), lineNo]));
          end;
          curMacro := Default(TDisasmMacroDef);
          rest := Trim(Copy(trimmed, 7, Length(trimmed)));
          p := Pos('(', rest);
          if p > 0 then begin
            if (rest[Length(rest)] <> ')') then begin
              raise EDisasmSpec.Create(Format('%s:%d: malformed .macro header', [ExtractFileName(fileName), lineNo]));
            end;
            Name := Trim(Copy(rest, 1, p - 1));
            paramText := Trim(Copy(rest, p + 1, Length(rest) - p - 1));
          end
          else begin
            Name := Trim(rest);
            paramText := '';
          end;
          if not IsValidIdentifier(Name) then begin
            raise EDisasmSpec.Create(Format('%s:%d: invalid macro name: %s', [ExtractFileName(fileName), lineNo, Name]));
          end;
          curMacro.Name := Name;
          if paramText <> '' then begin
            while paramText <> '' do begin
              j := Pos(',', paramText);
              if j > 0 then begin
                part := Trim(Copy(paramText, 1, j - 1));
                paramText := Trim(Copy(paramText, j + 1, Length(paramText)));
              end
              else begin
                part := Trim(paramText);
                paramText := '';
              end;
              if part = '' then begin
                raise EDisasmSpec.Create(Format('%s:%d: empty macro parameter', [ExtractFileName(fileName), lineNo]));
              end;
              AddParam(part);
            end;
          end;
          inMacro := True;
          Continue;
        end;
        if not inMacro then begin
          raise EDisasmSpec.Create(Format('%s:%d: unexpected line outside .macro: %s', [ExtractFileName(fileName), lineNo, trimmed]));
        end;
        if (Length(lineLower) >= 5) and (Copy(lineLower, 1, 5) = '.byte') and ((Length(lineLower) = 5) or (lineLower[6] in [#9, ' '])) then begin
          rest := Trim(Copy(trimmed, 6, Length(trimmed)));
          if (rest = '') or (Pos(' ', rest) > 0) or (Pos(#9, rest) > 0) or (Pos(',', rest) > 0) then begin
            raise EDisasmSpec.Create(Format('%s:%d: malformed .byte directive', [ExtractFileName(fileName), lineNo]));
          end;
          step := Default(TDisasmMacroStep);
          step.Kind := msByte;
          step.ByteIsParam := False;
          byteTok := rest;
          paramIdx := FindParamIndex(curMacro, byteTok);
          if paramIdx >= 0 then begin
            if curMacro.Params[paramIdx].ParamType = mptString then begin
              raise EDisasmSpec.Create(Format('%s:%d: .byte cannot use string parameter %s', [ExtractFileName(fileName), lineNo, byteTok]));
            end;
            if curMacro.Params[paramIdx].ParamType = mptWord then begin
              raise EDisasmSpec.Create(Format('%s:%d: .byte cannot use word parameter %s', [ExtractFileName(fileName), lineNo, byteTok]));
            end;
            if curMacro.Params[paramIdx].ParamType = mptCode then begin
              raise EDisasmSpec.Create(Format('%s:%d: .byte cannot use code parameter %s', [ExtractFileName(fileName), lineNo, byteTok]));
            end;
            step.ByteIsParam := True;
            step.ByteParamName := byteTok;
          end
          else begin
            if not ParseUnsignedValue(byteTok, $FF, byteVal) then begin
              raise EDisasmSpec.Create(Format('%s:%d: invalid .byte value: %s', [ExtractFileName(fileName), lineNo, byteTok]));
            end;
            step.ByteValue := byte(byteVal);
          end;
          SetLength(curMacro.Steps, Length(curMacro.Steps) + 1);
          curMacro.Steps[High(curMacro.Steps)] := step;
          Continue;
        end;
        if (Length(trimmed) > 0) and (trimmed[1] = '.') then begin
          raise EDisasmSpec.Create(Format('%s:%d: unknown directive: %s', [ExtractFileName(fileName), lineNo, trimmed]));
        end;
        if not SplitFirstWord(trimmed, Name, rest) then begin
          raise EDisasmSpec.Create(Format('%s:%d: malformed macro body line', [ExtractFileName(fileName), lineNo]));
        end;
        step := Default(TDisasmMacroStep);
        step.Kind := msInstruction;
        step.Mnemonic := Name;
        step.Operands := TokenizeOperands(rest);
        SetLength(curMacro.Steps, Length(curMacro.Steps) + 1);
        curMacro.Steps[High(curMacro.Steps)] := step;
      end;
      if inMacro then begin
        raise EDisasmSpec.Create(Format('%s: unterminated .macro %s', [ExtractFileName(fileName), curMacro.Name]));
      end;
    finally
      sl.Free;
    end;
  end;

begin
  if not DirectoryExists(dir) then begin
    raise EDisasmSpec.Create('spec folder not found: ' + dir);
  end;
  FSymbols := nil;
  FMacros := nil;
  symFile := IncludeTrailingPathDelimiter(dir) + 'SymbolTable';
  macroFile := IncludeTrailingPathDelimiter(dir) + 'Macros';
  if not FileExists(symFile) and not FileExists(macroFile) then begin
    raise EDisasmSpec.Create('spec folder contains neither SymbolTable nor Macros: ' + dir);
  end;
  if FileExists(symFile) then begin
    LoadSymbolTable(symFile);
  end;
  if FileExists(macroFile) then begin
    LoadMacrosFile(macroFile);
  end;
end;

function TDisasmSpec.FindSymbol(const addr: word; out symbolName: string; const expectedSize: byte = 0): boolean;
var
  i: integer;
begin
  Result := False;
  symbolName := '';
  for i := 0 to High(FSymbols) do begin
    if FSymbols[i].Addr <> addr then begin
      Continue;
    end;
    if (expectedSize <> 0) and (FSymbols[i].Size <> expectedSize) then begin
      Continue;
    end;
    symbolName := FSymbols[i].Name;
    Result := True;
    Exit;
  end;
end;

function TDisasmSpec.TryMatchMacro(const memory: TDisasmMemory; const cpu: TCPU_ClassA; const startAddr, endAddr, macroIndex: integer; out match: TDisasmMacroMatch): boolean;
var
  cur, stepIdx, tokenIdx, paramIdx, b: integer;
  macro: TDisasmMacroDef;
  step: TDisasmMacroStep;
  bound: array of boolean;
  values: array of word;
  renderedTokens: TDisasmStringArray;
  decoded: TCPUdisDecoded;
  decodedOk: boolean;
  firstWord, rest: string;
begin
  Result := False;
  match.MacroIndex := macroIndex;
  match.ByteCount := 0;
  match.Values := nil;
  if (macroIndex < 0) or (macroIndex >= Length(FMacros)) then begin
    Exit;
  end;
  macro := FMacros[macroIndex];
  SetLength(bound, Length(macro.Params));
  SetLength(values, Length(macro.Params));
  for stepIdx := 0 to High(bound) do begin
    bound[stepIdx] := False;
    values[stepIdx] := 0;
  end;
  cur := startAddr;
  for stepIdx := 0 to High(macro.Steps) do begin
    step := macro.Steps[stepIdx];
    if cur > endAddr then begin
      Exit;
    end;
    if step.Kind = msByte then begin
      if not DisasmMemoryIsValid(memory, cur, 1) then begin
        Exit;
      end;
      b := DisasmMemoryRead(memory, word(cur)) and $FF;
      if step.ByteIsParam then begin
        paramIdx := FindParamIndex(macro, step.ByteParamName);
        if paramIdx < 0 then begin
          Exit;
        end;
        if macro.Params[paramIdx].ParamType in [mptString, mptWord, mptCode] then begin
          Exit;
        end;
        if not TryBindParam(macro, paramIdx, word(b), bound, values) then begin
          Exit;
        end;
      end
      else if b <> step.ByteValue then begin
        Exit;
      end;
      Inc(cur);
    end
    else begin
      DecodeInstruction(memory, cpu, cur, decoded, decodedOk);
      if not decodedOk then begin
        Exit;
      end;
      if (cur + decoded.Len - 1) > endAddr then begin
        Exit;
      end;
      if not SameText(decoded.Mnemonic, step.Mnemonic) then begin
        Exit;
      end;
      SplitFirstWord(decoded.Rendered, firstWord, rest);
      renderedTokens := TokenizeOperands(rest);
      if Length(renderedTokens) <> Length(step.Operands) then begin
        Exit;
      end;
      for tokenIdx := 0 to High(step.Operands) do begin
        if not MatchOperandToken(macro, step.Operands[tokenIdx], renderedTokens[tokenIdx], decoded.Len, bound, values) then begin
          Exit;
        end;
      end;
      Inc(cur, decoded.Len);
    end;
  end;
  for stepIdx := 0 to High(bound) do begin
    if not bound[stepIdx] then begin
      Exit;
    end;
  end;
  match.MacroIndex := macroIndex;
  match.ByteCount := cur - startAddr;
  SetLength(match.Values, Length(values));
  for stepIdx := 0 to High(values) do begin
    match.Values[stepIdx] := values[stepIdx];
  end;
  Result := match.ByteCount > 0;
end;

function TDisasmSpec.FindBestMacro(const memory: TDisasmMemory; const cpu: TCPU_ClassA; const startAddr, endAddr: integer; out match: TDisasmMacroMatch): integer;
var
  i, bestIdx: integer;
  candidate: TDisasmMacroMatch;
begin
  Result := -1;
  bestIdx := -1;
  match := Default(TDisasmMacroMatch);
  for i := 0 to High(FMacros) do begin
    if TryMatchMacro(memory, cpu, startAddr, endAddr, i, candidate) then begin
      if (bestIdx < 0) or (candidate.ByteCount > match.ByteCount) then begin
        bestIdx := i;
        match := candidate;
      end;
    end;
  end;
  Result := bestIdx;
end;

function TDisasmSpec.FormatMacroCall(const macroIndex: integer; const match: TDisasmMacroMatch): string;
begin
  Result := FormatMacroCallEx(macroIndex, match, nil);
end;

function TDisasmSpec.FormatMacroCallEx(const macroIndex: integer; const match: TDisasmMacroMatch;
  const codeLabel: TDisasmCodeLabelCallback): string;
var
  macro: TDisasmMacroDef;
  i: integer;
  symName, labelName: string;
  addr: word;
begin
  Result := '';
  if (macroIndex < 0) or (macroIndex >= Length(FMacros)) then begin
    Exit;
  end;
  macro := FMacros[macroIndex];
  Result := #9 + macro.Name + '(';
  for i := 0 to High(macro.Params) do begin
    if i > 0 then begin
      Result := Result + ', ';
    end;
    if (i < Length(match.Values)) then begin
      if macro.Params[i].ParamType = mptString then begin
        if FindSymbol(word(match.Values[i] and $FFFF), symName, 2) then begin
          Result := Result + symName;
        end
        else begin
          Result := Result + Format('L%.4X', [match.Values[i] and $FFFF]);
        end;
      end
      else if macro.Params[i].ParamType = mptCode then begin
        addr := word(match.Values[i] and $FFFF);
        labelName := '';
        if Assigned(codeLabel) and codeLabel(addr, labelName) and (labelName <> '') then begin
          Result := Result + labelName;
        end
        else begin
          Result := Result + Format('$%.4X', [addr]);
        end;
      end
      else if macro.Params[i].ParamType = mptWord then begin
        Result := Result + Format('$%.4X', [match.Values[i] and $FFFF]);
      end
      else begin
        Result := Result + Format('$%.2X', [match.Values[i] and $FF]);
      end;
    end;
  end;
  Result := Result + ')';
end;

end.
