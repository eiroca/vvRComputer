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
unit uDisasm;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, AvgLvlTree, uCPU, uDisasmSpec;

type
  TDisasmOptions = record
    TargetName: string;
    FormatName: string;
    EntryLabel: string;
    IncludeTraceComments: boolean;
  end;

  TDisasmRootArray = array of integer;

  TDisasmLabelKind = (dlkEntry, dlkSymbol, dlkCode, dlkData, dlkString);
  TDisasmLabel = record
    Addr: word;
    Name: string;
    Kind: TDisasmLabelKind;
  end;

  TDisasmExternalKind = (dekCode, dekData);
  TDisasmExternal = record
    Addr: word;
    Name: string;
    Kind: TDisasmExternalKind;
  end;

  TDisasmMacroCall = record
    Addr: word;
    ByteCount: integer;
    MacroIndex: integer;
    Match: TDisasmMacroMatch;
  end;

  TDisasmStringBlock = record
    Addr: word;
    ByteCount: integer;
    LabelName: string;
  end;

  TDisasmWriteRelation = record
    ModifierAddr: word;
    TargetAddr: word;
  end;
  TDisasmWriteRelationArray = array of TDisasmWriteRelation;

  TDisasmAnalysis = class
  public
    StartAddr, EndAddr: integer;
    InstList: TInstructionList;
    MemMap: TMemoryMap;
    MacroCalls: array of TDisasmMacroCall;
    StringBlocks: array of TDisasmStringBlock;
    Labels: array of TDisasmLabel;
    Externals: array of TDisasmExternal;
    ExtraRoots: TDisasmRootArray;
    SelfModifyingCode: boolean;
    WriteRelations: TDisasmWriteRelationArray;
    constructor Create;
    destructor Destroy; override;
    function TryGetCodeLabel(const addr: word; out labelName: string): boolean;
  end;

function DefaultDisasmOptions(const targetName: string = '8080'; const formatName: string = 'bin'): TDisasmOptions;
function RetroAssemblerTargetForCPU(const cpuName: string): string;
function AnalyzeDisassembly(const cpu: TCPU_ClassA; const memory: TDisasmMemory;
  const startAddr, endAddr: integer; const spec: TDisasmSpec; warnings: TStrings = nil; const extraRoots: TDisasmRootArray = nil): TDisasmAnalysis;
procedure RenderDisassemblyAnalysis(const analysis: TDisasmAnalysis; const memory: TDisasmMemory;
  const options: TDisasmOptions; const spec: TDisasmSpec; const Lines: TStrings);
procedure RenderDisassembly(const cpu: TCPU_ClassA; const memory: TDisasmMemory;
  const startAddr, endAddr: integer; const options: TDisasmOptions;
  const spec: TDisasmSpec; const Lines: TStrings; warnings: TStrings = nil; const extraRoots: TDisasmRootArray = nil);

implementation

type
  TDisasmValidityAdapter = class
  public
    Memory: TDisasmMemory;
    LimitEnd: integer;
    function IsValid(const addr: iSize32; const len: integer): boolean;
  end;

function TDisasmValidityAdapter.IsValid(const addr: iSize32; const len: integer): boolean;
var
  a: int64;
begin
  Result := False;
  a := addr;
  if (a < 0) or (len <= 0) or (a + len > DISASM_MEMORY_SIZE) then begin
    Exit;
  end;
  if (LimitEnd >= 0) and ((a + len - 1) > LimitEnd) then begin
    Exit;
  end;
  Result := DisasmMemoryIsValid(Memory, integer(a), len);
end;

constructor TDisasmAnalysis.Create;
begin
  inherited Create;
  InstList := TInstructionList.Create;
  MemMap := TMemoryMap.Create;
  SelfModifyingCode := False;
end;

destructor TDisasmAnalysis.Destroy;
begin
  MemMap.Free;
  InstList.Free;
  inherited Destroy;
end;

function DefaultDisasmOptions(const targetName: string; const formatName: string): TDisasmOptions;
begin
  Result.TargetName := targetName;
  Result.FormatName := formatName;
  Result.EntryLabel := 'Main';
  Result.IncludeTraceComments := True;
end;

function RetroAssemblerTargetForCPU(const cpuName: string): string;
var
  s: string;
begin
  s := LowerCase(Trim(cpuName));
  if (Pos('8085', s) > 0) or (s = 'intel8085') or (s = 't8085') or (s = 'cpu8085') or
    (s = 'u8085') or (s = 'cpu8085u') or (s = 't8085u') or
    (s = '8085undoc') or (s = '8085undocumented') then begin
    Result := '8085';
  end
  else if (Pos('c02', s) > 0) or (s = 'r65c02') or (s = 'w65c02') or (s = '65c02') then begin
    Result := '65C02';
  end
  else if (Pos('6502', s) > 0) or (s = 'b6502') or (s = 't6502') or
    (s = 'cpu6502') or (s = 'mos6502') or (s = 'u6502') or
    (s = '6502undoc') or (s = '6502undocumented') then begin
    Result := '6502';
  end
  else begin
    Result := '8080';
  end;
end;

function AddWarning(const warnings: TStrings; const msg: string): boolean;
begin
  if warnings <> nil then begin
    warnings.Add(msg);
  end;
  Result := True;
end;

procedure SwapStringBlock(var a, b: TDisasmStringBlock);
var
  t: TDisasmStringBlock;
begin
  t := a;
  a := b;
  b := t;
end;

procedure SortStringBlocks(const analysis: TDisasmAnalysis);
var
  i, j: integer;
begin
  for i := 1 to High(analysis.StringBlocks) do begin
    j := i;
    while (j > 0) and (analysis.StringBlocks[j - 1].Addr > analysis.StringBlocks[j].Addr) do begin
      SwapStringBlock(analysis.StringBlocks[j - 1], analysis.StringBlocks[j]);
      Dec(j);
    end;
  end;
end;

procedure SwapMacroCall(var a, b: TDisasmMacroCall);
var
  t: TDisasmMacroCall;
begin
  t := a;
  a := b;
  b := t;
end;

procedure SortMacroCalls(const analysis: TDisasmAnalysis);
var
  i, j: integer;
begin
  for i := 1 to High(analysis.MacroCalls) do begin
    j := i;
    while (j > 0) and (analysis.MacroCalls[j - 1].Addr > analysis.MacroCalls[j].Addr) do begin
      SwapMacroCall(analysis.MacroCalls[j - 1], analysis.MacroCalls[j]);
      Dec(j);
    end;
  end;
end;

function FindStringBlockContaining(const analysis: TDisasmAnalysis; const addr: integer): integer;
var
  i: integer;
begin
  for i := 0 to High(analysis.StringBlocks) do begin
    if (addr >= analysis.StringBlocks[i].Addr) and
      (addr < integer(analysis.StringBlocks[i].Addr) + analysis.StringBlocks[i].ByteCount) then begin
      Result := i;
      Exit;
    end;
  end;
  Result := -1;
end;

function FindStringBlockAt(const analysis: TDisasmAnalysis; const addr: integer): integer;
var
  i: integer;
begin
  for i := 0 to High(analysis.StringBlocks) do begin
    if analysis.StringBlocks[i].Addr = addr then begin
      Result := i;
      Exit;
    end;
  end;
  Result := -1;
end;

function HasStringBlockAt(const analysis: TDisasmAnalysis; const addr: word): boolean;
begin
  Result := FindStringBlockAt(analysis, addr) >= 0;
end;

function FindNextStringStart(const analysis: TDisasmAnalysis; const addr, endAddr: integer): integer;
var
  i, a: integer;
begin
  Result := -1;
  for i := 0 to High(analysis.StringBlocks) do begin
    a := analysis.StringBlocks[i].Addr;
    if (a >= addr) and (a <= endAddr) then begin
      if (Result < 0) or (a < Result) then begin
        Result := a;
      end;
    end;
  end;
end;

function FindMacroCallContaining(const analysis: TDisasmAnalysis; const addr: integer): integer;
var
  i: integer;
begin
  for i := 0 to High(analysis.MacroCalls) do begin
    if (addr >= analysis.MacroCalls[i].Addr) and
      (addr < integer(analysis.MacroCalls[i].Addr) + analysis.MacroCalls[i].ByteCount) then begin
      Result := i;
      Exit;
    end;
  end;
  Result := -1;
end;

function FindNextProtectedStart(const analysis: TDisasmAnalysis;
  const addr, endAddr: integer): integer;
var
  i, a, best: integer;
begin
  best := -1;
  for i := 0 to High(analysis.StringBlocks) do begin
    a := analysis.StringBlocks[i].Addr;
    if (a >= addr) and (a <= endAddr) then begin
      if (best < 0) or (a < best) then begin
        best := a;
      end;
    end;
  end;
  for i := 0 to High(analysis.MacroCalls) do begin
    a := analysis.MacroCalls[i].Addr;
    if (a >= addr) and (a <= endAddr) then begin
      if (best < 0) or (a < best) then begin
        best := a;
      end;
    end;
  end;
  Result := best;
end;

function DecodeOne(const memory: TDisasmMemory; const cpu: TCPU_ClassA; const addr: integer;
  out inst: RInstuction; out ok: boolean): boolean;
var
  addrVar: iSize16;
  instList: TInstructionList;
  memMap: TMemoryMap;
  cnt, len: integer;
begin
  ok := False;
  inst := Default(RInstuction);
  if (addr < 0) or (addr >= DISASM_MEMORY_SIZE) then begin
    Result := False;
    Exit;
  end;
  instList := TInstructionList.Create;
  memMap := TMemoryMap.Create;
  try
    addrVar := addr;
    cnt := cpu.Disassemble(addrVar, addr, instList, memMap, 1);
    if (cnt <= 0) or (instList.Count <= 0) then begin
      Result := False;
      Exit;
    end;
    inst := PInstruction(instList[0])^;
    len := inst.def^.len;
    if (len <= 0) or not DisasmMemoryIsValid(memory, addr, len) then begin
      Result := False;
      Exit;
    end;
    ok := True;
    Result := True;
  finally
    memMap.Free;
    instList.Free;
  end;
end;

function IsInsideMacroCall(const analysis: TDisasmAnalysis; const addr: integer): boolean;
var
  i: integer;
begin
  for i := 0 to High(analysis.MacroCalls) do begin
    if (addr >= analysis.MacroCalls[i].Addr) and
      (addr < integer(analysis.MacroCalls[i].Addr) + analysis.MacroCalls[i].ByteCount) then begin
      Result := True;
      Exit;
    end;
  end;
  Result := False;
end;

function FindLabelIndex(const analysis: TDisasmAnalysis; const addr: word): integer;
var
  i: integer;
begin
  for i := 0 to High(analysis.Labels) do begin
    if analysis.Labels[i].Addr = addr then begin
      Result := i;
      Exit;
    end;
  end;
  Result := -1;
end;

procedure SetLabel(const analysis: TDisasmAnalysis; const addr: word; const name: string;
  const kind: TDisasmLabelKind);
var
  idx: integer;
begin
  if name = '' then begin
    Exit;
  end;
  idx := FindLabelIndex(analysis, addr);
  if idx < 0 then begin
    SetLength(analysis.Labels, Length(analysis.Labels) + 1);
    analysis.Labels[High(analysis.Labels)].Addr := addr;
    analysis.Labels[High(analysis.Labels)].Name := name;
    analysis.Labels[High(analysis.Labels)].Kind := kind;
    Exit;
  end;
  // Entry labels and explicit string labels take precedence; symbols take
  // precedence over generated code/data labels.
  if (kind = dlkEntry) or ((kind = dlkString) and (analysis.Labels[idx].Kind <> dlkEntry)) or
    ((kind = dlkSymbol) and (analysis.Labels[idx].Kind in [dlkCode, dlkData])) then begin
    analysis.Labels[idx].Name := name;
    analysis.Labels[idx].Kind := kind;
  end;
end;

function FindLabelName(const analysis: TDisasmAnalysis; const addr: word; out name: string): boolean;
var
  idx: integer;
begin
  idx := FindLabelIndex(analysis, addr);
  Result := idx >= 0;
  if Result then begin
    name := analysis.Labels[idx].Name;
  end
  else begin
    name := '';
  end;
end;

function TDisasmAnalysis.TryGetCodeLabel(const addr: word; out labelName: string): boolean;
begin
  Result := FindLabelName(Self, addr, labelName);
end;

function FindExternalName(const analysis: TDisasmAnalysis; const addr: word; out name: string): boolean;
var
  i: integer;
begin
  for i := 0 to High(analysis.Externals) do begin
    if analysis.Externals[i].Addr = addr then begin
      name := analysis.Externals[i].Name;
      Result := True;
      Exit;
    end;
  end;
  name := '';
  Result := False;
end;

procedure AddExternal(const analysis: TDisasmAnalysis; const addr: word; const name: string;
  const kind: TDisasmExternalKind);
var
  i: integer;
begin
  if name = '' then begin
    Exit;
  end;
  for i := 0 to High(analysis.Externals) do begin
    if analysis.Externals[i].Addr = addr then begin
      Exit;
    end;
  end;
  SetLength(analysis.Externals, Length(analysis.Externals) + 1);
  analysis.Externals[High(analysis.Externals)].Addr := addr;
  analysis.Externals[High(analysis.Externals)].Name := name;
  analysis.Externals[High(analysis.Externals)].Kind := kind;
end;

function IsAddressOperandMode(const mode: EMode): boolean;
begin
  Result := mode in [EMode.abs, EMode.abs_idx, EMode.abs_ind];
end;

procedure BuildLabelsAndExternals(const analysis: TDisasmAnalysis; const spec: TDisasmSpec);
var
  i, j: integer;
  node: TAvgLvlTreeNode;
  area: PMemoryArea;
  inst: PInstruction;
  addr: word;
  sym, labelName: string;
  usage: AMemoryUsage;
  kind: TDisasmLabelKind;
  isString: boolean;
  macroKind: TDisasmExternalKind;

  function IsItemStart(const a: word; out strItem: boolean): boolean;
  var
    k: integer;
  begin
    strItem := False;
    for k := 0 to High(analysis.StringBlocks) do begin
      if analysis.StringBlocks[k].Addr = a then begin
        strItem := True;
        Result := True;
        Exit;
      end;
    end;
    for k := 0 to High(analysis.MacroCalls) do begin
      if analysis.MacroCalls[k].Addr = a then begin
        Result := True;
        Exit;
      end;
    end;
    for k := 0 to analysis.InstList.Count - 1 do begin
      if PInstruction(analysis.InstList[k])^.addr = a then begin
        if not IsInsideMacroCall(analysis, a) then begin
          Result := True;
          Exit;
        end;
      end;
    end;
    Result := False;
  end;

begin
  // String data blocks always have a label.
  for i := 0 to High(analysis.StringBlocks) do begin
    SetLabel(analysis, analysis.StringBlocks[i].Addr, analysis.StringBlocks[i].LabelName, dlkString);
  end;

  // Entry label, then symbols/reference labels at rendered item starts.
  if (analysis.StartAddr >= 0) and (analysis.StartAddr < DISASM_MEMORY_SIZE) then begin
    SetLabel(analysis, word(analysis.StartAddr), 'Main', dlkEntry);
  end;
  // Additional entry roots become labels when they point to a rendered item.
  for i := 0 to High(analysis.ExtraRoots) do begin
    addr := word(analysis.ExtraRoots[i]);
    if addr = word(analysis.StartAddr) then begin
      Continue;
    end;
    if not IsItemStart(addr, isString) then begin
      Continue;
    end;
    if isString then begin
      Continue;
    end;
    if FindLabelIndex(analysis, addr) >= 0 then begin
      Continue;
    end;
    if (spec <> nil) and spec.FindSymbol(addr, sym, 2) then begin
      SetLabel(analysis, addr, sym, dlkSymbol);
    end
    else begin
      SetLabel(analysis, addr, Format('L%.4X', [addr]), dlkCode);
    end;
  end;

  // Collect referenced addresses from the memory map.
  for node in analysis.MemMap do begin
    area := PMemoryArea(node.Data);
    addr := word(area^.addrStart);
    usage := area^.usage;
    if (area^.addrStart < analysis.StartAddr) or (area^.addrStart > analysis.EndAddr) then begin
      Continue;
    end;
    if not IsItemStart(addr, isString) then begin
      Continue;
    end;
    if isString then begin
      Continue;
    end;
    if FindLabelIndex(analysis, addr) >= 0 then begin
      Continue;
    end;
    if spec <> nil then begin
      if spec.FindSymbol(addr, sym, 2) then begin
        SetLabel(analysis, addr, sym, dlkSymbol);
        Continue;
      end;
    end;
    if (refCode in usage) then begin
      kind := dlkCode;
    end
    else if (refData in usage) or (mData in usage) then begin
      kind := dlkData;
    end
    else begin
      Continue;
    end;
    SetLabel(analysis, addr, Format('L%.4X', [addr]), kind);
  end;

  // Add symbol labels for item starts that have a symbol-table entry.
  if spec <> nil then begin
    for i := 0 to analysis.InstList.Count - 1 do begin
      inst := PInstruction(analysis.InstList[i]);
      addr := word(inst^.addr and $FFFF);
      if IsInsideMacroCall(analysis, addr) then begin
        Continue;
      end;
      if FindLabelIndex(analysis, addr) >= 0 then begin
        Continue;
      end;
      if spec.FindSymbol(addr, sym, 2) then begin
        SetLabel(analysis, addr, sym, dlkSymbol);
      end;
    end;
    for i := 0 to High(analysis.MacroCalls) do begin
      addr := analysis.MacroCalls[i].Addr;
      if FindLabelIndex(analysis, addr) >= 0 then begin
        Continue;
      end;
      if spec.FindSymbol(addr, sym, 2) then begin
        SetLabel(analysis, addr, sym, dlkSymbol);
      end;
    end;
  end;

  // Collect external symbols/addresses used by rendered instructions.
  for i := 0 to analysis.InstList.Count - 1 do begin
    inst := PInstruction(analysis.InstList[i]);
    addr := word(inst^.addr and $FFFF);
    if IsInsideMacroCall(analysis, addr) then begin
      Continue;
    end;
    if inst^.def^.len <> 3 then begin
      Continue;
    end;
    addr := word(inst^.operand and $FFFF);
    if FindLabelName(analysis, addr, labelName) then begin
      Continue;
    end;
    sym := '';
    if (spec <> nil) and spec.FindSymbol(addr, sym, 2) then begin
      if inst^.def^.group = EGroup.branch then begin
        macroKind := dekCode;
      end
      else begin
        macroKind := dekData;
      end;
      AddExternal(analysis, addr, sym, macroKind);
      Continue;
    end;
    if not IsAddressOperandMode(inst^.def^.mode) then begin
      Continue;
    end;
    if inst^.def^.group = EGroup.branch then begin
      macroKind := dekCode;
      AddExternal(analysis, addr, Format('C%.4X', [addr]), macroKind);
    end
    else begin
      macroKind := dekData;
      AddExternal(analysis, addr, Format('D%.4X', [addr]), macroKind);
    end;
  end;

  // String arguments may reference symbols outside the rendered range.
  if spec <> nil then begin
    for i := 0 to High(analysis.MacroCalls) do begin
      for j := 0 to High(spec.Macros[analysis.MacroCalls[i].MacroIndex].Params) do begin
        if spec.Macros[analysis.MacroCalls[i].MacroIndex].Params[j].ParamType <> mptString then begin
          Continue;
        end;
        addr := word(analysis.MacroCalls[i].Match.Values[j] and $FFFF);
        if FindLabelName(analysis, addr, labelName) then begin
          Continue;
        end;
        if spec.FindSymbol(addr, sym, 2) then begin
          AddExternal(analysis, addr, sym, dekData);
        end
        else begin
          AddExternal(analysis, addr, Format('L%.4X', [addr]), dekData);
        end;
      end;
    end;
  end;
end;


type
  TDisasmCodeSpan = record
    StartAddr, EndAddr: integer;
  end;
  TDisasmCodeSpanArray = array of TDisasmCodeSpan;

procedure AddRootAddress(var roots: TDisasmRootArray; const addr: integer);
var
  i: integer;
begin
  for i := 0 to High(roots) do begin
    if roots[i] = addr then begin
      Exit;
    end;
  end;
  SetLength(roots, Length(roots) + 1);
  roots[High(roots)] := addr;
end;

function FindSpanContaining(const spans: TDisasmCodeSpanArray; const addr: integer): integer;
var
  i: integer;
begin
  for i := 0 to High(spans) do begin
    if (addr >= spans[i].StartAddr) and (addr < spans[i].EndAddr) then begin
      Result := i;
      Exit;
    end;
  end;
  Result := -1;
end;

procedure AddCodeSpan(var spans: TDisasmCodeSpanArray; const startAddr, endAddr: integer);
begin
  if endAddr <= startAddr then begin
    Exit;
  end;
  SetLength(spans, Length(spans) + 1);
  spans[High(spans)].StartAddr := startAddr;
  spans[High(spans)].EndAddr := endAddr;
end;

procedure SortCodeSpans(var spans: TDisasmCodeSpanArray);
var
  i, j: integer;
  t: TDisasmCodeSpan;
begin
  for i := 1 to High(spans) do begin
    t := spans[i];
    j := i - 1;
    while (j >= 0) and (spans[j].StartAddr > t.StartAddr) do begin
      spans[j + 1] := spans[j];
      Dec(j);
    end;
    spans[j + 1] := t;
  end;
end;

function FindMacroCallAt(const analysis: TDisasmAnalysis; const addr: integer): integer;
var
  i: integer;
begin
  for i := 0 to High(analysis.MacroCalls) do begin
    if analysis.MacroCalls[i].Addr = addr then begin
      Result := i;
      Exit;
    end;
  end;
  Result := -1;
end;

function IsTerminatorMnemonic(const mnemonic: string): boolean;
var
  m: string;
begin
  m := UpperCase(Trim(mnemonic));
  Result := (m = 'RET') or (m = 'RTS') or (m = 'RTI') or
    (m = 'JMP') or (m = 'PCHL');
end;

function MacroEndsWithTerminator(const spec: TDisasmSpec; const macroIndex: integer): boolean;
var
  steps: TDisasmMacroStepArray;
begin
  Result := False;
  if (spec = nil) or (macroIndex < 0) or (macroIndex >= spec.MacroCount) then begin
    Exit;
  end;
  steps := spec.Macros[macroIndex].Steps;
  if Length(steps) = 0 then begin
    Exit;
  end;
  if steps[High(steps)].Kind = msInstruction then begin
    Result := IsTerminatorMnemonic(steps[High(steps)].Mnemonic);
  end;
end;

type
  TDisasmWriteSite = record
    InstAddr: integer;
    TargetAddr: integer;
    TargetLen: integer;
  end;
  TDisasmWriteSiteArray = array of TDisasmWriteSite;

function GetDirectStoreTarget(const inst: RInstuction; out targetAddr, byteLen: integer): boolean;
var
  m: string;
begin
  Result := False;
  targetAddr := 0;
  byteLen := 1;
  m := UpperCase(Trim(inst.def^.inst));
  if m = 'STA' then begin
    if inst.def^.mode = EMode.abs then begin
      targetAddr := inst.operand and $FFFF;
      Result := True;
    end
    else if inst.def^.mode = EMode.dp then begin
      targetAddr := inst.operand and $FF;
      Result := True;
    end;
  end
  else if m = 'SHLD' then begin
    if inst.def^.mode = EMode.abs then begin
      targetAddr := inst.operand and $FFFF;
      byteLen := 2;
      Result := True;
    end;
  end
  else if (m = 'STX') or (m = 'STY') or (m = 'STZ') then begin
    if inst.def^.mode = EMode.abs then begin
      targetAddr := inst.operand and $FFFF;
      Result := True;
    end
    else if inst.def^.mode = EMode.dp then begin
      targetAddr := inst.operand and $FF;
      Result := True;
    end;
  end;
end;

function CodeSpansOverlap(const spans: TDisasmCodeSpanArray; const addr, len: integer): boolean;
var
  i: integer;
begin
  Result := False;
  if len <= 0 then begin
    Exit;
  end;
  for i := 0 to High(spans) do begin
    if (addr < spans[i].EndAddr) and ((addr + len) > spans[i].StartAddr) then begin
      Result := True;
      Exit;
    end;
  end;
end;

procedure AddWriteRelation(var relations: TDisasmWriteRelationArray;
  const modifierAddr, targetAddr: word);
var
  i: integer;
begin
  for i := 0 to High(relations) do begin
    if (relations[i].ModifierAddr = modifierAddr) and
      (relations[i].TargetAddr = targetAddr) then begin
      Exit;
    end;
  end;
  SetLength(relations, Length(relations) + 1);
  relations[High(relations)].ModifierAddr := modifierAddr;
  relations[High(relations)].TargetAddr := targetAddr;
end;

procedure SortWriteRelations(var relations: TDisasmWriteRelationArray);
var
  i, j: integer;
  tmp: TDisasmWriteRelation;
begin
  for i := 1 to High(relations) do begin
    tmp := relations[i];
    j := i - 1;
    while (j >= 0) and ((relations[j].ModifierAddr > tmp.ModifierAddr) or
      ((relations[j].ModifierAddr = tmp.ModifierAddr) and
       (relations[j].TargetAddr > tmp.TargetAddr))) do begin
      relations[j + 1] := relations[j];
      Dec(j);
    end;
    relations[j + 1] := tmp;
  end;
end;

function AnalyzeDisassembly(const cpu: TCPU_ClassA; const memory: TDisasmMemory; const startAddr, endAddr: integer; const spec: TDisasmSpec; warnings: TStrings; const extraRoots: TDisasmRootArray): TDisasmAnalysis;
var
  effEnd, cur, nextAddr, segStart, segEnd, macroIdx, k, strAddr, strLen, foundIdx, cnt: integer;
  instRec: RInstuction;
  ok, matched: boolean;
  match: TDisasmMacroMatch;
  macroDef: TDisasmMacroDef;
  block: TDisasmStringBlock;
  adapter: TDisasmValidityAdapter;
  addrVar: iSize16;
  sym: string;
  instSpans, coveredSpans: TDisasmCodeSpanArray;
  writeSites: TDisasmWriteSiteArray;
  allCalls: array of TDisasmMacroCall;
  allBlocks: array of TDisasmStringBlock;
  smcMode: boolean;
  i, writeOffset, writeTarget: integer;

  procedure RunTraversal(const useSmc: boolean; var outInstSpans, outCoveredSpans: TDisasmCodeSpanArray;
    var outWrites: TDisasmWriteSiteArray);
  var
    roots: TDisasmRootArray;
    rootIdx, wcur, mi, nextProtected, len, rel, target, j, kk, zEnd, writeTarget, writeLen, wi: integer;
    warmInst: RInstuction;
    wok, isTerm, inGray, referenced: boolean;
    reachedMacros: array of boolean;
    newCalls: array of TDisasmMacroCall;
    newBlocks: array of TDisasmStringBlock;
    wMacroDef: TDisasmMacroDef;
  begin
    outInstSpans := nil;
    outCoveredSpans := nil;
    outWrites := nil;
    Result.MacroCalls := allCalls;
    Result.StringBlocks := allBlocks;
    SetLength(reachedMacros, Length(Result.MacroCalls));
    for wi := 0 to High(reachedMacros) do begin
      reachedMacros[wi] := False;
    end;
    roots := nil;
    AddRootAddress(roots, startAddr);
    for wi := 0 to High(Result.ExtraRoots) do begin
      AddRootAddress(roots, Result.ExtraRoots[wi]);
    end;
    rootIdx := 0;
    while rootIdx < Length(roots) do begin
      wcur := roots[rootIdx];
      Inc(rootIdx);
      if (wcur < startAddr) or (wcur > effEnd) then begin
        Continue;
      end;
      if not DisasmMemoryIsValid(memory, wcur, 1) then begin
        Continue;
      end;
      if FindSpanContaining(outCoveredSpans, wcur) >= 0 then begin
        Continue;
      end;
      if FindStringBlockContaining(Result, wcur) >= 0 then begin
        Continue;
      end;
      inGray := False;
      while wcur <= effEnd do begin
        if FindSpanContaining(outCoveredSpans, wcur) >= 0 then begin
          Break;
        end;
        if FindStringBlockContaining(Result, wcur) >= 0 then begin
          Break;
        end;
        mi := FindMacroCallAt(Result, wcur);
        if mi >= 0 then begin
          reachedMacros[mi] := True;
          AddCodeSpan(outCoveredSpans, wcur, wcur + Result.MacroCalls[mi].ByteCount);
          if (spec <> nil) and (Result.MacroCalls[mi].MacroIndex >= 0) and
            (Result.MacroCalls[mi].MacroIndex < spec.MacroCount) then begin
            wMacroDef := spec.Macros[Result.MacroCalls[mi].MacroIndex];
            for kk := 0 to High(wMacroDef.Params) do begin
              if (wMacroDef.Params[kk].ParamType = mptCode) and (kk < Length(Result.MacroCalls[mi].Match.Values)) then begin
                target := Result.MacroCalls[mi].Match.Values[kk] and $FFFF;
                if (target >= startAddr) and (target <= effEnd) and DisasmMemoryIsValid(memory, target, 1) then begin
                  AddRootAddress(roots, target);
                  AddRootAddress(Result.ExtraRoots, target);
                end;
              end;
            end;
          end;
          if MacroEndsWithTerminator(spec, Result.MacroCalls[mi].MacroIndex) then begin
            if not useSmc then begin
              Break;
            end;
            inGray := True;
          end;
          Inc(wcur, Result.MacroCalls[mi].ByteCount);
          Continue;
        end;
        if FindMacroCallContaining(Result, wcur) >= 0 then begin
          Break;
        end;
        // In SMC gray zones, leave runs of >=2 zero bytes as data for .ds.
        if useSmc and inGray then begin
          if (wcur + 1 <= effEnd) and DisasmMemoryIsValid(memory, wcur, 2) and
            ((DisasmMemoryRead(memory, word(wcur)) and $FF) = 0) and
            ((DisasmMemoryRead(memory, word(wcur + 1)) and $FF) = 0) then begin
            nextProtected := FindNextProtectedStart(Result, wcur, effEnd);
            zEnd := wcur;
            while (zEnd <= effEnd) and ((nextProtected < 0) or (zEnd < nextProtected)) and
              DisasmMemoryIsValid(memory, zEnd, 1) and
              ((DisasmMemoryRead(memory, word(zEnd)) and $FF) = 0) do begin
              Inc(zEnd);
            end;
            if (zEnd - wcur) >= 2 then begin
              wcur := zEnd;
              Continue;
            end;
          end;
        end;
        if not DecodeOne(memory, cpu, wcur, warmInst, wok) then begin
          Break;
        end;
        len := warmInst.def^.len;
        if len <= 0 then begin
          Break;
        end;
        nextProtected := FindNextProtectedStart(Result, wcur, effEnd);
        if (nextProtected >= 0) and (wcur + len > nextProtected) then begin
          Break;
        end;
        AddCodeSpan(outInstSpans, wcur, wcur + len);
        AddCodeSpan(outCoveredSpans, wcur, wcur + len);
        if GetDirectStoreTarget(warmInst, writeTarget, writeLen) then begin
          SetLength(outWrites, Length(outWrites) + 1);
          outWrites[High(outWrites)].InstAddr := wcur;
          outWrites[High(outWrites)].TargetAddr := writeTarget;
          outWrites[High(outWrites)].TargetLen := writeLen;
        end;
        // Decode in-range branch/call/jump targets as additional code roots.
        if warmInst.def^.group = EGroup.branch then begin
          target := -1;
          if (len = 3) and (warmInst.def^.mode = EMode.abs) then begin
            target := warmInst.operand and $FFFF;
          end
          else if (len = 2) and (warmInst.def^.mode = EMode.rel) then begin
            rel := warmInst.operand and $FF;
            if rel >= 128 then begin
              Dec(rel, 256);
            end;
            target := (wcur + len + rel) and $FFFF;
          end;
          if (target >= startAddr) and (target <= effEnd) and DisasmMemoryIsValid(memory, target, 1) then begin
            AddRootAddress(roots, target);
          end;
        end;
        isTerm := IsTerminatorMnemonic(warmInst.def^.inst);
        if isTerm then begin
          if not useSmc then begin
            Break;
          end;
          inGray := True;
        end;
        Inc(wcur, len);
      end;
    end;

    // Discard macro matches and string blocks that were never reached as code/data.
    if Length(Result.MacroCalls) > 0 then begin
      newCalls := nil;
      for j := 0 to High(Result.MacroCalls) do begin
        if reachedMacros[j] then begin
          SetLength(newCalls, Length(newCalls) + 1);
          newCalls[High(newCalls)] := Result.MacroCalls[j];
        end;
      end;
      Result.MacroCalls := newCalls;
    end;
    if Length(Result.StringBlocks) > 0 then begin
      newBlocks := nil;
      for j := 0 to High(Result.StringBlocks) do begin
        referenced := False;
        if spec <> nil then begin
          for wi := 0 to High(Result.MacroCalls) do begin
            macroIdx := Result.MacroCalls[wi].MacroIndex;
            if (macroIdx < 0) or (macroIdx >= spec.MacroCount) then begin
              Continue;
            end;
            wMacroDef := spec.Macros[macroIdx];
            for kk := 0 to High(wMacroDef.Params) do begin
              if wMacroDef.Params[kk].ParamType = mptString then begin
                if (Result.MacroCalls[wi].Match.Values[kk] and $FFFF) = Result.StringBlocks[j].Addr then begin
                  referenced := True;
                  Break;
                end;
              end;
            end;
            if referenced then begin
              Break;
            end;
          end;
        end;
        if referenced then begin
          SetLength(newBlocks, Length(newBlocks) + 1);
          newBlocks[High(newBlocks)] := Result.StringBlocks[j];
        end;
      end;
      Result.StringBlocks := newBlocks;
    end;
  end;

begin
  Result := TDisasmAnalysis.Create;
  Result.StartAddr := startAddr;
  effEnd := endAddr;
  if effEnd >= DISASM_MEMORY_SIZE then begin
    effEnd := DISASM_MEMORY_SIZE - 1;
  end;
  Result.EndAddr := effEnd;
  if (startAddr < 0) or (startAddr >= DISASM_MEMORY_SIZE) or (effEnd < startAddr) then begin
    Exit;
  end;

  // Pre-scan: discover macro matches and pending string data regions.
  cur := startAddr;
  while cur <= effEnd do begin
    foundIdx := FindStringBlockContaining(Result, cur);
    if foundIdx >= 0 then begin
      nextAddr := integer(Result.StringBlocks[foundIdx].Addr) + Result.StringBlocks[foundIdx].ByteCount;
      if nextAddr <= cur then begin
        Break;
      end;
      cur := nextAddr;
      Continue;
    end;
    matched := False;
    if (spec <> nil) and (spec.MacroCount > 0) then begin
      macroIdx := spec.FindBestMacro(memory, cpu, cur, effEnd, match);
      if macroIdx >= 0 then begin
        SetLength(Result.MacroCalls, Length(Result.MacroCalls) + 1);
        Result.MacroCalls[High(Result.MacroCalls)].Addr := word(cur);
        Result.MacroCalls[High(Result.MacroCalls)].ByteCount := match.ByteCount;
        Result.MacroCalls[High(Result.MacroCalls)].MacroIndex := macroIdx;
        Result.MacroCalls[High(Result.MacroCalls)].Match := match;
        macroDef := spec.Macros[macroIdx];
        for k := 0 to High(macroDef.Params) do begin
          if macroDef.Params[k].ParamType <> mptString then begin
            Continue;
          end;
          strAddr := match.Values[k] and $FFFF;
          if HasStringBlockAt(Result, word(strAddr)) then begin
            Continue;
          end;
          if not DisasmMemoryIsValid(memory, strAddr, 1) then begin
            AddWarning(warnings, Format('CPUdis: string data address $%.4x is out of range; skipped', [strAddr]));
          end
          else begin
            strLen := DisasmMemoryRead(memory, word(strAddr)) and $FF;
            if not DisasmMemoryIsValid(memory, strAddr, 1 + strLen) then begin
              AddWarning(warnings, Format('CPUdis: string data at $%.4x (length %d) is out of range; skipped', [strAddr, strLen]));
            end
            else begin
              block.Addr := word(strAddr);
              block.ByteCount := 1 + strLen;
              if (spec <> nil) and spec.FindSymbol(word(strAddr), sym, 2) then begin
                block.LabelName := sym;
              end
              else begin
                block.LabelName := Format('L%.4X', [strAddr]);
              end;
              SetLength(Result.StringBlocks, Length(Result.StringBlocks) + 1);
              Result.StringBlocks[High(Result.StringBlocks)] := block;
            end;
          end;
        end;
        Inc(cur, match.ByteCount);
        matched := True;
      end;
    end;
    if matched then begin
      Continue;
    end;
    if not DecodeOne(memory, cpu, cur, instRec, ok) then begin
      Break;
    end;
    if instRec.def^.len <= 0 then begin
      Break;
    end;
    Inc(cur, instRec.def^.len);
  end;
  SortStringBlocks(Result);
  SortMacroCalls(Result);

  // Store requested extra roots that fall inside the valid range/memory.
  for i := 0 to High(extraRoots) do begin
    if (extraRoots[i] < startAddr) or (extraRoots[i] > effEnd) then begin
      Continue;
    end;
    if not DisasmMemoryIsValid(memory, extraRoots[i], 1) then begin
      Continue;
    end;
    AddRootAddress(Result.ExtraRoots, extraRoots[i]);
  end;

  allCalls := Result.MacroCalls;
  allBlocks := Result.StringBlocks;

  RunTraversal(False, instSpans, coveredSpans, writeSites);
  smcMode := False;
  for i := 0 to High(writeSites) do begin
    if CodeSpansOverlap(coveredSpans, writeSites[i].TargetAddr, writeSites[i].TargetLen) then begin
      smcMode := True;
      Break;
    end;
  end;
  if smcMode then begin
    Result.SelfModifyingCode := True;
    RunTraversal(True, instSpans, coveredSpans, writeSites);
    for i := 0 to High(writeSites) do begin
      for writeOffset := 0 to writeSites[i].TargetLen - 1 do begin
        writeTarget := (writeSites[i].TargetAddr + writeOffset) and $FFFF;
        if CodeSpansOverlap(coveredSpans, writeTarget, 1) then begin
          AddWriteRelation(Result.WriteRelations,
            word(writeSites[i].InstAddr and $FFFF), word(writeTarget));
        end;
      end;
    end;
    SortWriteRelations(Result.WriteRelations);
  end;

  // Final decode: call TCPU.Disassemble on sorted contiguous instruction spans.
  SortCodeSpans(instSpans);
  adapter := TDisasmValidityAdapter.Create;
  try
    adapter.Memory := memory;
    i := 0;
    while i < Length(instSpans) do begin
      segStart := instSpans[i].StartAddr;
      segEnd := instSpans[i].EndAddr;
      Inc(i);
      while (i < Length(instSpans)) and (instSpans[i].StartAddr <= segEnd) do begin
        if instSpans[i].EndAddr > segEnd then begin
          segEnd := instSpans[i].EndAddr;
        end;
        Inc(i);
      end;
      adapter.LimitEnd := segEnd - 1;
      addrVar := segStart;
      cnt := cpu.Disassemble(addrVar, segEnd - 1, Result.InstList, Result.MemMap, -1, @adapter.IsValid);
    end;
  finally
    adapter.Free;
  end;

  BuildLabelsAndExternals(Result, spec);
end;

function FormatByteComment(const memory: TDisasmMemory; const addr, byteCount: integer): string;
var
  i: integer;
begin
  Result := Format('%.4X:', [addr and $FFFF]);
  for i := 0 to byteCount - 1 do begin
    Result := Result + ' ' + Format('%.2X', [DisasmMemoryRead(memory, word((addr + i) and $FFFF)) and $FF]);
  end;
end;

function NormalizeOperandSpacing(const s: string): string;
var
  i: integer;
  c: char;
begin
  Result := '';
  i := 1;
  while i <= Length(s) do begin
    c := s[i];
    Result := Result + c;
    if c = ',' then begin
      while (i < Length(s)) and ((s[i + 1] = ' ') or (s[i + 1] = #9)) do begin
        Inc(i);
      end;
      if i < Length(s) then begin
        Result := Result + ' ';
      end;
    end;
    Inc(i);
  end;
end;

function ReplaceOperandToken(const Text: string; const operand: word; const replacement: string): string;
var
  i, j, v: integer;
  hexPart: string;
  c: char;
  matched: boolean;
begin
  Result := '';
  i := 1;
  while i <= Length(Text) do begin
    if (Text[i] = '$') and (i + 4 <= Length(Text)) then begin
      hexPart := Copy(Text, i + 1, 4);
      v := 0;
      matched := True;
      for j := 1 to 4 do begin
        c := hexPart[j];
        case c of
          '0'..'9': begin
            v := (v shl 4) or (Ord(c) - Ord('0'));
          end;
          'A'..'F': begin
            v := (v shl 4) or (Ord(c) - Ord('A') + 10);
          end;
          'a'..'f': begin
            v := (v shl 4) or (Ord(c) - Ord('a') + 10);
          end;
          else begin
            matched := False;
            Break;
          end;
        end;
      end;
      if matched and (v = operand) then begin
        Result := Result + replacement;
        Inc(i, 5);
        Continue;
      end;
    end;
    Result := Result + Text[i];
    Inc(i);
  end;
end;

function FormatByteList(const memory: TDisasmMemory; const addr, byteCount: integer): string; forward;

function IsUnsupportedInstruction(const inst: PInstruction): boolean;
begin
  Result := SameText(inst^.def^.inst, 'NOT_SUP') or (Pos('NOT_SUP', UpperCase(inst^.def^.fmt)) > 0);
end;

function FormatInstructionText(const memory: TDisasmMemory; const analysis: TDisasmAnalysis; const inst: PInstruction; const spec: TDisasmSpec): string;
var
  instrText, mnemonic, operands, labelName: string;
  len, p: integer;
  target: word;
begin
  len := inst^.def^.len;
  if IsUnsupportedInstruction(inst) then begin
    Result := #9 + '.byte' + #9 + FormatByteList(memory, inst^.addr, len) + #9 + '; ' + FormatByteComment(memory, inst^.addr, len);
    Exit;
  end;
  instrText := Format(StringReplace(inst^.def^.fmt, TAB, ' ', [rfReplaceAll]), [inst^.operand]);
  if len = 3 then begin
    target := word(inst^.operand and $FFFF);
    if not FindLabelName(analysis, target, labelName) then begin
      FindExternalName(analysis, target, labelName);
    end;
    if labelName <> '' then begin
      instrText := ReplaceOperandToken(instrText, target, labelName);
    end;
  end;
  p := 1;
  while (p <= Length(instrText)) and (instrText[p] > ' ') do begin
    Inc(p);
  end;
  mnemonic := Copy(instrText, 1, p - 1);
  operands := NormalizeOperandSpacing(Trim(Copy(instrText, p, Length(instrText))));
  Result := #9 + mnemonic;
  if operands <> '' then begin
    Result := Result + #9 + operands;
  end
  else begin
    Result := Result + #9;
  end;
  Result := Result + #9 + '; ' + FormatByteComment(memory, inst^.addr, len);
end;

function EscapeAsciiForRetro(const s: string; out canEscape: boolean): string;
var
  i: integer;
  b: byte;
begin
  Result := '';
  canEscape := True;
  for i := 1 to Length(s) do begin
    b := Ord(s[i]) and $FF;
    case b of
      Ord('"'): begin
        Result := Result + '\"';
      end;
      Ord('\'): begin
        Result := Result + '\\';
      end;
      13: begin
        Result := Result + '\r';
      end;
      10: begin
        Result := Result + '\n';
      end;
      9: begin
        Result := Result + '\t';
      end;
      32..33, 35..91, 93..126: begin
        Result := Result + Chr(b);
      end;
      else begin
        canEscape := False;
        Exit;
      end;
    end;
  end;
end;

function FormatByteList(const memory: TDisasmMemory; const addr, byteCount: integer): string;
var
  i: integer;
begin
  Result := '';
  for i := 0 to byteCount - 1 do begin
    if i > 0 then begin
      Result := Result + ', ';
    end;
    Result := Result + Format('$%.2X', [DisasmMemoryRead(memory, word((addr + i) and $FFFF)) and $FF]);
  end;
end;

function StringBlockText(const memory: TDisasmMemory; const block: TDisasmStringBlock): string;
var
  i, strLen: integer;
begin
  Result := '';
  strLen := block.ByteCount - 1;
  for i := 0 to strLen - 1 do begin
    Result := Result + Chr(DisasmMemoryRead(memory, word((integer(block.Addr) + 1 + i) and $FFFF)) and $FF);
  end;
end;

function StringBlockUsesMsg(const memory: TDisasmMemory; const block: TDisasmStringBlock): boolean;
var
  Text: string;
begin
  Text := StringBlockText(memory, block);
  Result := (Length(Text) > 0) and (Text[Length(Text)] = #13);
end;

procedure EmitStringMacroDefinitions(const analysis: TDisasmAnalysis; const memory: TDisasmMemory; const Lines: TStrings);
var
  i: integer;
  useMsg, useStr: boolean;
begin
  useMsg := False;
  useStr := False;
  for i := 0 to High(analysis.StringBlocks) do begin
    if StringBlockUsesMsg(memory, analysis.StringBlocks[i]) then begin
      useMsg := True;
    end
    else begin
      useStr := True;
    end;
  end;
  if useMsg then begin
    Lines.Add('.macro Text_MSG(message)');
    Lines.Add(#9 + '.byte @end-@start');
    Lines.Add('@start' + #9 + '.ascii message');
    Lines.Add(#9 + '.ascii "\r"');
    Lines.Add('@end');
    Lines.Add('.endmacro');
    Lines.Add('');
  end;
  if useStr then begin
    Lines.Add('.macro Text_STR(message)');
    Lines.Add(#9 + '.byte @end-@start');
    Lines.Add('@start' + #9 + '.ascii message');
    Lines.Add('@end');
    Lines.Add('.endmacro');
    Lines.Add('');
  end;
end;

procedure EmitStringBlock(const analysis: TDisasmAnalysis; const block: TDisasmStringBlock; const memory: TDisasmMemory; const Lines: TStrings);
var
  strLen, i: integer;
  Text, argText, escaped, macroName: string;
  canEscape: boolean;
  useMsg: boolean;
begin
  strLen := block.ByteCount - 1;
  Text := StringBlockText(memory, block);
  useMsg := StringBlockUsesMsg(memory, block);
  if useMsg then begin
    macroName := 'Text_MSG';
    argText := Copy(Text, 1, Length(Text) - 1);
  end
  else begin
    macroName := 'Text_STR';
    argText := Text;
  end;
  escaped := EscapeAsciiForRetro(argText, canEscape);
  if canEscape then begin
    Lines.Add(block.LabelName + #9 + macroName + '("' + escaped + '")' + #9 + '; ' + FormatByteComment(memory, block.Addr, block.ByteCount));
  end
  else begin
    Lines.Add(block.LabelName + #9 + '.byte ' + IntToStr(strLen) + #9 + '; ' + FormatByteComment(memory, block.Addr, 1));
    Lines.Add(#9 + '.byte ' + FormatByteList(memory, integer(block.Addr) + 1, strLen) + #9 + '; ' + FormatByteComment(memory, integer(block.Addr) + 1, strLen));
  end;
end;

procedure EmitLabelsAt(const analysis: TDisasmAnalysis; const addr: word; const Lines: TStrings; const includeEntry: boolean);
var
  i: integer;
begin
  for i := 0 to High(analysis.Labels) do begin
    if analysis.Labels[i].Addr <> addr then begin
      Continue;
    end;
    if analysis.Labels[i].Kind = dlkString then begin
      Continue;
    end;
    if (analysis.Labels[i].Kind = dlkEntry) and not includeEntry then begin
      Continue;
    end;
    Lines.Add(analysis.Labels[i].Name + ':');
  end;
end;

procedure EmitMacroDefinitions(const analysis: TDisasmAnalysis; const spec: TDisasmSpec; const Lines: TStrings);
var
  i, j, k, paramCount: integer;
  used: boolean;
  macro: TDisasmMacroDef;
  params, line, operands: string;
begin
  if spec = nil then begin
    Exit;
  end;
  for i := 0 to spec.MacroCount - 1 do begin
    used := False;
    for j := 0 to High(analysis.MacroCalls) do begin
      if analysis.MacroCalls[j].MacroIndex = i then begin
        used := True;
        Break;
      end;
    end;
    if not used then begin
      Continue;
    end;
    macro := spec.Macros[i];
    params := '';
    for k := 0 to High(macro.Params) do begin
      if k > 0 then begin
        params := params + ', ';
      end;
      params := params + macro.Params[k].Name;
    end;
    Lines.Add('.macro ' + macro.Name + '(' + params + ')');
    for k := 0 to High(macro.Steps) do begin
      if macro.Steps[k].Kind = msByte then begin
        if macro.Steps[k].ByteIsParam then begin
          Lines.Add(#9 + '.byte' + #9 + macro.Steps[k].ByteParamName);
        end
        else begin
          Lines.Add(#9 + '.byte' + #9 + Format('$%.2X', [macro.Steps[k].ByteValue]));
        end;
      end
      else begin
        line := #9 + macro.Steps[k].Mnemonic;
        paramCount := Length(macro.Steps[k].Operands);
        if paramCount > 0 then begin
          operands := '';
          for j := 0 to paramCount - 1 do begin
            if j > 0 then begin
              operands := operands + ', ';
            end;
            operands := operands + macro.Steps[k].Operands[j];
          end;
          line := line + #9 + operands;
        end;
        Lines.Add(line);
      end;
    end;
    Lines.Add('.endmacro');
    Lines.Add('');
  end;
end;

function IsCodeAddress(const analysis: TDisasmAnalysis; const addr: integer): boolean;
var
  area: PMemoryArea;
begin
  Result := False;
  if (addr < 0) or (addr >= DISASM_MEMORY_SIZE) then begin
    Exit;
  end;
  area := analysis.MemMap.FindArea(addr);
  if area <> nil then begin
    Result := mCode in area^.usage;
  end;
end;

type
  TDisasmAddrArray = array of word;

procedure AddUniqueAddr(var list: TDisasmAddrArray; const addr: word);
var
  i: integer;
begin
  for i := 0 to High(list) do begin
    if list[i] = addr then begin
      Exit;
    end;
  end;
  SetLength(list, Length(list) + 1);
  list[High(list)] := addr;
end;

procedure SortAddrList(var list: TDisasmAddrArray);
var
  i, j: integer;
  tmp: word;
begin
  for i := 1 to High(list) do begin
    tmp := list[i];
    j := i - 1;
    while (j >= 0) and (list[j] > tmp) do begin
      list[j + 1] := list[j];
      Dec(j);
    end;
    list[j + 1] := tmp;
  end;
end;

function FormatAddrList(const list: TDisasmAddrArray): string;
var
  i: integer;
begin
  Result := '';
  for i := 0 to High(list) do begin
    if i > 0 then begin
      Result := Result + ', ';
    end;
    Result := Result + Format('$%.4X', [list[i]]);
  end;
end;

procedure EmitSMCComments(const analysis: TDisasmAnalysis; const itemAddr: word;
  const itemLen: integer; const Lines: TStrings);
var
  i: integer;
  targets, modifiers: TDisasmAddrArray;
  targetAddr: word;
begin
  targets := nil;
  modifiers := nil;
  for i := 0 to High(analysis.WriteRelations) do begin
    if Integer(analysis.WriteRelations[i].ModifierAddr) = Integer(itemAddr) then begin
      AddUniqueAddr(targets, analysis.WriteRelations[i].TargetAddr);
    end;
    targetAddr := analysis.WriteRelations[i].TargetAddr;
    if (Integer(targetAddr) >= Integer(itemAddr)) and
      (Integer(targetAddr) < Integer(itemAddr) + itemLen) then begin
      AddUniqueAddr(modifiers, analysis.WriteRelations[i].ModifierAddr);
    end;
  end;
  SortAddrList(targets);
  SortAddrList(modifiers);
  if Length(targets) > 0 then begin
    Lines.Add(#9 + '; WARNING: self-modifying code: writes ' + FormatAddrList(targets));
  end;
  if Length(modifiers) > 0 then begin
    Lines.Add(#9 + '; WARNING: self-modifying code: modified by ' + FormatAddrList(modifiers));
  end;
end;

procedure RenderDisassemblyAnalysis(const analysis: TDisasmAnalysis; const memory: TDisasmMemory; const options: TDisasmOptions; const spec: TDisasmSpec; const Lines: TStrings);
var
  hasItem: boolean;
  i, cur, instIdx, macroIdx, strIdx, nextAddr, len, byteCount: integer;
  runEnd, runLen, runStart, dataEnd, pos, chunkLen: integer;
  inst: PInstruction;
  block: TDisasmStringBlock;
  mc: TDisasmMacroCall;
  entryName: string;
begin
  hasItem := (Length(analysis.MacroCalls) > 0) or (Length(analysis.StringBlocks) > 0);
  if not hasItem then begin
    for i := 0 to analysis.InstList.Count - 1 do begin
      if not IsInsideMacroCall(analysis, PInstruction(analysis.InstList[i])^.addr) then begin
        hasItem := True;
        Break;
      end;
    end;
  end;
  if not hasItem then begin
    Exit;
  end;

  Lines.Add('.target "' + options.TargetName + '"');
  Lines.Add('.format "' + options.FormatName + '"');
  Lines.Add('.org $' + Format('%.4X', [analysis.StartAddr and $FFFF]));
  Lines.Add('');
  EmitMacroDefinitions(analysis, spec, Lines);
  EmitStringMacroDefinitions(analysis, memory, Lines);
  for i := 0 to High(analysis.Externals) do begin
    Lines.Add(analysis.Externals[i].Name + ' .equ $' + Format('%.4X', [analysis.Externals[i].Addr]));
  end;
  if Length(analysis.Externals) > 0 then begin
    Lines.Add('');
  end;
  entryName := options.EntryLabel;
  if entryName = '' then begin
    entryName := 'Main';
  end;
  Lines.Add(entryName + ':');

  cur := analysis.StartAddr;
  instIdx := 0;
  macroIdx := 0;
  strIdx := 0;
  while cur <= analysis.EndAddr do begin
    while (instIdx < analysis.InstList.Count) and (PInstruction(analysis.InstList[instIdx])^.addr < cur) do begin
      Inc(instIdx);
    end;
    if (strIdx < Length(analysis.StringBlocks)) and (analysis.StringBlocks[strIdx].Addr < cur) then begin
      nextAddr := integer(analysis.StringBlocks[strIdx].Addr) + analysis.StringBlocks[strIdx].ByteCount;
      if nextAddr <= cur then begin
        Inc(strIdx);
      end
      else begin
        cur := nextAddr;
      end;
      Continue;
    end;
    if (macroIdx < Length(analysis.MacroCalls)) and (analysis.MacroCalls[macroIdx].Addr < cur) then begin
      Inc(macroIdx);
      Continue;
    end;
    if (strIdx < Length(analysis.StringBlocks)) and (analysis.StringBlocks[strIdx].Addr = cur) then begin
      block := analysis.StringBlocks[strIdx];
      EmitStringBlock(analysis, block, memory, Lines);
      cur := integer(block.Addr) + block.ByteCount;
      Inc(strIdx);
      Continue;
    end;
    if (macroIdx < Length(analysis.MacroCalls)) and (analysis.MacroCalls[macroIdx].Addr = cur) then begin
      mc := analysis.MacroCalls[macroIdx];
      EmitLabelsAt(analysis, mc.Addr, Lines, False);
      EmitSMCComments(analysis, mc.Addr, mc.ByteCount, Lines);
      Lines.Add(spec.FormatMacroCallEx(mc.MacroIndex, mc.Match, @analysis.TryGetCodeLabel) + #9 + '; ' + FormatByteComment(memory, mc.Addr, mc.ByteCount));
      cur := integer(mc.Addr) + mc.ByteCount;
      Inc(macroIdx);
      while (instIdx < analysis.InstList.Count) and (PInstruction(analysis.InstList[instIdx])^.addr < cur) do begin
        Inc(instIdx);
      end;
      Continue;
    end;
    if (instIdx < analysis.InstList.Count) and (PInstruction(analysis.InstList[instIdx])^.addr = cur) then begin
      inst := PInstruction(analysis.InstList[instIdx]);
      EmitLabelsAt(analysis, word(inst^.addr and $FFFF), Lines, False);
      EmitSMCComments(analysis, word(inst^.addr and $FFFF), inst^.def^.len, Lines);
      Lines.Add(FormatInstructionText(memory, analysis, inst, spec));
      len := inst^.def^.len;
      if len <= 0 then begin
        Break;
      end;
      Inc(cur, len);
      Inc(instIdx);
      Continue;
    end;
    // Jump to the next available item.
    nextAddr := -1;
    if instIdx < analysis.InstList.Count then begin
      nextAddr := PInstruction(analysis.InstList[instIdx])^.addr;
    end;
    if macroIdx < Length(analysis.MacroCalls) then begin
      if (nextAddr < 0) or (analysis.MacroCalls[macroIdx].Addr < nextAddr) then begin
        nextAddr := analysis.MacroCalls[macroIdx].Addr;
      end;
    end;
    if strIdx < Length(analysis.StringBlocks) then begin
      if (nextAddr < 0) or (analysis.StringBlocks[strIdx].Addr < nextAddr) then begin
        nextAddr := analysis.StringBlocks[strIdx].Addr;
      end;
    end;
    if nextAddr < 0 then begin
      nextAddr := analysis.EndAddr + 1;
    end;
    if nextAddr <= cur then begin
      Break;
    end;
    if (cur <= analysis.EndAddr) and DisasmMemoryIsValid(memory, cur, 1) then begin
      // Loaded bytes between items (for example a partial instruction before a
      // macro/string boundary) are preserved as data so reassembly is
      // byte-exact. Unloaded addresses stop the output.
      dataEnd := nextAddr;
      if dataEnd > analysis.EndAddr + 1 then begin
        dataEnd := analysis.EndAddr + 1;
      end;
      while (cur < dataEnd) and DisasmMemoryIsValid(memory, cur, 1) do begin
        if (DisasmMemoryRead(memory, word(cur)) and $FF) = 0 then begin
          runEnd := cur;
          while (runEnd < dataEnd) and DisasmMemoryIsValid(memory, runEnd, 1) and
            ((DisasmMemoryRead(memory, word(runEnd)) and $FF) = 0) and
            not IsCodeAddress(analysis, runEnd) do begin
            Inc(runEnd);
          end;
          runLen := runEnd - cur;
          if runLen >= 2 then begin
            Lines.Add(#9 + '.ds' + #9 + IntToStr(runLen) + ', $00' + #9 + '; ' +
              FormatByteComment(memory, cur, runLen));
            cur := runEnd;
            Continue;
          end;
        end;
        runStart := cur;
        while (cur < dataEnd) and DisasmMemoryIsValid(memory, cur, 1) do begin
          if ((DisasmMemoryRead(memory, word(cur)) and $FF) = 0) and not IsCodeAddress(analysis, cur) then begin
            runEnd := cur;
            while (runEnd < dataEnd) and DisasmMemoryIsValid(memory, runEnd, 1) and
              ((DisasmMemoryRead(memory, word(runEnd)) and $FF) = 0) and
              not IsCodeAddress(analysis, runEnd) do begin
              Inc(runEnd);
            end;
            if (runEnd - cur) >= 2 then begin
              Break;
            end;
          end;
          Inc(cur);
        end;
        runLen := cur - runStart;
        if runLen <= 0 then begin
          Break;
        end;
        if runLen <= 4 then begin
          for i := runStart to cur - 1 do begin
            Lines.Add(#9 + '.byte' + #9 + Format('$%.2X', [DisasmMemoryRead(memory, word(i)) and $FF]) +
              #9 + '; ' + FormatByteComment(memory, i, 1));
          end;
        end
        else begin
          pos := runStart;
          while pos < cur do begin
            chunkLen := cur - pos;
            if chunkLen > 8 then begin
              chunkLen := 8;
            end;
            Lines.Add(#9 + '.byte' + #9 + FormatByteList(memory, pos, chunkLen) + #9 + '; ' +
              FormatByteComment(memory, pos, chunkLen));
            Inc(pos, chunkLen);
          end;
        end;
      end;
      Continue;
    end;
    if nextAddr > analysis.EndAddr then begin
      Break;
    end;
    cur := nextAddr;
  end;
end;

procedure RenderDisassembly(const cpu: TCPU_ClassA; const memory: TDisasmMemory; const startAddr, endAddr: integer; const options: TDisasmOptions;
  const spec: TDisasmSpec; const Lines: TStrings; warnings: TStrings; const extraRoots: TDisasmRootArray);
var
  analysis: TDisasmAnalysis;
begin
  analysis := AnalyzeDisassembly(cpu, memory, startAddr, endAddr, spec, warnings, extraRoots);
  try
    RenderDisassemblyAnalysis(analysis, memory, options, spec, Lines);
  finally
    analysis.Free;
  end;
end;

end.
