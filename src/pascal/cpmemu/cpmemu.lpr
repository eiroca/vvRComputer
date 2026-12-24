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
program cpmemu;

{$mode objfpc}{$H+}

uses
  {$ifdef unix}
  cthreads,
  {$endif}
  Classes,
  SysUtils,
  uCPU,
  uCPU_8080,
  uCPU_8085,
  uEmuCPM,
  uMisc,
  uDeviceMMU;

const
  COM_LOAD_ADDR = $0100;

type
  TConsoleTerminal = class(TInterfacedObject, ITerminal)
  public
    procedure ClearScreen();
    procedure ScrollUp();
    procedure WriteChar(E: iSize8);
  end;

  { TTraceLogger }

  TTraceLogger = class
  private
    FCPU: TCPU_8080;
    FLevel: integer;
    FStream: TFileStream;
    procedure WriteLine(const s: string);
  public
    constructor Create(const fileName: string; const aLevel: integer; const aCPU: TCPU_8080);
    destructor Destroy; override;
    procedure HandleTrace(const trace: RCPUStatus);
    function breakpoint(): boolean;
  end;

  procedure TConsoleTerminal.ClearScreen();
  begin
    // Console output is a byte stream; there is no screen buffer to clear.
  end;

  procedure TConsoleTerminal.ScrollUp();
  begin
    // Console output is a byte stream; scrolling is handled by the terminal.
  end;

  procedure TConsoleTerminal.WriteChar(E: iSize8);
  begin
    Write(Chr(E and $FF));
    Flush(Output);
  end;

  function FormatInstruction(const info: RCPUInfo; const status: RCPUStatus): string;
  var
    Text: string;
  begin
    if status.instr <> nil then begin
      Text := Format(StringReplace(status.instr^.def^.fmt, TAB, ' ', [rfReplaceAll]), [status.instr^.operand]);
      Result := IntToHex(status.instr^.addr, 4) + ': ' + Text;
    end
    else begin
      Result := IntToHex(status.regs[info.PCreg], 4) + ': interrupt';
    end;
  end;

  constructor TTraceLogger.Create(const fileName: string; const aLevel: integer; const aCPU: TCPU_8080);
  begin
    inherited Create;
    FCPU := aCPU;
    FLevel := aLevel;
    FStream := TFileStream.Create(fileName, fmCreate);
  end;

  destructor TTraceLogger.Destroy;
  begin
    FStream.Free;
    inherited Destroy;
  end;

  procedure TTraceLogger.WriteLine(const s: string);
  var
    line: string;
  begin
    line := s + LineEnding;
    FStream.WriteBuffer(line[1], Length(line));
  end;

  procedure TTraceLogger.HandleTrace(const trace: RCPUStatus);
  begin
    if FLevel >= 2 then begin
      WriteLine(CreateTrace(FCPU.Info, trace, nil));
    end
    else begin
      WriteLine(FormatInstruction(FCPU.Info, trace));
    end;
  end;

  function TTraceLogger.breakpoint(): boolean;
  begin
    Result := True;
  end;

  procedure LoadTestProgram(const mem: TMemory64K);
  begin
    // Same program as TestEmuCPM.TestToolkitCPMConsoleCalls:
    // MVI C,2; MVI E,'A'; MVI D,0; CALL $0005; MVI C,9; LXI D,$0200;
    // CALL $0005; HLT
    mem.LoadBytes($0100, [$0E, $02, $1E, Ord('A'), $16, $00, $CD, $05, $00, $0E, $09, $11, $00, $02, $CD, $05, $00, $76]);
    // Message: CR LF 'H' 'i' '$'
    mem.LoadBytes($0200, [13, 10, Ord('H'), Ord('i'), Ord('$')]);
  end;

  procedure Fail(const message: string; const exitCode: integer = 1);
  begin
    WriteLn(StdErr, 'cpmemu: ' + message);
    Halt(exitCode);
  end;

  procedure ParseCommandLine(out path: string; out verbosity: integer; out cpuMode: boolean);
  var
    i: integer;
    arg: string;
  begin
    cpuMode := False;
    path := '';
    verbosity := 0;
    for i := 1 to ParamCount do begin
      arg := ParamStr(i);
      if arg = '-v' then begin
        if verbosity < 1 then begin
          verbosity := 1;
        end;
      end
      else if arg = '-vv' then begin
        verbosity := 2;
      end
      else if arg = '-e' then begin
        cpuMode := True;
      end
      else if (Length(arg) > 0) and (arg[1] = '-') then begin
        Fail('unknown option: ' + arg + LineEnding + 'usage: cpmemu [-v|-vv] [-e] [application.com|application.prg]', 2);
      end
      else if path <> '' then begin
        Fail('usage: cpmemu [-v|-vv] [-e] [application.com|application.prg]', 2);
      end
      else begin
        path := arg;
      end;
    end;
  end;

var
  mem: TMemory64K;
  cpu: TCPU_8080;
  toolkit: TToolkitCPM;
  term: TConsoleTerminal;
  logger: TTraceLogger;
  path, ext: string;
  verbosity: integer;
  addr: integer;
  cpuMode: boolean;
begin
  ParseCommandLine(path, verbosity, cpuMode);
  mem := TMemory64K.Create;
  if (cpuMode) then begin
    cpu := TCPU_8085.Create;
  end
  else begin
    cpu := TCPU_8080.Create;
  end;
  toolkit := nil;
  logger := nil;
  try
    cpu.ReadMem := @mem.ReadMem;
    cpu.WriteMem := @mem.WriteMem;
    cpu.ReadIO := @mem.ReadIO;
    cpu.WriteIO := @mem.WriteIO;
    cpu.Reset;

    term := TConsoleTerminal.Create;
    // TToolkitCPM owns the ITerminal reference and releases it in its destructor.
    toolkit := TToolkitCPM.Create(cpu, term);

    if path = '' then begin
      LoadTestProgram(mem);
      addr := $0100;
    end
    else begin
      if ExtractFileExt(path) = '' then begin
        path := path + '.PRG';
      end;
      ext := LowerCase(ExtractFileExt(path));
      if ext = '.prg' then begin
        addr := mem.LoadPRG(path);
        case addr of
          -1: begin
            Fail('file not found: ' + path);
          end;
          -2: begin
            Fail('invalid PRG file (too short): ' + path);
          end;
          -3: begin
            Fail('PRG file does not fit in 64KB memory: ' + path);
          end;
        end;
        if addr < 0 then begin
          Fail('error ' + IntToStr(addr) + ' loading PRG file: ' + path);
        end;
      end
      else if ext = '.com' then begin
        if not mem.LoadBIN(path, COM_LOAD_ADDR) then begin
          if not FileExists(path) then begin
            Fail('file not found: ' + path);
          end;
          Fail('cannot load COM file (missing or too large): ' + path);
        end;
        addr := COM_LOAD_ADDR;
      end
      else begin
        Fail('unsupported file type: ' + path);
      end;
    end;
    try
      logger := TTraceLogger.Create('execution.log', verbosity, cpu);
    except
      on E: Exception do begin
        Fail('cannot create execution.log: ' + E.Message);
      end;
    end;
    if verbosity > 0 then begin
      Writeln('Running in debug mode');
      cpu.RunDebug(addr, -1, @logger.HandleTrace);
    end
    else begin
      cpu.Run(addr, -1);
    end;
  finally
    FreeAndNil(logger);
    FreeAndNil(toolkit);
    FreeAndNil(cpu);
    FreeAndNil(mem);
  end;
end.
