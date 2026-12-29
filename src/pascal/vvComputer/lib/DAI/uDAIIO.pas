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
unit uDAIIO;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  Classes,
  SysUtils,
  uDevice,
  uCPU,
  uDAICassette;

const
  DU_IO_DAI: DeviceSubType = 0;

  IOSubTypeName: array[0..0] of string = ('DAI IO');

type
  { TDAIIO }

{
  TDAIIO - DAI discrete I/O ($FD00-$FDFF), TMS5501 serial/keyboard/IRQ/timers ($FF00-$FFFF).

  $FD00 read: bit2 PIPGE (video vblank), bit3 PIDTR=1, bit6 PIRPI random.
  $FFxx registers (selected by address low nibble, all $FF00-$FFFF mirrored):
    read  $FFx0 TIC_SI serial receive buffer (FIFO fed by GUI/SerialInput)
    read  $FFx1 TIC_KI keyboard input: OR of selected matrix columns
    read  $FFx2 TIC_IR interrupt vector (clears the acknowledged IRQ bit)
    read  $FFx3 TIC_ST status: FE/OE/SR/RBL/XBE/IP
    write $FFx4 TIC_CM command (bit0 reset, bit2 XI7 select, bit3 INTA enable)
    write $FFx5 TIC_RR baud rate register
    write $FFx6 TIC_SO serial transmit buffer -> OnSerialOutput
    write $FFx7 TIC_KO keyboard scan mask (bit i selects column i)
    write $FFx8 TIC_IM interrupt mask
    write $FFx9-$FFxD T1..T5 8-bit one-shot timers (2MHz/128 = 15625Hz;
          value 0 expires immediately; T1..T5 -> IRQ bits 0,1,3,6,7)
  XI7 input and PIPGE come from the video timing: SetVBlank(True) during the
  2500 us vertical blanking of each 50 Hz frame (rising edge requests IRQ bit 7
  when CMD_XI7 is set). AdvanceCycles() drives the five timers only.
  The external sense input (IRQ bit 2, RST 2, firmware vector $0066) is pulsed
  by PulseSense() on writes to $F000-$F7FF (stack overflow circuit).
  Keyboard matrix follows reference/dai_m.cpp (8 columns x 7 keys).
  AdvanceCycles() is driven by the CPU cycle callback; OnInterruptChange
  notifies the host to mirror PendingInterruptMask into CPU IRQ lines.
}
  TDAISerialOutputEvent = procedure(const aValue: byte) of object;
  TDAIInterruptEvent = procedure() of object;
  TDAICycleQuery = function(): int64 of object;

  TDAIIO = class(TDevice)
  private
    FKeyboardRows: array[0..7] of byte;
    FKeyboardScanMask: byte;
    FCommand: byte;
    FRate: byte;
    FStatus: byte;
    FInterruptMask: byte;
    FIrq: byte;
    FSerialRB: byte;
    FSerialRX: TBytes;
    FLastSerialOutput: byte;
    FXi7: boolean;
    FVideoBlank: boolean;
    FLastCycle: int64;
    FTimerActive: array[0..4] of boolean;
    FTimerRemaining: array[0..4] of int64;
    FRandomState: DWord;
    FOnSerialOutput: TDAISerialOutputEvent;
    FOnInterruptChange: TDAIInterruptEvent;
    FOnGetCycles: TDAICycleQuery;
    FCassette: TDAICassette;
    function GetCassette: TDAICassette;
    function GetCurrentCycle: int64;
    function ReadKeyboard: byte;
    function ReadInterruptVector: byte;
    function NextRandomBit: byte;
    function GetInterruptLineAsserted: boolean;
    function GetPendingInterruptMask: byte;
    procedure UpdateInterrupt;
    procedure ExpireTimer(const aIndex: integer);
    function GetSerialInputCount: integer;
  public
    constructor Create(aHub: TDeviceHub = nil);
    destructor Destroy; override;
    procedure DoTask; override;
  public
    procedure Reset;
    procedure ClearKeys;
    procedure SetKeyPressed(const aColumn, aBit: integer; const aPressed: boolean);
    function HandleKey(const aKey: word; const aPressed: boolean): boolean;
    procedure SerialInput(const aValue: byte);
    procedure SerialInputText(const aText: string);
    procedure AdvanceCycles(const aCycles: int64);
    procedure PulseSense;
    procedure SetVBlank(const aActive: boolean);
    procedure AcknowledgeInterrupt(const aIndex: integer);
    property KeyboardScanMask: byte read FKeyboardScanMask;
    property LastSerialOutput: byte read FLastSerialOutput;
    property SerialInputCount: integer read GetSerialInputCount;
    property InterruptLineAsserted: boolean read GetInterruptLineAsserted;
    property PendingInterruptMask: byte read GetPendingInterruptMask;
    property VideoBlank: boolean read FVideoBlank;
    property OnSerialOutput: TDAISerialOutputEvent read FOnSerialOutput write FOnSerialOutput;
    property OnInterruptChange: TDAIInterruptEvent read FOnInterruptChange write FOnInterruptChange;
    property OnGetCycles: TDAICycleQuery read FOnGetCycles write FOnGetCycles;
    property Cassette: TDAICassette read GetCassette;
  public
    function readIO(const address: iSize16): iSize8;
    procedure writeIO(const address: iSize16; const val: iSize8);
  end;

implementation

uses
  LCLType;

  { TDAIIO }

const
  TMS_STA_FE = $01;
  TMS_STA_OE = $02;
  TMS_STA_SR = $04;
  TMS_STA_RBL = $08;
  TMS_STA_XBE = $10;
  TMS_STA_IP = $20;
  TMS_STA_FBD = $40;
  TMS_STA_SBD = $80;
  TMS_CMD_RST = $01;
  TMS_CMD_BRK = $02;
  TMS_CMD_XI7 = $04;
  TMS_CMD_IAE = $08;
  TMS_IRQ_TMR1 = $01;
  TMS_IRQ_TMR2 = $02;
  TMS_IRQ_SENS = $04;
  TMS_IRQ_TMR3 = $08;
  TMS_IRQ_RB = $10;
  TMS_IRQ_TB = $20;
  TMS_IRQ_TMR4 = $40;
  TMS_IRQ_TMR5 = $80;
  TMS_TIMER_IRQ: array[0..4] of byte = (TMS_IRQ_TMR1, TMS_IRQ_TMR2, TMS_IRQ_TMR3, TMS_IRQ_TMR4, TMS_IRQ_TMR5);
  DAI_TIMER_CYCLES = 128;
  TMS_RST_VECTOR: array[0..7] of byte = ($C7, $CF, $D7, $DF, $E7, $EF, $F7, $FF);

function DAIKeyToMatrix(const aKey: word; out aColumn, aBit: integer): boolean;
var
  k: word;
begin
  Result := True;
  aColumn := 0;
  aBit := 0;
  k := aKey;
  case k of
    // Column 0 (ff07 bit 0)
    Ord('0'): begin
      aColumn := 0;
      aBit := 0;
    end;
    Ord('8'): begin
      aColumn := 0;
      aBit := 1;
    end;
    VK_RETURN: begin
      aColumn := 0;
      aBit := 2;
    end;
    Ord('H'): begin
      aColumn := 0;
      aBit := 3;
    end;
    Ord('P'): begin
      aColumn := 0;
      aBit := 4;
    end;
    Ord('X'): begin
      aColumn := 0;
      aBit := 5;
    end;
    VK_UP: begin
      aColumn := 0;
      aBit := 6;
    end;
    // Column 1 (ff07 bit 1)
    Ord('1'): begin
      aColumn := 1;
      aBit := 0;
    end;
    Ord('9'): begin
      aColumn := 1;
      aBit := 1;
    end;
    Ord('A'): begin
      aColumn := 1;
      aBit := 2;
    end;
    Ord('I'): begin
      aColumn := 1;
      aBit := 3;
    end;
    Ord('Q'): begin
      aColumn := 1;
      aBit := 4;
    end;
    Ord('Y'): begin
      aColumn := 1;
      aBit := 5;
    end;
    VK_DOWN: begin
      aColumn := 1;
      aBit := 6;
    end;
    // Column 2 (ff07 bit 2)
    Ord('2'): begin
      aColumn := 2;
      aBit := 0;
    end;
    VK_OEM_MINUS: begin
      aColumn := 2;
      aBit := 1;
    end;
    Ord('B'): begin
      aColumn := 2;
      aBit := 2;
    end;
    Ord('J'): begin
      aColumn := 2;
      aBit := 3;
    end;
    Ord('R'): begin
      aColumn := 2;
      aBit := 4;
    end;
    Ord('Z'): begin
      aColumn := 2;
      aBit := 5;
    end;
    VK_LEFT: begin
      aColumn := 2;
      aBit := 6;
    end;
    // Column 3 (ff07 bit 3)
    Ord('3'): begin
      aColumn := 3;
      aBit := 0;
    end;
    VK_OEM_1: begin
      aColumn := 3;
      aBit := 1;
    end;
    Ord('C'): begin
      aColumn := 3;
      aBit := 2;
    end;
    Ord('K'): begin
      aColumn := 3;
      aBit := 3;
    end;
    Ord('S'): begin
      aColumn := 3;
      aBit := 4;
    end;
    VK_OEM_7: begin
      aColumn := 3;
      aBit := 5;
    end;
    VK_RIGHT: begin
      aColumn := 3;
      aBit := 6;
    end;
    // Column 4 (ff07 bit 4)
    Ord('4'): begin
      aColumn := 4;
      aBit := 0;
    end;
    VK_OEM_COMMA: begin
      aColumn := 4;
      aBit := 1;
    end;
    Ord('D'): begin
      aColumn := 4;
      aBit := 2;
    end;
    Ord('L'): begin
      aColumn := 4;
      aBit := 3;
    end;
    Ord('T'): begin
      aColumn := 4;
      aBit := 4;
    end;
    VK_OEM_4: begin
      aColumn := 4;
      aBit := 5;
    end;
    VK_TAB: begin
      aColumn := 4;
      aBit := 6;
    end;
    // Column 5 (ff07 bit 5)
    Ord('5'): begin
      aColumn := 5;
      aBit := 0;
    end;
    VK_OEM_PLUS: begin
      aColumn := 5;
      aBit := 1;
    end;
    Ord('E'): begin
      aColumn := 5;
      aBit := 2;
    end;
    Ord('M'): begin
      aColumn := 5;
      aBit := 3;
    end;
    Ord('U'): begin
      aColumn := 5;
      aBit := 4;
    end;
    VK_SPACE: begin
      aColumn := 5;
      aBit := 5;
    end;
    VK_CONTROL, VK_LCONTROL, VK_RCONTROL: begin
      aColumn := 5;
      aBit := 6;
    end;
    // Column 6 (ff07 bit 6)
    Ord('6'): begin
      aColumn := 6;
      aBit := 0;
    end;
    VK_OEM_PERIOD: begin
      aColumn := 6;
      aBit := 1;
    end;
    Ord('F'): begin
      aColumn := 6;
      aBit := 2;
    end;
    Ord('N'): begin
      aColumn := 6;
      aBit := 3;
    end;
    Ord('V'): begin
      aColumn := 6;
      aBit := 4;
    end;
    VK_INSERT: begin
      aColumn := 6;
      aBit := 5;
    end;
    VK_ESCAPE, VK_PAUSE, VK_CANCEL: begin
      aColumn := 6;
      aBit := 6;
    end;
    // Column 7 (ff07 bit 7)
    Ord('7'): begin
      aColumn := 7;
      aBit := 0;
    end;
    VK_OEM_2: begin
      aColumn := 7;
      aBit := 1;
    end;
    Ord('G'): begin
      aColumn := 7;
      aBit := 2;
    end;
    Ord('O'): begin
      aColumn := 7;
      aBit := 3;
    end;
    Ord('W'): begin
      aColumn := 7;
      aBit := 4;
    end;
    VK_DELETE, VK_BACK: begin
      aColumn := 7;
      aBit := 5;
    end;
    VK_SHIFT, VK_LSHIFT, VK_RSHIFT: begin
      aColumn := 7;
      aBit := 6;
    end;
    Ord('='): begin
      aColumn := 5;
      aBit := 1;
    end;
    else begin
      Result := False;
    end;
  end;
end;

constructor TDAIIO.Create(aHub: TDeviceHub);
begin
  inherited Create;
  FreeOnTerminate := False;
  devDef.conf.devID := DU_IO;
  devDef.conf.devSubType := DU_IO_DAI;
  devDef.conf.vendor := EIROCA;
  if (aHub <> nil) then begin
    devNum := aHub.AddDevice(Self);
  end;
  FRandomState := DWord(GetTickCount64) xor $9E3779B9;
  if FRandomState = 0 then begin
    FRandomState := $A5A55A5A;
  end;
  FCassette := TDAICassette.Create;
  Reset;
end;

destructor TDAIIO.Destroy;
begin
  Terminate;
  if Suspended then begin
    Start;
  end;
  FreeAndNil(FCassette);
  inherited Destroy;
end;

function TDAIIO.GetCassette: TDAICassette;
begin
  Result := FCassette;
end;

function TDAIIO.GetCurrentCycle: int64;
begin
  if Assigned(FOnGetCycles) then begin
    Result := FOnGetCycles();
  end
  else begin
    Result := FLastCycle;
  end;
end;

procedure TDAIIO.DoTask;
begin
  Sleep(10);
end;

procedure TDAIIO.Reset;
begin
  FKeyboardScanMask := 0;
  ClearKeys;
  FCommand := 0;
  FRate := 0;
  FInterruptMask := 0;
  FStatus := TMS_STA_XBE or TMS_STA_SR;
  FIrq := TMS_IRQ_TB;
  FSerialRB := 0;
  FLastSerialOutput := 0;
  FXi7 := False;
  FVideoBlank := False;
  FLastCycle := 0;
  FillChar(FTimerActive, SizeOf(FTimerActive), 0);
  FillChar(FTimerRemaining, SizeOf(FTimerRemaining), 0);
  SetLength(FSerialRX, 0);
  if (FCassette <> nil) then begin
    FCassette.SetMotor(False);
    FCassette.SetOutput(False);
    FCassette.Rewind;
  end;
  UpdateInterrupt;
end;

procedure TDAIIO.UpdateInterrupt;
begin
  if (FIrq and FInterruptMask) <> 0 then begin
    FStatus := FStatus or TMS_STA_IP;
  end
  else begin
    FStatus := FStatus and not TMS_STA_IP;
  end;
  if Assigned(FOnInterruptChange) then begin
    FOnInterruptChange();
  end;
end;

function TDAIIO.GetInterruptLineAsserted: boolean;
begin
  Result := ((FCommand and TMS_CMD_IAE) <> 0) and ((FIrq and FInterruptMask) <> 0);
end;

function TDAIIO.GetPendingInterruptMask: byte;
begin
  Result := FIrq and FInterruptMask;
end;

procedure TDAIIO.AcknowledgeInterrupt(const aIndex: integer);
begin
  if (aIndex >= 0) and (aIndex < 8) then begin
    FIrq := FIrq and not (1 shl aIndex);
    UpdateInterrupt;
  end;
end;

procedure TDAIIO.ExpireTimer(const aIndex: integer);
begin
  if (aIndex >= 0) and (aIndex <= 4) then begin
    FTimerActive[aIndex] := False;
    FTimerRemaining[aIndex] := 0;
    if (aIndex = 4) and ((FCommand and TMS_CMD_XI7) <> 0) then begin
      Exit;
    end;
    FIrq := FIrq or TMS_TIMER_IRQ[aIndex];
    UpdateInterrupt;
  end;
end;

procedure TDAIIO.PulseSense;
begin
  FIrq := FIrq or TMS_IRQ_SENS;
  UpdateInterrupt;
end;

procedure TDAIIO.SetVBlank(const aActive: boolean);
begin
  if (FVideoBlank = aActive) then begin
    Exit;
  end;
  FVideoBlank := aActive;
  FXi7 := aActive;
  if aActive and ((FCommand and TMS_CMD_XI7) <> 0) then begin
    FIrq := FIrq or TMS_IRQ_TMR5;
    UpdateInterrupt;
  end;
end;

procedure TDAIIO.AdvanceCycles(const aCycles: int64);
var
  delta: int64;
  i: integer;
  changed: boolean;
begin
  if (FCassette <> nil) then begin
    FCassette.AdvanceCycles(aCycles);
  end;
  if (aCycles < FLastCycle) then begin
    FLastCycle := aCycles;
    FVideoBlank := False;
    FXi7 := False;
    Exit;
  end;
  delta := aCycles - FLastCycle;
  if (delta <= 0) then begin
    Exit;
  end;
  FLastCycle := aCycles;
  changed := False;
  for i := 0 to 4 do begin
    if FTimerActive[i] then begin
      if FTimerRemaining[i] <= delta then begin
        FTimerActive[i] := False;
        FTimerRemaining[i] := 0;
        if not ((i = 4) and ((FCommand and TMS_CMD_XI7) <> 0)) then begin
          FIrq := FIrq or TMS_TIMER_IRQ[i];
          changed := True;
        end;
      end
      else begin
        Dec(FTimerRemaining[i], delta);
      end;
    end;
  end;
  if changed then begin
    UpdateInterrupt;
  end;
end;

function TDAIIO.NextRandomBit: byte;
begin
  FRandomState := FRandomState xor (FRandomState shl 13);
  FRandomState := FRandomState xor (FRandomState shr 17);
  FRandomState := FRandomState xor (FRandomState shl 5);
  Result := byte((FRandomState shr 16) and 1);
end;

function TDAIIO.GetSerialInputCount: integer;
begin
  Result := Length(FSerialRX);
end;

procedure TDAIIO.SerialInput(const aValue: byte);
var
  len: integer;
begin
  len := Length(FSerialRX);
  if len > 0 then begin
    FStatus := FStatus or TMS_STA_OE;
  end;
  SetLength(FSerialRX, len + 1);
  FSerialRX[len] := aValue;
  FStatus := FStatus or TMS_STA_RBL or TMS_STA_SR;
  FIrq := FIrq or TMS_IRQ_RB;
  UpdateInterrupt;
end;

procedure TDAIIO.SerialInputText(const aText: string);
var
  i: integer;
begin
  for i := 1 to Length(aText) do begin
    SerialInput(byte(aText[i]));
  end;
end;

procedure TDAIIO.ClearKeys;
begin
  FillChar(FKeyboardRows, SizeOf(FKeyboardRows), 0);
end;

procedure TDAIIO.SetKeyPressed(const aColumn, aBit: integer; const aPressed: boolean);
begin
  if (aColumn >= 0) and (aColumn < 8) and (aBit >= 0) and (aBit < 8) then begin
    if aPressed then begin
      FKeyboardRows[aColumn] := FKeyboardRows[aColumn] or (1 shl aBit);
    end
    else begin
      FKeyboardRows[aColumn] := FKeyboardRows[aColumn] and not (1 shl aBit);
    end;
  end;
end;

function TDAIIO.HandleKey(const aKey: word; const aPressed: boolean): boolean;
var
  column, bit: integer;
begin
  Result := DAIKeyToMatrix(aKey, column, bit);
  if Result then begin
    SetKeyPressed(column, bit, aPressed);
  end;
end;

function TDAIIO.ReadKeyboard: byte;
var
  i: integer;
begin
  Result := 0;
  for i := 0 to 7 do begin
    if (FKeyboardScanMask and (1 shl i)) <> 0 then begin
      Result := Result or FKeyboardRows[i];
    end;
  end;
end;

function TDAIIO.ReadInterruptVector: byte;
var
  i: integer;
begin
  Result := 0;
  for i := 0 to 7 do begin
    if ((FIrq and FInterruptMask) and (1 shl i)) <> 0 then begin
      Result := TMS_RST_VECTOR[i];
      FIrq := FIrq and not (1 shl i);
      UpdateInterrupt;
      Exit;
    end;
  end;
end;

function TDAIIO.readIO(const address: iSize16): iSize8;
var
  reg: integer;
begin
  Result := 0;
  if (address >= $FD00) and (address <= $FDFF) then begin
    if (address and $0F) = $00 then begin
      if (FCassette <> nil) then begin
        FCassette.AdvanceCycles(GetCurrentCycle());
      end;
      // PORI: PIDTR (serial output ready) is always high, PIPGE is vblank,
      // PIRPI is random, PICAI is cassette input data.
      Result := $08;
      if FVideoBlank then begin
        Result := Result or $04;
      end;
      if (NextRandomBit() <> 0) then begin
        Result := Result or $40;
      end;
      if (FCassette <> nil) and FCassette.InputBit then begin
        Result := Result or $80;
      end;
    end;
    Exit;
  end;
  if (address >= $FF00) and (address <= $FFFF) then begin
    reg := address and $0F;
    case reg of
      0: begin
        // TIC_SI: serial receiver buffer
        if Length(FSerialRX) > 0 then begin
          FSerialRB := FSerialRX[0];
          if Length(FSerialRX) > 1 then begin
            Move(FSerialRX[1], FSerialRX[0], Length(FSerialRX) - 1);
          end;
          SetLength(FSerialRX, Length(FSerialRX) - 1);
        end;
        Result := FSerialRB;
        FStatus := FStatus and not TMS_STA_RBL;
        FIrq := FIrq and not TMS_IRQ_RB;
        if Length(FSerialRX) > 0 then begin
          FStatus := FStatus or TMS_STA_RBL;
          FIrq := FIrq or TMS_IRQ_RB;
        end;
        UpdateInterrupt;
      end;
      1: begin
        // TIC_KI: keyboard input (bit7 = IN7 when enabled)
        Result := ReadKeyboard;
        if (FCommand and TMS_CMD_XI7) <> 0 then begin
          if FXi7 then begin
            Result := Result or $80;
          end
          else begin
            Result := Result and $7F;
          end;
        end;
      end;
      2: begin
        // TIC_IR: interrupt address
        Result := ReadInterruptVector;
      end;
      3: begin
        // TIC_ST: status
        FStatus := FStatus or TMS_STA_XBE;
        Result := FStatus;
        FStatus := FStatus and not TMS_STA_OE;
      end;
    end;
  end;
end;

procedure TDAIIO.writeIO(const address: iSize16; const val: iSize8);
var
  reg: integer;
  v: byte;
  idx: integer;
begin
  if (address >= $FD00) and (address <= $FDFF) then begin
    if ((address and $0F) = $06) and (FCassette <> nil) then begin
      FCassette.AdvanceCycles(GetCurrentCycle());
      FCassette.SetOutput((byte(val) and $01) <> 0);
      // POCM1/POCM2: 0 = motor run. With a single loaded deck, either motor
      // running moves the tape.
      FCassette.SetMotor(((byte(val) and $10) = 0) or ((byte(val) and $20) = 0));
    end;
    Exit;
  end;
  if (address >= $FF00) and (address <= $FFFF) then begin
    reg := address and $0F;
    v := byte(val);
    case reg of
      4: begin
        // TIC_CM: command register
        FCommand := v;
        if (v and TMS_CMD_RST) <> 0 then begin
          FStatus := TMS_STA_XBE or TMS_STA_SR;
          FIrq := TMS_IRQ_TB;
          FSerialRB := 0;
          SetLength(FSerialRX, 0);
          FillChar(FTimerActive, SizeOf(FTimerActive), 0);
          FillChar(FTimerRemaining, SizeOf(FTimerRemaining), 0);
          UpdateInterrupt;
        end;
      end;
      5: begin
        // TIC_RR: communications rate register
        FRate := v;
      end;
      6: begin
        // TIC_SO: serial output buffer
        FLastSerialOutput := v;
        FStatus := FStatus or TMS_STA_XBE;
        FIrq := FIrq or TMS_IRQ_TB;
        UpdateInterrupt;
        if Assigned(FOnSerialOutput) then begin
          FOnSerialOutput(v);
        end;
      end;
      7: begin
        // TIC_KO: keyboard scan mask
        FKeyboardScanMask := v;
      end;
      8: begin
        // TIC_IM: interrupt mask register
        FInterruptMask := v;
        UpdateInterrupt;
      end;
      9..13: begin
        // TIC_T1..TIC_T5: 8-bit one-shot timers, clocked at 2MHz / 128
        idx := reg - 9;
        if v = 0 then begin
          ExpireTimer(idx);
        end
        else begin
          FTimerActive[idx] := True;
          FTimerRemaining[idx] := int64(v) * DAI_TIMER_CYCLES;
        end;
      end;
    end;
  end;
end;

end.
