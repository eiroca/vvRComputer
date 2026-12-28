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
unit uDAIFPU;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  uDevice,
  uCPU,
  SysUtils;

const
  AM_SMALL = 2.71051e-20;
  AM_BIG = 9.22337e+18;
  AM_PI = 3.141592;

  AM_SR = $80; // service request on completion
  AM_SINGLE = $60; // 16 bit integer
  AM_DOUBLE = $20; // 32 bit integer
  AM_FIXED = $20; // fixed point
  AM_FLOAT = $00; // 32 bit float

  AM_NOP = $00;
  AM_SQRT = $01;
  AM_SIN = $02;
  AM_COS = $03;
  AM_TAN = $04;
  AM_ASIN = $05;
  AM_ACOS = $06;
  AM_ATAN = $07;
  AM_LOG = $08;
  AM_LN = $09;
  AM_EXP = $0A;
  AM_PWR = $0B;
  AM_ADD = $0C;
  AM_SUB = $0D;
  AM_MUL = $0E;
  AM_DIV = $0F;
  AM_FADD = $10;
  AM_FSUB = $11;
  AM_FMUL = $12;
  AM_FDIV = $13;
  AM_CHS = $14;
  AM_CHSF = $15;
  AM_MUU = $16;
  AM_PTO = $17;
  AM_POP = $18;
  AM_XCH = $19;
  AM_PUPI = $1A;
  AM_FLTD = $1C;
  AM_FLTS = $1D;
  AM_FIXD = $1E;
  AM_FIXS = $1F;

  AM_BUSY = $80;
  AM_SIGN = $40;
  AM_ZERO = $20;
  AM_ERR_MASK = $1E;
  AM_CARRY = $01;
  AM_ERR_NONE = $00;
  AM_ERR_DIV0 = $10;
  AM_ERR_NEG = $08;
  AM_ERR_ARG = $18;
  AM_ERR_UND = $04;
  AM_ERR_OVF = $02;

const
  DU_FPU_AM9511: DeviceSubType = 0;

  FPUSubTypeName: array[0..0] of string = ('AM9511');

type
{
  TDAIFPU - emulated AMD AM9511A math processor on DAI I/O map.

  Registers (selected by address bit 1):
    $FB00 data port      : push byte on write; pop byte on read (LIFO stack, 16 bytes)
    $FB02 command/status : command byte on write; status byte on read
  Addresses $FB00-$FBFF are mirrored; firmware uses $FB00 and $FB02.
  Internal values are little-endian on the stack: for 32-bit float/int the
  bytes pushed are LSB..MSB (DAI firmware writes D,C,B,A to $FB00).
  AM9511 float format: byte3 = sign(bit7) + exponent(7-bit two's complement),
  bytes0..2 = 24-bit mantissa fraction (value = mantissa/2^24 * 2^exp).
}

  TDAIFPU = class(TDevice)
  private
    FStack: array[0..15] of byte;
    FSP: integer;
    FStatus: byte;
    FOpLatch: byte;
    function StackIndex(const aOffset: integer): integer; inline;
    function GetStackByte(const aOffset: integer): byte; inline;
    procedure SetStackByte(const aOffset: integer; const aValue: byte); inline;
    procedure PushByte(const aValue: byte); inline;
    function PopByte: byte; inline;
    function ReadUnsigned(const aOffset, aSize: integer): uint32;
    function ReadSigned(const aOffset, aSize: integer): int64;
    procedure WriteSigned(const aOffset, aSize: integer; const aValue: int64);
    function ReadFloat(const aOffset: integer): double;
    procedure WriteFloat(const aOffset: integer; const aValue: double);
    procedure PushFloat(const aValue: double);
    function IsSingle: boolean; inline;
    function IsFixed: boolean; inline;
    procedure UpdateSZ;
    procedure OpNop;
    procedure OpPupi;
    procedure OpChs;
    procedure OpChsf;
    procedure OpPop;
    procedure OpPto;
    procedure OpXch;
    procedure OpFltd;
    procedure OpFlts;
    procedure OpFixd;
    procedure OpFixs;
    procedure OpAdd;
    procedure OpSub;
    procedure OpMul;
    procedure OpMuu;
    procedure OpDiv;
    procedure OpBasicF;
    procedure OpFFunc;
    procedure OpPwr;
    procedure ExecuteCommand(const aOp: byte);
  protected
    function SignalReset(const p1, p2: SignalValue): SignalValue; override;
  public
    constructor Create(aHub: TDeviceHub = nil);
    destructor Destroy; override;
    procedure DoTask; override;
    procedure Reset;
    property Status: byte read FStatus;
    property StackPointer: integer read FSP;
  public
    function readIO(const address: iSize16): iSize8;
    procedure writeIO(const address: iSize16; const val: iSize8);
  end;

implementation

uses
  Math;

  { TDAIFPU }

constructor TDAIFPU.Create(aHub: TDeviceHub);
begin
  inherited Create;
  FreeOnTerminate := False;
  devDef.conf.devID := DU_FPU;
  devDef.conf.devSubType := DU_FPU_AM9511;
  devDef.conf.vendor := EIROCA;
  if (aHub <> nil) then begin
    devNum := aHub.AddDevice(Self);
  end;
  Reset;
end;

destructor TDAIFPU.Destroy;
begin
  Terminate;
  if Suspended then begin
    Start;
  end;
  inherited Destroy;
end;

procedure TDAIFPU.DoTask;
begin
  Sleep(10);
end;

procedure TDAIFPU.Reset;
begin
  FSP := 0;
  FStatus := 0;
  FOpLatch := 0;
  FillChar(FStack, SizeOf(FStack), 0);
end;

function TDAIFPU.SignalReset(const p1, p2: SignalValue): SignalValue;
begin
  Reset;
  Result := inherited SignalReset(p1, p2);
end;

function TDAIFPU.StackIndex(const aOffset: integer): integer;
begin
  Result := (FSP + aOffset) mod 16;
  if Result < 0 then begin
    Inc(Result, 16);
  end;
end;

function TDAIFPU.GetStackByte(const aOffset: integer): byte;
begin
  Result := FStack[StackIndex(aOffset)];
end;

procedure TDAIFPU.SetStackByte(const aOffset: integer; const aValue: byte);
begin
  FStack[StackIndex(aOffset)] := aValue;
end;

procedure TDAIFPU.PushByte(const aValue: byte);
begin
  FStack[FSP] := aValue;
  FSP := (FSP + 1) and $0F;
end;

function TDAIFPU.PopByte: byte;
begin
  FSP := (FSP + 15) and $0F;
  Result := FStack[FSP];
end;

function TDAIFPU.ReadUnsigned(const aOffset, aSize: integer): uint32;
var
  i: integer;
begin
  Result := 0;
  for i := 0 to aSize - 1 do begin
    Result := Result or (uint32(GetStackByte(aOffset + i)) shl (8 * i));
  end;
end;

function TDAIFPU.ReadSigned(const aOffset, aSize: integer): int64;
var
  v: uint32;
begin
  v := ReadUnsigned(aOffset, aSize);
  if (aSize = 2) then begin
    Result := int64(v and $FFFF);
    if ((v and $8000) <> 0) then begin
      Dec(Result, $10000);
    end;
  end
  else if (aSize = 4) then begin
    Result := int64(v);
    if ((v and $80000000) <> 0) then begin
      Dec(Result, $100000000);
    end;
  end
  else begin
    Result := int64(v);
  end;
end;

procedure TDAIFPU.WriteSigned(const aOffset, aSize: integer; const aValue: int64);
var
  i: integer;
  v: uint64;
begin
  v := uint64(aValue);
  for i := 0 to aSize - 1 do begin
    SetStackByte(aOffset + i, byte((v shr (8 * i)) and $FF));
  end;
end;

function TDAIFPU.ReadFloat(const aOffset: integer): double;
var
  b0, b1, b2, expByte: byte;
  mant: uint32;
  expVal: integer;
begin
  b0 := GetStackByte(aOffset);
  b1 := GetStackByte(aOffset + 1);
  b2 := GetStackByte(aOffset + 2);
  expByte := GetStackByte(aOffset + 3);
  if ((b2 and $80) = 0) then begin
    Result := 0.0;
    Exit;
  end;
  mant := (uint32(b2) shl 16) or (uint32(b1) shl 8) or uint32(b0);
  expVal := expByte and $7F;
  if expVal >= 64 then begin
    Dec(expVal, 128);
  end;
  Result := Ldexp(mant / 16777216.0, expVal);
  if ((expByte and $80) <> 0) then begin
    Result := -Result;
  end;
end;

procedure TDAIFPU.WriteFloat(const aOffset: integer; const aValue: double);
var
  absv: double;
  m: Extended;
  ex: integer;
  mant: int64;
  signByte, expByte: byte;
  i: integer;
begin
  if (aValue = 0.0) then begin
    for i := 0 to 3 do begin
      SetStackByte(aOffset + i, 0);
    end;
    Exit;
  end;
  signByte := 0;
  absv := aValue;
  if (aValue < 0.0) then begin
    signByte := $80;
    absv := -aValue;
  end;
  Frexp(absv, m, ex);
  mant := Round(m * 16777216.0);
  if (mant >= $1000000) then begin
    mant := $800000;
    Inc(ex);
  end;
  if (mant < $800000) then begin
    mant := $800000;
  end;
  expByte := signByte or byte(ex and $7F);
  SetStackByte(aOffset, byte(mant and $FF));
  SetStackByte(aOffset + 1, byte((mant shr 8) and $FF));
  SetStackByte(aOffset + 2, byte((mant shr 16) and $FF));
  SetStackByte(aOffset + 3, expByte);
end;

procedure TDAIFPU.PushFloat(const aValue: double);
begin
  WriteFloat(0, aValue);
  FSP := (FSP + 4) and $0F;
  FOpLatch := AM_FLOAT;
end;

function TDAIFPU.IsSingle: boolean;
begin
  Result := (FOpLatch and AM_SINGLE) = AM_SINGLE;
end;

function TDAIFPU.IsFixed: boolean;
begin
  Result := (FOpLatch and AM_FIXED) <> 0;
end;

procedure TDAIFPU.UpdateSZ;
var
  z, s: boolean;
begin
  z := False;
  if IsSingle then begin
    z := ((GetStackByte(-1) or GetStackByte(-2)) = 0);
  end
  else if IsFixed then begin
    z := ((GetStackByte(-1) or GetStackByte(-2) or GetStackByte(-3) or GetStackByte(-4)) = 0);
  end
  else begin
    z := ((GetStackByte(-2) and $80) = 0);
  end;
  if z then begin
    FStatus := FStatus or AM_ZERO;
  end;
  s := (GetStackByte(-1) and $80) <> 0;
  if s then begin
    FStatus := FStatus or AM_SIGN;
  end;
end;

procedure TDAIFPU.OpNop;
begin
  FStatus := 0;
end;

procedure TDAIFPU.OpPupi;
begin
  PushByte($DA);
  PushByte($0F);
  PushByte($C9);
  PushByte($02);
  UpdateSZ;
end;

procedure TDAIFPU.OpChs;
var
  size: integer;
  off: integer;
  v: int64;
  minV: int64;
begin
  if IsSingle then begin
    size := 2;
  end
  else begin
    size := 4;
  end;
  off := -size;
  v := ReadSigned(off, size);
  if size = 2 then begin
    minV := -32768;
  end
  else begin
    minV := -int64(2147483648);
  end;
  if (v = minV) then begin
    FStatus := FStatus or AM_ERR_OVF;
  end;
  WriteSigned(off, size, -v);
  UpdateSZ;
end;

procedure TDAIFPU.OpChsf;
begin
  if ((GetStackByte(-2) and $80) <> 0) then begin
    SetStackByte(-1, GetStackByte(-1) xor $80);
  end;
  UpdateSZ;
end;

procedure TDAIFPU.OpPop;
var
  size: integer;
begin
  if IsSingle then begin
    size := 2;
  end
  else begin
    size := 4;
  end;
  FSP := (FSP + 16 - size) and $0F;
  UpdateSZ;
end;

procedure TDAIFPU.OpPto;
var
  size, i: integer;
  tmp: array[0..3] of byte;
begin
  if IsSingle then begin
    size := 2;
  end
  else begin
    size := 4;
  end;
  for i := 0 to size - 1 do begin
    tmp[i] := GetStackByte(-size + i);
  end;
  for i := 0 to size - 1 do begin
    PushByte(tmp[i]);
  end;
  UpdateSZ;
end;

procedure TDAIFPU.OpXch;
var
  size, i: integer;
  a, b: byte;
begin
  if IsSingle then begin
    size := 2;
  end
  else begin
    size := 4;
  end;
  for i := 0 to size - 1 do begin
    a := GetStackByte(-size + i);
    b := GetStackByte(-2 * size + i);
    SetStackByte(-size + i, b);
    SetStackByte(-2 * size + i, a);
  end;
  UpdateSZ;
end;

procedure TDAIFPU.OpFltd;
var
  b1, b2, b3, b4: byte;
  v: uint32;
  n: int64;
begin
  b1 := PopByte;
  b2 := PopByte;
  b3 := PopByte;
  b4 := PopByte;
  v := (uint32(b1) shl 24) or (uint32(b2) shl 16) or (uint32(b3) shl 8) or uint32(b4);
  n := int64(v);
  if ((v and $80000000) <> 0) then begin
    n := n - $100000000;
  end;
  PushFloat(double(n));
  UpdateSZ;
end;

procedure TDAIFPU.OpFlts;
var
  b1, b2: byte;
  n: int64;
begin
  b1 := PopByte;
  b2 := PopByte;
  n := int64((b1 shl 8) or b2);
  if (n >= 32768) then begin
    n := n - 65536;
  end;
  PushFloat(double(n));
  UpdateSZ;
end;

procedure TDAIFPU.OpFixd;
var
  x: double;
  n: int64;
  v: uint64;
  i: integer;
begin
  x := ReadFloat(-4);
  if (x < -2147483648.0) or (x > 2147483647.0) then begin
    FStatus := FStatus or AM_ERR_OVF;
    UpdateSZ;
    Exit;
  end;
  FSP := (FSP + 12) and $0F;
  n := Trunc(x);
  v := uint64(n);
  for i := 0 to 3 do begin
    PushByte(byte((v shr (8 * i)) and $FF));
  end;
  FOpLatch := AM_DOUBLE;
  UpdateSZ;
end;

procedure TDAIFPU.OpFixs;
var
  x: double;
  n: int64;
  v: uint64;
begin
  x := ReadFloat(-4);
  if (x < -32768.0) or (x > 32767.0) then begin
    FStatus := FStatus or AM_ERR_OVF;
    UpdateSZ;
    Exit;
  end;
  FSP := (FSP + 12) and $0F;
  n := Trunc(x);
  v := uint64(n);
  PushByte(byte(v and $FF));
  PushByte(byte((v shr 8) and $FF));
  FOpLatch := AM_SINGLE;
  UpdateSZ;
end;

procedure TDAIFPU.OpAdd;
var
  size, nosOff, tosOff: integer;
  a, b, res, minV, maxV: int64;
  ua, ub, uMask: uint64;
begin
  if IsSingle then begin
    size := 2;
  end
  else begin
    size := 4;
  end;
  nosOff := -2 * size;
  tosOff := -size;
  a := ReadSigned(nosOff, size);
  b := ReadSigned(tosOff, size);
  res := a + b;
  if size = 2 then begin
    minV := -32768;
    maxV := 32767;
    uMask := $FFFF;
  end
  else begin
    minV := -int64(2147483648);
    maxV := int64(2147483647);
    uMask := (uint64(1) shl 32) - 1;
  end;
  if (res < minV) or (res > maxV) then begin
    FStatus := FStatus or AM_ERR_OVF;
  end;
  ua := uint64(uint32(a)) and uMask;
  ub := uint64(uint32(b)) and uMask;
  if ((ua + ub) > uMask) then begin
    FStatus := FStatus or AM_CARRY;
  end;
  WriteSigned(nosOff, size, res);
  FSP := (FSP + 16 - size) and $0F;
  UpdateSZ;
end;

procedure TDAIFPU.OpSub;
var
  size, nosOff, tosOff: integer;
  a, b, res, minV, maxV: int64;
  ua, ub, uMask: uint64;
begin
  if IsSingle then begin
    size := 2;
  end
  else begin
    size := 4;
  end;
  nosOff := -2 * size;
  tosOff := -size;
  a := ReadSigned(nosOff, size);
  b := ReadSigned(tosOff, size);
  res := a - b;
  if size = 2 then begin
    minV := -32768;
    maxV := 32767;
    uMask := $FFFF;
  end
  else begin
    minV := -int64(2147483648);
    maxV := int64(2147483647);
    uMask := (uint64(1) shl 32) - 1;
  end;
  if (res < minV) or (res > maxV) then begin
    FStatus := FStatus or AM_ERR_OVF;
  end;
  ua := uint64(uint32(a)) and uMask;
  ub := uint64(uint32(b)) and uMask;
  if (ua < ub) then begin
    FStatus := FStatus or AM_CARRY;
  end;
  WriteSigned(nosOff, size, res);
  FSP := (FSP + 16 - size) and $0F;
  UpdateSZ;
end;

procedure TDAIFPU.OpMul;
var
  size, nosOff, tosOff: integer;
  a, b, full, res, minV, maxV: int64;
  bits: integer;
  divv: int64;
begin
  if IsSingle then begin
    size := 2;
  end
  else begin
    size := 4;
  end;
  nosOff := -2 * size;
  tosOff := -size;
  a := ReadSigned(nosOff, size);
  b := ReadSigned(tosOff, size);
  full := a * b;
  if (FOpLatch and $1F) = AM_MUL then begin
    if size = 2 then begin
      minV := -32768;
      maxV := 32767;
    end
    else begin
      minV := -int64(2147483648);
      maxV := int64(2147483647);
    end;
    if (full < minV) or (full > maxV) then begin
      FStatus := FStatus or AM_ERR_OVF;
    end;
    res := full;
  end
  else begin
    bits := size * 8;
    divv := int64(1) shl bits;
    if full >= 0 then begin
      res := full div divv;
    end
    else begin
      res := -(((-full) + divv - 1) div divv);
    end;
  end;
  WriteSigned(nosOff, size, res);
  FSP := (FSP + 16 - size) and $0F;
  UpdateSZ;
end;

procedure TDAIFPU.OpMuu;
begin
  OpMul;
end;

procedure TDAIFPU.OpDiv;
var
  size, nosOff, tosOff: integer;
  a, b, res: int64;
begin
  if IsSingle then begin
    size := 2;
  end
  else begin
    size := 4;
  end;
  nosOff := -2 * size;
  tosOff := -size;
  a := ReadSigned(nosOff, size);
  b := ReadSigned(tosOff, size);
  if (b = 0) then begin
    FStatus := FStatus or AM_ERR_DIV0;
    res := 0;
  end
  else begin
    res := a div b;
  end;
  WriteSigned(nosOff, size, res);
  FSP := (FSP + 16 - size) and $0F;
  UpdateSZ;
end;

procedure TDAIFPU.OpBasicF;
var
  a, b, r: double;
  m: Extended;
  ex: integer;
  op: byte;
begin
  a := ReadFloat(-4);
  b := ReadFloat(-8);
  op := FOpLatch and $1F;
  case op of
    AM_FADD: begin
      r := a + b;
    end;
    AM_FSUB: begin
      r := b - a;
    end;
    AM_FMUL: begin
      r := a * b;
    end;
    AM_FDIV: begin
      if (a = 0.0) then begin
        r := b;
        FStatus := FStatus or AM_ERR_DIV0;
      end
      else begin
        r := b / a;
      end;
    end;
    else begin
      r := 0.0;
    end;
  end;
  Frexp(r, m, ex);
  if (ex > 63) then begin
    FStatus := FStatus or AM_ERR_OVF;
    Dec(ex, 128);
  end
  else if (ex < -64) then begin
    FStatus := FStatus or AM_ERR_UND;
    Inc(ex, 128);
  end;
  r := Ldexp(m, ex);
  WriteFloat(-8, r);
  FSP := (FSP + 12) and $0F;
  FOpLatch := AM_FLOAT;
  UpdateSZ;
end;

procedure TDAIFPU.OpFFunc;
var
  a, x: double;
  m: Extended;
  ex: integer;
  ok: boolean;
  op: byte;
begin
  a := ReadFloat(-4);
  x := a;
  ok := True;
  op := FOpLatch and $1F;
  case op of
    AM_SQRT: begin
      if (a < 0.0) then begin
        FStatus := FStatus or AM_ERR_NEG;
        ok := False;
      end
      else begin
        x := Sqrt(x);
      end;
    end;
    AM_EXP: begin
      if (a < -32.0) or (a > 32.0) then begin
        FStatus := FStatus or AM_ERR_ARG;
        ok := False;
      end
      else begin
        x := Exp(x);
      end;
    end;
    AM_SIN: begin
      x := Sin(x);
    end;
    AM_COS: begin
      x := Cos(x);
    end;
    AM_TAN: begin
      if (a >= (1.0 / 4096.0)) then begin
        x := Tan(x);
      end;
    end;
    AM_LN: begin
      if (a < 0.0) then begin
        FStatus := FStatus or AM_ERR_NEG;
        ok := False;
      end
      else begin
        x := Ln(x);
      end;
    end;
    AM_LOG: begin
      if (a < 0.0) then begin
        FStatus := FStatus or AM_ERR_NEG;
        ok := False;
      end
      else begin
        x := Log10(x);
      end;
    end;
    AM_ASIN: begin
      if (a < -1.0) or (a > 1.0) then begin
        FStatus := FStatus or AM_ERR_ARG;
        ok := False;
      end
      else begin
        x := ArcSin(x);
      end;
    end;
    AM_ACOS: begin
      if (a < -1.0) or (a > 1.0) then begin
        FStatus := FStatus or AM_ERR_ARG;
        ok := False;
      end
      else begin
        x := ArcCos(x);
      end;
    end;
    AM_ATAN: begin
      x := ArcTan(x);
    end;
  end;
  if ok then begin
    Frexp(x, m, ex);
    if (ex > 63) then begin
      FStatus := FStatus or AM_ERR_OVF;
      ok := False;
    end
    else if (ex < -64) then begin
      FStatus := FStatus or AM_ERR_UND;
      ok := False;
    end;
  end;
  if ok then begin
    WriteFloat(-4, x);
  end;
  FOpLatch := AM_FLOAT;
  UpdateSZ;
end;

procedure TDAIFPU.OpPwr;
var
  a, b, x: double;
  m: Extended;
  ex: integer;
  ok: boolean;
begin
  a := ReadFloat(-4);
  b := ReadFloat(-8);
  ok := True;
  x := 0.0;
  if (b < 0.0) then begin
    FStatus := FStatus or AM_ERR_NEG;
    ok := False;
  end
  else begin
    x := a * Ln(b);
    if (x < -32.0) or (x > 32.0) then begin
      FStatus := FStatus or AM_ERR_ARG;
      ok := False;
    end
    else begin
      x := Exp(x);
      Frexp(x, m, ex);
      if (ex > 63) then begin
        FStatus := FStatus or AM_ERR_OVF;
        ok := False;
      end
      else if (ex < -64) then begin
        FStatus := FStatus or AM_ERR_UND;
        ok := False;
      end;
    end;
  end;
  if ok then begin
    WriteFloat(-8, x);
    FSP := (FSP + 12) and $0F;
  end;
  UpdateSZ;
end;

procedure TDAIFPU.ExecuteCommand(const aOp: byte);
begin
  FOpLatch := aOp;
  FStatus := AM_BUSY;
  case (aOp and $1F) of
    AM_NOP: begin
      OpNop;
    end;
    AM_PUPI: begin
      OpPupi;
    end;
    AM_CHS: begin
      OpChs;
    end;
    AM_CHSF: begin
      OpChsf;
    end;
    AM_POP: begin
      OpPop;
    end;
    AM_PTO: begin
      OpPto;
    end;
    AM_XCH: begin
      OpXch;
    end;
    AM_FLTD: begin
      OpFltd;
    end;
    AM_FLTS: begin
      OpFlts;
    end;
    AM_FIXD: begin
      OpFixd;
    end;
    AM_FIXS: begin
      OpFixs;
    end;
    AM_ADD: begin
      OpAdd;
    end;
    AM_SUB: begin
      OpSub;
    end;
    AM_MUL: begin
      OpMul;
    end;
    AM_MUU: begin
      OpMuu;
    end;
    AM_DIV: begin
      OpDiv;
    end;
    AM_FADD, AM_FSUB, AM_FMUL, AM_FDIV: begin
      OpBasicF;
    end;
    AM_SQRT, AM_EXP, AM_SIN, AM_COS, AM_TAN, AM_LOG, AM_LN, AM_ASIN, AM_ACOS, AM_ATAN: begin
      OpFFunc;
    end;
    AM_PWR: begin
      OpPwr;
    end;
    else begin
    end;
  end;
  FStatus := FStatus and not AM_BUSY;
end;

function TDAIFPU.readIO(const address: iSize16): iSize8;
begin
  if ((address and 2) <> 0) then begin
    Result := FStatus;
  end
  else begin
    Result := PopByte;
  end;
end;

procedure TDAIFPU.writeIO(const address: iSize16; const val: iSize8);
begin
  if ((address and 2) <> 0) then begin
    ExecuteCommand(byte(val));
  end
  else begin
    PushByte(byte(val));
  end;
end;

end.
