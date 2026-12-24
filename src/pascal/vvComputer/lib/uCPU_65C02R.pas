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
unit uCPU_65C02R;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  uCPU, uCPU_6502, uCPU_65C02,
  Classes, SysUtils;

type

  { TCPU_65C02R }

  TCPU_65C02R = class(TCPU_65C02)
  protected
    procedure int_SMB(const t: iSize8); inline;
    procedure int_RMB(const t: iSize8); inline;
    procedure int_BBR(const t: iSize8); inline;
    procedure int_BBS(const t: iSize8); inline;
  protected // Rockwell 65C02 base opcodes
    procedure op_BBR0_dp_rel8; inline;
    procedure op_BBR1_dp_rel8; inline;
    procedure op_BBR2_dp_rel8; inline;
    procedure op_BBR3_dp_rel8; inline;
    procedure op_BBR4_dp_rel8; inline;
    procedure op_BBR5_dp_rel8; inline;
    procedure op_BBR6_dp_rel8; inline;
    procedure op_BBR7_dp_rel8; inline;
    procedure op_BBS0_dp_rel8; inline;
    procedure op_BBS1_dp_rel8; inline;
    procedure op_BBS2_dp_rel8; inline;
    procedure op_BBS3_dp_rel8; inline;
    procedure op_BBS4_dp_rel8; inline;
    procedure op_BBS5_dp_rel8; inline;
    procedure op_BBS6_dp_rel8; inline;
    procedure op_BBS7_dp_rel8; inline;
    procedure op_RMB0_dp; inline;
    procedure op_RMB1_dp; inline;
    procedure op_RMB2_dp; inline;
    procedure op_RMB3_dp; inline;
    procedure op_RMB4_dp; inline;
    procedure op_RMB5_dp; inline;
    procedure op_RMB6_dp; inline;
    procedure op_RMB7_dp; inline;
    procedure op_SMB0_dp; inline;
    procedure op_SMB1_dp; inline;
    procedure op_SMB2_dp; inline;
    procedure op_SMB3_dp; inline;
    procedure op_SMB4_dp; inline;
    procedure op_SMB5_dp; inline;
    procedure op_SMB6_dp; inline;
    procedure op_SMB7_dp; inline;
  private
    procedure Init65C02Rockwell();
  public
    constructor Create;
    function ExecuteOpcode: POpcode; override;
    function Run(var addr: iSize16; steps: integer = -1): integer; override;
  end;

implementation

constructor TCPU_65C02R.Create;
begin
  inherited CreateBase;
  Init65C02Rockwell();
  Reset;
end;

procedure TCPU_65C02R.Init65C02Rockwell();
begin
  {$include CPUTable_65C02R.inc}
end;

procedure TCPU_65C02R.int_SMB(const t: iSize8); inline;
var
  v: iSize8;
  addr: iSize16;
begin
  addr := ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  addr := DP_Base + addr;
  v := ReadMemFast(addr);
  v := v or t;
  WriteMemFast(addr, v);
end;

procedure TCPU_65C02R.int_RMB(const t: iSize8); inline;
var
  v: iSize8;
  addr: iSize16;
begin
  addr := ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  addr := DP_Base + addr;
  v := ReadMemFast(addr);
  v := v and (not t);
  WriteMemFast(addr, v);
end;

procedure TCPU_65C02R.int_BBR(const t: iSize8); inline;
var
  dp, rel: iSize8;
  v: iSize8;
begin
  dp := ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  rel := int8(ReadMemFast(PC));
  PC := (PC + 1) and $FFFF;
  v := ReadMemFast(dp);
  if (v and t) = 0 then begin
    PC := (PC + rel) and $FFFF;
  end;
end;

procedure TCPU_65C02R.int_BBS(const t: iSize8); inline;
var
  dp, rel: iSize8;
  v: iSize8;
begin
  dp := ReadMemFast(PC);
  PC := (PC + 1) and $FFFF;
  rel := int8(ReadMemFast(PC));
  PC := (PC + 1) and $FFFF;
  v := ReadMemFast(dp);
  if (v and t) <> 0 then begin
    PC := (PC + rel) and $FFFF;
  end;
end;


procedure TCPU_65C02R.op_BBR0_dp_rel8; inline;
begin
  int_BBR($01);
  Inc(FCycles, 2);
end;

procedure TCPU_65C02R.op_BBR1_dp_rel8; inline;
begin
  int_BBR($02);
  Inc(FCycles, 2);
end;

procedure TCPU_65C02R.op_BBR2_dp_rel8; inline;
begin
  int_BBR($04);
  Inc(FCycles, 2);
end;

procedure TCPU_65C02R.op_BBR3_dp_rel8; inline;
begin
  int_BBR($08);
  Inc(FCycles, 2);
end;

procedure TCPU_65C02R.op_BBR4_dp_rel8; inline;
begin
  int_BBR($10);
  Inc(FCycles, 2);
end;

procedure TCPU_65C02R.op_BBR5_dp_rel8; inline;
begin
  int_BBR($20);
  Inc(FCycles, 2);
end;

procedure TCPU_65C02R.op_BBR6_dp_rel8; inline;
begin
  int_BBR($40);
  Inc(FCycles, 2);
end;

procedure TCPU_65C02R.op_BBR7_dp_rel8; inline;
begin
  int_BBR($80);
  Inc(FCycles, 2);
end;

procedure TCPU_65C02R.op_BBS0_dp_rel8; inline;
begin
  int_BBS($01);
  Inc(FCycles, 2);
end;

procedure TCPU_65C02R.op_BBS1_dp_rel8; inline;
begin
  int_BBS($02);
  Inc(FCycles, 2);
end;

procedure TCPU_65C02R.op_BBS2_dp_rel8; inline;
begin
  int_BBS($04);
  Inc(FCycles, 2);
end;

procedure TCPU_65C02R.op_BBS3_dp_rel8; inline;
begin
  int_BBS($08);
  Inc(FCycles, 2);
end;

procedure TCPU_65C02R.op_BBS4_dp_rel8; inline;
begin
  int_BBS($10);
  Inc(FCycles, 2);
end;

procedure TCPU_65C02R.op_BBS5_dp_rel8; inline;
begin
  int_BBS($20);
  Inc(FCycles, 2);
end;

procedure TCPU_65C02R.op_BBS6_dp_rel8; inline;
begin
  int_BBS($40);
  Inc(FCycles, 2);
end;

procedure TCPU_65C02R.op_BBS7_dp_rel8; inline;
begin
  int_BBS($80);
  Inc(FCycles, 2);
end;

procedure TCPU_65C02R.op_RMB0_dp; inline;
begin
  int_RMB(%00000001);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02R.op_RMB1_dp; inline;
begin
  int_RMB(%00000010);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02R.op_RMB2_dp; inline;
begin
  int_RMB(%00000100);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02R.op_RMB3_dp; inline;
begin
  int_RMB(%00001000);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02R.op_RMB4_dp; inline;
begin
  int_RMB(%00010000);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02R.op_RMB5_dp; inline;
begin
  int_RMB(%00100000);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02R.op_RMB6_dp; inline;
begin
  int_RMB(%01000000);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02R.op_RMB7_dp; inline;
begin
  int_RMB(%10000000);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02R.op_SMB0_dp; inline;
begin
  int_SMB(%00000001);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02R.op_SMB1_dp; inline;
begin
  int_SMB(%00000010);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02R.op_SMB2_dp; inline;
begin
  int_SMB(%00000100);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02R.op_SMB3_dp; inline;
begin
  int_SMB(%00001000);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02R.op_SMB4_dp; inline;
begin
  int_SMB(%00010000);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02R.op_SMB5_dp; inline;
begin
  int_SMB(%00100000);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02R.op_SMB6_dp; inline;
begin
  int_SMB(%01000000);
  Inc(FCycles, 5);
end;

procedure TCPU_65C02R.op_SMB7_dp; inline;
begin
  int_SMB(%10000000);
  Inc(FCycles, 5);
end;

function TCPU_65C02R.ExecuteOpcode: POpcode;
var
  opcode: iSize8;
begin
  {$include CPUClassExecuteOpcode_Header.inc}
  {$include CPUDispatch_65C02R.inc}
  {$include CPUClassExecuteOpcode_Footer.inc}
end;

function TCPU_65C02R.Run(var addr: iSize16; steps: integer = -1): integer;
var
  {$ifdef USE_LCL}
  nextPump: QWord;
  {$endif}
  opcode: iSize8;
  batch, remaining: integer;
  running: boolean;
begin
  {$include CPUClassRun_Header.inc}
  {$include CPUDispatch_65C02R.inc}
  {$include CPUClassRun_Footer.inc}
end;

end.
