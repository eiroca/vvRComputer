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
unit uDAI;

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses uDevice;

const
  DAI_ROM_DIR = 'DAI';
  DAI_ROM_FILE = 'dai.bin';
  DAI_ROM_BANK0_FILE = 'dai00.bin';
  DAI_ROM_BANK1_FILE = 'dai01.bin';
  DAI_ROM_BANK2_FILE = 'dai02.bin';
  DAI_ROM_BANK3_FILE = 'dai03.bin';
  DAI_ROM_IO_FILE = 'daiio.bin';
  DAI_FONT_FILE = 'nch.bin';
  DAI_SD_DIR = 'SD';

  DAI_CPU_CLOCK = 2000000;             // 2 MHz 8080
  DAI_FRAME_RATE = 50;                 // PAL TV, 20 ms per frame
  DAI_STACK_TOP = $F900;               // stack grows down into $F8xx SRAM
  DAI_RESET_ADDR = $C000;

type

  { TDAIComputer }

  TDAIComputer = class(TComputer)
    public constructor Create();
  end;

implementation

{ TDAIComputer }

constructor TDAIComputer.Create();
begin
  inherited Create;

end;

end.
