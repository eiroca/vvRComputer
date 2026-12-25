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

const
  DAI_ROM_DIR = 'DAI';
  DAI_ROM_FILE = 'dai.bin';
  DAI_ROM_BANK0_FILE = 'dai00.bin';
  DAI_ROM_BANK1_FILE = 'dai01.bin';
  DAI_ROM_BANK2_FILE = 'dai02.bin';
  DAI_ROM_BANK3_FILE = 'dai03.bin';
  DAI_ROM_IO_FILE = 'daiio.bin';
  DAI_SD_DIR = 'SD';

  DAI_CPU_CLOCK = 2000000;             // 2 MHz 8080
  DAI_FRAME_RATE = 50;                 // PAL TV, 20 ms per frame
  DAI_FRAME_CYCLES = DAI_CPU_CLOCK div DAI_FRAME_RATE; // 40000 CPU cycles
  DAI_SCAN_LINES = 288 * 2;            // 2 TV scans per logical pixel row
  DAI_VBLANK_CYCLES = 5000;            // 2500 us vertical blanking at 2 MHz

  DAI_IMAGE_WIDTH = 3 * 352;
  DAI_IMAGE_LINES = 3 * DAI_SCAN_LINES div 2; // 288 visible logical rows *  3 to keep form factor
  DAI_FRAME_SIZE = DAI_IMAGE_WIDTH * DAI_IMAGE_LINES;
  DAI_FONT_SIZE = 4 * 1024;
  DAI_FONT_FILE = 'nch.bin';

  DAI_FRAMEBUFFER_ADDR = $BFFF;
  DAI_STACK_TOP = $F900;               // stack grows down into $F8xx SRAM
  DAI_UPDATE_INTERVAL = 1000 div DAI_FRAME_RATE;

  DAI_RES_COLS: array[0..3] of integer = (11, 22, 44, 66);
  DAI_MAX_RES_COLS = 66;
  DAI_RES_DOT: array[0..3] of integer = (12, 6, 3, 2);

type
  TDAIPixel = DWord;
  PDAIPixel = ^TDAIPixel;

const
  DAI_PALETTE: array[0..15] of TDAIPixel = (
    $FF000000, $FF00008B, $FFB10095, $FFFF0000,
    $FF752E50, $FF00B238, $FF986200, $FFAE7A00,
    $FF898989, $FFA16FFF, $FFFFA500, $FFFF99FF,
    $FF9EF4FF, $FFB3FFBB, $FFFFFF28, $FFFFFFFF);

type
  TDAIFrameEvent = procedure(const aPixels: Pointer; const aWidth, aHeight: integer) of object;

implementation

end.
