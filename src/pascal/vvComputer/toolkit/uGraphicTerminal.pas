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
unit uGraphicTerminal;

{$mode objfpc}{$H+}
{$INLINE ON}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, StdCtrls,
  GraphType, IntfGraphics;

type

  { FGraphicTerminal }

  FGraphicTerminal = class(TForm)
    pnlOptions: TPanel;
    cbStretch: TCheckBox;
    cbKeepAspect: TCheckBox;
    pbScreen: TPaintBox;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure OptionsChanged(Sender: TObject);
    procedure pbScreenPaint(Sender: TObject);
    procedure pbScreenResize(Sender: TObject);
  private
    FBitmap: TBitmap;
    FStretch: boolean;
    FKeepAspect: boolean;
    FUpdatingOptions: boolean;
    procedure UpdateOptionControls;
    procedure SetStretch(const aValue: boolean);
    procedure SetKeepAspect(const aValue: boolean);
    function GetSurfaceCanvas: TCanvas;
  public
    procedure Clear(const aColor: TColor = clBlack);
    procedure SetResolution(const aWidth, aHeight: integer);
    procedure UpdateImage(aImage: TLazIntfImage);
    procedure Redraw;
    property Bitmap: TBitmap read FBitmap;
    property SurfaceCanvas: TCanvas read GetSurfaceCanvas;
    property Stretch: boolean read FStretch write SetStretch;
    property KeepAspect: boolean read FKeepAspect write SetKeepAspect;
  end;

implementation

{$R *.lfm}

const
  DEFAULT_WIDTH = 640;
  DEFAULT_HEIGHT = 400;

  { FGraphicTerminal }

procedure FGraphicTerminal.FormCreate(Sender: TObject);
begin
  FStretch := True;
  FKeepAspect := True;
  FUpdatingOptions := False;
  FBitmap := TBitmap.Create;
  FBitmap.SetSize(DEFAULT_WIDTH, DEFAULT_HEIGHT);
  Clear(clBlack);
  UpdateOptionControls();
end;

procedure FGraphicTerminal.FormDestroy(Sender: TObject);
begin
  FreeAndNil(FBitmap);
end;

procedure FGraphicTerminal.UpdateOptionControls();
begin
  FUpdatingOptions := True;
  try
    if (cbStretch <> nil) then begin
      cbStretch.Checked := FStretch;
    end;
    if (cbKeepAspect <> nil) then begin
      cbKeepAspect.Checked := FKeepAspect;
      cbKeepAspect.Enabled := FStretch;
    end;
  finally
    FUpdatingOptions := False;
  end;
end;

procedure FGraphicTerminal.OptionsChanged(Sender: TObject);
begin
  if FUpdatingOptions then begin
    Exit;
  end;
  if (cbStretch <> nil) then begin
    FStretch := cbStretch.Checked;
  end;
  if (cbKeepAspect <> nil) then begin
    FKeepAspect := cbKeepAspect.Checked;
  end;
  UpdateOptionControls();
  Redraw;
end;

procedure FGraphicTerminal.SetStretch(const aValue: boolean);
begin
  if (FStretch = aValue) then begin
    Exit;
  end;
  FStretch := aValue;
  UpdateOptionControls();
  Redraw;
end;

procedure FGraphicTerminal.SetKeepAspect(const aValue: boolean);
begin
  if (FKeepAspect = aValue) then begin
    Exit;
  end;
  FKeepAspect := aValue;
  UpdateOptionControls();
  Redraw;
end;

function FGraphicTerminal.GetSurfaceCanvas: TCanvas;
begin
  Result := FBitmap.Canvas;
end;

procedure FGraphicTerminal.Clear(const aColor: TColor);
begin
  if (FBitmap = nil) then begin
    Exit;
  end;
  FBitmap.Canvas.Brush.Style := bsSolid;
  FBitmap.Canvas.Brush.Color := aColor;
  FBitmap.Canvas.FillRect(Rect(0, 0, FBitmap.Width, FBitmap.Height));
end;

procedure FGraphicTerminal.SetResolution(const aWidth, aHeight: integer);
begin
  if (FBitmap = nil) or (aWidth <= 0) or (aHeight <= 0) then begin
    Exit;
  end;
  FBitmap.SetSize(aWidth, aHeight);
  Clear(clBlack);
  Redraw;
end;

procedure FGraphicTerminal.UpdateImage(aImage: TLazIntfImage);
begin
  if (FBitmap = nil) or (aImage = nil) or (aImage.Width <= 0) or (aImage.Height <= 0) then begin
    Exit;
  end;
  if (FBitmap.Width <> aImage.Width) or (FBitmap.Height <> aImage.Height) then begin
    FBitmap.SetSize(aImage.Width, aImage.Height);
  end;
  FBitmap.LoadFromIntfImage(aImage);
  if (pbScreen <> nil) then begin
    pbScreen.Repaint;
  end;
end;

procedure FGraphicTerminal.Redraw;
begin
  if (pbScreen <> nil) then begin
    pbScreen.Invalidate;
  end;
end;

procedure FGraphicTerminal.pbScreenResize(Sender: TObject);
begin
  Redraw;
end;

procedure FGraphicTerminal.pbScreenPaint(Sender: TObject);
var
  dest: TRect;
  pw, ph, bw, bh, destW, destH: integer;
begin
  pbScreen.Canvas.Brush.Style := bsSolid;
  pbScreen.Canvas.Brush.Color := clBlack;
  pbScreen.Canvas.FillRect(pbScreen.ClientRect);
  if (FBitmap = nil) or (FBitmap.Width <= 0) or (FBitmap.Height <= 0) then begin
    Exit;
  end;
  pw := pbScreen.ClientWidth;
  ph := pbScreen.ClientHeight;
  if (pw <= 0) or (ph <= 0) then begin
    Exit;
  end;
  bw := FBitmap.Width;
  bh := FBitmap.Height;
  if not FStretch then begin
    destW := bw;
    destH := bh;
  end
  else if FKeepAspect then begin
    if (pw * bh) <= (ph * bw) then begin
      destW := pw;
      destH := (pw * bh) div bw;
    end
    else begin
      destH := ph;
      destW := (ph * bw) div bh;
    end;
    if (destW < 1) then begin
      destW := 1;
    end;
    if (destH < 1) then begin
      destH := 1;
    end;
  end
  else begin
    destW := pw;
    destH := ph;
  end;
  dest.Left := (pw - destW) div 2;
  dest.Top := (ph - destH) div 2;
  dest.Right := dest.Left + destW;
  dest.Bottom := dest.Top + destH;
  pbScreen.Canvas.StretchDraw(dest, FBitmap);
  (*
  pbScreen.Canvas.Brush.Style := bsClear;
  pbScreen.Canvas.Pen.Style := psSolid;
  pbScreen.Canvas.Pen.Color := clRed;
  pbScreen.Canvas.Rectangle(dest.Left, dest.Top, dest.Right, dest.Bottom);
  *)
end;

end.
