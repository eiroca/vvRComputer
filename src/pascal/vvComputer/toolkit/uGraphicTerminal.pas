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

{$mode ObjFPC}{$H+}
{$INLINE ON}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, StdCtrls,
  GraphType, IntfGraphics, uCRTFilter;

type

  { FGraphicTerminal }

  FGraphicTerminal = class(TForm)
    pnlOptions: TPanel;
    cbShowFrame: TCheckBox;
    cbCRTFilter: TCheckBox;
    pbScreen: TPaintBox;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure OptionsChanged(Sender: TObject);
    procedure pbScreenPaint(Sender: TObject);
    procedure pbScreenResize(Sender: TObject);
  private
    CRT: TCRTFilter;
    FBitmap: TBitmap;
    FShowFrame: boolean;
    FCRTFilter: boolean;
    FUpdatingOptions: boolean;
    procedure UpdateOptionControls;
    procedure SetShowFrame(const aValue: boolean);
    procedure SetCRTFilter(const aValue: boolean);
    function GetSurfaceCanvas: TCanvas;
  public
    procedure Clear(const aColor: TColor = clBlack);
    procedure SetResolution(const aWidth, aHeight: integer);
    procedure UpdateImage(aImage: TLazIntfImage);
    procedure Redraw;
    property Bitmap: TBitmap read FBitmap;
    property SurfaceCanvas: TCanvas read GetSurfaceCanvas;
    property ShowFrame: boolean read FShowFrame write SetShowFrame;
    property CRTFilter: boolean read FCRTFilter write SetCRTFilter;
  end;

implementation

{$R *.lfm}

uses
  LazCanvas, FPCanvas, uDAIVideo;

const
  DEFAULT_WIDTH = 640;
  DEFAULT_HEIGHT = 400;

  { FGraphicTerminal }

procedure FGraphicTerminal.FormCreate(Sender: TObject);
begin
  FShowFrame := False;
  FCRTFilter := False;
  FUpdatingOptions := False;
  CRT := TCRTFilter.Create;
  CRT.Curvature := 0.01;         // Curvatura schermo (0.0 = piatto)
  CRT.ChromaticShift := 2;       // Spostamento RGB in pixel
  CRT.BrightnessBoost := 1.3;    // Più luminoso (default 1.28)
  CRT.ScanlineIntensity := 0.85; // Scanline delicate (default 0.85)
  CRT.MaskType := mtApertureGrille;
  CRT.VignetteIntensity := 0.1;
  FBitmap := TBitmap.Create;
  FBitmap.SetSize(DEFAULT_WIDTH, DEFAULT_HEIGHT);
  Clear(clBlack);
  UpdateOptionControls();
end;

procedure FGraphicTerminal.FormDestroy(Sender: TObject);
begin
  FreeAndNil(FBitmap);
  FreeAndNil(CRT);
end;

procedure FGraphicTerminal.UpdateOptionControls();
begin
  FUpdatingOptions := True;
  try
    if (cbShowFrame <> nil) then begin
      cbShowFrame.Checked := FShowFrame;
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
  FShowFrame := cbShowFrame.Checked;
  FCRTFilter := cbCRTFilter.Checked;
  UpdateOptionControls();
  Redraw;
end;

procedure FGraphicTerminal.SetShowFrame(const aValue: boolean);
begin
  if (FShowFrame = aValue) then begin
    Exit;
  end;
  FShowFrame := aValue;
  UpdateOptionControls();
  Redraw;
end;

procedure FGraphicTerminal.SetCRTFilter(const aValue: boolean);
begin
  if (FCRTFilter = aValue) then begin
    Exit;
  end;
  FCRTFilter := aValue;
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
  Bmp, src: TBitmap;
var
  SrcIntf, DestIntf: TLazIntfImage;
  DestCanvas: TLazCanvas;
begin
  pbScreen.Canvas.Brush.Style := bsSolid;
  pbScreen.Canvas.Brush.Color := clBlack;
  pbScreen.Canvas.FillRect(pbScreen.ClientRect);
  if (FBitmap = nil) or (FBitmap.Width <= 0) or (FBitmap.Height <= 0) then begin
    Exit;
  end;
  pw := pbScreen.ClientWidth;
  ph := pbScreen.ClientHeight;
  Assert(pw > 0);
  Assert(ph > 0);
  src := FBitmap;
  if FShowFrame then begin
    destW := FBitmap.Width;
    destH := FBitmap.Height;
  end
  else begin
    // compute streching with correct aspect ration
    bw := src.Width;
    bh := 3 * src.Height;
    if (pw * DAI_SCREEN_HEIGHT) <= (ph * DAI_SCREEN_WIDTH) then begin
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
  end;
  dest.Left := (pw - destW) div 2;
  dest.Top := (ph - destH) div 2;
  dest.Right := dest.Left + destW;
  dest.Bottom := dest.Top + destH;
  if (FCRTFilter) then begin   // High quality rescale
    begin
      SrcIntf := FBitmap.CreateIntfImage;
      DestIntf := nil;
      DestCanvas := nil;
      try
        DestIntf := TLazIntfImage.CreateCompatible(SrcIntf, destW, destH);
        DestCanvas := TLazCanvas.Create(DestIntf);
        DestCanvas.StretchDraw(0, 0, destW, destH, SrcIntf);
        CRT.RenderToCanvas(DestIntf, pbScreen.Canvas, dest);
      finally
        if (DestCanvas <> nil) then  begin
          DestCanvas.Free;
        end;
        if (DestIntf <> nil) then  begin
          DestIntf.Free;
        end;
        if (SrcIntf <> nil) then  begin
          SrcIntf.Free;
        end;
      end;
    end;
  end
  else begin
    pbScreen.Canvas.StretchDraw(dest, src);
  end;
end;

end.
