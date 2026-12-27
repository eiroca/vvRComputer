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
unit uCRTFilter;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Graphics, LCLIntf, LCLType, IntfGraphics, GraphType, FPimage;

type
  TCRTMaskType = (
    mtApertureGrille,
    mtShadowMask,
    mtSlotMask
    );

  TCRTPixelLUT = record
    SrcOffsetR: integer;
    SrcOffsetG: integer;
    SrcOffsetB: integer;
    MulR: word;
    MulG: word;
    MulB: word;
    OutOfBounds: boolean;
  end;

  TCRTFilter = class
  private
    FWidth, FHeight: integer;
    FLUT: array of TCRTPixelLUT;
    FGammaLUT: array[0..512] of byte;
    // Layout di memoria separato per Sorgente e Destinazione
    FSrcR, FSrcG, FSrcB, FSrcBPP, FSrcStride: integer;
    FDstR, FDstG, FDstB, FDstA, FDstBPP, FDstStride: integer;
    FDstHasAlpha: boolean;
    FDirtyLUT: boolean;
    FDirtyGamma: boolean;
    // Buffer interno per il disegno diretto su Canvas
    FScreenImg: TLazIntfImage;
    // Parametri configurabili
    FCurvature: double;
    FChromaticShift: integer;
    FBrightnessBoost: double;
    FScanlineIntensity: double;
    FVignetteIntensity: double;
    FGamma: double;
    FMaskType: TCRTMaskType;
    procedure SetCurvature(AValue: double);
    procedure SetChromaticShift(AValue: integer);
    procedure SetBrightnessBoost(AValue: double);
    procedure SetScanlineIntensity(AValue: double);
    procedure SetVignetteIntensity(AValue: double);
    procedure SetGamma(AValue: double);
    procedure SetMaskType(AValue: TCRTMaskType);
    procedure BuildGammaLUT;
    procedure BuildLUT(Width, Height: integer);
    procedure GetChannelLayout(Img: TLazIntfImage; out ROfs, GOfs, BOfs, AOfs, BPP, Stride: integer; out HasAlpha: boolean);
    procedure EnsureScreenBuffer(SrcImg: TLazIntfImage);
  public
    constructor Create;
    destructor Destroy; override;
    // Elabora da SrcImg a DstImg (supporta anche formati diversi tra Src e Dst, es. 24bit -> 32bit)
    procedure Apply(SrcImg, DstImg: TLazIntfImage);
    // Elabora SrcImg e disegna direttamente su TCanvas senza passare da TBitmap
    procedure RenderToCanvas(SrcImg: TLazIntfImage; TargetCanvas: TCanvas; DestRect: TRect); overload;
    procedure RenderToCanvas(SrcImg: TLazIntfImage; TargetCanvas: TCanvas; X: integer = 0; Y: integer = 0); overload;
    property Curvature: double read FCurvature write SetCurvature;
    property ChromaticShift: integer read FChromaticShift write SetChromaticShift;
    property BrightnessBoost: double read FBrightnessBoost write SetBrightnessBoost;
    property ScanlineIntensity: double read FScanlineIntensity write SetScanlineIntensity;
    property VignetteIntensity: double read FVignetteIntensity write SetVignetteIntensity;
    property Gamma: double read FGamma write SetGamma;
    property MaskType: TCRTMaskType read FMaskType write SetMaskType;
  end;

implementation

constructor TCRTFilter.Create;
begin
  inherited Create;
  FCurvature := 0.02;
  FChromaticShift := 2;
  FBrightnessBoost := 1.22;
  FScanlineIntensity := 0.85;
  FVignetteIntensity := 0.18;
  FGamma := 1.25;
  FMaskType := mtSlotMask;
  FDirtyLUT := True;
  FDirtyGamma := True;
  FScreenImg := TLazIntfImage.Create(0, 0);
end;

destructor TCRTFilter.Destroy;
begin
  FScreenImg.Free;
  inherited Destroy;
end;

procedure TCRTFilter.SetCurvature(AValue: double);
begin
  if not SameValue(FCurvature, AValue) then begin
    FCurvature := AValue;
    FDirtyLUT := True;
  end;
end;

procedure TCRTFilter.SetChromaticShift(AValue: integer);
begin
  if FChromaticShift <> AValue then begin
    FChromaticShift := AValue;
    FDirtyLUT := True;
  end;
end;

procedure TCRTFilter.SetBrightnessBoost(AValue: double);
begin
  if not SameValue(FBrightnessBoost, AValue) then begin
    FBrightnessBoost := AValue;
    FDirtyLUT := True;
  end;
end;

procedure TCRTFilter.SetScanlineIntensity(AValue: double);
begin
  if not SameValue(FScanlineIntensity, AValue) then begin
    FScanlineIntensity := AValue;
    FDirtyLUT := True;
  end;
end;

procedure TCRTFilter.SetVignetteIntensity(AValue: double);
begin
  if not SameValue(FVignetteIntensity, AValue) then begin
    FVignetteIntensity := AValue;
    FDirtyLUT := True;
  end;
end;

procedure TCRTFilter.SetGamma(AValue: double);
begin
  AValue := Max(0.1, AValue);
  if not SameValue(FGamma, AValue) then begin
    FGamma := AValue;
    FDirtyGamma := True;
  end;
end;

procedure TCRTFilter.SetMaskType(AValue: TCRTMaskType);
begin
  if FMaskType <> AValue then begin
    FMaskType := AValue;
    FDirtyLUT := True;
  end;
end;

procedure TCRTFilter.BuildGammaLUT;
var
  i: integer;
  Norm, InvGamma: double;
begin
  InvGamma := 1.0 / FGamma;
  for i := 0 to 512 do begin
    if i >= 255 then begin
      FGammaLUT[i] := 255;
    end
    else begin
      Norm := i / 255.0;
      FGammaLUT[i] := EnsureRange(Round(Power(Norm, InvGamma) * 255.0), 0, 255);
    end;
  end;
  FDirtyGamma := False;
end;

procedure TCRTFilter.GetChannelLayout(Img: TLazIntfImage; out ROfs, GOfs, BOfs, AOfs, BPP, Stride: integer; out HasAlpha: boolean);
var
  Desc: TRawImageDescription;
begin
  Desc := Img.DataDescription;
  BPP := Desc.BitsPerPixel div 8;
  Stride := Desc.BytesPerLine;
  if Stride = 0 then begin
    Stride := Img.Width * BPP;
  end;
  HasAlpha := (Desc.AlphaPrec > 0) and (BPP = 4);
  if Desc.ByteOrder = riboLSBFirst then begin
    ROfs := Desc.RedShift div 8;
    GOfs := Desc.GreenShift div 8;
    BOfs := Desc.BlueShift div 8;
    AOfs := Desc.AlphaShift div 8;
  end
  else begin
    ROfs := (Desc.BitsPerPixel - 8 - Desc.RedShift) div 8;
    GOfs := (Desc.BitsPerPixel - 8 - Desc.GreenShift) div 8;
    BOfs := (Desc.BitsPerPixel - 8 - Desc.BlueShift) div 8;
    AOfs := (Desc.BitsPerPixel - 8 - Desc.AlphaShift) div 8;
  end;
end;

procedure TCRTFilter.EnsureScreenBuffer(SrcImg: TLazIntfImage);
var
  Desc: TRawImageDescription;
begin
  if (FScreenImg.Width <> SrcImg.Width) or (FScreenImg.Height <> SrcImg.Height) then begin
    // Usa la descrizione nativa del display per la massima compatibilità con CreateBitmaps/BitBlt
    Desc := GetDescriptionFromDevice(0);
    Desc.Width := SrcImg.Width;
    Desc.Height := SrcImg.Height;
    FScreenImg.DataDescription := Desc;
    FScreenImg.CreateData;
  end;
end;

procedure TCRTFilter.BuildLUT(Width, Height: integer);
var
  x, y, idx, PhaseX, BlockY: integer;
  HalfW, HalfH: integer;
  nx, ny, r2, distort, sx, sy: double;
  srcX, srcY, srcXR, srcXB: integer;
  Scanline, Vignette, MaskR, MaskG, MaskB, TotalFactor: double;
begin
  FWidth := Width;
  FHeight := Height;
  SetLength(FLUT, Width * Height);
  HalfW := Width div 2;
  HalfH := Height div 2;
  idx := 0;
  for y := 0 to Height - 1 do begin
    ny := (y - HalfH) / HalfH;
    if (y and 1) = 1 then begin
      Scanline := FScanlineIntensity;
    end
    else begin
      Scanline := 1.0;
    end;
    for x := 0 to Width - 1 do begin
      nx := (x - HalfW) / HalfW;
      r2 := nx * nx + ny * ny;
      distort := 1.0 + FCurvature * r2;
      sx := nx * distort;
      sy := ny * distort;
      srcX := Round((sx * HalfW) + HalfW);
      srcY := Round((sy * HalfH) + HalfH);
      if (srcX < 0) or (srcX >= Width) or (srcY < 0) or (srcY >= Height) then begin
        FLUT[idx].OutOfBounds := True;
      end
      else begin
        FLUT[idx].OutOfBounds := False;
        srcXR := EnsureRange(srcX - FChromaticShift, 0, Width - 1);
        srcXB := EnsureRange(srcX + FChromaticShift, 0, Width - 1);
        // Usa esattamente lo Stride, BPP e gli offset RGB della sorgente
        FLUT[idx].SrcOffsetR := (srcY * FSrcStride) + (srcXR * FSrcBPP) + FSrcR;
        FLUT[idx].SrcOffsetG := (srcY * FSrcStride) + (srcX * FSrcBPP) + FSrcG;
        FLUT[idx].SrcOffsetB := (srcY * FSrcStride) + (srcXB * FSrcBPP) + FSrcB;
        Vignette := Max(0.0, 1.0 - (r2 * FVignetteIntensity));
        MaskR := 0.88;
        MaskG := 0.88;
        MaskB := 0.88;
        case FMaskType of
          mtApertureGrille: begin
            case (x mod 3) of
              0: begin
                MaskR := 1.20;
              end;
              1: begin
                MaskG := 1.20;
              end;
              2: begin
                MaskB := 1.20;
              end;
            end;
          end;
          mtShadowMask: begin
            PhaseX := (x + ((y and 1) * 1)) mod 3;
            case PhaseX of
              0: begin
                MaskR := 1.22;
              end;
              1: begin
                MaskG := 1.22;
              end;
              2: begin
                MaskB := 1.22;
              end;
            end;
          end;
          mtSlotMask: begin
            BlockY := (y div 2) and 1;
            PhaseX := (x + (BlockY * 1)) mod 3;
            case PhaseX of
              0: begin
                MaskR := 1.22;
              end;
              1: begin
                MaskG := 1.22;
              end;
              2: begin
                MaskB := 1.22;
              end;
            end;
            if (y mod 3) = 2 then begin
              MaskR := MaskR * 0.90;
              MaskG := MaskG * 0.90;
              MaskB := MaskB * 0.90;
            end;
          end;
        end;
        TotalFactor := Scanline * Vignette * FBrightnessBoost * 256.0;
        FLUT[idx].MulR := EnsureRange(Round(TotalFactor * MaskR), 0, 512);
        FLUT[idx].MulG := EnsureRange(Round(TotalFactor * MaskG), 0, 512);
        FLUT[idx].MulB := EnsureRange(Round(TotalFactor * MaskB), 0, 512);
      end;
      Inc(idx);
    end;
  end;
  FDirtyLUT := False;
end;

procedure TCRTFilter.Apply(SrcImg, DstImg: TLazIntfImage);
var
  x, y: integer;
  SrcBase, DstRow, DstPtr: pbyte;
  pLUT: ^TCRTPixelLUT;
  NewSrcR, NewSrcG, NewSrcB, NewSrcBPP, NewSrcStride, DummyA: integer;
  DummyAlpha: boolean;
begin
  if (SrcImg = nil) or (DstImg = nil) then begin
    Exit;
  end;
  if (SrcImg.Width = 0) or (SrcImg.Height = 0) then begin
    Exit;
  end;
  if (SrcImg.Width <> DstImg.Width) or (SrcImg.Height <> DstImg.Height) then begin
    Exit;
  end;
  if FDirtyGamma then begin
    BuildGammaLUT;
  end;
  // Rileva sempre i layout effettivi di sorgente e destinazione
  GetChannelLayout(SrcImg, NewSrcR, NewSrcG, NewSrcB, DummyA, NewSrcBPP, NewSrcStride, DummyAlpha);
  GetChannelLayout(DstImg, FDstR, FDstG, FDstB, FDstA, FDstBPP, FDstStride, FDstHasAlpha);
  // Se dimensioni, parametri o layout sorgente sono cambiati, aggiorna la LUT
  if FDirtyLUT or (FWidth <> SrcImg.Width) or (FHeight <> SrcImg.Height) or (NewSrcR <> FSrcR) or (NewSrcG <> FSrcG) or (NewSrcB <> FSrcB) or
    (NewSrcBPP <> FSrcBPP) or (NewSrcStride <> FSrcStride) then begin
    FSrcR := NewSrcR;
    FSrcG := NewSrcG;
    FSrcB := NewSrcB;
    FSrcBPP := NewSrcBPP;
    FSrcStride := NewSrcStride;
    BuildLUT(SrcImg.Width, SrcImg.Height);
  end;
  SrcBase := SrcImg.PixelData;
  DstRow := DstImg.PixelData;
  pLUT := @FLUT[0];
  // Iterazione per riga (rispetta eventuali padding di fine riga in DstStride)
  for y := 0 to FHeight - 1 do begin
    DstPtr := DstRow;
    for x := 0 to FWidth - 1 do begin
      if pLUT^.OutOfBounds then begin
        DstPtr[FDstR] := 0;
        DstPtr[FDstG] := 0;
        DstPtr[FDstB] := 0;
        if FDstHasAlpha then begin
          DstPtr[FDstA] := 255;
        end;
      end
      else begin
        DstPtr[FDstR] := FGammaLUT[(SrcBase[pLUT^.SrcOffsetR] * pLUT^.MulR) shr 8];
        DstPtr[FDstG] := FGammaLUT[(SrcBase[pLUT^.SrcOffsetG] * pLUT^.MulG) shr 8];
        DstPtr[FDstB] := FGammaLUT[(SrcBase[pLUT^.SrcOffsetB] * pLUT^.MulB) shr 8];
        if FDstHasAlpha then begin
          DstPtr[FDstA] := 255;
        end;
      end;
      Inc(DstPtr, FDstBPP);
      Inc(pLUT);
    end;
    Inc(DstRow, FDstStride);
  end;
end;

procedure TCRTFilter.RenderToCanvas(SrcImg: TLazIntfImage; TargetCanvas: TCanvas; DestRect: TRect);
var
  ImgHandle, MaskHandle: HBitmap;
  SrcDC: HDC;
  OldBmp: HGDIOBJ;
begin
  if (SrcImg = nil) or (TargetCanvas = nil) then begin
    Exit;
  end;
  if (SrcImg.Width = 0) or (SrcImg.Height = 0) then begin
    Exit;
  end;
  EnsureScreenBuffer(SrcImg);
  Apply(SrcImg, FScreenImg);
  ImgHandle := 0;
  MaskHandle := 0;
  FScreenImg.CreateBitmaps(ImgHandle, MaskHandle, False);
  if ImgHandle <> 0 then begin
    SrcDC := CreateCompatibleDC(TargetCanvas.Handle);
    try
      OldBmp := SelectObject(SrcDC, ImgHandle);
      try
        if ((DestRect.Right - DestRect.Left) = SrcImg.Width) and ((DestRect.Bottom - DestRect.Top) = SrcImg.Height) then begin
          BitBlt(TargetCanvas.Handle, DestRect.Left, DestRect.Top, SrcImg.Width, SrcImg.Height, SrcDC, 0, 0, SRCCOPY);
        end
        else begin
          StretchBlt(TargetCanvas.Handle, DestRect.Left, DestRect.Top, DestRect.Right - DestRect.Left, DestRect.Bottom - DestRect.Top,
            SrcDC, 0, 0, SrcImg.Width, SrcImg.Height, SRCCOPY);
        end;
      finally
        SelectObject(SrcDC, OldBmp);
      end;
    finally
      DeleteDC(SrcDC);
      DeleteObject(ImgHandle);
      if MaskHandle <> 0 then begin
        DeleteObject(MaskHandle);
      end;
    end;
  end;
end;

procedure TCRTFilter.RenderToCanvas(SrcImg: TLazIntfImage; TargetCanvas: TCanvas; X: integer; Y: integer);
begin
  if SrcImg = nil then begin
    Exit;
  end;
  RenderToCanvas(SrcImg, TargetCanvas, Rect(X, Y, X + SrcImg.Width, Y + SrcImg.Height));
end;

end.
