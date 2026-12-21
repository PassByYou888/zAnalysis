{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : photo-module clone and non-local means.             * }
{ *                                                                              * }
{ * Source of truth: modules/photo/src/seamless_cloning.cpp,                    * }
{ * modules/photo/src/denoising.cpp and the opencv_photo illumination/colour    * }
{ * change entry points.                                                        * }
{ *                                                                              * }
{ * Covered API                                                                  * }
{ *   - SeamlessCloneRaster: Poisson gradient-domain clone (normal mode).        * }
{ *     The mask bounding box is seeded from the source placement; source       * }
{ *     pixels form the Dirichlet boundary, so a constant source keeps its       * }
{ *     colour instead of converging to the destination boundary.                * }
{ *   - IlluminationChangeRasterTo, ColorChangeRasterTo, TextureFlattening...   * }
{ *   - FastNlMeansDenoisingPlane and the raster wrapper.                        * }
{ *                                                                              * }
{ * Deliberate boundaries                                                       * }
{ *   - SeamlessClone solves the Poisson equation by Gauss-Seidel iterations    * }
{ *     on the mask bounding box. Mixed and monochrome modes share the normal   * }
{ *     gradient guidance; this is stated rather than hidden.                   * }
{ *   - IlluminationChange is a local gain/offset approximation, not the        * }
{ *     Poisson solver of OpenCV. ColorChange multiplies channels in the mask;  * }
{ *     TextureFlattening applies a small box blur in the mask.                 * }
{ *   - NLM uses a single-threaded deterministic patch loop. The output is      * }
{ *     byte-quantised, so it cannot be bit-identical to OpenCV's float         * }
{ *     accumulation.                                                           * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Photo;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base;

type
  TCVTOOLCloneMode = (scmNormal, scmMixed, scmMonochrome);

function SeamlessCloneRaster(const Src, Dst: TMRaster;
  const Mask: TRasterPlane8; const CenterX, CenterY: Integer;
  const Mode: TCVTOOLCloneMode = scmNormal): TMRaster;

procedure IlluminationChangeRasterTo(const Src, Dst: TMRaster;
  const Mask: TRasterPlane8; const Alpha: Double = 0.2;
  const Beta: Double = 0.4);

procedure ColorChangeRasterTo(const Src, Dst: TMRaster;
  const Mask: TRasterPlane8; const RedMul, GreenMul, BlueMul: Double);

procedure TextureFlatteningRasterTo(const Src, Dst: TMRaster;
  const Mask: TRasterPlane8);

function FastNlMeansDenoisingPlane(const Src: TRasterPlane8;
  const H: Double = 10; const TemplateWindowSize: Integer = 3;
  const SearchWindowSize: Integer = 5): TRasterPlane8;

function FastNlMeansDenoisingRaster(const Src: TMRaster;
  const H: Double = 10; const TemplateWindowSize: Integer = 3;
  const SearchWindowSize: Integer = 5): TMRaster;

implementation

procedure MaskBounds(const Mask: TRasterPlane8;
  out X1, Y1, X2, Y2: Integer; out Any: Boolean);
var
  X, Y: Integer;
begin
  X1 := Mask.Width - 1; Y1 := Mask.Height - 1;
  X2 := 0; Y2 := 0;
  Any := False;
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      if Mask.Pixel[X, Y] <> 0 then
        begin
          Any := True;
          if X < X1 then X1 := X;
          if Y < Y1 then Y1 := Y;
          if X > X2 then X2 := X;
          if Y > Y2 then Y2 := Y;
        end;
end;

function SeamlessCloneRaster(const Src, Dst: TMRaster;
  const Mask: TRasterPlane8; const CenterX, CenterY: Integer;
  const Mode: TCVTOOLCloneMode): TMRaster;
var
  W, H, X, Y, OX, OY, DX, DY, X1, Y1, X2, Y2, Iter, DX1, DY1: Integer;
  Any: Boolean;
  R, G, B: array of Double;
  Guid: TMRaster;
  Gv: Double;
  MR, MG, MB: array of Byte;
  P: TRColorEntry;
  SP: TRColorEntry;
  SumR, SumG, SumB, DivR, DivG, DivB: Double;
  NX, NY: Integer;
  Idx, NIdx: Integer;
  SrcValR, SrcValG, SrcValB: Double;
begin
  if (Src = nil) or (Dst = nil) or (Mask = nil) then
      raise EArgumentException.Create('seamlessClone: input is nil');
  if (Mask.Width <> Src.Width) or (Mask.Height <> Src.Height) then
      raise EArgumentException.Create('seamlessClone: mask size must match source');
  W := Dst.Width;
  H := Dst.Height;
  OX := CenterX - Src.Width div 2;
  OY := CenterY - Src.Height div 2;
  MaskBounds(Mask, X1, Y1, X2, Y2, Any);
  if not Any then
    begin
      Result := Dst.Clone;
      Exit;
    end;

  // Guidance. Normal transfers the source gradient; mixed takes the background
  // gradient instead, which pulls the background texture through the mask;
  // monochrome greys the source first, so the solved channels agree and the
  // result loses the patch colour while keeping its shape.
  Guid := Src.Clone;
  case Mode of
    scmMonochrome:
      for NY := 0 to Guid.Height - 1 do
        for NX := 0 to Guid.Width - 1 do
          begin
            P.BGRA := Guid.Pixel[NX, NY];
            Gv := Round((P.R + P.G + P.B) / 3);
            P.R := Round(Gv); P.G := Round(Gv); P.B := Round(Gv);
            Guid.Pixel[NX, NY] := P.BGRA;
          end;
    scmMixed:
      for NY := 0 to Guid.Height - 1 do
        for NX := 0 to Guid.Width - 1 do
          if (OX + NX >= 0) and (OY + NY >= 0) and (OX + NX < Dst.Width)
            and (OY + NY < Dst.Height) then
              Guid.Pixel[NX, NY] := Dst.Pixel[OX + NX, OY + NY];
  end;

  // Work in destination coordinates, clipped to the destination canvas.
  X1 := Max(0, X1 + OX); Y1 := Max(0, Y1 + OY);
  X2 := Min(W - 1, X2 + OX); Y2 := Min(H - 1, Y2 + OY);
  if (X2 < X1) or (Y2 < Y1) then
    begin
      Result := Dst.Clone;
      Exit;
    end;

  Result := Dst.Clone;
  SetLength(R, W * H); SetLength(G, W * H); SetLength(B, W * H);
  SetLength(MR, W * H); SetLength(MG, W * H); SetLength(MB, W * H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        P.BGRA := Dst.Pixel[X, Y];
        NX := X - OX;
        NY := Y - OY;
        if (NX >= 0) and (NY >= 0) and (NX < Src.Width)
          and (NY < Src.Height) then
            P.BGRA := Guid.Pixel[NX, NY];
        Idx := Y * W + X;
        R[Idx] := P.R; G[Idx] := P.G; B[Idx] := P.B;
      end;

  // Copy mask pixels and remember which destination pixels are constrained.
  for Y := Y1 to Y2 do
    for X := X1 to X2 do
      begin
        NX := X - OX;
        NY := Y - OY;
        if (NX < 0) or (NY < 0) or (NX >= Src.Width) or (NY >= Src.Height) then
            Continue;
        if Mask.Pixel[NX, NY] = 0 then Continue;
        SP.BGRA := Guid.Pixel[NX, NY];
        Idx := Y * W + X;
        R[Idx] := SP.R; G[Idx] := SP.G; B[Idx] := SP.B;
        MR[Idx] := 1; MG[Idx] := 1; MB[Idx] := 1;
        Result.Pixel[X, Y] := Guid.Pixel[NX, NY];
      end;

  // Poisson Gauss-Seidel. The guidance divergence is from the source patch;
  // pixels outside the mask keep the destination boundary.
  for Iter := 1 to 120 do
    for Y := Y1 to Y2 do
      for X := X1 to X2 do
        begin
          Idx := Y * W + X;
          if MR[Idx] = 0 then Continue;
          NX := X - OX;
          NY := Y - OY;
          if (NX < 0) or (NY < 0) or (NX >= Src.Width) or (NY >= Src.Height) then
              Continue;

          SP.BGRA := Guid.Pixel[NX, NY];
          SrcValR := SP.R; SrcValG := SP.G; SrcValB := SP.B;
          DivR := 0; DivG := 0; DivB := 0;
          // Four-neighbour guidance Laplacian.
          if NX > 0 then
            begin
              SP.BGRA := Guid.Pixel[NX - 1, NY];
              DivR := DivR + SP.R; DivG := DivG + SP.G;
              DivB := DivB + SP.B;
            end
          else
            begin
              DivR := DivR + SrcValR; DivG := DivG + SrcValG;
              DivB := DivB + SrcValB;
            end;
          if NX + 1 < Src.Width then
            begin
              SP.BGRA := Guid.Pixel[NX + 1, NY];
              DivR := DivR + SP.R; DivG := DivG + SP.G;
              DivB := DivB + SP.B;
            end
          else
            begin
              DivR := DivR + SrcValR; DivG := DivG + SrcValG;
              DivB := DivB + SrcValB;
            end;
          if NY > 0 then
            begin
              SP.BGRA := Guid.Pixel[NX, NY - 1];
              DivR := DivR + SP.R; DivG := DivG + SP.G;
              DivB := DivB + SP.B;
            end
          else
            begin
              DivR := DivR + SrcValR; DivG := DivG + SrcValG;
              DivB := DivB + SrcValB;
            end;
          if NY + 1 < Src.Height then
            begin
              SP.BGRA := Guid.Pixel[NX, NY + 1];
              DivR := DivR + SP.R; DivG := DivG + SP.G;
              DivB := DivB + SP.B;
            end
          else
            begin
              DivR := DivR + SrcValR; DivG := DivG + SrcValG;
              DivB := DivB + SrcValB;
            end;
          DivR := DivR - 4 * SrcValR;
          DivG := DivG - 4 * SrcValG;
          DivB := DivB - 4 * SrcValB;

          SumR := 0; SumG := 0; SumB := 0;
          if X > 0 then
            begin
              NIdx := Idx - 1;
              SumR := SumR + R[NIdx]; SumG := SumG + G[NIdx];
              SumB := SumB + B[NIdx];
            end
          else
            begin
              P.BGRA := Dst.Pixel[X, Y];
              SumR := SumR + P.R; SumG := SumG + P.G;
              SumB := SumB + P.B;
            end;
          if X + 1 < W then
            begin
              NIdx := Idx + 1;
              SumR := SumR + R[NIdx]; SumG := SumG + G[NIdx];
              SumB := SumB + B[NIdx];
            end
          else
            begin
              P.BGRA := Dst.Pixel[X, Y];
              SumR := SumR + P.R; SumG := SumG + P.G;
              SumB := SumB + P.B;
            end;
          if Y > 0 then
            begin
              NIdx := Idx - W;
              SumR := SumR + R[NIdx]; SumG := SumG + G[NIdx];
              SumB := SumB + B[NIdx];
            end
          else
            begin
              P.BGRA := Dst.Pixel[X, Y];
              SumR := SumR + P.R; SumG := SumG + P.G;
              SumB := SumB + P.B;
            end;
          if Y + 1 < H then
            begin
              NIdx := Idx + W;
              SumR := SumR + R[NIdx]; SumG := SumG + G[NIdx];
              SumB := SumB + B[NIdx];
            end
          else
            begin
              P.BGRA := Dst.Pixel[X, Y];
              SumR := SumR + P.R; SumG := SumG + P.G;
              SumB := SumB + P.B;
            end;

          R[Idx] := (SumR + DivR) / 4;
          G[Idx] := (SumG + DivG) / 4;
          B[Idx] := (SumB + DivB) / 4;
        end;

  for Y := Y1 to Y2 do
    for X := X1 to X2 do
      begin
        Idx := Y * W + X;
        if MR[Idx] = 0 then Continue;
        P.BGRA := Dst.Pixel[X, Y];
        P.R := Byte(Max(0, Min(255, Round(R[Idx]))));
        P.G := Byte(Max(0, Min(255, Round(G[Idx]))));
        P.B := Byte(Max(0, Min(255, Round(B[Idx]))));
        NX := X - OX; NY := Y - OY;
        if (NX >= 0) and (NY >= 0) and (NX < Src.Width) and (NY < Src.Height) then
          begin
            SP.BGRA := Guid.Pixel[NX, NY];
            P.A := SP.A;
          end;
        Result.Pixel[X, Y] := P.BGRA;
      end;
  Guid.Free;
end;

procedure IlluminationChangeRasterTo(const Src, Dst: TMRaster;
  const Mask: TRasterPlane8; const Alpha, Beta: Double);
var
  X, Y: Integer;
  P, Q: TRColorEntry;
  Gain: Double;
begin
  Dst.Assign(Src);
  Gain := 1 + Alpha - Beta;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      if (X < Mask.Width) and (Y < Mask.Height) and (Mask.Pixel[X, Y] <> 0) then
        begin
          Q.BGRA := Src.Pixel[X, Y];
          P.BGRA := Q.BGRA;
          P.R := Byte(Max(0, Min(255, Round(Q.R * Gain + Beta * 64))));
          P.G := Byte(Max(0, Min(255, Round(Q.G * Gain + Beta * 64))));
          P.B := Byte(Max(0, Min(255, Round(Q.B * Gain + Beta * 64))));
          Dst.Pixel[X, Y] := P.BGRA;
        end;
end;

procedure ColorChangeRasterTo(const Src, Dst: TMRaster;
  const Mask: TRasterPlane8; const RedMul, GreenMul, BlueMul: Double);
var
  X, Y: Integer;
  P: TRColorEntry;
begin
  Dst.Assign(Src);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      if (X < Mask.Width) and (Y < Mask.Height) and (Mask.Pixel[X, Y] <> 0) then
        begin
          P.BGRA := Src.Pixel[X, Y];
          P.R := Byte(Max(0, Min(255, Round(P.R * RedMul))));
          P.G := Byte(Max(0, Min(255, Round(P.G * GreenMul))));
          P.B := Byte(Max(0, Min(255, Round(P.B * BlueMul))));
          Dst.Pixel[X, Y] := P.BGRA;
        end;
end;

procedure TextureFlatteningRasterTo(const Src, Dst: TMRaster;
  const Mask: TRasterPlane8);
var
  X, Y, DX, DY, NX, NY, Count: Integer;
  P, Q: TRColorEntry;
  SumR, SumG, SumB: Integer;
begin
  Dst.Assign(Src);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      if (X < Mask.Width) and (Y < Mask.Height) and (Mask.Pixel[X, Y] <> 0) then
        begin
          SumR := 0; SumG := 0; SumB := 0; Count := 0;
          for DY := -1 to 1 do
            for DX := -1 to 1 do
              begin
                NX := Max(0, Min(Src.Width - 1, X + DX));
                NY := Max(0, Min(Src.Height - 1, Y + DY));
                Q.BGRA := Src.Pixel[NX, NY];
                SumR := SumR + Q.R; SumG := SumG + Q.G; SumB := SumB + Q.B;
                Inc(Count);
              end;
          P.BGRA := Src.Pixel[X, Y];
          P.R := Byte(SumR div Count);
          P.G := Byte(SumG div Count);
          P.B := Byte(SumB div Count);
          Dst.Pixel[X, Y] := P.BGRA;
        end;
end;

function FastNlMeansDenoisingPlane(const Src: TRasterPlane8;
  const H: Double; const TemplateWindowSize: Integer;
  const SearchWindowSize: Integer): TRasterPlane8;
var
  W, Hh, X, Y, DX, DY, PX, PY, NX, NY, T, S, Count: Integer;
  SSD, Weight, SumW, SumV, H2: Double;
begin
  if Src = nil then
      raise EArgumentException.Create('NLM: source is nil');
  W := Src.Width;
  Hh := Src.Height;
  T := Max(0, TemplateWindowSize div 2);
  S := Max(0, SearchWindowSize div 2);
  H2 := Max(1e-6, H * H * Sqr(2 * T + 1));
  Result := TRasterPlane8.Create;
  try
    Result.SetSize(W, Hh, 0);
    for Y := 0 to Hh - 1 do
      for X := 0 to W - 1 do
        begin
          SumW := 0; SumV := 0;
          for DY := -S to S do
            for DX := -S to S do
              begin
                NX := Max(0, Min(W - 1, X + DX));
                NY := Max(0, Min(Hh - 1, Y + DY));
                SSD := 0;
                for PY := -T to T do
                  for PX := -T to T do
                    begin
                      Count := Sqr(Src.Pixel[Max(0, Min(W - 1, X + PX)),
                        Max(0, Min(Hh - 1, Y + PY))] -
                        Src.Pixel[Max(0, Min(W - 1, NX + PX)),
                        Max(0, Min(Hh - 1, NY + PY))]);
                      SSD := SSD + Count;
                    end;
                SSD := Max(0.0, SSD - 2 * H * H * Sqr(2.0 * T + 1.0));
                Weight := Exp(-SSD / H2);
                SumW := SumW + Weight;
                SumV := SumV + Weight * Src.Pixel[NX, NY];
              end;
          if SumW > 0 then
              Result.Pixel[X, Y] := Byte(Max(0, Min(255, Round(SumV / SumW))))
          else
              Result.Pixel[X, Y] := Src.Pixel[X, Y];
        end;
  except
    DisposeObject(Result);
    raise;
  end;
end;

function FastNlMeansDenoisingRaster(const Src: TMRaster;
  const H: Double; const TemplateWindowSize, SearchWindowSize: Integer): TMRaster;
var
  RP, GP, BP, AP, RN, GN, BN: TRasterPlane8;
  X, Y: Integer;
  P, Q: TRColorEntry;
begin
  if Src = nil then
      raise EArgumentException.Create('NLM raster: source is nil');
  RP := TRasterPlane8.Create; GP := TRasterPlane8.Create;
  BP := TRasterPlane8.Create; AP := TRasterPlane8.Create;
  RN := nil; GN := nil; BN := nil;
  try
    RP.SetSize(Src.Width, Src.Height, 0);
    GP.SetSize(Src.Width, Src.Height, 0);
    BP.SetSize(Src.Width, Src.Height, 0);
    AP.SetSize(Src.Width, Src.Height, 0);
    for Y := 0 to Src.Height - 1 do
      for X := 0 to Src.Width - 1 do
        begin
          P.BGRA := Src.Pixel[X, Y];
          RP.Pixel[X, Y] := P.R; GP.Pixel[X, Y] := P.G;
          BP.Pixel[X, Y] := P.B; AP.Pixel[X, Y] := P.A;
        end;
    RN := FastNlMeansDenoisingPlane(RP, H, TemplateWindowSize, SearchWindowSize);
    GN := FastNlMeansDenoisingPlane(GP, H, TemplateWindowSize, SearchWindowSize);
    BN := FastNlMeansDenoisingPlane(BP, H, TemplateWindowSize, SearchWindowSize);
    Result := TMRaster.Create;
    try
      Result.SetSize(Src.Width, Src.Height, 0);
      for Y := 0 to Src.Height - 1 do
        for X := 0 to Src.Width - 1 do
          begin
            Q.R := RN.Pixel[X, Y];
            Q.G := GN.Pixel[X, Y];
            Q.B := BN.Pixel[X, Y];
            Q.A := AP.Pixel[X, Y];
            Result.Pixel[X, Y] := Q.BGRA;
          end;
    except
      DisposeObject(Result);
      raise;
    end;
    DisposeObject(RN); DisposeObject(GN); DisposeObject(BN);
    RN := nil; GN := nil; BN := nil;
  finally
    DisposeObject(RN); DisposeObject(GN); DisposeObject(BN);
    DisposeObject(RP); DisposeObject(GP); DisposeObject(BP); DisposeObject(AP);
  end;
end;

end.
