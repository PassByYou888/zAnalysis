{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : marker watershed and mean-shift filtering.          * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/segmentation.cpp (watershed),          * }
{ * modules/imgproc/src/mean_shift.cpp (pyrMeanShiftFiltering).                 * }
{ *                                                                              * }
{ * Covered API                                                                  * }
{ *   - WatershedRaster: priority-flood marker watershed in place.              * }
{ *   - PyrMeanShiftFilteringRasterTo: spatial/colour mean shift.               * }
{ *                                                                              * }
{ * Deliberate boundaries                                                       * }
{ *   - Watershed uses the Sobel gradient magnitude as the flooding priority    * }
{ *     and a deterministic binary heap. OpenCV uses the same gradient family    * }
{ *     but its queue tie order can differ; equal-gradient plateaus can split   * }
{ *     differently.                                                            * }
{ *   - Markers must contain at least one positive seed; zero means unknown.    * }
{ *   - Mean shift is single-level. MaxLevel is accepted for compatibility but  * }
{ *     the project does not build the multi-level pyramid; use PyrDown first   * }
{ *     if a coarse-to-fine run is required.                                     * }
{ *   - Mean shift works on the RGB channels of an RGBA raster; alpha is copied * }
{ *     from the source pixel, not averaged.                                    * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Segmentation;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Deriv;

type
  TCVTOOLWatershedPixel = record
    X, Y: Integer;
    Priority: Double;
  end;

  TCVTOOLWatershedQueue = record
    Items: array of TCVTOOLWatershedPixel;
    Count: Integer;
  end;

{ Marker-controlled watershed. Markers is modified in place: 0 is unknown,
  positive values are basin labels. At least one positive seed is required. }
function WatershedRaster(const Src: TMRaster;
  const Markers: TCVTOOLLabelMap): Boolean;

{ Edge-preserving mean-shift filter. Sp is the spatial radius, Sr the colour
  radius; both are positive. MaxLevel is compatibility-only. }
procedure PyrMeanShiftFilteringRasterTo(const Src, Dst: TMRaster;
  const Sp, Sr, MaxLevel: Integer);
function PyrMeanShiftFilteringRaster(const Src: TMRaster;
  const Sp, Sr, MaxLevel: Integer): TMRaster;

implementation

procedure HeapPush(var Q: TCVTOOLWatershedQueue;
  const X, Y: Integer; const Priority: Double);
var
  I, Parent: Integer;
  Tmp: TCVTOOLWatershedPixel;
begin
  I := Q.Count;
  SetLength(Q.Items, I + 1);
  Q.Items[I].X := X;
  Q.Items[I].Y := Y;
  Q.Items[I].Priority := Priority;
  Inc(Q.Count);
  while I > 0 do
    begin
      Parent := (I - 1) div 2;
      if (Q.Items[Parent].Priority <= Q.Items[I].Priority) then
          Break;
      Tmp := Q.Items[Parent];
      Q.Items[Parent] := Q.Items[I];
      Q.Items[I] := Tmp;
      I := Parent;
    end;
end;

function HeapPop(var Q: TCVTOOLWatershedQueue): TCVTOOLWatershedPixel;
var
  I, L, R, Small: Integer;
  Tmp: TCVTOOLWatershedPixel;
begin
  Result := Q.Items[0];
  Dec(Q.Count);
  if Q.Count > 0 then
    begin
      Q.Items[0] := Q.Items[Q.Count];
      SetLength(Q.Items, Q.Count);
      I := 0;
      while True do
        begin
          L := I * 2 + 1;
          R := L + 1;
          Small := I;
          if (L < Q.Count) and (Q.Items[L].Priority < Q.Items[Small].Priority) then
              Small := L;
          if (R < Q.Count) and (Q.Items[R].Priority < Q.Items[Small].Priority) then
              Small := R;
          if Small = I then Break;
          Tmp := Q.Items[I];
          Q.Items[I] := Q.Items[Small];
          Q.Items[Small] := Tmp;
          I := Small;
        end;
    end
  else
      SetLength(Q.Items, 0);
end;

function GradientAt(const GX, GY: TCVTOOLLabelMap;
  const X, Y, W, H: Integer): Double;
var
  XX, YY: Integer;
  VX, VY: Double;
begin
  XX := Max(0, Min(W - 1, X));
  YY := Max(0, Min(H - 1, Y));
  VX := GX.Labels[XX, YY];
  VY := GY.Labels[XX, YY];
  Result := Sqrt(VX * VX + VY * VY);
end;

function BestNeighbourLabel(const Markers: TCVTOOLLabelMap;
  const GX, GY: TCVTOOLLabelMap; const X, Y, W, H: Integer): Integer;
var
  DX, DY, NX, NY, L, BestLabel: Integer;
  G, BestG: Double;
begin
  BestLabel := 0;
  BestG := 1e30;
  for DY := -1 to 1 do
    for DX := -1 to 1 do
      if (DX <> 0) or (DY <> 0) then
        begin
          NX := X + DX;
          NY := Y + DY;
          if (NX < 0) or (NY < 0) or (NX >= W) or (NY >= H) then Continue;
          L := Markers.Labels[NX, NY];
          if L <= 0 then Continue;
          G := GradientAt(GX, GY, NX, NY, W, H);
          if (G < BestG) or ((G = BestG) and (L < BestLabel)) then
            begin
              BestG := G;
              BestLabel := L;
            end;
        end;
  Result := BestLabel;
end;

function WatershedRaster(const Src: TMRaster;
  const Markers: TCVTOOLLabelMap): Boolean;
var
  W, H, X, Y, Seeds: Integer;
  Gray: TRasterPlane8;
  GX, GY: TCVTOOLLabelMap;
  Q: TCVTOOLWatershedQueue;
  P: TCVTOOLWatershedPixel;
  LabelValue: Integer;
begin
  Result := False;
  if (Src = nil) or (Markers = nil) then
      raise EArgumentException.Create('watershed: source or markers is nil');
  W := Src.Width;
  H := Src.Height;
  if (Markers.Width <> W) or (Markers.Height <> H) then
      raise EArgumentException.Create('watershed: marker size mismatch');
  Gray := TRasterPlane8.Create;
  GX := nil;
  GY := nil;
  try
    Gray.BuildFromRaster(Src, gmAverage);
    GX := SobelPlane(Gray, 1, 0, 3, 1, 0, bmReflect101);
    GY := SobelPlane(Gray, 0, 1, 3, 1, 0, bmReflect101);
    Seeds := 0;
    for Y := 0 to H - 1 do
      for X := 0 to W - 1 do
        if Markers.Labels[X, Y] > 0 then Inc(Seeds);
    if Seeds = 0 then
      begin
        Result := False;
        Exit;
      end;

    FillChar(Q, SizeOf(Q), 0);
    for Y := 0 to H - 1 do
      for X := 0 to W - 1 do
        if Markers.Labels[X, Y] = 0 then
          begin
            LabelValue := BestNeighbourLabel(Markers, GX, GY, X, Y, W, H);
            if LabelValue > 0 then
                HeapPush(Q, X, Y, GradientAt(GX, GY, X, Y, W, H));
          end;

    while Q.Count > 0 do
      begin
        P := HeapPop(Q);
        if Markers.Labels[P.X, P.Y] <> 0 then Continue;
        LabelValue := BestNeighbourLabel(Markers, GX, GY, P.X, P.Y, W, H);
        if LabelValue <= 0 then Continue;
        Markers.Labels[P.X, P.Y] := LabelValue;
        if P.X > 0 then
          if Markers.Labels[P.X - 1, P.Y] = 0 then
              HeapPush(Q, P.X - 1, P.Y, GradientAt(GX, GY, P.X - 1, P.Y, W, H));
        if P.X + 1 < W then
          if Markers.Labels[P.X + 1, P.Y] = 0 then
              HeapPush(Q, P.X + 1, P.Y, GradientAt(GX, GY, P.X + 1, P.Y, W, H));
        if P.Y > 0 then
          if Markers.Labels[P.X, P.Y - 1] = 0 then
              HeapPush(Q, P.X, P.Y - 1, GradientAt(GX, GY, P.X, P.Y - 1, W, H));
        if P.Y + 1 < H then
          if Markers.Labels[P.X, P.Y + 1] = 0 then
              HeapPush(Q, P.X, P.Y + 1, GradientAt(GX, GY, P.X, P.Y + 1, W, H));
      end;
    Result := True;
  finally
    DisposeObject(Gray);
    DisposeObject(GX);
    DisposeObject(GY);
  end;
end;

procedure PyrMeanShiftFilteringRasterTo(const Src, Dst: TMRaster;
  const Sp, Sr, MaxLevel: Integer);
var
  W, H, X, Y, DX, DY, NX, NY, Count, I: Integer;
  SR2, Dist: Double;
  P: TRColorEntry;
  SumR, SumG, SumB: Double;
  OutColor: TRColorEntry;
begin
  if Src = nil then
      raise EArgumentException.Create('pyrMeanShift: source is nil');
  if (Sp < 1) or (Sr < 1) then
      raise EArgumentException.Create('pyrMeanShift: Sp and Sr must be positive');
  W := Src.Width;
  H := Src.Height;
  Dst.SetSize(W, H, 0);
  SR2 := Sqr(Sr);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        P.BGRA := Src.Pixel[X, Y];
        SumR := 0; SumG := 0; SumB := 0; Count := 0;
        for DY := -Sp to Sp do
          for DX := -Sp to Sp do
            begin
              NX := X + DX;
              NY := Y + DY;
              if (NX < 0) or (NY < 0) or (NX >= W) or (NY >= H) then Continue;
              OutColor.BGRA := Src.Pixel[NX, NY];
              Dist := Sqr(P.R - OutColor.R) + Sqr(P.G - OutColor.G)
                + Sqr(P.B - OutColor.B);
              if Dist <= SR2 then
                begin
                  SumR := SumR + OutColor.R;
                  SumG := SumG + OutColor.G;
                  SumB := SumB + OutColor.B;
                  Inc(Count);
                end;
            end;
        if Count > 0 then
          begin
            OutColor.BGRA := P.BGRA;
            OutColor.R := Byte(Round(SumR / Count));
            OutColor.G := Byte(Round(SumG / Count));
            OutColor.B := Byte(Round(SumB / Count));
            Dst.Pixel[X, Y] := OutColor.BGRA;
          end
        else
            Dst.Pixel[X, Y] := P.BGRA;
      end;
  // MaxLevel is intentionally accepted but not acted on in this single level port.
  I := MaxLevel;
  if I < 0 then I := 0;
end;

function PyrMeanShiftFilteringRaster(const Src: TMRaster;
  const Sp, Sr, MaxLevel: Integer): TMRaster;
begin
  Result := TMRaster.Create;
  try
    PyrMeanShiftFilteringRasterTo(Src, Result, Sp, Sr, MaxLevel);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
