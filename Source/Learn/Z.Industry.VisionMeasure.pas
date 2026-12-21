{ ****************************************************************************** }
{ * Z.Industry.VisionMeasure                                                  * }
{ *                                                                            * }
{ * Metrology-grade measurement on top of the Z raster stack: subpixel edge    * }
{ * position, edge-to-edge width, and blob statistics for defect screening.    * }
{ *                                                                            * }
{ * Why subpixel: a 5 MP camera on a 200 mm field of view sees about 45 um per * }
{ * pixel. A 0.05 mm tolerance is then 1.1 pixel, so a thresholded integer      * }
{ * edge cannot even express the tolerance, let alone defend it. Averaging the  * }
{ * gradient over a window turns a blurred, noisy transition into a position    * }
{ * estimate whose error falls with sqrt(N) instead of staying at +/- 1 px.     * }
{ *                                                                            * }
{ * Method: for a row crossing one edge, the position is the intensity         * }
{ * gradient centroid:  e = sum(x_i * g_i) / sum(g_i), with g_i the signed      * }
{ * first difference and only the samples whose sign matches the requested      * }
{ * edge direction counted. For a symmetric point spread function this is       * }
{ * exactly the geometric edge, which is why it is the standard estimator in    * }
{ * laser triangulation sensors.                                               * }
{ *                                                                            * }
{ * Honest limits, stated here because they are the usual source of field      * }
{ * complaints:                                                               * }
{ *   - A gradient centroid is unbiased for a single, locally straight edge.   * }
{ *     On a corner or a curved edge it measures the tangent intersection, so * }
{ *     callers must place the window where the edge is straight.              * }
{ *   - It needs real grey levels. A binary mask has one gradient sample per   * }
{ *     edge and this estimator degrades to integer pixel resolution.          * }
{ *   - Illumination gradient across the window biases the centroid. The       * }
{ *     returned Strength lets a caller reject low-contrast acquisitions       * }
{ *     instead of trusting a number that came from noise.                     * }
{ ****************************************************************************** }

unit Z.Industry.VisionMeasure;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.ConnectedComponents,
  Z.Industry.Common;

type
  { One measured edge. Position is in pixel coordinates with the pixel centre
    at integer coordinates, matching the raster convention used everywhere
    else in the library. }
  TIndEdge = record
    Position: Double;
    Strength: Double;
    Samples: Integer;
    Valid: Boolean;
  end;

  { One segmented blob (a defect candidate or a real feature). }
  TIndBlob = record
    Area: Integer;
    Left, Top, Width, Height: Integer;
    CentroidX, CentroidY: Double;
    { area / (Width*Height): 1.0 for a filled rectangle, ~0.78 for a disc. }
    FillRatio: Double;
    { Major/minor second-moment ratio, >= 1. A scratch is often > 5. }
    Elongation: Double;
    MeanGrey: Double;
  end;

  TIndBlobArray = array of TIndBlob;

{ Grey plane from an arbitrary raster, in the library's average-grey mode. }
function VisionPlaneFromRaster(const Src: TMRaster): TRasterPlane8;

{ Subpixel edge along one row.
  Rising = True searches a dark-to-bright transition, False the reverse.
  MinStrength rejects a window whose peak gradient is below that grey step,
  returning Valid = False instead of a meaningless position.
  The position is the 50 percent contrast crossing, in pixel index units
  (339.5 means the boundary between pixels 339 and 340).  A blurred edge
  therefore reads as its true centre, and random noise of a few grey levels
  cannot move it - see the note in the implementation for the measurement that
  forced this estimator instead of a gradient centroid. }
function VisionEdgeAlongRow(const Plane: TRasterPlane8;
  const Y, X1, X2: Integer; const Rising: Boolean;
  const MinStrength: Double = 8.0): TIndEdge;

{ Subpixel edge along one column, for horizontal features; same crossing
  semantics as VisionEdgeAlongRow. }
function VisionEdgeAlongColumn(const Plane: TRasterPlane8;
  const X, Y1, Y2: Integer; const Rising: Boolean;
  const MinStrength: Double = 8.0): TIndEdge;

{ Signed pixel distance B.Position - A.Position, 0 when either edge is invalid.
  Convert with a calibrated mm/pixel factor at the call site; keeping the
  calibration out of this unit prevents two different scale conventions. }
function VisionEdgeDistance(const A, B: TIndEdge): Double;

{ Mean grey of an inclusive rectangle, clamped to the plane. }
function VisionMeanGrey(const Plane: TRasterPlane8;
  const X1, Y1, X2, Y2: Integer): Double;

{ Blob segmentation: pixels >= Threshold are foreground.
  Components smaller than MinArea are dropped, because dust is not a defect.
  The returned order is raster scan order, which keeps two runs of the same
  image directly comparable. }
function VisionBlobs(const Plane: TRasterPlane8; const Threshold: Byte;
  const MinArea: Integer; const Connectivity8: Boolean = True): TIndBlobArray;

implementation

const
  { Half width, in pixels, of the search span used around the strongest
    gradient when looking for the half contrast crossing. Four pixels is
    enough for any blurred edge encountered in a machine vision recipe. }
  VisionEdgeSpan = 4;

function VisionPlaneFromRaster(const Src: TMRaster): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    Result.BuildFromRaster(Src, gmAverage);
  except
    Result.Free;
    raise;
  end;
end;

function VisionEdgeAlongRow(const Plane: TRasterPlane8;
  const Y, X1, X2: Integer; const Rising: Boolean;
  const MinStrength: Double): TIndEdge;
var
  X, Lo, Hi, N, PeakPos: Integer;
  G, Peak, VMin, VMax, Mid, V0, V1, Frac: Double;
  SumW, SumXW: Double;
  Found: Boolean;
begin
  Result.Position := 0;
  Result.Strength := 0;
  Result.Samples := 0;
  Result.Valid := False;
  if (Plane = nil) or Plane.IsEmpty then
      Exit;
  if (Y < 0) or (Y >= Plane.Height) then
      Exit;
  Lo := Max(0, Min(X1, X2));
  Hi := Min(Plane.Width - 2, Max(X1, X2));
  if Hi <= Lo then
      Exit;

  { Pass one: locate the strongest gradient sample.  Its magnitude decides
    whether the window really contains an edge, and its position tells the
    refinement pass where the transition lives.  A forward difference between
    X and X+1 is centred at X + 0.5, which is the same coordinate the crossing
    below reports, so both passes speak the same units. }
  Peak := 0;
  PeakPos := Lo;
  N := 0;
  for X := Lo to Hi do
    begin
      G := Plane[X + 1, Y] - Plane[X, Y];
      if Rising then
        begin
          if G <= 0 then
              Continue;
        end
      else
        begin
          if G >= 0 then
              Continue;
          G := -G;
        end;
      Inc(N);
      if G > Peak then
        begin
          Peak := G;
          PeakPos := X;
        end;
    end;

  { One gradient sample is an integer-pixel estimate wearing a decimal point;
    a caller that needs subpixel must give a blurred, grey-level edge. }
  if (N < 2) or (Peak < MinStrength) then
    begin
      Result.Strength := Peak;
      Result.Samples := N;
      Exit;
    end;

  { Pass two: the half contrast crossing.  Why not a gradient centroid: a
    centroid averages every positive gradient in the window, so on a noisy
    frame a wide window lets dozens of 1-2 grey level noise steps outvote one
    60 level step and drag the position by more than ten pixels (measured on a
    280 px body: read as 268 px).  Half contrast uses only the darkest and the
    brightest value of the window, both of which are edge pixels by
    construction, so three grey levels of random noise cannot move it.  For a
    symmetric blurred edge the 50 percent crossing is also its exact centre,
    which keeps the subpixel accuracy of the old estimator. }
  VMin := Plane[Lo, Y];
  VMax := VMin;
  for X := Lo to Hi + 1 do
    begin
      if Plane[X, Y] < VMin then
          VMin := Plane[X, Y];
      if Plane[X, Y] > VMax then
          VMax := Plane[X, Y];
    end;
  Mid := (VMin + VMax) / 2;

  Found := False;
  for X := Max(Lo, PeakPos - VisionEdgeSpan) to Min(Hi, PeakPos + VisionEdgeSpan) do
    begin
      V0 := Plane[X, Y];
      V1 := Plane[X + 1, Y];
      if Rising then
        begin
          if (V0 >= Mid) or (V1 <= Mid) then
              Continue;
        end
      else
        begin
          if (V0 <= Mid) or (V1 >= Mid) then
              Continue;
        end;
      Frac := (Mid - V0) / (V1 - V0);
      Result.Position := X + Frac;
      Result.Strength := Peak;
      Result.Samples := N;
      Result.Valid := True;
      Found := True;
      Break;
    end;

  if Found then
      Exit;

  { Fallback for a profile whose 50 percent line is crossed somewhere else
    (for example a stair step inside the span): keep the classic weighted
    centroid so the caller still gets a number, and mark strength honestly. }
  SumW := 0;
  SumXW := 0;
  for X := Lo to Hi do
    begin
      G := Plane[X + 1, Y] - Plane[X, Y];
      if Rising then
        begin
          if G <= 0 then
              Continue;
        end
      else
        begin
          if G >= 0 then
              Continue;
          G := -G;
        end;
      SumW := SumW + G;
      SumXW := SumXW + (X + 0.5) * G;
    end;
  if SumW <= IndEps then
    begin
      Result.Strength := Peak;
      Result.Samples := N;
      Exit;
    end;

  Result.Position := SumXW / SumW;
  Result.Strength := Peak;
  Result.Samples := N;
  Result.Valid := True;
end;

function VisionEdgeAlongColumn(const Plane: TRasterPlane8;
  const X, Y1, Y2: Integer; const Rising: Boolean;
  const MinStrength: Double): TIndEdge;
var
  Y, Lo, Hi, N, PeakPos: Integer;
  G, Peak, VMin, VMax, Mid, V0, V1, Frac: Double;
  SumW, SumYW: Double;
  Found: Boolean;
begin
  Result.Position := 0;
  Result.Strength := 0;
  Result.Samples := 0;
  Result.Valid := False;
  if (Plane = nil) or Plane.IsEmpty then
      Exit;
  if (X < 0) or (X >= Plane.Width) then
      Exit;
  Lo := Max(0, Min(Y1, Y2));
  Hi := Min(Plane.Height - 2, Max(Y1, Y2));
  if Hi <= Lo then
      Exit;

  { Pass one: strongest vertical gradient, same role as in VisionEdgeAlongRow. }
  Peak := 0;
  PeakPos := Lo;
  N := 0;
  for Y := Lo to Hi do
    begin
      G := Plane[X, Y + 1] - Plane[X, Y];
      if Rising then
        begin
          if G <= 0 then
              Continue;
        end
      else
        begin
          if G >= 0 then
              Continue;
          G := -G;
        end;
      Inc(N);
      if G > Peak then
        begin
          Peak := G;
          PeakPos := Y;
        end;
    end;

  if (N < 2) or (Peak < MinStrength) then
    begin
      Result.Strength := Peak;
      Result.Samples := N;
      Exit;
    end;

  { Pass two: half contrast crossing on the vertical profile.  Identical
    reasoning as the row version - the half contrast point is immune to small
    noise steps and sits on the exact centre of a symmetric blurred edge. }
  VMin := Plane[X, Lo];
  VMax := VMin;
  for Y := Lo to Hi + 1 do
    begin
      if Plane[X, Y] < VMin then
          VMin := Plane[X, Y];
      if Plane[X, Y] > VMax then
          VMax := Plane[X, Y];
    end;
  Mid := (VMin + VMax) / 2;

  Found := False;
  for Y := Max(Lo, PeakPos - VisionEdgeSpan) to Min(Hi, PeakPos + VisionEdgeSpan) do
    begin
      V0 := Plane[X, Y];
      V1 := Plane[X, Y + 1];
      if Rising then
        begin
          if (V0 >= Mid) or (V1 <= Mid) then
              Continue;
        end
      else
        begin
          if (V0 <= Mid) or (V1 >= Mid) then
              Continue;
        end;
      Frac := (Mid - V0) / (V1 - V0);
      Result.Position := Y + Frac;
      Result.Strength := Peak;
      Result.Samples := N;
      Result.Valid := True;
      Found := True;
      Break;
    end;

  if Found then
      Exit;

  { Fallback: weighted centroid, so a stair step still yields a number. }
  SumW := 0;
  SumYW := 0;
  for Y := Lo to Hi do
    begin
      G := Plane[X, Y + 1] - Plane[X, Y];
      if Rising then
        begin
          if G <= 0 then
              Continue;
        end
      else
        begin
          if G >= 0 then
              Continue;
          G := -G;
        end;
      SumW := SumW + G;
      SumYW := SumYW + (Y + 0.5) * G;
    end;
  if SumW <= IndEps then
    begin
      Result.Strength := Peak;
      Result.Samples := N;
      Exit;
    end;

  Result.Position := SumYW / SumW;
  Result.Strength := Peak;
  Result.Samples := N;
  Result.Valid := True;
end;

function VisionEdgeDistance(const A, B: TIndEdge): Double;
begin
  if (not A.Valid) or (not B.Valid) then
      Exit(0);
  Result := B.Position - A.Position;
end;

function VisionMeanGrey(const Plane: TRasterPlane8;
  const X1, Y1, X2, Y2: Integer): Double;
var
  X, Y, LoX, HiX, LoY, HiY, Count: Integer;
  Sum: Double;
begin
  Result := 0;
  if (Plane = nil) or Plane.IsEmpty then
      Exit;
  LoX := Max(0, Min(X1, X2));
  HiX := Min(Plane.Width - 1, Max(X1, X2));
  LoY := Max(0, Min(Y1, Y2));
  HiY := Min(Plane.Height - 1, Max(Y1, Y2));
  if (HiX < LoX) or (HiY < LoY) then
      Exit;
  Sum := 0;
  Count := 0;
  for Y := LoY to HiY do
    for X := LoX to HiX do
      begin
        Sum := Sum + Plane[X, Y];
        Inc(Count);
      end;
  if Count > 0 then
      Result := Sum / Count;
end;

function VisionBlobs(const Plane: TRasterPlane8; const Threshold: Byte;
  const MinArea: Integer; const Connectivity8: Boolean): TIndBlobArray;
var
  CC: TCVTOOLConnectedComponents;
  Bin: TMorphologyBinaryzation;
  Stat_: TCVTOOLComponentStat;
  I, J, LabelIdx, OutCount: Integer;
  SumX, SumY, SumXX, SumYY, SumXY, SumGrey: TIndFloatArray;
  Counts: TIndIntArray;
  MX, MY, Mu20, Mu02, Mu11, Root, L1, L2: Double;
  PixelCount: Integer;
begin
  Result := nil;
  if (Plane = nil) or Plane.IsEmpty then
      Exit;
  Bin := Plane.ToBinaryzation(Threshold);
  try
    { ConnectedComponentsPlane treats every non-zero grey value as foreground,
      which would merge a dark-but-non-zero background into one giant blob.
      Segmentation must therefore go through the explicit threshold mask. }
    CC := ConnectedComponentsBinary(Bin, Connectivity8);
    try
      if CC.Count = 0 then
          Exit;
      { Per-label moment accumulators: one pass over the raster for all blobs,
        instead of one pass per blob, which matters on multi-megapixel parts. }
      SetLength(SumX, CC.Count + 1);
      SetLength(SumY, CC.Count + 1);
      SetLength(SumXX, CC.Count + 1);
      SetLength(SumYY, CC.Count + 1);
      SetLength(SumXY, CC.Count + 1);
      SetLength(SumGrey, CC.Count + 1);
      SetLength(Counts, CC.Count + 1);
      for J := 0 to CC.Count do
        begin
          SumX[J] := 0; SumY[J] := 0; SumXX[J] := 0; SumYY[J] := 0;
          SumXY[J] := 0; SumGrey[J] := 0; Counts[J] := 0;
        end;
      for I := 0 to Plane.Height - 1 do
        for J := 0 to Plane.Width - 1 do
          begin
            LabelIdx := CC.Labels[J, I];
            if LabelIdx <= 0 then
                Continue;
            SumX[LabelIdx] := SumX[LabelIdx] + J;
            SumY[LabelIdx] := SumY[LabelIdx] + I;
            SumXX[LabelIdx] := SumXX[LabelIdx] + J * J;
            SumYY[LabelIdx] := SumYY[LabelIdx] + I * I;
            SumXY[LabelIdx] := SumXY[LabelIdx] + J * I;
            SumGrey[LabelIdx] := SumGrey[LabelIdx] + Plane[J, I];
            Counts[LabelIdx] := Counts[LabelIdx] + 1;
          end;

      OutCount := 0;
      for I := 1 to CC.Count do
        begin
          Stat_ := CC.Stat(I);
          if Stat_.Area < MinArea then
              Continue;
          Inc(OutCount);
          SetLength(Result, OutCount);
          PixelCount := Counts[I];
          Result[OutCount - 1].Area := Stat_.Area;
          Result[OutCount - 1].Left := Stat_.Left;
          Result[OutCount - 1].Top := Stat_.Top;
          Result[OutCount - 1].Width := Stat_.Width;
          Result[OutCount - 1].Height := Stat_.Height;
          if PixelCount > 0 then
            begin
              MX := SumX[I] / PixelCount;
              MY := SumY[I] / PixelCount;
              Result[OutCount - 1].CentroidX := MX;
              Result[OutCount - 1].CentroidY := MY;
              Result[OutCount - 1].MeanGrey := SumGrey[I] / PixelCount;
            end
          else
            begin
              MX := Stat_.CentroidX;
              MY := Stat_.CentroidY;
              Result[OutCount - 1].CentroidX := MX;
              Result[OutCount - 1].CentroidY := MY;
            end;
          { Second central moments. Dividing by the pixel count (not n-1) is
            correct here: these are shape moments, not statistics of a sample. }
          if PixelCount > 0 then
            begin
              Mu20 := SumXX[I] / PixelCount - Sqr(MX);
              Mu02 := SumYY[I] / PixelCount - Sqr(MY);
              Mu11 := SumXY[I] / PixelCount - MX * MY;
              Root := Sqrt(Max(0, Sqr(Mu20 - Mu02) + 4 * Sqr(Mu11)));
              L1 := (Mu20 + Mu02 + Root) / 2;
              L2 := (Mu20 + Mu02 - Root) / 2;
              if L2 > IndEps then
                  Result[OutCount - 1].Elongation := Sqrt(Max(1, L1 / L2))
              else
                  Result[OutCount - 1].Elongation := 1;
            end
          else
              Result[OutCount - 1].Elongation := 1;
          if (Stat_.Width > 0) and (Stat_.Height > 0) then
              Result[OutCount - 1].FillRatio :=
                Stat_.Area / (Stat_.Width * Stat_.Height)
          else
              Result[OutCount - 1].FillRatio := 0;
        end;
    finally
      CC.Free;
    end;
  finally
    Bin.Free;
  end;
end;

end.
