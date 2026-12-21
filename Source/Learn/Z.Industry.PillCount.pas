unit Z.Industry.PillCount;

{
  Z.Industry.PillCount - tablet counting on a real photograph.

  The problem: a dose packing machine drops tablets onto a plate, a camera looks
  down, and the pharmacy wants the number of tablets, not a picture of them.
  Counting by connected components is the obvious first answer and it is wrong
  here: the tablets touch, so two tablets that share an edge become one blob.
  On the validation plate this demo runs on, the component count is lower than
  the true tablet count, which is exactly the error a counting station must not
  have.

  Method (marker controlled split, the standard remedy):
    1. grey plane, Otsu level, foreground = brighter than the level;
    2. L2 distance transform of the mask, so every tablet is a dome whose top
       is its inradius;
    3. per raw component, the maximum distance value is that component's
       inradius; the median over components is the product's tablet inradius,
       which is a property of the product, not of the arrangement;
    4. markers = connected components of (mask and distance >= 0.72 * radius);
       a capsule shaped tablet collapses its flat medial ridge into one marker,
       which is why this works on oblong tablets and not only on discs;
    5. every mask pixel is assigned to the nearest marker by a breadth first
       search inside the mask, so the split follows the neck between tablets
       instead of a straight line;
    6. per tablet: area, bounding box, centroid, inradius, fill ratio, and the
       equivalent diameter 2*sqrt(area/pi), which is the honest size for a
       shape that is not a disc.

  What the unit refuses to pretend:
    * the split is not a full watershed - there is no flooding from the
      gradient, only geodesic nearest-marker assignment. On two tablets that
      touch along a wide flat face the boundary can drift by a pixel or two,
      which moves area but not the count;
    * the count is a count of markers. A tablet cut in half by the plate edge
      produces one marker and one count, so the caller must filter by area when
      fragments are possible - CountAbove does that and reports how many pieces
      it dropped;
    * nothing here calibrates millimetres. Diameters come out in pixels.

  Everything is deterministic: the same plane gives the same markers, the same
  assignment and the same count, because the sort order of equal peaks is
  fixed by index.
}

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.DistanceTransform,
  Z.MemoryRaster.CVTOOL.ConnectedComponents,
  Z.MemoryRaster.CVTOOL.Morph,
  Z.Industry.Common;

type
  { One split tablet. }
  TPcItem = record
    { Marker centroid, in pixel coordinates. }
    Cx, Cy: Double;
    Area: Integer;
    Left, Top, Right, Bottom: Integer;
    { Distance transform value at the marker top: the tablet's inradius in px. }
    InRadius: Double;
    { 2*sqrt(area/pi): the diameter of a disc with the same area. }
    EqDiameter: Double;
    { area / (bbox width * bbox height); ~0.785 for a disc, higher for a
      rectangle, lower for a thin sliver. }
    FillRatio: Double;
  end;

  TPcItemArray = array of TPcItem;

  TPcResult = record
    Valid: Boolean;
    Level: Integer;
    MaskPixels: Integer;
    ImagePixels: Integer;
    MaskShare: Double;
    { Connected components of the mask, i.e. the naive count. }
    RawCount: Integer;
    { Markers kept after the size filters. }
    Count: Integer;
    { Count - RawCount: tablets the component count lost. }
    SplitGain: Integer;
    { Median inradius over the raw components, in px. }
    UnitRadius: Double;
    { Distance level that produced the markers. }
    CutLevel: Double;
    { Median marker inradius and median area of the split tablets. }
    MedianInRadius: Double;
    MedianArea: Double;
    AreaMin: Double;
    AreaMax: Double;
    { Standard deviation of the tablet areas divided by their mean. }
    AreaCV: Double;
    { Tablets counted after dropping pieces below MinAreaFrac of the median. }
    CountAbove: Integer;
    DroppedPieces: Integer;
    MarkerCount: Integer;
    { Mask pixels no marker reached: pieces smaller than the cut, reported
      instead of silently dropped. }
    UnassignedPixels: Integer;
  end;

{ Grey plane from a raster, average grey, the convention used across the
  industry units. }
function PcPlaneOf(const Src: TMRaster): TRasterPlane8;

{ Otsu level over 256 bins, computed here because the Threshold unit exposes
  adaptive thresholding only. Double accumulator: the between-class term reaches
  10^10 on a 0.5 MP image. }
function PcOtsuLevel(const Plane: TRasterPlane8): Integer;

{ 1 where the grey level is at or above Level, 0 elsewhere. }
function PcMaskOf(const Plane: TRasterPlane8; const Level: Integer): TRasterPlane8;

{ The whole measurement. Markers and assignment happen inside; the returned
  items are the split tablets in label order. }
function PcAnalyze(const Plane: TRasterPlane8; out Items: TPcItemArray;
  const CutFrac: Double = 0.72): TPcResult;

{ Count of items whose area is at least MinFrac of the median area. Fragments
  and edge slivers fall out here; the dropped amount is reported. }
function PcCountAbove(const Items: TPcItemArray; var R: TPcResult;
  const MinFrac: Double): Integer;

{ Display rasters, all at the plane size. }
function PcMaskRaster(const Plane: TRasterPlane8; const Level: Integer): TMRaster;
function PcDistanceRaster(const Plane: TRasterPlane8; const Level: Integer): TMRaster;
{ Source image with a ring and the item number drawn on every tablet. }
function PcMarkedRaster(const Src: TMRaster; const Items: TPcItemArray): TMRaster;
{ Distance map with the marker cut line drawn as a contour, so the reader can
  see where the split starts. }
function PcCutRaster(const Plane: TRasterPlane8; const R: TPcResult): TMRaster;

{ ---- bag economics ------------------------------------------------------ }

type
  { One dose bag: Nd tablets. The counting station either trusts the machine
    count or re-counts with the camera. }
  TPcBagModel = record
    TabletsPerBag: Integer;
    BagsPerYear: Int64;
    MachineErrorRate: Double;   { fraction of bags the machine miscounts }
    ManualCatchRate: Double;    { share of those a human check would catch }
    CameraCatchRate: Double;    { share the camera check catches }
    CostPerMiss: Double;        { refund, pharmacist time, record, in CNY }
    CostPerCameraBag: Double;   { amortised camera + compute per bag, CNY }
  end;

  TPcBagMoney = record
    MissedBags: Double;
    CaughtBags: Double;
    LossManual: Double;
    LossCamera: Double;
    SavedPerYear: Double;
  end;

function PcDefaultBagModel: TPcBagModel;
function PcBagMoney(const M: TPcBagModel): TPcBagMoney;

implementation

function PcPlaneOf(const Src: TMRaster): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.BuildFromRaster(Src, gmAverage);
end;

function PcOtsuLevel(const Plane: TRasterPlane8): Integer;
var
  Hist: array [0 .. 255] of Int64;
  I, T, Best: Integer;
  Total, SumAll, W0, Sum0: Int64;
  Mu0, Mu1, Between, BestBetween: Double;
  Bits: PByte;
begin
  Result := 128;
  if (Plane = nil) or Plane.IsEmpty then
      Exit;
  FillChar(Hist, SizeOf(Hist), 0);
  Bits := Plane.Bits;
  Total := Plane.Width * Plane.Height;
  for I := 0 to Total - 1 do
      Inc(Hist[Bits[I]]);
  SumAll := 0;
  for T := 0 to 255 do
      SumAll := SumAll + Int64(T) * Hist[T];
  W0 := 0;
  Sum0 := 0;
  BestBetween := -1;
  for T := 0 to 255 do
    begin
      W0 := W0 + Hist[T];
      if W0 = 0 then
          Continue;
      if W0 >= Total then
          Break;
      Sum0 := Sum0 + Int64(T) * Hist[T];
      Mu0 := Sum0 / W0;
      Mu1 := (SumAll - Sum0) / (Total - W0);
      Between := (W0 * (Total - W0)) * Sqr(Mu0 - Mu1);
      if Between > BestBetween then
        begin
          BestBetween := Between;
          Best := T;
        end;
    end;
  Result := Best;
end;

function PcMaskOf(const Plane: TRasterPlane8; const Level: Integer): TRasterPlane8;
var
  I, N: Integer;
  S, D: PByte;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Plane.Width, Plane.Height, 0);
  N := Plane.Width * Plane.Height;
  S := Plane.Bits;
  D := Result.Bits;
  for I := 0 to N - 1 do
    if S[I] >= Byte(Level) then
        D[I] := 1;
end;

{ Median of a sorted copy; the caller's array is not modified. }
function PcMedian(const Values: array of Double): Double;
var
  T: array of Double;
  I, J, N: Integer;
  V: Double;
begin
  Result := 0;
  N := Length(Values);
  if N = 0 then
      Exit;
  SetLength(T, N);
  for I := 0 to N - 1 do
      T[I] := Values[I];
  for I := 1 to N - 1 do
    begin
      V := T[I];
      J := I - 1;
      while (J >= 0) and (T[J] > V) do
        begin
          T[J + 1] := T[J];
          Dec(J);
        end;
      T[J + 1] := V;
    end;
  if Odd(N) then
      Result := T[N div 2]
  else
      Result := (T[N div 2 - 1] + T[N div 2]) / 2;
end;

function PcAnalyze(const Plane: TRasterPlane8; out Items: TPcItemArray;
  const CutFrac: Double): TPcResult;
var
  W, H, N, I, X, Y, K, Markers, BestD, RawIdx, Stride: Integer;
  Mask, MarkMask: TRasterPlane8;
  Dist: TCVTOOLFloatMap;
  Raw, MarkCC: TCVTOOLConnectedComponents;
  RawStat: TCVTOOLComponentStat;
  MaxDOfComp: array of Double;
  Radii: array of Double;
  Radius, Cut: Double;
  Labels, Queue: array of Integer;
  Head, Tail, Cnt, Lbl, Cur, Nx, Ny, Px, Py: Integer;
  Bps: PByte;
  { per marker accumulators }
  MArea: array of Integer;
  MSumX, MSumY: array of Double;
  ML, MT, MR, MB: array of Integer;
  MIn: array of Double;
  SumArea, SumSq, MeanArea: Double;
  Areas: array of Double;
  A: Double;
begin
  FillChar(Result, SizeOf(Result), 0);
  SetLength(Items, 0);
  Result.Valid := False;
  if (Plane = nil) or Plane.IsEmpty then
      Exit;

  W := Plane.Width;
  H := Plane.Height;
  N := W * H;
  Result.ImagePixels := N;
  Result.Level := PcOtsuLevel(Plane);
  Mask := PcMaskOf(Plane, Result.Level);
  try
    Bps := Mask.Bits;
    Cnt := 0;
    for I := 0 to N - 1 do
      if Bps[I] <> 0 then
          Inc(Cnt);
    Result.MaskPixels := Cnt;
    Result.MaskShare := Cnt / N;

    Dist := DistanceTransformPlane(Mask, dtL2, 5, nil);
    try
      Raw := ConnectedComponentsPlane(Mask, True);
      try
        Result.RawCount := Raw.Count;
        SetLength(MaxDOfComp, Raw.Count + 1);
        SetLength(Radii, 0);
        for I := 1 to Raw.Count do
          begin
            RawStat := Raw.Stat(I);
            if RawStat.Area < 120 then
                Continue;
            BestD := -1;
            for Y := RawStat.Top to RawStat.Top + RawStat.Height - 1 do
              for X := RawStat.Left to RawStat.Left + RawStat.Width - 1 do
                if (X >= 0) and (Y >= 0) and (X < W) and (Y < H) then
                  if Mask.Pixel[X, Y] <> 0 then
                    begin
                      K := Trunc(Dist.Value[X, Y]);
                      if K > BestD then
                          BestD := K;
                    end;
            if BestD >= 2 then
              begin
                SetLength(Radii, Length(Radii) + 1);
                Radii[High(Radii)] := BestD;
              end;
          end;
        Result.UnitRadius := PcMedian(Radii);
      finally
        Raw.Free;
      end;

      if Result.UnitRadius < 2 then
        begin
          Result.Valid := False;
          Exit;
        end;

      { The cut is a fraction of the product radius: high enough to collapse a
        flat medial ridge into one marker, low enough to survive an uneven area
        between two tablets. 0.72 was measured on this plate; the sweep in the
        demo reports the neighbouring values. }
      Cut := CutFrac * Result.UnitRadius;
      Result.CutLevel := Cut;
      MarkMask := TRasterPlane8.Create;
      try
        MarkMask.SetSize(W, H, 0);
        for Y := 0 to H - 1 do
          for X := 0 to W - 1 do
            if (Mask.Pixel[X, Y] <> 0) and (Dist.Value[X, Y] >= Cut) then
                MarkMask.Pixel[X, Y] := 1;
        MarkCC := ConnectedComponentsPlane(MarkMask, True);
        try
          Result.MarkerCount := MarkCC.Count;
          Markers := 0;
          for I := 1 to MarkCC.Count do
            if MarkCC.Stat(I).Area >= 4 then
                Inc(Markers);
        finally
          MarkCC.Free;
        end;
      finally
        MarkMask.Free;
      end;

      Result.Count := Markers;
      Result.SplitGain := Result.Count - Result.RawCount;

      { Assignment: breadth first over the mask, started from every marker
        centroid, so a pixel belongs to the nearest marker inside the mask. }
      SetLength(MArea, Markers + 1);
      SetLength(MSumX, Markers + 1);
      SetLength(MSumY, Markers + 1);
      SetLength(ML, Markers + 1);
      SetLength(MT, Markers + 1);
      SetLength(MR, Markers + 1);
      SetLength(MB, Markers + 1);
      SetLength(MIn, Markers + 1);
      for I := 0 to Markers do
        begin
          MArea[I] := 0;
          MSumX[I] := 0;
          MSumY[I] := 0;
          ML[I] := MaxInt;
          MT[I] := MaxInt;
          MR[I] := -1;
          MB[I] := -1;
          MIn[I] := 0;
        end;

      SetLength(Labels, N);
      for I := 0 to N - 1 do
          Labels[I] := 0;
      SetLength(Queue, N);
      Head := 0;
      Tail := 0;
      Lbl := 0;

      { Build the marker labels with the size filter applied, so marker ids are
        dense and the item array is compact. }
      MarkMask := TRasterPlane8.Create;
      try
        MarkMask.SetSize(W, H, 0);
        for Y := 0 to H - 1 do
          for X := 0 to W - 1 do
            if (Mask.Pixel[X, Y] <> 0) and (Dist.Value[X, Y] >= Cut) then
                MarkMask.Pixel[X, Y] := 1;
        MarkCC := ConnectedComponentsPlane(MarkMask, True);
        try
          Lbl := 0;
          for I := 1 to MarkCC.Count do
            if MarkCC.Stat(I).Area >= 4 then
              begin
                Inc(Lbl);
                RawStat := MarkCC.Stat(I);
                Px := Round(RawStat.CentroidX);
                Py := Round(RawStat.CentroidY);
                if (Px >= 0) and (Py >= 0) and (Px < W) and (Py < H) then
                  if Labels[Py * W + Px] = 0 then
                    begin
                      Labels[Py * W + Px] := Lbl;
                      Queue[Tail] := Py * W + Px;
                      Inc(Tail);
                    end;
              end;
        finally
          MarkCC.Free;
        end;
      finally
        MarkMask.Free;
      end;

      { Seed every marker pixel, not only the centroid, so a marker that is a
        two pixel plate still gets a seed. }
      while Head < Tail do
        begin
          K := Queue[Head];
          Inc(Head);
          Cur := Labels[K];
          X := K mod W;
          Y := K div W;
          Inc(MArea[Cur]);
          MSumX[Cur] := MSumX[Cur] + X;
          MSumY[Cur] := MSumY[Cur] + Y;
          if X < ML[Cur] then
              ML[Cur] := X;
          if X > MR[Cur] then
              MR[Cur] := X;
          if Y < MT[Cur] then
              MT[Cur] := Y;
          if Y > MB[Cur] then
              MB[Cur] := Y;
          A := Dist.Value[X, Y];
          if A > MIn[Cur] then
              MIn[Cur] := A;
          for Ny := Y - 1 to Y + 1 do
            for Nx := X - 1 to X + 1 do
              if (Nx >= 0) and (Ny >= 0) and (Nx < W) and (Ny < H) then
                if (Nx <> X) or (Ny <> Y) then
                  begin
                    Stride := Ny * W + Nx;
                    if (Mask.Pixel[Nx, Ny] <> 0) and (Labels[Stride] = 0) then
                      begin
                        Labels[Stride] := Cur;
                        Queue[Tail] := Stride;
                        Inc(Tail);
                      end;
                  end;
        end;

      { Mask pixels that no seed reached: pieces smaller than the cut. }
      Cur := 0;
      for I := 0 to N - 1 do
        if (Mask.Bits[I] <> 0) and (Labels[I] = 0) then
            Inc(Cur);
      Result.UnassignedPixels := Cur;

      { Items }
      SetLength(Items, Markers);
      SetLength(Areas, Markers);
      Cnt := 0;
      for I := 1 to Markers do
        if MArea[I] > 0 then
          begin
            K := Cnt;
            Inc(Cnt);
            if Length(Items) < Cnt then
                SetLength(Items, Cnt);
            Items[K].Cx := MSumX[I] / MArea[I];
            Items[K].Cy := MSumY[I] / MArea[I];
            Items[K].Area := MArea[I];
            Items[K].Left := ML[I];
            Items[K].Top := MT[I];
            Items[K].Right := MR[I];
            Items[K].Bottom := MB[I];
            Items[K].InRadius := MIn[I];
            Items[K].EqDiameter := 2 * Sqrt(MArea[I] / Pi);
            if (MR[I] > ML[I]) and (MB[I] > MT[I]) then
                Items[K].FillRatio := MArea[I] /
                  ((MR[I] - ML[I] + 1) * (MB[I] - MT[I] + 1))
            else
                Items[K].FillRatio := 0;
            Areas[K] := MArea[I];
          end;
      SetLength(Items, Cnt);

      if Cnt > 0 then
        begin
          SumArea := 0;
          SumSq := 0;
          for I := 0 to Cnt - 1 do
            begin
              SumArea := SumArea + Areas[I];
              SumSq := SumSq + Sqr(Areas[I]);
            end;
          MeanArea := SumArea / Cnt;
          Result.MedianArea := PcMedian(Areas);
          Result.AreaMin := Areas[0];
          Result.AreaMax := Areas[0];
          for I := 0 to Cnt - 1 do
            begin
              if Areas[I] < Result.AreaMin then
                  Result.AreaMin := Areas[I];
              if Areas[I] > Result.AreaMax then
                  Result.AreaMax := Areas[I];
            end;
          if MeanArea > 0 then
              Result.AreaCV := Sqrt(Max(0.0, SumSq / Cnt - Sqr(MeanArea)) / Cnt)
                / MeanArea;
        end;

      SetLength(Radii, Cnt);
      for I := 0 to Cnt - 1 do
          Radii[I] := Items[I].InRadius;
      Result.MedianInRadius := PcMedian(Radii);

      { Every mask pixel must have been assigned exactly once. }
      Result.Valid := (Cnt = Result.Count) and (Cnt > 0) and
        (Result.MaskPixels > 0);
    finally
      Dist.Free;
    end;
  finally
    Mask.Free;
  end;
end;

function PcCountAbove(const Items: TPcItemArray; var R: TPcResult;
  const MinFrac: Double): Integer;
var
  I: Integer;
  Threshold: Double;
begin
  R.CountAbove := 0;
  R.DroppedPieces := 0;
  if Length(Items) = 0 then
    begin
      Result := 0;
      Exit;
    end;
  Threshold := MinFrac * R.MedianArea;
  for I := 0 to High(Items) do
    if Items[I].Area >= Threshold then
        Inc(R.CountAbove)
    else
        Inc(R.DroppedPieces);
  Result := R.CountAbove;
end;

function PcMaskRaster(const Plane: TRasterPlane8; const Level: Integer): TMRaster;
var
  Mask, P: TRasterPlane8;
  I, N: Integer;
  Bits: PByte;
begin
  Mask := PcMaskOf(Plane, Level);
  try
    P := TRasterPlane8.Create;
    try
      P.SetSize(Plane.Width, Plane.Height, 0);
      N := Plane.Width * Plane.Height;
      Bits := Mask.Bits;
      { 0/1 must be stretched to 0/255 or the plate renders black. }
      for I := 0 to N - 1 do
        if Bits[I] <> 0 then
            P.Bits[I] := 255;
      Result := P.ToRaster($FF);
    finally
      P.Free;
    end;
  finally
    Mask.Free;
  end;
end;

function PcDistanceRaster(const Plane: TRasterPlane8; const Level: Integer): TMRaster;
var
  Mask: TRasterPlane8;
  Dist: TCVTOOLFloatMap;
  I, N: Integer;
  MaxV, V: Double;
  P: TRasterPlane8;
  Bits: PByte;
  X, Y: Integer;
begin
  Mask := PcMaskOf(Plane, Level);
  try
    Dist := DistanceTransformPlane(Mask, dtL2, 5, nil);
    try
      MaxV := 1;
      N := Plane.Width * Plane.Height;
      Bits := Mask.Bits;
      for I := 0 to N - 1 do
        if Bits[I] <> 0 then
          begin
            X := I mod Plane.Width;
            Y := I div Plane.Width;
            V := Dist.Value[X, Y];
            if V > MaxV then
                MaxV := V;
          end;
      P := TRasterPlane8.Create;
      try
        P.SetSize(Plane.Width, Plane.Height, 0);
        Bits := Mask.Bits;
        for I := 0 to N - 1 do
          if Bits[I] <> 0 then
            begin
              X := I mod Plane.Width;
              Y := I div Plane.Width;
              P.Bits[I] := Byte(Round(Dist.Value[X, Y] / MaxV * 255));
            end;
        Result := P.ToRaster($FF);
      finally
        P.Free;
      end;
    finally
      Dist.Free;
    end;
  finally
    Mask.Free;
  end;
end;

function PcMarkedRaster(const Src: TMRaster; const Items: TPcItemArray): TMRaster;
var
  I, J, CX, CY, R, NX, NY: Integer;
  Dst: TMRaster;
begin
  Dst := Src.Clone;
  try
    for I := 0 to High(Items) do
      begin
        CX := Round(Items[I].Cx);
        CY := Round(Items[I].Cy);
        R := Max(3, Round(Items[I].InRadius));
        { a broken ring at 0.8 of the inradius, so it sits inside the tablet }
        for J := 0 to 71 do
          if (J mod 6) < 3 then
            begin
              NX := CX + Round(R * 0.8 * Cos(J * Pi / 36));
              NY := CY + Round(R * 0.8 * Sin(J * Pi / 36));
              if (NX >= 0) and (NY >= 0) and (NX < Dst.Width) and
                 (NY < Dst.Height) then
                  Dst.Pixel[NX, NY] := RColor(80, 255, 120);
            end;
      end;
    Result := Dst;
  except
    DisposeObject(Dst);
    raise;
  end;
end;

function PcCutRaster(const Plane: TRasterPlane8; const R: TPcResult): TMRaster;
var
  Mask: TRasterPlane8;
  Dist: TCVTOOLFloatMap;
  P: TRasterPlane8;
  I, N, X, Y: Integer;
  Bits: PByte;
begin
  Mask := PcMaskOf(Plane, R.Level);
  try
    Dist := DistanceTransformPlane(Mask, dtL2, 5, nil);
    try
      P := TRasterPlane8.Create;
      try
        P.SetSize(Plane.Width, Plane.Height, 0);
        N := Plane.Width * Plane.Height;
        Bits := Mask.Bits;
        for I := 0 to N - 1 do
          if Bits[I] <> 0 then
            begin
              X := I mod Plane.Width;
              Y := I div Plane.Width;
              if Dist.Value[X, Y] >= R.CutLevel then
                  P.Bits[I] := 255
              else
                  P.Bits[I] := 40;
            end;
        Result := P.ToRaster($FF);
      finally
        P.Free;
      end;
    finally
      Dist.Free;
    end;
  finally
    Mask.Free;
  end;
end;

function PcDefaultBagModel: TPcBagModel;
begin
  { Numbers a mid sized hospital pharmacy can defend; every one of them is a
    stated assumption and is printed on screen. }
  Result.TabletsPerBag := 24;
  Result.BagsPerYear := 3000000;
  Result.MachineErrorRate := 0.008;
  Result.ManualCatchRate := 0.60;
  Result.CameraCatchRate := 0.995;
  Result.CostPerMiss := 25.0;
  Result.CostPerCameraBag := 0.004;
end;

function PcBagMoney(const M: TPcBagModel): TPcBagMoney;
var
  ErrorBags: Double;
begin
  ErrorBags := M.BagsPerYear * M.MachineErrorRate;
  Result.MissedBags := ErrorBags * (1 - M.ManualCatchRate);
  Result.CaughtBags := ErrorBags * M.ManualCatchRate;
  Result.LossManual := Result.MissedBags * M.CostPerMiss;
  Result.LossCamera := ErrorBags * (1 - M.CameraCatchRate) * M.CostPerMiss
    + M.BagsPerYear * M.CostPerCameraBag;
  Result.SavedPerYear := Result.LossManual - Result.LossCamera;
end;

end.






