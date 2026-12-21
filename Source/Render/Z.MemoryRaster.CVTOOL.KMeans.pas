{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : deterministic one dimensional k-means for 8-bit.     * }
{ *                                                                              * }
{ * The clustering objective and Lloyd update are those of cv::kmeans: nearest   * }
{ * centre assignment followed by a mean recomputation. The 256 bin histogram    * }
{ * is the sample set, so every iteration is integer counted and deterministic.  * }
{ *                                                                              * }
{ * Deliberate deviations                                                        * }
{ * - Initialisation is farthest-first from the minimum value, not upstream's    * }
{ *   RNG driven kmeans++ pick. This makes the result reproducible across FPC    * }
{ *   and Delphi without a shared RNG stream.                                    * }
{ * - K may not exceed the number of distinct byte values; upstream would leave  * }
{ *   empty clusters and depend on its RNG.                                      * }
{ * - The output is a grey plane; raster wrappers write an opaque 255 alpha.     * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.KMeans;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base;

type
  TCVTOOLKMeansCenters = array of Double;
  TCVTOOLKMeansCounts = array of Int64;

  TCVTOOLKMeansModel = record
    K: Integer;
    Centers: TCVTOOLKMeansCenters;
    Counts: TCVTOOLKMeansCounts;
    Iterations: Integer;
    { Mean squared distance to the assigned centre, not the raw sum. }
    Inertia: Double;
  end;

procedure KMeans1D(const Src: TRasterPlane8; const K, MaxIterations: Integer;
  out Model: TCVTOOLKMeansModel; const Epsilon: Double = 0.0);

procedure KMeansQuantizePlaneTo(const Src, Dst: TRasterPlane8;
  const K, MaxIterations: Integer; out Model: TCVTOOLKMeansModel;
  const Epsilon: Double = 0.0);

function KMeansQuantizePlane(const Src: TRasterPlane8;
  const K, MaxIterations: Integer; out Model: TCVTOOLKMeansModel;
  const Epsilon: Double = 0.0): TRasterPlane8;

procedure KMeansQuantizeRasterTo(const Src, Dst: TMRaster;
  const K, MaxIterations: Integer; out Model: TCVTOOLKMeansModel;
  const Epsilon: Double = 0.0;
  const GrayMode: TCVTOOLGrayMode = gmAverage);

function KMeansQuantizeRaster(const Src: TMRaster;
  const K, MaxIterations: Integer; out Model: TCVTOOLKMeansModel;
  const Epsilon: Double = 0.0;
  const GrayMode: TCVTOOLGrayMode = gmAverage): TMRaster;

implementation

function NearestCenter(const V: Double;
  const Centers: TCVTOOLKMeansCenters): Integer;
var
  I: Integer;
  D, Best: Double;
begin
  Result := 0;
  Best := Abs(V - Centers[0]);
  for I := 1 to High(Centers) do
    begin
      D := Abs(V - Centers[I]);
      if D < Best then
        begin
          Best := D;
          Result := I;
        end;
    end;
end;

function MinDistanceToCenters(const V: Double;
  const Centers: TCVTOOLKMeansCenters; const Count: Integer): Double;
var
  I: Integer;
  D: Double;
begin
  Result := Abs(V - Centers[0]);
  for I := 1 to Count - 1 do
    begin
      D := Abs(V - Centers[I]);
      if D < Result then
          Result := D;
    end;
end;

function RoundHalfEvenD(const V: Double): Integer;
var
  I: Integer;
  F: Double;
begin
  I := Trunc(V);
  F := V - I;
  if F > 0.5 then
      Inc(I)
  else if (F = 0.5) and Odd(I) then
      Inc(I);
  Result := I;
end;

function ByteFromCenter(const V: Double): Byte;
var
  I: Integer;
begin
  I := RoundHalfEvenD(V);
  if I < 0 then
      I := 0
  else if I > 255 then
      I := 255;
  Result := Byte(I);
end;

procedure KMeans1D(const Src: TRasterPlane8; const K, MaxIterations: Integer;
  out Model: TCVTOOLKMeansModel; const Epsilon: Double);
var
  Hist: array [0 .. 255] of Int64;
  X, Y, I, C, Idx, Distinct, Iter: Integer;
  V, BestV, Move, MaxMove: Double;
  Sums: array of Int64;
  Counts: array of Int64;
  Nearest: Integer;
  Total: Int64;
begin
  Model.K := 0;
  SetLength(Model.Centers, 0);
  SetLength(Model.Counts, 0);
  Model.Iterations := 0;
  Model.Inertia := 0.0;

  if (Src = nil) or Src.IsEmpty then
      Exit;
  if K < 1 then
      raise EArgumentException.CreateFmt('CVTOOL kmeans: K must be >= 1, got %d', [K]);
  if MaxIterations < 1 then
      raise EArgumentException.CreateFmt(
        'CVTOOL kmeans: MaxIterations must be >= 1, got %d', [MaxIterations]);
  if Epsilon < 0.0 then
      raise EArgumentException.Create('CVTOOL kmeans: Epsilon must be >= 0');

  for I := 0 to 255 do
      Hist[I] := 0;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        Inc(Hist[Src.Pixel[X, Y]]);

  Distinct := 0;
  BestV := 0.0;
  for I := 0 to 255 do
    if Hist[I] > 0 then
      begin
        Inc(Distinct);
        if Distinct = 1 then
            BestV := I;
      end;
  if K > Distinct then
      raise EArgumentException.CreateFmt(
        'CVTOOL kmeans: K %d exceeds %d distinct values', [K, Distinct]);

  SetLength(Model.Centers, K);
  Model.Centers[0] := BestV;
  for C := 1 to K - 1 do
    begin
      BestV := 0.0;
      V := -1.0;
      for I := 0 to 255 do
        if Hist[I] > 0 then
          begin
            BestV := MinDistanceToCenters(I, Model.Centers, C);
            if BestV > V then
              begin
                V := BestV;
                Model.Centers[C] := I;
              end;
          end;
    end;

  SetLength(Sums, K);
  SetLength(Counts, K);
  for C := 0 to K - 1 do
    begin
      Sums[C] := 0;
      Counts[C] := 0;
    end;

  for Iter := 1 to MaxIterations do
    begin
      for C := 0 to K - 1 do
        begin
          Sums[C] := 0;
          Counts[C] := 0;
        end;

      for I := 0 to 255 do
        if Hist[I] > 0 then
          begin
            Idx := NearestCenter(I, Model.Centers);
            Inc(Sums[Idx], Int64(I) * Hist[I]);
            Inc(Counts[Idx], Hist[I]);
          end;

      MaxMove := 0.0;
      for C := 0 to K - 1 do
        begin
          if Counts[C] > 0 then
              V := Sums[C] / Counts[C]
          else
              V := Model.Centers[C];
          Move := Abs(V - Model.Centers[C]);
          if Move > MaxMove then
              MaxMove := Move;
          Model.Centers[C] := V;
        end;

      Model.Iterations := Iter;
      if MaxMove <= Epsilon then
          Break;
    end;

  Total := 0;
  for I := 0 to 255 do
    if Hist[I] > 0 then
      begin
        Inc(Total, Hist[I]);
        Idx := NearestCenter(I, Model.Centers);
        Model.Inertia := Model.Inertia + Hist[I] * Sqr(I - Model.Centers[Idx]);
      end;

  SetLength(Model.Counts, K);
  for C := 0 to K - 1 do
      Model.Counts[C] := 0;
  for I := 0 to 255 do
    if Hist[I] > 0 then
      begin
        Nearest := NearestCenter(I, Model.Centers);
        Inc(Model.Counts[Nearest], Hist[I]);
      end;

  Model.K := K;
  Model.Inertia := Model.Inertia / Total;
end;

procedure KMeansQuantizePlaneTo(const Src, Dst: TRasterPlane8;
  const K, MaxIterations: Integer; out Model: TCVTOOLKMeansModel;
  const Epsilon: Double);
var
  X, Y, Idx: Integer;
begin
  if Dst = nil then
      Exit;
  if (Src = nil) or Src.IsEmpty then
    begin
      Dst.SetSize(0, 0, 0);
      Model.K := 0;
      SetLength(Model.Centers, 0);
      SetLength(Model.Counts, 0);
      Model.Iterations := 0;
      Model.Inertia := 0.0;
      Exit;
    end;

  KMeans1D(Src, K, MaxIterations, Model, Epsilon);
  if Dst <> Src then
      Dst.SetSize(Src.Width, Src.Height, 0);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        Idx := NearestCenter(Src.Pixel[X, Y], Model.Centers);
        Dst.Pixel[X, Y] := ByteFromCenter(Model.Centers[Idx]);
      end;
end;

function KMeansQuantizePlane(const Src: TRasterPlane8;
  const K, MaxIterations: Integer; out Model: TCVTOOLKMeansModel;
  const Epsilon: Double): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    KMeansQuantizePlaneTo(Src, Result, K, MaxIterations, Model, Epsilon);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure KMeansQuantizeRasterTo(const Src, Dst: TMRaster;
  const K, MaxIterations: Integer; out Model: TCVTOOLKMeansModel;
  const Epsilon: Double; const GrayMode: TCVTOOLGrayMode);
var
  Plane, Quant: TRasterPlane8;
begin
  if Dst = nil then
      Exit;
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Dst.SetSize(0, 0, 0);
      Model.K := 0;
      SetLength(Model.Centers, 0);
      SetLength(Model.Counts, 0);
      Model.Iterations := 0;
      Model.Inertia := 0.0;
      Exit;
    end;

  Plane := TRasterPlane8.Create;
  Quant := TRasterPlane8.Create;
  try
    Plane.BuildFromRaster(Src, GrayMode);
    KMeansQuantizePlaneTo(Plane, Quant, K, MaxIterations, Model, Epsilon);
    Quant.DrawToRaster(Dst, 255);
  finally
    DisposeObject(Plane);
    DisposeObject(Quant);
  end;
end;

function KMeansQuantizeRaster(const Src: TMRaster;
  const K, MaxIterations: Integer; out Model: TCVTOOLKMeansModel;
  const Epsilon: Double; const GrayMode: TCVTOOLGrayMode): TMRaster;
begin
  Result := TMRaster.Create;
  try
    KMeansQuantizeRasterTo(Src, Result, K, MaxIterations, Model, Epsilon, GrayMode);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
