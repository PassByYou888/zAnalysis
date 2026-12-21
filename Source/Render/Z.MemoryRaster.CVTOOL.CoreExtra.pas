{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : core arithmetic and reduction extras.               * }
{ *                                                                              * }
{ * Source of truth: modules/core/src/convert_scale.cpp, stat.cpp,              * }
{ * modules/imgproc/src/histogram.cpp (EMD), and the OpenCV sort/reduce family. * }
{ *                                                                              * }
{ * Covered API                                                                  * }
{ *   - convertScaleAbs: |src * alpha + beta| saturated to 8-bit.               * }
{ *   - accumulate, accumulateSquare, accumulateWeighted into a float map.      * }
{ *   - reduce with SUM / AVG / MAX / MIN along rows or columns.                * }
{ *   - sort ascending or descending by byte value.                             * }
{ *   - EMD for one-dimensional 256-bin histograms (normalized CDF L1).         * }
{ *                                                                              * }
{ * Deliberate boundaries                                                       * }
{ *   - Float maps are Single, matching TCVTOOLFloatMap. Accumulation is         * }
{ *     single precision; a long sequence can differ from OpenCV's double path. * }
{ *   - No mask argument on the accumulate wrappers. The project uses full-frame* }
{ *     accumulation only.                                                      * }
{ *   - sort returns byte values, not indices; sortIdx is not exposed.          * }
{ *   - EMD is the 1-D histogram special case, not the general signature/flow   * }
{ *     implementation. Identical normalized histograms return exactly zero.    * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.CoreExtra;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Histogram;

type
  TCVTOOLReduceOp = (rdoSum, rdoAvg, rdoMax, rdoMin);
  TCVTOOLSortOrder = (sdoAscending, sdoDescending);

{ |Src * Alpha + Beta|, rounded half away from zero and saturated to 0..255. }
procedure ConvertScaleAbsPlaneTo(const Src, Dst: TRasterPlane8;
  const Alpha: Double = 1; const Beta: Double = 0);
function ConvertScaleAbsPlane(const Src: TRasterPlane8;
  const Alpha: Double = 1; const Beta: Double = 0): TRasterPlane8;

{ Dst += Src. Dst is resized to Src and cleared when it was empty. }
procedure AccumulatePlaneTo(const Src: TRasterPlane8; const Dst: TCVTOOLFloatMap);
procedure AccumulateSquarePlaneTo(const Src: TRasterPlane8;
  const Dst: TCVTOOLFloatMap);
procedure AccumulateWeightedPlaneTo(const Src: TRasterPlane8;
  const Dst: TCVTOOLFloatMap; const Alpha: Double);

{ Dim = 0 reduces over rows and leaves one row of column results; Dim = 1
  reduces over columns and leaves one column of row results. }
procedure ReducePlaneTo(const Src: TRasterPlane8; const Dim: Integer;
  const Op: TCVTOOLReduceOp; const Dst: TCVTOOLFloatMap);
function ReducePlane(const Src: TRasterPlane8; const Dim: Integer;
  const Op: TCVTOOLReduceOp): TCVTOOLFloatMap;

procedure SortPlaneTo(const Src, Dst: TRasterPlane8; const Order: TCVTOOLSortOrder);
function SortPlane(const Src: TRasterPlane8;
  const Order: TCVTOOLSortOrder): TRasterPlane8;

{ Normalized one-dimensional earth mover distance. Both histograms are scaled
  by their own totals; the result is sum(abs(cdfA - cdfB)) in 0..255. }
function HistogramEMD(const A, B: TCVTOOLHistogram): Double;

implementation

function RoundHalfAway(const V: Double): Int64; inline;
begin
  if V >= 0 then
      Result := Trunc(V + 0.5)
  else
      Result := Trunc(V - 0.5);
end;

procedure ConvertScaleAbsPlaneTo(const Src, Dst: TRasterPlane8;
  const Alpha, Beta: Double);
var
  X, Y: Integer;
  V: Double;
  I: Int64;
begin
  if Src = nil then
      raise EArgumentException.Create('ConvertScaleAbs: source is nil');
  Dst.SetSize(Src.Width, Src.Height, 0);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        V := Src.Pixel[X, Y] * Alpha + Beta;
        if V < 0 then
            V := -V;
        I := RoundHalfAway(V);
        if I > 255 then
            I := 255;
        Dst.Pixel[X, Y] := Byte(I);
      end;
end;

function ConvertScaleAbsPlane(const Src: TRasterPlane8;
  const Alpha, Beta: Double): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    ConvertScaleAbsPlaneTo(Src, Result, Alpha, Beta);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure EnsureAccumulator(const Src: TRasterPlane8;
  const Dst: TCVTOOLFloatMap; const ClearFirst: Boolean);
begin
  if (Src = nil) or (Dst = nil) then
      raise EArgumentException.Create('accumulate: source or destination is nil');
  if (Dst.Width <> Src.Width) or (Dst.Height <> Src.Height) then
      Dst.SetSize(Src.Width, Src.Height, 0)
  else if ClearFirst then
      Dst.Fill(0);
end;

procedure AccumulatePlaneTo(const Src: TRasterPlane8; const Dst: TCVTOOLFloatMap);
var
  X, Y: Integer;
begin
  EnsureAccumulator(Src, Dst, False);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        Dst.Value[X, Y] := Dst.Value[X, Y] + Src.Pixel[X, Y];
end;

procedure AccumulateSquarePlaneTo(const Src: TRasterPlane8;
  const Dst: TCVTOOLFloatMap);
var
  X, Y: Integer;
  V: Single;
begin
  EnsureAccumulator(Src, Dst, False);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        V := Src.Pixel[X, Y];
        Dst.Value[X, Y] := Dst.Value[X, Y] + V * V;
      end;
end;

procedure AccumulateWeightedPlaneTo(const Src: TRasterPlane8;
  const Dst: TCVTOOLFloatMap; const Alpha: Double);
var
  X, Y: Integer;
begin
  EnsureAccumulator(Src, Dst, False);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        Dst.Value[X, Y] := (1 - Alpha) * Dst.Value[X, Y]
          + Alpha * Src.Pixel[X, Y];
end;

procedure ReducePlaneTo(const Src: TRasterPlane8; const Dim: Integer;
  const Op: TCVTOOLReduceOp; const Dst: TCVTOOLFloatMap);
var
  X, Y, N: Integer;
  V, Acc: Double;
begin
  if (Src = nil) or (Dst = nil) then
      raise EArgumentException.Create('reduce: source or destination is nil');
  if (Dim <> 0) and (Dim <> 1) then
      raise EArgumentException.Create('reduce: dim must be 0 or 1');

  if Dim = 0 then
    begin
      Dst.SetSize(Src.Width, 1, 0);
      for X := 0 to Src.Width - 1 do
        begin
          Acc := 0;
          N := Src.Height;
          if N > 0 then
              Acc := Src.Pixel[X, 0];
          for Y := 1 to Src.Height - 1 do
            begin
              V := Src.Pixel[X, Y];
              case Op of
                rdoSum, rdoAvg: Acc := Acc + V;
                rdoMax: if V > Acc then Acc := V;
                rdoMin: if V < Acc then Acc := V;
              end;
            end;
          if (Op = rdoAvg) and (N > 0) then
              Acc := Acc / N;
          Dst.Value[X, 0] := Acc;
        end;
    end
  else
    begin
      Dst.SetSize(1, Src.Height, 0);
      for Y := 0 to Src.Height - 1 do
        begin
          Acc := 0;
          N := Src.Width;
          if N > 0 then
              Acc := Src.Pixel[0, Y];
          for X := 1 to Src.Width - 1 do
            begin
              V := Src.Pixel[X, Y];
              case Op of
                rdoSum, rdoAvg: Acc := Acc + V;
                rdoMax: if V > Acc then Acc := V;
                rdoMin: if V < Acc then Acc := V;
              end;
            end;
          if (Op = rdoAvg) and (N > 0) then
              Acc := Acc / N;
          Dst.Value[0, Y] := Acc;
        end;
    end;
end;

function ReducePlane(const Src: TRasterPlane8; const Dim: Integer;
  const Op: TCVTOOLReduceOp): TCVTOOLFloatMap;
begin
  Result := TCVTOOLFloatMap.Create;
  try
    ReducePlaneTo(Src, Dim, Op, Result);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure SortPlaneTo(const Src, Dst: TRasterPlane8; const Order: TCVTOOLSortOrder);
var
  Hist: array[0..255] of Integer;
  X, Y, V, I, N: Integer;
begin
  if Src = nil then
      raise EArgumentException.Create('sort: source is nil');
  FillChar(Hist, SizeOf(Hist), 0);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        Inc(Hist[Src.Pixel[X, Y]]);
  Dst.SetSize(Src.Width, Src.Height, 0);
  N := 0;
  if Order = sdoAscending then
    begin
      for I := 0 to 255 do
        for V := 1 to Hist[I] do
          begin
            Dst.Pixel[N mod Dst.Width, N div Dst.Width] := Byte(I);
            Inc(N);
          end;
    end
  else
    begin
      for I := 255 downto 0 do
        for V := 1 to Hist[I] do
          begin
            Dst.Pixel[N mod Dst.Width, N div Dst.Width] := Byte(I);
            Inc(N);
          end;
    end;
end;

function SortPlane(const Src: TRasterPlane8;
  const Order: TCVTOOLSortOrder): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    SortPlaneTo(Src, Result, Order);
  except
    DisposeObject(Result);
    raise;
  end;
end;

function HistogramEMD(const A, B: TCVTOOLHistogram): Double;
var
  I: Integer;
  TotalA, TotalB, CdfA, CdfB: Double;
begin
  TotalA := 0;
  TotalB := 0;
  for I := 0 to 255 do
    begin
      TotalA := TotalA + A[I];
      TotalB := TotalB + B[I];
    end;
  if (TotalA <= 0) or (TotalB <= 0) then
    begin
      if (TotalA <= 0) and (TotalB <= 0) then
          Result := 0
      else
          Result := 255;
      Exit;
    end;

  CdfA := 0;
  CdfB := 0;
  Result := 0;
  for I := 0 to 255 do
    begin
      CdfA := CdfA + A[I] / TotalA;
      CdfB := CdfB + B[I] / TotalB;
      Result := Result + Abs(CdfA - CdfB);
    end;
end;

end.
