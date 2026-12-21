{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : 8-bit plane statistics and norms.                    * }
{ *                                                                              * }
{ * Source of truth: modules/core/src/stat.dispatch.cpp and                      * }
{ * modules/core/src/norm.dispatch.cpp, the 8-bit paths behind cv::minMaxLoc,    * }
{ * cv::meanStdDev, cv::countNonZero and cv::norm.                               * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ * - minMaxLoc scans in raster order and keeps the first occurrence of both     * }
{ *   the minimum and the maximum. A nil or empty plane reports Valid = False.   * }
{ * - meanStdDev uses the population divisor N, exactly as upstream. An empty    * }
{ *   plane reports 0, 0 and count 0.                                            * }
{ * - countNonZero counts every non zero byte.                                   * }
{ * - norm treats the plane as a vector: L1 is the sum of absolute values, L2    * }
{ *   is the Euclidean length and INF is the largest absolute value.             * }
{ * - normDiff uses the difference of two planes with the same dimensions; a     * }
{ *   size mismatch raises EArgumentException.                                   * }
{ *                                                                              * }
{ * Deliberate deviations                                                        * }
{ * - Only one-channel 8-bit planes are covered. Multi-channel masks, CV_16S     * }
{ *   and floating point norms are outside this unit.                            * }
{ * - Sum is an Int64 byte sum; it is exposed because it is useful to callers    * }
{ *   and cannot overflow for any realistic raster.                              * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Stats;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base;

type
  { Result of MinMaxLocPlane. Position fields are -1 when Valid is False. }
  TCVTOOLMinMaxLoc = record
    Valid: Boolean;
    MinValue: Byte;
    MaxValue: Byte;
    MinX: Integer;
    MinY: Integer;
    MaxX: Integer;
    MaxY: Integer;
  end;

  { L1, L2 and infinity vector norms. }
  TCVTOOLNormType = (ntL1, ntL2, ntInf);

{ Finds the first minimum and first maximum in raster order. }
function MinMaxLocPlane(const Src: TRasterPlane8;
  out Loc: TCVTOOLMinMaxLoc): Boolean;

{ Population mean and standard deviation. Returns the number of samples. }
function MeanStdDevPlane(const Src: TRasterPlane8;
  out Mean, StdDev: Double): Int64;

function CountNonZeroPlane(const Src: TRasterPlane8): Int64;

function SumPlane(const Src: TRasterPlane8): Int64;

function NormPlane(const Src: TRasterPlane8;
  const NormType: TCVTOOLNormType): Double;

{ Norm of A - B, with both planes required to have the same dimensions. }
function NormDiffPlane(const A, B: TRasterPlane8;
  const NormType: TCVTOOLNormType): Double;

implementation

function IsEmptyPlane(const P: TRasterPlane8): Boolean; inline;
begin
  Result := (P = nil) or (P.Width <= 0) or (P.Height <= 0);
end;

function MinMaxLocPlane(const Src: TRasterPlane8;
  out Loc: TCVTOOLMinMaxLoc): Boolean;
var
  X, Y, V: Integer;
  First: Boolean;
begin
  FillChar(Loc, SizeOf(Loc), 0);
  Loc.MinX := -1;
  Loc.MinY := -1;
  Loc.MaxX := -1;
  Loc.MaxY := -1;
  if IsEmptyPlane(Src) then
      Exit(False);

  First := True;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        V := Src.Pixel[X, Y];
        if First then
          begin
            Loc.MinValue := V;
            Loc.MaxValue := V;
            Loc.MinX := X;
            Loc.MinY := Y;
            Loc.MaxX := X;
            Loc.MaxY := Y;
            First := False;
          end
        else
          begin
            if V < Loc.MinValue then
              begin
                Loc.MinValue := V;
                Loc.MinX := X;
                Loc.MinY := Y;
              end;
            if V > Loc.MaxValue then
              begin
                Loc.MaxValue := V;
                Loc.MaxX := X;
                Loc.MaxY := Y;
              end;
          end;
      end;

  Loc.Valid := True;
  Result := True;
end;

function MeanStdDevPlane(const Src: TRasterPlane8;
  out Mean, StdDev: Double): Int64;
var
  X, Y, V: Integer;
  SumV, SumSq: Int64;
begin
  Mean := 0.0;
  StdDev := 0.0;
  if IsEmptyPlane(Src) then
      Exit(0);

  SumV := 0;
  SumSq := 0;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        V := Src.Pixel[X, Y];
        Inc(SumV, V);
        Inc(SumSq, Int64(V) * V);
      end;

  Result := Int64(Src.Width) * Src.Height;
  Mean := SumV / Result;
  StdDev := Sqrt(Max(0.0, SumSq / Result - Mean * Mean));
end;

function CountNonZeroPlane(const Src: TRasterPlane8): Int64;
var
  X, Y: Integer;
begin
  Result := 0;
  if IsEmptyPlane(Src) then
      Exit;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      if Src.Pixel[X, Y] <> 0 then
          Inc(Result);
end;

function SumPlane(const Src: TRasterPlane8): Int64;
var
  X, Y: Integer;
begin
  Result := 0;
  if IsEmptyPlane(Src) then
      Exit;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        Inc(Result, Src.Pixel[X, Y]);
end;

function NormPlane(const Src: TRasterPlane8;
  const NormType: TCVTOOLNormType): Double;
var
  X, Y, V: Integer;
  S1: Int64;
  S2: Double;
begin
  if IsEmptyPlane(Src) then
      Exit(0.0);

  case NormType of
    ntL1:
      begin
        S1 := 0;
        for Y := 0 to Src.Height - 1 do
          for X := 0 to Src.Width - 1 do
              Inc(S1, Abs(Src.Pixel[X, Y]));
        Result := S1;
      end;
    ntL2:
      begin
        S2 := 0.0;
        for Y := 0 to Src.Height - 1 do
          for X := 0 to Src.Width - 1 do
            begin
              V := Src.Pixel[X, Y];
              S2 := S2 + V * 1.0 * V;
            end;
        Result := Sqrt(S2);
      end;
    ntInf:
      begin
        V := 0;
        for Y := 0 to Src.Height - 1 do
          for X := 0 to Src.Width - 1 do
              if Src.Pixel[X, Y] > V then
                  V := Src.Pixel[X, Y];
        Result := V;
      end;
  else
    Result := 0.0;
  end;
end;

function NormDiffPlane(const A, B: TRasterPlane8;
  const NormType: TCVTOOLNormType): Double;
var
  X, Y, D: Integer;
  S1: Int64;
  S2: Double;
begin
  if (A = nil) or (B = nil) then
    begin
      if (A = nil) and (B = nil) then
          Exit(0.0);
      raise EArgumentException.Create('CVTOOL Stats: one norm operand is nil');
    end;
  if (A.Width <> B.Width) or (A.Height <> B.Height) then
      raise EArgumentException.CreateFmt(
        'CVTOOL Stats: normDiff size mismatch %dx%d vs %dx%d',
        [A.Width, A.Height, B.Width, B.Height]);
  if (A.Width <= 0) or (A.Height <= 0) then
      Exit(0.0);

  Result := 0.0;
  case NormType of
    ntL1:
      begin
        S1 := 0;
        for Y := 0 to A.Height - 1 do
          for X := 0 to A.Width - 1 do
              Inc(S1, Abs(Integer(A.Pixel[X, Y]) - Integer(B.Pixel[X, Y])));
        Result := S1;
      end;
    ntL2:
      begin
        S2 := 0.0;
        for Y := 0 to A.Height - 1 do
          for X := 0 to A.Width - 1 do
            begin
              D := Integer(A.Pixel[X, Y]) - Integer(B.Pixel[X, Y]);
              S2 := S2 + D * 1.0 * D;
            end;
        Result := Sqrt(S2);
      end;
    ntInf:
      begin
        D := 0;
        for Y := 0 to A.Height - 1 do
          for X := 0 to A.Width - 1 do
            begin
              D := Abs(Integer(A.Pixel[X, Y]) - Integer(B.Pixel[X, Y]));
              if D > Result then
                  Result := D;
            end;
      end;
  else
    Result := 0.0;
  end;
end;

end.
