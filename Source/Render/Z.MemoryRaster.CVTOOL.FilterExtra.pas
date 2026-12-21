{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : separable filtering, squared box filter, Gabor.      * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/filterengine.hpp (sepFilter2D),        * }
{ * modules/imgproc/src/box_filter.dispatch.cpp (sqrBoxFilter), and             * }
{ * modules/imgproc/src/gabor.cpp (getGaborKernel).                              * }
{ *                                                                              * }
{ * Covered API                                                                  * }
{ *   - sepFilter2D with independent row and column kernels.                     * }
{ *   - sqrBoxFilter, the mean of squared pixels over a box window.              * }
{ *   - getGaborKernel plus a direct Gabor filter wrapper.                      * }
{ *                                                                              * }
{ * Deliberate boundaries                                                       * }
{ *   - sepFilter2D works on 8-bit planes and keeps a Double intermediate.      * }
{ *   - sqrBoxFilter returns a TCVTOOLFloatMap, matching OpenCV's float output. * }
{ *   - Gabor uses the real kernel only; no imaginary pair or frequency          * }
{ *     response object. Kernel normalization is explicit in NormalizeKernel.   * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.FilterExtra;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Filter2D;

{ RowKernel is applied horizontally, ColKernel vertically. Anchors are the
  integer centres. Delta is added before saturation. }
procedure SepFilter2DPlaneTo(const Src, Dst: TRasterPlane8;
  const RowKernel, ColKernel: array of Double;
  const Border: TCVTOOLBorderMode = bmReflect101;
  const BorderValue: Byte = 0; const Delta: Double = 0);
function SepFilter2DPlane(const Src: TRasterPlane8;
  const RowKernel, ColKernel: array of Double;
  const Border: TCVTOOLBorderMode = bmReflect101;
  const BorderValue: Byte = 0; const Delta: Double = 0): TRasterPlane8;

{ Mean of squared source pixels over a KSize x KSize window. KSize is forced
  odd and at least one. }
procedure SqrBoxFilterPlaneTo(const Src: TRasterPlane8;
  const Dst: TCVTOOLFloatMap; const KSize: Integer);
function SqrBoxFilterPlane(const Src: TRasterPlane8;
  const KSize: Integer): TCVTOOLFloatMap;

function GetGaborKernel(const KSize: Integer; const Sigma, Theta, Lambda,
  Gamma, Psi: Double): TCVTOOLFilter2DKernel;
function GaborFilterPlane(const Src: TRasterPlane8;
  const KSize: Integer; const Sigma, Theta, Lambda, Gamma, Psi: Double;
  const Border: TCVTOOLBorderMode = bmReflect101): TRasterPlane8;

implementation

function OddAtLeastOne(const V: Integer): Integer; inline;
begin
  Result := V;
  if Result < 1 then
      Result := 1;
  if (Result and 1) = 0 then
      Inc(Result);
end;

procedure SepFilter2DPlaneTo(const Src, Dst: TRasterPlane8;
  const RowKernel, ColKernel: array of Double;
  const Border: TCVTOOLBorderMode; const BorderValue: Byte; const Delta: Double);
var
  X, Y, K, NX, NY, RowN, ColN, RowAnchor, ColAnchor: Integer;
  Temp: TCVTOOLFloatMap;
  Sum: Double;
begin
  if Src = nil then
      raise EArgumentException.Create('sepFilter2D: source is nil');
  RowN := Length(RowKernel);
  ColN := Length(ColKernel);
  if (RowN <= 0) or (ColN <= 0) then
      raise EArgumentException.Create('sepFilter2D: kernels must not be empty');
  if ((RowN and 1) = 0) or ((ColN and 1) = 0) then
      raise EArgumentException.Create('sepFilter2D: kernel sizes must be odd');

  RowAnchor := RowN div 2;
  ColAnchor := ColN div 2;
  Temp := TCVTOOLFloatMap.Create;
  try
    Temp.SetSize(Src.Width, Src.Height, 0);
    for Y := 0 to Src.Height - 1 do
      for X := 0 to Src.Width - 1 do
        begin
          Sum := 0;
          for K := 0 to RowN - 1 do
            begin
              NX := X + K - RowAnchor;
              Sum := Sum + RowKernel[K] * CVTOOLBorderTap(Src, NX, Y,
                Border, BorderValue);
            end;
          Temp.Value[X, Y] := Sum;
        end;

    Dst.SetSize(Src.Width, Src.Height, 0);
    for Y := 0 to Src.Height - 1 do
      for X := 0 to Src.Width - 1 do
        begin
          Sum := 0;
          for K := 0 to ColN - 1 do
            begin
              NY := Y + K - ColAnchor;
              NY := CVTOOLBorderIndex(NY, Src.Height, Border);
              if (NY >= 0) and (NY < Src.Height) then
                  Sum := Sum + ColKernel[K] * Temp.Value[X, NY]
              else
                  Sum := Sum + ColKernel[K] * BorderValue;
            end;
          Sum := Sum + Delta;
          if Sum < 0 then Sum := 0;
          if Sum > 255 then Sum := 255;
          Dst.Pixel[X, Y] := Byte(Round(Sum));
        end;
  finally
    DisposeObject(Temp);
  end;
end;

function SepFilter2DPlane(const Src: TRasterPlane8;
  const RowKernel, ColKernel: array of Double;
  const Border: TCVTOOLBorderMode; const BorderValue: Byte;
  const Delta: Double): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    SepFilter2DPlaneTo(Src, Result, RowKernel, ColKernel, Border,
      BorderValue, Delta);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure SqrBoxFilterPlaneTo(const Src: TRasterPlane8;
  const Dst: TCVTOOLFloatMap; const KSize: Integer);
var
  II: TCVTOOLIntegralImage;
  X, Y, R, Area: Integer;
  Sum: Int64;
begin
  if (Src = nil) or (Dst = nil) then
      raise EArgumentException.Create('sqrBoxFilter: source or destination is nil');
  R := OddAtLeastOne(KSize) div 2;
  II := TCVTOOLIntegralImage.Create;
  try
    II.Build(Src, True);
    Dst.SetSize(Src.Width, Src.Height, 0);
    for Y := 0 to Src.Height - 1 do
      for X := 0 to Src.Width - 1 do
        begin
          Sum := II.BoxSqSum(Max(0, X - R), Max(0, Y - R),
            Min(Src.Width - 1, X + R), Min(Src.Height - 1, Y + R));
          Area := (Min(Src.Width - 1, X + R) - Max(0, X - R) + 1)
            * (Min(Src.Height - 1, Y + R) - Max(0, Y - R) + 1);
          if Area > 0 then
              Dst.Value[X, Y] := Sum / Area
          else
              Dst.Value[X, Y] := 0;
        end;
  finally
    DisposeObject(II);
  end;
end;

function SqrBoxFilterPlane(const Src: TRasterPlane8;
  const KSize: Integer): TCVTOOLFloatMap;
begin
  Result := TCVTOOLFloatMap.Create;
  try
    SqrBoxFilterPlaneTo(Src, Result, KSize);
  except
    DisposeObject(Result);
    raise;
  end;
end;

function GetGaborKernel(const KSize: Integer; const Sigma, Theta, Lambda,
  Gamma, Psi: Double): TCVTOOLFilter2DKernel;
var
  N, X, Y, CX, CY: Integer;
  Xr, Yr, S, C, KernelSum: Double;
  Values: array of Double;
begin
  N := OddAtLeastOne(KSize);
  if (Sigma <= 0) or (Lambda <= 0) or (Gamma <= 0) then
      raise EArgumentException.Create('getGaborKernel: bad sigma/lambda/gamma');
  SetLength(Values, N * N);
  CX := N div 2;
  CY := N div 2;
  C := Cos(Theta);
  S := Sin(Theta);
  KernelSum := 0;
  for Y := 0 to N - 1 do
    for X := 0 to N - 1 do
      begin
        Xr := (X - CX) * C + (Y - CY) * S;
        Yr := -(X - CX) * S + (Y - CY) * C;
        Values[Y * N + X] := Exp(-(Xr * Xr + Gamma * Gamma * Yr * Yr)
          / (2 * Sigma * Sigma)) * Cos(2 * Pi * Xr / Lambda + Psi);
        KernelSum := KernelSum + Values[Y * N + X];
      end;
  if Abs(KernelSum) > 1e-12 then
    for Y := 0 to N * N - 1 do
        Values[Y] := Values[Y] / KernelSum;
  Result := CVTOOLMakeFilter2DKernel(N, N, Values);
end;

function GaborFilterPlane(const Src: TRasterPlane8;
  const KSize: Integer; const Sigma, Theta, Lambda, Gamma, Psi: Double;
  const Border: TCVTOOLBorderMode): TRasterPlane8;
var
  Kernel: TCVTOOLFilter2DKernel;
begin
  Kernel := GetGaborKernel(KSize, Sigma, Theta, Lambda, Gamma, Psi);
  Result := Filter2DPlane(Src, Kernel, Border, 0, 0);
end;

end.
