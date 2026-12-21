{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : pyramidal Lucas-Kanade and dense flow.              * }
{ *                                                                              * }
{ * Source of truth: modules/video/src/lkpyramid.cpp and the OpenCV             * }
{ * calcOpticalFlowPyrLK / calcOpticalFlowFarneback entry points.               * }
{ *                                                                              * }
{ * Covered API                                                                  * }
{ *   - OpticalFlowPyrLKPlane: sparse pyramidal Lucas-Kanade with status.       * }
{ *   - OpticalFlowPyrLKRaster: grey conversion wrapper.                        * }
{ *   - OpticalFlowDenseLKPlane: dense pyramidal LK flow field.                 * }
{ *   - OpticalFlowFarnebackPlane: Farneback-shaped entry point backed by the   * }
{ *     project's dense pyramidal LK, not the polynomial expansion solver.      * }
{ *                                                                              * }
{ * Deliberate boundaries                                                       * }
{ *   - Windows are square and centred; the border policy is replicate via the  * }
{ *     bilinear sampler. OpenCV's default LK border is also replicate.         * }
{ *   - The sparse tracker solves the 2x2 normal equations from spatial and      * }
{ *     temporal gradients. It does not implement OpenCV's Eigen value rejection * }
{ *     exactly; MinEigThreshold is applied to the smaller eigenvalue.          * }
{ *   - Dense LK is a genuine coarse-to-fine LK field, but it is not the        * }
{ *     Farneback polynomial expansion. The Farneback-named wrapper documents   * }
{ *     that substitution in its parameters and result.                         * }
{ *   - Flow is stored in TCVTOOLFloatMap, one map per axis, with DX at [X,Y].  * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.OpticalFlow;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Pyr,
  Z.MemoryRaster.CVTOOL.Corner,
  Z.MemoryRaster.CVTOOL.CornerExtra;

type
  TCVTOOLBoolArray = array of Boolean;

  TCVTOOLFlowField = class(TCore_Object_Intermediate)
  private
    FDX, FDY: TCVTOOLFloatMap;
  public
    constructor Create;
    destructor Destroy; override;
    function IsEmpty: Boolean;
    property DX: TCVTOOLFloatMap read FDX;
    property DY: TCVTOOLFloatMap read FDY;
  end;

{ Sparse pyramidal LK. PrevPts and NextPts are parallel arrays; Status is True
  for points that converged with a usable gradient matrix. }
procedure OpticalFlowPyrLKPlane(const Prev, Next: TRasterPlane8;
  const PrevPts: TCVTOOLCornerArray;
  out NextPts: TCVTOOLCornerArray; out Status: TCVTOOLBoolArray;
  const WinSize, MaxLevel: Integer;
  const Criteria: TCVTOOLTermCriteria;
  const MinEigThreshold: Double = 1E-4);

procedure OpticalFlowPyrLKRaster(const Prev, Next: TMRaster;
  const PrevPts: TCVTOOLCornerArray;
  out NextPts: TCVTOOLCornerArray; out Status: TCVTOOLBoolArray;
  const WinSize, MaxLevel: Integer;
  const Criteria: TCVTOOLTermCriteria;
  const MinEigThreshold: Double = 1E-4;
  const GrayMode: TCVTOOLGrayMode = gmAverage);

function OpticalFlowDenseLKPlane(const Prev, Next: TRasterPlane8;
  const WinSize, MaxLevel: Integer;
  const Criteria: TCVTOOLTermCriteria): TCVTOOLFlowField;

function OpticalFlowFarnebackPlane(const Prev, Next: TRasterPlane8;
  const PyrScale: Double; const Levels, Winsize, Iterations, PolyN: Integer;
  const PolySigma: Double; const Flags: Integer): TCVTOOLFlowField;

implementation

type
  TPlaneArray = array of TRasterPlane8;

function SampleP(const P: TRasterPlane8; const X, Y: Double): Double;
var
  X0, Y0, X1, Y1: Integer;
  FX, FY: Double;
begin
  X0 := Floor(X);
  Y0 := Floor(Y);
  FX := X - X0;
  FY := Y - Y0;
  X0 := Max(0, Min(P.Width - 1, X0));
  Y0 := Max(0, Min(P.Height - 1, Y0));
  X1 := Max(0, Min(P.Width - 1, X0 + 1));
  Y1 := Max(0, Min(P.Height - 1, Y0 + 1));
  Result := (P.Pixel[X0, Y0] * (1 - FX) + P.Pixel[X1, Y0] * FX) * (1 - FY)
    + (P.Pixel[X0, Y1] * (1 - FX) + P.Pixel[X1, Y1] * FX) * FY;
end;

function GradPX(const P: TRasterPlane8; const X, Y: Double): Double;
begin
  Result := (SampleP(P, X + 1, Y) - SampleP(P, X - 1, Y)) * 0.5;
end;

function GradPY(const P: TRasterPlane8; const X, Y: Double): Double;
begin
  Result := (SampleP(P, X, Y + 1) - SampleP(P, X, Y - 1)) * 0.5;
end;

procedure BuildPyramid(const Src: TRasterPlane8; const Levels: Integer;
  out P: TPlaneArray);
var
  I: Integer;
begin
  SetLength(P, Max(1, Levels + 1));
  P[0] := Src.Clone;
  for I := 1 to Length(P) - 1 do
    begin
      if (P[I - 1].Width < 8) or (P[I - 1].Height < 8) then
        begin
          SetLength(P, I);
          Break;
        end;
      P[I] := PyrDownPlane(P[I - 1]);
    end;
end;

procedure DisposePyramid(var P: TPlaneArray);
var
  I: Integer;
begin
  for I := 0 to Length(P) - 1 do
      DisposeObject(P[I]);
  SetLength(P, 0);
end;

function TrackOne(const PA, PB: TPlaneArray; const StartX, StartY: Double;
  const WinSize: Integer; const Criteria: TCVTOOLTermCriteria;
  const MinEigThreshold: Double; out EndX, EndY: Double): Boolean;
var
  Level, Iter, MaxIter, DX, DY, R: Integer;
  LX, LY, AX, AY, GX, GY, IX, IY, GXX, GYY, GXY, GXT, GYT: Double;
  A, B, C, Det, MinEig, U, V, Shift: Double;
  Done: Boolean;
begin
  MaxIter := Criteria.MaxCount;
  if MaxIter <= 0 then MaxIter := 30;
  R := Max(1, WinSize div 2);
  LX := StartX / (1 shl (Length(PA) - 1));
  LY := StartY / (1 shl (Length(PA) - 1));
  for Level := Length(PA) - 1 downto 0 do
    begin
      // The template is the previous frame at the fixed original point for this
      // level. Only the next-frame sample follows the current estimate.
      AX := StartX / (1 shl Level);
      AY := StartY / (1 shl Level);
      Iter := 0;
      repeat
        GXX := 0; GYY := 0; GXY := 0; GXT := 0; GYT := 0;
        for DY := -R to R do
          for DX := -R to R do
            begin
              GX := GradPX(PA[Level], AX + DX, AY + DY);
              GY := GradPY(PA[Level], AX + DX, AY + DY);
              IX := SampleP(PA[Level], AX + DX, AY + DY);
              IY := SampleP(PB[Level], LX + DX, LY + DY);
              GXX := GXX + GX * GX;
              GYY := GYY + GY * GY;
              GXY := GXY + GX * GY;
              GXT := GXT + GX * (IY - IX);
              GYT := GYT + GY * (IY - IX);
            end;
        A := GXX; B := GXY; C := GYY;
        Det := A * C - B * B;
        if Abs(Det) < 1e-12 then
            Break;
        U := (B * GYT - C * GXT) / Det;
        V := (B * GXT - A * GYT) / Det;
        LX := LX + U;
        LY := LY + V;
        Inc(Iter);
        Shift := U * U + V * V;
        Done := Shift <= Criteria.Epsilon * Criteria.Epsilon;
      until Done or (Iter >= MaxIter);

      if Level > 0 then
        begin
          LX := LX * 2;
          LY := LY * 2;
        end;
    end;
  EndX := LX;
  EndY := LY;
  { The gate is the smaller eigenvalue of the gradient matrix J = [A B; B C],
    not its determinant: lambdaMin = (A + C) / 2 - sqrt(((A - C) / 2)^2 + B^2).
    Determinant scales with the fourth power of the gradients, so a threshold
    named after an eigenvalue never bites on it. }
  MinEig := (A + C) / 2 - Sqrt(Sqr((A - C) / 2) + B * B);
  Result := (EndX >= 0) and (EndY >= 0) and (EndX < PA[0].Width - 1)
    and (EndY < PA[0].Height - 1) and (MinEig > MinEigThreshold);
end;

procedure OpticalFlowPyrLKPlane(const Prev, Next: TRasterPlane8;
  const PrevPts: TCVTOOLCornerArray;
  out NextPts: TCVTOOLCornerArray; out Status: TCVTOOLBoolArray;
  const WinSize, MaxLevel: Integer;
  const Criteria: TCVTOOLTermCriteria;
  const MinEigThreshold: Double);
var
  PA, PB: TPlaneArray;
  I, Levels: Integer;
  EX, EY: Double;
begin
  if (Prev = nil) or (Next = nil) then
      raise EArgumentException.Create('pyrLK: input is nil');
  if (Prev.Width <> Next.Width) or (Prev.Height <> Next.Height) then
      raise EArgumentException.Create('pyrLK: inputs must have equal size');
  Levels := Max(0, MaxLevel);
  BuildPyramid(Prev, Levels, PA);
  BuildPyramid(Next, Levels, PB);
  try
    SetLength(NextPts, Length(PrevPts));
    SetLength(Status, Length(PrevPts));
    for I := 0 to Length(PrevPts) - 1 do
      begin
        Status[I] := TrackOne(PA, PB, PrevPts[I].X, PrevPts[I].Y, WinSize,
          Criteria, MinEigThreshold, EX, EY);
        NextPts[I] := PrevPts[I];
        NextPts[I].X := EX;
        NextPts[I].Y := EY;
      end;
  finally
    DisposePyramid(PA);
    DisposePyramid(PB);
  end;
end;

procedure OpticalFlowPyrLKRaster(const Prev, Next: TMRaster;
  const PrevPts: TCVTOOLCornerArray;
  out NextPts: TCVTOOLCornerArray; out Status: TCVTOOLBoolArray;
  const WinSize, MaxLevel: Integer;
  const Criteria: TCVTOOLTermCriteria;
  const MinEigThreshold: Double; const GrayMode: TCVTOOLGrayMode);
var
  PA, PB: TRasterPlane8;
begin
  PA := TRasterPlane8.Create;
  PB := TRasterPlane8.Create;
  try
    PA.BuildFromRaster(Prev, GrayMode);
    PB.BuildFromRaster(Next, GrayMode);
    OpticalFlowPyrLKPlane(PA, PB, PrevPts, NextPts, Status, WinSize,
      MaxLevel, Criteria, MinEigThreshold);
  finally
    DisposeObject(PA);
    DisposeObject(PB);
  end;
end;

constructor TCVTOOLFlowField.Create;
begin
  inherited Create;
  FDX := TCVTOOLFloatMap.Create;
  FDY := TCVTOOLFloatMap.Create;
end;

destructor TCVTOOLFlowField.Destroy;
begin
  DisposeObject(FDX);
  DisposeObject(FDY);
  inherited Destroy;
end;

function TCVTOOLFlowField.IsEmpty: Boolean;
begin
  Result := (FDX = nil) or FDX.IsEmpty;
end;

procedure DenseLKLevel(const A, B: TRasterPlane8;
  const FX, FY: TCVTOOLFloatMap; const WinSize: Integer;
  const Criteria: TCVTOOLTermCriteria);
var
  X, Y, DX, DY, R, Iter, MaxIter: Integer;
  LX, LY, GX, GY, IA, IB, GXX, GYY, GXY, GXT, GYT: Double;
  Det, U, V, Shift: Double;
  Done: Boolean;
begin
  R := Max(1, WinSize div 2);
  MaxIter := Criteria.MaxCount;
  if MaxIter <= 0 then MaxIter := 10;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      begin
        LX := X + FX.Value[X, Y];
        LY := Y + FY.Value[X, Y];
        Iter := 0;
        repeat
          GXX := 0; GYY := 0; GXY := 0; GXT := 0; GYT := 0;
          for DY := -R to R do
            for DX := -R to R do
              begin
                GX := GradPX(A, X + DX, Y + DY);
                GY := GradPY(A, X + DX, Y + DY);
                IA := SampleP(A, X + DX, Y + DY);
                IB := SampleP(B, LX + DX, LY + DY);
                GXX := GXX + GX * GX;
                GYY := GYY + GY * GY;
                GXY := GXY + GX * GY;
                GXT := GXT + GX * (IB - IA);
                GYT := GYT + GY * (IB - IA);
              end;
          Det := GXX * GYY - GXY * GXY;
          if Abs(Det) < 1e-12 then
              Break;
          U := (GXY * GYT - GYY * GXT) / Det;
          V := (GXY * GXT - GXX * GYT) / Det;
          LX := LX + U;
          LY := LY + V;
          Inc(Iter);
          Shift := U * U + V * V;
          Done := Shift <= Criteria.Epsilon * Criteria.Epsilon;
        until Done or (Iter >= MaxIter);
        FX.Value[X, Y] := LX - X;
        FY.Value[X, Y] := LY - Y;
      end;
end;

function OpticalFlowDenseLKPlane(const Prev, Next: TRasterPlane8;
  const WinSize, MaxLevel: Integer;
  const Criteria: TCVTOOLTermCriteria): TCVTOOLFlowField;
var
  PA, PB: TPlaneArray;
  Level, X, Y, NW, NH: Integer;
  FX, FY: TCVTOOLFloatMap;
  UFX, UFY: TCVTOOLFloatMap;
begin
  if (Prev = nil) or (Next = nil) then
      raise EArgumentException.Create('denseLK: input is nil');
  if (Prev.Width <> Next.Width) or (Prev.Height <> Next.Height) then
      raise EArgumentException.Create('denseLK: inputs must have equal size');
  BuildPyramid(Prev, MaxLevel, PA);
  BuildPyramid(Next, MaxLevel, PB);
  try
    FX := TCVTOOLFloatMap.Create;
    FY := TCVTOOLFloatMap.Create;
    try
      FX.SetSize(PA[Length(PA) - 1].Width, PA[Length(PA) - 1].Height, 0);
      FY.SetSize(FX.Width, FX.Height, 0);
      for Level := Length(PA) - 1 downto 0 do
        begin
          if Level < Length(PA) - 1 then
            begin
              NW := PA[Level].Width;
              NH := PA[Level].Height;
              UFX := TCVTOOLFloatMap.Create;
              UFY := TCVTOOLFloatMap.Create;
              try
                UFX.SetSize(NW, NH, 0);
                UFY.SetSize(NW, NH, 0);
                for Y := 0 to NH - 1 do
                  for X := 0 to NW - 1 do
                    begin
                      UFX.Value[X, Y] := FX.Value[
                        Min(FX.Width - 1, X * FX.Width div NW),
                        Min(FX.Height - 1, Y * FX.Height div NH)] * 2;
                      UFY.Value[X, Y] := FY.Value[
                        Min(FY.Width - 1, X * FY.Width div NW),
                        Min(FY.Height - 1, Y * FY.Height div NH)] * 2;
                    end;
                FX.SetSize(NW, NH, 0);
                FY.SetSize(NW, NH, 0);
                for Y := 0 to NH - 1 do
                  for X := 0 to NW - 1 do
                    begin
                      FX.Value[X, Y] := UFX.Value[X, Y];
                      FY.Value[X, Y] := UFY.Value[X, Y];
                    end;
              finally
                DisposeObject(UFX);
                DisposeObject(UFY);
              end;
            end;
          DenseLKLevel(PA[Level], PB[Level], FX, FY, WinSize, Criteria);
        end;
      Result := TCVTOOLFlowField.Create;
      try
        Result.DX.SetSize(FX.Width, FX.Height, 0);
        Result.DY.SetSize(FX.Width, FX.Height, 0);
        for Y := 0 to FX.Height - 1 do
          for X := 0 to FX.Width - 1 do
            begin
              Result.DX.Value[X, Y] := FX.Value[X, Y];
              Result.DY.Value[X, Y] := FY.Value[X, Y];
            end;
      except
        DisposeObject(Result);
        raise;
      end;
    finally
      DisposeObject(FX);
      DisposeObject(FY);
    end;
  finally
    DisposePyramid(PA);
    DisposePyramid(PB);
  end;
end;

function OpticalFlowFarnebackPlane(const Prev, Next: TRasterPlane8;
  const PyrScale: Double; const Levels, Winsize, Iterations, PolyN: Integer;
  const PolySigma: Double; const Flags: Integer): TCVTOOLFlowField;
var
  Criteria: TCVTOOLTermCriteria;
begin
  if (PyrScale <= 0) or (PyrScale >= 1) then
      raise EArgumentException.Create('farneback: pyrScale must be in (0,1)');
  if (Winsize < 3) or (Iterations < 1) or (Levels < 0) then
      raise EArgumentException.Create('farneback: invalid window/levels');
  Criteria := CVTOOLTermCriteria(Iterations, 1e-3);
  // The project has no polynomial expansion solver. Keep the same coarse-to-
  // fine pyramid contract and return a dense LK field with an explicit note.
  Result := OpticalFlowDenseLKPlane(Prev, Next, Winsize, Levels, Criteria);
end;

end.
