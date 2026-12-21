{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : Rodrigues, projectPoints and undistortPoints.       * }
{ *                                                                              * }
{ * Source of truth: modules/calib3d/src/calibration.cpp and                    * }
{ * modules/calib3d/src/calibration_base.cpp (Rodrigues, projectPoints).        * }
{ *                                                                              * }
{ * Covered API                                                                  * }
{ *   - Rodrigues vector <-> 3x3 rotation matrix.                               * }
{ *   - projectPoints with a pinhole camera and Brown-Conrady distortion.        * }
{ *   - undistortPoints by fixed-point inversion of the distortion model.        * }
{ *                                                                              * }
{ * Deliberate boundaries                                                       * }
{ *   - Rotations use TCVTOOLPerspectiveMatrix with the last row (0,0,1).       * }
{ *   - Distortion supports k1,k2,p1,p2,k3,k4,k5,k6. Thin prism and tilted      * }
{ *     sensors are not implemented.                                            * }
{ *   - UndistortPoints returns normalized camera coordinates. Passing a new    * }
{ *     camera matrix P is not exposed; apply P yourself if pixel output is      * }
{ *     needed.                                                                  * }
{ *   - The inverse is fixed-point iteration (default 8), not the exact         * }
{ *     OpenCV Newton loop; residuals below a pixel are typical for normal      * }
{ *     lenses.                                                                 * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Calib3D;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Warp,
  Z.MemoryRaster.CVTOOL.Homography;

type
  TCVTOOLPoint3D = record
    X, Y, Z: Double;
  end;

  TCVTOOLPoint3DArray = array of TCVTOOLPoint3D;

  TCVTOOLDistortion = record
    K1, K2, P1, P2, K3, K4, K5, K6: Double;
  end;

function CVTOOLZeroDistortion: TCVTOOLDistortion;

function RodriguesToMatrix(const Rvec: TCVTOOLPoint3D): TCVTOOLPerspectiveMatrix;
function RodriguesFromMatrix(const M: TCVTOOLPerspectiveMatrix): TCVTOOLPoint3D;

function ProjectPoints(const ObjectPoints: TCVTOOLPoint3DArray;
  const Rvec, Tvec: TCVTOOLPoint3D;
  const CameraMatrix: TCVTOOLPerspectiveMatrix;
  const Dist: TCVTOOLDistortion): TCVTOOLPoint2FArray;

procedure UndistortPoints(const Src: TCVTOOLPoint2FArray;
  out Dst: TCVTOOLPoint2FArray;
  const CameraMatrix: TCVTOOLPerspectiveMatrix;
  const Dist: TCVTOOLDistortion; const Iterations: Integer = 8);

implementation

function CVTOOLZeroDistortion: TCVTOOLDistortion;
begin
  FillChar(Result, SizeOf(Result), 0);
end;

function RodriguesToMatrix(const Rvec: TCVTOOLPoint3D): TCVTOOLPerspectiveMatrix;
var
  Theta, C, S, V, X, Y, Z: Double;
begin
  Theta := Sqrt(Rvec.X * Rvec.X + Rvec.Y * Rvec.Y + Rvec.Z * Rvec.Z);
  Result := CVTOOLIdentityPerspective;
  if Theta < 1e-12 then
      Exit;
  X := Rvec.X / Theta;
  Y := Rvec.Y / Theta;
  Z := Rvec.Z / Theta;
  C := Cos(Theta);
  S := Sin(Theta);
  V := 1 - C;
  Result.M11 := X * X * V + C;
  Result.M12 := X * Y * V - Z * S;
  Result.M13 := X * Z * V + Y * S;
  Result.M21 := Y * X * V + Z * S;
  Result.M22 := Y * Y * V + C;
  Result.M23 := Y * Z * V - X * S;
  Result.M31 := Z * X * V - Y * S;
  Result.M32 := Z * Y * V + X * S;
  Result.M33 := Z * Z * V + C;
end;

function RodriguesFromMatrix(const M: TCVTOOLPerspectiveMatrix): TCVTOOLPoint3D;
var
  Theta, Axis: Double;
begin
  Theta := ArcCos(Max(-1.0, Min(1.0, (M.M11 + M.M22 + M.M33 - 1) / 2)));
  if Theta < 1e-12 then
    begin
      Result.X := 0; Result.Y := 0; Result.Z := 0;
      Exit;
    end;
  if Abs(Pi - Theta) < 1e-6 then
    begin
      // Near pi the skew part vanishes; recover the axis from the diagonal.
      Axis := Sqrt(Max(0.0, (M.M11 + 1) / 2));
      Result.X := Axis;
      Result.Y := Sqrt(Max(0.0, (M.M22 + 1) / 2));
      Result.Z := Sqrt(Max(0.0, (M.M33 + 1) / 2));
      if M.M12 + M.M21 < 0 then Result.Y := -Result.Y;
      if M.M13 + M.M31 < 0 then Result.Z := -Result.Z;
      Result.X := Result.X * Theta;
      Result.Y := Result.Y * Theta;
      Result.Z := Result.Z * Theta;
      Exit;
    end;
  Axis := Theta / (2 * Sin(Theta));
  Result.X := (M.M32 - M.M23) * Axis;
  Result.Y := (M.M13 - M.M31) * Axis;
  Result.Z := (M.M21 - M.M12) * Axis;
end;

function ProjectPoints(const ObjectPoints: TCVTOOLPoint3DArray;
  const Rvec, Tvec: TCVTOOLPoint3D;
  const CameraMatrix: TCVTOOLPerspectiveMatrix;
  const Dist: TCVTOOLDistortion): TCVTOOLPoint2FArray;
var
  R: TCVTOOLPerspectiveMatrix;
  I: Integer;
  X, Y, Z, XC, YC, ZC, NX, NY, R2, R4, R6, Radial, TangX, TangY: Double;
  XD, YD: Double;
begin
  R := RodriguesToMatrix(Rvec);
  SetLength(Result, Length(ObjectPoints));
  for I := 0 to Length(ObjectPoints) - 1 do
    begin
      X := ObjectPoints[I].X;
      Y := ObjectPoints[I].Y;
      Z := ObjectPoints[I].Z;
      XC := R.M11 * X + R.M12 * Y + R.M13 * Z + Tvec.X;
      YC := R.M21 * X + R.M22 * Y + R.M23 * Z + Tvec.Y;
      ZC := R.M31 * X + R.M32 * Y + R.M33 * Z + Tvec.Z;
      if Abs(ZC) < 1e-12 then
        begin
          Result[I].X := 0;
          Result[I].Y := 0;
          Continue;
        end;
      NX := XC / ZC;
      NY := YC / ZC;
      R2 := NX * NX + NY * NY;
      R4 := R2 * R2;
      R6 := R4 * R2;
      Radial := 1 + Dist.K1 * R2 + Dist.K2 * R4 + Dist.K3 * R6;
      Radial := Radial / (1 + Dist.K4 * R2 + Dist.K5 * R4 + Dist.K6 * R6);
      TangX := 2 * Dist.P1 * NX * NY + Dist.P2 * (R2 + 2 * NX * NX);
      TangY := Dist.P1 * (R2 + 2 * NY * NY) + 2 * Dist.P2 * NX * NY;
      XD := NX * Radial + TangX;
      YD := NY * Radial + TangY;
      Result[I].X := CameraMatrix.M11 * XD + CameraMatrix.M12 * YD
        + CameraMatrix.M13;
      Result[I].Y := CameraMatrix.M21 * XD + CameraMatrix.M22 * YD
        + CameraMatrix.M23;
    end;
end;

procedure UndistortPoints(const Src: TCVTOOLPoint2FArray;
  out Dst: TCVTOOLPoint2FArray;
  const CameraMatrix: TCVTOOLPerspectiveMatrix;
  const Dist: TCVTOOLDistortion; const Iterations: Integer);
var
  I, It, MaxIt: Integer;
  XD, YD, X, Y, R2, R4, R6, Radial, TangX, TangY, DX, DY: Double;
  FX, FY, CX, CY: Double;
begin
  MaxIt := Max(1, Iterations);
  SetLength(Dst, Length(Src));
  if (CameraMatrix.M11 = 0) or (CameraMatrix.M22 = 0) then
      raise EArgumentException.Create('undistortPoints: invalid camera matrix');
  FX := CameraMatrix.M11;
  FY := CameraMatrix.M22;
  CX := CameraMatrix.M13;
  CY := CameraMatrix.M23;
  for I := 0 to Length(Src) - 1 do
    begin
      XD := (Src[I].X - CX) / FX;
      YD := (Src[I].Y - CY) / FY;
      X := XD;
      Y := YD;
      for It := 1 to MaxIt do
        begin
          R2 := X * X + Y * Y;
          R4 := R2 * R2;
          R6 := R4 * R2;
          Radial := 1 + Dist.K1 * R2 + Dist.K2 * R4 + Dist.K3 * R6;
          Radial := Radial / (1 + Dist.K4 * R2 + Dist.K5 * R4 + Dist.K6 * R6);
          TangX := 2 * Dist.P1 * X * Y + Dist.P2 * (R2 + 2 * X * X);
          TangY := Dist.P1 * (R2 + 2 * Y * Y) + 2 * Dist.P2 * X * Y;
          DX := X * Radial + TangX - XD;
          DY := Y * Radial + TangY - YD;
          X := X - DX;
          Y := Y - DY;
        end;
      Dst[I].X := X;
      Dst[I].Y := Y;
    end;
end;

end.
