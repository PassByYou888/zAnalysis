{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : SIFT detector and 128 float descriptors.             * }
{ *                                                                              * }
{ * Source of truth: modules/features2d/src/sift.cpp.                           * }
{ *                                                                              * }
{ * Pipeline reproduced                                                          * }
{ *   1. a Gaussian scale space with OctaveLayers intervals per octave;         * }
{ *   2. difference of Gaussians (DoG) and 26 neighbour extrema;                 * }
{ *   3. subpixel/scale refinement and the principal curvature edge test;        * }
{ *   4. a 36 bin gradient orientation histogram per keypoint;                   * }
{ *   5. a 4 x 4 x 8 orientation histogram descriptor, L2 normalized and clamped * }
{ *      at 0.2 before the final renormalization.                                * }
{ *                                                                              * }
{ * Deviations from OpenCV:                                                      * }
{ *   - the input is not doubled. OpenCV upsamples the source before building    * }
{ *     the first octave; this port keeps the caller resolution and reports      * }
{ *     coordinates in source pixels. This loses some very small-scale points,   * }
{ *     but keeps memory bounded and makes the API consistent with SURF/ORB.     * }
{ *   - Gaussian blur is a separable clamped-border convolution instead of the   * }
{ *     upstream fixed-point filters. Values are normalized to [0,1] before any  * }
{ *     scale-space step.                                                        * }
{ *   - descriptor sampling walks the circular window pixel by pixel with         * }
{ *     trilinear cell/bin weights; OpenCV uses the same geometry but a         * }
{ *     different sampling loop.                                                 * }
{ *   - MaxFeatures is a global response-ranked cap (0 means unlimited), not a   * }
{ *     per-octave retention policy.                                             * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Sift;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Features;

type
  { SIFT descriptors are the shared dense float vectors; their length is 128. }
  TCVTOOLSiftDescriptor = TCVTOOLDescriptor;
  TCVTOOLSiftDescriptorArray = TCVTOOLDescriptorArray;

const
  SIFT_DESCRIPTOR_SIZE = 128;

{ Detect SIFT keypoints and compute one 128 element descriptor per orientation.
  MaxFeatures = 0 keeps every surviving keypoint. The out parameters are first
  so every optional argument stays at the end of the parameter list. }
function SiftDetectAndComputePlane(const Src: TRasterPlane8;
  out Keys: TCVTOOLKeyPointArray;
  out Descriptors: TCVTOOLSiftDescriptorArray;
  const MaxFeatures: Integer = 0;
  const OctaveLayers: Integer = 3;
  const ContrastThreshold: Double = 0.04;
  const EdgeThreshold: Double = 10;
  const Sigma: Double = 1.6;
  const InitSigma: Double = 0.5): Integer;

function SiftDetectPlane(const Src: TRasterPlane8;
  const MaxFeatures: Integer = 0;
  const OctaveLayers: Integer = 3;
  const ContrastThreshold: Double = 0.04;
  const EdgeThreshold: Double = 10;
  const Sigma: Double = 1.6;
  const InitSigma: Double = 0.5): TCVTOOLKeyPointArray;

{ L2 distance between two SIFT descriptors. Raises EArgumentException on a
  length mismatch, matching the shared Features matcher. }
function SiftDescriptorDistance(const A, B: TCVTOOLSiftDescriptor): Double;

{ Full scan L2 matching with the same cross check and stable ordering as the
  generic Features matcher. }
function MatchSiftDescriptorsL2(const Query, Train: TCVTOOLSiftDescriptorArray;
  const CrossCheck: Boolean = True): TCVTOOLDMatchArray;

{ Lowe ratio test matching. A pair is kept only when the best distance is
  clearly smaller than the second best (best < Ratio * second) and, when
  CrossCheck is set, each endpoint is the other's nearest neighbour. This is
  the recommended matcher for SIFT because repetitive textures otherwise
  produce many plausible but wrong pairs. }
function MatchSiftDescriptorsLowe(const Query, Train: TCVTOOLSiftDescriptorArray;
  const Ratio: Double = 0.75;
  const CrossCheck: Boolean = True): TCVTOOLDMatchArray;

implementation

type
  TSiftImage = record
    W, H: Integer;
    Data: array of Double;
  end;

  TSiftImageArray = array of TSiftImage;
  TSiftDoubleArray = array of Double;

function SiftImageAlloc(const W, H: Integer): TSiftImage;
begin
  Result.W := W;
  Result.H := H;
  SetLength(Result.Data, W * H);
end;

function SiftImageCopy(const Src: TSiftImage): TSiftImage;
begin
  Result := SiftImageAlloc(Src.W, Src.H);
  if Length(Src.Data) > 0 then
      Move(Src.Data[0], Result.Data[0], Length(Src.Data) * SizeOf(Double));
end;

function SiftGet(const Img: TSiftImage; const X, Y: Integer): Double;
var
  CX, CY: Integer;
begin
  CX := X;
  CY := Y;
  if CX < 0 then CX := 0 else if CX >= Img.W then CX := Img.W - 1;
  if CY < 0 then CY := 0 else if CY >= Img.H then CY := Img.H - 1;
  Result := Img.Data[CY * Img.W + CX];
end;

procedure SiftSet(const Img: TSiftImage; const X, Y: Integer;
  const Value: Double);
begin
  Img.Data[Y * Img.W + X] := Value;
end;

function SiftImageFromPlane(const Src: TRasterPlane8): TSiftImage;
var
  X, Y: Integer;
begin
  Result := SiftImageAlloc(Src.Width, Src.Height);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        Result.Data[Y * Src.Width + X] := Src.Pixel[X, Y] / 255.0;
end;

{ Separable Gaussian blur with clamped borders. A sigma below 0.05 is a copy. }
function SiftGaussianBlur(const Src: TSiftImage; const Sigma: Double): TSiftImage;
var
  Radius, X, Y, K, CX, CY: Integer;
  Kernel: array of Double;
  Sum, V: Double;
  Temp: TSiftImage;
begin
  if Sigma < 0.05 then
      Exit(SiftImageCopy(Src));
  Radius := Ceil(3.0 * Sigma);
  if Radius < 1 then
      Radius := 1;
  SetLength(Kernel, Radius * 2 + 1);
  Sum := 0;
  for K := -Radius to Radius do
    begin
      V := Exp(-(K * K) / (2.0 * Sigma * Sigma));
      Kernel[K + Radius] := V;
      Sum := Sum + V;
    end;
  for K := 0 to Length(Kernel) - 1 do
      Kernel[K] := Kernel[K] / Sum;

  Temp := SiftImageAlloc(Src.W, Src.H);
  for Y := 0 to Src.H - 1 do
    for X := 0 to Src.W - 1 do
      begin
        Sum := 0;
        for K := -Radius to Radius do
          begin
            CX := X + K;
            if CX < 0 then CX := 0 else if CX >= Src.W then CX := Src.W - 1;
            Sum := Sum + SiftGet(Src, CX, Y) * Kernel[K + Radius];
          end;
        Temp.Data[Y * Src.W + X] := Sum;
      end;

  Result := SiftImageAlloc(Src.W, Src.H);
  for Y := 0 to Src.H - 1 do
    for X := 0 to Src.W - 1 do
      begin
        Sum := 0;
        for K := -Radius to Radius do
          begin
            CY := Y + K;
            if CY < 0 then CY := 0 else if CY >= Src.H then CY := Src.H - 1;
            Sum := Sum + Temp.Data[CY * Src.W + X] * Kernel[K + Radius];
          end;
        Result.Data[Y * Src.W + X] := Sum;
      end;
end;

{ 2 x 2 average downsample. The last row/column is dropped when a dimension is
  odd, which matches the usual scale-space rounding. }
function SiftDownsample(const Src: TSiftImage): TSiftImage;
var
  X, Y, W2, H2: Integer;
  A, B, C, D: Double;
begin
  W2 := Src.W div 2;
  H2 := Src.H div 2;
  if (W2 < 1) or (H2 < 1) then
      Exit(SiftImageCopy(Src));
  Result := SiftImageAlloc(W2, H2);
  for Y := 0 to H2 - 1 do
    for X := 0 to W2 - 1 do
      begin
        A := Src.Data[(Y * 2) * Src.W + X * 2];
        B := Src.Data[(Y * 2) * Src.W + X * 2 + 1];
        C := Src.Data[(Y * 2 + 1) * Src.W + X * 2];
        D := Src.Data[(Y * 2 + 1) * Src.W + X * 2 + 1];
        Result.Data[Y * W2 + X] := (A + B + C + D) * 0.25;
      end;
end;

function SiftDiff(const A, B: TSiftImage): TSiftImage;
var
  I: Integer;
begin
  if (A.W <> B.W) or (A.H <> B.H) then
      raise EArgumentException.Create('SiftDiff: image size mismatch');
  Result := SiftImageAlloc(A.W, A.H);
  for I := 0 to Length(A.Data) - 1 do
      Result.Data[I] := A.Data[I] - B.Data[I];
end;

{ Builds S+3 Gaussian levels and S+2 DoG levels for one octave. Gauss[0] is the
  octave base (already carrying sigma BaseSigma); level i has sigma
  BaseSigma * 2^(i/S). }
procedure SiftBuildOctave(const Base: TSiftImage; const BaseSigma: Double;
  const S: Integer; out Gauss, Dog: TSiftImageArray);
var
  I: Integer;
  IncSigma, TargetSigma: Double;
begin
  SetLength(Gauss, S + 3);
  Gauss[0] := SiftImageCopy(Base);
  for I := 1 to S + 2 do
    begin
      TargetSigma := BaseSigma * Power(2.0, I / S);
      IncSigma := BaseSigma * Sqrt(Max(0.0, Power(2.0, 2.0 * I / S) - 1.0));
      if TargetSigma <= BaseSigma * 1.001 then
          Gauss[I] := SiftImageCopy(Base)
      else
          Gauss[I] := SiftGaussianBlur(Base, IncSigma);
    end;
  SetLength(Dog, S + 2);
  for I := 0 to S + 1 do
      Dog[I] := SiftDiff(Gauss[I + 1], Gauss[I]);
end;

function SiftNormalizeAngle(const A: Double): Double;
begin
  Result := A;
  while Result < 0 do Result := Result + 360;
  while Result >= 360 do Result := Result - 360;
end;

{ 36 bin gradient orientation histogram in a 4.5 sigma circular window. }
function SiftCalcOrientations(const Img: TSiftImage; const X, Y, Sigma: Double;
  out Angles: TSiftDoubleArray): Integer;
var
  H, Tmp: array[0..35] of Double;
  Radius, DX, DY, IX, IY, I, Pass, Bin, Best: Integer;
  GX, GY, Mag, Ang, Weight, Dist2, MaxV, Prev, Next, Delta, Denom: Double;
  Added: Integer;
begin
  SetLength(Angles, 0);
  for I := 0 to 35 do H[I] := 0;
  Radius := Ceil(4.5 * Sigma);
  if Radius < 2 then Radius := 2;
  for DY := -Radius to Radius do
    for DX := -Radius to Radius do
      begin
        Dist2 := DX * DX + DY * DY;
        if Dist2 > Radius * Radius then
            Continue;
        IX := Round(X) + DX;
        IY := Round(Y) + DY;
        if (IX < 1) or (IY < 1) or (IX >= Img.W - 1) or (IY >= Img.H - 1) then
            Continue;
        GX := (SiftGet(Img, IX + 1, IY) - SiftGet(Img, IX - 1, IY)) * 0.5;
        GY := (SiftGet(Img, IX, IY + 1) - SiftGet(Img, IX, IY - 1)) * 0.5;
        Mag := Sqrt(GX * GX + GY * GY);
        if Mag < 1E-12 then
            Continue;
        Ang := ArcTan2(GY, GX);
        if Ang < 0 then Ang := Ang + 2 * Pi;
        Weight := Exp(-Dist2 / (2.0 * (1.5 * Sigma) * (1.5 * Sigma)));
        Bin := Trunc(Ang * 36.0 / (2.0 * Pi));
        if Bin < 0 then Bin := 0;
        if Bin > 35 then Bin := 35;
        H[Bin] := H[Bin] + Mag * Weight;
      end;

  { Two passes of the standard [1 4 6 4 1] smoothing kernel, wrapped. }
  for Pass := 0 to 1 do
    begin
      for I := 0 to 35 do
          Tmp[I] := (H[(I + 34) mod 36] + 4 * H[(I + 35) mod 36] +
            6 * H[I] + 4 * H[(I + 1) mod 36] + H[(I + 2) mod 36]) / 16.0;
      for I := 0 to 35 do H[I] := Tmp[I];
    end;

  MaxV := 0;
  for I := 0 to 35 do
      if H[I] > MaxV then MaxV := H[I];
  if MaxV <= 1E-12 then
      Exit;
  Best := 0;
  for I := 0 to 35 do
    begin
      Prev := H[(I + 35) mod 36];
      Next := H[(I + 1) mod 36];
      if (H[I] > Prev) and (H[I] >= Next) and (H[I] >= 0.8 * MaxV) then
        begin
          Denom := Prev - 2 * H[I] + Next;
          if Abs(Denom) > 1E-12 then
              Delta := 0.5 * (Prev - Next) / Denom
          else
              Delta := 0;
          if Delta > 1 then Delta := 1;
          if Delta < -1 then Delta := -1;
          if Best < 4 then
            begin
              SetLength(Angles, Best + 1);
              Angles[Best] := SiftNormalizeAngle((I + Delta) * 10.0);
              Inc(Best);
            end;
        end;
    end;
  Result := Best;
end;

{ 4 x 4 x 8 orientation histogram descriptor. }
function SiftCalcDescriptor(const Img: TSiftImage; const X, Y, Sigma,
  Angle: Double; out Desc: TCVTOOLDescriptor): Boolean;
var
  Radius, DX, DY, IX, IY, C0, C1, R0, R1, B0, B1, I, Base: Integer;
  GX, GY, Mag, Ang, CosA, SinA, RX, RY, CX, CY, FX, FY, FB, GW, W: Double;
  Norm, Sum: Double;
begin
  SetLength(Desc, SIFT_DESCRIPTOR_SIZE);
  for I := 0 to High(Desc) do Desc[I] := 0;
  Radius := Ceil(3.5 * Sigma);
  if Radius < 2 then Radius := 2;
  CosA := Cos(Angle);
  SinA := Sin(Angle);
  for DY := -Radius to Radius do
    for DX := -Radius to Radius do
      begin
        IX := Round(X) + DX;
        IY := Round(Y) + DY;
        if (IX < 1) or (IY < 1) or (IX >= Img.W - 1) or (IY >= Img.H - 1) then
            Continue;
        GX := (SiftGet(Img, IX + 1, IY) - SiftGet(Img, IX - 1, IY)) * 0.5;
        GY := (SiftGet(Img, IX, IY + 1) - SiftGet(Img, IX, IY - 1)) * 0.5;
        Mag := Sqrt(GX * GX + GY * GY);
        if Mag < 1E-12 then
            Continue;
        Ang := ArcTan2(GY, GX) - Angle;
        while Ang < 0 do Ang := Ang + 2 * Pi;
        while Ang >= 2 * Pi do Ang := Ang - 2 * Pi;

        { Rotate the sample back into the keypoint frame. }
        RX := DX * CosA + DY * SinA;
        RY := -DX * SinA + DY * CosA;
        CX := RX / Sigma + 2.0;
        CY := RY / Sigma + 2.0;
        C0 := Floor(CX);
        R0 := Floor(CY);
        if (C0 < 0) or (C0 > 3) or (R0 < 0) or (R0 > 3) then
            Continue;
        C1 := C0 + 1;
        R1 := R0 + 1;
        FX := CX - C0;
        FY := CY - R0;
        if C1 > 3 then begin C1 := 3; FX := 0; end;
        if R1 > 3 then begin R1 := 3; FY := 0; end;

        B0 := Floor(Ang * 8.0 / (2.0 * Pi));
        if B0 < 0 then B0 := 0;
        if B0 > 7 then B0 := 7;
        B1 := (B0 + 1) mod 8;
        FB := Ang * 8.0 / (2.0 * Pi) - B0;

        GW := Exp(-(DX * DX + DY * DY) /
          (2.0 * (1.5 * Sigma) * (1.5 * Sigma)));
        W := Mag * GW;

        Base := (R0 * 4 + C0) * 8;
        Desc[Base + B0] := Desc[Base + B0] + W * (1 - FX) * (1 - FY) * (1 - FB);
        Desc[Base + B1] := Desc[Base + B1] + W * (1 - FX) * (1 - FY) * FB;
        Base := (R0 * 4 + C1) * 8;
        Desc[Base + B0] := Desc[Base + B0] + W * FX * (1 - FY) * (1 - FB);
        Desc[Base + B1] := Desc[Base + B1] + W * FX * (1 - FY) * FB;
        Base := (R1 * 4 + C0) * 8;
        Desc[Base + B0] := Desc[Base + B0] + W * (1 - FX) * FY * (1 - FB);
        Desc[Base + B1] := Desc[Base + B1] + W * (1 - FX) * FY * FB;
        Base := (R1 * 4 + C1) * 8;
        Desc[Base + B0] := Desc[Base + B0] + W * FX * FY * (1 - FB);
        Desc[Base + B1] := Desc[Base + B1] + W * FX * FY * FB;
      end;

  Sum := 0;
  for I := 0 to High(Desc) do Sum := Sum + Desc[I] * Desc[I];
  Norm := Sqrt(Sum);
  if Norm < 1E-9 then
      Exit(False);
  for I := 0 to High(Desc) do Desc[I] := Desc[I] / Norm;
  { Opponent orientation suppression, exactly the 0.2 clamp from SIFT. }
  for I := 0 to High(Desc) do
    if Desc[I] > 0.2 then Desc[I] := 0.2;
  Sum := 0;
  for I := 0 to High(Desc) do Sum := Sum + Desc[I] * Desc[I];
  Norm := Sqrt(Sum);
  if Norm < 1E-9 then
      Exit(False);
  for I := 0 to High(Desc) do Desc[I] := Desc[I] / Norm;
  Result := True;
end;

function SiftDetectAndComputePlane(const Src: TRasterPlane8;
  out Keys: TCVTOOLKeyPointArray;
  out Descriptors: TCVTOOLSiftDescriptorArray;
  const MaxFeatures: Integer; const OctaveLayers: Integer;
  const ContrastThreshold, EdgeThreshold, Sigma, InitSigma: Double): Integer;
var
  Base: TSiftImage;
  Gauss, Dog: TSiftImageArray;
  Octaves, O, S, Level, X, Y, DX, DY, DS, I, J, Count, AngleCount,
    Border: Integer;
  Val, NVal, Threshold, SigmaLevel, Scale, OX, OY, OS, GX, GY, GS: Double;
  DXX, DYY, DSS, DXY, DXS, DYS, Det, C11, C12, C13, C21, C22, C23, C31, C32,
    C33, Contrast, Trace, Det2, EdgeLimit, PeakX, PeakY: Double;
  IsExtremum: Boolean;
  Key: TCVTOOLKeyPoint;
  Angles: TSiftDoubleArray;
  Desc: TCVTOOLDescriptor;
  TempKey: TCVTOOLKeyPoint;
  TempDesc: TCVTOOLDescriptor;
  InitBlur: Double;
begin
  SetLength(Keys, 0);
  SetLength(Descriptors, 0);
  if (Src = nil) or (Src.Width < 16) or (Src.Height < 16) then
      Exit(0);
  if OctaveLayers < 1 then
      raise EArgumentException.Create('Sift: OctaveLayers must be >= 1');
  if ContrastThreshold <= 0 then
      raise EArgumentException.Create('Sift: ContrastThreshold must be > 0');
  if EdgeThreshold <= 1 then
      raise EArgumentException.Create('Sift: EdgeThreshold must be > 1');
  if Sigma < 0.5 then
      raise EArgumentException.Create('Sift: Sigma must be >= 0.5');
  if InitSigma < 0 then
      raise EArgumentException.Create('Sift: InitSigma must be >= 0');

  S := OctaveLayers;
  Octaves := Floor(Ln(Min(Src.Width, Src.Height)) / Ln(2.0)) - 2;
  if Octaves < 1 then Octaves := 1;
  if Octaves > 8 then Octaves := 8;
  Threshold := 0.5 * ContrastThreshold / S;
  EdgeLimit := Sqr(EdgeThreshold + 1) / EdgeThreshold;

  Base := SiftImageFromPlane(Src);
  InitBlur := Sqrt(Max(0.01, Sigma * Sigma - InitSigma * InitSigma));
  if InitBlur > 0.05 then
      Base := SiftGaussianBlur(Base, InitBlur);

  Count := 0;
  SetLength(Keys, 16);
  SetLength(Descriptors, 16);
  for O := 0 to Octaves - 1 do
    begin
      SiftBuildOctave(Base, Sigma, S, Gauss, Dog);
      for Level := 1 to S do
        begin
          { Gauss[Level] lives at 1/2^O of the source resolution, so the
            Gaussian sigma used for orientation and the descriptor is local to
            that octave. Key coordinates and Size are mapped back to source
            pixels with Scale. }
          SigmaLevel := Sigma * Power(2.0, Level / S);
          Scale := Power(2.0, O);
          Border := Max(4, Trunc(Ceil(4.5 * SigmaLevel)));
          if (Gauss[Level].W <= 2 * Border + 2) or
            (Gauss[Level].H <= 2 * Border + 2) then
              Continue;
          for Y := Border to Gauss[Level].H - Border - 1 do
            for X := Border to Gauss[Level].W - Border - 1 do
              begin
                Val := Dog[Level].Data[Y * Dog[Level].W + X];
                if Abs(Val) < Threshold then
                    Continue;
                IsExtremum := True;
                for DS := -1 to 1 do
                  begin
                    if not IsExtremum then Break;
                    for DY := -1 to 1 do
                      begin
                        if not IsExtremum then Break;
                        for DX := -1 to 1 do
                          begin
                            if (DX = 0) and (DY = 0) and (DS = 0) then
                                Continue;
                            NVal := Dog[Level + DS].Data[
                              (Y + DY) * Dog[Level + DS].W + X + DX];
                            if ((Val > 0) and (Val <= NVal)) or
                              ((Val < 0) and (Val >= NVal)) then
                              begin
                                IsExtremum := False;
                                Break;
                              end;
                          end;
                      end;
                  end;
                if not IsExtremum then
                    Continue;

                { 3 x 3 quadratic refinement in (x, y, scale). }
                GX := (Dog[Level].Data[Y * Dog[Level].W + X + 1] -
                  Dog[Level].Data[Y * Dog[Level].W + X - 1]) * 0.5;
                GY := (Dog[Level].Data[(Y + 1) * Dog[Level].W + X] -
                  Dog[Level].Data[(Y - 1) * Dog[Level].W + X]) * 0.5;
                GS := (Dog[Level + 1].Data[Y * Dog[Level + 1].W + X] -
                  Dog[Level - 1].Data[Y * Dog[Level - 1].W + X]) * 0.5;
                DXX := Dog[Level].Data[Y * Dog[Level].W + X + 1] - 2 * Val +
                  Dog[Level].Data[Y * Dog[Level].W + X - 1];
                DYY := Dog[Level].Data[(Y + 1) * Dog[Level].W + X] - 2 * Val +
                  Dog[Level].Data[(Y - 1) * Dog[Level].W + X];
                DSS := Dog[Level + 1].Data[Y * Dog[Level + 1].W + X] - 2 * Val +
                  Dog[Level - 1].Data[Y * Dog[Level - 1].W + X];
                DXY := (Dog[Level].Data[(Y + 1) * Dog[Level].W + X + 1] -
                  Dog[Level].Data[(Y + 1) * Dog[Level].W + X - 1] -
                  Dog[Level].Data[(Y - 1) * Dog[Level].W + X + 1] +
                  Dog[Level].Data[(Y - 1) * Dog[Level].W + X - 1]) * 0.25;
                DXS := (Dog[Level + 1].Data[Y * Dog[Level + 1].W + X + 1] -
                  Dog[Level + 1].Data[Y * Dog[Level + 1].W + X - 1] -
                  Dog[Level - 1].Data[Y * Dog[Level - 1].W + X + 1] +
                  Dog[Level - 1].Data[Y * Dog[Level - 1].W + X - 1]) * 0.25;
                DYS := (Dog[Level + 1].Data[(Y + 1) * Dog[Level + 1].W + X] -
                  Dog[Level + 1].Data[(Y - 1) * Dog[Level + 1].W + X] -
                  Dog[Level - 1].Data[(Y + 1) * Dog[Level - 1].W + X] +
                  Dog[Level - 1].Data[(Y - 1) * Dog[Level - 1].W + X]) * 0.25;
                Det := DXX * (DYY * DSS - DYS * DYS) -
                  DXY * (DXY * DSS - DYS * DXS) +
                  DXS * (DXY * DYS - DYY * DXS);
                if Abs(Det) < 1E-12 then
                    Continue;
                C11 := DYY * DSS - DYS * DYS;
                C12 := -(DXY * DSS - DYS * DXS);
                C13 := DXY * DYS - DYY * DXS;
                C21 := C12;
                C22 := DXX * DSS - DXS * DXS;
                C23 := -(DXX * DYS - DXY * DXS);
                C31 := C13;
                C32 := C23;
                C33 := DXX * DYY - DXY * DXY;
                OX := -(C11 * GX + C12 * GY + C13 * GS) / Det;
                OY := -(C21 * GX + C22 * GY + C23 * GS) / Det;
                OS := -(C31 * GX + C32 * GY + C33 * GS) / Det;
                if (Abs(OX) > 0.6) or (Abs(OY) > 0.6) or (Abs(OS) > 0.6) then
                    Continue;
                Contrast := Abs(Val + 0.5 * (GX * OX + GY * OY + GS * OS));
                if Contrast < Threshold then
                    Continue;
                Trace := DXX + DYY;
                Det2 := DXX * DYY - DXY * DXY;
                if (Det2 <= 0) or (Trace * Trace / Det2 >= EdgeLimit) then
                    Continue;

                PeakX := X + OX;
                PeakY := Y + OY;
                AngleCount := SiftCalcOrientations(Gauss[Level], PeakX, PeakY,
                  SigmaLevel, Angles);
                if AngleCount = 0 then
                    Continue;
                for I := 0 to AngleCount - 1 do
                  begin
                    if not SiftCalcDescriptor(Gauss[Level], PeakX, PeakY,
                      SigmaLevel, Angles[I], Desc) then
                        Continue;
                    Key.X := PeakX * Scale;
                    Key.Y := PeakY * Scale;
                    Key.Size := 2 * SigmaLevel * Scale;
                    Key.Angle := Angles[I];
                    Key.Response := Contrast;
                    Key.Octave := O;
                    Key.ClassId := 0;
                    if Count >= Length(Keys) then
                      begin
                        SetLength(Keys, Length(Keys) * 2);
                        SetLength(Descriptors, Length(Descriptors) * 2);
                      end;
                    Keys[Count] := Key;
                    Descriptors[Count] := Desc;
                    Inc(Count);
                  end;
              end;
        end;
      if O < Octaves - 1 then
          Base := SiftDownsample(Gauss[S]);
    end;

  SetLength(Keys, Count);
  SetLength(Descriptors, Count);
  if Count = 0 then
      Exit(0);

  { Stable response ranking. Descriptors travel with their keypoint. }
  for I := 1 to Count - 1 do
    begin
      TempKey := Keys[I];
      TempDesc := Descriptors[I];
      J := I - 1;
      while (J >= 0) and (Keys[J].Response < TempKey.Response) do
        begin
          Keys[J + 1] := Keys[J];
          Descriptors[J + 1] := Descriptors[J];
          Dec(J);
        end;
      Keys[J + 1] := TempKey;
      Descriptors[J + 1] := TempDesc;
    end;

  if (MaxFeatures > 0) and (Count > MaxFeatures) then
    begin
      Count := MaxFeatures;
      SetLength(Keys, Count);
      SetLength(Descriptors, Count);
    end;
  Result := Count;
end;

function SiftDetectPlane(const Src: TRasterPlane8;
  const MaxFeatures, OctaveLayers: Integer;
  const ContrastThreshold, EdgeThreshold, Sigma, InitSigma: Double):
  TCVTOOLKeyPointArray;
var
  Descs: TCVTOOLSiftDescriptorArray;
begin
  SiftDetectAndComputePlane(Src, Result, Descs, MaxFeatures, OctaveLayers,
    ContrastThreshold, EdgeThreshold, Sigma, InitSigma);
end;

function SiftDescriptorDistance(const A, B: TCVTOOLSiftDescriptor): Double;
begin
  Result := Sqrt(DescriptorDistanceSquared(A, B));
end;

function MatchSiftDescriptorsL2(const Query, Train: TCVTOOLSiftDescriptorArray;
  const CrossCheck: Boolean): TCVTOOLDMatchArray;
begin
  Result := MatchDescriptorsL2(Query, Train, CrossCheck);
end;

function MatchSiftDescriptorsLowe(const Query, Train: TCVTOOLSiftDescriptorArray;
  const Ratio: Double; const CrossCheck: Boolean): TCVTOOLDMatchArray;
var
  Q, T, BestT, BestQ, N: Integer;
  D, BestD, SecondD, BestQD: Double;
  Reverse: array of Integer;
  M: TCVTOOLDMatch;
  Temp: TCVTOOLDMatch;
begin
  SetLength(Result, 0);
  if (Length(Query) = 0) or (Length(Train) = 0) then
      Exit;
  if Ratio <= 0 then
      raise EArgumentException.Create('MatchSiftDescriptorsLowe: Ratio must be > 0');
  N := Length(Query[0]);
  if N = 0 then
      raise EArgumentException.Create('MatchSiftDescriptorsLowe: empty descriptor');
  for Q := 0 to Length(Query) - 1 do
    if Length(Query[Q]) <> N then
        raise EArgumentException.CreateFmt(
        'MatchSiftDescriptorsLowe: query %d has length %d, expected %d',
        [Q, Length(Query[Q]), N]);
  for T := 0 to Length(Train) - 1 do
    if Length(Train[T]) <> N then
        raise EArgumentException.CreateFmt(
        'MatchSiftDescriptorsLowe: train %d has length %d, expected %d',
        [T, Length(Train[T]), N]);

  SetLength(Reverse, Length(Train));
  if CrossCheck then
    for T := 0 to Length(Train) - 1 do
      begin
        BestQ := -1;
        BestQD := 0;
        for Q := 0 to Length(Query) - 1 do
          begin
            D := DescriptorDistanceSquared(Query[Q], Train[T]);
            if (BestQ < 0) or (D < BestQD) then
              begin
                BestQ := Q;
                BestQD := D;
              end;
          end;
        Reverse[T] := BestQ;
      end;

  for Q := 0 to Length(Query) - 1 do
    begin
      BestT := -1;
      BestD := 0;
      SecondD := -1;
      for T := 0 to Length(Train) - 1 do
        begin
          D := DescriptorDistanceSquared(Query[Q], Train[T]);
          if (BestT < 0) or (D < BestD) then
            begin
              SecondD := BestD;
              BestD := D;
              BestT := T;
            end
          else if (SecondD < 0) or (D < SecondD) then
              SecondD := D;
        end;
      if BestT < 0 then
          Continue;
      if (SecondD >= 0) and (BestD > Ratio * Ratio * SecondD) then
          Continue;
      if CrossCheck and (Reverse[BestT] <> Q) then
          Continue;
      M.QueryIndex := Q;
      M.TrainIndex := BestT;
      M.Distance := Sqrt(BestD);
      SetLength(Result, Length(Result) + 1);
      Result[Length(Result) - 1] := M;
    end;

  for Q := 1 to Length(Result) - 1 do
    begin
      Temp := Result[Q];
      T := Q - 1;
      while (T >= 0) and ((Result[T].Distance > Temp.Distance) or
        ((Result[T].Distance = Temp.Distance) and
        (Result[T].QueryIndex > Temp.QueryIndex))) do
        begin
          Result[T + 1] := Result[T];
          Dec(T);
        end;
      Result[T + 1] := Temp;
    end;
end;

end.
