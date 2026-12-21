{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : phase correlation translation estimation.           * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/phasecorr.cpp.                          * }
{ *                                                                              * }
{ * Covered API                                                                  * }
{ *   - PhaseCorrelatePlane: Hanning-windowed FFT phase correlation with         * }
{ *     parabolic subpixel peak interpolation.                                  * }
{ *   - PhaseCorrelateRaster: grey conversion wrapper.                           * }
{ *                                                                              * }
{ * Deliberate boundaries                                                       * }
{ *   - Inputs must have identical non-empty dimensions; this is the OpenCV      * }
{ *     precondition, not silently padded.                                      * }
{ *   - The FFT is radix-2 with zero padding to the next power of two in each   * }
{ *     axis. The returned shift is the translation of B relative to A, in      * }
{ *     pixels, with the usual wrap into [-W/2, W/2).                           * }
{ *   - Response is the normalized correlation peak in 0..1. It is a quality     * }
{ *     indicator, not a probability.                                           * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.PhaseCorrelate;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base;

type
  TCVTOOLPhaseCorrelateResult = record
    ShiftX, ShiftY, Response: Double;
  end;

function PhaseCorrelatePlane(const A, B: TRasterPlane8):
  TCVTOOLPhaseCorrelateResult;
function PhaseCorrelateRaster(const A, B: TMRaster;
  const GrayMode: TCVTOOLGrayMode = gmAverage):
  TCVTOOLPhaseCorrelateResult;

implementation

type
  TDoubleArray = array of Double;

function NextPowerOfTwo(const V: Integer): Integer;
begin
  Result := 1;
  while Result < V do
      Result := Result * 2;
  if Result < 2 then
      Result := 2;
end;

procedure FFT1D(const Re, Im: TDoubleArray; const Base, N, Stride: Integer;
  const Inverse: Boolean);
var
  I, J, Len, Half, K, Tmp: Integer;
  Angle, Wr, Wi, Tr, Ti, Ur, Ui, NR, NI: Double;
  Scale: Double;
begin
  J := 0;
  for I := 1 to N - 1 do
    begin
      Tmp := N div 2;
      while (J and Tmp) <> 0 do
        begin
          J := J xor Tmp;
          Tmp := Tmp div 2;
        end;
      J := J xor Tmp;
      if I < J then
        begin
          Tr := Re[Base + I * Stride];
          Re[Base + I * Stride] := Re[Base + J * Stride];
          Re[Base + J * Stride] := Tr;
          Ti := Im[Base + I * Stride];
          Im[Base + I * Stride] := Im[Base + J * Stride];
          Im[Base + J * Stride] := Ti;
        end;
    end;

  Len := 2;
  while Len <= N do
    begin
      Half := Len div 2;
      if Inverse then
          Angle := 2 * Pi / Len
      else
          Angle := -2 * Pi / Len;
      Wr := Cos(Angle);
      Wi := Sin(Angle);
      I := 0;
      while I < N do
        begin
          Ur := 1;
          Ui := 0;
          for K := 0 to Half - 1 do
            begin
              Tr := Re[Base + (I + K + Half) * Stride] * Ur
                - Im[Base + (I + K + Half) * Stride] * Ui;
              Ti := Re[Base + (I + K + Half) * Stride] * Ui
                + Im[Base + (I + K + Half) * Stride] * Ur;
              Re[Base + (I + K + Half) * Stride] :=
                Re[Base + (I + K) * Stride] - Tr;
              Im[Base + (I + K + Half) * Stride] :=
                Im[Base + (I + K) * Stride] - Ti;
              Re[Base + (I + K) * Stride] :=
                Re[Base + (I + K) * Stride] + Tr;
              Im[Base + (I + K) * Stride] :=
                Im[Base + (I + K) * Stride] + Ti;
              Tmp := 0; // keep the loop body free of an unused warning
              NR := Ur * Wr - Ui * Wi;
              NI := Ur * Wi + Ui * Wr;
              Ur := NR;
              Ui := NI;
            end;
          I := I + Len;
        end;
      Len := Len * 2;
    end;

  if Inverse then
    begin
      Scale := 1 / N;
      for I := 0 to N - 1 do
        begin
          Re[Base + I * Stride] := Re[Base + I * Stride] * Scale;
          Im[Base + I * Stride] := Im[Base + I * Stride] * Scale;
        end;
    end;
end;

procedure FFT2D(const Re, Im: TDoubleArray; const W, H: Integer;
  const Inverse: Boolean);
var
  X, Y: Integer;
begin
  for Y := 0 to H - 1 do
      FFT1D(Re, Im, Y * W, W, 1, Inverse);
  for X := 0 to W - 1 do
      FFT1D(Re, Im, X, H, W, Inverse);
end;

function ParabolicOffset(const VM, V0, VP: Double): Double;
var
  Den: Double;
begin
  Den := VM - 2 * V0 + VP;
  if Abs(Den) < 1e-15 then
      Result := 0
  else
      Result := 0.5 * (VM - VP) / Den;
  if Result < -0.5 then Result := -0.5;
  if Result > 0.5 then Result := 0.5;
end;

function PhaseCorrelatePlane(const A, B: TRasterPlane8):
  TCVTOOLPhaseCorrelateResult;
var
  W, H, PW, PH, X, Y, I, Peak, PX, PY, NX, NY: Integer;
  ReA, ImA, ReB, ImB, ReC, ImC: TDoubleArray;
  WX, WY, V, Cr, Ci, Mag, PeakV, Total: Double;
begin
  if (A = nil) or (B = nil) then
      raise EArgumentException.Create('phaseCorrelate: input is nil');
  if (A.Width <> B.Width) or (A.Height <> B.Height) or (A.Width < 1)
    or (A.Height < 1) then
      raise EArgumentException.Create(
        'phaseCorrelate: inputs must have equal size');
  W := A.Width;
  H := A.Height;
  PW := NextPowerOfTwo(W);
  PH := NextPowerOfTwo(H);
  SetLength(ReA, PW * PH); SetLength(ImA, PW * PH);
  SetLength(ReB, PW * PH); SetLength(ImB, PW * PH);
  for Y := 0 to PH - 1 do
    for X := 0 to PW - 1 do
      begin
        ReA[Y * PW + X] := 0;
        ImA[Y * PW + X] := 0;
        ReB[Y * PW + X] := 0;
        ImB[Y * PW + X] := 0;
      end;
  for Y := 0 to H - 1 do
    begin
      if H > 1 then
          WY := 0.5 - 0.5 * Cos(2 * Pi * Y / (H - 1))
      else
          WY := 1;
      for X := 0 to W - 1 do
        begin
          if W > 1 then
              WX := 0.5 - 0.5 * Cos(2 * Pi * X / (W - 1))
          else
              WX := 1;
          V := WX * WY;
          ReA[Y * PW + X] := A.Pixel[X, Y] * V;
          ReB[Y * PW + X] := B.Pixel[X, Y] * V;
        end;
    end;

  FFT2D(ReA, ImA, PW, PH, False);
  FFT2D(ReB, ImB, PW, PH, False);
  SetLength(ReC, PW * PH); SetLength(ImC, PW * PH);
  for I := 0 to PW * PH - 1 do
    begin
      Cr := ReA[I] * ReB[I] + ImA[I] * ImB[I];
      Ci := ImA[I] * ReB[I] - ReA[I] * ImB[I];
      Mag := Sqrt(Cr * Cr + Ci * Ci);
      if Mag > 1e-15 then
        begin
          ReC[I] := Cr / Mag;
          ImC[I] := Ci / Mag;
        end
      else
        begin
          ReC[I] := 0;
          ImC[I] := 0;
        end;
    end;
  FFT2D(ReC, ImC, PW, PH, True);

  Peak := 0;
  PeakV := ReC[0];
  for I := 1 to PW * PH - 1 do
      if ReC[I] > PeakV then
        begin
          PeakV := ReC[I];
          Peak := I;
        end;
  PX := Peak mod PW;
  PY := Peak div PW;
  NX := PX - 1; if NX < 0 then NX := PW - 1;
  NY := PY - 1; if NY < 0 then NY := PH - 1;
  Result.ShiftX := PX + ParabolicOffset(ReC[PY * PW + NX], ReC[PY * PW + PX],
    ReC[PY * PW + ((PX + 1) mod PW)]);
  Result.ShiftY := PY + ParabolicOffset(ReC[NY * PW + PX], ReC[PY * PW + PX],
    ReC[((PY + 1) mod PH) * PW + PX]);
  if Result.ShiftX >= PW / 2 then
      Result.ShiftX := Result.ShiftX - PW;
  if Result.ShiftY >= PH / 2 then
      Result.ShiftY := Result.ShiftY - PH;
  // The cross spectrum above peaks at the shift of A relative to B; negate to
  // report the translation of B relative to A, as the public contract states.
  Result.ShiftX := -Result.ShiftX;
  Result.ShiftY := -Result.ShiftY;

  Total := 0;
  for I := 0 to PW * PH - 1 do
      Total := Total + Abs(ReC[I]);
  if Total > 1e-15 then
      Result.Response := Max(0.0, Min(1.0, PeakV / Total))
  else
      Result.Response := 0;
end;

function PhaseCorrelateRaster(const A, B: TMRaster;
  const GrayMode: TCVTOOLGrayMode): TCVTOOLPhaseCorrelateResult;
var
  PA, PB: TRasterPlane8;
begin
  PA := TRasterPlane8.Create;
  PB := TRasterPlane8.Create;
  try
    PA.BuildFromRaster(A, GrayMode);
    PB.BuildFromRaster(B, GrayMode);
    Result := PhaseCorrelatePlane(PA, PB);
  finally
    DisposeObject(PA);
    DisposeObject(PB);
  end;
end;

end.
