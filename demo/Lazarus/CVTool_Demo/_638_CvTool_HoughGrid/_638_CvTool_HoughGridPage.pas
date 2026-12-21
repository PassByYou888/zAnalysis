unit _638_CvTool_HoughGridPage;

{ Hough accumulator resolution: the theta step is in RADIANS, so a one degree
  step is Pi/180.  Each card moves one knob and measures it against three lines
  whose polar normal is known before the call runs. }


{
  Ported from S:\CVTool_Demo\_638_CvTool_HoughGrid\CV638Page.pas.  What changed:
    * the unit name carries the demo prefix, as every file in the ported tree
      must (folder / .lpi / .lpr / page unit all share one name);
    * System.* RTL prefixes -> plain FPC unit names;
    * the FPC_DELPHI_MODE define is gone: it belongs to the library sources,
      which pull it in through Z.Define.inc, not to a demo page.
  Algorithms, knobs, captions and metrics are unchanged unless noted below.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math, Types,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Hough,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV638Page = class(TCVPage)
  private
    FThrTop: Integer;
    FThetaDeg: Double;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

{ Factory consumed by the form: the surface takes ownership of the instance. }
function CreatePage: TCVPage;

implementation

var
  { Live values the card helpers read. }
  G638ThrTop: Integer;
  G638ThetaDeg: Double;

procedure TCV638Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'THRTOP') then
    begin
      FThrTop := EnsureRange(StrToIntDef(V, 160), 60, 240);
      G638ThrTop := FThrTop;
    end
  else if SameText(Name, 'THETA') then
    begin
      FThetaDeg := EnsureRange(StrToFloatDef(V, 2), 0.5, 6);
      G638ThetaDeg := FThetaDeg;
    end;
end;

const
  SceneW = 256;
  SceneH = 256;
  RadPerDeg = 0.017453292519943295;
  DegPerRad = 57.29577951308232;
  { Truth as the polar normal x cos t + y sin t = rho, angles in radians: the
    horizontal at y=64 has a vertical normal, the diagonal through the origin
    is 120 degrees, the vertical at x=200 is zero. }
  TruthTheta: array[0..2] of Double = (1.5707963267948966, 2.1537228971021144, 0);
  TruthRho: array[0..2] of Double = (64, 0, 200);

procedure ClearPatch(const Dst: TMRaster);
var
  X, Y: Integer;
begin
  for Y := 0 to Dst.Height - 1 do
    for X := 0 to Dst.Width - 1 do
        Dst.Pixel[X, Y] := CvBg;
end;

function BlankRaster: TMRaster;
begin
  Result := TMRaster.Create;
  Result.SetSize(336, 172);
  Result.Pixel[0, 0] := CvBg;
end;

procedure BlitPlane(const Dst: TMRaster; const Src: TRasterPlane8;
  const X, Y, W, H: Integer);
var
  SX, SY: Integer;
  V: Byte;
begin
  for SY := 0 to H - 1 do
    for SX := 0 to W - 1 do
      begin
        V := Src.Pixel[SX * Src.Width div W, SY * Src.Height div H];
        Dst.Pixel[X + SX, Y + SY] := RColor(V, V, V);
      end;
end;

procedure DrawLine(const Dst: TMRaster; X1, Y1, X2, Y2: Integer;
  const C: TRColor);
var
  DX, DY, SX, SY, E, E2, X, Y: Integer;
begin
  DX := Abs(X2 - X1); DY := Abs(Y2 - Y1);
  if X1 < X2 then SX := 1 else SX := -1;
  if Y1 < Y2 then SY := 1 else SY := -1;
  E := DX - DY;
  X := X1; Y := Y1;
  while True do
    begin
      if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
          Dst.Pixel[X, Y] := C;
      if (X = X2) and (Y = Y2) then
          Break;
      E2 := 2 * E;
      if E2 > -DY then
        begin
          E := E - DY;
          X := X + SX;
        end;
      if E2 < DX then
        begin
          E := E + DX;
          Y := Y + SY;
        end;
    end;
end;

procedure MakeLineScene(const Dst: TRasterPlane8);
var
  X, Y, Rnd: Integer;
begin
  Dst.SetSize(SceneW, SceneH, 0);
  for X := 0 to SceneW - 1 do
    begin
      Dst.Pixel[X, 64] := 255;
      Dst.Pixel[X, 65] := 255;
    end;
  { The diagonal runs the full width so its vote count matches the other two:
    slope 1/1.5168, which is theta 123.4 degrees. }
  for X := 4 to SceneW - 4 do
    begin
      Y := Round(X * 0.6593);
      if (Y >= 0) and (Y + 1 < SceneH) then
        begin
          Dst.Pixel[X, Y] := 255;
          Dst.Pixel[X, Y + 1] := 255;
        end;
    end;
  for Y := 0 to SceneH - 1 do
    begin
      Dst.Pixel[200, Y] := 255;
      Dst.Pixel[201, Y] := 255;
    end;
  { Salt: single votes that a lower threshold will treat as lines. }
  Rnd := 20250901;
  for Y := 0 to 400 do
    begin
      Rnd := Rnd * 1103515245 + 12345;
      X := (Rnd shr 16) mod SceneW;
      Rnd := Rnd * 1103515245 + 12345;
      Dst.Pixel[X, (Rnd shr 16) mod SceneH] := 255;
    end;
end;

{ ---- measurement -------------------------------------------------------- }

function AngleDelta(const A, B: Double): Double;
begin
  Result := Abs(A - B);
  if Result > Pi then
      Result := 2 * Pi - Result;
end;

function PeaksNear(const A: TCVTOOLLinePolarArray; const TolRad: Double): Integer;
var
  I, K: Integer;
  D, Best: Double;
begin
  Result := 0;
  for I := 0 to High(A) do
    begin
      Best := 9;
      for K := 0 to 2 do
        begin
          D := AngleDelta(A[I].Theta, TruthTheta[K]);
          if D < Best then
              Best := D;
        end;
      if Best <= TolRad then
          Inc(Result);
    end;
end;

function WorstAngleError(const A: TCVTOOLLinePolarArray): Double;
var
  I, K: Integer;
  D, Best: Double;
begin
  Result := 0;
  for K := 0 to 2 do
    begin
      Best := 9;
      for I := 0 to High(A) do
        begin
          D := AngleDelta(A[I].Theta, TruthTheta[K]);
          if D < Best then
              Best := D;
        end;
      if Best > Result then
          Result := Best;
    end;
end;

function WorstRhoError(const A: TCVTOOLLinePolarArray): Double;
var
  I, K: Integer;
  D, Best: Double;
begin
  Result := 0;
  for K := 0 to 2 do
    begin
      Best := 1E9;
      for I := 0 to High(A) do
        begin
          D := Abs(A[I].Rho - TruthRho[K]);
          if AngleDelta(A[I].Theta, TruthTheta[K]) > 3 * RadPerDeg then
              D := 1E9;
          if D < Best then
              Best := D;
        end;
      if (Best < 1E9) and (Best > Result) then
          Result := Best;
    end;
end;

{ Same normals, but into the small panel: source pixels map to panel pixels. }
procedure OverlayOnPanel(const Dst: TMRaster; const A: TCVTOOLLinePolarArray;
  const X0, Y0, Size, SrcW, SrcH, MaxDraw: Integer);
var
  I, N, X1, Y1, X2, Y2: Integer;
  C, S, R: Double;

  function MapX(const V: Double): Integer;
  begin
    Result := X0 + Round(V * (Size - 1) / (SrcW - 1));
  end;

  function MapY(const V: Double): Integer;
  begin
    Result := Y0 + Round(V * (Size - 1) / (SrcH - 1));
  end;

begin
  N := Length(A);
  if N > MaxDraw then
      N := MaxDraw;
  for I := 0 to N - 1 do
    begin
      C := Cos(A[I].Theta);
      S := Sin(A[I].Theta);
      R := A[I].Rho;
      if Abs(S) < 1E-6 then
        begin
          X1 := MapX(R);
          DrawLine(Dst, X1, Y0, X1, Y0 + Size - 1, CvAccentLime);
          DrawLine(Dst, X1 + 1, Y0, X1 + 1, Y0 + Size - 1, CvAccentLime);
        end
      else
        begin
          Y1 := MapY(R / S);
          Y2 := MapY((R - (SrcW - 1) * C) / S);
          DrawLine(Dst, X0, Y1, X0 + Size - 1, Y2, CvAccentLime);
          DrawLine(Dst, X0, Y1 + 1, X0 + Size - 1, Y2 + 1, CvAccentLime);
        end;
    end;
end;
procedure RunHough(const Src: TRasterPlane8; const RhoC, ThetaRad: Double;
  const Threshold, MaxLines: Integer; out A: TCVTOOLLinePolarArray);
begin
  A := HoughLinesPlane(Src, RhoC, ThetaRad, Threshold, MaxLines, 0, Pi);
end;

{ ---- drawing helpers ---------------------------------------------------- }

procedure BarPlot(const Dst: TMRaster; const Values: array of Double;
  const Names: array of string; const Cols: array of TRColor;
  const Base, Height, FirstX, StepX, BarW: Integer; const Digits: Integer);
var
  I, HH, X, Y, X1, Y1: Integer;
  MaxV: Double;
begin
  MaxV := 0;
  for I := 0 to High(Values) do
    if Values[I] > MaxV then
        MaxV := Values[I];
  if MaxV <= 0 then
      MaxV := 1;
  for X := FirstX - 5 to FirstX + High(Values) * StepX + BarW + 5 do
    if (X >= 0) and (X < Dst.Width) then
        Dst.Pixel[X, Base + 1] := CvGrid;
  for I := 0 to High(Values) do
    begin
      HH := Round(Values[I] * (Height - 1) / MaxV);
      if HH < 1 then
          HH := 1;
      X1 := FirstX + I * StepX;
      Y1 := Base - HH;
      for Y := Y1 to Base do
        for X := X1 to X1 + BarW - 1 do
          if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
              Dst.Pixel[X, Y] := Cols[I];
      Dst.DrawText(Names[I], X1, Base + 7, 9, CvMuted);
      Dst.DrawText(CvFmtFloat(Values[I], Digits), X1, Base + 19, 9, CvDim);
    end;
end;

procedure OverlayLines(const Img: TMRaster; const A: TCVTOOLLinePolarArray;
  const SrcW, SrcH, MaxDraw: Integer);
var
  I, N, X1, Y1, X2, Y2: Integer;
  C, S, R: Double;
begin
  N := Length(A);
  if N > MaxDraw then
      N := MaxDraw;
  for I := 0 to N - 1 do
    begin
      C := Cos(A[I].Theta);
      S := Sin(A[I].Theta);
      R := A[I].Rho;
      if Abs(S) < 1E-6 then
        begin
          X1 := Round(R);
          DrawLine(Img, X1, 0, X1, SrcH - 1, CvAccentLime);
        end
      else
        begin
          Y1 := Round(R / S);
          Y2 := Round((R - (SrcW - 1) * C) / S);
          DrawLine(Img, 0, Y1, SrcW - 1, Y2, CvAccentLime);
        end;
    end;
end;

{ ---- card 1: the scene and the peak set at a high floor ----------------- }

procedure BuildSceneCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  A: TCVTOOLLinePolarArray;
  WAng, WRho: Double;
begin
  RunHough(Src, 1, RadPerDeg, 160, 12, A);
  WAng := WorstAngleError(A);
  WRho := WorstRhoError(A);

  ClearPatch(Patch);
  BlitPlane(Patch, Src, 4, 22, 148, 148);
  OverlayOnPanel(Patch, A, 4, 22, 148, SceneW, SceneH, 3);
  Patch.DrawText('scene + peaks', 4, 4, 9, CvMuted);
  Page.AddMetric('P1_PEAKS', CvFmtInt(Length(A)));
  Page.AddMetric('P1_W_ANGLE', CvFmtFloat(WAng * DegPerRad, 2));
  Page.AddMetric('P1_W_RHO', CvFmtFloat(WRho, 1));
  Patch.DrawText('rho 1, theta 1 deg, floor 160', 158, 22, 9, CvDim);
  Patch.DrawText('peaks ' + CvFmtInt(Length(A)), 158, 38, 9, CvAccentCyan);
  Patch.DrawText('angle err ' + CvFmtFloat(WAng * DegPerRad, 2) + ' deg', 158, 54, 9, CvDim);
  Patch.DrawText('offset err ' + CvFmtFloat(WRho, 1) + ' px', 158, 68, 9, CvDim);
  Patch.DrawText('theta is radians:', 158, 92, 9, CvDim);
  Patch.DrawText('1 deg = 0.01745', 158, 104, 9, CvDim);
  Patch.DrawText('floor beats 3x3', 158, 118, 9, CvDim);
  Page.AddCard('Three lines, four peaks',
    'A pixel votes into every accumulator cell that fits it. The floor at 160 ' +
    'silences the salt but still leaves two neighbouring cells on one ridge, so ' +
    'three lines report four peaks: the extra one is a split, not a new line.',
    'peaks ' + CvFmtInt(Length(A)), Patch, CvAccentBlue);
end;

{ ---- card 2: the vote floor -------------------------------------------- }

procedure BuildThresholdCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  I: Integer;
  Thr: array[0..3] of Integer;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  Cnts: array[0..3] of Double;
  A: TCVTOOLLinePolarArray;
begin
  Thr[0] := 40; Thr[1] := 80; Thr[2] := 120; Thr[3] := G638ThrTop;
  Cols[0] := CvAccentRose; Cols[1] := CvAccentViolet;
  Cols[2] := CvAccentCyan; Cols[3] := CvAccentGreen;
  for I := 0 to 3 do
    begin
      Names[I] := IntToStr(Thr[I]);
      RunHough(Src, 1, RadPerDeg, Thr[I], 30, A);
      Cnts[I] := Length(A);
      Page.AddMetric('THR' + IntToStr(Thr[I]) + '_PEAKS', CvFmtFloat(Cnts[I], 0));
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Cnts, Names, Cols, 92, 60, 40, 72, 44, 0);
  Patch.DrawText('floor 40/80/120/' + IntToStr(G638ThrTop) + ' at rho 1, theta 1 deg',
    4, 130, 9, CvDim);
  Patch.DrawText('bar is the number of reported peaks, cap 30', 4, 142, 9, CvAccentCyan);
  Page.AddCard('The floor decides how many lines exist',
    'Neighbouring cells on the same ridge differ by a few votes, so lowering the ' +
    'floor lets each ridge report again and again; the salt never gets close to ' +
    'the top step.',
    'peaks ' + CvFmtFloat(Cnts[0], 0) + ' to ' + CvFmtFloat(Cnts[3], 0),
    Patch, CvAccentBlue);
  Page.AddCardParam(Page.CardCount - 1, 'THRTOP', IntToStr(G638ThrTop));
end;

{ ---- card 3: theta step -------------------------------------------------- }

procedure BuildThetaCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  I: Integer;
  Steps: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  Errs, Cnts: array[0..2] of Double;
  A: TCVTOOLLinePolarArray;
begin
  Steps[0] := G638ThetaDeg * RadPerDeg;
  Steps[1] := G638ThetaDeg * 0.5 * RadPerDeg;
  Steps[2] := G638ThetaDeg * 0.25 * RadPerDeg;
  Names[0] := CvFmtFloat(G638ThetaDeg, 2) + ' deg';
  Names[1] := CvFmtFloat(G638ThetaDeg * 0.5, 2) + ' deg';
  Names[2] := CvFmtFloat(G638ThetaDeg * 0.25, 2) + ' deg';
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentCyan; Cols[2] := CvAccentGreen;
  for I := 0 to 2 do
    begin
      RunHough(Src, 1, Steps[I], 160, 12, A);
      Errs[I] := WorstAngleError(A) * DegPerRad;
      Cnts[I] := Length(A);
      Page.AddMetric('TH' + IntToStr(Round(Steps[I] * 1000)) + '_ERR',
        CvFmtFloat(Errs[I], 2));
      Page.AddMetric('TH' + IntToStr(Round(Steps[I] * 1000)) + '_PEAKS',
        CvFmtFloat(Cnts[I], 0));
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Errs, Names, Cols, 92, 60, 44, 74, 46, 2);
  Patch.DrawText('theta 2/1/0.5 deg, rho 1, floor 160', 4, 130, 9, CvDim);
  Patch.DrawText('peaks ' + CvFmtFloat(Cnts[0], 0) + ' / ' + CvFmtFloat(Cnts[1], 0) +
    ' / ' + CvFmtFloat(Cnts[2], 0) + ', bar is the worst angle error', 4, 142, 9, CvAccentCyan);
  Page.AddCard('Theta step quantises the angle',
    'A coarse theta can only report multiples of the step, so the error is bounded ' +
    'by half a step and the ridge peak cannot land closer than that. Halving the ' +
    'step halves the error and doubles the accumulator.',
    'err ' + CvFmtFloat(Errs[0], 2) + ' to ' + CvFmtFloat(Errs[2], 2) + ' deg',
    Patch, CvAccentCyan);
  Page.AddCardParam(Page.CardCount - 1, 'THETA', CvFmtFloat(G638ThetaDeg, 2));
end;

{ ---- card 4: rho step --------------------------------------------------- }

procedure BuildRhoCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  I: Integer;
  Steps: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  Errs, Cnts: array[0..2] of Double;
  A: TCVTOOLLinePolarArray;
begin
  Steps[0] := 1; Steps[1] := 2; Steps[2] := 4;
  Names[0] := 'rho 1'; Names[1] := 'rho 2'; Names[2] := 'rho 4';
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentViolet; Cols[2] := CvAccentRose;
  for I := 0 to 2 do
    begin
      RunHough(Src, Steps[I], RadPerDeg, 160, 12, A);
      Errs[I] := WorstRhoError(A);
      Cnts[I] := Length(A);
      Page.AddMetric('R' + IntToStr(Round(Steps[I])) + '_ERR', CvFmtFloat(Errs[I], 1));
      Page.AddMetric('R' + IntToStr(Round(Steps[I])) + '_PEAKS', CvFmtFloat(Cnts[I], 0));
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Errs, Names, Cols, 92, 60, 44, 74, 46, 1);
  Patch.DrawText('rho 1/2/4 at theta 1 deg, floor 160', 4, 130, 9, CvDim);
  Patch.DrawText('peaks ' + CvFmtFloat(Cnts[0], 0) + ' / ' + CvFmtFloat(Cnts[1], 0) +
    ' / ' + CvFmtFloat(Cnts[2], 0) + ', bar is the worst offset error', 4, 142, 9, CvAccentCyan);
  Page.AddCard('Rho step quantises the offset',
    'The offset is reported in whole multiples of rho, so a coarse rho slides the ' +
    'line sideways while the angle survives; it also merges the votes of nearby ' +
    'cells into one wider bin.',
    'rho err ' + CvFmtFloat(Errs[0], 1) + ' / ' + CvFmtFloat(Errs[1], 1) + ' / ' +
    CvFmtFloat(Errs[2], 1) + ' px', Patch, CvAccentViolet);
end;

{ ---- card 5: folding one line into several peaks ------------------------ }

procedure BuildFoldCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  I: Integer;
  Steps: array[0..1] of Double;
  Names: array[0..1] of string;
  Cols: array[0..1] of TRColor;
  Near, All: array[0..1] of Double;
  A: TCVTOOLLinePolarArray;
begin
  Steps[0] := 2 * RadPerDeg; Steps[1] := RadPerDeg;
  Names[0] := 'theta 2'; Names[1] := 'theta 1';
  Cols[0] := CvAccentViolet; Cols[1] := CvAccentGreen;
  for I := 0 to 1 do
    begin
      RunHough(Src, 1, Steps[I], 80, 30, A);
      Near[I] := PeaksNear(A, 3 * RadPerDeg);
      All[I] := Length(A);
      Page.AddMetric('FOLD_T' + IntToStr(Round(Steps[I] * 1000)) + '_NEAR',
        CvFmtFloat(Near[I], 0));
      Page.AddMetric('FOLD_T' + IntToStr(Round(Steps[I] * 1000)) + '_ALL',
        CvFmtFloat(All[I], 0));
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Near, Names, Cols, 92, 60, 60, 110, 60, 0);
  Patch.DrawText('peaks within 3 deg of a truth, floor 80', 4, 130, 9, CvDim);
  Patch.DrawText('all peaks ' + CvFmtFloat(All[0], 0) + ' vs ' + CvFmtFloat(All[1], 0) +
    ', cap 30', 4, 142, 9, CvDim);
  Page.AddCard('A fine step folds one line into several',
    'The vote count varies slowly along theta, so several adjacent cells clear a ' +
    'low floor and each reports its own peak; the count near a truth is the ' +
    'evidence, and the cap hides how bad it really gets.',
    CvFmtFloat(Near[0], 0) + ' near vs ' + CvFmtFloat(Near[1], 0), Patch, CvAccentGreen);
end;

{ ---- card 6: what the grid costs --------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  I: Integer;
  RhoC, ThetaC: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  Ms, Cells: array[0..3] of Double;
  L: TCvPerfLog;
  A: TCVTOOLLinePolarArray;
begin
  RhoC[0] := 1; ThetaC[0] := RadPerDeg;
  RhoC[1] := 1; ThetaC[1] := 0.5 * RadPerDeg;
  RhoC[2] := 0.5; ThetaC[2] := 0.5 * RadPerDeg;
  RhoC[3] := 0.5; ThetaC[3] := 0.25 * RadPerDeg;
  Names[0] := '1/1'; Names[1] := '1/0.5'; Names[2] := '0.5/0.5'; Names[3] := '0.5/0.25';
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentCyan;
  Cols[2] := CvAccentGreen; Cols[3] := CvAccentRose;
  L := TCvPerfLog.Create;
  try
    for I := 0 to 3 do
      begin
        L.Start;
        RunHough(Src, RhoC[I], ThetaC[I], 160, 12, A);
        L.Stop('hough' + IntToStr(I), 'one call');
        Ms[I] := L.TotalMS;
        Cells[I] := (Pi / ThetaC[I]) * (2 * 512 / RhoC[I]) / 1000;
        Page.AddMetric('C' + IntToStr(I) + '_MS', CvFmtFloat(Ms[I], 1));
        Page.AddMetric('C' + IntToStr(I) + '_KCELLS', CvFmtFloat(Cells[I], 1));
      end;

    ClearPatch(Patch);
    BarPlot(Patch, Ms, Names, Cols, 92, 60, 26, 76, 52, 1);
    Patch.DrawText('rho / theta, bar is milliseconds per call', 4, 138, 9, CvDim);
    Page.AddCard('Cost follows the cell count',
      'Every non-zero pixel votes once per theta step, so the accumulator size sets ' +
      'the bill before the peak search runs; halving a step doubles that axis.',
      CvFmtFloat(Ms[0], 1) + ' to ' + CvFmtFloat(Ms[3], 1) + ' ms',
      Patch, CvAccentRose);
  finally
    L.Free;
  end;
end;

constructor TCV638Page.Create;
begin
  inherited Create('_638_CvTool_HoughGrid', 'Hough accumulator resolution', '');
  FThrTop := 160;
  FThetaDeg := 2;
  G638ThrTop := 160;
  G638ThetaDeg := 2;
end;

procedure TCV638Page.Build;
var
  Src: TRasterPlane8;
  Patch: TMRaster;

  procedure NewPatch;
  begin
    Patch := BlankRaster;
  end;

begin
  Src := TRasterPlane8.Create;
  try
    MakeLineScene(Src);
    NewPatch; BuildSceneCard(Self, Src, Patch);
    NewPatch; BuildThresholdCard(Self, Src, Patch);
    NewPatch; BuildThetaCard(Self, Src, Patch);
    NewPatch; BuildRhoCard(Self, Src, Patch);
    NewPatch; BuildFoldCard(Self, Src, Patch);
    NewPatch; BuildCostCard(Self, Src, Patch);
  finally
    Src.Free;
  end;

  AddNote('HoughLinesPlane takes Rho and Theta in pixels and RADIANS: a one degree step is Pi/180, and the theta range is in radians too.');
  AddNote('The floor is a strict test against the neighbours, so a flat ridge still reports one peak per theta column that clears it.');
  AddNote('Results are sorted by vote count with ties broken by scan order, which keeps the peak list deterministic across runs.');
end;

function CreatePage: TCVPage;
begin
  Result := TCV638Page.Create;
end;

end.
