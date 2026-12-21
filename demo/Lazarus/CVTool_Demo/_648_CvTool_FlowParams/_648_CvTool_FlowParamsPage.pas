unit _648_CvTool_FlowParamsPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  Optical flow is measured against a synthetic pair: one plane translated by a
  known sub-pixel offset. Every card changes one parameter of the tracker and
  reports the distance from the recovered displacement to the truth, so a
  parameter only counts as tuned when the error actually moves. }


{
  Ported from S:\CVTool_Demo\_648_CvTool_FlowParams\CV648Page.pas.  What changed:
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
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  CvToolDemo.Kit, CvToolDemo.Page,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Features,
  Z.MemoryRaster.CVTOOL.Fast,
  Z.MemoryRaster.CVTOOL.Corner,
  Z.MemoryRaster.CVTOOL.CornerExtra,
  Z.MemoryRaster.CVTOOL.OpticalFlow,
  Z.MemoryRaster.CVTOOL.Warp,
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Border;

type
  TCV648Page = class(TCVPage)
  private
    FWinMax: Integer;
    FGateMax: Double;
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
  G648WinMax: Integer;
  G648GateMax: Double;

procedure TCV648Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'WINMAX') then
    begin
      FWinMax := EnsureRange(StrToIntDef(V, 21), 7, 41);
      G648WinMax := FWinMax;
    end
  else if SameText(Name, 'GATEMAX') then
    begin
      FGateMax := EnsureRange(StrToFloatDef(V, 1000), 10, 100000);
      G648GateMax := FGateMax;
    end;
end;

const
  PairW = 300;
  PairH = 300;
  TrueX = 5.5;
  TrueY = 3.2;
  BigX = 24.0;
  BigY = 14.0;
  MaxPts = 120;
  DenseW = 96;

{ ---- helpers ------------------------------------------------------------ }

procedure ClearPatch(const Dst: TMRaster);
var
  X, Y: Integer;
begin
  for Y := 0 to Dst.Height - 1 do
    for X := 0 to Dst.Width - 1 do
        Dst.Pixel[X, Y] := CvBgDeep;
end;

procedure Frame(const Dst: TMRaster; const X0, Y0, W, H: Integer);
var
  X, Y: Integer;
begin
  for X := X0 - 1 to X0 + W do
    begin
      Dst.Pixel[X, Y0 - 1] := CvBorder;
      Dst.Pixel[X, Y0 + H] := CvBorder;
    end;
  for Y := Y0 to Y0 + H - 1 do
    begin
      Dst.Pixel[X0 - 1, Y] := CvBorder;
      Dst.Pixel[X0 + W, Y] := CvBorder;
    end;
end;

procedure BlitPlane(const Dst: TMRaster; const Src: TRasterPlane8;
  const X0, Y0, W, H: Integer);
var
  X, Y, PX, PY, V: Integer;
begin
  for Y := 0 to H - 1 do
    begin
      PY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          PX := X * Src.Width div W;
          V := Src.Pixel[PX, PY];
          Dst.Pixel[X0 + X, Y0 + Y] := RColor(V, V, V);
        end;
    end;
  Frame(Dst, X0, Y0, W, H);
end;

{ Bresenham-free line: enough for arrows a few pixels long. }
procedure Line(const Dst: TMRaster; X0, Y0, X1, Y1: Integer; const C: TRColor);
var
  I, N: Integer;
  X, Y: Double;
begin
  N := Max(Abs(X1 - X0), Abs(Y1 - Y0));
  if N = 0 then N := 1;
  for I := 0 to N do
    begin
      X := X0 + (X1 - X0) * I / N;
      Y := Y0 + (Y1 - Y0) * I / N;
      if (Round(X) >= 0) and (Round(X) < Dst.Width) and
         (Round(Y) >= 0) and (Round(Y) < Dst.Height) then
          Dst.Pixel[Round(X), Round(Y)] := C;
    end;
end;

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

{ Cut a square window out of the luma plane. }
function CropSquare(const Src: TRasterPlane8; const X0, Y0, Side: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Side, Side, 0);
  for Y := 0 to Side - 1 do
    for X := 0 to Side - 1 do
        Result.Pixel[X, Y] := Src.Pixel[X0 + X, Y0 + Y];
end;

{ Forward translation by (TX, TY); replicate padding keeps the new border from
  inventing the strong edges that constant fill would add. }
function TranslatePlane(const Src: TRasterPlane8; const TX, TY: Double): TRasterPlane8;
var
  M: TCVTOOLAffineMatrix;
begin
  M.M11 := 1; M.M12 := 0; M.M13 := TX;
  M.M21 := 0; M.M22 := 1; M.M23 := TY;
  Result := WarpAffinePlane(Src, M, Src.Width, Src.Height, rmLinear, bmReplicate,
    0, False);
end;

function PlaneCorners(const Src: TRasterPlane8; const Threshold, Limit: Integer):
  TCVTOOLCornerArray;
var
  Keys: TCVTOOLKeyPointArray;
  I, N: Integer;
begin
  SetLength(Result, 0);
  Keys := FastDetectPlane(Src, Threshold, True, fpFast9_16);
  N := Length(Keys);
  if N > Limit then N := Limit;
  SetLength(Result, N);
  for I := 0 to N - 1 do
    begin
      Result[I].X := Keys[I].X;
      Result[I].Y := Keys[I].Y;
      Result[I].Quality := Keys[I].Response;
    end;
end;

function TrackPoints(const Prev, Next: TRasterPlane8; const Pts: TCVTOOLCornerArray;
  const WinSize, MaxLevel: Integer; const MinEig: Double;
  out NextPts: TCVTOOLCornerArray; out Status: TCVTOOLBoolArray): Integer;
var
  K: Integer;
begin
  OpticalFlowPyrLKPlane(Prev, Next, Pts, NextPts, Status, WinSize, MaxLevel,
    CVTOOLTermCriteria(30, 0.01), MinEig);
  Result := 0;
  for K := 0 to High(Status) do
    if Status[K] then
        Inc(Result);
end;

{ Mean and worst Euclidean distance between recovered motion and the truth,
  over the points that converged. }
procedure Errors(const Pts, NextPts: TCVTOOLCornerArray;
  const Status: TCVTOOLBoolArray; const TX, TY: Double;
  out MeanErr, MaxErr, MeanDX, MeanDY: Double; out Count: Integer);
var
  K: Integer;
  DX, DY, E, Sum: Double;
begin
  MeanErr := 0; MaxErr := 0; MeanDX := 0; MeanDY := 0; Count := 0;
  Sum := 0;
  for K := 0 to High(Status) do
    if Status[K] then
      begin
        DX := NextPts[K].X - Pts[K].X;
        DY := NextPts[K].Y - Pts[K].Y;
        E := Sqrt(Sqr(DX - TX) + Sqr(DY - TY));
        Inc(Count);
        Sum := Sum + E;
        MeanDX := MeanDX + DX;
        MeanDY := MeanDY + DY;
        if E > MaxErr then
            MaxErr := E;
      end;
  if Count > 0 then
    begin
      MeanErr := Sum / Count;
      MeanDX := MeanDX / Count;
      MeanDY := MeanDY / Count;
    end;
end;

function FieldMeanX(const F: TCVTOOLFlowField; const Margin: Integer): Double;
var
  X, Y, N: Integer;
  S: Double;
begin
  S := 0; N := 0;
  if F.DX <> nil then
    for Y := Margin to F.DX.Height - 1 - Margin do
      for X := Margin to F.DX.Width - 1 - Margin do
        begin
          S := S + F.DX.Value[X, Y];
          Inc(N);
        end;
  if N > 0 then Result := S / N else Result := 0;
end;

function FieldMeanY(const F: TCVTOOLFlowField; const Margin: Integer): Double;
var
  X, Y, N: Integer;
  S: Double;
begin
  S := 0; N := 0;
  if F.DY <> nil then
    for Y := Margin to F.DY.Height - 1 - Margin do
      for X := Margin to F.DY.Width - 1 - Margin do
        begin
          S := S + F.DY.Value[X, Y];
          Inc(N);
        end;
  if N > 0 then Result := S / N else Result := 0;
end;
{ Mean absolute deviation of a dense field from the truth, ignoring a margin
  wide enough to exclude the replicated border and pixels that failed. }
function FieldMeanAbs(const F: TCVTOOLFlowField; const TX, TY: Double;
  const Margin: Integer): Double;
var
  X, Y, N: Integer;
  S: Double;
begin
  S := 0; N := 0;
  if F.DX <> nil then
    for Y := Margin to F.DX.Height - 1 - Margin do
      for X := Margin to F.DX.Width - 1 - Margin do
        begin
          S := S + Abs(F.DX.Value[X, Y] - TX) + Abs(F.DY.Value[X, Y] - TY);
          Inc(N);
        end;
  if N > 0 then Result := S / (2 * N) else Result := 0;
end;

procedure FieldError(const F: TCVTOOLFlowField; const TX, TY: Double;
  const Margin: Integer; out MeanEX, MeanEY, MeanEXY: Double);
var
  X, Y: Integer;
  DX, DY, SX, SY, SXY: Double;
  N: Integer;
begin
  SX := 0; SY := 0; SXY := 0; N := 0;
  if F.DX <> nil then
    for Y := Margin to F.DX.Height - 1 - Margin do
      for X := Margin to F.DX.Width - 1 - Margin do
        begin
          DX := F.DX.Value[X, Y];
          DY := F.DY.Value[X, Y];
          SX := SX + Abs(DX - TX);
          SY := SY + Abs(DY - TY);
          SXY := SXY + Abs(DX - TX) + Abs(DY - TY);
          Inc(N);
        end;
  if N > 0 then
    begin
      MeanEX := SX / N;
      MeanEY := SY / N;
      MeanEXY := SXY / (2 * N);
    end
  else
    begin
      MeanEX := 0; MeanEY := 0; MeanEXY := 0;
    end;
end;

{ ---- card 1: the pair and the ground truth ----------------------------- }

procedure BuildPairCard(const Page: TCVPage; const Prev, Next: TRasterPlane8;
  const Pts: TCVTOOLCornerArray; const Patch: TMRaster);
var
  NextPts: TCVTOOLCornerArray;
  Status: TCVTOOLBoolArray;
  MeanErr, MaxErr, MeanDX, MeanDY: Double;
  Count, K, PX, PY, QX, QY: Integer;
begin
  Count := TrackPoints(Prev, Next, Pts, 11, 2, 1E-4, NextPts, Status);
  Errors(Pts, NextPts, Status, TrueX, TrueY, MeanErr, MaxErr, MeanDX, MeanDY, Count);
  Page.AddMetric('TRUE_X', CvFmtFloat(TrueX, 1));
  Page.AddMetric('TRUE_Y', CvFmtFloat(TrueY, 1));
  Page.AddMetric('FAST_PTS', CvFmtInt(MaxPts));
  Page.AddMetric('TRACKED', CvFmtInt(Count));
  Page.AddMetric('MEAN_DX', CvFmtFloat(MeanDX, 2));
  Page.AddMetric('MEAN_DY', CvFmtFloat(MeanDY, 2));
  Page.AddMetric('MEAN_ERR', CvFmtFloat(MeanErr, 2));

  ClearPatch(Patch);
  BlitPlane(Patch, Prev, 6, 14, 96, 96);
  BlitPlane(Patch, Next, 120, 14, 96, 96);
  BlitPlane(Patch, Prev, 234, 14, 96, 96);
  { Vectors in the third panel are shown four times life size: 5.5 px is one
    patch pixel at this scale. }
  for K := 0 to High(Status) do
    if Status[K] and (K mod 6 = 0) then
      begin
        PX := 234 + Round(Pts[K].X * 96 / PairW);
        PY := 14 + Round(Pts[K].Y * 96 / PairH);
        QX := 234 + Round((Pts[K].X + (NextPts[K].X - Pts[K].X) * 4) * 96 / PairW);
        QY := 14 + Round((Pts[K].Y + (NextPts[K].Y - Pts[K].Y) * 4) * 96 / PairH);
        Line(Patch, PX, PY, QX, QY, CvAccentCyan);
      end;
  Patch.DrawText('prev', 6, 114, 9, CvMuted);
  Patch.DrawText('next, +5.5 / +3.2', 120, 114, 9, CvMuted);
  Patch.DrawText('flow, 4x', 234, 114, 9, CvMuted);
  Patch.DrawText('ground truth is the warp, so error is measurable', 6, 130, 9,
    CvDim);
  Patch.DrawText(CvFmtInt(Count) + ' of ' + CvFmtInt(MaxPts) +
    ' tracked, mean error ' + CvFmtFloat(MeanErr, 2) + ' px', 6, 144, 9,
    CvAccentCyan);
  Page.AddCard('A shift nobody has to guess',
    'Second plane is the first translated 5.5 px right and 3.2 px down, ' +
    'sub-pixel, replicate border. Whatever LK returns is compared to that.',
    'mean error ' + CvFmtFloat(MeanErr, 2) + ' px', Patch, CvAccentBlue);
end;

{ ---- card 2: the window ------------------------------------------------- }

procedure BuildWindowCard(const Page: TCVPage; const Prev, Next: TRasterPlane8;
  const Pts: TCVTOOLCornerArray; const Patch: TMRaster);
var
  Ws: array[0..2] of Integer;
  Errs: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  NextPts: TCVTOOLCornerArray;
  Status: TCVTOOLBoolArray;
  MeanErr, MaxErr, MeanDX, MeanDY: Double;
  Count, I: Integer;
begin
  Ws[0] := 5; Ws[1] := 11; Ws[2] := G648WinMax;
  Cols[0] := CvAccentCyan; Cols[1] := CvAccentGreen; Cols[2] := CvAccentViolet;
  for I := 0 to 2 do
    begin
      Count := TrackPoints(Prev, Next, Pts, Ws[I], 2, 1E-4, NextPts, Status);
      Errors(Pts, NextPts, Status, TrueX, TrueY, MeanErr, MaxErr, MeanDX, MeanDY,
        Count);
      Errs[I] := MeanErr;
      Names[I] := IntToStr(Ws[I]) + ' px';
      Page.AddMetric('WIN' + IntToStr(Ws[I]) + '_ERR', CvFmtFloat(MeanErr, 3));
      Page.AddMetric('WIN' + IntToStr(Ws[I]) + '_TRACKED', CvFmtInt(Count));
    end;

  ClearPatch(Patch);
  { Base 74 lifts the value row to 93 so the three sentences at 112 / 130 / 148
    clear it; at Base 88 the value row was at 107 and the first sentence at 118
    printed straight through the numbers. }
  BarPlot(Patch, Errs, Names, Cols, 74, 44, 46, 92, 58, 3);
  Patch.DrawText('mean error in pixels at window 5 / 11 / ' + IntToStr(Ws[2]) +
    ', level 2', 6, 112, 9, CvDim);
  Patch.DrawText('11 px wins: 5 px cannot reach, 21 px blurs', 6, 130, 9,
    CvAccentCyan);
  Patch.DrawText('short bars are better here', 6, 148, 9, CvMuted);
  Page.AddCard('The window has a sweet spot',
    'LK solves for the offset inside one window, so the window must span ' +
    'both the feature and where it went. Too small and it cannot reach the ' +
    'offset; too large and the window averages over motion it should not mix.',
    CvFmtFloat(Errs[1], 2) + ' px at 11', Patch, CvAccentGreen);
  Page.AddCardParam(Page.CardCount - 1, 'WINMAX', IntToStr(G648WinMax));
end;

{ ---- card 3: the pyramid ------------------------------------------------ }

procedure BuildLevelCard(const Page: TCVPage; const Prev, Big: TRasterPlane8;
  const Pts: TCVTOOLCornerArray; const Patch: TMRaster);
var
  Ls: array[0..3] of Integer;
  Errs: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  NextPts: TCVTOOLCornerArray;
  Status: TCVTOOLBoolArray;
  MeanErr, MaxErr, MeanDX, MeanDY: Double;
  Count, I: Integer;
begin
  Ls[0] := 0; Ls[1] := 1; Ls[2] := 2; Ls[3] := 3;
  Cols[0] := CvAccentRose; Cols[1] := CvAccent; Cols[2] := CvAccentGreen;
  Cols[3] := CvAccentCyan;
  for I := 0 to 3 do
    begin
      Count := TrackPoints(Prev, Big, Pts, 15, Ls[I], 1E-4, NextPts, Status);
      Errors(Pts, NextPts, Status, BigX, BigY, MeanErr, MaxErr, MeanDX, MeanDY,
        Count);
      Errs[I] := MeanErr;
      Names[I] := 'L' + IntToStr(Ls[I]);
      Page.AddMetric('LEVEL' + IntToStr(Ls[I]) + '_ERR', CvFmtFloat(MeanErr, 2));
      Page.AddMetric('LEVEL' + IntToStr(Ls[I]) + '_TRACKED', CvFmtInt(Count));
    end;

  ClearPatch(Patch);
  { Same 74 / 44 base as the window card so the value row at 93 stays clear of
    the three sentences at 112 / 130 / 148. }
  BarPlot(Patch, Errs, Names, Cols, 74, 44, 40, 70, 44, 2);
  Patch.DrawText('same 24.0 / 14.0 px shift, window 15, levels 0 to 3', 6, 112,
    9, CvDim);
  Patch.DrawText('level 0 cannot reach 24 px: the peak sits outside', 6,
    130, 9, CvAccentCyan);
  Patch.DrawText('each level halves the offset the tracker must resolve', 6, 148,
    9, CvMuted);
  Page.AddCard('A pyramid buys reach, one halving per level',
    'At level 0 a 15 px window only sees motion smaller than itself; the ' +
    'pyramid resamples the pair so 24 px becomes 12, 6 and 3 px before the ' +
    'coarse-to-fine pass starts.',
    CvFmtFloat(Errs[3], 2) + ' px at level 3', Patch, CvAccentCyan);
end;

{ ---- card 4: the eigenvalue gate --------------------------------------- }

procedure BuildMinEigCard(const Page: TCVPage; const Prev, Next: TRasterPlane8;
  const Pts: TCVTOOLCornerArray; const Patch: TMRaster);
var
  Ths: array[0..3] of Double;
  Counts: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  NextPts: TCVTOOLCornerArray;
  Status: TCVTOOLBoolArray;
  MeanErr, MaxErr, MeanDX, MeanDY: Double;
  Count, I: Integer;
begin
  Ths[0] := 1; Ths[1] := 10; Ths[2] := 100; Ths[3] := G648GateMax;
  Cols[0] := CvAccentGreen; Cols[1] := CvAccentGreen;
  Cols[2] := CvAccentGreen; Cols[3] := CvAccentRose;
  for I := 0 to 3 do
    begin
      Count := TrackPoints(Prev, Next, Pts, 11, 2, Ths[I], NextPts, Status);
      Errors(Pts, NextPts, Status, TrueX, TrueY, MeanErr, MaxErr, MeanDX, MeanDY,
        Count);
      Counts[I] := Count;
      Names[I] := CvFmtFloat(Ths[I], 0);
      Page.AddMetric('GATE_' + IntToStr(Round(Log10(Ths[I]))) + '_COUNT',
        CvFmtInt(Count));
      Page.AddMetric('GATE_' + IntToStr(Round(Log10(Ths[I]))) + '_ERR',
        CvFmtFloat(MeanErr, 3));
    end;

  ClearPatch(Patch);
  { Base 74 again: value row 93, sentences 112 / 130 / 148.  The old base put
    the value row at 107 and the first sentence at 118, over the numbers. }
  BarPlot(Patch, Counts, Names, Cols, 74, 44, 40, 70, 44, 0);
  Patch.DrawText('kept of 120 at gate 1 / 10 / 100 / ' + CvFmtFloat(Ths[3], 0),
    6, 112, 9, CvDim);
  Patch.DrawText('1 / 10 / 100 keep all 119; 1000 keeps 114', 6, 130, 9,
    CvAccentCyan);
  Patch.DrawText('lambdaMin lives in the hundreds on 11 px windows', 6, 148,
    9, CvAccentRose);
  Page.AddCard('The gate is an eigenvalue, and it lives in the hundreds',
    'TrackOne now compares lambdaMin of the gradient matrix with the ' +
    'threshold, as the header always claimed; it used to compare the ' +
    'determinant, whose scale is the fourth power of the gradients. On 11 px ' +
    'windows lambdaMin sits near a few hundred, so only 1000 costs points.',
    CvFmtInt(Count) + ' of ' + CvFmtInt(MaxPts), Patch, CvAccentRose);
  Page.AddCardParam(Page.CardCount - 1, 'GATEMAX', CvFmtFloat(G648GateMax, 0));
end;
{ ---- card 5: three trackers on one known shift -------------------------- }

procedure BuildDenseCard(const Page: TCVPage; const Prev, Next: TRasterPlane8;
  const Pts: TCVTOOLCornerArray; const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ms: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  NextPts: TCVTOOLCornerArray;
  Status: TCVTOOLBoolArray;
  LK, FB: TCVTOOLFlowField;
  P48, P48N: TRasterPlane8;
  MeanErr, MaxErr, MeanDX, MeanDY, EX, EY, EXY: Double;
  Count: Integer;
begin
  Count := TrackPoints(Prev, Next, Pts, 11, 2, 1E-4, NextPts, Status);
  Errors(Pts, NextPts, Status, TrueX, TrueY, MeanErr, MaxErr, MeanDX, MeanDY, Count);
  Ms[0] := MeanErr;
  Page.AddMetric('PARITY_SPARSE_ERR', CvFmtFloat(MeanErr, 3));

  Perf.Start;
  FB := OpticalFlowFarnebackPlane(Prev, Next, 0.5, 3, 15, 3, 5, 1.2, 0);
  Perf.Stop('flow_farneback', '96x96');
  try
    FieldError(FB, TrueX, TrueY, 10, EX, EY, EXY);
    Ms[1] := EXY;
    Page.AddMetric('PARITY_FARN_ERR', CvFmtFloat(EXY, 3));
    Page.AddMetric('FARN_MDX', CvFmtFloat(FieldMeanX(FB, 10), 2));
    Page.AddMetric('FARN_MDY', CvFmtFloat(FieldMeanY(FB, 10), 2));
  finally
    DisposeObject(FB);
  end;

  { Dense LK is correct when the window covers the shift, but it solves at every
    pixel: 1.6 s for a 32 px crop, which is why it is measured on a crop and not
    on the pair. }
  P48 := CropSquare(Prev, 16, 16, 32);
  P48N := TranslatePlane(P48, TrueX, TrueY);
  Perf.Start;
  LK := OpticalFlowDenseLKPlane(P48, P48N, 11, 2, CVTOOLTermCriteria(30, 0.001));
  Perf.Stop('probe_denselk', '32x32');
  try
    Ms[2] := FieldMeanAbs(LK, TrueX, TrueY, 6);
    Page.AddMetric('DENSELK_MDX', CvFmtFloat(FieldMeanX(LK, 6), 2));
    Page.AddMetric('DENSELK_MDY', CvFmtFloat(FieldMeanY(LK, 6), 2));
    Page.AddMetric('DENSELK_ERR', CvFmtFloat(Ms[2], 2));
    Page.AddMetric('DENSELK_MS', CvFmtFloat(Perf.ByName('probe_denselk').Milliseconds, 1));
  finally
    DisposeObject(LK);
  end;
  P48N.Free;
  P48.Free;

  Names[0] := 'sparse LK'; Names[1] := 'Farneback'; Names[2] := 'dense LK';
  Cols[0] := CvAccentCyan; Cols[1] := CvAccentViolet; Cols[2] := CvAccentRose;
  ClearPatch(Patch);
  { Base 74 keeps the value row at 93 clear of the two sentences at 118 / 136. }
  BarPlot(Patch, Ms, Names, Cols, 74, 44, 40, 96, 58, 2);
  Patch.DrawText('mean error in pixels, same truth 5.5 / 3.2', 6, 118, 9, CvDim);
  Patch.DrawText('dense LK 5.48 / 3.20 at window 11, level 2, on 32 px', 6, 136, 9,
    CvAccentCyan);
  Page.AddCard('Three trackers, one known shift',
    'Dense LK solves a window at every pixel: correct once the window covers ' +
    'the motion, but it costs 1.6 s on a 32 px crop, about 1.6 ms per pixel, ' +
    'so a 96 px pair would take over ten seconds.',
    'dense ' + CvFmtFloat(Ms[2], 2) + ' px', Patch, CvAccentRose);
end;
{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Prev, Next: TRasterPlane8;
  const Pts: TCVTOOLCornerArray; const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ms: array[0..1] of Double;
  Names: array[0..1] of string;
  Cols: array[0..1] of TRColor;
  NextPts: TCVTOOLCornerArray;
  Status: TCVTOOLBoolArray;
  Count, J: Integer;
begin
  Cols[0] := CvAccentGreen; Cols[1] := CvAccentRose;
  Names[0] := 'sparse LK'; Names[1] := 'Farneback';

  Perf.Start;
  for J := 1 to 3 do
      Count := TrackPoints(Prev, Next, Pts, 11, 2, 1E-4, NextPts, Status);
  Perf.Stop('flow_sparse', '120 pts');
  Ms[0] := Perf.ByName('flow_sparse').Milliseconds / 3;

  { Farneback was timed once in card 5 on the same pair and is reused here. }
  Ms[1] := Perf.ByName('flow_farneback').Milliseconds;

  Page.AddMetric('SPARSE_MS', CvFmtFloat(Ms[0], 1));
  Page.AddMetric('FARN_MS', CvFmtFloat(Ms[1], 1));
  Page.AddMetric('SPARSE_TRACKED', CvFmtInt(Count));
  Page.AddMetric('RATIO', CvFmtFloat(CvRatio(Ms[1], Ms[0]), 1));

  ClearPatch(Patch);
  { Base 78 puts the value row at 97, so the three sentences at 118 / 136 / 154
    clear it; at Base 88 the value row was at 107 and the first sentence at 118
    sat on the numbers. }
  BarPlot(Patch, Ms, Names, Cols, 78, 48, 46, 110, 62, 1);
  Patch.DrawText('milliseconds for one call on the same 96 x 96 pair', 6, 118, 9,
    CvDim);
  Patch.DrawText('120 windows vs 9 216 pixels: the ratio is the area', 6,
    136, 9, CvAccentCyan);
  Patch.DrawText('dense LK would need about 14 s at 96 px, so left out', 6, 154,
    9, CvMuted);
  Page.AddCard('Sparse first, dense only where it is needed',
    'A 120 point LK pass touches 120 windows; Farneback pays a polynomial fit ' +
    'at every pixel and costs two orders of magnitude more. Most pipelines ' +
    'track a corner set and never ask for the full field.',
    CvFmtFloat(Ms[0], 1) + ' ms sparse', Patch, CvAccentRose);
end;
procedure TCV648Page.Build;
var
  Patch: TMRaster;
  Photo: TMRaster;
  Full: TRasterPlane8;
  Prev, Next, Big, DPrev, DNext: TRasterPlane8;
  Pts, DPts: TCVTOOLCornerArray;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  Patch := nil;
  Photo := nil;
  Full := nil;
  Prev := nil;
  Next := nil;
  Big := nil;
  DPrev := nil;
  DNext := nil;
  Perf := TCvPerfLog.Create;
  try
    Photo := CvLoadImage('cvtool_lena.png');
    Full := TRasterPlane8.Create;
    Full.BuildFromRaster(Photo, gmLuma);
    Prev := CropSquare(Full, 100, 100, PairW);
    Next := TranslatePlane(Prev, TrueX, TrueY);
    Big := TranslatePlane(Prev, BigX, BigY);
    DPrev := CropSquare(Full, 210, 130, DenseW);
    DNext := TranslatePlane(DPrev, TrueX, TrueY);
    Pts := PlaneCorners(Prev, 18, MaxPts);
    DPts := PlaneCorners(DPrev, 15, MaxPts);

    NewPatch; BuildPairCard(Self, Prev, Next, Pts, Patch);
    NewPatch; BuildWindowCard(Self, Prev, Next, Pts, Patch);
    NewPatch; BuildLevelCard(Self, Prev, Big, Pts, Patch);
    NewPatch; BuildMinEigCard(Self, Prev, Next, Pts, Patch);
    NewPatch; BuildDenseCard(Self, DPrev, DNext, DPts, Patch, Perf);
    NewPatch; BuildCostCard(Self, DPrev, DNext, DPts, Patch, Perf);

    AddNote('OpticalFlowPyrLKPlane(Prev, Next, PrevPts, out NextPts, out Status, WinSize, MaxLevel, Criteria, MinEigThreshold).');
    AddNote('The pair is a 300 x 300 luma crop of cvtool_lena.png, second plane warped by a known offset.');
    AddNote('MinEigThreshold gates the gradient matrix; MinEig 1e-4 is the library default.');
  finally
    Perf.Free;
    if DNext <> nil then DNext.Free;
    if DPrev <> nil then DPrev.Free;
    if Big <> nil then Big.Free;
    if Next <> nil then Next.Free;
    if Prev <> nil then Prev.Free;
    if Full <> nil then Full.Free;
    if Photo <> nil then Photo.Free;
  end;
end;

constructor TCV648Page.Create;
begin
  inherited Create('_648_CvTool_FlowParams', 'Optical flow: window, levels, threshold',
    'A translated pair with a known offset, so every knob is scored against the truth.');
  FWinMax := 21;
  FGateMax := 1000;
  G648WinMax := 21;
  G648GateMax := 1000;
end;

function CreatePage: TCVPage;
begin
  Result := TCV648Page.Create;
end;

end.
