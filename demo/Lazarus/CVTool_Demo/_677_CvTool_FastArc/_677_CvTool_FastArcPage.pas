unit _677_CvTool_FastArcPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  FAST is a corner test with no pyramid, no orientation and a single
  comparison per pixel. This page measures what the pattern arc buys, what
  the threshold costs, and what non maximum suppression removes. }


{
  Ported from S:\CVTool_Demo\_677_CvTool_FastArc\CV677Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Fast;

type
  TCV677Page = class(TCVPage)
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

uses
  Windows;

function Qpc: Int64;
begin
  QueryPerformanceCounter(Result);
end;

procedure ClearPatch(const Dst: TMRaster);
var
  X, Y: Integer;
begin
  for Y := 0 to Dst.Height - 1 do
    for X := 0 to Dst.Width - 1 do
        Dst.Pixel[X, Y] := CvBgDeep;
end;

procedure BarPlot(const Dst: TMRaster; const Values: array of Double;
  const Names: array of string; const Cols: array of TRColor;
  const Base, Height, FirstX, StepX, BarW: Integer; const Digits: Integer);
var
  I, HH, X, Y, X1: Integer;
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
      for Y := Base - HH to Base do
        for X := X1 to X1 + BarW - 1 do
          if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
              Dst.Pixel[X, Y] := Cols[I];
      Dst.DrawText(Names[I], X1, Base + 7, 9, CvMuted);
      if Digits >= 0 then
          Dst.DrawText(CvFmtFloat(Values[I], Digits), X1, Base + 19, 9, CvDim);
    end;
end;

procedure FillBox(const P: TRasterPlane8; const X0, Y0, W, H: Integer;
  const V: Byte);
var
  X, Y: Integer;
begin
  for Y := Y0 to Y0 + H - 1 do
    for X := X0 to X0 + W - 1 do
      if (X >= 0) and (Y >= 0) and (X < P.Width) and (Y < P.Height) then
          P.Pixel[X, Y] := V;
end;

procedure FillDisc(const P: TRasterPlane8; const CX, CY, R: Integer;
  const V: Byte);
var
  X, Y: Integer;
begin
  for Y := CY - R to CY + R do
    for X := CX - R to CX + R do
      if (X >= 0) and (Y >= 0) and (X < P.Width) and (Y < P.Height) then
        if Sqr(X - CX) + Sqr(Y - CY) <= R * R then
            P.Pixel[X, Y] := V;
end;

{ A frame with three boxes, a bar and a small disc: corners of several kinds. }
function Scene: TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(120, 90, 25);
  FillBox(Result, 10, 12, 22, 22, 225);
  FillBox(Result, 52, 10, 14, 30, 200);
  FillBox(Result, 88, 14, 20, 12, 235);
  FillBox(Result, 22, 58, 34, 8, 190);
  FillDisc(Result, 88, 62, 11, 215);
end;

{ Three boxes at very different contrast, for the threshold sweep. }
function ThresholdScene: TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(120, 90, 25);
  FillBox(Result, 10, 10, 20, 20, 225);   { contrast 200 }
  FillBox(Result, 52, 10, 20, 20, 60);    { contrast 35 }
  FillBox(Result, 92, 10, 20, 20, 38);    { contrast 13 }
  FillBox(Result, 20, 56, 24, 10, 205);
  FillDisc(Result, 84, 62, 14, 215);
end;

{ One frame split in two: a box on the left, a disc on the right. }
function CurveScene: TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(120, 90, 25);
  FillBox(Result, 10, 26, 30, 30, 225);
  FillDisc(Result, 85, 45, 16, 225);
end;

function NearestKey(const Keys: TCVTOOLKeyPointArray; const X, Y: Double): Integer;
var
  I: Integer;
  D, Best: Double;
begin
  Result := -1;
  Best := 1E18;
  for I := 0 to High(Keys) do
    begin
      D := Sqr(Keys[I].X - X) + Sqr(Keys[I].Y - Y);
      if D < Best then
        begin
          Best := D;
          Result := I;
        end;
    end;
end;

{ ---- card 1: the pattern arc ------------------------------------------- }

procedure BuildPatternCard(const Page: TCVPage; const Patch: TMRaster);
var
  A: TRasterPlane8;
  K9, K7, K5: TCVTOOLKeyPointArray;
begin
  A := Scene;
  K9 := FastDetectPlane(A, 10, True, fpFast9_16);
  K7 := FastDetectPlane(A, 10, True, fpFast7_12);
  K5 := FastDetectPlane(A, 10, True, fpFast5_8);

  Page.AddMetric('N_FAST9', CvFmtInt(Length(K9)));
  Page.AddMetric('N_FAST7', CvFmtInt(Length(K7)));
  Page.AddMetric('N_FAST5', CvFmtInt(Length(K5)));

  ClearPatch(Patch);
  Patch.DrawText('same 120x90 frame, same threshold 10', 6, 10, 9, CvMuted);
  Patch.DrawText('FAST9, nine in a row of sixteen', 6, 30, 9, CvDim);
  Patch.DrawText('FAST7, seven in a row of twelve', 6, 44, 9, CvDim);
  Patch.DrawText('FAST5, five in a row of eight', 6, 58, 9, CvDim);
  Patch.DrawText('counts: ' + CvFmtInt(Length(K9)) + ', ' + CvFmtInt(Length(K7)) +
    ', ' + CvFmtInt(Length(K5)), 6, 80, 9, CvAccentCyan);
  Patch.DrawText('a shorter arc asks less of the', 6, 102, 9, CvMuted);
  Patch.DrawText('contrast, so more pixels qualify', 6, 116, 9, CvMuted);
  Patch.DrawText('FAST5 is the cheap one, and it shows', 6, 138, 9, CvDim);
  Page.AddCard('The arc is the whole test',
    'Shortening the arc from nine to five loosens the corner and finds more of them.',
    CvFmtInt(Length(K9)) + ' / ' + CvFmtInt(Length(K7)) + ' / ' +
    CvFmtInt(Length(K5)), Patch, CvAccentCyan);
end;

{ ---- card 2: the threshold -------------------------------------------- }

var
  GLiveThreshold: Integer = 10;
  { Gate used by the score card. Its whole point is that a corner under the gate
    is never scored, so the number is the knob. }
  G677ScoreT: Integer = 5;

procedure BuildThresholdCard(const Page: TCVPage; const Patch: TMRaster);
var
  A: TRasterPlane8;
  K, KLive: TCVTOOLKeyPointArray;
  T: array[0..3] of Integer;
  Vals: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  I: Integer;
begin
  T[0] := 5; T[1] := 15; T[2] := 30; T[3] := 50;
  A := ThresholdScene;
  for I := 0 to 3 do
    begin
      K := FastDetectPlane(A, T[I], True, fpFast9_16);
      Vals[I] := Length(K);
      Names[I] := 'T ' + CvFmtInt(T[I]);
      Cols[I] := CvAccentRose;
      Page.AddMetric('N_T' + CvFmtInt(T[I]), CvFmtInt(Length(K)));
    end;

  KLive := FastDetectPlane(A, GLiveThreshold, True, fpFast9_16);
  Page.AddMetric('N_LIVE', CvFmtInt(Length(KLive)));
  Page.AddMetric('LIVE_T', CvFmtInt(GLiveThreshold));

  ClearPatch(Patch);
  Patch.DrawText('three boxes of contrast 200, 35, 13', 6, 10, 9, CvMuted);
  Patch.DrawText('a pixel joins the arc when it is', 6, 28, 9, CvDim);
  Patch.DrawText('above the centre by more than the', 6, 42, 9, CvDim);
  Patch.DrawText('threshold, nine times in a row', 6, 56, 9, CvDim);
  Patch.DrawText('live T ' + CvFmtInt(GLiveThreshold) + ' keeps ' +
    CvFmtInt(Length(KLive)) + '   (edit THRESH, APPLY)', 6, 70, 9, CvAccentLime);
  Patch.DrawText('T 5 keeps ' + CvFmtFloat(Vals[0], 0) + ', T 15 keeps ' +
    CvFmtFloat(Vals[1], 0), 6, 84, 9, CvAccentCyan);
  Patch.DrawText('T 30 ' + CvFmtFloat(Vals[2], 0) + ', T 50 ' +
    CvFmtFloat(Vals[3], 0) + ': the middle box goes', 6, 96, 9, CvAccentCyan);
  BarPlot(Patch, Vals, Names, Cols, 138, 24, 26, 76, 52, 0);
  Page.AddCard('The threshold is a contrast gate',
    'Each box dies at its own contrast: 13, then 35, then only the bright one is left.',
    CvFmtFloat(Vals[0], 0) + ' down to ' + CvFmtFloat(Vals[3], 0), Patch,
    CvAccentRose);
end;
{ ---- card 3: suppression ----------------------------------------------- }

procedure BuildNmsCard(const Page: TCVPage; const Patch: TMRaster);
var
  A: TRasterPlane8;
  KRaw, KSup: TCVTOOLKeyPointArray;
  I, J, Pairs: Integer;
begin
  A := Scene;
  KRaw := FastDetectPlane(A, 10, False, fpFast9_16);
  KSup := FastDetectPlane(A, 10, True, fpFast9_16);

  { Pairs of kept corners a single pixel apart: a cluster that survived. }
  Pairs := 0;
  for I := 0 to High(KSup) - 1 do
    for J := I + 1 to High(KSup) do
      if (Abs(KSup[J].X - KSup[I].X) <= 1) and (Abs(KSup[J].Y - KSup[I].Y) <= 1) then
          Inc(Pairs);

  Page.AddMetric('RAW_COUNT', CvFmtInt(Length(KRaw)));
  Page.AddMetric('NMS_COUNT', CvFmtInt(Length(KSup)));
  Page.AddMetric('REMOVED', CvFmtInt(Length(KRaw) - Length(KSup)));
  Page.AddMetric('KEPT_PAIRS_1PX', CvFmtInt(Pairs));

  ClearPatch(Patch);
  Patch.DrawText('raw pass versus suppressed pass', 6, 10, 9, CvMuted);
  Patch.DrawText('raw ' + CvFmtInt(Length(KRaw)) + ' pixels, kept ' +
    CvFmtInt(Length(KSup)), 6, 30, 9, CvDim);
  Patch.DrawText('the suppressor keeps a pixel only when', 6, 52, 9, CvMuted);
  Patch.DrawText('no neighbour scores strictly higher', 6, 66, 9, CvMuted);
  Patch.DrawText('along a corner the scores tie pixel for', 6, 88, 9, CvDim);
  Patch.DrawText('pixel, so no neighbour is higher:', 6, 102, 9, CvDim);
  Patch.DrawText(CvFmtInt(Pairs) + ' kept pairs still one pixel apart', 6, 122, 9,
    CvAccentRose);
  Patch.DrawText('the module header says plateaus are', 6, 136, 9, CvDim);
  Patch.DrawText('dropped; they are kept whole', 6, 150, 9, CvAccentRose);
  Page.AddCard('Suppression cannot break a tie',
    'Equal neighbours all survive, so one corner still returns a run of pixels.',
    CvFmtInt(Length(KRaw)) + ' to ' + CvFmtInt(Length(KSup)), Patch,
    CvAccentRose);
end;
{ ---- card 4: what the score measures ------------------------------------ }

procedure BuildScoreCard(const Page: TCVPage; const Patch: TMRaster);
var
  A: TRasterPlane8;
  K: TCVTOOLKeyPointArray;
  I, IA, IB, IC, SMin, SMax: Integer;
begin
  A := ThresholdScene;
  K := FastDetectPlane(A, G677ScoreT, True, fpFast9_16);

  SMin := MaxInt; SMax := 0;
  for I := 0 to High(K) do
    begin
      if Round(K[I].Response) < SMin then
          SMin := Round(K[I].Response);
      if Round(K[I].Response) > SMax then
          SMax := Round(K[I].Response);
    end;
  if Length(K) = 0 then
      SMin := 0;

  IA := NearestKey(K, 10, 10);
  IB := NearestKey(K, 52, 10);
  IC := NearestKey(K, 92, 10);

  Page.AddMetric('SCORE_C200', CvFmtInt(Round(K[IA].Response)));
  Page.AddMetric('SCORE_C35', CvFmtInt(Round(K[IB].Response)));
  Page.AddMetric('SCORE_C13', CvFmtInt(Round(K[IC].Response)));
  Page.AddMetric('SCORE_MIN', CvFmtInt(SMin));
  Page.AddMetric('SCORE_MAX', CvFmtInt(SMax));
  Page.AddMetric('KEYS_T5', CvFmtInt(Length(K)));

  ClearPatch(Patch);
  Patch.DrawText('score of a corner with a known contrast', 6, 10, 9, CvMuted);
  Patch.DrawText('contrast 200 reports ' +
    CvFmtInt(Round(K[IA].Response)), 6, 30, 9, CvAccentCyan);
  Patch.DrawText('contrast 35  reports ' +
    CvFmtInt(Round(K[IB].Response)), 6, 44, 9, CvAccentCyan);
  Patch.DrawText('contrast 13  reports ' +
    CvFmtInt(Round(K[IC].Response)), 6, 58, 9, CvAccentCyan);
  Patch.DrawText('one less than the contrast: the score', 6, 80, 9, CvDim);
  Patch.DrawText('is the arc contrast, not a strength', 6, 94, 9, CvDim);
  Patch.DrawText('ranking of the corner', 6, 108, 9, CvDim);
  Patch.DrawText('a corner below the gate is not scored', 6, 130, 9, CvMuted);
  Patch.DrawText('low, it is dropped before the score runs', 6, 144, 9, CvMuted);
  Page.AddCard('The score is the arc contrast',
    'Range 13 to 200 tracks the contrast of the shape, one grey level below it. ' +
    'Gate T ' + CvFmtInt(G677ScoreT) + ' decides which corners are scored at all: ' +
    'raise it past a shape contrast and that corner simply disappears.',
    CvFmtInt(SMin) + ' to ' + CvFmtInt(SMax), Patch, CvAccentCyan);
end;
{ ---- card 5: what counts as a corner ----------------------------------- }

procedure BuildShapeCard(const Page: TCVPage; const Patch: TMRaster);
var
  A: TRasterPlane8;
  K: TCVTOOLKeyPointArray;
  I, Left, Right: Integer;
begin
  A := CurveScene;
  K := FastDetectPlane(A, 10, True, fpFast9_16);
  Left := 0; Right := 0;
  for I := 0 to High(K) do
    if K[I].X < 60 then
        Inc(Left)
    else
        Inc(Right);

  Page.AddMetric('BOX_HALF', CvFmtInt(Left));
  Page.AddMetric('DISC_HALF', CvFmtInt(Right));
  Page.AddMetric('TOTAL', CvFmtInt(Length(K)));

  ClearPatch(Patch);
  Patch.DrawText('left half: one square, right: one disc', 6, 10, 9, CvMuted);
  Patch.DrawText('the square, four sharp corners, gives', 6, 32, 9, CvDim);
  Patch.DrawText(CvFmtInt(Left) + ' pixels, about six per corner', 6, 46, 9,
    CvAccentCyan);
  Patch.DrawText('the disc, one smooth rim, gives', 6, 68, 9, CvDim);
  Patch.DrawText(CvFmtInt(Right) + ' pixels along the whole rim', 6, 82, 9,
    CvAccentRose);
  Patch.DrawText('FAST wants a bright arc, and a smooth', 6, 104, 9, CvMuted);
  Patch.DrawText('rim never bends hard enough along nine', 6, 118, 9, CvMuted);
  Patch.DrawText('pixels to make one', 6, 132, 9, CvMuted);
  Patch.DrawText('sharpness, not curvature, is the key', 6, 152, 9, CvDim);
  Page.AddCard('A corner is an arc, not an angle',
    'A right angle makes an arc; a smooth rim barely does, whatever its curvature.',
    CvFmtInt(Left) + ' vs ' + CvFmtInt(Right), Patch, CvAccentCyan);
end;

{ ---- card 6: cost ------------------------------------------------------ }

procedure BuildCostCard(const Page: TCVPage; const Patch: TMRaster);
var
  A, B: TRasterPlane8;
  K: TCVTOOLKeyPointArray;
  I, R, Reps: Integer;
  T0, Freq: Int64;
  Vals: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  NS: Double;
begin
  A := Scene;
  B := TRasterPlane8.Create;
  B.SetSize(240, 180, 25);
  FillBox(B, 20, 24, 44, 44, 225);
  FillBox(B, 104, 20, 28, 60, 200);
  FillDisc(B, 176, 124, 22, 215);

  Reps := 20;
  QueryPerformanceFrequency(Freq);
  FastDetectPlane(A, 10, True, fpFast9_16);

  Vals[0] := 1E9;
  for R := 1 to Reps do
    begin
      T0 := Qpc;
      K := FastDetectPlane(A, 10, True, fpFast9_16);
      T0 := Qpc - T0;
      Vals[0] := Math.Min(Vals[0], T0 * 1000 / Freq);
    end;
  Names[0] := 'nms on';

  Vals[1] := 1E9;
  for R := 1 to Reps do
    begin
      T0 := Qpc;
      K := FastDetectPlane(A, 10, False, fpFast9_16);
      T0 := Qpc - T0;
      Vals[1] := Math.Min(Vals[1], T0 * 1000 / Freq);
    end;
  Names[1] := 'nms off';

  Vals[2] := 1E9;
  for I := 1 to 3 do
    begin
      T0 := Qpc;
      K := FastDetectPlane(B, 10, True, fpFast9_16);
      T0 := Qpc - T0;
      Vals[2] := Math.Min(Vals[2], T0 * 1000 / Freq);
    end;
  Names[2] := '240x180';

  NS := Vals[0] * 1000000 / (A.Width * A.Height);
  Page.AddMetric('MS_120X90', CvFmtFloat(Vals[0], 3));
  Page.AddMetric('MS_NO_NMS', CvFmtFloat(Vals[1], 3));
  Page.AddMetric('MS_240X180', CvFmtFloat(Vals[2], 3));
  Page.AddMetric('NS_PER_PIXEL', CvFmtFloat(NS, 1));

  Cols[0] := CvAccentGreen;
  Cols[1] := CvAccentBlue;
  Cols[2] := CvAccentRose;

  ClearPatch(Patch);
  Patch.DrawText('milliseconds, best of many runs', 6, 10, 9, CvMuted);
  Patch.DrawText('the test walks pixels, not keypoints,', 6, 26, 9, CvDim);
  Patch.DrawText('so the cost is the frame size times', 6, 40, 9, CvDim);
  Patch.DrawText('a few comparisons', 6, 54, 9, CvDim);
  Patch.DrawText(CvFmtFloat(NS, 0) + ' ns per pixel at 120x90', 6, 76, 9,
    CvAccentCyan);
  BarPlot(Patch, Vals, Names, Cols, 138, 30, 26, 96, 58, 3);
  Page.AddCard('FAST is the cheapest corner test',
    'One pass over the frame and a fixed arc test: no pyramid, no orientation.',
    CvFmtFloat(NS, 0) + ' ns/px', Patch, CvAccentGreen);
end;

procedure TCV677Page.Build;
var
  Patch: TMRaster;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
  end;

begin
  GLiveThreshold := StrToIntDef(ParamValue('THRESH'), 10);
  if GLiveThreshold < 1 then GLiveThreshold := 1;
  if GLiveThreshold > 120 then GLiveThreshold := 120;

  NewPatch; BuildPatternCard(Self, Patch);
  NewPatch; BuildThresholdCard(Self, Patch);
  NewPatch; BuildNmsCard(Self, Patch);
  NewPatch; BuildScoreCard(Self, Patch);
  NewPatch; BuildShapeCard(Self, Patch);
  NewPatch; BuildCostCard(Self, Patch);

  AddNote('Every FAST key carries Size 7, Angle -1 and Octave 0: the detector ' +
    'measures a position and a contrast, nothing else.');
  AddNote('Non maximum suppression uses a strictly greater test, so a plateau ' +
    'of equal scores survives whole - the opposite of what the unit header says.');
  AddNote('Response is the arc contrast minus one, not a strength score: a ' +
    'corner weaker than the threshold is dropped before it is ever measured.');
  { The gate knob sits under card 2, right below the image it changes. }
    AddCardParam(0, 'THRESH', CvFmtInt(GLiveThreshold));
    AddCardParam(1, 'THRESH', CvFmtInt(GLiveThreshold));
    AddCardParam(2, 'THRESH', CvFmtInt(GLiveThreshold));
    AddCardParam(4, 'THRESH', CvFmtInt(GLiveThreshold));
    AddCardParam(5, 'THRESH', CvFmtInt(GLiveThreshold));
    AddCardParam(3, 'SCORET', CvFmtInt(G677ScoreT));

end;

procedure TCV677Page.CardParamChanged(const Index: Integer; const Name: string);
begin
  if SameText(Name, 'THRESH') then
      SetParam(Name, CardParamByName(Index, Name))
  else if SameText(Name, 'SCORET') then
      G677ScoreT := EnsureRange(StrToIntDef(CardParamByName(Index, 'SCORET'), 5), 1, 60);
end;

constructor TCV677Page.Create;
begin
  inherited Create('_677_CvTool_FastArc',
    'FAST: the arc, the gate, the suppression',
    'What nine bright pixels in a row buy, and what they cost.');
end;

function CreatePage: TCVPage;
begin
  Result := TCV677Page.Create;
end;

end.
