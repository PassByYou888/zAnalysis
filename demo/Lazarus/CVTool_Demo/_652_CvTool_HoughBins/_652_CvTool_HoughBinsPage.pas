unit _652_CvTool_HoughBinsPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  The Hough transform is a vote table: rho resolution, theta resolution and the
  vote floor are the three knobs. This page draws five lines at known, off grid
  angles and reads each knob off what comes back - how many peaks, and how far
  the reported angles sit from the truth. }


{
  Ported from S:\CVTool_Demo\_652_CvTool_HoughBins\CV652Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Hough;

type
  TCV652Page = class(TCVPage)
  private
    FRhoMax: Integer;
    FFloorMax: Integer;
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
  G652RhoMax: Integer;
  G652FloorMax: Integer;
  { Stroke width of the five probe lines. 1 collapses the ridge to a dot, which
    is what the ridge card is about. }
  G652Stroke: Integer = 3;

procedure TCV652Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'RHOMAX') then
    begin
      FRhoMax := EnsureRange(StrToIntDef(V, 8), 2, 24);
      G652RhoMax := FRhoMax;
    end
  else if SameText(Name, 'FLOORMAX') then
    begin
      FFloorMax := EnsureRange(StrToIntDef(V, 200), 80, 400);
      G652FloorMax := FFloorMax;
    end
  else if SameText(Name, 'STROKEW') then
      G652Stroke := EnsureRange(StrToIntDef(V, 3), 1, 15);
end;

const
  BoardW = 320;
  BoardH = 240;
  Pi = 3.14159265358979323846;
  MaxLinesCap = 200;
  NearDeg = 1.5;

{ The five strokes, deliberately not multiples of ten. }
var
  TruthDeg: array[0..4] of Double;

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

procedure BlitMask(const Dst: TMRaster; const Src: TRasterPlane8;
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
      if Digits >= 0 then
          Dst.DrawText(CvFmtFloat(Values[I], Digits), X1, Base + 19, 9, CvDim);
    end;
end;

{ Direction of the line, folded into [0, 180): the normal angle plus 90. }
function DirOf(const ThetaRad: Double): Double;
begin
  Result := ThetaRad * 180 / Pi + 90;
  while Result >= 180 do
      Result := Result - 180;
  while Result < 0 do
      Result := Result + 180;
end;

{ Smallest absolute fold between two directions. }
function DirDelta(const A, B: Double): Double;
begin
  Result := Abs(A - B);
  if Result > 90 then
      Result := 180 - Result;
end;

{ Distance from a reported normal to the closest true direction. }
function NearestTruth(const ThetaRad: Double): Double;
var
  K: Integer;
  D: Double;
begin
  Result := 1000;
  for K := 0 to 4 do
    begin
      D := DirDelta(DirOf(ThetaRad), TruthDeg[K]);
      if D < Result then
          Result := D;
    end;
end;

{ ---- the board ---------------------------------------------------------- }

{ Thick line through the centre at Deg degrees, measured from the X axis with
  Y growing downwards. }
procedure DrawLineDeg(const P: TRasterPlane8; const CX, CY, Len: Integer;
  const Deg: Double; const Thick: Integer);
var
  DX, DY, PX, PY, I, K: Integer;
  CS, SN: Double;
begin
  CS := Cos(Deg * Pi / 180);
  SN := Sin(Deg * Pi / 180);
  for I := -(Len div 2) to Len div 2 do
    begin
      PX := Round(CX + I * CS);
      PY := Round(CY + I * SN);
      for K := -(Thick div 2) to Thick div 2 do
        begin
          DX := PX - Round(K * SN);
          DY := PY + Round(K * CS);
          if (DX >= 0) and (DX < P.Width) and (DY >= 0) and (DY < P.Height) then
              P.Pixel[DX, DY] := 255;
        end;
    end;
end;

procedure BuildLines(const P: TRasterPlane8);
var
  I: Integer;
begin
  P.SetSize(BoardW, BoardH, 0);
  for I := 0 to 4 do
      DrawLineDeg(P, 160, 120, 200, TruthDeg[I], G652Stroke);
end;

{ ---- card 1: the five lines ---------------------------------------------- }

procedure BuildBaseCard(const Page: TCVPage; const Board: TRasterPlane8;
  const Patch: TMRaster);
var
  Lines: TCVTOOLLinePolarArray;
  Best, E: Double;
  I, N: Integer;
begin
  Lines := HoughLinesPlane(Board, 1, 0.0349, 120, MaxLinesCap, 0, Pi);
  N := Length(Lines);
  Page.AddMetric('LINES_FOUND', CvFmtInt(N));
  Best := 1000;
  for I := 0 to High(Lines) do
    begin
      E := NearestTruth(Lines[I].Theta);
      if E < Best then
          Best := E;
    end;
  if Best > 999 then
      Best := 0;
  Page.AddMetric('BEST_ERR', CvFmtFloat(Best, 2));
  if N > 0 then
      Page.AddMetric('BEST_RHO', CvFmtFloat(Lines[0].Rho, 1));

  ClearPatch(Patch);
  BlitMask(Patch, Board, 6, 6, 210, 158);
  Patch.DrawText('0/22/47/68/113', 222, 12, 9, CvMuted);
  Patch.DrawText('rho 1, theta 2 deg', 222, 26, 9, CvDim);
  Patch.DrawText(CvFmtInt(N) + ' peaks over 120', 222, 48, 9, CvAccentCyan);
  for I := 0 to Min(N, 3) - 1 do
      Patch.DrawText(CvFmtFloat(DirOf(Lines[I].Theta), 0) + ' deg, r' +
        CvFmtFloat(Lines[I].Rho, 0), 222, 70 + I * 16, 9, CvAccentGreen);
  Patch.DrawText('theta is the normal', 222, 132, 9, CvDim);
  Patch.DrawText('add 90 for the line', 222, 146, 9, CvDim);
  Page.AddCard('A line is a peak in a vote table',
    'Every ink pixel votes for all lines through it, binned by normal angle ' +
    'and distance from the origin. Peaks above the floor come back as (rho, ' +
    'theta) pairs, theta being the normal of the line, not its direction.',
    CvFmtInt(N) + ' peaks', Patch, CvAccentBlue);
end;

{ ---- card 2: rho step --------------------------------------------------- }

procedure BuildRhoCard(const Page: TCVPage; const Board: TRasterPlane8;
  const Patch: TMRaster);
var
  Steps: array[0..3] of Double;
  Near: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  Lines: TCVTOOLLinePolarArray;
  I, J, N: Integer;
begin
  Steps[0] := 1; Steps[1] := 2; Steps[2] := 4; Steps[3] := G652RhoMax;
  Cols[0] := CvAccentLime; Cols[1] := CvAccentGreen;
  Cols[2] := CvAccent; Cols[3] := CvAccentRose;
  for I := 0 to 3 do
    begin
      Lines := HoughLinesPlane(Board, Steps[I], 0.0349, 120, MaxLinesCap, 0, Pi);
      N := 0;
      for J := 0 to High(Lines) do
        if NearestTruth(Lines[J].Theta) <= 3 then
            Inc(N);
      Near[I] := N;
      Names[I] := 'rho ' + CvFmtFloat(Steps[I], 0);
      Page.AddMetric('RHO' + IntToStr(Round(Steps[I])) + '_NEAR', CvFmtInt(N));
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Near, Names, Cols, 82, 58, 26, 82, 58, 0);
  Patch.DrawText('peaks within 3 deg of a true line, rho 1 / 2 / 4 / ' +
    CvFmtFloat(Steps[3], 0), 4, 126, 9, CvDim);
  Patch.DrawText('theta held at 2 deg, floor 120, same five strokes', 4, 140, 9,
    CvAccentCyan);
  Page.AddCard('Rho packs votes into fatter cells',
    'A fine rho splits the three rows of a thick stroke across three distance ' +
    'bins, so each bin holds fewer votes. A coarse rho packs those rows into ' +
    'one cell, the peak clears the floor over a wider band of angles, and more ' +
    'theta cells then count as separate peaks.',
    CvFmtFloat(Near[0], 0) + ' -> ' + CvFmtFloat(Near[3], 0) + ' peaks', Patch,
    CvAccentGreen);
  Page.AddCardParam(Page.CardCount - 1, 'RHOMAX', IntToStr(G652RhoMax));
end;

{ ---- card 3: theta step -------------------------------------------------- }

procedure BuildThetaCard(const Page: TCVPage; const Patch: TMRaster);
var
  Steps: array[0..3] of Double;
  Err: array[0..3] of Double;
  Votes: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  Lines: TCVTOOLLinePolarArray;
  Probe: TRasterPlane8;
  I, J, BestI: Integer;
  BestV: Integer;
  E: Double;
begin
  Steps[0] := 1; Steps[1] := 2; Steps[2] := 5; Steps[3] := 10;
  Cols[0] := CvAccentLime; Cols[1] := CvAccentGreen;
  Cols[2] := CvAccent; Cols[3] := CvAccentRose;

  { One hairline at 37 degrees on an empty board: no ridge, no neighbours, so
    the only thing left that can move the reported angle is the bin grid. }
  Probe := TRasterPlane8.Create;
  try
    Probe.SetSize(BoardW, BoardH, 0);
    DrawLineDeg(Probe, 160, 120, 200, 37, 1);
    for I := 0 to 3 do
      begin
        Lines := HoughLinesPlane(Probe, 1, Steps[I] * Pi / 180, 60, MaxLinesCap,
          0, Pi);
        BestI := -1; BestV := 0;
        for J := 0 to High(Lines) do
          if Lines[J].Accumulator > BestV then
            begin
              BestV := Lines[J].Accumulator;
              BestI := J;
            end;
        if BestI < 0 then
            E := 0
        else
            E := DirDelta(DirOf(Lines[BestI].Theta), 37);
        Err[I] := E;
        Votes[I] := BestV;
        Names[I] := 'theta ' + CvFmtFloat(Steps[I], 0);
        Page.AddMetric('THETA' + IntToStr(Round(Steps[I])) + '_ERR', CvFmtFloat(E, 2));
        Page.AddMetric('THETA' + IntToStr(Round(Steps[I])) + '_VOTES', CvFmtInt(BestV));
        if BestI >= 0 then
            Page.AddMetric('THETA' + IntToStr(Round(Steps[I])) + '_RAW', CvFmtFloat(Lines[BestI].Theta * 180 / Pi, 1));
      end;
  finally
    Probe.Free;
  end;

  ClearPatch(Patch);
  BarPlot(Patch, Votes, Names, Cols, 82, 58, 26, 82, 62, 0);
  Patch.DrawText('votes of the strongest peak, one hairline at 37 deg', 4, 126,
    9, CvDim);
  Patch.DrawText('error ' + CvFmtFloat(Err[0], 2) + ' / ' + CvFmtFloat(Err[1], 2) +
    ' / ' + CvFmtFloat(Err[2], 2) + ' / ' + CvFmtFloat(Err[3], 2) + ' deg', 4,
    140, 9, CvAccentCyan);
  Page.AddCard('A coarse theta splits the votes',
    'The grid also decides how a stroke is shared between cells. At 37 degrees ' +
    'the normal sits on a one degree cell and collects most of the votes; at ' +
    'five degrees it straddles two cells, each ends below the floor of 60, and ' +
    'the stroke vanishes from the list rather than being rounded.',
    CvFmtFloat(Votes[0], 0) + ' -> ' + CvFmtFloat(Votes[3], 0) + ' votes', Patch,
    CvAccent);
end;
{ ---- card 4: the vote floor --------------------------------------------- }

procedure BuildFloorCard(const Page: TCVPage; const Board: TRasterPlane8;
  const Patch: TMRaster);
var
  Floors: array[0..3] of Integer;
  Found: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  Lines: TCVTOOLLinePolarArray;
  I: Integer;
begin
  Floors[0] := 60; Floors[1] := 100; Floors[2] := 120; Floors[3] := G652FloorMax;
  Cols[0] := CvAccentLime; Cols[1] := CvAccentGreen;
  Cols[2] := CvAccent; Cols[3] := CvAccentRose;
  for I := 0 to 3 do
    begin
      Lines := HoughLinesPlane(Board, 1, 0.0349, Floors[I], MaxLinesCap, 0, Pi);
      Found[I] := Length(Lines);
      Names[I] := IntToStr(Floors[I]);
      Page.AddMetric('FLOOR' + IntToStr(Floors[I]), CvFmtInt(Round(Found[I])));
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Found, Names, Cols, 82, 58, 26, 82, 58, 0);
  Patch.DrawText('peaks kept at a vote floor of 60 / 100 / 120 / ' +
    IntToStr(Floors[3]), 4, 126, 9, CvDim);
  Patch.DrawText('rho 1, theta 2 deg, two hundred lines allowed', 4, 140, 9,
    CvAccentCyan);
  Page.AddCard('The floor decides what counts',
    'A three pixel stroke gathers about 200 votes along its true peak and a ' +
    'train of weaker peaks either side. A floor of 60 keeps that train, a floor ' +
    'of 200 keeps only peaks a whole stroke strong - the count falls because the ' +
    'neighbours were never separate lines.',
    CvFmtFloat(Found[0], 0) + ' -> ' + CvFmtFloat(Found[3], 0) + ' peaks', Patch,
    CvAccentRose);
  Page.AddCardParam(Page.CardCount - 1, 'FLOORMAX', IntToStr(G652FloorMax));
end;

{ ---- card 5: the ridge ------------------------------------------------- }

procedure BuildRidgeCard(const Page: TCVPage; const Board: TRasterPlane8;
  const Patch: TMRaster);
var
  Lines: TCVTOOLLinePolarArray;
  Pen: TCvPen;
  I, X, Near0, MaxV: Integer;
  D, T: Double;
begin
  Lines := HoughLinesPlane(Board, 1, 0.0349, 60, MaxLinesCap, 0, Pi);
  { How many peaks sit inside a six degree window around the stroke drawn at
    zero degrees, and how strong the strongest one is. }
  Near0 := 0; MaxV := 0;
  for I := 0 to High(Lines) do
    if DirDelta(DirOf(Lines[I].Theta), 0) <= 6 then
      begin
        Inc(Near0);
        if Lines[I].Accumulator > MaxV then
            MaxV := Lines[I].Accumulator;
      end;
  Page.AddMetric('RIDGE_PEAKS', CvFmtInt(Near0));
  Page.AddMetric('RIDGE_VOTES', CvFmtInt(MaxV));
  Page.AddMetric('ALL_PEAKS', CvFmtInt(Length(Lines)));

  ClearPatch(Patch);
  BlitMask(Patch, Board, 6, 6, 210, 158);
  Pen := TCvPen.Create(Patch);
  try
    { Mark the zero degree stroke in the thumbnail as the probe stroke. }
    Pen.Line(6, 6 + 120 * 158 / BoardH, 6 + 210, 6 + 120 * 158 / BoardH,
      CvAccentRose, 1);
    Pen.Finish;
  finally
    Pen.Free;
  end;
  Patch.DrawText('rose = probe', 222, 12, 9, CvMuted);
  Patch.DrawText(CvFmtInt(Near0) + ' peaks in 6 deg', 222, 30, 9,
    CvAccentGreen);
  Patch.DrawText('strongest vote ' + CvFmtInt(MaxV), 222, 46, 9, CvAccentCyan);
  Patch.DrawText('table holds ' + CvFmtInt(Length(Lines)), 222, 62, 9,
    CvAccentRose);
  Patch.DrawText('rho 1 px, theta 2 deg', 222, 120, 9, CvDim);
  Patch.DrawText('floor 60 votes', 222, 134, 9, CvDim);
  Page.AddCard('A thick stroke is a ridge, not a dot',
    'Stroke width ' + IntToStr(G652Stroke) + ' px: that many neighbouring rho ' +
    'rows all vote, and the votes leak into the angle bins either side. One ' +
    'stroke therefore comes back as a train of peaks; counting them is the ' +
    'honest way to read the table. At width 1 the train collapses to a dot.',
    CvFmtInt(Near0) + ' peaks per stroke', Patch, CvAccentViolet);
  Page.AddCardParam(Page.CardCount - 1, 'STROKEW', IntToStr(G652Stroke));
end;

{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Board: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ms: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  Lines: TCVTOOLLinePolarArray;
  I, J: Integer;
begin
  Names[0] := 'theta 1'; Names[1] := 'theta 5'; Names[2] := 'rho 4';
  Cols[0] := CvAccentGreen; Cols[1] := CvAccent; Cols[2] := CvAccentRose;

  Perf.Start;
  for J := 1 to 3 do
      Lines := HoughLinesPlane(Board, 1, 0.01745, 120, MaxLinesCap, 0, Pi);
  Perf.Stop('cost_theta1', 'votes');
  Ms[0] := Perf.ByName('cost_theta1').Milliseconds / 3;

  Perf.Start;
  for J := 1 to 3 do
      Lines := HoughLinesPlane(Board, 1, 0.0873, 120, MaxLinesCap, 0, Pi);
  Perf.Stop('cost_theta5', 'votes');
  Ms[1] := Perf.ByName('cost_theta5').Milliseconds / 3;

  Perf.Start;
  for J := 1 to 3 do
      Lines := HoughLinesPlane(Board, 4, 0.01745, 120, MaxLinesCap, 0, Pi);
  Perf.Stop('cost_rho4', 'votes');
  Ms[2] := Perf.ByName('cost_rho4').Milliseconds / 3;

  for I := 0 to 2 do
      Page.AddMetric('COST_' + IntToStr(I) + '_MS', CvFmtFloat(Ms[I], 2));

  ClearPatch(Patch);
  BarPlot(Patch, Ms, Names, Cols, 82, 58, 46, 92, 58, 2);
  Patch.DrawText('ms per call, three calls averaged, on 320 x 240', 4, 126, 9, CvDim);
  Patch.DrawText('every ink pixel votes once per theta bin', 4, 140, 9,
    CvAccentCyan);
  Page.AddCard('Cost is pixels times angle bins',
    'The table is filled by walking every ink pixel and every theta bin, so the ' +
    'angle step sets the work directly. Rho only changes how many distance bins ' +
    'sit in the table, which is why theta is the expensive knob to turn.',
    CvFmtFloat(Ms[1], 2) + ' ms at 5 deg', Patch, CvAccent);
end;

procedure TCV652Page.Build;
var
  Patch: TMRaster;
  Board: TRasterPlane8;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  TruthDeg[0] := 0; TruthDeg[1] := 22; TruthDeg[2] := 47;
  TruthDeg[3] := 68; TruthDeg[4] := 113;
  Perf := TCvPerfLog.Create;
  Board := nil;
  try
    Board := TRasterPlane8.Create;
    BuildLines(Board);

    NewPatch; BuildBaseCard(Self, Board, Patch);
    NewPatch; BuildRhoCard(Self, Board, Patch);
    NewPatch; BuildThetaCard(Self, Patch);
    NewPatch; BuildFloorCard(Self, Board, Patch);
    NewPatch; BuildRidgeCard(Self, Board, Patch);
    NewPatch; BuildCostCard(Self, Board, Patch, Perf);

    AddNote('HoughLinesPlane(Src, Rho, Theta, Threshold, MaxLines, MinTheta, MaxTheta): Rho in pixels, Theta and the bounds in radians.');
    AddNote('The record is TCVTOOLLinePolar: Rho, Theta, Accumulator; the line is X*cos(theta) + Y*sin(theta) = rho.');
    AddNote('The board holds five one pixel strokes at 0 / 22 / 47 / 68 / 113 degrees, 200 px long, centred.');
  finally
    Perf.Free;
    if Board <> nil then Board.Free;
  end;
end;

constructor TCV652Page.Create;
begin
  inherited Create('_652_CvTool_HoughBins', 'Hough: rho step, theta step, votes',
    'Five known lines, three knobs on the vote table.');
  FRhoMax := 8;
  FFloorMax := 200;
  G652RhoMax := 8;
  G652FloorMax := 200;
end;

function CreatePage: TCVPage;
begin
  Result := TCV652Page.Create;
end;

end.
