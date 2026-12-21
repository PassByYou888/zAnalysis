unit _215_Learn_ChiSquareIndependence_Logic;

{$MODE DELPHI}{$H+}

{ ------------------------------------------------------------------------------
  Demo 215: chi-square test of independence on a 3x4 contingency table.

  The cells are shown three ways: observed counts, standardized residuals
  (O-E)/sqrt(E), and each cell's contribution to the Pearson chi-square
  statistic.  The p-value comes from Z.Learn ChiSquareCDistribution.
  ------------------------------------------------------------------------------ }

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.Learn.Type_LIB, Z.Learn,
  LearnDemo.Canvas, LearnDemo.Kit;

type
  TRows3Cols4 = array[0..2, 0..3] of Integer;
  TDRows3Cols4 = array[0..2, 0..3] of Double;

  TContingencyModel = record
    Observed: TRows3Cols4;
    Expected: TDRows3Cols4;
    Residual: TDRows3Cols4;
    Contribution: TDRows3Cols4;
    RowTotals, ColTotals: array[0..3] of Integer;
    N, DF: Integer;
    Chi2, PValue, CramersV, MinExpected, MaxAbsResidual: Double;
    RejectIndependence: Boolean;
    ModelOK: Boolean;
  end;

function AnalyzeContingency(out Model: TContingencyModel): Boolean;
procedure RenderChiSquareIndependence(const Model: TContingencyModel;
  const C: TLearnCanvas; const Width, Height: Integer);
function BuildChiSquareReport(const Model: TContingencyModel): string;

implementation

const
  { Three 292 px panels with 12 px gutters fill 20 .. 920 and leave symmetric
    margins.  The old 20 / 332 / 644 layout ran to 940 and the third panel was
    clipped by the client area, so its title and header row were cut off. }
  LEFT_X = 20;
  LEFT_Y = 102;
  LEFT_W = 292;
  LEFT_H = 264;
  MID_X = 324;
  MID_W = 292;
  RIGHT_X = 628;
  RIGHT_W = 292;
  GRID_TOP = 146;
  CELL_H = 54;
  CELL_W = 60;
  ROW_LABEL_W = 52;
  COL_LABEL_H = 26;

const
  ObservedSeed: TRows3Cols4 =
    ((42, 30, 18, 22),
     (26, 36, 24, 18),
     (14, 20, 40, 32));

function AnalyzeContingency(out Model: TContingencyModel): Boolean;
var
  I, J: Integer;
  ExpectedV, Resid: Double;
begin
  Result := False;
  FillChar(Model, SizeOf(Model), 0);
  Model.Observed := ObservedSeed;
  Model.N := 0;
  for I := 0 to 2 do
    begin
      Model.RowTotals[I] := 0;
      for J := 0 to 3 do
        begin
          Model.RowTotals[I] := Model.RowTotals[I] + Model.Observed[I, J];
          Model.N := Model.N + Model.Observed[I, J];
        end;
    end;
  for J := 0 to 3 do
    begin
      Model.ColTotals[J] := 0;
      for I := 0 to 2 do
          Model.ColTotals[J] := Model.ColTotals[J] + Model.Observed[I, J];
    end;

  Model.Chi2 := 0;
  Model.MinExpected := 1e30;
  Model.MaxAbsResidual := 0;
  for I := 0 to 2 do
    for J := 0 to 3 do
      begin
        ExpectedV := Model.RowTotals[I] * Model.ColTotals[J] / Model.N;
        Model.Expected[I, J] := ExpectedV;
        Model.MinExpected := Min(Model.MinExpected, ExpectedV);
        Resid := (Model.Observed[I, J] - ExpectedV) / Sqrt(Max(1e-9, ExpectedV));
        Model.Residual[I, J] := Resid;
        Model.MaxAbsResidual := Max(Model.MaxAbsResidual, Abs(Resid));
        Model.Contribution[I, J] := Sqr(Model.Observed[I, J] - ExpectedV) / Max(1e-9, ExpectedV);
        Model.Chi2 := Model.Chi2 + Model.Contribution[I, J];
      end;

  Model.DF := (3 - 1) * (4 - 1);
  Model.PValue := ChiSquareCDistribution(Model.DF, Model.Chi2);
  Model.CramersV := Sqrt(Model.Chi2 / (Model.N * (Min(3, 4) - 1)));
  Model.RejectIndependence := Model.PValue < 0.05;
  Model.ModelOK := (Model.N > 0) and (Model.Expected[0, 0] > 0) and
    (Model.PValue >= 0) and (Model.PValue <= 1);
  Result := Model.ModelOK;
end;

procedure CellColor(const Value, MinV, MaxV: Double; const Positive: Boolean;
  out Col: TRColor);
var
  T: Double;
begin
  if MaxV <= MinV then
      T := 0.5
  else
      T := (Value - MinV) / (MaxV - MinV);
  T := Max(0.0, Min(1.0, T));
  if Positive then
      Col := RasterColor(Round(40 + 200 * T), Round(52 + 120 * (1 - T)),
        Round(120 * (1 - T) + 40), 255)
  else
      Col := RasterColor(Round(40 + 180 * (1 - T)), Round(70 + 80 * (1 - T)),
        Round(80 + 150 * T), 255);
end;

procedure DrawGridHeader(const C: TLearnCanvas; const X, Y: Integer);
const
  Rows: array[0..2] of string = ('Region A', 'Region B', 'Region C');
  Cols: array[0..3] of string = ('Basic', 'Standard', 'Premium', 'Enterprise');
begin
  C.FillRect(X + ROW_LABEL_W, Y, X + ROW_LABEL_W + 4 * CELL_W, Y + COL_LABEL_H,
    RasterColor(16, 22, 32, 255));
  C.DrawText('', X, Y, 8, VDemoMuted);
  C.DrawText(Cols[0], X + ROW_LABEL_W + 4, Y + 7, 8, VDemoMuted);
  C.DrawText(Cols[1], X + ROW_LABEL_W + 4 + CELL_W, Y + 7, 8, VDemoMuted);
  C.DrawText(Cols[2], X + ROW_LABEL_W + 4 + 2 * CELL_W, Y + 7, 8, VDemoMuted);
  C.DrawText(Cols[3], X + ROW_LABEL_W + 4 + 3 * CELL_W, Y + 7, 8, VDemoMuted);
  C.DrawText(Rows[0], X + 2, Y + COL_LABEL_H + 18, 7, VDemoMuted);
  C.DrawText(Rows[1], X + 2, Y + COL_LABEL_H + CELL_H + 18, 7, VDemoMuted);
  C.DrawText(Rows[2], X + 2, Y + COL_LABEL_H + 2 * CELL_H + 18, 7, VDemoMuted);
end;

procedure RenderHeatGrid(const C: TLearnCanvas; const X, Y: Integer;
  const Values: TDRows3Cols4; const Observed: Boolean; const Title, Subtitle: string);
var
  I, J, CX, CY, CW, CH: Integer;
  V, MinV, MaxV: Double;
  Col: TRColor;
  Txt: string;
begin
  C.FillRect(X, LEFT_Y, X + LEFT_W, LEFT_Y + LEFT_H, VDemoPanel);
  C.DrawText(Title, X + 12, LEFT_Y + 8, 10, VDemoText);
  C.DrawText(Subtitle, X + 12, LEFT_Y + 24, 8, VDemoMuted);
  DrawGridHeader(C, X, GRID_TOP);
  MinV := 1e30;
  MaxV := -1e30;
  for I := 0 to 2 do
    for J := 0 to 3 do
      begin
        MinV := Min(MinV, Values[I, J]);
        MaxV := Max(MaxV, Values[I, J]);
      end;
  CW := CELL_W;
  CH := CELL_H;
  for I := 0 to 2 do
    for J := 0 to 3 do
      begin
        CX := X + ROW_LABEL_W + J * CW;
        CY := GRID_TOP + COL_LABEL_H + I * CH;
        if Observed then
          begin
            V := Values[I, J] / Max(1.0, MaxV);
            CellColor(V, 0, 1, True, Col);
          end
        else
            CellColor(Values[I, J], MinV, MaxV, Values[I, J] >= 0, Col);
        C.FillRect(CX + 1, CY + 1, CX + CW - 2, CY + CH - 2, Col);
        if Observed then
            Txt := Format('%.0f', [Values[I, J]])
        else
            Txt := Format('%.2f', [Values[I, J]]);
        C.DrawText(Txt, CX + 8, CY + 20, 9, VDemoText);
      end;
end;

procedure RenderChiSquareIndependence(const Model: TContingencyModel;
  const C: TLearnCanvas; const Width, Height: Integer);
var
  I, J, CX, CY, CW, CH: Integer;
  V, MaxC: Double;
  Col: TRColor;
  Txt: string;
begin
  C.SetSize(Width, Height, VDemoBg);
  DrawVDemoHeader(C, 'Chi-square independence - counts, residuals, contributions',
    Format('N=%d  chi2=%.3f  df=%d  p=%.2e  Cramer V=%.3f',
      [Model.N, Model.Chi2, Model.DF, Model.PValue, Model.CramersV]),
    '3 regions x 4 plan tiers; expected counts under independence.',
    VDemoAmber);

  if not Model.ModelOK then
    begin
      C.DrawText('Contingency model failed.', 24, 120, 14, VDemoRed);
      DrawVFooter(C, 'Chi-square independence: model failed.');
      Exit;
    end;

  RenderHeatGrid(C, LEFT_X, LEFT_Y, Model.Expected, True, 'OBSERVED COUNTS',
    'blue intensity = count; row and column labels');
  { The observed grid must show counts, not expected values, so rebuild the
    exact integer array before drawing.  Expected is only used for scale. }
  C.FillRect(LEFT_X + ROW_LABEL_W, GRID_TOP + COL_LABEL_H,
    LEFT_X + ROW_LABEL_W + 4 * CELL_W, GRID_TOP + COL_LABEL_H + 3 * CELL_H,
    VDemoPanel);
  CW := CELL_W;
  CH := CELL_H;
  for I := 0 to 2 do
    for J := 0 to 3 do
      begin
        CX := LEFT_X + ROW_LABEL_W + J * CW;
        CY := GRID_TOP + COL_LABEL_H + I * CH;
        V := Model.Observed[I, J] / 42.0;
        CellColor(V, 0, 1, True, Col);
        C.FillRect(CX + 1, CY + 1, CX + CW - 2, CY + CH - 2, Col);
        C.DrawText(Format('%d', [Model.Observed[I, J]]), CX + 8, CY + 20, 9,
          VDemoText);
      end;

  RenderHeatGrid(C, MID_X, LEFT_Y, Model.Residual, False, 'STANDARDIZED RESIDUALS',
    'red = above expected; blue = below expected');
  for I := 0 to 2 do
    for J := 0 to 3 do
      begin
        CX := MID_X + ROW_LABEL_W + J * CW;
        CY := GRID_TOP + COL_LABEL_H + I * CH;
        V := Model.Residual[I, J];
        CellColor(V, -Model.MaxAbsResidual, Model.MaxAbsResidual, V >= 0, Col);
        C.FillRect(CX + 1, CY + 1, CX + CW - 2, CY + CH - 2, Col);
        C.DrawText(Format('%.2f', [V]), CX + 8, CY + 20, 9, VDemoText);
      end;

  C.FillRect(RIGHT_X, LEFT_Y, RIGHT_X + RIGHT_W, LEFT_Y + LEFT_H, VDemoPanel);
  C.DrawText('CHI-SQUARE CONTRIBUTIONS', RIGHT_X + 12, LEFT_Y + 8, 10, VDemoText);
  C.DrawText('(O-E)^2 / E per cell, same rows and columns', RIGHT_X + 12,
    LEFT_Y + 24, 8, VDemoMuted);
  DrawGridHeader(C, RIGHT_X, GRID_TOP);
  MaxC := 0;
  for I := 0 to 2 do
    for J := 0 to 3 do
        MaxC := Max(MaxC, Model.Contribution[I, J]);
  { Same geometry as the two heat grids: without it the third panel started a
    column-header row higher and read as a different, unlabeled table. }
  for I := 0 to 2 do
    for J := 0 to 3 do
      begin
        CX := RIGHT_X + ROW_LABEL_W + J * CELL_W;
        CY := GRID_TOP + COL_LABEL_H + I * CELL_H;
        V := Model.Contribution[I, J] / Max(1e-9, MaxC);
        CellColor(V, 0, 1, True, Col);
        C.FillRect(CX + 1, CY + 1, CX + CELL_W - 2, CY + CELL_H - 2, Col);
        C.DrawText(Format('%.2f', [Model.Contribution[I, J]]), CX + 6, CY + 20,
          8, VDemoText);
      end;

  DrawVKpiRow(C, 20, 390, 900, 88,
    ['CHI-SQUARE', 'DEGREES OF FREEDOM', 'P-VALUE', 'CRAMER''S V'],
    [Format('%.3f', [Model.Chi2]), IntToStr(Model.DF),
     Format('%.3e', [Model.PValue]), Format('%.4f', [Model.CramersV])],
    ['Pearson statistic', '(3-1)(4-1)', 'independence tail', 'effect size'],
    VDemoAmber);

  { The pipe glyph renders as a slash in the demo font, so spell the measure
    out instead of writing max |residual|. }
  Txt := Format('min expected=%.2f, max abs residual=%.2f; ', [Model.MinExpected,
    Model.MaxAbsResidual]);
  if Model.RejectIndependence then
      Txt := Txt + 'reject independence at alpha=0.05.'
  else
      Txt := Txt + 'cannot reject independence at alpha=0.05.';
  C.DrawText(Txt, 24, 504, 10, VDemoText);
  C.DrawText('Largest positive residual marks the plan/region pairing that drives the result.',
    24, 528, 8, VDemoMuted);
  DrawVFooter(C, 'A small p-value says the table is unlikely under independence; it does not say which cell caused it.');
end;

function BuildChiSquareReport(const Model: TContingencyModel): string;
var
  Lines: TStringList;
  FailCount, I, J: Integer;
begin
  Lines := TStringList.Create;
  try
    FailCount := 0;
    if Model.N <> 322 then
        Inc(FailCount);
    if Model.DF <> 6 then
        Inc(FailCount);
    if Model.MinExpected < 5 then
        Inc(FailCount);
    if Model.PValue >= 0.05 then
        Inc(FailCount);
    if Model.CramersV < 0.15 then
        Inc(FailCount);
    if not Model.RejectIndependence then
        Inc(FailCount);

    Lines.Add('CHI_SQUARE_INDEPENDENCE_SELFTEST');
    Lines.Add(Format('n=%d', [Model.N]));
    Lines.Add('rows=3');
    Lines.Add('cols=4');
    Lines.Add(Format('df=%d', [Model.DF]));
    Lines.Add(Format('chi2=%.9f', [Model.Chi2]));
    Lines.Add(Format('p_value=%.12e', [Model.PValue]));
    Lines.Add(Format('cramers_v=%.9f', [Model.CramersV]));
    Lines.Add(Format('min_expected=%.9f', [Model.MinExpected]));
    Lines.Add(Format('max_abs_residual=%.9f', [Model.MaxAbsResidual]));
    Lines.Add(Format('reject_independence=%s',
      [BoolToStr(Model.RejectIndependence, True)]));
    for I := 0 to 2 do
      for J := 0 to 3 do
          Lines.Add(Format('cell[%d,%d]=obs%d exp%.4f resid%.4f contrib%.4f',
            [I, J, Model.Observed[I, J], Model.Expected[I, J],
            Model.Residual[I, J], Model.Contribution[I, J]]));
    Lines.Add(Format('TOTAL_FAIL=%d', [FailCount]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.
