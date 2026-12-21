unit _651_CvTool_ComponentLabelsPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  Connected components turns a mask into a numbered list. This page holds the
  four questions apart: how many parts, which pixels touch (4 or 8), which
  parts are worth keeping by area, and whether the reported statistics match
  the pixels they describe. }


{
  Ported from S:\CVTool_Demo\_651_CvTool_ComponentLabels\CV651Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.ConnectedComponents;

type
  TCV651Page = class(TCVPage)
  private
    FAreaMin: Integer;
    FGap: Integer;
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
  G651AreaMin: Integer;
  G651Gap: Integer;

procedure TCV651Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'AREAMIN') then
    begin
      FAreaMin := EnsureRange(StrToIntDef(V, 500), 100, 3000);
      G651AreaMin := FAreaMin;
    end
  else if SameText(Name, 'GAP') then
    begin
      FGap := EnsureRange(StrToIntDef(V, 0), 0, 12);
      G651Gap := FGap;
    end;
end;

const
  BoardW = 320;
  BoardH = 240;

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

function InkPercent(const Bin: TRasterPlane8): Double;
var
  X, Y, N, Total: Integer;
begin
  N := 0; Total := 0;
  for Y := 0 to Bin.Height - 1 do
    for X := 0 to Bin.Width - 1 do
      begin
        if Bin.Pixel[X, Y] <> 0 then
            Inc(N);
        Inc(Total);
      end;
  if Total > 0 then
      Result := N * 100 / Total
  else
      Result := 0;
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
          { 25, not 19: the name row is 18 px tall, so at Base+19 the value
            printed into the name below it. }
          Dst.DrawText(CvFmtFloat(Values[I], Digits), X1, Base + 25, 9, CvDim);
    end;
end;

function LabelColor(const LabelIndex: Integer): TRColor;
var
  K: Integer;
begin
  K := LabelIndex mod 6;
  case K of
    0: Result := CvAccentBlue;
    1: Result := CvAccentGreen;
    2: Result := CvAccent;
    3: Result := CvAccentViolet;
    4: Result := CvAccentRose;
  else
    Result := CvAccentCyan;
  end;
end;

{ Paints each label in its own colour, background left dark. }
procedure PaintLabels(const Dst: TMRaster; const CC: TCVTOOLConnectedComponents;
  const X0, Y0, W, H: Integer);
var
  X, Y, PX, PY, L: Integer;
begin
  for Y := 0 to H - 1 do
    begin
      PY := Y * CC.Height div H;
      for X := 0 to W - 1 do
        begin
          PX := X * CC.Width div W;
          L := CC.Labels[PX, PY];
          if L = 0 then
              Dst.Pixel[X0 + X, Y0 + Y] := CvBgDeep
          else
              Dst.Pixel[X0 + X, Y0 + Y] := LabelColor(L);
        end;
    end;
  Frame(Dst, X0, Y0, W, H);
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

{ ---- boards ------------------------------------------------------------ }

procedure FillDisc(const P: TRasterPlane8; const CX, CY, R: Integer);
var
  X, Y: Integer;
begin
  for Y := CY - R to CY + R do
    for X := CX - R to CX + R do
      if (X >= 0) and (X < P.Width) and (Y >= 0) and (Y < P.Height) then
        if Sqr(X - CX) + Sqr(Y - CY) <= R * R then
            P.Pixel[X, Y] := 255;
end;

procedure FillBox(const P: TRasterPlane8; const X0, Y0, W, H: Integer);
var
  X, Y: Integer;
begin
  for Y := Y0 to Y0 + H - 1 do
    for X := X0 to X0 + W - 1 do
      if (X >= 0) and (X < P.Width) and (Y >= 0) and (Y < P.Height) then
          P.Pixel[X, Y] := 255;
end;

{ Twelve particles of graded area, two of them touching diagonally, plus
  specks. This is the board the base and area cards work on. }
procedure BuildParticles(const P: TRasterPlane8);
begin
  P.SetSize(BoardW, BoardH, 0);
  FillDisc(P, 34, 34, 22);
  FillBox(P, 84, 14, 30, 30);
  FillDisc(P, 160, 32, 14);
  FillBox(P, 200, 18, 18, 40);
  FillDisc(P, 254, 34, 19);
  FillBox(P, 296, 20, 16, 16);

  FillDisc(P, 30, 110, 26);
  FillBox(P, 78, 92, 24, 40);
  FillDisc(P, 130, 112, 18);
  FillDisc(P, 178, 108, 10);
  FillBox(P, 200, 96, 40, 28);
  FillDisc(P, 262, 110, 15);
  FillBox(P, 296, 100, 16, 24);

  { Two boxes that touch corner to corner: one part in 8 connected, two in 4. }
  FillBox(P, 40, 176, 16, 16);
  FillBox(P, 56, 192, 16, 16);

  { Specks, all under ten pixels. }
  FillBox(P, 96, 186, 3, 3);
  FillBox(P, 120, 200, 2, 4);
  FillBox(P, 150, 186, 4, 2);
  FillBox(P, 180, 196, 3, 3);
  FillBox(P, 210, 186, 2, 2);
  FillBox(P, 240, 200, 4, 3);
  FillBox(P, 270, 190, 3, 2);
  FillBox(P, 300, 200, 2, 2);
  FillBox(P, 108, 220, 5, 5);
  FillBox(P, 160, 222, 3, 6);
end;

{ Two equal boxes, apart, bridged horizontally or diagonally. Mode selects it. }
procedure BuildPair(const P: TRasterPlane8; const Mode: Integer);
begin
  P.SetSize(BoardW, BoardH, 0);
  if Mode = 2 then
    begin
      { Diagonal step: the two boxes share one corner and nothing else. }
      FillBox(P, 100, 90, 40, 40);
      FillBox(P, 140, 130, 40, 40);
      Exit;
    end;
  FillBox(P, 100, 90, 40, 40);
  FillBox(P, 180, 90, 40, 40);
  if Mode = 1 then
      if G651Gap <= 0 then
          FillBox(P, 140, 109, 40, 1)
      else
        begin
          FillBox(P, 140, 109, (40 - G651Gap) div 2, 1);
          FillBox(P, 180 - (40 - G651Gap) div 2, 109, (40 - G651Gap) div 2, 1);
        end;
end;

{ ---- card 1: the label map ---------------------------------------------- }

procedure BuildBaseCard(const Page: TCVPage; const Board: TRasterPlane8;
  const Patch: TMRaster);
var
  CC: TCVTOOLConnectedComponents;
  Big: Integer;
  I: Integer;
begin
  CC := ConnectedComponentsPlane(Board, True);
  try
    Page.AddMetric('CC_COUNT', CvFmtInt(CC.Count));
    Page.AddMetric('BOARD_INK', CvFmtFloat(InkPercent(Board), 2));
    Big := 0;
    for I := 1 to CC.Count do
      if CC.Stat(I).Area > Big then
          Big := CC.Stat(I).Area;
    Page.AddMetric('LARGEST_AREA', CvFmtInt(Big));

    ClearPatch(Patch);
    PaintLabels(Patch, CC, 4, 4, 220, 164);
    Patch.DrawText('label colours', 236, 12, 9, CvMuted);
    Patch.DrawText(CvFmtInt(CC.Count) + ' parts', 236, 28, 9, CvAccentCyan);
    Patch.DrawText('largest ' + CvFmtInt(Big) + ' px', 236, 44, 9,
      CvAccentGreen);
    Patch.DrawText('0 = background', 236, 116, 9, CvDim);
    Patch.DrawText('labels 1..count', 236, 130, 9, CvDim);
    Patch.DrawText('colour = label', 236, 144, 9, CvDim);
    Page.AddCard('A mask becomes a numbered list',
      'Connected components relabels the ink: every 8 connected blob gets the ' +
      'next integer and background stays 0. The colour map is only a rendering ' +
      'of that list, the data is one label per pixel plus one stat per label.',
      CvFmtInt(CC.Count) + ' parts', Patch, CvAccentBlue);
  finally
    DisposeObject(CC);
  end;
end;

{ ---- card 2: connectivity ----------------------------------------------- }

procedure BuildConnectivityCard(const Page: TCVPage; const Board: TRasterPlane8;
  const Patch: TMRaster);
var
  CC4, CC8: TCVTOOLConnectedComponents;
  Counts: array[0..1] of Double;
  Names: array[0..1] of string;
  Cols: array[0..1] of TRColor;
  Pair: TRasterPlane8;
begin
  CC4 := ConnectedComponentsPlane(Board, False);
  CC8 := ConnectedComponentsPlane(Board, True);
  try
    Counts[0] := CC4.Count; Counts[1] := CC8.Count;
    Names[0] := '4 conn'; Names[1] := '8 conn';
    Cols[0] := CvAccent; Cols[1] := CvAccentGreen;
    Page.AddMetric('COUNT_4', CvFmtInt(CC4.Count));
    Page.AddMetric('COUNT_8', CvFmtInt(CC8.Count));

    ClearPatch(Patch);
    Pair := TRasterPlane8.Create;
    try
      BuildPair(Pair, 2);
      BlitMask(Patch, Pair, 6, 8, 92, 66);
    finally
      Pair.Free;
    end;
    Patch.DrawText('corner pair', 6, 78, 9, CvDim);
    BarPlot(Patch, Counts, Names, Cols, 82, 40, 120, 96, 52, 0);
    Patch.DrawText('the corner pair splits in 4 conn', 6, 126, 9, CvAccentCyan);
    Patch.DrawText('and joins in 8 conn', 6, 140, 9, CvAccentGreen);
    Page.AddCard('Connectivity decides what touches',
      'Two boxes that meet at a single corner share no edge, so 4 connected ' +
      'labelling calls them two parts and 8 connected calls them one. The ' +
      'difference on this board is exactly that pair.',
      CvFmtInt(CC8.Count) + ' vs ' + CvFmtInt(CC4.Count), Patch, CvAccentGreen);
  finally
    DisposeObject(CC8);
    DisposeObject(CC4);
  end;
end;

{ ---- card 3: area filter ------------------------------------------------ }

procedure BuildAreaCard(const Page: TCVPage; const Board: TRasterPlane8;
  const Patch: TMRaster);
var
  CC: TCVTOOLConnectedComponents;
  Thresholds: array[0..3] of Integer;
  Kept: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  I, J, N, MinA: Integer;
begin
  Thresholds[0] := 1; Thresholds[1] := 50; Thresholds[2] := 200;
  Thresholds[3] := G651AreaMin;
  Cols[0] := CvAccentLime; Cols[1] := CvAccentGreen;
  Cols[2] := CvAccent; Cols[3] := CvAccentRose;
  CC := ConnectedComponentsPlane(Board, True);
  try
    for I := 0 to 3 do
      begin
        N := 0; MinA := Thresholds[I];
        for J := 1 to CC.Count do
          if CC.Stat(J).Area >= MinA then
              Inc(N);
        Kept[I] := N;
        Names[I] := '>=' + IntToStr(MinA);
        Page.AddMetric('KEEP_' + IntToStr(MinA), CvFmtInt(N));
      end;
  finally
    DisposeObject(CC);
  end;

  ClearPatch(Patch);
  BarPlot(Patch, Kept, Names, Cols, 82, 58, 26, 82, 58, 0);
  Patch.DrawText('parts kept at an area floor of 1 / 50 / 200 / ' +
    IntToStr(Thresholds[3]) + ' px', 4, 126, 9, CvDim);
  Patch.DrawText('nine specks die at the first real floor', 4, 140, 9, CvAccentCyan);
  Page.AddCard('Area is the filter that matters',
    'A speck and a blob are both labels. Keeping only parts with area at least ' +
    '50 pixels removes every speck on the board; raising the floor to 500 ' +
    'starts eating the real particles.',
    CvFmtInt(Round(Kept[1])) + ' of ' + CvFmtInt(Round(Kept[0])) + ' survive 50', Patch,
    CvAccent);
  Page.AddCardParam(Page.CardCount - 1, 'AREAMIN', IntToStr(G651AreaMin));
end;

{ ---- card 4: the bridge ------------------------------------------------ }

procedure BuildBridgeCard(const Page: TCVPage; const Patch: TMRaster);
var
  Pair: TRasterPlane8;
  CC: TCVTOOLConnectedComponents;
  Counts: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;

  function CountOf(const Mode: Integer; const C8: Boolean): Integer;
  begin
    BuildPair(Pair, Mode);
    CC := ConnectedComponentsPlane(Pair, C8);
    try
      Result := CC.Count;
    finally
      DisposeObject(CC);
    end;
  end;

begin
  Pair := TRasterPlane8.Create;
  try
    Counts[0] := CountOf(0, True);
    Counts[1] := CountOf(1, True);
    Counts[2] := CountOf(2, True);
    Counts[3] := CountOf(2, False);
    Names[0] := 'apart';
    if G651Gap <= 0 then
        Names[1] := 'joined'
    else
        Names[1] := IntToStr(G651Gap) + ' px gap';
    Names[2] := 'corner'; Names[3] := 'corner/4';
    Cols[0] := CvAccentViolet; Cols[1] := CvAccentGreen;
    Cols[2] := CvAccentCyan; Cols[3] := CvAccentRose;
    Page.AddMetric('BRIDGE_APART', CvFmtInt(Round(Counts[0])));
    Page.AddMetric('BRIDGE_EDGE', CvFmtInt(Round(Counts[1])));
    Page.AddMetric('BRIDGE_CORNER8', CvFmtInt(Round(Counts[2])));
    Page.AddMetric('BRIDGE_CORNER4', CvFmtInt(Round(Counts[3])));

    ClearPatch(Patch);
    BuildPair(Pair, 0);
    BlitMask(Patch, Pair, 6, 6, 96, 66);
    BuildPair(Pair, 1);
    BlitMask(Patch, Pair, 116, 6, 96, 66);
    BuildPair(Pair, 2);
    BlitMask(Patch, Pair, 226, 6, 96, 66);
    Patch.DrawText('apart', 6, 76, 9, CvMuted);
    Patch.DrawText('1 px bridge', 116, 76, 9, CvMuted);
    Patch.DrawText('corner only', 226, 76, 9, CvMuted);
    Patch.DrawText(CvFmtInt(Round(Counts[0])) + ' parts', 6, 90, 9, CvAccentViolet);
    Patch.DrawText(CvFmtInt(Round(Counts[1])) + ' part', 116, 90, 9,
      CvAccentGreen);
    Patch.DrawText(CvFmtInt(Round(Counts[2])) + ' in 8, ' +
      CvFmtInt(Round(Counts[3])) + ' in 4', 226, 90, 9, CvAccentCyan);
    Patch.DrawText('one shared edge merges the pair, one shared corner', 6, 116, 9,
      CvAccentCyan);
    Patch.DrawText('merges it only in 8 connected', 6, 130, 9, CvAccentCyan);
    Page.AddCard('One pixel merges two parts',
      'A single shared edge joins two boxes into one label; a single shared ' +
      'corner joins them only in 8 connected. Punch GAP pixels out of the ' +
      'bridge and the edge contact is gone again. Nothing else on the board ' +
      'changes, which is why the bar is a count and not an area.',
      CvFmtInt(Round(Counts[0])) + ' -> ' + CvFmtInt(Round(Counts[1])) + ' parts', Patch,
      CvAccentCyan);
    Page.AddCardParam(Page.CardCount - 1, 'GAP', IntToStr(G651Gap));
  finally
    Pair.Free;
  end;
end;

{ ---- card 5: statistics are exact --------------------------------------- }

procedure BuildStatCard(const Page: TCVPage; const Board: TRasterPlane8;
  const Patch: TMRaster);
var
  CC: TCVTOOLConnectedComponents;
  St: TCVTOOLComponentStat;
  Big, I, X, Y, L, Area, MinX, MinY, MaxX, MaxY, Bad: Integer;
  SX, SY: Double;
  Pen: TCvPen;
begin
  CC := ConnectedComponentsPlane(Board, True);
  try
    Big := 0;
    for I := 1 to CC.Count do
      if CC.Stat(I).Area > Big then
          Big := CC.Stat(I).Area;
    St := CC.Stat(0);
    for I := 1 to CC.Count do
      if CC.Stat(I).Area = Big then
        begin
          St := CC.Stat(I);
          Break;
        end;

    { Recompute area, bbox and centroid straight from the label plane and
      count every field that disagrees with the reported stat. }
    Area := 0; SX := 0; SY := 0;
    MinX := CC.Width; MinY := CC.Height; MaxX := -1; MaxY := -1;
    for Y := 0 to CC.Height - 1 do
      for X := 0 to CC.Width - 1 do
        begin
          L := CC.Labels[X, Y];
          if (L <> 0) and (CC.Stat(L).Area = Big) then
            begin
              Inc(Area); SX := SX + X; SY := SY + Y;
              if X < MinX then MinX := X;
              if Y < MinY then MinY := Y;
              if X > MaxX then MaxX := X;
              if Y > MaxY then MaxY := Y;
            end;
        end;
    Bad := 0;
    if Area <> St.Area then Inc(Bad);
    if MinX <> St.Left then Inc(Bad);
    if MinY <> St.Top then Inc(Bad);
    if (MaxX - MinX + 1) <> St.Width then Inc(Bad);
    if (MaxY - MinY + 1) <> St.Height then Inc(Bad);
    if Abs(SX / Area - St.CentroidX) > 0.001 then Inc(Bad);
    if Abs(SY / Area - St.CentroidY) > 0.001 then Inc(Bad);

    Page.AddMetric('STAT_AREA', CvFmtInt(St.Area));
    Page.AddMetric('STAT_BOX', IntToStr(St.Width) + 'x' + IntToStr(St.Height));
    Page.AddMetric('STAT_CENTROID', CvFmtFloat(St.CentroidX, 1) + ',' +
      CvFmtFloat(St.CentroidY, 1));
    Page.AddMetric('STAT_MISMATCH', CvFmtInt(Bad));

    ClearPatch(Patch);
    BlitMask(Patch, Board, 6, 6, 160, 120);
    Pen := TCvPen.Create(Patch);
    try
      Pen.Box(6 + St.Left * 160 / BoardW, 6 + St.Top * 120 / BoardH,
        6 + (St.Left + St.Width) * 160 / BoardW,
        6 + (St.Top + St.Height) * 120 / BoardH, CvAccentCyan, 1);
      Pen.Cross(6 + St.CentroidX * 160 / BoardW, 6 + St.CentroidY * 120 / BoardH,
        5, CvAccentRose);
      Pen.Finish;
    finally
      Pen.Free;
    end;
    Patch.DrawText('largest part, box and centroid', 6, 132, 9, CvMuted);
    Patch.DrawText('area ' + CvFmtInt(St.Area) + ' px, box ' + IntToStr(St.Width) +
      'x' + IntToStr(St.Height), 176, 24, 9, CvAccentCyan);
    Patch.DrawText('centroid ' + CvFmtFloat(St.CentroidX, 1) + ', ' +
      CvFmtFloat(St.CentroidY, 1), 176, 38, 9, CvAccentGreen);
    Patch.DrawText('recomputed mismatch ' + CvFmtInt(Bad), 176, 56, 9, CvDim);
    Page.AddCard('Statistics are exact, not estimated',
      'Area, bbox and centroid are recomputed here straight from the label ' +
      'plane and compared field by field. A non zero mismatch would mean the ' +
      'stat table and the pixels disagree.',
      'mismatch ' + CvFmtInt(Bad), Patch, CvAccentGreen);
  finally
    DisposeObject(CC);
  end;
end;

{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Board: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ms: array[0..1] of Double;
  Names: array[0..1] of string;
  Cols: array[0..1] of TRColor;
  CC: TCVTOOLConnectedComponents;
  I, J: Integer;
begin
  Names[0] := '4 conn'; Names[1] := '8 conn';
  Cols[0] := CvAccent; Cols[1] := CvAccentGreen;

  Perf.Start;
  for J := 1 to 5 do
    begin
      CC := ConnectedComponentsPlane(Board, False);
      DisposeObject(CC);
    end;
  Perf.Stop('cost_4', 'union find');
  Ms[0] := Perf.ByName('cost_4').Milliseconds / 5;

  Perf.Start;
  for J := 1 to 5 do
    begin
      CC := ConnectedComponentsPlane(Board, True);
      DisposeObject(CC);
    end;
  Perf.Stop('cost_8', 'union find');
  Ms[1] := Perf.ByName('cost_8').Milliseconds / 5;

  for I := 0 to 1 do
      Page.AddMetric('COST_' + IntToStr(I) + '_MS', CvFmtFloat(Ms[I], 2));

  ClearPatch(Patch);
  BarPlot(Patch, Ms, Names, Cols, 82, 58, 60, 110, 62, 2);
  Patch.DrawText('ms per call, five calls averaged, on 320 x 240', 4, 126, 9, CvDim);
  Patch.DrawText('8 conn checks twice the neighbours per pixel', 4, 140, 9,
    CvAccentCyan);
  Page.AddCard('Two passes, one union find',
    'Labelling scans every pixel, compares it with the already labelled ' +
    'neighbours and unions the roots. Four connected compares two neighbours, ' +
    'eight connected compares four, so the second pass costs more for the same ' +
    'list.',
    CvFmtFloat(Ms[1], 2) + ' ms 8 conn', Patch, CvAccentGreen);
end;

procedure TCV651Page.Build;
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
  Perf := TCvPerfLog.Create;
  Board := nil;
  try
    Board := TRasterPlane8.Create;
    BuildParticles(Board);

    NewPatch; BuildBaseCard(Self, Board, Patch);
    NewPatch; BuildConnectivityCard(Self, Board, Patch);
    NewPatch; BuildAreaCard(Self, Board, Patch);
    NewPatch; BuildBridgeCard(Self, Patch);
    NewPatch; BuildStatCard(Self, Board, Patch);
    NewPatch; BuildCostCard(Self, Board, Patch, Perf);

    AddNote('ConnectedComponentsPlane(Src, Connectivity8) returns a label map plus one stat per label; index 0 is background.');
    AddNote('TCVTOOLComponentStat carries Left, Top, Width, Height, Area, CentroidX, CentroidY.');
    AddNote('The board is synthetic: twelve graded particles, one corner pair, one edge bridge probe and nine specks.');
  finally
    Perf.Free;
    if Board <> nil then Board.Free;
  end;
end;

constructor TCV651Page.Create;
begin
  inherited Create('_651_CvTool_ComponentLabels', 'Components: connectivity, area, stats',
    'A mask becomes a numbered list; four questions about the numbering.');
  FAreaMin := 500;
  FGap := 0;
  G651AreaMin := 500;
  G651Gap := 0;
end;

function CreatePage: TCVPage;
begin
  Result := TCV651Page.Create;
end;

end.
