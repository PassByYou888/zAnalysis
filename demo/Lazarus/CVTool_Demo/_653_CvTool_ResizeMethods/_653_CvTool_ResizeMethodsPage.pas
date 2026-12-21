unit _653_CvTool_ResizeMethodsPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  Four resampling kernels on one resolution chart. Downscaling is judged by
  how much stripe contrast survives a half size copy, upscaling by how many
  grey levels come back and by how far the cubic kernel overshoots the edge. }


{
  Ported from S:\CVTool_Demo\_653_CvTool_ResizeMethods\CV653Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Resize;

type
  TCV653Page = class(TCVPage)
  private
    FFactorMin: Integer;
    FUpMax: Integer;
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
  G653FactorMin: Integer;
  G653UpMax: Integer;

procedure TCV653Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'FACTORMIN') then
    begin
      FFactorMin := EnsureRange(StrToIntDef(V, 25), 5, 60);
      G653FactorMin := FFactorMin;
    end
  else if SameText(Name, 'UPMAX') then
    begin
      FUpMax := EnsureRange(StrToIntDef(V, 4), 2, 8);
      G653UpMax := FUpMax;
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

{ Draws a plane into the patch, magnifying by an integer-free factor. }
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

{ Percent of horizontally adjacent pairs whose grey jumps by more than 20. A
  correct downscale of a fine stripe pattern should have very little of this
  left; nearest neighbour keeps the full stripe contrast. }
function EdgePercent(const P: TRasterPlane8): Double;
var
  X, Y, N, Hit: Integer;
  A, B: Integer;
begin
  N := 0; Hit := 0;
  for Y := 0 to P.Height - 1 do
    for X := 0 to P.Width - 2 do
      begin
        A := P.Pixel[X, Y];
        B := P.Pixel[X + 1, Y];
        if Abs(A - B) > 20 then
            Inc(Hit);
        Inc(N);
      end;
  if N > 0 then
      Result := Hit * 100 / N
  else
      Result := 0;
end;

{ Contrast kept in the stripe band: max minus min over the left quarter. }
function StripeRange(const P: TRasterPlane8): Integer;
var
  X, Y, V, Lo, Hi, W: Integer;
begin
  W := P.Width div 4;
  Lo := 255; Hi := 0;
  for Y := 0 to P.Height - 1 do
    for X := 0 to W - 1 do
      begin
        V := P.Pixel[X, Y];
        if V < Lo then Lo := V;
        if V > Hi then Hi := V;
      end;
  Result := Hi - Lo;
end;

function LevelCount(const P: TRasterPlane8): Integer;
var
  X, Y, V: Integer;
  Seen: array[0..255] of Boolean;
begin
  FillChar(Seen, SizeOf(Seen), 0);
  for Y := 0 to P.Height - 1 do
    for X := 0 to P.Width - 1 do
      begin
        V := P.Pixel[X, Y];
        Seen[V] := True;
      end;
  Result := 0;
  for V := 0 to 255 do
    if Seen[V] then
        Inc(Result);
end;

{ Local ridges and troughs: a pixel that stands more than six levels above or
  below both horizontal neighbours on a monotone ramp. A box kernel cannot
  produce them, a cubic kernel does, and they are what the eye reads as rings. }
function BumpCount(const P: TRasterPlane8): Integer;
var
  X, Y, A, B, C: Integer;
begin
  Result := 0;
  for Y := 0 to P.Height - 1 do
    for X := 1 to P.Width - 2 do
      begin
        A := P.Pixel[X - 1, Y];
        B := P.Pixel[X, Y];
        C := P.Pixel[X + 1, Y];
        if ((B - A > 6) and (B - C > 6)) or ((A - B > 6) and (C - B > 6)) then
            Inc(Result);
      end;
end;

{ ---- the chart ---------------------------------------------------------- }

{ Fine stripes over a third of the board, a soft ramp, a hard disc and a
  single diagonal hairline: one feature per failure mode. }
procedure BuildChart(const P: TRasterPlane8);
var
  X, Y: Integer;
begin
  P.SetSize(BoardW, BoardH, 0);
  for Y := 0 to BoardH - 1 do
    for X := 0 to BoardW - 1 do
      begin
        if X < 100 then
          begin
            if (X mod 6) < 3 then
                P.Pixel[X, Y] := 235
            else
                P.Pixel[X, Y] := 20;
          end
        else if X < 210 then
            P.Pixel[X, Y] := Round((X - 100) * 255 / 109)
        else
            P.Pixel[X, Y] := 0;
      end;
  { hard disc on the black side }
  for Y := 40 to 200 do
    for X := 230 to 310 do
      if Sqr(X - 270) + Sqr(Y - 120) <= 1600 then
          P.Pixel[X, Y] := 255;
  { single diagonal hairline }
  for Y := 10 to 230 do
    for X := 110 to 200 do
      if Abs(X - (110 + (Y - 10))) <= 0 then
          P.Pixel[X, Y] := 230;
end;

{ ---- card 1: the two halves --------------------------------------------- }

procedure BuildBaseCard(const Page: TCVPage; const Board: TRasterPlane8;
  const Patch: TMRaster);
var
  Near, Area: TRasterPlane8;
begin
  Near := ResizePlane(Board, BoardW div 4, BoardH div 4, rmNearest);
  Area := ResizePlane(Board, BoardW div 4, BoardH div 4, rmArea);
  try
    Page.AddMetric('STRIPE_NEAREST', CvFmtInt(StripeRange(Near)));
    Page.AddMetric('STRIPE_AREA', CvFmtInt(StripeRange(Area)));
    Page.AddMetric('LEVELS_AREA', CvFmtInt(LevelCount(Area)));

    ClearPatch(Patch);
    BlitPlane(Patch, Near, 8, 8, 150, 112);
    BlitPlane(Patch, Area, 178, 8, 150, 112);
    Patch.DrawText('nearest 0.25', 8, 124, 9, CvMuted);
    Patch.DrawText('area 0.25', 178, 124, 9, CvMuted);
    Patch.DrawText('stripe contrast ' + CvFmtInt(StripeRange(Near)) + ' vs ' +
      CvFmtInt(StripeRange(Area)), 8, 146, 9, CvAccentCyan);
    Page.AddCard('Quarter size, two answers',
      'Nearest neighbour samples one source pixel per output pixel, so the ' +
      'stripes survive at the wrong pitch and the contrast stays at full scale. ' +
      'Area averages every source pixel inside the output cell; at a quarter size ' +
      'the cell spans the whole stripe period and the tone goes flat.',
      CvFmtInt(StripeRange(Near)) + ' vs ' + CvFmtInt(StripeRange(Area)) + ' levels',
      Patch, CvAccentBlue);
  finally
    Area.Free;
    Near.Free;
  end;
end;

{ ---- card 2: four kernels at 0.5 ----------------------------------------- }

procedure BuildMethodCard(const Page: TCVPage; const Board: TRasterPlane8;
  const Patch: TMRaster);
var
  Methods: array[0..3] of TCVTOOLResizeMethod;
  Edges: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  D: TRasterPlane8;
  I: Integer;
begin
  Methods[0] := rmNearest; Methods[1] := rmLinear;
  Methods[2] := rmArea; Methods[3] := rmCubic;
  Names[0] := 'nearest'; Names[1] := 'linear';
  Names[2] := 'area'; Names[3] := 'cubic';
  Cols[0] := CvAccentRose; Cols[1] := CvAccent;
  Cols[2] := CvAccentGreen; Cols[3] := CvAccentViolet;
  for I := 0 to 3 do
    begin
      D := ResizePlane(Board, BoardW div 4, BoardH div 4, Methods[I]);
      Edges[I] := StripeRange(D);
      D.Free;
      Page.AddMetric('EDGE_' + IntToStr(I), CvFmtFloat(Edges[I], 2));
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Edges, Names, Cols, 82, 58, 20, 82, 62, 1);
  Patch.DrawText('stripe contrast left after a quarter size copy', 4, 126, 9, CvDim);
  Patch.DrawText('only area knows how many source pixels a cell covers', 4, 140, 9,
    CvAccentCyan);
  Page.AddCard('Downscaling needs a footprint',
    'Nearest, linear and cubic look at a fixed neighbourhood, which is too small ' +
    'once the output cell covers four pixels. Area sums the whole footprint, so it ' +
    'is the only kernel here that halves the stripe contrast instead of copying it.',
    CvFmtInt(Round(Edges[2])) + ' levels area', Patch, CvAccentGreen);
end;

{ ---- card 3: the scale factor -------------------------------------------- }

procedure BuildFactorCard(const Page: TCVPage; const Board: TRasterPlane8;
  const Patch: TMRaster);
var
  F: array[0..2] of Double;
  Edges: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  D: TRasterPlane8;
  I, W, H: Integer;
begin
  F[0] := 0.75; F[1] := 0.5; F[2] := G653FactorMin / 100;
  Cols[0] := CvAccentLime; Cols[1] := CvAccent; Cols[2] := CvAccentRose;
  for I := 0 to 2 do
    begin
      W := Round(BoardW * F[I]);
      H := Round(BoardH * F[I]);
      D := ResizePlane(Board, W, H, rmArea);
      Edges[I] := StripeRange(D);
      D.Free;
      Names[I] := CvFmtFloat(F[I], 2) + 'x';
      Page.AddMetric('FACTOR' + IntToStr(I), CvFmtFloat(Edges[I], 2));
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Edges, Names, Cols, 82, 58, 46, 96, 66, 1);
  Patch.DrawText('stripe contrast of an area copy at 0.75 / 0.50 / ' +
    CvFmtFloat(F[2], 2), 4, 126, 9, CvDim);
  Patch.DrawText('contrast falls once the cell spans four of six pixels', 4, 140, 9,
    CvAccentCyan);
  Page.AddCard('The factor decides how bad it gets',
    'Area only averages what the footprint covers. At three quarters and a half ' +
    'the cell spans two source pixels, less than the stripe half period, so the ' +
    'contrast is untouched; at a quarter the cell spans four of six and the ' +
    'contrast halves. The footprint, not the factor alone, decides.',
    CvFmtInt(Round(Edges[2])) + ' at ' + CvFmtFloat(F[2], 2), Patch, CvAccent);
  Page.AddCardParam(Page.CardCount - 1, 'FACTORMIN', IntToStr(G653FactorMin));
end;

{ ---- card 4: levels on the way up ---------------------------------------- }

procedure BuildUpCard(const Page: TCVPage; const Board: TRasterPlane8;
  const Patch: TMRaster);
var
  Methods: array[0..2] of TCVTOOLResizeMethod;
  Levels: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  D: TRasterPlane8;
  I: Integer;
begin
  Methods[0] := rmNearest; Methods[1] := rmLinear; Methods[2] := rmCubic;
  Names[0] := 'nearest'; Names[1] := 'linear'; Names[2] := 'cubic';
  Cols[0] := CvAccentRose; Cols[1] := CvAccent; Cols[2] := CvAccentViolet;
  for I := 0 to 2 do
    begin
      D := ResizePlane(Board, BoardW * G653UpMax, BoardH * G653UpMax, Methods[I]);
      Levels[I] := LevelCount(D);
      D.Free;
      Page.AddMetric('UP_LEVELS_' + IntToStr(I), CvFmtInt(Round(Levels[I])));
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Levels, Names, Cols, 82, 58, 46, 96, 66, 0);
  Patch.DrawText('distinct grey values after a ' + IntToStr(G653UpMax) + ' times blow up', 4, 126, 9, CvDim);
  Patch.DrawText('nearest copies values, the other two invent them', 4, 140, 9,
    CvAccentCyan);
  Page.AddCard('Enlarging is interpolation',
    'Nearest repeats source values, so the level count is capped by the source. ' +
    'Linear and cubic evaluate between samples on the ramp, so they produce ' +
    'values the source never held - which is what removes the staircase.',
    CvFmtInt(Round(Levels[2])) + ' levels', Patch, CvAccentViolet);
  Page.AddCardParam(Page.CardCount - 1, 'UPMAX', IntToStr(G653UpMax));
end;

{ ---- card 5: cubic overshoot --------------------------------------------- }

procedure BuildOvershootCard(const Page: TCVPage; const Board: TRasterPlane8;
  const Patch: TMRaster);
var
  Ms: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  D: TRasterPlane8;
  I: Integer;

begin

  Names[0] := 'nearest'; Names[1] := 'linear'; Names[2] := 'cubic';
  Cols[0] := CvAccentRose; Cols[1] := CvAccent; Cols[2] := CvAccentViolet;
  for I := 0 to 2 do
    begin
      case I of
        0: D := ResizePlane(Board, BoardW * 2, BoardH * 2, rmNearest);
        1: D := ResizePlane(Board, BoardW * 2, BoardH * 2, rmLinear);
      else
        D := ResizePlane(Board, BoardW * 2, BoardH * 2, rmCubic);
      end;
      Ms[I] := BumpCount(D);
      D.Free;
      Page.AddMetric('BUMP_' + IntToStr(I), CvFmtInt(Round(Ms[I])));
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Ms, Names, Cols, 82, 58, 46, 96, 66, 0);
  Patch.DrawText('local ridges and troughs on the disc edge', 4, 126,
    9, CvDim);
  Patch.DrawText('cubic rings either side of a hard edge', 4, 140, 9, CvAccentCyan);
  Page.AddCard('Cubic buys sharpness with ringing',
    'A bicubic kernel has negative lobes, so a black to white step overshoots ' +
    'before it settles and the ringing shows up as a one pixel ridge either ' +
    'side. Nearest and linear have non negative weights and cannot do it.',
    CvFmtInt(Round(Ms[2])) + ' bumps', Patch, CvAccentRose);
end;

{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Board: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Methods: array[0..3] of TCVTOOLResizeMethod;
  Ms: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  D: TRasterPlane8;
  I, J: Integer;
begin
  Methods[0] := rmNearest; Methods[1] := rmLinear;
  Methods[2] := rmArea; Methods[3] := rmCubic;
  Names[0] := 'nearest'; Names[1] := 'linear';
  Names[2] := 'area'; Names[3] := 'cubic';
  Cols[0] := CvAccentRose; Cols[1] := CvAccent;
  Cols[2] := CvAccentGreen; Cols[3] := CvAccentViolet;
  for I := 0 to 3 do
    begin
      Perf.Start;
      for J := 1 to 5 do
        begin
          D := ResizePlane(Board, BoardW div 2, BoardH div 2, Methods[I]);
          D.Free;
        end;
      Perf.Stop('cost_' + IntToStr(I), 'half size');
      Ms[I] := Perf.ByName('cost_' + IntToStr(I)).Milliseconds / 5;
      Page.AddMetric('COST_' + IntToStr(I) + '_MS', CvFmtFloat(Ms[I], 2));
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Ms, Names, Cols, 82, 58, 20, 82, 62, 2);
  { Kept short: this line is drawn inside the 360 px patch and a longer caption
    would end under the patch edge on machines with a wider UI font. }
  CvPatchText(Patch, 'ms per call, five calls averaged, 320 to 160 wide', 4, 126,
    9, CvDim);
  Patch.DrawText('neighbour count sets the bill, not the name', 4, 140, 9,
    CvAccentCyan);
  Page.AddCard('Cost is taps per output pixel',
    'Nearest reads one source pixel, linear four, cubic sixteen, and area reads ' +
    'as many as the footprint covers - four here. The kernel that removes ' +
    'aliasing is not the most expensive one; the smooth one is.',
    CvFmtFloat(Ms[3], 2) + ' ms cubic', Patch, CvAccent);
end;

procedure TCV653Page.Build;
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
    BuildChart(Board);

    NewPatch; BuildBaseCard(Self, Board, Patch);
    NewPatch; BuildMethodCard(Self, Board, Patch);
    NewPatch; BuildFactorCard(Self, Board, Patch);
    NewPatch; BuildUpCard(Self, Board, Patch);
    NewPatch; BuildOvershootCard(Self, Board, Patch);
    NewPatch; BuildCostCard(Self, Board, Patch, Perf);

    AddNote('ResizePlane(Src, DstW, DstH, Method) returns a new plane; the methods are rmNearest, rmLinear, rmArea, rmCubic.');
    AddNote('Downscaling needs the area footprint; enlarging needs interpolation; only cubic overshoots a hard edge.');
    AddNote('The chart is synthetic: period six stripes, a linear ramp, a hard disc of radius 40 and one diagonal hairline.');
  finally
    Perf.Free;
    if Board <> nil then Board.Free;
  end;
end;

constructor TCV653Page.Create;
begin
  inherited Create('_653_CvTool_ResizeMethods', 'Resize: nearest, linear, area, cubic',
    'Four kernels on one resolution chart, shrinking and growing.');
  FFactorMin := 25;
  FUpMax := 4;
  G653FactorMin := 25;
  G653UpMax := 4;
end;

function CreatePage: TCVPage;
begin
  Result := TCV653Page.Create;
end;

end.
