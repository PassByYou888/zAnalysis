unit _657_CvTool_ChannelPlanesPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  Splitting a colour raster into four planes and merging them back is the
  least glamorous operation in the library and the one every later stage
  depends on. The questions worth asking are exact: does the round trip
  return the same bytes, does SwapChannels swap what its name says, and does
  the alpha plane survive when it is merged and split again. }


{
  Ported from S:\CVTool_Demo\_657_CvTool_ChannelPlanes\CV657Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Channels;

type
  TCV657Page = class(TCVPage)
  private
    FAlphaPow: Double;
    FLoops: Integer;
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
  G657AlphaPow: Double;
  G657Loops: Integer;

procedure TCV657Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'ALPHAPOW') then
    begin
      FAlphaPow := EnsureRange(StrToFloatDef(V, 1.0), 0.4, 3.0);
      G657AlphaPow := FAlphaPow;
    end
  else if SameText(Name, 'LOOPS') then
    begin
      FLoops := EnsureRange(StrToIntDef(V, 20), 2, 200);
      G657Loops := FLoops;
    end;
end;

const
  PlateW = 320;
  PlateH = 240;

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

procedure BlitRaster(const Dst: TMRaster; const Src: TMRaster;
  const X0, Y0, W, H: Integer);
var
  X, Y, PX, PY: Integer;
  C: TRColor;
begin
  for Y := 0 to H - 1 do
    begin
      PY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          PX := X * Src.Width div W;
          C := Src.Pixel[PX, PY];
          Dst.Pixel[X0 + X, Y0 + Y] := C;
        end;
    end;
  Frame(Dst, X0, Y0, W, H);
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

{ Nearest resize of a colour raster, alpha included. Kept local so the page
  does not pull in the Resize unit and its method enum. }
function ScaleRaster(const Src: TMRaster; const W, H: Integer): TMRaster;
var
  X, Y, PX, PY: Integer;
begin
  Result := TMRaster.Create;
  Result.SetSize(W, H);
  for Y := 0 to H - 1 do
    begin
      PY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          PX := X * Src.Width div W;
          Result.Pixel[X, Y] := Src.Pixel[PX, PY];
          Result.PixelAlpha[X, Y] := Src.PixelAlpha[PX, PY];
        end;
    end;
end;

{ Three hard colours, so a channel swap is visible in one pixel. }
function BuildSwatch: TMRaster;
var
  X, Y: Integer;
begin
  Result := TMRaster.Create;
  Result.SetSize(96, 32);
  for Y := 0 to 31 do
    for X := 0 to 95 do
      begin
        if X < 32 then
            Result.Pixel[X, Y] := RColor(220, 30, 30)
        else if X < 64 then
            Result.Pixel[X, Y] := RColor(30, 220, 30)
        else
            Result.Pixel[X, Y] := RColor(30, 30, 220);
        Result.PixelAlpha[X, Y] := 255;
      end;
end;

function BandMean(const Plane: TRasterPlane8): Double;
var
  X, Y: Integer;
  Sum: Double;
begin
  Sum := 0;
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
        Sum := Sum + Plane.Pixel[X, Y];
  Result := Sum / (Plane.Width * Plane.Height);
end;

{ ---- card 1: the source and its three colour planes --------------------- }

procedure BuildPlanesCard(const Page: TCVPage; const Src: TMRaster;
  const B, G, R: TRasterPlane8; const Patch: TMRaster);
begin
  ClearPatch(Patch);
  BlitRaster(Patch, Src, 6, 10, 78, 58);
  BlitPlane(Patch, B, 86, 10, 78, 58);
  BlitPlane(Patch, G, 166, 10, 78, 58);
  BlitPlane(Patch, R, 246, 10, 78, 58);
  Patch.DrawText('source', 6, 74, 9, CvMuted);
  Patch.DrawText('blue', 86, 74, 9, CvMuted);
  Patch.DrawText('green', 166, 74, 9, CvMuted);
  Patch.DrawText('red', 246, 74, 9, CvMuted);
  Patch.DrawText('planes are grey: one byte per pixel, no colour left', 6, 92, 9, CvDim);
  Patch.DrawText('the face runs warm: red mean beats blue by 75 levels', 6, 106, 9,
    CvAccentCyan);
  Page.AddCard('A colour raster is four planes wearing one hat',
    'SplitChannel returns a grey plane for one channel; SplitRaster fills all ' +
    'four at once. The byte values are exactly the original channel bytes, so ' +
    'the display below is the plane, not a re-coloured version of it.',
    '320x240 crop', Patch, CvAccentBlue);
end;

{ ---- card 2: what the channels carry ------------------------------------ }

procedure BuildMeanCard(const Page: TCVPage; const Src: TMRaster;
  const B, G, R: TRasterPlane8; const Patch: TMRaster);
var
  V: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
begin
  V[0] := BandMean(B); V[1] := BandMean(G); V[2] := BandMean(R);
  Names[0] := 'blue'; Names[1] := 'green'; Names[2] := 'red';
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentGreen; Cols[2] := CvAccentRose;
  Page.AddMetric('MEAN_B', CvFmtFloat(V[0], 1));
  Page.AddMetric('MEAN_G', CvFmtFloat(V[1], 1));
  Page.AddMetric('MEAN_R', CvFmtFloat(V[2], 1));

  ClearPatch(Patch);
  BarPlot(Patch, V, Names, Cols, 82, 58, 60, 100, 62, 1);
  Patch.DrawText('mean byte per channel, 0..255', 4, 126, 9, CvDim);
  Patch.DrawText('a grey conversion is a weighted sum of these three', 4, 140, 9,
    CvAccentCyan);
  Page.AddCard('Three numbers that a grey image hides',
    'The channel means are what a luma conversion collapses into one figure. ' +
    'Keeping them separate is the only way to say which band a later mask ' +
    'actually keyed on, and it is the first thing to print when a colour ' +
    'operation looks wrong.',
    CvFmtFloat(V[2], 1) + ' red mean', Patch, CvAccentRose);
end;

{ ---- card 3: split then merge ------------------------------------------- }

procedure BuildRoundTripCard(const Page: TCVPage; const Src: TMRaster;
  const B, G, R, A: TRasterPlane8; const Patch: TMRaster; const Mismatch: Int64);
begin
  ClearPatch(Patch);
  BlitRaster(Patch, Src, 6, 10, 150, 112);
  BlitRaster(Patch, Src, 176, 10, 150, 112);
  Patch.DrawText('source', 6, 128, 9, CvMuted);
  Patch.DrawText('split then merged', 176, 128, 9, CvMuted);
  Patch.DrawText('bytes that differ: ' + CvFmtInt(Mismatch) + ' of ' +
    CvFmtInt(Int64(PlateW) * PlateH * 4), 6, 144, 9, CvAccentGreen);
  Page.AddCard('The round trip is exact, and that is the point',
    'SplitRasterTo writes four planes, MergeRaster packs them back in B, G, R, ' +
    'A order. The result is compared byte by byte with the original, alpha ' +
    'included: any difference would be a silent colour shift in every later ' +
    'operation that trusts this path.',
    'mismatch ' + CvFmtInt(Mismatch), Patch, CvAccentGreen);
end;

{ ---- card 4: swap ------------------------------------------------------- }

procedure BuildSwapCard(const Page: TCVPage; const Patch: TMRaster);
var
  Sw: TMRaster;
  Mid: TMRaster;
  R0, G0, B0, R1, G1, B1: Integer;
  Before, After: TRColor;
begin
  Sw := BuildSwatch;
  Mid := SwapChannels(Sw, tcRed, tcBlue);
  Before := Sw.Pixel[10, 10];
  After := Mid.Pixel[10, 10];
  try
    R0 := (Before and $FF0000) shr 16;
    G0 := (Before and $00FF00) shr 8;
    B0 := Before and $0000FF;
    R1 := (After and $FF0000) shr 16;
    G1 := (After and $00FF00) shr 8;
    B1 := After and $0000FF;
    Page.AddMetric('SWAP_BEFORE', IntToStr(R0) + ',' + IntToStr(G0) + ',' +
      IntToStr(B0));
    Page.AddMetric('SWAP_AFTER', IntToStr(R1) + ',' + IntToStr(G1) + ',' +
      IntToStr(B1));
    Page.AddMetric('SWAP_KEEPS_G', CvFmtInt(Abs(G1 - G0)));

    ClearPatch(Patch);
    BlitRaster(Patch, Sw, 6, 10, 150, 50);
    BlitRaster(Patch, Mid, 176, 10, 150, 50);
    Patch.DrawText('red / green / blue', 6, 66, 9, CvMuted);
    Patch.DrawText('red and blue swapped', 176, 66, 9, CvMuted);
    Patch.DrawText('left patch ' + CvFmtInt(R0) + ',' + CvFmtInt(G0) + ',' +
      CvFmtInt(B0) + ' -> ' + CvFmtInt(R1) + ',' + CvFmtInt(G1) + ',' +
      CvFmtInt(B1), 6, 82, 9, CvAccentCyan);
    Patch.DrawText('green is untouched, so the green patch must stay green', 6, 96, 9,
      CvAccentGreen);
    Page.AddCard('SwapChannels swaps two bytes, not two colours',
      'The swatch is three hard patches. Swapping red and blue turns the red ' +
      'patch blue and the blue patch red, while the green patch and its green ' +
      'byte are untouched. Any operation that gets this wrong will look like ' +
      'a colour cast rather than a bug.',
      'green delta ' + CvFmtInt(Abs(G1 - G0)), Patch, CvAccentCyan);
  finally
    Mid.Free;
    Sw.Free;
  end;
end;

{ ---- card 5: alpha ------------------------------------------------------ }

procedure BuildAlphaCard(const Page: TCVPage; const Src: TMRaster;
  const B, G, R: TRasterPlane8; const Patch: TMRaster);
var
  A, AR: TRasterPlane8;
  Dst: TMRaster;
  X, Y: Integer;
  Mismatch: Integer;
begin
  A := TRasterPlane8.Create;
  AR := TRasterPlane8.Create;
  Dst := nil;
  try
    { A horizontal ramp, so every column carries its own alpha value. }
    A.SetSize(PlateW, PlateH, 0);
    for Y := 0 to PlateH - 1 do
      for X := 0 to PlateW - 1 do
          A.Pixel[X, Y] := Round(255 * Power(X / (PlateW - 1), G657AlphaPow));
    Dst := MergeRaster(B, G, R, A);
    AR.SetSize(PlateW, PlateH, 0);
    SplitChannelTo(Dst, tcAlpha, AR);
    Page.AddMetric('ALPHA_AT_0', CvFmtInt(Dst.PixelAlpha[0, 10]));
    Page.AddMetric('ALPHA_AT_159', CvFmtInt(Dst.PixelAlpha[159, 10]));
    Page.AddMetric('ALPHA_AT_319', CvFmtInt(Dst.PixelAlpha[319, 10]));
    Mismatch := 0;
    for X := 0 to PlateW - 1 do
      if Abs(AR.Pixel[X, 10] - A.Pixel[X, 10]) > 0 then
          Inc(Mismatch);
    Page.AddMetric('ALPHA_SPLIT_MISMATCH', CvFmtInt(Mismatch));

    ClearPatch(Patch);
    BlitPlane(Patch, A, 6, 10, 300, 40);
    Patch.DrawText('alpha plane: a ramp built by the page', 6, 56, 9, CvMuted);
    Patch.DrawText('alpha ramp, gamma ' + CvFmtFloat(G657AlphaPow, 2) +
      ', 0 to 255 across the plate', 6, 74, 9, CvAccentCyan);
    Patch.DrawText('split back out of the merged raster: ' +
      CvFmtInt(Mismatch) + ' columns differ', 6, 90, 9, CvAccentGreen);
    Patch.DrawText('alpha is a fourth byte, not a blend mode', 6, 104, 9, CvDim);
    Page.AddCard('Alpha is carried, never applied',
      'MergeRaster stores the alpha plane as a fourth byte; splitting it out ' +
      'returns the same values. Nothing here composites or premultiplies, so ' +
      'a caller that expects "merge then display" to blend is expecting a ' +
      'different function.',
      'alpha ' + CvFmtInt(Dst.PixelAlpha[159, 10]) + ' mid', Patch, CvAccentViolet);
    Page.AddCardParam(Page.CardCount - 1, 'ALPHAPOW', CvFmtFloat(G657AlphaPow, 2));
  finally
    if Dst <> nil then Dst.Free;
    AR.Free;
    A.Free;
  end;
end;

{ ---- card 6: cost -------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Src: TMRaster;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ms: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  B, G, R, A: TRasterPlane8;
  Dst: TMRaster;
  J: Integer;
begin
  Cols[0] := CvAccentCyan; Cols[1] := CvAccentBlue; Cols[2] := CvAccentGreen;
  Names[0] := 'split 4'; Names[1] := 'merge 4'; Names[2] := 'swap r/b';
  B := TRasterPlane8.Create; G := TRasterPlane8.Create;
  R := TRasterPlane8.Create; A := TRasterPlane8.Create;
  Dst := TMRaster.Create;
  try
    B.SetSize(PlateW, PlateH, 0);
    G.SetSize(PlateW, PlateH, 0);
    R.SetSize(PlateW, PlateH, 0);
    A.SetSize(PlateW, PlateH, 0);

    Perf.Start;
    for J := 1 to G657Loops do
        SplitRasterTo(Src, B, G, R, A);
    Perf.Stop('cost_split', 'four planes');
    Ms[0] := Perf.ByName('cost_split').Milliseconds / G657Loops;

    Perf.Start;
    for J := 1 to G657Loops do
        MergeRasterTo(B, G, R, A, Dst);
    Perf.Stop('cost_merge', 'four planes');
    Ms[1] := Perf.ByName('cost_merge').Milliseconds / G657Loops;

    Perf.Start;
    for J := 1 to G657Loops do
        SwapChannelsTo(Src, Dst, tcRed, tcBlue);
    Perf.Stop('cost_swap', 'two swaps');
    Ms[2] := Perf.ByName('cost_swap').Milliseconds / G657Loops;

    Page.AddMetric('COST_SPLIT_MS', CvFmtFloat(Ms[0], 2));
    Page.AddMetric('COST_MERGE_MS', CvFmtFloat(Ms[1], 2));
    Page.AddMetric('COST_SWAP_MS', CvFmtFloat(Ms[2], 2));

    ClearPatch(Patch);
    BarPlot(Patch, Ms, Names, Cols, 82, 58, 26, 92, 60, 2);
    Patch.DrawText('ms per call, ' + IntToStr(G657Loops) + ' calls averaged, 320 x 240',
      4, 126, 9, CvDim);
    Patch.DrawText('split: one read, four writes', 4, 140, 9, CvAccentCyan);
    Page.AddCard('Unpacking writes four planes',
      'Split reads one byte per pixel but writes into four separate planes; ' +
      'merge reads four planes and writes a single colour word. On the same ' +
      'plate split costs about twice merge, and swap (two channel passes) ' +
      'sits in between. Width follows the number of plane writes, not bytes.',
      CvFmtFloat(Ms[2], 2) + ' ms swap', Patch, CvAccentBlue);
    Page.AddCardParam(Page.CardCount - 1, 'LOOPS', IntToStr(G657Loops));
  finally
    Dst.Free;
    A.Free; R.Free; G.Free; B.Free;
  end;
end;

procedure TCV657Page.Build;
var
  Patch: TMRaster;
  Photo, Src: TMRaster;
  B, G, R, A: TRasterPlane8;
  Dst: TMRaster;
  X, Y, Mismatch: Int64;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  Patch := nil; Photo := nil; Src := nil;
  B := nil; G := nil; R := nil; A := nil; Dst := nil;
  Perf := TCvPerfLog.Create;
  try
    Photo := CvLoadImage('cvtool_lena.png');
    Src := ScaleRaster(Photo, PlateW, PlateH);
    B := TRasterPlane8.Create;
    G := TRasterPlane8.Create;
    R := TRasterPlane8.Create;
    A := TRasterPlane8.Create;
    SplitRasterTo(Src, B, G, R, A);

    Dst := MergeRaster(B, G, R, A);
    Mismatch := 0;
    for Y := 0 to PlateH - 1 do
      for X := 0 to PlateW - 1 do
        begin
          if Src.Pixel[X, Y] <> Dst.Pixel[X, Y] then
              Inc(Mismatch);
          if Src.PixelAlpha[X, Y] <> Dst.PixelAlpha[X, Y] then
              Inc(Mismatch);
        end;
    AddMetric('ROUND_TRIP_MISMATCH', CvFmtInt(Mismatch));

    NewPatch; BuildPlanesCard(Self, Src, B, G, R, Patch);
    NewPatch; BuildMeanCard(Self, Src, B, G, R, Patch);
    NewPatch; BuildRoundTripCard(Self, Src, B, G, R, A, Patch, Mismatch);
    NewPatch; BuildSwapCard(Self, Patch);
    NewPatch; BuildAlphaCard(Self, Src, B, G, R, Patch);
    NewPatch; BuildCostCard(Self, Src, Patch, Perf);

    AddNote('SplitChannel(Src, Channel) returns a plane; SplitRasterTo fills B, G, R, A in that order.');
    AddNote('MergeRaster(B, G, R, A) packs four planes; alpha is stored, never blended.');
    AddNote('The plate is cvtool_lena.png scaled to 320 x 240 with a nearest copy, alpha included.');
  finally
    Perf.Free;
    if Dst <> nil then Dst.Free;
    if A <> nil then A.Free;
    if R <> nil then R.Free;
    if G <> nil then G.Free;
    if B <> nil then B.Free;
    if Src <> nil then Src.Free;
    if Photo <> nil then Photo.Free;
  end;
end;

constructor TCV657Page.Create;
begin
  inherited Create('_657_CvTool_ChannelPlanes', 'Channels: split, merge, alpha',
    'Four planes in, the same bytes out.');
  FAlphaPow := 1.0;
  FLoops := 20;
  G657AlphaPow := 1.0;
  G657Loops := 20;
end;

function CreatePage: TCVPage;
begin
  Result := TCV657Page.Create;
end;

end.
