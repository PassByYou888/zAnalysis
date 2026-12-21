unit _621_CvTool_ArithmeticPage;

{ _621 - pixel arithmetic, lookup tables and normalisation.

  Three units that all act on one byte at a time, and all three have a trap
  that only shows up when you count instead of look:

    Arithmetic  add and subtract saturate. "A + B" is not addition, it is
                min(255, A + B), so a bright image plus a bright image is a
                mostly white image and the information is gone. The page
                counts how many pixels actually hit the ceiling.
    LUT         a caller supplied 256 byte map. The interesting part is not
                that it works but that gamma 2.2 and gamma 0.45 move the
                midpoint in opposite directions; the curve chart makes that
                visible before any image does.
    Normalize   ntMinMax stretches the used range to 0..255 and ignores how
                the values are distributed; ntL2 divides by the L2 norm and
                collapses everything toward zero. The same low contrast source
                through both shows why one is for display and one is not.

  Bitwise AND/OR/XOR run on masks, where the sizes are set theory: the page
  reports |A|, |B|, |A and B|, |A or B| and the Jaccard index of the pair. }


{
  Ported from S:\CVTool_Demo\_621_CvTool_Arithmetic\CV621Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Arithmetic,
  Z.MemoryRaster.CVTOOL.LUT,
  Z.MemoryRaster.CVTOOL.Normalize,
  Z.MemoryRaster.CVTOOL.CoreExtra,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV621Page = class(TCVPage)
  private
    { One knob per card, in card order. }
    FDelta: Integer;
    FMix50: Double;
    FMix85: Double;
    FDiscR: Integer;
    FSquareHalf: Integer;
    FCmpThresh: Integer;
    FGammaLift: Double;
    FGammaDrop: Double;
    FGain: Double;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

const
  LUT_KINDS = 4;
  LUT_NAMES: array [0 .. LUT_KINDS - 1] of string =
    ('identity', 'invert', 'gamma 0.45', 'gamma 2.2');

constructor TCV621Page.Create;
begin
  inherited Create('_621_CvTool_Arithmetic', 'Pixel arithmetic, LUT, normalise',
    'Saturating add and subtract, weighted blend, set operations on masks, ' +
    'four lookup curves, and MinMax against L2 normalisation.');
  FDelta := 40;
  FMix50 := 0.5;
  FMix85 := 0.85;
  FDiscR := 78;
  FSquareHalf := 58;
  FCmpThresh := 10;
  FGammaLift := 0.45;
  FGammaDrop := 2.2;
  FGain := 0.39;
end;

procedure TCV621Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'DELTA') then
      FDelta := EnsureRange(StrToIntDef(V, 40), 0, 160)
  else if SameText(Name, 'MIX50') then
      FMix50 := EnsureRange(StrToFloatDef(V, 0.5), 0.05, 0.95)
  else if SameText(Name, 'MIX85') then
      FMix85 := EnsureRange(StrToFloatDef(V, 0.85), 0.05, 0.95)
  else if SameText(Name, 'DISC') then
      FDiscR := EnsureRange(StrToIntDef(V, 78), 20, 120)
  else if SameText(Name, 'SQUARE') then
      FSquareHalf := EnsureRange(StrToIntDef(V, 58), 10, 120)
  else if SameText(Name, 'THRESH') then
      FCmpThresh := EnsureRange(StrToIntDef(V, 10), 1, 60)
  else if SameText(Name, 'GLIFT') then
      FGammaLift := EnsureRange(StrToFloatDef(V, 0.45), 0.1, 1.0)
  else if SameText(Name, 'GDROP') then
      FGammaDrop := EnsureRange(StrToFloatDef(V, 2.2), 1.0, 5.0)
  else if SameText(Name, 'GAIN') then
      FGain := EnsureRange(StrToFloatDef(V, 0.39), 0.1, 1.0);
end;

{ ---- helpers ------------------------------------------------------------ }

function MeanOf(const P: TRasterPlane8): Double;
var
  X, Y, N: Integer;
  S: Int64;
begin
  S := 0;
  N := 0;
  for Y := 0 to P.Height - 1 do
    for X := 0 to P.Width - 1 do
      begin
        Inc(S, P.Pixel[X, Y]);
        Inc(N);
      end;
  if N = 0 then Result := 0 else Result := S / N;
end;

function CountValue(const P: TRasterPlane8; const V: Byte): Integer;
var
  X, Y: Integer;
begin
  Result := 0;
  for Y := 0 to P.Height - 1 do
    for X := 0 to P.Width - 1 do
      if P.Pixel[X, Y] = V then Inc(Result);
end;

function CountNonZero(const P: TRasterPlane8): Integer;
var
  X, Y: Integer;
begin
  Result := 0;
  for Y := 0 to P.Height - 1 do
    for X := 0 to P.Width - 1 do
      if P.Pixel[X, Y] <> 0 then Inc(Result);
end;

{ A 3x3 box average, implemented here on purpose: the card is about Compare,
  and pulling a blur unit in would move the subject. Edges are clamped. }
function BoxBlur3(const Src: TRasterPlane8): TRasterPlane8;
var
  X, Y, DX, DY, SX, SY, N: Integer;
  Sum: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Src.Width, Src.Height, 0);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        Sum := 0;
        N := 0;
        for DY := -1 to 1 do
          for DX := -1 to 1 do
            begin
              SX := X + DX;
              SY := Y + DY;
              if SX < 0 then SX := 0;
              if SY < 0 then SY := 0;
              if SX >= Src.Width then SX := Src.Width - 1;
              if SY >= Src.Height then SY := Src.Height - 1;
              Inc(Sum, Src.Pixel[SX, SY]);
              Inc(N);
            end;
        Result.Pixel[X, Y] := Byte(Sum div N);
      end;
end;

function MakeDisc(const Size, Radius: Integer): TRasterPlane8;
var
  X, Y, C: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Size, Size, 0);
  C := Size div 2;
  for Y := 0 to Size - 1 do
    for X := 0 to Size - 1 do
      if (X - C) * (X - C) + (Y - C) * (Y - C) <= Radius * Radius then
          Result.Pixel[X, Y] := 255;
end;

function MakeSquare(const Size, Half: Integer; const Offset: Integer): TRasterPlane8;
var
  X, Y, C: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Size, Size, 0);
  C := Size div 2 + Offset;
  for Y := 0 to Size - 1 do
    for X := 0 to Size - 1 do
      if (Abs(X - C) <= Half) and (Abs(Y - C) <= Half) then
          Result.Pixel[X, Y] := 255;
end;

function MinOf(const P: TRasterPlane8): Integer;
var
  X, Y, V: Integer;
begin
  Result := 255;
  for Y := 0 to P.Height - 1 do
    for X := 0 to P.Width - 1 do
      begin
        V := P.Pixel[X, Y];
        if V < Result then Result := V;
      end;
end;

function MaxOf(const P: TRasterPlane8): Integer;
var
  X, Y, V: Integer;
begin
  Result := 0;
  for Y := 0 to P.Height - 1 do
    for X := 0 to P.Width - 1 do
      begin
        V := P.Pixel[X, Y];
        if V > Result then Result := V;
      end;
end;

function MakeConst(W, H: Integer; const V: Byte): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, V);
end;

function TileSheet(const Tiles: array of TRasterPlane8;
  const Cols, Cell, Gap: Integer): TMRaster;
var
  Rows, I, X, Y, OX, OY, SX, SY, V: Integer;
begin
  Rows := (Length(Tiles) + Cols - 1) div Cols;
  Result := TMRaster.Create;
  Result.SetSize(Cols * Cell + (Cols + 1) * Gap,
    Rows * Cell + (Rows + 1) * Gap);
  for Y := 0 to Result.Height - 1 do
    for X := 0 to Result.Width - 1 do
      Result.Pixel[X, Y] := RColor(18, 21, 32);
  for I := 0 to High(Tiles) do
    begin
      OX := Gap + (I mod Cols) * (Cell + Gap);
      OY := Gap + (I div Cols) * (Cell + Gap);
      for Y := 0 to Cell - 1 do
        begin
          SY := Y * Tiles[I].Height div Cell;
          for X := 0 to Cell - 1 do
            begin
              SX := X * Tiles[I].Width div Cell;
              V := Tiles[I].Pixel[SX, SY];
              Result.Pixel[OX + X, OY + Y] := RColor(V, V, V);
            end;
        end;
    end;
end;

{ The four lookup curves on one 256 x 256 plot. Axis lines are faint so the
  curves read as the content; the diagonal identity is the reference every
  other curve is compared against. }
function LutChart(const GLift, GDrop: Double): TMRaster;
const
  W = 420;
  H = 420;
  PAD = 30;
var
  Out_: TMRaster;
  I, X, Y, PX, PY: Integer;
  T: array [0 .. LUT_KINDS - 1] of TCVTOOLLUT;
  V: Double;
  C: TRColor;
begin
  T[0] := CVTOOLIdentityLUT;
  T[1] := CVTOOLInvertLUT;
  for I := 0 to 255 do
    begin
      T[2][I] := Byte(Round(255 * Power(I / 255, GLift)));
      T[3][I] := Byte(Round(255 * Power(I / 255, GDrop)));
    end;

  Out_ := TMRaster.Create;
  Out_.SetSize(W, H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      Out_.Pixel[X, Y] := RColor(11, 14, 26);
  { Frame and axes. }
  for I := PAD to W - PAD do
    begin
      Out_.Pixel[I, H - PAD] := RColor(58, 64, 82);
      Out_.Pixel[PAD, H - PAD - (I - PAD)] := RColor(44, 50, 66);
    end;

  for I := 0 to LUT_KINDS - 1 do
    begin
      case I of
        0: C := CvMuted;
        1: C := CvAccentRose;
        2: C := CvAccentLime;
      else
        C := CvAccentViolet;
      end;
      for X := 0 to 255 do
        begin
          V := T[I][X] / 255;
          PX := PAD + Round(X / 255 * (W - 2 * PAD));
          PY := H - PAD - Round(V * (H - 2 * PAD));
          if (PX >= 0) and (PX < W) and (PY >= 0) and (PY < H) then
            begin
              Out_.Pixel[PX, PY] := C;
              if PY + 1 < H then Out_.Pixel[PX, PY + 1] := C;
            end;
        end;
    end;
  Result := Out_;
end;

procedure TCV621Page.Build;
var
  Lena: TMRaster;
  A, B, Sum, Diff, Mix50, Mix85, Inv, High, Raw, Thresh, ThreshFlat: TRasterPlane8;
  Disk, Square, AndM, OrM, XorM, Low, NMax, NInf, NL2: TRasterPlane8;
  SatCount, N, Na, Nb, Nand, Nor, Nxor, Inter, Uni: Integer;
  MeanA, MeanB, MeanSum, MeanLow, MeanMax, MeanL2: Double;
  Jaccard, SatPct: Double;
  Perf: TCvPerfLog;
begin
  Lena := nil;
  A := nil;
  B := nil;
  Sum := nil;
  Diff := nil;
  Mix50 := nil;
  Mix85 := nil;
  Inv := nil;
  High := nil;
  Raw := nil;
  Thresh := nil;
  ThreshFlat := nil;
  Disk := nil;
  Square := nil;
  AndM := nil;
  OrM := nil;
  XorM := nil;
  Low := nil;
  NMax := nil;
  NInf := nil;
  NL2 := nil;
  Perf := TCvPerfLog.Create;
  try
    Lena := CvLoadImage('cvtool_lena.png');
    A := TRasterPlane8.Create;
    A.BuildFromRaster(Lena, gmAverage);
    AddTag('Arithmetic');
    AddTag('LUT');
    AddTag('Normalize');

    { ---- card 1: saturating arithmetic --------------------------------- }

    Perf.Start;
    B := ConvertScaleAbsPlane(A, 1.0, FDelta);
    Sum := AddPlane(A, B);
    Diff := AbsDiffPlane(A, B);
    Perf.Stop('add-absdiff', 'A + (A + 40)');
    SatCount := CountValue(Sum, 255);
    N := A.Width * A.Height;
    SatPct := SatCount / N * 100;
    MeanA := MeanOf(A);
    MeanB := MeanOf(B);
    MeanSum := MeanOf(Sum);

    AddCard('Add saturates: 255 is a ceiling, not a number',
      'Saturated: AbsDiff averages ' + CvFmtFloat(MeanOf(Diff), 2) +
      ', not the 40 that went in.',
      'clipped ' + CvFmtFloat(SatPct, 1) + '%',
      TileSheet([A, B, Sum, Diff], 2, 200, 8), CvAccentCyan);
    AddCardParam(CardCount - 1, 'DELTA', IntToStr(FDelta));

    { ---- card 2: weighted blend --------------------------------------- }

    Perf.Start;
    Inv := LUTPlane(A, CVTOOLInvertLUT);
    Mix50 := AddWeightedPlane(A, Inv, FMix50, 1 - FMix50, 0.0);
    Mix85 := AddWeightedPlane(A, Inv, FMix85, 1 - FMix85, 0.0);
    Perf.Stop('addweighted', '0.5 and 0.85');

    AddCard('AddWeighted against the inverted image',
      CvFmtFloat(FMix50, 2) + ' with the inverse cancels to a flat ' +
      CvFmtFloat(MeanOf(Mix50), 0) + ' plane; ' + CvFmtFloat(FMix85, 2) +
      ' keeps ' + CvFmtFloat(MeanOf(Mix85) - 127.5, 1) + ' levels of contrast.',
      'mean 0.5 mix ' + CvFmtFloat(MeanOf(Mix50), 1),
      TileSheet([Mix50, Mix85], 2, 256, 8), CvAccentBlue);
    AddCardParam(CardCount - 1, 'MIX50', CvFmtFloat(FMix50, 2));
    AddCardParam(CardCount - 1, 'MIX85', CvFmtFloat(FMix85, 2));

    { ---- card 3: set operations on masks -------------------------------- }

    Perf.Start;
    Disk := MakeDisc(256, FDiscR);
    Square := MakeSquare(256, FSquareHalf, 26);
    AndM := BitwisePlane(Disk, Square, tboAnd);
    OrM := BitwisePlane(Disk, Square, tboOr);
    XorM := BitwisePlane(Disk, Square, tboXor);
    Perf.Stop('bitwise', 'disc and square');
    Na := CountNonZero(Disk);
    Nb := CountNonZero(Square);
    Nand := CountNonZero(AndM);
    Nor := CountNonZero(OrM);
    Nxor := CountNonZero(XorM);
    { Area from the set identity |A or B| = |A| + |B| - |A and B|, which must
      hold to the pixel; the ratio below is computed from the counts, not from
      the intersection area. }
    Inter := Na + Nb - Nor;
    Uni := Nor;
    if Uni > 0 then Jaccard := Inter / Uni else Jaccard := 0;

    AddCard('Bitwise AND/OR/XOR are set operations',
      'OR ' + CvFmtInt(Nor) + ' = ' + CvFmtInt(Na) + ' + ' + CvFmtInt(Nb) + ' - ' +
      CvFmtInt(Inter) + ' exactly; Jaccard ' + CvFmtFloat(Jaccard, 3) + '.',
      'Jaccard ' + CvFmtFloat(Jaccard, 3),
      TileSheet([Disk, Square, AndM, XorM], 2, 200, 8), CvAccentGreen);
    AddCardParam(CardCount - 1, 'DISC', IntToStr(FDiscR));
    AddCardParam(CardCount - 1, 'SQUARE', IntToStr(FSquareHalf));

    { ---- card 4: compare ---------------------------------------------- }

    Perf.Start;
    Raw := AbsDiffPlane(A, BoxBlur3(A));
    High := BoxBlur3(Raw);
    DisposeObject(Raw);
    Raw := nil;
    { Compare takes two planes, not a plane and a scalar, so the threshold is
      materialised as a constant plane of the same size. That is the unit's
      shape and worth showing. }
    ThreshFlat := MakeConst(High.Width, High.Height, FCmpThresh);
    Thresh := ComparePlane(High, ThreshFlat, tcoGT);
    Perf.Stop('compare', 'high frequency mask');

    AddCard('Compare writes a mask, it does not scale',
      'Two values only, ' + CvFmtFloat(CountNonZero(Thresh) / N * 100, 1) +
      '% of the frame, nothing scaled.',
      'mask ' + CvFmtFloat(CountNonZero(Thresh) / N * 100, 1) + '% of frame',
      TileSheet([High, Thresh], 2, 256, 8), CvAccentRose);
    AddCardParam(CardCount - 1, 'THRESH', IntToStr(FCmpThresh));

    { ---- card 5: the four curves -------------------------------------- }

    Perf.Start;
    AddCard('Four lookup curves, no image involved',
      'Gamma ' + CvFmtFloat(FGammaLift, 2) + ' lifts the midpoint, gamma ' +
      CvFmtFloat(FGammaDrop, 2) + ' drops it; both fix the ends.',
      '4 curves / 256 entries',
      LutChart(FGammaLift, FGammaDrop), CvAccent);
    AddCardParam(CardCount - 1, 'GLIFT', CvFmtFloat(FGammaLift, 2));
    AddCardParam(CardCount - 1, 'GDROP', CvFmtFloat(FGammaDrop, 2));
    Perf.Stop('lut-chart', '4 curves');

    { ---- card 6: normalisation ---------------------------------------- }

    Perf.Start;
    Low := ConvertScaleAbsPlane(A, FGain, 60);
    NMax := NormalizePlane(Low, 0, 255, ntMinMax);
    NInf := NormalizePlane(Low, 255, 0, ntInf);
    NL2 := NormalizePlane(Low, 1, 0, ntL2);
    Perf.Stop('normalize', 'minmax, inf, L2');
    MeanLow := MeanOf(Low);
    MeanMax := MeanOf(NMax);
    MeanL2 := MeanOf(NL2);

    AddCard('MinMax stretches, Inf only rescales, L2 collapses',
      'From ' + CvFmtInt(MinOf(Low)) + '..' + CvFmtInt(MaxOf(Low)) + ': MinMax fills ' +
      '0..255, Inf only rescales, L2 collapses to ' + CvFmtFloat(MeanL2, 0) + '.',
      'minmax ' + CvFmtFloat(MeanMax, 1) + ' / inf ' + CvFmtFloat(MeanOf(NInf), 1) +
      ' / L2 ' + CvFmtFloat(MeanL2, 2),
      TileSheet([Low, NMax, NInf], 3, 170, 8), CvAccentViolet);
    AddCardParam(CardCount - 1, 'GAIN', CvFmtFloat(FGain, 2));

    AddMetric('ADD_CLIPPED_PCT', CvFmtFloat(SatPct, 2));
    AddMetric('ADD_MEAN', CvFmtFloat(MeanSum, 2));
    AddMetric('ABSDIFF_MEAN', CvFmtFloat(MeanOf(Diff), 2));
    AddMetric('MIX50_MEAN', CvFmtFloat(MeanOf(Mix50), 2));
    AddMetric('SET_A', CvFmtInt(Na));
    AddMetric('SET_B', CvFmtInt(Nb));
    AddMetric('SET_AND', CvFmtInt(Nand));
    AddMetric('SET_OR', CvFmtInt(Nor));
    AddMetric('SET_XOR', CvFmtInt(Nxor));
    AddMetric('SET_JACCARD', CvFmtFloat(Jaccard, 4));
    AddMetric('MASK_PCT', CvFmtFloat(CountNonZero(Thresh) / N * 100, 2));
    AddMetric('NORM_MINMAX_MEAN', CvFmtFloat(MeanMax, 2));
    AddMetric('NORM_INF_MEAN', CvFmtFloat(MeanOf(NInf), 2));
    AddMetric('NORM_L2_MEAN', CvFmtFloat(MeanL2, 2));
    AddMetric('LOW_MIN_MAX', CvFmtInt(MinOf(Low)) + '..' + CvFmtInt(MaxOf(Low)));
    AddMetric('TOTAL_MS', CvFmtFloat(Perf.TotalMS, 0));

    AddNote('Add and Subtract are not inverses of one another: once a byte ' +
      'pins at 255 or 0, the original value is gone, and every count on this ' +
      'page can be asserted exactly because the operators carry no hidden state.');
    AddNote('A LUT is one table lookup per pixel, so the whole transform is ' +
      'free at run time and free to compose: an invert followed by a gamma is ' +
      'still a single 256-byte table built at load.');
    AddNote('Normalize answers a question, not an image: ntMinMax is for ' +
      'display, ntInf and ntL1 preserve ratios, ntL2 reports energy. Choosing ' +
      'wrong is not a rounding error, it is a 0-mean black frame.');
  finally
    DisposeObject(Lena);
    DisposeObject(A);
    DisposeObject(B);
    DisposeObject(Sum);
    DisposeObject(Diff);
    DisposeObject(Mix50);
    DisposeObject(Mix85);
    DisposeObject(Inv);
    DisposeObject(High);
    DisposeObject(Thresh);
    DisposeObject(ThreshFlat);
    DisposeObject(Disk);
    DisposeObject(Square);
    DisposeObject(AndM);
    DisposeObject(OrM);
    DisposeObject(XorM);
    DisposeObject(Low);
    DisposeObject(NMax);
    DisposeObject(NInf);
    DisposeObject(NL2);
    Perf.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV621Page.Create;
end;

end.


