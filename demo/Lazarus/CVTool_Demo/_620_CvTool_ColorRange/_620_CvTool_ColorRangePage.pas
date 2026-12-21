unit _620_CvTool_ColorRangePage;

{ _620 - colour spaces and range masks: why HSV is the right space for "find
  that colour", and where a plain RGB box fails.

  The Color unit offers three things worth measuring rather than admiring:

    RasterToHSV / HSVToRaster
            H in the red channel, S in green, V in blue, so a mask over the
            HSV image is a mask over hue, saturation and value independently.
    InRangeRaster
            a three channel box test, and the same call works on the HSV image,
            which is exactly the point of the first card.
    InRangePlane
            the single plane version, used here for a luminance band.

  The page runs one skin tone selection three ways - HSV box, RGB box, and a
  hue free luminance band - and reports coverage for each, then sweeps the
  saturation floor to show that a range mask is a knob, not a classifier.
  CompareAlpha closes the set: alpha is part of the comparison only when asked
  for. }


{
  Ported from S:\CVTool_Demo\_620_CvTool_ColorRange\CV620Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Color,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV620Page = class(TCVPage)
  private
    { The three boxes the page compares, as live bounds. }
    FHMax: Integer;
    FSMin: Integer;
    FVMin: Integer;
    FRMin: Integer;
    FBandLo: Integer;
    FBandHi: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

const
  HRANGE = 180;
  SWEEP_COUNT = 4;
  SWEEP_S_FLOOR: array [0 .. SWEEP_COUNT - 1] of Integer = (30, 60, 90, 120);

constructor TCV620Page.Create;
begin
  inherited Create('_620_CvTool_ColorRange', 'Colour spaces and range masks',
    'HSV channel split, the same skin selection through an HSV box, an RGB box ' +
    'and a luminance band, a saturation sweep, and the alpha switch.');
  FHMax := 25;
  FSMin := 60;
  FVMin := 60;
  FRMin := 120;
  FBandLo := 100;
  FBandHi := 160;
end;

procedure TCV620Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'HMAX') then
      FHMax := EnsureRange(StrToIntDef(V, 25), 5, 90)
  else if SameText(Name, 'SMIN') then
      FSMin := EnsureRange(StrToIntDef(V, 60), 0, 220)
  else if SameText(Name, 'VMIN') then
      FVMin := EnsureRange(StrToIntDef(V, 60), 0, 220)
  else if SameText(Name, 'RMIN') then
      FRMin := EnsureRange(StrToIntDef(V, 120), 40, 240)
  else if SameText(Name, 'LO') then
      FBandLo := EnsureRange(StrToIntDef(V, 100), 0, 250)
  else if SameText(Name, 'HI') then
      FBandHi := EnsureRange(StrToIntDef(V, 160), 5, 255);
  if FBandHi <= FBandLo then
      FBandHi := Min(255, FBandLo + 5);
end;

{ ---- helpers ------------------------------------------------------------ }

{ One channel of a raster as an 8 bit plane. The HSV image keeps H in red,
  S in green and V in blue, so index 0, 1 and 2 read those three directly;
  TRColor is a packed Cardinal, so channels come from RColor2F instead of field
  access, which keeps byte order owned by one place. }
function ChannelPlane(const Src: TMRaster; const Channel: Integer): TRasterPlane8;
var
  X, Y: Integer;
  R, G, B: TGeoFloat;
  V: Double;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Src.Width, Src.Height, 0);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        RColor2F(Src.Pixel[X, Y], R, G, B);
        case Channel of
          0: V := R;
          1: V := G;
        else
          V := B;
        end;
        Result.Pixel[X, Y] := Byte(Round(Min(255.0, Max(0.0, V * 255))));
      end;
end;

{ Tints every masked pixel with Accent and darkens the rest, so a mask is read
  as a selection on the photograph rather than as a black and white plate. }
function MaskOverlay(const Src: TMRaster; const Mask: TRasterPlane8;
  const Accent: TRColor): TMRaster;
var
  X, Y: Integer;
  R, G, B, AR_, AG, AB: TGeoFloat;
begin
  Result := Src.Clone;
  RColor2F(Accent, AR_, AG, AB);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        RColor2F(Src.Pixel[X, Y], R, G, B);
        if Mask.Pixel[X, Y] > 127 then
            Result.Pixel[X, Y] := RColor(Round((R * 0.30 + AR_ * 0.70) * 255),
              Round((G * 0.30 + AG * 0.70) * 255),
              Round((B * 0.30 + AB * 0.70) * 255))
        else
            Result.Pixel[X, Y] := RColor(Round(R * 0.45 * 255),
              Round(G * 0.45 * 255), Round(B * 0.45 * 255));
      end;
end;

function Coverage(const Mask: TRasterPlane8): Double;
var
  X, Y, Hit, N: Integer;
begin
  Hit := 0;
  N := 0;
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      begin
        if Mask.Pixel[X, Y] > 127 then Inc(Hit);
        Inc(N);
      end;
  if N = 0 then Result := 0 else Result := Hit / N * 100;
end;

{ Colour tile sheet: same composition rule as the plane one, but the destination
  keeps all channels, because the point of the first card is that hue, saturation
  and value look different from a grey conversion of the photograph. }
function RasterTileSheet(const Tiles: array of TMRaster; const Cols, Cell,
  Gap: Integer): TMRaster;
var
  Rows, I, X, Y, OX, OY, SX, SY: Integer;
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
              Result.Pixel[OX + X, OY + Y] := Tiles[I].Pixel[SX, SY];
            end;
        end;
    end;
end;

function BarsChart(const Values: array of Double; const ColorA: TRColor;
  const MaxV: Double): TMRaster;
const
  W = 660;
  H = 280;
  LEFT = 34;
  RIGHT = 12;
  TOP = 18;
  BASE = 244;
var
  Out_: TMRaster;
  I, K, X, Y, N, BW, TopY: Integer;
begin
  N := Length(Values);
  Out_ := TMRaster.Create;
  Out_.SetSize(W, H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      Out_.Pixel[X, Y] := RColor(11, 14, 26);
  for X := LEFT to W - RIGHT - 1 do
    Out_.Pixel[X, BASE] := RColor(58, 64, 82);
  if N > 0 then
    begin
      BW := (W - LEFT - RIGHT) div N;
      if BW < 1 then BW := 1;
      for I := 0 to N - 1 do
        begin
          TopY := BASE - Round((BASE - TOP) * Values[I] / MaxV);
          if TopY > BASE then TopY := BASE;
          if TopY < TOP then TopY := TOP;
          for Y := TopY to BASE - 1 do
            for K := LEFT + I * BW + 1 to LEFT + (I + 1) * BW - 2 do
              if (K >= 0) and (K < W) then
                  Out_.Pixel[K, Y] := ColorA;
        end;
    end;
  Result := Out_;
end;

procedure TCV620Page.Build;
var
  Lena: TMRaster;
  Hsv: TMRaster;
  HPlane, SPlane, VPlane, Gray: TRasterPlane8;
  MaskHsv, MaskRgb, MaskBand, MaskAlphaOff, MaskAlphaOn: TRasterPlane8;
  AlphaImg, AlphaHsv, HsvView, RgbView, BandView: TMRaster;
  SheetTiles: array of TMRaster;
  SweepVals: array of Double;
  CovHsv, CovRgb, CovBand, CovAlphaOff, CovAlphaOn: Double;
  I, X, Y, A, MinA, MaxA: Integer;
  Accent_: TRColor;
  Perf: TCvPerfLog;
begin
  Lena := nil;
  Hsv := nil;
  HPlane := nil;
  SPlane := nil;
  VPlane := nil;
  Gray := nil;
  MaskHsv := nil;
  MaskRgb := nil;
  MaskBand := nil;
  MaskAlphaOff := nil;
  MaskAlphaOn := nil;
  AlphaImg := nil;
  AlphaHsv := nil;
  HsvView := nil;
  RgbView := nil;
  BandView := nil;
  SheetTiles := nil;
  SweepVals := nil;
  Perf := TCvPerfLog.Create;
  try
    Lena := CvLoadImage('cvtool_lena.png');
    AddTag('Color');
    AddTag('InRange');

    { ---- card 1: the HSV channel split -------------------------------- }

    Perf.Start;
    Hsv := RasterToHSV(Lena, HRANGE);
    Perf.Stop('to-hsv', 'range ' + IntToStr(HRANGE));
    HPlane := ChannelPlane(Hsv, 0);
    SPlane := ChannelPlane(Hsv, 1);
    VPlane := ChannelPlane(Hsv, 2);

    SheetTiles := nil;
    SetLength(SheetTiles, 4);
    SheetTiles[0] := Lena.Clone;
    SheetTiles[1] := HPlane.ToRaster;
    SheetTiles[2] := SPlane.ToRaster;
    SheetTiles[3] := VPlane.ToRaster;

    AddCard('H, S and V as three independent images',
      'Top left is the source, then hue, saturation and value as grey planes. ' +
      'Hue wraps at ' + IntToStr(HRANGE) + ', so the hue plane is bright near 0 ' +
      'and falls off toward 90: the skin of the photograph sits in a narrow ' +
      'band, while the background wall covers the rest. Saturation separates ' +
      'skin from shadow, value separates skin from the dark table. A single ' +
      'RGB cube cannot express that, and the next two cards show what happens ' +
      'when it is asked to.',
      'HRange ' + IntToStr(HRANGE),
      RasterTileSheet(SheetTiles, 2, 200, 8), CvAccentCyan);

    { The tiles were only read by the sheet; the card owns the sheet, not them. }
    for I := 0 to High(SheetTiles) do
      if SheetTiles[I] <> nil then DisposeObject(SheetTiles[I]);
    SheetTiles := nil;

    { ---- card 2: HSV box ----------------------------------------------- }

    { OpenCV style hue is 0..179, skin around 0..25; saturation and value are
      floored so that shadows and highlights do not enter the mask. The HSV
      image is passed to the same three channel call: H is red, S is green, V
      is blue, so the box is a hue-saturation-value box. }
    Perf.Start;
    MaskHsv := InRangeRaster(Hsv, RColor(0, FSMin, FVMin),
      RColor(FHMax, 255, 255), False);
    CovHsv := Coverage(MaskHsv);
    Perf.Stop('inrange-hsv', CvFmtFloat(CovHsv, 1) + ' percent');
    Accent_ := CvAccentLime;
    HsvView := MaskOverlay(Lena, MaskHsv, Accent_);

    AddCard('HSV box: hue 0..' + IntToStr(FHMax) +
      ', saturation and value floored',
      'One InRangeRaster call on the HSV image, not on the photograph. The box ' +
      'selects ' + CvFmtFloat(CovHsv, 1) + ' percent of the frame: the face, ' +
      'the hands and the hat, and also the warm wall behind them, because that ' +
      'wall shares the hue band. A range mask separates a property, not an ' +
      'object: what it does buy is that the selection follows the face through ' +
      'shading and highlight, where an RGB box has to be widened until it ' +
      'leaks. The number is honest about the leak rather than tuned to hide it.',
      CvFmtFloat(CovHsv, 1) + '% of frame',
      HsvView, CvAccentLime);
    AddCardParam(CardCount - 1, 'HMAX', IntToStr(FHMax));
    AddCardParam(CardCount - 1, 'SMIN', IntToStr(FSMin));
    AddCardParam(CardCount - 1, 'VMIN', IntToStr(FVMin));

    { ---- card 3: RGB box ----------------------------------------------- }

    { The same intent expressed as a box in RGB. A box has to enclose every
      shaded and lit variant of the colour at once, so it either misses half the
      face or swallows half the wall. }
    Perf.Start;
    MaskRgb := InRangeRaster(Lena, RColor(FRMin, 80, 60), RColor(255, 200, 175),
      False);
    CovRgb := Coverage(MaskRgb);
    Perf.Stop('inrange-rgb', CvFmtFloat(CovRgb, 1) + ' percent');
    RgbView := MaskOverlay(Lena, MaskRgb, CvAccentRose);

    AddCard('RGB box: the same colour, a worse space',
      'The same intent written as an axis aligned box in RGB: ' +
      CvFmtFloat(CovRgb, 1) + ' percent of the frame. It is larger than the HSV ' +
      'selection by ' + CvFmtFloat(CovRgb - CovHsv, 1) + ' points, and the extra ' +
      'area is not skin: it is the warm wall and part of the table, because red ' +
      'and green move together with brightness in RGB while hue does not change ' +
      'with brightness at all. The box has to be loose enough to catch shaded ' +
      'skin, and that looseness is what leaks.',
      CvFmtFloat(CovRgb, 1) + '% of frame',
      RgbView, CvAccentRose);
    AddCardParam(CardCount - 1, 'RMIN', IntToStr(FRMin));

    { ---- card 4: plane band -------------------------------------------- }

    Gray := TRasterPlane8.Create;
    Gray.BuildFromRaster(Lena, gmAverage);
    Perf.Start;
    MaskBand := InRangePlane(Gray, FBandLo, FBandHi);
    CovBand := Coverage(MaskBand);
    Perf.Stop('inrange-plane', CvFmtFloat(CovBand, 1) + ' percent');
    BandView := MaskOverlay(Gray.ToRaster, MaskBand, CvAccentBlue);

    AddCard('InRangePlane: a luminance band, no colour at all',
      'The single plane call on the grey conversion, ' + IntToStr(FBandLo) + '..' +
      IntToStr(FBandHi) + ' inclusive, selects ' +
      CvFmtFloat(CovBand, 1) + ' percent of the frame. It has no idea what a ' +
      'colour is: it keeps midtones wherever they occur, so it covers the face ' +
      'and the wall together. The comparison with card 2 is the whole argument ' +
      'for doing the range test in a space where the selected property is ' +
      'isolated on its own axis.',
      CvFmtFloat(CovBand, 1) + '% of frame',
      BandView, CvAccentBlue);
    AddCardParam(CardCount - 1, 'LO', IntToStr(FBandLo));
    AddCardParam(CardCount - 1, 'HI', IntToStr(FBandHi));

    { ---- card 5: the saturation floor sweep ---------------------------- }

    SetLength(SweepVals, SWEEP_COUNT);
    for I := 0 to SWEEP_COUNT - 1 do
      begin
        Perf.Start;
        MaskAlphaOff := InRangeRaster(Hsv, RColor(0, SWEEP_S_FLOOR[I], 60),
          RColor(25, 255, 255), False);
        SweepVals[I] := Coverage(MaskAlphaOff);
        Perf.Stop('sweep-s-' + IntToStr(SWEEP_S_FLOOR[I]),
          CvFmtFloat(SweepVals[I], 1) + ' percent');
        DisposeObject(MaskAlphaOff);
        MaskAlphaOff := nil;
      end;

    AddCard('Moving the saturation floor: 30, 60, 90, 120',
      'Coverage falls from ' + CvFmtFloat(SweepVals[0], 1) + ' to ' +
      CvFmtFloat(SweepVals[3], 1) + ' percent as the floor rises, and the parts ' +
      'that leave the mask are the least saturated ones: forehead highlight, ' +
      'neck shadow, the edge where skin meets hair. A range mask is a knob, not ' +
      'a classifier, and this is the knob that decides how much of the face ' +
      'survives.',
      CvFmtFloat(SweepVals[0], 1) + '% -> ' + CvFmtFloat(SweepVals[3], 1) + '%',
      BarsChart(SweepVals, CvAccentLime, Max(1.0, SweepVals[0] * 1.1)),
      CvAccentGreen);

    { ---- card 6: CompareAlpha ------------------------------------------ }

    { A synthetic alpha ramp: the left edge of the image is transparent and the
      right edge opaque, so CompareAlpha has something to switch on. The ramp
      has to be converted to HSV first, because the box below is a hue box and
      a hue box applied to RGB selects nothing. }
    AlphaImg := Lena.Clone;
    for Y := 0 to AlphaImg.Height - 1 do
      for X := 0 to AlphaImg.Width - 1 do
        begin
          A := Round(X / Max(1, AlphaImg.Width - 1) * 255);
          AlphaImg.PixelAlpha[X, Y] := A;
        end;
    AlphaHsv := RasterToHSV(AlphaImg, HRANGE);

    Perf.Start;
    MaskAlphaOff := InRangeRaster(AlphaHsv, RColor(0, FSMin, FVMin),
      RColor(FHMax, 255, 255), False);
    { CompareAlpha compares the pixel alpha against the alpha fields of Lo and
      Hi; a legal range test needs the same hue, saturation and value bounds on
      both sides, so only the alpha fields differ: Lo demands at least 128,
      Hi accepts everything up to opaque. }
    MaskAlphaOn := InRangeRaster(AlphaHsv, RColor(0, FSMin, FVMin, 128),
      RColor(FHMax, 255, 255, 255), True);
    CovAlphaOff := Coverage(MaskAlphaOff);
    CovAlphaOn := Coverage(MaskAlphaOn);
    Perf.Stop('compare-alpha', CvFmtFloat(CovAlphaOff, 1) + ' / ' +
      CvFmtFloat(CovAlphaOn, 1));

    { Diagnostic: the alpha ramp must survive the clone and the HSV conversion,
      otherwise the switch below has nothing to act on and both coverages are
      equal for the trivial reason. }
    MinA := 255;
    MaxA := 0;
    for Y := 0 to AlphaHsv.Height - 1 do
      for X := 0 to AlphaHsv.Width - 1 do
        begin
          A := AlphaHsv.PixelAlpha[X, Y];
          if A < MinA then MinA := A;
          if A > MaxA then MaxA := A;
        end;
    AddMetric('ALPHA_MIN_MAX', IntToStr(MinA) + '/' + IntToStr(MaxA));

    SheetTiles := nil;
    SetLength(SheetTiles, 2);
    SheetTiles[0] := MaskOverlay(AlphaImg, MaskAlphaOff, CvAccent);
    SheetTiles[1] := MaskOverlay(AlphaImg, MaskAlphaOn, CvAccent);

    AddCard('CompareAlpha: is transparency part of the test?',
      'Both calls use the identical HSV box on the same image; only CompareAlpha ' +
      'differs, and the image carries a left to right alpha ramp. Without it ' +
      'coverage is ' + CvFmtFloat(CovAlphaOff, 1) + ' percent, with it ' +
      CvFmtFloat(CovAlphaOn, 1) + ' percent. The default is off because upstream ' +
      'leaves it off, and because a mask that silently depends on alpha is a ' +
      'mask that behaves differently after any compositing step. Turn it on ' +
      'only when the alpha really is part of the selection.',
      CvFmtFloat(CovAlphaOff, 1) + ' -> ' + CvFmtFloat(CovAlphaOn, 1) + '%',
      RasterTileSheet(SheetTiles, 2, 256, 8), CvAccent);

    for I := 0 to High(SheetTiles) do
      if SheetTiles[I] <> nil then DisposeObject(SheetTiles[I]);
    SheetTiles := nil;

    AddMetric('HSV_RANGE', IntToStr(HRANGE));
    AddMetric('COVER_HSV_PCT', CvFmtFloat(CovHsv, 2));
    AddMetric('COVER_RGB_PCT', CvFmtFloat(CovRgb, 2));
    AddMetric('COVER_BAND_PCT', CvFmtFloat(CovBand, 2));
    AddMetric('COVER_RGB_MINUS_HSV', CvFmtFloat(CovRgb - CovHsv, 2));
    AddMetric('SWEEP_S_FLOOR', IntToStr(SWEEP_S_FLOOR[0]) + ',' +
      IntToStr(SWEEP_S_FLOOR[1]) + ',' + IntToStr(SWEEP_S_FLOOR[2]) + ',' +
      IntToStr(SWEEP_S_FLOOR[3]));
    AddMetric('SWEEP_COVER', CvFmtFloat(SweepVals[0], 2) + ',' +
      CvFmtFloat(SweepVals[1], 2) + ',' + CvFmtFloat(SweepVals[2], 2) + ',' +
      CvFmtFloat(SweepVals[3], 2));
    AddMetric('ALPHA_OFF_PCT', CvFmtFloat(CovAlphaOff, 2));
    AddMetric('ALPHA_ON_PCT', CvFmtFloat(CovAlphaOn, 2));
    AddMetric('TOTAL_MS', CvFmtFloat(Perf.TotalMS, 0));

    AddNote('The HSV box is applied to the HSV image, not to the photograph: ' +
      'that is what makes hue, saturation and value separable, and it is the ' +
      'reason the same InRangeRaster call serves both spaces.');
    AddNote('Coverage is the percentage of pixels above 127 in the mask, so it ' +
      'counts the selection the caller would actually use, not the raw range ' +
      'predicate.');
  finally
    DisposeObject(Lena);
    DisposeObject(Hsv);
    DisposeObject(HPlane);
    DisposeObject(SPlane);
    DisposeObject(VPlane);
    DisposeObject(Gray);
    DisposeObject(MaskHsv);
    DisposeObject(MaskRgb);
    DisposeObject(MaskBand);
    DisposeObject(MaskAlphaOff);
    DisposeObject(MaskAlphaOn);
    DisposeObject(AlphaImg);
    DisposeObject(AlphaHsv);
    for I := 0 to High(SheetTiles) do
      if SheetTiles[I] <> nil then DisposeObject(SheetTiles[I]);
    Perf.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV620Page.Create;
end;

end.
