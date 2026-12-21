unit _670_CvTool_BlobFiltersPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  BlobDetectPlane is a threshold plus three filters plus a sort. Each card
  isolates one knob: the threshold moves the boundary, the area window picks
  sizes, connectivity decides whether a diagonal touch is one blob or two, and
  circularity is the only shape test. The circularity numbers are measured
  from the outside: for each shape the page bisects the smallest cut off the
  shape still survives, which is the score the detector assigned. }


{
  Ported from S:\CVTool_Demo\_670_CvTool_BlobFilters\CV670Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.BlobDetector;

type
  TCV670Page = class(TCVPage)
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
  { Live values: the middle rung of card 1's ladder, card 3's middle window. }
  G670ThMid: Integer;
  G670MinArea: Integer;

procedure TCV670Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'THMID') then
    G670ThMid := EnsureRange(StrToIntDef(V, 128), 40, 240)
  else if SameText(Name, 'MINAREA') then
    G670MinArea := EnsureRange(StrToIntDef(V, 100), 10, 600);
end;

const
  BW = 320;
  BH = 240;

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

{ ---- plates ------------------------------------------------------------- }

procedure FillDisc(const P: TRasterPlane8; const CX, CY, R, V: Integer);
var
  X, Y, DX, DY: Integer;
begin
  for Y := 0 to P.Height - 1 do
    for X := 0 to P.Width - 1 do
      begin
        DX := X - CX;
        DY := Y - CY;
        if DX * DX + DY * DY <= R * R then
            P.Pixel[X, Y] := V;
      end;
end;

procedure FillRect(const P: TRasterPlane8; const X0, Y0, W, H, V: Integer);
var
  X, Y: Integer;
begin
  for Y := Y0 to Y0 + H - 1 do
    for X := X0 to X0 + W - 1 do
      if (X >= 0) and (Y >= 0) and (X < P.Width) and (Y < P.Height) then
          P.Pixel[X, Y] := V;
end;

{ A diamond of the given radius, i.e. a square turned by 45 degrees. }
procedure FillDiamond(const P: TRasterPlane8; const CX, CY, R, V: Integer);
var
  X, Y: Integer;
begin
  for Y := 0 to P.Height - 1 do
    for X := 0 to P.Width - 1 do
        if Abs(X - CX) + Abs(Y - CY) <= R then
            P.Pixel[X, Y] := V;
end;

{ A soft edged disc: 250 in the middle, falling to the background at the rim,
  so the threshold decides where the boundary lands. }
procedure FillSoftDisc(const P: TRasterPlane8; const CX, CY, R: Integer);
var
  X, Y, D: Integer;
  F: Double;
  V: Integer;
begin
  for Y := 0 to P.Height - 1 do
    for X := 0 to P.Width - 1 do
      begin
        D := Round(Sqrt((X - CX) * (X - CX) + (Y - CY) * (Y - CY)));
        if D <= R then
          begin
            F := 1 - D / (R + 1);
            V := 20 + Round(230 * F);
            if V > P.Pixel[X, Y] then
                P.Pixel[X, Y] := V;
          end;
      end;
end;

function NewPlate(const Fill: Integer): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(BW, BH, Fill);
end;

{ The plate used by cards 1, 3 and 6: five shapes of different size. }
function BuildShapePlate: TRasterPlane8;
begin
  Result := NewPlate(18);
  FillDisc(Result, 62, 62, 30, 235);
  FillRect(Result, 120, 34, 44, 44, 235);
  FillDiamond(Result, 226, 58, 30, 235);
  FillRect(Result, 42, 150, 52, 34, 235);
  FillDisc(Result, 168, 176, 22, 235);
end;

{ Nine dots in three sizes, for the area window. }
function BuildDotPlate: TRasterPlane8;
var
  I, X, Y, R: Integer;
begin
  Result := NewPlate(18);
  for I := 0 to 8 do
    begin
      X := 40 + (I mod 3) * 110;
      Y := 44 + (I div 3) * 74;
      case I div 3 of
        0: R := 4;
        1: R := 8;
      else
        R := 14;
      end;
      FillDisc(Result, X, Y, R, 235);
    end;
end;

{ Two squares that share exactly one corner pixel chain: 4 connected they are
  two blobs, 8 connected they are one. }
function BuildTouchPlate: TRasterPlane8;
begin
  Result := NewPlate(18);
  FillRect(Result, 96, 84, 16, 16, 235);
  FillRect(Result, 112, 100, 16, 16, 235);
end;

function CountBlobs(const P: TRasterPlane8; const Threshold, MinArea,
  MaxArea: Integer; const MinCirc: Double; const C8: Boolean): Integer;
begin
  Result := Length(BlobDetectPlane(P, Threshold, MinArea, MaxArea, MinCirc, C8));
end;

{ The circularity a shape must have to survive a filter: bisect the smallest
  cut off that still returns one blob. Two decimals are plenty. }
function MeasureCircularity(const P: TRasterPlane8): Double;
var
  Lo, Hi, Mid: Double;
  I: Integer;
begin
  Lo := 0.30;
  Hi := 1.00;
  for I := 1 to 12 do
    begin
      Mid := (Lo + Hi) / 2;
      if CountBlobs(P, 128, 20, 0, Mid, True) >= 1 then
          Lo := Mid
      else
          Hi := Mid;
    end;
  Result := Lo;
end;

{ ---- card 1: the threshold moves the boundary --------------------------- }

procedure BuildThresholdCard(const Page: TCVPage; const Patch: TMRaster);
var
  P: TRasterPlane8;
  Vals: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  A90, A128, A170: Integer;
begin
  P := NewPlate(18);
  try
    FillSoftDisc(P, 160, 110, 78);
    A90 := 0;
    if Length(BlobDetectPlane(P, 90, 20)) > 0 then
        A90 := Round(BlobDetectPlane(P, 90, 20)[0].Response);
    A128 := 0;
    if Length(BlobDetectPlane(P, G670ThMid, 20)) > 0 then
        A128 := Round(BlobDetectPlane(P, G670ThMid, 20)[0].Response);
    A170 := 0;
    if Length(BlobDetectPlane(P, 170, 20)) > 0 then
        A170 := Round(BlobDetectPlane(P, 170, 20)[0].Response);

    Page.AddMetric('TH_AREA_90', IntToStr(A90));
    Page.AddMetric('TH_AREA_MID', IntToStr(A128));
    Page.AddMetric('TH_AREA_170', IntToStr(A170));

    Vals[0] := A90; Vals[1] := A128; Vals[2] := A170;
    Names[0] := '90'; Names[1] := IntToStr(G670ThMid); Names[2] := '170';
    Cols[0] := CvAccentCyan; Cols[1] := CvAccentGreen; Cols[2] := CvAccentRose;

    ClearPatch(Patch);
    BlitPlane(Patch, P, 6, 8, 96, 72);
    { Base 114 puts the value row at 133, so the sentence at 150 has 7 px of
      air; the second sentence used to sit 13 px lower and hard on the patch
      bottom, so it moved into the card text. }
    BarPlot(Patch, Vals, Names, Cols, 114, 40, 122, 68, 52, 0);
    Patch.DrawText('soft edged disc', 6, 84, 9, CvMuted);
    Patch.DrawText('area at threshold 90, ' + IntToStr(G670ThMid) + ', 170',
      122, 6, 9, CvDim);
    Patch.DrawText('the rim is a ramp, so the cut off is the radius', 6, 150,
      9, CvAccentGreen);
    Page.AddCard('The threshold is a radius, not a mask',
      'On a soft edge the cut off decides how much rim counts, so area follows it. ' +
      'A hard edge would give the same area at all three thresholds.',
      IntToStr(A90) + ' to ' + IntToStr(A170) + ' px', Patch, CvAccentGreen);
  Page.AddCardParam(Page.CardCount - 1, 'THMID', IntToStr(G670ThMid));
  finally
    P.Free;
  end;
end;

{ ---- card 2: circularity measured from the outside ---------------------- }

procedure BuildCircCard(const Page: TCVPage; const Patch: TMRaster);
var
  D, S, Q, T: TRasterPlane8;
  Vals: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  SC, SS, SQ, ST: Double;
begin
  D := NewPlate(18); S := NewPlate(18); Q := NewPlate(18); T := NewPlate(18);
  try
    FillDisc(D, 80, 80, 34, 235);
    FillRect(S, 48, 46, 64, 64, 235);
    FillDiamond(Q, 80, 80, 44, 235);
    { A right triangle: half of the square, so the score sits below it. }
    FillRect(T, 44, 44, 72, 72, 18);
    FillRect(T, 44, 44, 72, 8, 235);
    FillRect(T, 44, 44, 8, 72, 235);
    FillRect(T, 40, 104, 76, 12, 235);
    FillRect(T, 104, 40, 12, 76, 235);

    SC := MeasureCircularity(D);
    SS := MeasureCircularity(S);
    SQ := MeasureCircularity(Q);
    ST := MeasureCircularity(T);

    Page.AddMetric('CIRC_DISC', CvFmtFloat(SC, 3));
    Page.AddMetric('CIRC_SQUARE', CvFmtFloat(SS, 3));
    Page.AddMetric('CIRC_DIAMOND', CvFmtFloat(SQ, 3));
    Page.AddMetric('CIRC_FRAME', CvFmtFloat(ST, 3));

    Vals[0] := SC; Vals[1] := SS; Vals[2] := SQ; Vals[3] := ST;
    Names[0] := 'disc'; Names[1] := 'square'; Names[2] := 'diamond';
    Names[3] := 'frame';
    Cols[0] := CvAccentGreen; Cols[1] := CvAccentCyan; Cols[2] := CvAccentBlue;
    Cols[3] := CvAccentRose;

    ClearPatch(Patch);
    { Two text lines were over the 336 px right edge and the rose line sat on
      the tallest bar top.  Three 18 px lines now sit above the bars, and the
      taller base (142 - 74) keeps the bar top at 68, clear of the text. }
    BarPlot(Patch, Vals, Names, Cols, 142, 74, 22, 80, 58, 2);
    Patch.DrawText('4 pi area over perimeter squared', 6, 8, 9, CvAccentGreen);
    Patch.DrawText('measured by bisecting: what cut still survives', 6, 26, 9,
      CvDim);
    Patch.DrawText('the frame scores ' + CvFmtFloat(ST, 2) +
      ': perimeter without area', 6, 44, 9, CvAccentRose);
    Page.AddCard('Circularity: disc 0.90, square 0.81',
      'Perimeter over-counts, so a disc stops at 0.90 and a square at 0.81. ' +
      'A cut at 0.80 keeps both; 0.85 splits them.',
      CvFmtFloat(SC, 2) + ' vs ' + CvFmtFloat(SS, 2), Patch, CvAccentGreen);
  finally
    D.Free; S.Free; Q.Free; T.Free;
  end;
end;

{ ---- card 3: the area window -------------------------------------------- }

procedure BuildAreaCard(const Page: TCVPage; const Patch: TMRaster);
var
  P: TRasterPlane8;
  Vals: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  C25, C100, C400: Integer;
begin
  P := BuildDotPlate;
  try
    C25 := CountBlobs(P, 128, 25, 0, 0, True);
    C100 := CountBlobs(P, 128, G670MinArea, 0, 0, True);
    C400 := CountBlobs(P, 128, 400, 0, 0, True);
    Page.AddMetric('AREA_N25', IntToStr(C25));
    Page.AddMetric('AREA_NMID', IntToStr(C100));
    Page.AddMetric('AREA_N400', IntToStr(C400));
    Page.AddMetric('AREA_DOTS', '9');

    Vals[0] := C25; Vals[1] := C100; Vals[2] := C400;
    Names[0] := 'min 25'; Names[1] := 'min ' + IntToStr(G670MinArea);
    Names[2] := 'min 400';
    Cols[0] := CvAccentGreen; Cols[1] := CvAccentCyan; Cols[2] := CvAccentRose;

    ClearPatch(Patch);
    BlitPlane(Patch, P, 6, 8, 96, 72);
    { Base 116 keeps the value row (Base + 19 = 135) clear of the single
      sentence at 152; the old pair sat at 150 / 164, one pixel under the value
      row and 4 px from the patch bottom. }
    BarPlot(Patch, Vals, Names, Cols, 116, 40, 122, 66, 52, 0);
    { 19 glyphs reach x 106, short of the bar box at 117; the old 24 glyph line
      ran 36 px into the first bar. }
    Patch.DrawText('nine dots, r 4/8/14', 6, 84, 9, CvMuted);
    Patch.DrawText('areas 49, 197 and 613', 122, 6, 9, CvDim);
    Patch.DrawText('the window keeps whole blobs, it never trims them', 6, 152,
      9, CvAccentGreen);
    Page.AddCard('Area is a window, not a size limit',
      'A blob is kept or dropped whole: nine dots become three or none as the lower bound rises. ' +
      'MaxArea 0 means no upper bound.',
      IntToStr(C25) + ' / ' + IntToStr(C100) + ' / ' + IntToStr(C400), Patch,
      CvAccentGreen);
  Page.AddCardParam(Page.CardCount - 1, 'MINAREA', IntToStr(G670MinArea));
  finally
    P.Free;
  end;
end;

{ ---- card 4: diagonal contact ------------------------------------------- }

procedure BuildConnectivityCard(const Page: TCVPage; const Patch: TMRaster);
var
  P: TRasterPlane8;
  K4, K8: TCVTOOLKeyPointArray;
  I, S4, S8: Integer;
begin
  P := BuildTouchPlate;
  try
    K4 := BlobDetectPlane(P, 128, 20, 0, 0, False);
    K8 := BlobDetectPlane(P, 128, 20, 0, 0, True);
    S4 := 0;
    S8 := 0;
    for I := 0 to High(K4) do
        S4 := S4 + Round(K4[I].Response);
    for I := 0 to High(K8) do
        S8 := S8 + Round(K8[I].Response);

    Page.AddMetric('CONN4_COUNT', IntToStr(Length(K4)));
    Page.AddMetric('CONN8_COUNT', IntToStr(Length(K8)));
    Page.AddMetric('CONN4_AREA', IntToStr(S4));
    Page.AddMetric('CONN8_AREA', IntToStr(S8));

    ClearPatch(Patch);
    { Four 18 px lines, and the long "the pixel count adds up either way" line
      was both too wide for the 336 px patch and within 12 px of the line under
      it.  The pixel-versus-blob point moved into the card text. }
    BlitPlane(Patch, P, 6, 8, 110, 83);
    Patch.DrawText('two squares, one shared corner', 6, 96, 9, CvMuted);
    Patch.DrawText('4 connected: ' + IntToStr(Length(K4)) + ' blobs, ' +
      IntToStr(S4) + ' px', 6, 114, 9, CvAccentCyan);
    Patch.DrawText('8 connected: ' + IntToStr(Length(K8)) + ' blob, ' +
      IntToStr(S8) + ' px', 6, 132, 9, CvAccentGreen);
    Patch.DrawText('same pixels: the corner is the whole difference', 6, 150, 9,
      CvMuted);
    Page.AddCard('A diagonal touch is a setting',
      'Connectivity decides whether a corner contact joins two blobs: 2 against 1 on the same pixels. ' +
      'The pixel count adds up either way; thin ink and scanned text want 8.',
      IntToStr(Length(K4)) + ' vs ' + IntToStr(Length(K8)), Patch,
      CvAccentGreen);
  finally
    P.Free;
  end;
end;

{ ---- card 5: the frame counts as boundary ------------------------------- }

procedure BuildFrameCard(const Page: TCVPage; const Patch: TMRaster);
var
  Full, Clip: TRasterPlane8;
  CF, CC: Double;
  KS: TCVTOOLKeyPointArray;
begin
  Full := NewPlate(18);
  Clip := NewPlate(18);
  try
    FillDisc(Full, 160, 120, 46, 235);
    { The same disc pushed into the left edge: a flat cut, no rim. }
    FillDisc(Clip, 6, 120, 46, 235);

    CF := MeasureCircularity(Full);
    CC := MeasureCircularity(Clip);
    KS := BlobDetectPlane(Clip, 128, 20, 0, 0, True);

    Page.AddMetric('FRAME_CIRC_FULL', CvFmtFloat(CF, 3));
    Page.AddMetric('FRAME_CIRC_CLIP', CvFmtFloat(CC, 3));
    Page.AddMetric('FRAME_AREA', IntToStr(Length(KS)) + ' blob');

    ClearPatch(Patch);
    BlitPlane(Patch, Full, 6, 8, 150, 112);
    BlitPlane(Patch, Clip, 180, 8, 150, 112);
    Patch.DrawText('whole disc', 6, 126, 9, CvMuted);
    Patch.DrawText('same disc at the edge', 180, 126, 9, CvMuted);
    Patch.DrawText('circ ' + CvFmtFloat(CF, 2) + ' to ' + CvFmtFloat(CC, 2) +
      ': the edge counts as boundary', 6, 142, 9, CvAccentRose);
    { The two stacked sentences that used to sit here were 4 px apart and
      printed on top of each other, with the lower one clipped by the patch
      bottom.  The remedy moved into the card text instead. }
    Page.AddCard('The frame is a boundary too',
      'A blob cut by the edge is scored as if that cut were its perimeter. ' +
      'Pad the plane before filtering blobs at the border.',
      CvFmtFloat(CF, 2) + ' to ' + CvFmtFloat(CC, 2), Patch, CvAccentRose);
  finally
    Full.Free; Clip.Free;
  end;
end;

{ ---- card 6: cost, and the sort ----------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Patch: TMRaster;
  const Perf: TCvPerfLog);
var
  Shapes, Dots, Big: TRasterPlane8;
  Vals: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  I: Integer;
  N1, N2, N3: Integer;
begin
  Shapes := BuildShapePlate;
  Dots := NewPlate(18);
  Big := TRasterPlane8.Create;
  Big.SetSize(640, 480, 18);
  try
    { A dense grid of 900 dots at three radii, so the areas are mixed and the
      sort cannot get away with a linear pass. }
    for I := 0 to 899 do
        FillDisc(Dots, 6 + (I mod 30) * 10, 6 + (I div 30) * 8,
          2 + ((I * 7) mod 2), 235);
    { The same field on 640 by 480: four times the pixels, the same blob count. }
    for I := 0 to 899 do
        FillDisc(Big, 12 + (I mod 30) * 20, 12 + (I div 30) * 15, 5, 235);

    N1 := Length(BlobDetectPlane(Shapes, 128, 1));
    N2 := Length(BlobDetectPlane(Dots, 128, 1));
    N3 := Length(BlobDetectPlane(Big, 128, 1));
    Page.AddMetric('COST_N1', IntToStr(N1));
    Page.AddMetric('COST_N2', IntToStr(N2));
    Page.AddMetric('COST_N3', IntToStr(N3));

    Perf.Start;
    for I := 1 to 50 do
        BlobDetectPlane(Shapes, 128, 1);
    Perf.Stop('c1', 'five');

    Perf.Start;
    for I := 1 to 50 do
        BlobDetectPlane(Dots, 128, 1);
    Perf.Stop('c2', '900');

    Perf.Start;
    for I := 1 to 50 do
        BlobDetectPlane(Big, 128, 1);
    Perf.Stop('c3', 'big');

    Vals[0] := Perf.ByName('c1').Milliseconds / 50;
    Vals[1] := Perf.ByName('c2').Milliseconds / 50;
    Vals[2] := Perf.ByName('c3').Milliseconds / 50;
    Page.AddMetric('COST_FIVE_MS', CvFmtFloat(Vals[0], 2));
    Page.AddMetric('COST_900_MS', CvFmtFloat(Vals[1], 2));
    Page.AddMetric('COST_BIG_MS', CvFmtFloat(Vals[2], 2));

    Names[0] := IntToStr(N1) + ' on 320'; Names[1] := IntToStr(N2) + ' on 320';
    Names[2] := IntToStr(N3) + ' on 640';
    Cols[0] := CvAccentCyan; Cols[1] := CvAccentGreen; Cols[2] := CvAccentRose;

    ClearPatch(Patch);
    { The tallest bar reached y 66 while the fourth text line occupied 58..68,
      so the rose bar printed over the sentence.  Text now ends at 74 and the
      bar top sits at 142 - 56 = 86; the two lower lines became card text. }
    BarPlot(Patch, Vals, Names, Cols, 142, 56, 40, 100, 78, 2);
    Patch.DrawText('milliseconds per call, 50 calls each', 6, 10, 9, CvDim);
    Patch.DrawText('more blobs, same pixels: ' +
      CvFmtFloat(CvRatio(Vals[1], Vals[0]), 1) + ' times the clock', 6, 28, 9,
      CvAccentGreen);
    Patch.DrawText('same blobs, wider plane: ' +
      CvFmtFloat(CvRatio(Vals[2], Vals[0]), 1) + ' times the clock', 6, 46, 9,
      CvAccentRose);
    Patch.DrawText('the labelling pass is the bill, not the blob count', 6, 64,
      9, CvMuted);
    Page.AddCard('Pixels cost, blobs hardly do',
      'Same 900 blobs on four times the plane costs four times; the extra blobs alone barely register. ' +
      'MinArea 1 keeps the two pixel dots, so nothing hides; the sort is on area, largest first.',
      CvFmtFloat(Vals[2], 1) + ' ms at 640', Patch, CvAccentRose);
  finally
    Shapes.Free; Dots.Free; Big.Free;
  end;
end;

procedure TCV670Page.Build;
var
  Patch: TMRaster;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
  end;

begin
  Patch := nil;
  Perf := TCvPerfLog.Create;
  try
    NewPatch; BuildThresholdCard(Self, Patch);
    NewPatch; BuildCircCard(Self, Patch);
    NewPatch; BuildAreaCard(Self, Patch);
    NewPatch; BuildConnectivityCard(Self, Patch);
    NewPatch; BuildFrameCard(Self, Patch);
    NewPatch; BuildCostCard(Self, Patch, Perf);

    AddNote('Foreground is pixel >= Threshold, so the detector finds bright ' +
      'blobs only; a dark blob needs an inverted plane.');
    AddNote('Circularity is 4 pi A over the chain coded perimeter squared; ' +
      'the diagonal steps cost sqrt 2, so a disc stops at 0.90, not at 1.');
    AddNote('The result is sorted by area, largest first; the sort is an ' +
      'insertion loop, but the labelling pass is what the clock shows.');
  finally
    Perf.Free;
  end;
end;

constructor TCV670Page.Create;
begin
  inherited Create('_670_CvTool_BlobFilters',
    'Blobs: threshold, area, circularity',
    'Four knobs on one detector, measured from the outside.');
  G670ThMid := 128;
  G670MinArea := 100;

end;

function CreatePage: TCVPage;
begin
  Result := TCV670Page.Create;
end;

end.
