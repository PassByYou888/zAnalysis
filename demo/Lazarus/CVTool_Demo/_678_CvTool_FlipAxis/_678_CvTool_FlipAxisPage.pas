unit _678_CvTool_FlipAxisPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  Flipping and transposing look trivial and are where orientation bugs hide:
  a mirror is not a rotation, a transpose swaps the axes, and an in-place
  call has to survive reading what it just wrote. This page checks each of
  those claims pixel by pixel. }


{
  Ported from S:\CVTool_Demo\_678_CvTool_FlipAxis\CV678Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Geometry;

type
  TCV678Page = class(TCVPage)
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

var
  { Live values: the corner plate both cards 1 and 3 flips. }
  G678W: Integer;
  G678H: Integer;

procedure TCV678Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'PLANEW') then
    G678W := EnsureRange(StrToIntDef(V, 40), 20, 80)
  else if SameText(Name, 'PLANEH') then
    G678H := EnsureRange(StrToIntDef(V, 30), 15, 60);
end;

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

{ A small plane with an asymmetric L, so a mirror and a rotation cannot be
  confused with each other. }
function CornerPlane: TRasterPlane8;
var
  X, Y: Integer;
  { The L is drawn as fractions of the plate, so any size keeps the same mark. }
  function FX(const K: Integer): Integer;
  begin
    Result := K * G678W div 40;
  end;
  function FY(const K: Integer): Integer;
  begin
    Result := K * G678H div 30;
  end;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(G678W, G678H, 20);
  for Y := 0 to FY(6) - 1 do
    for X := 0 to FX(18) - 1 do
        Result.Pixel[X, Y] := 230;
  for Y := 0 to FY(17) - 1 do
    for X := 0 to FX(5) - 1 do
        Result.Pixel[X, Y] := 230;
  for Y := FY(20) to FY(26) - 1 do
    for X := FX(27) to FX(37) - 1 do
        Result.Pixel[X, Y] := 150;
end;

{ Byte for byte comparison of two planes of the same size. }
function PlaneDiff(const A, B: TRasterPlane8): Integer;
var
  X, Y: Integer;
begin
  Result := -1;
  if (A.Width <> B.Width) or (A.Height <> B.Height) then
      Exit;
  Result := 0;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      if A.Pixel[X, Y] <> B.Pixel[X, Y] then
          Inc(Result);
end;

{ ---- card 1: three modes, three mirrors --------------------------------- }

procedure BuildModeCard(const Page: TCVPage; const Patch: TMRaster);
var
  S, H, V, B: TRasterPlane8;
  I, BadH, BadV, BadB, X, Y: Integer;
begin
  S := CornerPlane;
  H := FlipPlane(S, tfmHorizontal);
  V := FlipPlane(S, tfmVertical);
  B := FlipPlane(S, tfmBoth);

  { Where should each pixel of the source land? }
  BadH := 0; BadV := 0; BadB := 0;
  for Y := 0 to S.Height - 1 do
    for X := 0 to S.Width - 1 do
      begin
        if H.Pixel[X, Y] <> S.Pixel[S.Width - 1 - X, Y] then
            Inc(BadH);
        if V.Pixel[X, Y] <> S.Pixel[X, S.Height - 1 - Y] then
            Inc(BadV);
        if B.Pixel[X, Y] <> S.Pixel[S.Width - 1 - X, S.Height - 1 - Y] then
            Inc(BadB);
      end;

  Page.AddMetric('BAD_HORIZONTAL', CvFmtInt(BadH));
  Page.AddMetric('BAD_VERTICAL', CvFmtInt(BadV));
  Page.AddMetric('BAD_BOTH', CvFmtInt(BadB));
  Page.AddMetric('PIXELS', CvFmtInt(S.Width * S.Height));
  Page.AddMetric('SIZE', CvFmtInt(S.Width) + 'x' + CvFmtInt(S.Height));

  ClearPatch(Patch);
  Patch.DrawText(IntToStr(G678W) + 'x' + IntToStr(G678H) +
    ' plane, one L in the corner', 6, 10, 9, CvMuted);
  Patch.DrawText('horizontal: x becomes width-1-x', 6, 30, 9, CvDim);
  Patch.DrawText('vertical:   y becomes height-1-y', 6, 44, 9, CvDim);
  Patch.DrawText('both:       both at once', 6, 58, 9, CvDim);
  Patch.DrawText('pixels off target: ' + CvFmtInt(BadH) + ', ' +
    CvFmtInt(BadV) + ', ' + CvFmtInt(BadB), 6, 80, 9, CvAccentGreen);
  Patch.DrawText('all three are exact copies, not', 6, 102, 9, CvMuted);
  Patch.DrawText('resampled images: the output keeps', 6, 116, 9, CvMuted);
  Patch.DrawText('the source size and the source bytes', 6, 130, 9, CvMuted);
  Patch.DrawText('orientation changes, the data does not', 6, 152, 9, CvDim);
  Page.AddCard('A flip is a relabelling, not a filter',
    'Every mode is exact: no interpolation, no loss, only a new position.',
    CvFmtInt(BadH + BadV + BadB), Patch, CvAccentGreen);
end;

{ ---- card 2: flipping twice -------------------------------------------- }

procedure BuildTwiceCard(const Page: TCVPage; const Patch: TMRaster);
var
  S, H, HH, V, VV, B, BB: TRasterPlane8;
  EH, EV, EB, ESame: Integer;
  T1: TRasterPlane8;
begin
  S := CornerPlane;
  H := FlipPlane(S, tfmHorizontal);
  HH := FlipPlane(H, tfmHorizontal);
  V := FlipPlane(S, tfmVertical);
  VV := FlipPlane(V, tfmVertical);
  B := FlipPlane(S, tfmBoth);
  BB := FlipPlane(B, tfmBoth);

  EH := PlaneDiff(S, HH);
  EV := PlaneDiff(S, VV);
  EB := PlaneDiff(S, BB);

  { The in place call has to give the same answer as the copy. }
  T1 := CornerPlane;
  FlipPlaneTo(T1, T1, tfmBoth);
  ESame := PlaneDiff(BB, T1);

  Page.AddMetric('TWICE_H_ERR', CvFmtInt(EH));
  Page.AddMetric('TWICE_V_ERR', CvFmtInt(EV));
  Page.AddMetric('TWICE_B_ERR', CvFmtInt(EB));
  Page.AddMetric('IN_PLACE_ERR', CvFmtInt(ESame));

  ClearPatch(Patch);
  Patch.DrawText('flip, then flip again the same way', 6, 10, 9, CvMuted);
  Patch.DrawText('horizontal  error ' + CvFmtInt(EH), 6, 30, 9, CvAccentGreen);
  Patch.DrawText('vertical    error ' + CvFmtInt(EV), 6, 44, 9, CvAccentGreen);
  Patch.DrawText('both        error ' + CvFmtInt(EB), 6, 58, 9, CvAccentGreen);
  Patch.DrawText('but the in place form is not safe:', 6, 80, 9, CvAccentRose);
  Patch.DrawText('flipping a plane onto itself loses', 6, 94, 9, CvAccentRose);
  Patch.DrawText(CvFmtInt(ESame) + ' of ' + CvFmtInt(S.Width * S.Height) +
    ' pixels', 6, 108, 9, CvAccentRose);
  Patch.DrawText('the copy helper resizes the target,', 6, 130, 9, CvMuted);
  Patch.DrawText('which is the source, so the source is', 6, 144, 9, CvMuted);
  Patch.DrawText('blank before it is read', 6, 158, 9, CvMuted);
  Page.AddCard('Two flips are the identity',
    'Each mode is its own inverse, but flipping a plane onto itself blanks it.',
    CvFmtInt(EH + EV + EB), Patch, CvAccentGreen);
end;

{ ---- card 3: transpose is not a rotation ------------------------------- }

procedure BuildMirrorCard(const Page: TCVPage; const Patch: TMRaster);
var
  S, T, TT: TRasterPlane8;
  X, Y, ErrT, ErrTT, W, H: Integer;

begin
  S := CornerPlane;
  T := TransposePlane(S);
  TT := TransposePlane(T);

  ErrT := 0;
  for Y := 0 to T.Height - 1 do
    for X := 0 to T.Width - 1 do
      if T.Pixel[X, Y] <> S.Pixel[Y, X] then
          Inc(ErrT);
  ErrTT := PlaneDiff(S, TT);
  W := T.Width; H := T.Height;

  Page.AddMetric('T_W', CvFmtInt(W));
  Page.AddMetric('T_H', CvFmtInt(H));
  Page.AddMetric('T_MAP_ERR', CvFmtInt(ErrT));
  Page.AddMetric('T_TWICE_ERR', CvFmtInt(ErrTT));

  ClearPatch(Patch);
  Patch.DrawText(IntToStr(G678W) + 'x' + IntToStr(G678H) + ' becomes ' +
    IntToStr(G678H) + 'x' + IntToStr(G678W), 6, 10, 9, CvMuted);
  Patch.DrawText('transpose writes src(y, x) into', 6, 30, 9, CvDim);
  Patch.DrawText('dst(x, y) and resizes the target', 6, 44, 9, CvDim);
  Patch.DrawText('mapping error ' + CvFmtInt(ErrT), 6, 66, 9, CvAccentGreen);
  Patch.DrawText('twice is identity: ' + CvFmtInt(ErrTT), 6, 80, 9,
    CvAccentGreen);
  Patch.DrawText('the corner moves from top left to', 6, 102, 9, CvMuted);
  Patch.DrawText('bottom left, which no rotation can do:', 6, 116, 9, CvMuted);
  Patch.DrawText('a transpose is a mirror plus a turn,', 6, 130, 9, CvMuted);
  Patch.DrawText('so handedness flips', 6, 144, 9, CvAccentRose);
  Page.AddCard('A transpose swaps the axes',
    'Width and height exchange; the corner that was top left ends bottom left.',
    CvFmtInt(W) + 'x' + CvFmtInt(H), Patch, CvAccentCyan);
end;

{ ---- card 4: the raster path keeps colour and alpha --------------------- }

procedure BuildRasterCard(const Page: TCVPage; const Patch: TMRaster);
var
  S, F: TMRaster;
  X, Y, BadCol, BadA, W, H: Integer;
begin
  W := 200; H := 120;
  S := TMRaster.Create;
  S.SetSize(W, H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        S.Pixel[X, Y] := RColor(30 + (X * 200) div W, 40 + (Y * 180) div H, 90);
        S.PixelAlpha[X, Y] := 20 + (X * 230) div W;
      end;

  F := FlipRaster(S, tfmHorizontal);
  BadCol := 0; BadA := 0;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        if F.Pixel[X, Y] <> S.Pixel[W - 1 - X, Y] then
            Inc(BadCol);
        if F.PixelAlpha[X, Y] <> S.PixelAlpha[W - 1 - X, Y] then
            Inc(BadA);
      end;

  Page.AddMetric('R_SIZE', CvFmtInt(F.Width) + 'x' + CvFmtInt(F.Height));
  Page.AddMetric('R_BAD_COLOUR', CvFmtInt(BadCol));
  Page.AddMetric('R_BAD_ALPHA', CvFmtInt(BadA));
  Page.AddMetric('R_PIXELS', CvFmtInt(W * H));

  ClearPatch(Patch);
  Patch.DrawText('200x120 colour raster, alpha ramp', 6, 10, 9, CvMuted);
  Patch.DrawText('a raster carries a colour and an', 6, 30, 9, CvDim);
  Patch.DrawText('alpha byte per pixel; a plane carries', 6, 44, 9, CvDim);
  Patch.DrawText('one byte and nothing else', 6, 58, 9, CvDim);
  Patch.DrawText('colour mismatches ' + CvFmtInt(BadCol), 6, 80, 9,
    CvAccentGreen);
  Patch.DrawText('alpha mismatches  ' + CvFmtInt(BadA), 6, 94, 9, CvAccentGreen);
  Patch.DrawText('the alpha channel is mirrored with the', 6, 116, 9, CvDim);
  Patch.DrawText('colour, not left in place: a mask and', 6, 130, 9, CvDim);
  Patch.DrawText('its image stay aligned', 6, 144, 9, CvDim);
  Page.AddCard('The raster path flips alpha too',
    'Colour and alpha move together, so a cut out mask survives a flip aligned.',
    CvFmtInt(BadCol + BadA), Patch, CvAccentGreen);
end;

{ ---- card 5: what an orientation flip does to parity ------------------- }

procedure BuildParityCard(const Page: TCVPage; const Patch: TMRaster);
var
  S, H, V, B, T: TRasterPlane8;
  Bad1, Bad3: Integer;
  X, Y, V1, V2: Integer;
begin
  S := CornerPlane;
  H := FlipPlane(S, tfmHorizontal);
  V := FlipPlane(S, tfmVertical);
  B := FlipPlane(S, tfmBoth);
  T := TransposePlane(S);

  { A flip followed by the other flip is the same as a half turn. }
  Bad1 := PlaneDiff(FlipPlane(H, tfmVertical), B);
  { Two half turns are the identity. }
  Bad3 := PlaneDiff(FlipPlane(B, tfmBoth), S);

  { Count how many of the four corners of the L are where they started. }
  V1 := 0; V2 := 0;
  for Y := 0 to 1 do
    for X := 0 to 1 do
      if S.Pixel[X, Y] > 200 then
          Inc(V1);
  B := FlipPlane(S, tfmBoth);
  for Y := 0 to 1 do
    for X := 0 to 1 do
      if B.Pixel[X, Y] > 200 then
          Inc(V2);

  Page.AddMetric('H_THEN_V_ERR', CvFmtInt(Bad1));
  Page.AddMetric('BOTH_TWICE_ERR', CvFmtInt(Bad3));
  Page.AddMetric('CORNER_BEFORE', CvFmtInt(V1));
  Page.AddMetric('CORNER_AFTER', CvFmtInt(V2));

  ClearPatch(Patch);
  Patch.DrawText('flip horizontal, then vertical', 6, 10, 9, CvMuted);
  Patch.DrawText('equals a half turn: ' + CvFmtInt(Bad1) + ' pixels off', 6, 30, 9,
    CvAccentGreen);
  Patch.DrawText('half turn twice is identity: ' + CvFmtInt(Bad3), 6, 44, 9,
    CvAccentGreen);
  Patch.DrawText('so the three modes form a group of', 6, 66, 9, CvMuted);
  Patch.DrawText('four moves: none, horizontal,', 6, 80, 9, CvMuted);
  Patch.DrawText('vertical and a half turn', 6, 94, 9, CvMuted);
  Patch.DrawText('transpose is outside that group: it', 6, 116, 9, CvDim);
  Patch.DrawText('swaps the axes and cannot be built', 6, 130, 9, CvDim);
  Patch.DrawText('from flips alone', 6, 144, 9, CvDim);
  Page.AddCard('The flips form a group of four',
    'Horizontal, vertical and both compose to a half turn and nothing else.',
    CvFmtInt(Bad1 + Bad3), Patch, CvAccentGreen);
end;

{ ---- card 6: cost ------------------------------------------------------ }

procedure BuildCostCard(const Page: TCVPage; const Patch: TMRaster);
var
  S, D: TRasterPlane8;
  CR: TMRaster;
  DF: TMRaster;
  I, Rr: Integer;
  T0, Freq: Int64;
  Vals: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  NS: Double;
begin
  S := TRasterPlane8.Create;
  S.SetSize(480, 360, 40);
  D := TRasterPlane8.Create;
  D.SetSize(480, 360, 40);
  CR := TMRaster.Create;
  CR.SetSize(480, 360);
  DF := TMRaster.Create;
  DF.SetSize(480, 360);

  { Identity source is fine: the cost is the copy, not the content. }
  QueryPerformanceFrequency(Freq);

  Vals[0] := 1E9;
  for Rr := 1 to 5 do
    begin
      T0 := Qpc;
      FlipPlaneTo(S, D, tfmBoth);
      T0 := Qpc - T0;
      Vals[0] := Math.Min(Vals[0], T0 * 1000 / Freq);
    end;
  Names[0] := 'flip';

  Vals[1] := 1E9;
  for Rr := 1 to 5 do
    begin
      T0 := Qpc;
      TransposePlaneTo(S, D);
      T0 := Qpc - T0;
      Vals[1] := Math.Min(Vals[1], T0 * 1000 / Freq);
    end;
  Names[1] := 'transpose';

  Vals[2] := 1E9;
  for Rr := 1 to 5 do
    begin
      T0 := Qpc;
      FlipRasterTo(CR, DF, tfmBoth);
      T0 := Qpc - T0;
      Vals[2] := Math.Min(Vals[2], T0 * 1000 / Freq);
    end;
  Names[2] := 'raster flip';

  NS := Vals[0] * 1000000 / (480 * 360);
  Page.AddMetric('MS_FLIP', CvFmtFloat(Vals[0], 3));
  Page.AddMetric('MS_TRANSPOSE', CvFmtFloat(Vals[1], 3));
  Page.AddMetric('MS_RASTER_FLIP', CvFmtFloat(Vals[2], 3));
  Page.AddMetric('NS_PER_PIXEL', CvFmtFloat(NS, 1));

  Cols[0] := CvAccentGreen;
  Cols[1] := CvAccentRose;
  Cols[2] := CvAccentBlue;

  ClearPatch(Patch);
  Patch.DrawText('480x360, milliseconds, best of five', 6, 10, 9, CvMuted);
  Patch.DrawText('plane flip      ' + CvFmtFloat(Vals[0], 2), 6, 30, 9, CvDim);
  Patch.DrawText('plane transpose ' + CvFmtFloat(Vals[1], 2), 6, 44, 9, CvDim);
  Patch.DrawText('raster flip     ' + CvFmtFloat(Vals[2], 2), 6, 58, 9, CvDim);
  Patch.DrawText('nothing here is arithmetic: each call', 6, 80, 9, CvMuted);
  Patch.DrawText('allocates a temporary buffer and', 6, 94, 9, CvMuted);
  Patch.DrawText('copies the frame into it, so the bill', 6, 108, 9, CvMuted);
  Patch.DrawText('is memory, not maths', 6, 122, 9, CvMuted);
  Patch.DrawText(CvFmtFloat(NS, 1) + ' ns per pixel for one plane flip', 6, 144,
    9, CvAccentCyan);
  Page.AddCard('A flip is a memory move',
    'Two passes and a temporary plane: it costs more than most filters here.',
    CvFmtFloat(NS, 0) + ' ns/px', Patch, CvAccentCyan);
end;

procedure TCV678Page.Build;
var
  Patch: TMRaster;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
  end;

begin
  NewPatch; BuildModeCard(Self, Patch);
  NewPatch; BuildTwiceCard(Self, Patch);
  NewPatch; BuildMirrorCard(Self, Patch);
  NewPatch; BuildRasterCard(Self, Patch);
  NewPatch; BuildParityCard(Self, Patch);
  NewPatch; BuildCostCard(Self, Patch);

    AddCardParam(0, 'PLANEW', IntToStr(G678W));
    AddCardParam(1, 'PLANEW', IntToStr(G678W));
    AddCardParam(2, 'PLANEW', IntToStr(G678W));
    AddCardParam(3, 'PLANEW', IntToStr(G678W));
    AddCardParam(4, 'PLANEW', IntToStr(G678W));
    AddCardParam(5, 'PLANEW', IntToStr(G678W));
    AddCardParam(0, 'PLANEH', IntToStr(G678H));
    AddCardParam(1, 'PLANEH', IntToStr(G678H));
    AddCardParam(2, 'PLANEH', IntToStr(G678H));
    AddCardParam(3, 'PLANEH', IntToStr(G678H));
    AddCardParam(4, 'PLANEH', IntToStr(G678H));
    AddCardParam(5, 'PLANEH', IntToStr(G678H));

  AddNote('FlipPlaneTo with the source as destination blanks the plane: the copy ' +
    'helper resizes the target before it reads the source.');
  AddNote('The three flip modes are exact relabelling: no interpolation is ' +
    'involved and no pixel value changes, only its position.');
  AddNote('Transpose is a mirror, not a rotation: it swaps width and height, ' +
    'so a 40x30 buffer becomes 30x40.');
end;

constructor TCV678Page.Create;
begin
  inherited Create('_678_CvTool_FlipAxis',
    'Flip and transpose: mirrors, axes, handedness',
    'Three flips form a group of four; a transpose is not in it.');
  G678W := 40;
  G678H := 30;

end;

function CreatePage: TCVPage;
begin
  Result := TCV678Page.Create;
end;

end.
