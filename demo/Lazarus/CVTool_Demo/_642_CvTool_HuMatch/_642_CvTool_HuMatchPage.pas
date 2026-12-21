unit _642_CvTool_HuMatchPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  Seven Hu invariants are sold as "rotation, scale and translation invariant".
  This page rasterises known polygons, measures how invariant they actually are
  once a pixel grid is involved, and then prices the difference with MatchShapes
  I1/I2/I3 on contour polygons. }


{
  Ported from S:\CVTool_Demo\_642_CvTool_HuMatch\CV642Page.pas.  What changed:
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
  Z.Core, Z.MemoryRaster,
  CvToolDemo.Kit, CvToolDemo.Page,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Moments,
  Z.MemoryRaster.CVTOOL.Contours,
  Z.MemoryRaster.CVTOOL.MatchShapes;

type
  TCV642Page = class(TCVPage)
  private
    FRotDeg: Integer;
    FSMax: Double;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

var
  { Live values the card helpers read. }
  G642RotDeg: Integer;
  G642SMax: Double;

procedure TCV642Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'ROT') then
    begin
      FRotDeg := EnsureRange(StrToIntDef(V, 60), 10, 90);
      G642RotDeg := FRotDeg;
    end
  else if SameText(Name, 'SMAX') then
    begin
      FSMax := EnsureRange(StrToFloatDef(V, 2.0), 1.1, 3.0);
      G642SMax := FSMax;
    end;
end;

const
  SceneW = 256;
  SceneH = 256;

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
  const X0, Y0, W, H: Integer; const Gain: Double);
var
  X, Y, PX, PY, V: Integer;
begin
  for Y := 0 to H - 1 do
    begin
      PY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          PX := X * Src.Width div W;
          V := Round(Src.Pixel[PX, PY] * Gain);
          if V > 255 then V := 255;
          if V < 0 then V := 0;
          Dst.Pixel[X0 + X, Y0 + Y] := RColor(V, V, V);
        end;
    end;
  Frame(Dst, X0, Y0, W, H);
end;

function ClampByte(const V: Integer): Byte;
begin
  if V < 0 then Result := 0
  else if V > 255 then Result := 255
  else Result := V;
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
      Dst.DrawText(CvFmtFloat(Values[I], Digits), X1, Base + 19, 9, CvDim);
    end;
end;

{ ---- polygon raster ----------------------------------------------------- }

{ Even-odd crossing fill of a polygon given in doubles, rotated by Angle and
  scaled by S around the scene centre, then offset by DX/DY. Rotation happens
  before rasterisation, so the shape is exact in continuous space and only the
  sampling step is lossy. }
procedure FillPoly(const Dst: TRasterPlane8;
  const Poly: array of TPointF; const Angle, S: Double; const DX, DY, Level: Double);
var
  X, Y, I, J, K: Integer;
  Pts: array of TPointF;
  CA, SA, CX, CY, RX, RY, PY: Double;
  Odd, Cross: Boolean;
begin
  SetLength(Pts, Length(Poly));
  CA := Cos(Angle);
  SA := Sin(Angle);
  CX := SceneW / 2;
  CY := SceneH / 2;
  for I := 0 to High(Poly) do
    begin
      RX := (Poly[I].X - CX) * S;
      RY := (Poly[I].Y - CY) * S;
      Pts[I].X := CX + DX + RX * CA - RY * SA;
      Pts[I].Y := CY + DY + RX * SA + RY * CA;
    end;

  Dst.SetSize(SceneW, SceneH, 0);
  for Y := 0 to SceneH - 1 do
    for X := 0 to SceneW - 1 do
      begin
        PY := Y + 0.5;
        Odd := False;
        K := High(Pts);
        for J := 0 to High(Pts) do
          begin
            if ((Pts[J].Y > PY) <> (Pts[K].Y > PY)) then
              begin
                Cross := (X + 0.5) < Pts[J].X +
                  (PY - Pts[J].Y) * (Pts[K].X - Pts[J].X) / (Pts[K].Y - Pts[J].Y);
                if Cross then
                    Odd := not Odd;
              end;
            K := J;
          end;
        if Odd then
            Dst.Pixel[X, Y] := Round(Level);
      end;
end;

procedure MakeMask(const Dst: TRasterPlane8; const Poly: array of TPointF;
  const Angle, S, DX, DY: Double; const Level: Double = 255);
begin
  FillPoly(Dst, Poly, Angle, S, DX, DY, Level);
end;

procedure ShapeSquare(var P: array of TPointF);
begin
  P[0].X := SceneW / 2 - 60; P[0].Y := SceneH / 2 - 60;
  P[1].X := SceneW / 2 + 60; P[1].Y := SceneH / 2 - 60;
  P[2].X := SceneW / 2 + 60; P[2].Y := SceneH / 2 + 60;
  P[3].X := SceneW / 2 - 60; P[3].Y := SceneH / 2 + 60;
end;

{ Asymmetric L: a four fold symmetric square would hide a rotation error. }
procedure ShapeL(var P: array of TPointF);
begin
  P[0].X := SceneW / 2 - 70; P[0].Y := SceneH / 2 - 70;
  P[1].X := SceneW / 2 - 10; P[1].Y := SceneH / 2 - 70;
  P[2].X := SceneW / 2 - 10; P[2].Y := SceneH / 2 - 10;
  P[3].X := SceneW / 2 + 70; P[3].Y := SceneH / 2 - 10;
  P[4].X := SceneW / 2 + 70; P[4].Y := SceneH / 2 + 70;
  P[5].X := SceneW / 2 - 70; P[5].Y := SceneH / 2 + 70;
end;

{ ---- Hu maths ----------------------------------------------------------- }

{ Signed log of a Hu value: sign preserved, magnitude in log10. Values at or
  below 1e-300 are reported as zero because log has nothing to say there. }
function HuLog(const V: Double): Double;
begin
  if Abs(V) < 1E-300 then
      Result := 0
  else
      Result := Sign(V) * Log10(Abs(V));
end;

{ Largest relative change across the seven invariants. A pure log difference
  explodes on h5..h7, which sit at the noise floor, so each component is
  measured against its own magnitude instead. }
function HuRelDev(const A, B: TCVTOOLHuMoments): Double;
var
  I: Integer;
  D, Den: Double;
begin
  Result := 0;
  for I := 0 to 6 do
    begin
      Den := Abs(A[I]);
      if Abs(B[I]) > Den then
          Den := Abs(B[I]);
      if Den < 1E-12 then
          D := 0
      else
          D := Abs(A[I] - B[I]) / Den;
      if D > Result then
          Result := D;
    end;
end;

{ ---- card 1: rotation --------------------------------------------------- }

procedure BuildRotateCard(const Page: TCVPage; const Patch: TMRaster);
var
  M0, M1, M2: TRasterPlane8;
  H0, H1, H2: TCVTOOLHuMoments;
  P: array[0..5] of TPointF;
  Dev1, Dev2: Double;
begin
  M0 := nil; M1 := nil; M2 := nil;
  try
    ShapeL(P);
    M0 := TRasterPlane8.Create; MakeMask(M0, P, 0, 1, 0, 0);
    M1 := TRasterPlane8.Create; MakeMask(M1, P, 30 * Pi / 180, 1, 0, 0);
    M2 := TRasterPlane8.Create;
    MakeMask(M2, P, G642RotDeg * Pi / 180, 1, 0, 0);
    H0 := HuMomentsOf(PlaneMoments(M0, True));
    H1 := HuMomentsOf(PlaneMoments(M1, True));
    H2 := HuMomentsOf(PlaneMoments(M2, True));
    Dev1 := HuRelDev(H0, H1);
    Dev2 := HuRelDev(H0, H2);

    Page.AddMetric('ROT30_RELDEV', CvFmtFloat(Dev1, 4));
    Page.AddMetric('ROT_HI_RELDEV', CvFmtFloat(Dev2, 4));
    Page.AddMetric('ROT_H1_0', CvFmtFloat(HuLog(H0[0]), 3));
    Page.AddMetric('ROT_H1_30', CvFmtFloat(HuLog(H1[0]), 3));
    Page.AddMetric('ROT_H1_HI', CvFmtFloat(HuLog(H2[0]), 3));

    ClearPatch(Patch);
    BlitPlane(Patch, M0, 4, 24, 100, 100, 1.0);
    BlitPlane(Patch, M1, 118, 24, 100, 100, 1.0);
    BlitPlane(Patch, M2, 232, 24, 100, 100, 1.0);
    Patch.DrawText('0 deg', 4, 4, 9, CvMuted);
    Patch.DrawText('30 deg', 118, 4, 9, CvMuted);
    Patch.DrawText(IntToStr(G642RotDeg) + ' deg', 232, 4, 9, CvMuted);
    Patch.DrawText('log10 |h1| ' + CvFmtFloat(HuLog(H0[0]), 2) + ' / ' +
      CvFmtFloat(HuLog(H1[0]), 2) + ' / ' + CvFmtFloat(HuLog(H2[0]), 2), 4, 132, 9,
      CvAccentCyan);
    Patch.DrawText('worst relative drift ' + CvFmtFloat(Dev2 * 100, 2) + ' % of the value',
      4, 144, 9, CvDim);
    Page.AddCard('Rotation is invariant up to the pixel grid',
      'The polygon is rotated before it is rasterised, so the continuous shape is ' +
      'exact. What still moves the invariants is sampling: an L of integer pixels ' +
      'becomes a slightly different pixel set at 30 and 60 degrees.',
      CvFmtFloat(Dev2 * 100, 2) + ' % worst', Patch, CvAccentBlue);
    Page.AddCardParam(Page.CardCount - 1, 'ROT', IntToStr(G642RotDeg));
  finally
    if M2 <> nil then M2.Free;
    if M1 <> nil then M1.Free;
    if M0 <> nil then M0.Free;
  end;
end;

{ ---- card 2: scale ------------------------------------------------------ }

procedure BuildScaleCard(const Page: TCVPage; const Patch: TMRaster);
var
  S: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  Values, Measured: array[0..3] of Double;
  M: TRasterPlane8;
  H, HRef: TCVTOOLHuMoments;
  P: array[0..3] of TPointF;
  I: Integer;
  Shift, Pred: Double;
begin
  S[0] := 0.5; S[1] := 0.75; S[2] := 1.5; S[3] := G642SMax;
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentCyan;
  Cols[2] := CvAccentGreen; Cols[3] := CvAccentRose;
  M := nil;
  try
    ShapeSquare(P);
    M := TRasterPlane8.Create;
    MakeMask(M, P, 0, 1, 0, 0);
    HRef := HuMomentsOf(PlaneMoments(M, True));

    for I := 0 to 3 do
      begin
        M.Free;
        M := TRasterPlane8.Create;
        MakeMask(M, P, 0, S[I], 0, 0);
        H := HuMomentsOf(PlaneMoments(M, True));
        Shift := HuLog(H[0]) - HuLog(HRef[0]);
        Pred := 4 * Log10(S[I]);
        Values[I] := Abs(Pred);
        Measured[I] := Abs(Shift);
        Names[I] := CvFmtFloat(S[I], 2);
        Page.AddMetric('SCALE' + IntToStr(Round(S[I] * 100)) + '_SHIFT', CvFmtFloat(Shift, 3));
        Page.AddMetric('SCALE' + IntToStr(Round(S[I] * 100)) + '_PRED', CvFmtFloat(Pred, 3));
      end;

    ClearPatch(Patch);
    BarPlot(Patch, Values, Names, Cols, 92, 58, 44, 70, 52, 2);
    Patch.DrawText('bars: 4 log10 s, the drift mu20 would show', 4, 128, 9, CvAccentCyan);
    Patch.DrawText('measured shift: ' + CvFmtFloat(Measured[0], 3) + ' / ' +
      CvFmtFloat(Measured[1], 3) + ' / ' + CvFmtFloat(Measured[2], 3) + ' / ' +
      CvFmtFloat(Measured[3], 3) + ' decades', 4, 140, 9, CvDim);
    Page.AddCard('Hu normalises the scale away',
      'Every Hu value is divided by m00 raised to (p+q+2)/2, so a pure zoom cancels ' +
      'exactly: h1 does not move. The bars are what the raw central moment mu20 would ' +
      'do instead, s^4 or 4 log10 s decades of drift.',
      '0.00 decades up to s = ' + CvFmtFloat(S[3], 2), Patch, CvAccentCyan);
    Page.AddCardParam(Page.CardCount - 1, 'SMAX', CvFmtFloat(G642SMax, 2));
  finally
    if M <> nil then M.Free;
  end;
end;

{ ---- card 3: translation ------------------------------------------------ }

procedure BuildShiftCard(const Page: TCVPage; const Patch: TMRaster);
var
  A, B: TRasterPlane8;
  MA, MB: TCVTOOLMoments;
  Dev, DX, DY: Double;
  P: array[0..3] of TPointF;
begin
  A := nil; B := nil;
  try
    ShapeSquare(P);
    A := TRasterPlane8.Create; MakeMask(A, P, 0, 1, 0, 0);
    B := TRasterPlane8.Create; MakeMask(B, P, 0, 1, 37, -21);
    MA := PlaneMoments(A, True);
    MB := PlaneMoments(B, True);
    Dev := HuRelDev(HuMomentsOf(MA), HuMomentsOf(MB));
    DX := MB.M10 / MB.M00 - MA.M10 / MA.M00;
    DY := MB.M01 / MB.M00 - MA.M01 / MA.M00;

    Page.AddMetric('TRANS_M00_A', CvFmtFloat(MA.M00, 0));
    Page.AddMetric('TRANS_M00_B', CvFmtFloat(MB.M00, 0));
    Page.AddMetric('TRANS_RELDEV', CvFmtFloat(Dev, 6));
    Page.AddMetric('TRANS_SHIFT_X', CvFmtFloat(DX, 3));
    Page.AddMetric('TRANS_SHIFT_Y', CvFmtFloat(DY, 3));
    Page.AddMetric('CENTROID_A_X', CvFmtFloat(MA.M10 / MA.M00, 2));
    Page.AddMetric('CENTROID_A_Y', CvFmtFloat(MA.M01 / MA.M00, 2));

    ClearPatch(Patch);
    { Same 108 px plates as card 5: at 148 the plates reached y 172 and swallowed
      the two caption lines. }
    BlitPlane(Patch, A, 10, 24, 108, 108, 1.0);
    BlitPlane(Patch, B, 178, 24, 108, 108, 1.0);
    Patch.DrawText('centred', 10, 4, 9, CvMuted);
    Patch.DrawText('moved by 37, -21', 178, 4, 9, CvMuted);
    Patch.DrawText('centroid moved ' + CvFmtFloat(DX, 1) + ', ' + CvFmtFloat(DY, 1) +
      '; invariants moved ' + CvFmtFloat(Dev, 6), 6, 140, 9, CvAccentCyan);
    Patch.DrawText('whole pixels only, so nothing is resampled', 6, 154, 9, CvDim);
    Page.AddCard('Translation is the one that is truly exact',
      'Moving the mask by whole pixels changes M10 and M01 by m00 times the offset and ' +
      'leaves the central moments alone. The centroid tracks the shift exactly while ' +
      'the Hu values do not move at all.',
      CvFmtFloat(Dev, 6) + ' worst', Patch, CvAccentGreen);
  finally
    if B <> nil then B.Free;
    if A <> nil then A.Free;
  end;
end;

{ ---- card 4: MatchShapes on polygons ------------------------------------ }

procedure BuildMatchCard(const Page: TCVPage; const Patch: TMRaster);
var
  Sq, Tri, Cir: TCVTOOLContour;
  Same, Diff: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  Values: array[0..2] of Double;
  I: Integer;
  SelfI1, CircleI1: Double;
begin
  SetLength(Sq, 4);
  Sq[0] := Point(68, 68);
  Sq[1] := Point(188, 68);
  Sq[2] := Point(188, 188);
  Sq[3] := Point(68, 188);
  SetLength(Tri, 3);
  Tri[0] := Point(128, 56);
  Tri[1] := Point(54, 190);
  Tri[2] := Point(202, 190);
  SetLength(Cir, 48);
  for I := 0 to 47 do
      Cir[I] := Point(Round(128 + 66 * Cos(I * 2 * Pi / 48)),
        Round(128 + 66 * Sin(I * 2 * Pi / 48)));

  Names[0] := 'I1'; Names[1] := 'I2'; Names[2] := 'I3';
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentGreen; Cols[2] := CvAccentRose;
  for I := 0 to 2 do
    begin
      Same[I] := MatchShapes(Sq, Sq, TCVTOOLShapeMatchMethod(I));
      Diff[I] := MatchShapes(Sq, Tri, TCVTOOLShapeMatchMethod(I));
      Values[I] := Diff[I];
    end;
  SelfI1 := MatchShapes(Sq, Sq, smmI1);
  CircleI1 := MatchShapes(Sq, Cir, smmI1);

  Page.AddMetric('MATCH_I1', CvFmtFloat(Diff[0], 4));
  Page.AddMetric('MATCH_I2', CvFmtFloat(Diff[1], 4));
  Page.AddMetric('MATCH_I3', CvFmtFloat(Diff[2], 4));
  Page.AddMetric('MATCH_SELF_I1', CvFmtFloat(SelfI1, 6));
  Page.AddMetric('MATCH_CIRCLE_I1', CvFmtFloat(CircleI1, 4));

  ClearPatch(Patch);
  BarPlot(Patch, Values, Names, Cols, 92, 58, 44, 70, 52, 3);
  Patch.DrawText('square vs triangle, one distance per method', 4, 128, 9, CvDim);
  Patch.DrawText('square vs itself I1 = ' + CvFmtFloat(SelfI1, 5) + ', circle ' +
    CvFmtFloat(CircleI1, 4), 4, 140, 9, CvAccentCyan);
  Page.AddCard('I1, I2 and I3 rank, they do not measure pixels',
    'All three compare the same seven invariants with different weightings, so their ' +
    'numbers are not comparable to each other and carry no unit. Only the ordering and ' +
    '"self match is zero" are facts you can build on.',
    CvFmtFloat(Diff[2], 2) + ' at I3 for square vs triangle', Patch, CvAccentViolet);
end;

{ ---- card 5: binary moments versus grey moments ------------------------ }

procedure BuildBinaryCard(const Page: TCVPage; const Patch: TMRaster);
var
  Bin, Grey: TRasterPlane8;
  MBin, MGrey: TCVTOOLMoments;
  P: array[0..3] of TPointF;
  X, Y: Integer;
  Ratio, DX, DY: Double;
begin
  Bin := nil; Grey := nil;
  try
    ShapeSquare(P);
    Bin := TRasterPlane8.Create;
    MakeMask(Bin, P, 0, 1, 0, 0);
    { Same square filled with a vertical ramp 40..200 instead of a flat 255: the
      binary flag is then the only difference between the two moment calls. }
    Grey := TRasterPlane8.Create;
    Grey.SetSize(SceneW, SceneH, 0);
    for Y := 0 to SceneH - 1 do
      for X := 0 to SceneW - 1 do
        begin
          if Bin.Pixel[X, Y] > 0 then
              Grey.Pixel[X, Y] := ClampByte(40 + Y * 160 div SceneH)
          else
              Grey.Pixel[X, Y] := 0;
        end;

    MBin := PlaneMoments(Bin, True);
    MGrey := PlaneMoments(Grey, False);
    Ratio := MGrey.M00 / MBin.M00;
    DX := MGrey.M10 / MGrey.M00 - MBin.M10 / MBin.M00;
    DY := MGrey.M01 / MGrey.M00 - MBin.M01 / MBin.M00;

    Page.AddMetric('M00_BINARY', CvFmtFloat(MBin.M00, 0));
    Page.AddMetric('M00_GREY', CvFmtFloat(MGrey.M00, 0));
    Page.AddMetric('M00_RATIO', CvFmtFloat(Ratio, 3));
    Page.AddMetric('CENTROID_DX', CvFmtFloat(DX, 3));
    Page.AddMetric('CENTROID_DY', CvFmtFloat(DY, 3));

    ClearPatch(Patch);
    { 108 px plates instead of 148: the old pair ran from y 24 to 172, so the two
      caption lines at 132 / 144 were painted inside the plate instead of under
      it.  The captions now sit at 140 / 154. }
    BlitPlane(Patch, Bin, 10, 24, 108, 108, 1.0);
    BlitPlane(Patch, Grey, 178, 24, 108, 108, 1.0);
    Patch.DrawText('binary: M00 = ' + CvFmtFloat(MBin.M00, 0), 10, 4, 9, CvMuted);
    Patch.DrawText('grey ramp: M00 = ' + CvFmtFloat(MGrey.M00, 0), 178, 4, 9, CvMuted);
    Patch.DrawText('M00 ratio ' + CvFmtFloat(Ratio, 2) + ', centroid moved ' +
      CvFmtFloat(DY, 1) + ' px', 6, 140, 9, CvAccentCyan);
    Patch.DrawText('same pixels, same edge, different weights', 6, 154, 9, CvDim);
    Page.AddCard('Binary moments count pixels, grey moments count weight',
      'With Binary = True every non zero pixel counts as one, so M00 is the area. With ' +
      'Binary = False M00 is the sum of the levels, 119 per pixel on this ramp. ' +
      'The centroid shifts as well, because bright rows pull harder.',
      CvFmtFloat(Ratio, 2) + 'x M00', Patch, CvAccentRose);
  finally
    if Grey <> nil then Grey.Free;
    if Bin <> nil then Bin.Free;
  end;
end;

{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Patch: TMRaster);
var
  Sizes: array[0..2] of Integer;
  Loops: array[0..2] of Integer;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  Values, Ms: array[0..2] of Double;
  P, Tmp: TRasterPlane8;
  M: TCVTOOLMoments;
  L: TCvPerfLog;
  I, Rep, X, Y, PX, PY: Integer;
begin
  Sizes[0] := 128; Sizes[1] := 256; Sizes[2] := 512;
  Loops[0] := 16; Loops[1] := 4; Loops[2] := 1;
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentGreen; Cols[2] := CvAccentRose;
  P := nil; Tmp := nil;
  L := TCvPerfLog.Create;
  try
    P := TRasterPlane8.Create;
    P.SetSize(SceneW, SceneH, 0);
    for Y := 0 to SceneH - 1 do
      for X := 0 to SceneW - 1 do
        if Sqr(X - SceneW div 2) + Sqr(Y - SceneH div 2) <= Sqr(70) then
            P.Pixel[X, Y] := 255;

    for I := 0 to 2 do
      begin
        Tmp := TRasterPlane8.Create;
        Tmp.SetSize(Sizes[I], Sizes[I], 0);
        for Y := 0 to Sizes[I] - 1 do
          begin
            PY := Y * SceneH div Sizes[I];
            for X := 0 to Sizes[I] - 1 do
              begin
                PX := X * SceneW div Sizes[I];
                Tmp.Pixel[X, Y] := P.Pixel[PX, PY];
              end;
          end;
        { One throwaway call so the timed loops never pay for a cold cache. }
        M := PlaneMoments(Tmp, False);
        L.Start;
        for Rep := 1 to Loops[I] do
            M := PlaneMoments(Tmp, False);
        L.Stop('mom' + IntToStr(Sizes[I]), 'x' + IntToStr(Loops[I]));
        Ms[I] := L.TotalMS / Loops[I];
        Values[I] := Ms[I] * 1000000 / Sqr(Sizes[I]);
        Names[I] := IntToStr(Sizes[I]);
        Page.AddMetric('COST_' + IntToStr(Sizes[I]) + '_MS', CvFmtFloat(Ms[I], 2));
        Page.AddMetric('COST_' + IntToStr(Sizes[I]) + '_NSPX', CvFmtFloat(Values[I], 0));
        Tmp.Free;
        Tmp := nil;
      end;
    Page.AddMetric('MASS_512', CvFmtFloat(M.M00, 0));

    ClearPatch(Patch);
    BarPlot(Patch, Values, Names, Cols, 92, 62, 50, 84, 56, 0);
    Patch.DrawText('ns per pixel, disc of 70 px radius, 16/4/1 passes averaged', 4, 132, 9,
      CvDim);
    Patch.DrawText('one scan for 24 moments, cache sets the price',
      4, 144, 9, CvAccentCyan);
    Page.AddCard('One scan, but the cache sets the price',
      'All moments accumulate during a single scan, so nothing is recomputed per ' +
      'moment. The per pixel price still climbs from ' + CvFmtFloat(Values[0], 0) +
      ' to ' + CvFmtFloat(Values[2], 0) + ' ns as the plane goes 128 -> 512: the ' +
      'working set stops fitting in cache.',
      CvFmtFloat(Values[0], 0) + ' to ' + CvFmtFloat(Values[2], 0) + ' ns/px', Patch,
      CvAccentRose);
  finally
    if Tmp <> nil then Tmp.Free;
    if P <> nil then P.Free;
    L.Free;
  end;
end;

procedure TCV642Page.Build;
var
  Patch: TMRaster;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  NewPatch; BuildRotateCard(Self, Patch);
  NewPatch; BuildScaleCard(Self, Patch);
  NewPatch; BuildShiftCard(Self, Patch);
  NewPatch; BuildMatchCard(Self, Patch);
  NewPatch; BuildBinaryCard(Self, Patch);
  NewPatch; BuildCostCard(Self, Patch);

  AddNote('PlaneMoments(Src, Binary) computes the ten spatial, seven central and seven normalised moments; HuMomentsOf turns them into the seven invariants.');
  AddNote('MatchShapes takes two TCVTOOLContour polygons plus smmI1/I2/I3 and returns a unitless distance; a self match is exactly zero.');
  AddNote('Shapes are rotated and scaled before rasterisation, so the only error left is the pixel sampling step.');
end;

constructor TCV642Page.Create;
begin
  FRotDeg := 60;
  FSMax := 2.0;
  G642RotDeg := 60;
  G642SMax := 2.0;
  inherited Create('_642_CvTool_HuMatch', 'Hu moments: rotate, scale, match',
    'CVTOOL.Moments and CVTOOL.MatchShapes - what invariance survives the grid');
end;

function CreatePage: TCVPage;
begin
  Result := TCV642Page.Create;
end;

end.


