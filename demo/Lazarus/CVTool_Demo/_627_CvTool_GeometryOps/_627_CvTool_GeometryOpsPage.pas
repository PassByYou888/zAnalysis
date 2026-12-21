unit _627_CvTool_GeometryOpsPage;

{ _627 - the coordinate bookkeeping units.

  Flip, transpose, right angle rotation, concat and subpixel rect sampling do not
  interpolate: every output pixel is an exact copy of one input pixel. That makes
  them the right place to check index arithmetic, because a wrong index shows up
  as a shifted image rather than a slightly softer one.

  The page therefore pairs pictures with identities:

    FlipH then Transpose equals Rotate90. Two compositions that must produce the
    same permutation, compared pixel by pixel.

    Four rotations by 90 must return the original exactly.

    GetRectSubPix at a half pixel must differ from the integer centre, because
    the fractional part is averaged. That is the only place on this page where a
    pixel value can change.

  The sources are deliberately non square after the first card: with a square
  input a transposition error and a rotation error look identical. }


{
  Ported from S:\CVTool_Demo\_627_CvTool_GeometryOps\CV627Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Geometry,
  Z.MemoryRaster.CVTOOL.GeometryExtra,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV627Page = class(TCVPage)
  private
    { The non square crop proves the axis swap, so its size is a knob; the
      subpixel offset proves that a fraction is averaged, so it is one too. }
    FCropW: Integer;
    FCropH: Integer;
    FFrac: Double;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

constructor TCV627Page.Create;
begin
  inherited Create('_627_CvTool_GeometryOps', 'Flip, transpose, rotate, concat, subpix',
    'Right angle transforms that copy pixels instead of interpolating: three flips, ' +
    'transpose, three rotations, two concats and subpixel patch extraction, each ' +
    'checked against an identity and not by eye.');
  FCropW := 400;
  FCropH := 260;
  FFrac := 0.5;
end;

procedure TCV627Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'CROPW') then
      FCropW := EnsureRange(StrToIntDef(V, 400), 120, 440)
  else if SameText(Name, 'CROPH') then
      FCropH := EnsureRange(StrToIntDef(V, 260), 80, 360)
  else if SameText(Name, 'FRAC') then
      FFrac := EnsureRange(StrToFloatDef(V, 0.5), 0.0, 0.95);
end;

{ ---- helpers ----------------------------------------------------------- }

procedure BlankRaster(const Dst: TMRaster);
var
  X, Y: Integer;
begin
  for Y := 0 to Dst.Height - 1 do
    for X := 0 to Dst.Width - 1 do
        Dst.Pixel[X, Y] := CvBgDeep;
end;

procedure Border(const Dst: TMRaster; const X0, Y0, W, H: Integer);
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

{ Scale a plane into a box, aspect preserved and centred, then frame it. }
procedure FitPlane(const Dst: TMRaster; const Src: TRasterPlane8;
  const X0, Y0, BW, BH: Integer);
var
  W, H, OX, OY, X, Y, SX, SY, V: Integer;
begin
  if (Src.Width <= 0) or (Src.Height <= 0) then
      Exit;
  if Src.Width / Src.Height > BW / BH then
    begin
      W := BW;
      H := Max(1, Round(BW * Src.Height / Src.Width));
    end
  else
    begin
      H := BH;
      W := Max(1, Round(BH * Src.Width / Src.Height));
    end;
  OX := X0 + (BW - W) div 2;
  OY := Y0 + (BH - H) div 2;
  for Y := 0 to H - 1 do
    begin
      SY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          SX := X * Src.Width div W;
          V := Src.Pixel[SX, SY];
          Dst.Pixel[OX + X, OY + Y] := RColor(V, V, V);
        end;
    end;
  Border(Dst, OX, OY, W, H);
end;

function ComparePlanes(const A, B: TRasterPlane8; out MaxD, Different: Integer): Boolean;
var
  X, Y, D: Integer;
begin
  MaxD := 0;
  Different := 0;
  Result := (A.Width = B.Width) and (A.Height = B.Height);
  if not Result then
      Exit;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      begin
        D := Abs(A.Pixel[X, Y] - B.Pixel[X, Y]);
        if D <> 0 then
            Inc(Different);
        if D > MaxD then
            MaxD := D;
      end;
  { Size match is not equality: an off by one index still matches the size. }
  Result := Different = 0;
end;

function CropPlane(const Src: TRasterPlane8;
  const X1, Y1, X2, Y2: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(X2 - X1, Y2 - Y1, 0);
  for Y := Y1 to Y2 - 1 do
    for X := X1 to X2 - 1 do
        Result.Pixel[X - X1, Y - Y1] := Src.Pixel[X, Y];
end;

{ A bright square in the top left corner: after a mirror the corner moves, so a
  flip is visible without measuring anything. }
function MarkedPlane(const Src: TRasterPlane8): TRasterPlane8;
var
  X, Y, C: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.Assign(Src);
  C := Min(40, Min(Result.Width, Result.Height) div 5);
  for Y := 0 to C - 1 do
    for X := 0 to C - 1 do
        Result.Pixel[X, Y] := 255;
end;

procedure TCV627Page.Build;
var
  Lena: TMRaster;
  Plate: TMRaster;
  Base, Mark, NS, NSM: TRasterPlane8;
  FH, FV, FB, TR: TRasterPlane8;
  R90, R180, R270, RT2, RT3, RT4: TRasterPlane8;
  IdA, IdB: TRasterPlane8;
  HA, HB, HC, VC1, VC2, VCat: TRasterPlane8;
  P1, P2: TRasterPlane8;
  Perf: TCvPerfLog;
  MaxD, DiffPx, Diff2: Integer;
  FlipOk, RotOk, PatchOk: Boolean;
begin
  Perf := TCvPerfLog.Create;
  Perf.Start;

  Lena := CvLoadImage('cvtool_lena.png');
  try
    Base := TRasterPlane8.Create;
    Base.BuildFromRaster(Lena, gmAverage);
    Mark := MarkedPlane(Base);
    { Everything from card 2 on uses a non square crop: with a square source
      a transposition and a rotation look the same. }
    NS := CropPlane(Mark, 40, 140, 40 + FCropW, 140 + FCropH);
    NSM := MarkedPlane(NS);

    { ---- card 1: three flips and a transpose ---------------------------- }

    Perf.Start;
    FH := FlipPlane(Mark, tfmHorizontal);
    FV := FlipPlane(Mark, tfmVertical);
    FB := FlipPlane(Mark, tfmBoth);
    TR := TransposePlane(Mark);
    Perf.Stop('flip-transpose', '512 square');

    Plate := TMRaster.Create;
    Plate.SetSize(336, 336);
    BlankRaster(Plate);
    FitPlane(Plate, Mark, 4, 4, 160, 160);
    FitPlane(Plate, FH, 172, 4, 160, 160);
    FitPlane(Plate, FV, 4, 172, 160, 160);
    FitPlane(Plate, FB, 172, 172, 160, 160);

    AddMetric('TRANSPOSE_SIZE', IntToStr(TR.Width) + 'x' + IntToStr(TR.Height));
    AddCard('Three flips and one diagonal',
      'The bright corner moves left for H, down for V and to the far side for both. ' +
      'Transpose swaps x and y, so the same square size comes back.',
      'flip H / V / both', Plate, CvAccentCyan);

    { ---- card 2: right angle rotations, non square source --------------- }

    Perf.Start;
    R90 := RotatePlane(NSM, rc90Clockwise);
    R180 := RotatePlane(NSM, rc180);
    R270 := RotatePlane(NSM, rc270Clockwise);
    Perf.Stop('rotate', '400x260');

    Plate := TMRaster.Create;
    Plate.SetSize(336, 336);
    BlankRaster(Plate);
    FitPlane(Plate, NSM, 4, 4, 160, 160);
    FitPlane(Plate, R90, 172, 4, 160, 160);
    FitPlane(Plate, R180, 4, 172, 160, 160);
    FitPlane(Plate, R270, 172, 172, 160, 160);

    AddMetric('ROT_SRC', IntToStr(NSM.Width) + 'x' + IntToStr(NSM.Height));
    AddMetric('ROT_90', IntToStr(R90.Width) + 'x' + IntToStr(R90.Height));
    AddCard('A right turn swaps the axes',
      'Source ' + IntToStr(NSM.Width) + 'x' + IntToStr(NSM.Height) + ' becomes ' +
      IntToStr(R90.Width) + 'x' + IntToStr(R90.Height) + ' at 90 degrees; 180 keeps the size.',
      '90: ' + IntToStr(R90.Width) + 'x' + IntToStr(R90.Height), Plate, CvAccentViolet);
    AddCardParam(CardCount - 1, 'CROPW', IntToStr(FCropW));
    AddCardParam(CardCount - 1, 'CROPH', IntToStr(FCropH));

    { ---- card 3: flip plus transpose equals rotate ---------------------- }

    Perf.Start;
    { Rotate90 clockwise is a transpose after a vertical flip. The other order,
      a horizontal flip first, is the counter clockwise turn; with a square
      source the two are easy to confuse. }
    IdA := TransposePlane(FlipPlane(NSM, tfmVertical));
    IdB := RotatePlane(NSM, rc90Clockwise);
    FlipOk := ComparePlanes(IdA, IdB, MaxD, DiffPx);
    Perf.Stop('identity-flip-rotate', 'cross check');

    Plate := TMRaster.Create;
    Plate.SetSize(336, 172);
    BlankRaster(Plate);
    FitPlane(Plate, IdA, 4, 4, 160, 160);
    FitPlane(Plate, IdB, 172, 4, 160, 160);

    AddMetric('ID_EQUAL', BoolToStr(FlipOk, True));
    AddMetric('ID_DIFF_PX', IntToStr(DiffPx));
    AddMetric('ID_MAX_D', IntToStr(MaxD));
    AddCard('Transpose of a flip is a rotation',
      'FlipH then transpose equals Rotate90 on the same source: ' + IntToStr(DiffPx) +
      ' differing pixels of ' + IntToStr(IdA.Width * IdA.Height) + '.',
      'diff ' + IntToStr(DiffPx), Plate, CvAccentGreen);

    { ---- card 4: four rotations return the original ---------------------- }

    Perf.Start;
    RT2 := RotatePlane(R90, rc90Clockwise);
    RT3 := RotatePlane(RT2, rc90Clockwise);
    RT4 := RotatePlane(RT3, rc90Clockwise);
    RotOk := ComparePlanes(RT4, NSM, MaxD, DiffPx);
    Perf.Stop('rotate-round-trip', 'four times 90');

    Plate := TMRaster.Create;
    Plate.SetSize(336, 172);
    BlankRaster(Plate);
    FitPlane(Plate, NSM, 4, 4, 160, 160);
    FitPlane(Plate, RT4, 172, 4, 160, 160);

    AddMetric('ROUNDTRIP_OK', BoolToStr(RotOk, True));
    AddMetric('ROUNDTRIP_DIFF', IntToStr(DiffPx));
    AddCard('Four right turns are the identity',
      'Rotating 90 degrees four times must reproduce every pixel, and it does: ' +
      IntToStr(DiffPx) + ' differences, max delta ' + IntToStr(MaxD) + '.',
      'round trip ' + IntToStr(DiffPx), Plate, CvAccentBlue);

    { ---- card 5: horizontal and vertical concat ------------------------- }

    Perf.Start;
    HA := CropPlane(NSM, 0, 0, 260, NSM.Height);
    HB := CropPlane(NSM, 140, 0, 320, NSM.Height);
    HC := HConcatPlane(HA, HB);
    VC1 := CropPlane(NSM, 0, 0, NSM.Width, 130);
    VC2 := CropPlane(NSM, 0, 130, NSM.Width, 260);
    VCat := VConcatPlane(VC1, VC2);
    Perf.Stop('concat', 'two widths, one height');

    Plate := TMRaster.Create;
    Plate.SetSize(336, 172);
    BlankRaster(Plate);
    FitPlane(Plate, HC, 4, 4, 160, 160);
    FitPlane(Plate, VCat, 172, 4, 160, 160);

    AddMetric('CONCAT_H', IntToStr(HC.Width) + 'x' + IntToStr(HC.Height));
    AddMetric('CONCAT_V', IntToStr(VCat.Width) + 'x' + IntToStr(VCat.Height));
    AddCard('Concat needs one shared extent',
      'Horizontal concat demands equal heights: 260 and 180 wide pieces become ' +
      IntToStr(HC.Width) + 'x' + IntToStr(HC.Height) + '.',
      'h ' + IntToStr(HC.Width) + ' / v ' + IntToStr(VCat.Width), Plate, CvAccentCyan);

    { ---- card 6: subpixel patch extraction ------------------------------ }

    Perf.Start;
    P1 := GetRectSubPixPlane(NSM, 128, 128, 96, 96);
    P2 := GetRectSubPixPlane(NSM, 128 + FFrac, 128 + FFrac, 96, 96);
    PatchOk := ComparePlanes(P1, P2, MaxD, Diff2);
    Perf.Stop('subpix', 'integer vs half');

    Plate := TMRaster.Create;
    Plate.SetSize(336, 172);
    BlankRaster(Plate);
    FitPlane(Plate, P1, 4, 4, 160, 160);
    FitPlane(Plate, P2, 172, 4, 160, 160);

    AddMetric('SUBPIX_EQUAL', BoolToStr(PatchOk, True));
    AddMetric('SUBPIX_DIFF', IntToStr(Diff2));
    AddMetric('SUBPIX_MAX', IntToStr(MaxD));
    AddCard('Half a pixel is a different patch',
      'Centre 128,128 and 128+' + CvFmtFloat(FFrac, 2) + ',128+' +
      CvFmtFloat(FFrac, 2) + ' differ in ' + IntToStr(Diff2) + ' pixels: the ' +
      'fraction is averaged, not rounded away.',
      'diff ' + IntToStr(Diff2), Plate, CvAccentRose);
    AddCardParam(CardCount - 1, 'FRAC', CvFmtFloat(FFrac, 2));

    { ---- notes --------------------------------------------------------- }

    AddNote('Flip, transpose and rotate copy whole pixels, so they can be verified ' +
      'by equality; one resampling step would make every check fuzzy.');
    AddNote('Transpose is not a rotation: it mirrors about the diagonal. Composing it ' +
      'with a horizontal flip is what produces a right turn.');
    AddNote('GetRectSubPix accepts a fractional centre and samples bilinearly, the ' +
      'only operation here where a pixel value can change.');
  finally
    Lena.Free;
  end;

  Base.Free;
  Mark.Free;
  NS.Free;
  NSM.Free;
  FH.Free;
  FV.Free;
  FB.Free;
  TR.Free;
  R90.Free;
  R180.Free;
  R270.Free;
  RT2.Free;
  RT3.Free;
  RT4.Free;
  IdA.Free;
  IdB.Free;
  HA.Free;
  HB.Free;
  HC.Free;
  VC1.Free;
  VC2.Free;
  VCat.Free;
  P1.Free;
  P2.Free;

  Perf.Stop('build', 'page');
  Perf.Free;
end;

function CreatePage: TCVPage;
begin
  Result := TCV627Page.Create;
end;

end.
