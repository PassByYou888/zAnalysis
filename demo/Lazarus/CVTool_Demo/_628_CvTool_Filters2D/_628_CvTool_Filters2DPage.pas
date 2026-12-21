unit _628_CvTool_Filters2DPage;

{ _628 - arbitrary kernels, separability, local variance and Gabor banks.

  Filter2D correlates: the kernel is written as it is read, so
  dst(x,y) = sum kernel(i,j) * src(x + i - anchorX, y + j - anchorY). With a
  symmetric kernel, which is most of them, correlation and convolution agree and
  nobody notices. With an antisymmetric kernel they produce mirrored pictures,
  and the page shows both so the convention is visible instead of implicit.

  The rest is cost and content:

    SepFilter2D applies a row kernel then a column kernel. A box has rank one, so
    the separable form must agree with the full 2D form exactly, at a fraction of
    the multiplications.

    SqrBoxFilter returns E[x^2] over a window; subtracting the square of the local
    mean leaves the local variance, which is the texture map.

    Gabor is a sinusoid inside a Gaussian; four orientations split the image into
    four directional energy maps. }


{
  Ported from S:\CVTool_Demo\_628_CvTool_Filters2D\CV628Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Filter2D,
  Z.MemoryRaster.CVTOOL.FilterExtra,
  Z.MemoryRaster.CVTOOL.CoreExtra,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV628Page = class(TCVPage)
  private
    { Box size, variance window, Gabor kernel size, sharpen delta, border value. }
    FBox: Integer;
    FWin: Integer;
    FGks: Integer;
    FDelta: Integer;
    FBVal: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

constructor TCV628Page.Create;
begin
  inherited Create('_628_CvTool_Filters2D', 'Custom kernels, separable, variance, gabor',
    'Correlation against convolution on an antisymmetric kernel, a separable box that ' +
    'must match the 2D form, local variance as a texture map, and a four orientation ' +
    'Gabor bank.');
  FBox := 5;
  FWin := 9;
  FGks := 31;
  FDelta := 40;
  FBVal := 128;
end;

{ A separable 2D filter needs odd taps in both directions.  The chips step by a
  percentage, so the next value is not necessarily odd, and sepFilter2D rejects
  an even window - a human clicking the knob must not be able to break the page,
  so the value is kept legal here. }
function OddOrNext(const V, Lo, Hi: Integer): Integer;
begin
  Result := EnsureRange(V, Lo, Hi);
  if not Odd(Result) then
    begin
      if Result < Hi then
          Inc(Result)
      else
          Dec(Result);
    end;
end;

procedure TCV628Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'BOX') then
      FBox := OddOrNext(StrToIntDef(V, 5), 3, 11)
  else if SameText(Name, 'WIN') then
      FWin := OddOrNext(StrToIntDef(V, 9), 3, 25)
  else if SameText(Name, 'GKS') then
      FGks := OddOrNext(StrToIntDef(V, 31), 9, 45)
  else if SameText(Name, 'DELTA') then
      FDelta := EnsureRange(StrToIntDef(V, 40), 0, 120)
  else if SameText(Name, 'BVAL') then
      FBVal := EnsureRange(StrToIntDef(V, 128), 0, 255);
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

procedure BlitPlane(const Dst: TMRaster; const Src: TRasterPlane8;
  const X0, Y0, W, H: Integer);
var
  X, Y, SX, SY, V: Integer;
begin
  for Y := 0 to H - 1 do
    begin
      SY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          SX := X * Src.Width div W;
          V := Src.Pixel[SX, SY];
          Dst.Pixel[X0 + X, Y0 + Y] := RColor(V, V, V);
        end;
    end;
  Border(Dst, X0, Y0, W, H);
end;

function MeanOf(const Src: TRasterPlane8): Double;
var
  X, Y: Integer;
  Sum: Int64;
begin
  Sum := 0;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        Inc(Sum, Src.Pixel[X, Y]);
  if Src.Width * Src.Height = 0 then
      Result := 0
  else
      Result := Sum / (Src.Width * Src.Height);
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

function BoxKernel(const N: Integer): TCVTOOLFilter2DKernel;
var
  I: Integer;
  V: array of Double;
begin
  SetLength(V, N * N);
  for I := 0 to N * N - 1 do
      V[I] := 1.0 / (N * N);
  Result := CVTOOLMakeFilter2DKernel(N, N, V);
end;

{ Rotate the kernel by 180 degrees. Correlating with the rotated kernel is
  convolving with the original, which is what card 1 compares. }
function FlipKernel(const K: TCVTOOLFilter2DKernel): TCVTOOLFilter2DKernel;
var
  X, Y, I: Integer;
  V: array of Double;
begin
  SetLength(V, K.Width * K.Height);
  for Y := 0 to K.Height - 1 do
    for X := 0 to K.Width - 1 do
      begin
        I := (K.Height - 1 - Y) * K.Width + (K.Width - 1 - X);
        V[Y * K.Width + X] := K.Data[I];
      end;
  Result := CVTOOLMakeFilter2DKernel(K.Width, K.Height, V);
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
  Result := Different = 0;
end;

{ Per tap reference with a constant border: a tap outside the frame contributes
  BorderValue. Slow on purpose. Filter2DPlaneTo has a fast path for windows that
  fit inside the frame, and the only way to keep it honest is to compare it with
  a loop that has no fast path at all. }
function NaiveConstFilter(const Src: TRasterPlane8;
  const K: TCVTOOLFilter2DKernel; const BorderValue: Byte;
  const Delta: Double): TRasterPlane8;
var
  X, Y, KX, KY, SX, SY: Integer;
  Sum: Double;
  V: Int64;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Src.Width, Src.Height, 0);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        Sum := Delta;
        for KY := 0 to K.Height - 1 do
          begin
            SY := Y + KY - K.AnchorY;
            for KX := 0 to K.Width - 1 do
              begin
                SX := X + KX - K.AnchorX;
                if (SX >= 0) and (SX < Src.Width) and (SY >= 0) and
                  (SY < Src.Height) then
                    Sum := Sum + K.Data[KY * K.Width + KX] * Src.Pixel[SX, SY]
                else
                    Sum := Sum + K.Data[KY * K.Width + KX] * BorderValue;
              end;
          end;
        V := CVTOOLRoundHalfEven(Sum);
        if V < 0 then
            V := 0
        else if V > 255 then
            V := 255;
        Result.Pixel[X, Y] := Byte(V);
      end;
end;

{ A 2x2 box halving. The Gabor bank is the only card that is quadratic in the
  kernel size, and 31x31 over a 512 square is a second per orientation in scalar
  code. The card shows 104 pixel tiles, so a halved source is all the detail the
  panels can carry. }
function HalvePlane(const Src: TRasterPlane8): TRasterPlane8;
var
  X, Y, S: Integer;
  DW, DH: Integer;
begin
  DW := Src.Width div 2;
  DH := Src.Height div 2;
  Result := TRasterPlane8.Create;
  Result.SetSize(DW, DH, 0);
  for Y := 0 to DH - 1 do
    for X := 0 to DW - 1 do
      begin
        S := Src.Pixel[X * 2, Y * 2] + Src.Pixel[X * 2 + 1, Y * 2] +
          Src.Pixel[X * 2, Y * 2 + 1] + Src.Pixel[X * 2 + 1, Y * 2 + 1];
        Result.Pixel[X, Y] := S div 4;
      end;
end;

{ Local standard deviation from E[x] and E[x^2] over the same window. Five
  sigma saturates, so a deviation of 48 reaches white. }
function VarianceMap(const Src: TRasterPlane8; const KSize: Integer): TRasterPlane8;
var
  Mean: TRasterPlane8;
  Sq: TCVTOOLFloatMap;
  X, Y: Integer;
  V, M, E2: Double;
begin
  Mean := Filter2DPlane(Src, BoxKernel(KSize), bmReflect101);
  Sq := SqrBoxFilterPlane(Src, KSize);
  Result := TRasterPlane8.Create;
  Result.SetSize(Src.Width, Src.Height, 0);
  try
    for Y := 0 to Src.Height - 1 do
      for X := 0 to Src.Width - 1 do
        begin
          M := Mean.Pixel[X, Y];
          E2 := Sq.Value[X, Y];
          V := E2 - M * M;
          if V < 0 then
              V := 0;
          V := Sqrt(V) * 5.3;
          if V > 255 then
              V := 255;
          Result.Pixel[X, Y] := Byte(Round(V));
        end;
  finally
    Mean.Free;
    Sq.Free;
  end;
end;

procedure TCV628Page.Build;
var
  Lena: TMRaster;
  Plate: TMRaster;
  A, GaborSrc, Corr, Conv, Full, Sep, VarMap, Sharp0, Sharp40, E0, E1, C1, C2: TRasterPlane8;
  Crop, Ref, Fast: TRasterPlane8;
  Gab: array [0 .. 3] of TRasterPlane8;
  BoxVec: array of Double;
  G: TRasterPlane8;
  K, KFlip: TCVTOOLFilter2DKernel;
  Perf: TCvPerfLog;
  I, X, Y, MaxD, D1, EdgeMax: Integer;
  TSep, TFull: Double;
begin
  Perf := TCvPerfLog.Create;
  Perf.Start;

  Lena := CvLoadImage('cvtool_lena.png');
  try
    A := TRasterPlane8.Create;
    A.BuildFromRaster(Lena, gmAverage);

    { ---- card 1: correlation is not convolution ------------------------- }

    Perf.Start;
    K := CVTOOLMakeFilter2DKernel(3, 3, [-1, 0, 1, -2, 0, 2, -1, 0, 1]);
    Corr := Filter2DPlane(A, K, bmReflect101, 0, 128);
    KFlip := FlipKernel(K);
    Conv := Filter2DPlane(A, KFlip, bmReflect101, 0, 128);
    Perf.Stop('sobel-convention', 'kernel and its 180 twin');

    { Exactness check for the interior fast path: a 96 square crop filtered twice,
      once by the library and once by a loop with no fast path. Constant border,
      so the reference needs no border policy of its own. }
    Crop := CropPlane(A, 48, 96, 96, 96);
    Ref := NaiveConstFilter(Crop, K, 40, 128);
    Fast := Filter2DPlane(Crop, K, bmConstant, 40, 128);
    ComparePlanes(Fast, Ref, MaxD, D1);
    AddMetric('FILTER_REF_MAXDIFF', IntToStr(MaxD));
    Ref.Free;
    Fast.Free;
    Crop.Free;

    Plate := TMRaster.Create;
    Plate.SetSize(336, 172);
    BlankRaster(Plate);
    { A 1:1 crop: at 512 to 160 the sign of an edge is invisible, and the sign
      is the whole point of this card. }
    C1 := CropPlane(Corr, 180, 150, 340, 310);
    C2 := CropPlane(Conv, 180, 150, 340, 310);
    BlitPlane(Plate, C1, 4, 4, 160, 160);
    BlitPlane(Plate, C2, 172, 4, 160, 160);

    AddMetric('SOBEL_CORR_MEAN', CvFmtFloat(MeanOf(Corr), 2));
    AddMetric('SOBEL_CONV_MEAN', CvFmtFloat(MeanOf(Conv), 2));
    AddCard('The kernel is written as it is read',
      'Same kernel on the left, its 180 degree twin on the right: every edge ' +
      'changes sign.',
      'correlation', Plate, CvAccentCyan);

    { ---- card 2: the matrix product against the separable form ---------- }

    Perf.Start;
    Full := Filter2DPlane(A, BoxKernel(FBox), bmReflect101);
    Perf.Stop('box-full', '5x5 as a matrix');
    TFull := Perf.ByName('box-full').Milliseconds;

    Perf.Start;
    SetLength(BoxVec, FBox);
    for I := 0 to FBox - 1 do
        BoxVec[I] := 1 / FBox;
    Sep := SepFilter2DPlane(A, BoxVec, BoxVec, bmReflect101);
    Perf.Stop('box-sep', 'row then column');
    TSep := Perf.ByName('box-sep').Milliseconds;
    ComparePlanes(Full, Sep, MaxD, D1);

    Plate := TMRaster.Create;
    Plate.SetSize(336, 172);
    BlankRaster(Plate);
    BlitPlane(Plate, Full, 4, 4, 160, 160);
    BlitPlane(Plate, Sep, 172, 4, 160, 160);

    AddMetric('SEP_DIFF_PX', IntToStr(D1));
    AddMetric('SEP_FULL_MS', CvFmtFloat(TFull, 1));
    AddMetric('SEP_SEP_MS', CvFmtFloat(TSep, 1));
    AddCard('A box has rank one, so it separates',
      'Box as one matrix: ' + CvFmtFloat(TFull, 0) + ' ms; as row then column: ' +
      CvFmtFloat(TSep, 0) + ' ms; pixels differing: ' + IntToStr(D1) + '.',
      'diff ' + IntToStr(D1), Plate, CvAccentBlue);
    AddCardParam(CardCount - 1, 'BOX', IntToStr(FBox));

    { ---- card 3: local variance as a texture map ------------------------ }

    Perf.Start;
    VarMap := VarianceMap(A, FWin);
    Perf.Stop('variance', '9x9 window');

    Plate := TMRaster.Create;
    Plate.SetSize(336, 172);
    BlankRaster(Plate);
    BlitPlane(Plate, A, 4, 4, 160, 160);
    BlitPlane(Plate, VarMap, 172, 4, 160, 160);

    AddMetric('VAR_MEAN', CvFmtFloat(MeanOf(VarMap), 2));
    AddCard('Variance is where the detail is',
      'E[x^2] - E[x]^2 over ' + IntToStr(FWin) + 'x' + IntToStr(FWin) +
      ': skin stays dark, hair and feathers go bright.',
      'texture map', Plate, CvAccentGreen);
    AddCardParam(CardCount - 1, 'WIN', IntToStr(FWin));

    { ---- card 4: four Gabor orientations -------------------------------- }

    Perf.Start;
    GaborSrc := HalvePlane(A);
    for I := 0 to 3 do
      begin
        G := GaborFilterPlane(GaborSrc, FGks, FGks / 6.2, I * Pi / 4, 10.0, 0.5, 0);
        Gab[I] := ConvertScaleAbsPlane(G, 255, 0);
        G.Free;
      end;
    Perf.Stop('gabor', 'four angles');

    Plate := TMRaster.Create;
    Plate.SetSize(336, 336);
    BlankRaster(Plate);
    BlitPlane(Plate, Gab[0], 4, 4, 160, 160);
    BlitPlane(Plate, Gab[1], 172, 4, 160, 160);
    BlitPlane(Plate, Gab[2], 4, 172, 160, 160);
    BlitPlane(Plate, Gab[3], 172, 172, 160, 160);

    AddMetric('GABOR_KS', '31');
    AddMetric('GABOR_ANGLES', '0/45/90/135');
    AddCard('A Gabor bank splits direction',
      'One kernel per orientation: each answers edges across its own axis only.',
      '4 orientations', Plate, CvAccentViolet);
    AddCardParam(CardCount - 1, 'GKS', IntToStr(FGks));

    { ---- card 5: sharpen and the delta ---------------------------------- }

    Perf.Start;
    Sharp0 := Filter2DPlane(A,
      CVTOOLMakeFilter2DKernel(3, 3, [0, -1, 0, -1, 5, -1, 0, -1, 0]), bmReflect101);
    Sharp40 := Filter2DPlane(A,
      CVTOOLMakeFilter2DKernel(3, 3, [0, -1, 0, -1, 5, -1, 0, -1, 0]),
      bmReflect101, 0, FDelta);
    Perf.Stop('sharpen', 'delta 0 and 40');

    Plate := TMRaster.Create;
    Plate.SetSize(336, 172);
    BlankRaster(Plate);
    BlitPlane(Plate, Sharp0, 4, 4, 160, 160);
    BlitPlane(Plate, Sharp40, 172, 4, 160, 160);

    AddMetric('SHARP_MEAN_0', CvFmtFloat(MeanOf(Sharp0), 2));
    AddMetric('SHARP_MEAN_40', CvFmtFloat(MeanOf(Sharp40), 2));
    AddCard('Sharpening clips, delta does not',
      'Same 3x3 sharpen, delta 0 and ' + IntToStr(FDelta) +
      ': delta is added before saturation.',
      'delta 0 / ' + IntToStr(FDelta), Plate, CvAccentRose);
    AddCardParam(CardCount - 1, 'DELTA', IntToStr(FDelta));

    { ---- card 6: the border mode changes the frame ---------------------- }

    Perf.Start;
    E0 := Filter2DPlane(A, K, bmConstant, 0, FBVal);
    E1 := Filter2DPlane(A, K, bmReflect101, 0, FBVal);
    EdgeMax := 0;
    for Y := 0 to A.Height - 1 do
      for X := 0 to A.Width - 1 do
        if (X < 3) or (Y < 3) or (X >= A.Width - 3) or (Y >= A.Height - 3) then
          begin
            I := Abs(E0.Pixel[X, Y] - E1.Pixel[X, Y]);
            if I > EdgeMax then
                EdgeMax := I;
          end;
    Perf.Stop('border-mode', 'edge strip');

    Plate := TMRaster.Create;
    Plate.SetSize(336, 172);
    BlankRaster(Plate);
    BlitPlane(Plate, E0, 4, 4, 160, 160);
    BlitPlane(Plate, E1, 172, 4, 160, 160);

    AddMetric('EDGE_DIFF_MAX', IntToStr(EdgeMax));
    AddCard('A border mode is a pixel supply contract',
      'bmConstant invents a black exterior, bmReflect101 mirrors the edge.',
      'edge delta ' + IntToStr(EdgeMax), Plate, CvAccentLime);
    AddCardParam(CardCount - 1, 'BVAL', IntToStr(FBVal));

    { ---- notes --------------------------------------------------------- }

    AddMetric('GABOR_MS', CvFmtFloat(Perf.ByName('gabor').Milliseconds, 0));

    AddNote('Filter2D correlates. For convolution rotate the kernel 180 degrees; ' +
      'with symmetric kernels the two definitions are the same function.');
    AddNote('Separation is a property of the kernel, not a flag: any box separates, ' +
      'a sharpening kernel does not.');
    AddNote('Negative weights need a delta of about 128 to survive saturation, or ' +
      'every dark half of the response becomes zero.');

    C1.Free;
    C2.Free;
    E0.Free;
    E1.Free;
    Sharp0.Free;
    Sharp40.Free;
    for I := 0 to 3 do
        Gab[I].Free;
    VarMap.Free;
    Full.Free;
    Sep.Free;
    Corr.Free;
    Conv.Free;
    A.Free;
    GaborSrc.Free;
  finally
    Lena.Free;
  end;

  Perf.Stop('build', 'page');
  Perf.Free;
end;

function CreatePage: TCVPage;
begin
  Result := TCV628Page.Create;
end;

end.
