unit _630_CvTool_PhotoColorPage;

{ _630 - the newest helpers of units that already had a page: automatic
  threshold selection, Hough lines, gradient domain cloning, patch based
  denoising, the HLS space and sub pixel corner refinement.

  The common thread is that each of these removes a number a caller would
  otherwise have to pick, or a measurement the pixel grid cannot express:
  Otsu and Triangle find the level, Hough turns an edge map into geometry,
  seamless clone matches the gradient instead of the brightness, non local
  means averages patches instead of neighbours, and CornerSubPix replaces an
  integer corner by the saddle point behind it. }


{
  Ported from S:\CVTool_Demo\_630_CvTool_PhotoColor\CV630Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Canny,
  Z.MemoryRaster.CVTOOL.Corner,
  Z.MemoryRaster.CVTOOL.CornerExtra,
  Z.MemoryRaster.CVTOOL.HLS,
  Z.MemoryRaster.CVTOOL.Hough,
  Z.MemoryRaster.CVTOOL.Photo,
  Z.MemoryRaster.CVTOOL.Threshold,
  Z.MemoryRaster.CVTOOL.Warp,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV630Page = class(TCVPage)
  private
    { Adaptive block, Canny pair, Hough vote, segment bounds, NLM strength and
      the subpixel window. }
    FBlock: Integer;
    FAdaptC: Integer;
    FLo: Integer;
    FHi: Integer;
    FVote: Integer;
    FSegVote: Integer;
    FMinLen: Integer;
    FNlmH: Integer;
    FNlmSearch: Integer;
    FSubWin: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

constructor TCV630Page.Create;
begin
  inherited Create('_630_CvTool_PhotoColor', 'Otsu, Hough lines, seamless clone, HLS',
    'Automatic threshold levels, geometry read out of an edge map, gradient domain ' +
    'cloning, patch based denoising, the HLS space and corners refined to sub ' +
    'pixel positions.');
  FBlock := 31;
  FAdaptC := 8;
  FLo := 40;
  FHi := 110;
  FVote := 30;
  FSegVote := 40;
  FMinLen := 40;
  FNlmH := 50;
  FNlmSearch := 7;
  FSubWin := 5;
end;

procedure TCV630Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'BLOCK') then
    begin
      { AdaptiveThreshold needs an odd block of at least three.  The chip steps by
        a percentage, so the next value is not necessarily odd; snapping here is
        what keeps a click from raising instead of redrawing. }
      FBlock := EnsureRange(StrToIntDef(V, 31), 9, 61);
      if not Odd(FBlock) then
        begin
          if FBlock < 61 then
              Inc(FBlock)
          else
              Dec(FBlock);
        end;
    end
  else if SameText(Name, 'ADAPTC') then
      FAdaptC := EnsureRange(StrToIntDef(V, 8), -20, 40)
  else if SameText(Name, 'LO') then
      FLo := EnsureRange(StrToIntDef(V, 40), 5, 200)
  else if SameText(Name, 'HI') then
      FHi := EnsureRange(StrToIntDef(V, 110), 10, 255)
  else if SameText(Name, 'VOTE') then
      FVote := EnsureRange(StrToIntDef(V, 30), 5, 120)
  else if SameText(Name, 'SEGVOTE') then
      FSegVote := EnsureRange(StrToIntDef(V, 40), 5, 120)
  else if SameText(Name, 'MINLEN') then
      FMinLen := EnsureRange(StrToIntDef(V, 40), 5, 200)
  else if SameText(Name, 'NLMH') then
      FNlmH := EnsureRange(StrToIntDef(V, 50), 5, 200)
  else if SameText(Name, 'NLMSEARCH') then
      FNlmSearch := EnsureRange(StrToIntDef(V, 7), 3, 21)
  else if SameText(Name, 'SUBWIN') then
      FSubWin := EnsureRange(StrToIntDef(V, 5), 3, 15);
  if FHi <= FLo then
      FHi := Min(255, FLo + 10);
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

procedure BlitRaster(const Dst, Src: TMRaster; const X0, Y0, W, H: Integer);
var
  X, Y, SX, SY: Integer;
begin
  for Y := 0 to H - 1 do
    begin
      SY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          SX := X * Src.Width div W;
          Dst.Pixel[X0 + X, Y0 + Y] := Src.Pixel[SX, SY];
        end;
    end;
  Border(Dst, X0, Y0, W, H);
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

function ScalePlane(const Src: TRasterPlane8; const W, H: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
        Result.Pixel[X, Y] := Src.Pixel[X * Src.Width div W, Y * Src.Height div H];
end;

function ScaleRaster(const Src: TMRaster; const W, H: Integer): TMRaster;
var
  X, Y, SX, SY: Integer;
begin
  Result := TMRaster.Create;
  Result.SetSize(W, H);
  for Y := 0 to H - 1 do
    begin
      SY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          SX := X * Src.Width div W;
          Result.Pixel[X, Y] := Src.Pixel[SX, SY];
        end;
    end;
end;

{ Pulls one channel out of a raster. HLS stores H, L and S in the R, G and B
  slot of a TMRaster, so channel 0 is the hue in 0..HRange. }
function PlaneFromChannel(const Src: TMRaster; const Channel: Integer): TRasterPlane8;
var
  X, Y: Integer;
  CR, CG, CB: TGeoFloat;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Src.Width, Src.Height, 0);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        RasterColor2F(Src.Pixel[X, Y], CR, CG, CB);
        case Channel of
          0: Result.Pixel[X, Y] := Round(CR * 255);
          1: Result.Pixel[X, Y] := Round(CG * 255);
        else
          Result.Pixel[X, Y] := Round(CB * 255);
        end;
      end;
end;

{ Two flat populations with a hard valley between them, plus a little noise so
  the histogram has width. }
function BimodalPlane(const W, H: Integer): TRasterPlane8;
var
  X, Y, Seed: Integer;
  V: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  Seed := 77;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Seed := (Seed * 1103515245 + 12345) and $7FFFFFFF;
        V := (Seed shr 16) mod 21 - 10;
        if X < W div 2 then
            Result.Pixel[X, Y] := Max(0, Min(255, 60 + V))
        else
            Result.Pixel[X, Y] := Max(0, Min(255, 200 + V));
      end;
end;

function GradientRaster(const W, H: Integer): TMRaster;
var
  X, Y, V: Integer;
begin
  Result := TMRaster.Create;
  Result.SetSize(W, H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        V := Round(220 - 150 * X / (W - 1));
        Result.Pixel[X, Y] := RColor(V, V, V);
      end;
end;

function CountNonZero(const Src: TRasterPlane8): Int64;
var
  X, Y: Integer;
begin
  Result := 0;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        if Src.Pixel[X, Y] <> 0 then
            Inc(Result);
end;

{ A black and white checkerboard: the block boundaries are exact half pixel
  crossings, which is what a corner refiner is supposed to find. }
function CheckerPlane(const Size, Block: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Size, Size, 0);
  for Y := 0 to Size - 1 do
    for X := 0 to Size - 1 do
        if ((X div Block) + (Y div Block)) mod 2 = 0 then
            Result.Pixel[X, Y] := 240
        else
            Result.Pixel[X, Y] := 20;
end;

{ A disc mask, the shape Poisson cloning wants: the boundary is smooth, so the
  seam is governed by the gradient match rather than by a corner. }
function DiscMask(const W, H: Integer): TRasterPlane8;
var
  X, Y: Integer;
  CX, CY, R: Double;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  CX := W / 2;
  CY := H / 2;
  R := Min(W, H) / 2 - 2;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
        if Sqrt(Sqr(X - CX) + Sqr(Y - CY)) <= R then
            Result.Pixel[X, Y] := 255;
end;

{ Mean absolute difference between two rasters inside the mask: the number a
  seamless clone is supposed to reduce along its boundary. }
{ Mean absolute difference between two rasters inside the mask, sampled at the
  offset where the patch actually landed: the mask is patch sized, the frames are
  not. }
function SeamDiff(const A, B: TMRaster; const Mask: TRasterPlane8;
  const OX, OY: Integer): Double;
var
  X, Y, N: Integer;
  Sum: Double;
  R1, G1, B1, R2, G2, B2: TGeoFloat;
begin
  Sum := 0;
  N := 0;
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      { Only the two pixel rim of the mask: that is where a paste shows a
        step and a clone does not. }
      if (Mask.Pixel[X, Y] <> 0) and
        ((X = 0) or (Y = 0) or (X = Mask.Width - 1) or (Y = Mask.Height - 1)
         or (Mask.Pixel[X - 1, Y] = 0) or (Mask.Pixel[X + 1, Y] = 0)
         or (Mask.Pixel[X, Y - 1] = 0) or (Mask.Pixel[X, Y + 1] = 0)) then
        begin
          RasterColor2F(A.Pixel[OX + X, OY + Y], R1, G1, B1);
          RasterColor2F(B.Pixel[OX + X, OY + Y], R2, G2, B2);
          Sum := Sum + Abs(R1 - R2) + Abs(G1 - G2) + Abs(B1 - B2);
          Inc(N);
        end;
  Result := Sum / Max(1, 3 * N);
end;

{ Hue is an angle; a grey ramp would throw away the only thing it encodes.
  Luminance modulates the result so the structure of the frame survives the
  colour wheel. }
function HueColor(const H, HRange, Lum: Integer): TRColor;
var
  Seg: Integer;
  F, C, P, Q, T, R, G, B, V: Double;
begin
  Seg := (H * 6) div HRange;
  F := (H * 6 / HRange) - Seg;
  C := 1.0;
  P := 0;
  Q := 1 - F;
  T := F;
  case Seg mod 6 of
    0: begin R := C; G := T; B := P; end;
    1: begin R := Q; G := C; B := P; end;
    2: begin R := P; G := C; B := T; end;
    3: begin R := P; G := Q; B := C; end;
    4: begin R := T; G := P; B := C; end;
  else
    begin R := C; G := P; B := Q; end;
  end;
  V := 0.12 + 0.88 * (Lum / 255);
  Result := RColor(Round(R * V * 255), Round(G * V * 255), Round(B * V * 255));
end;

{ A normal form line written as pixels into a small panel. The pen is not
  used here on purpose: this card is only readable if the stroke lands on the
  pixel the accumulator voted for, so the line is rasterised in panel space and
  then copied in. Two rows of ink stand in for a 1.8 px stroke. }
procedure RasterizePolarLine(const P: TRasterPlane8; const Rho, Theta: Double);
var
  CX, CY, DX, DY, T: Double;
  U, V, U2, V2, K, TMax: Integer;
begin
  CX := Rho * Cos(Theta);
  CY := Rho * Sin(Theta);
  DX := -Sin(Theta);
  DY := Cos(Theta);
  TMax := 2 * (P.Width + P.Height);
  for K := -TMax to TMax do
    begin
      T := K;
      U := Round(CX + T * DX);
      V := Round(CY + T * DY);
      if (U >= 0) and (U < P.Width) and (V >= 0) and (V < P.Height) then
        begin
          P.Pixel[U, V] := 255;
          U2 := Round(CX + T * DX + Cos(Theta));
          V2 := Round(CY + T * DY + Sin(Theta));
          if (U2 >= 0) and (U2 < P.Width) and (V2 >= 0) and (V2 < P.Height) then
              P.Pixel[U2, V2] := 255;
        end;
    end;
end;

{ The only scene a Hough transform can be judged on: a handful of straight
  edges at known angles. A textured photograph produces peaks whose support is
  too short to be convincing, and the shape asset shares its baselines, so its
  peaks all collapse onto the same two rho values. }
procedure DrawLineScene(const R: TMRaster);
var
  Pen: TCvPen;
begin
  Pen := TCvPen.Create(R);
  try
    { A rotated quad: four thetas, four different rhos. }
    Pen.Line(70, 232, 142, 98, CvInk, 2.5);
    Pen.Line(142, 98, 292, 138, CvInk, 2.5);
    Pen.Line(292, 138, 222, 272, CvInk, 2.5);
    Pen.Line(222, 272, 70, 232, CvInk, 2.5);
    { An axis aligned box: theta 0 and theta 90, the two extremes. }
    Pen.Line(300, 40, 382, 40, CvInk, 2.5);
    Pen.Line(382, 40, 382, 118, CvInk, 2.5);
    Pen.Line(382, 118, 300, 118, CvInk, 2.5);
    Pen.Line(300, 118, 300, 40, CvInk, 2.5);
    { One diagonal, which no accumulator bin owns alone. }
    Pen.Line(36, 40, 108, 112, CvInk, 2.5);
    Pen.Finish;
  finally
    Pen.Free;
  end;
end;

procedure TCV630Page.Build;
const
  DOCW = 400;
  DOCH = 300;
  { One panel for a 4:3 frame: 160 wide, 120 tall, centred in the card body. }
  PW = 160;
  PH = 120;
  PY = 24;
  SC = PW / DOCW;
var
  Doc, DocSmall, Scene, ShapesBg, Lena, Hls, HPart, Noisy, NoisySmall, Den12, Den25: TMRaster;
  Base, Patch: TMRaster;
  ClonedN, ClonedM, ClonedBg: TMRaster;
  Mask: TRasterPlane8;
  A, OtsuP, TriP, AdapP, EdgeP, NoisyP, HPlane, Clean, Check, Bim, BimO, BimT, LPlane,
  Overlay: TRasterPlane8;
  BinT, BinE: TMorphologyBinaryzation;
  Lines, Merged: TCVTOOLLinePolarArray;
  Segs: TCVTOOLLineSegmentArray;
  Corners, Refined: TCVTOOLCornerArray;
  Pen: TCvPen;
  Perf: TCvPerfLog;
  Lime: TRColor;
  I, K, X, Y, N, C2, Hit, InkP, U2, V2, KX, KY, OtsuVal, TriVal, BimOVal, BimTVal: Integer;
  Keep, Found: Boolean;
  OX, OY, SX, SY, Sum, MaxLen, Std0, Std1, Std2, Temp, Tmp, Rho, Th: Double;
begin
  Perf := TCvPerfLog.Create;
  Perf.Start;

  Doc := CvLoadImage('cvtool_shapes.png');
  Lena := CvLoadImage('cvtool_lena.png');
  ShapesBg := CvLoadImage('cvtool_shapes.png');
  Noisy := CvLoadImage('cvtool_noisy.png');
  BinT := nil;
  BinE := nil;
  ClonedN := nil;
  ClonedM := nil;
  ClonedBg := nil;
  NoisySmall := nil;
  Den12 := nil;
  Den25 := nil;
  try
    A := TRasterPlane8.Create;
    A.BuildFromRaster(Lena, gmAverage);

    { ---- card 1: automatic threshold levels ----------------------------- }

    Perf.Start;
    OtsuP := ThresholdAutoPlane(A, OtsuVal, atOtsu);
    TriP := ThresholdAutoPlane(A, TriVal, atTriangle);
    BinT := AdaptiveThresholdRaster(Lena, amGaussianC, FBlock, FAdaptC);
    AdapP := TRasterPlane8.Create;
    AdapP.BuildFromBinaryzation(BinT);
    Perf.Stop('threshold', 'otsu / triangle / adaptive');

    AddMetric('OTSU_LEVEL', IntToStr(OtsuVal));
    AddMetric('TRIANGLE_LEVEL', IntToStr(TriVal));
    { A synthetic bimodal frame is the check the two automatic methods owe
      the caller: on a distribution with one obvious valley both must agree. }
    Bim := BimodalPlane(256, 256);
    BimO := ThresholdAutoPlane(Bim, BimOVal, atOtsu);
    BimT := ThresholdAutoPlane(Bim, BimTVal, atTriangle);
    AddMetric('BIMODAL_OTSU', IntToStr(BimOVal));
    AddMetric('BIMODAL_TRIANGLE', IntToStr(BimTVal));
    AddMetric('OTSU_WHITE_PCT',
      CvFmtFloat(CountNonZero(OtsuP) * 100 / (A.Width * A.Height), 1));
    AddMetric('ADAPT_WHITE_PCT',
      CvFmtFloat(CountNonZero(AdapP) * 100 / (A.Width * A.Height), 1));

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BlankRaster(Patch);
    BlitPlane(Patch, OtsuP, 4, 4, 160, 160);
    BlitPlane(Patch, AdapP, 172, 4, 160, 160);
    AddCard('A level found, not given',
      'Otsu picks ' + IntToStr(OtsuVal) + ', triangle ' + IntToStr(TriVal) +
      '; the right side adapts per ' + IntToStr(FBlock) + ' px block.',
      'otsu ' + IntToStr(OtsuVal), Patch, CvAccentCyan);
    AddCardParam(CardCount - 1, 'BLOCK', IntToStr(FBlock));
    AddCardParam(CardCount - 1, 'ADAPTC', IntToStr(FAdaptC));

    { ---- card 2: standard Hough lines ----------------------------------- }

    DocSmall := ScaleRaster(Doc, DOCW, DOCH);
    Scene := TMRaster.Create;
    Scene.SetSize(DOCW, DOCH);
    BlankRaster(Scene);
    DrawLineScene(Scene);
    Perf.Start;
    BinE := CannyEdgeRaster(Scene, FLo, FHi, 3, True, gmAverage);
    EdgeP := TRasterPlane8.Create;
    EdgeP.BuildFromBinaryzation(BinE);
    Lines := HoughLinesPlane(EdgeP, 1.0, Pi / 180, FVote, 24, -Pi / 2, Pi / 2);
    Perf.Stop('hough', IntToStr(Length(Lines)) + ' lines');

    { The accumulator returns a peak for every bin an edge passes through, so one
      straight edge arrives as three neighbours that differ by a pixel in rho.
      Merge them before drawing, or the picture shows one edge as a fan.

      The normal form is also two faced: theta -90 with rho -y and theta +90 with
      rho +y are the same line, and the search range hands back both for every
      horizontal edge. Folding theta into 0..pi first is what makes the merge
      actually collect them; without it every horizontal edge counts twice. }
    SetLength(Merged, 0);
    for I := 0 to High(Lines) do
      begin
        Rho := Lines[I].Rho;
        Th := Lines[I].Theta;
        if Th < 0 then
          begin
            Th := Th + Pi;
            Rho := -Rho;
          end;
        Keep := True;
        for K := 0 to High(Merged) do
          if (Abs(Th - Merged[K].Theta) < 2 * Pi / 180) and
            (Abs(Rho - Merged[K].Rho) < 4) then
              Keep := False;
        if Keep then
          begin
            SetLength(Merged, Length(Merged) + 1);
            Merged[High(Merged)].Rho := Rho;
            Merged[High(Merged)].Theta := Th;
            Merged[High(Merged)].Accumulator := Lines[I].Accumulator;
          end;
      end;

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BlankRaster(Patch);
    { The edge map and the vote result share one panel size, so the lines are
      drawn in panel coordinates with the rho scaled by the same factor. The
      panel keeps the source aspect: a square blit of a 4:3 frame shifts every
      horizontal line off its edge in the overlay. }
    BlitRaster(Patch, Scene, 4, PY, PW, PH);
    Border(Patch, 172, PY, PW, PH);

    { The overlay is built in the same panel space the edge map lives in, so a
      line the accumulator actually found has to land on the edge pixels it was
      fitted to. The edges are painted last, on top of the ink, otherwise the
      covering stroke hides the very pixels the card is arguing about. }
    Overlay := TRasterPlane8.Create;
    Overlay.SetSize(PW, PH, 0);
    for I := 0 to High(Merged) do
        RasterizePolarLine(Overlay, Merged[I].Rho * SC, Merged[I].Theta);
    Lime := RColor(184, 206, 69);
    for Y := 0 to PH - 1 do
      for X := 0 to PW - 1 do
        if Overlay.Pixel[X, Y] <> 0 then
            Patch.Pixel[172 + X, PY + Y] := Lime;
    for Y := 0 to EdgeP.Height - 1 do
      for X := 0 to EdgeP.Width - 1 do
        if EdgeP.Pixel[X, Y] <> 0 then
            Patch.Pixel[172 + Round(X * SC), PY + Round(Y * SC)] := RColor(235, 235, 235);

    { Every edge pixel mapped into panel space must find ink within one pixel;
      anything the merge dropped shows up as a miss here. }
    Hit := 0;
    N := 0;
    for Y := 0 to EdgeP.Height - 1 do
      for X := 0 to EdgeP.Width - 1 do
        if EdgeP.Pixel[X, Y] <> 0 then
          begin
            Inc(N);
            U2 := Round(X * SC);
            V2 := Round(Y * SC);
            Found := False;
            for KY := -1 to 1 do
              for KX := -1 to 1 do
                if (U2 + KX >= 0) and (U2 + KX < PW) and (V2 + KY >= 0) and
                  (V2 + KY < PH) then
                  if Overlay.Pixel[U2 + KX, V2 + KY] <> 0 then
                      Found := True;
            if Found then
                Inc(Hit);
          end;
    if N > 0 then InkP := Round(Hit * 100 / N);
    AddMetric('HOUGH_INK_HIT_PCT', CvFmtFloat(Hit * 100 / Max(N, 1), 1));
    Overlay.Free;

    { How much of the edge map the merged lines explain: the share of edge
      pixels that lie within 1.5 px of one of them. A merge that dropped a real
      edge would show up here as a loss. }
    Sum := 0;
    N := 0;
    Hit := 0;
    for Y := 0 to EdgeP.Height - 1 do
      for X := 0 to EdgeP.Width - 1 do
        if EdgeP.Pixel[X, Y] <> 0 then
          begin
            Temp := 1E9;
            for I := 0 to High(Merged) do
              begin
                Tmp := Abs(X * Cos(Merged[I].Theta) + Y * Sin(Merged[I].Theta) -
                  Merged[I].Rho);
                if Tmp < Temp then
                    Temp := Tmp;
              end;
            if Temp <= 1.5 then
                Inc(Hit);
            Inc(N);
          end;
    if N > 0 then
        AddMetric('HOUGH_COVER_PCT', CvFmtFloat(Hit * 100 / N, 1))
    else
        AddMetric('HOUGH_COVER_PCT', '0');

    if Length(Lines) > 0 then
        AddMetric('HOUGH_TOP_SUPPORT', IntToStr(Lines[High(Lines)].Accumulator))
    else
        AddMetric('HOUGH_TOP_SUPPORT', '0');
    AddMetric('HOUGH_LINES', IntToStr(Length(Lines)));
    AddMetric('HOUGH_MERGED', IntToStr(Length(Merged)));
    AddCard('Every edge votes for a line it could belong to',
      IntToStr(Length(Lines)) + ' bins merge to ' + IntToStr(Length(Merged)) +
      ' edges; ' + CvFmtFloat(Hit * 100 / Max(N, 1), 0) +
      '% lie within 1.5 px, and ' + IntToStr(InkP) + '% carry ink.',
      'edges ' + IntToStr(Length(Merged)), Patch, CvAccentLime);
    AddCardParam(CardCount - 1, 'LO', IntToStr(FLo));
    AddCardParam(CardCount - 1, 'HI', IntToStr(FHi));
    AddCardParam(CardCount - 1, 'VOTE', IntToStr(FVote));

    { ---- card 3: probabilistic segments --------------------------------- }

    Perf.Start;
    Segs := HoughLinesPPlane(EdgeP, 1.0, Pi / 180, FSegVote, FMinLen, 5, 16);
    Perf.Stop('hough-p', IntToStr(Length(Segs)) + ' segments');

    MaxLen := 0;
    for I := 0 to High(Segs) do
      begin
        OX := Sqrt(Sqr(Segs[I].X2 - Segs[I].X1) + Sqr(Segs[I].Y2 - Segs[I].Y1));
        if OX > MaxLen then
            MaxLen := OX;
      end;

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BlankRaster(Patch);
    BlitRaster(Patch, Scene, 4, PY, PW, PH);
    BlitRaster(Patch, Scene, 172, PY, PW, PH);
    Pen := TCvPen.Create(Patch);
    try
      { A segment may end a pixel or two outside the frame; clamp before
        scaling, a pen coordinate past the raster edge is an out of bounds
        write, not a clipped draw. }
      for I := 0 to High(Segs) do
        begin
          X := Max(0, Min(DOCW - 1, Segs[I].X1));
          Y := Max(0, Min(DOCH - 1, Segs[I].Y1));
          N := Max(0, Min(DOCW - 1, Segs[I].X2));
          C2 := Max(0, Min(DOCH - 1, Segs[I].Y2));
          Pen.Line(172 + X * SC, PY + Y * SC,
            172 + N * SC, PY + C2 * SC, CvAccentRose, 2);
        end;
      Pen.Finish;
    finally
      Pen.Free;
    end;

    AddMetric('SEG_COUNT', IntToStr(Length(Segs)));
    AddMetric('SEG_LONGEST', CvFmtFloat(MaxLen, 1));
    { Title budget is about 40 characters at 16 pt; anything longer is
      ellipsised by the layout, so the claim is short and the detail is in the
      body text. }
    AddCard('Probabilistic Hough returns ends, not normals',
      IntToStr(Length(Segs)) + ' segments, longest ' + CvFmtFloat(MaxLen, 0) +
      ' px, each already a drawable line.',
      'segments ' + IntToStr(Length(Segs)), Patch, CvAccentRose);
    AddCardParam(CardCount - 1, 'SEGVOTE', IntToStr(FSegVote));
    AddCardParam(CardCount - 1, 'MINLEN', IntToStr(FMinLen));

    { ---- card 4: seamless clone ----------------------------------------- }

    Perf.Start;
    { A horizontal ramp is the clearest background a clone can meet: a paste
      leaves its own tone at the rim, the normal clone keeps the patch and only
      makes the gradient continuous, and the monochrome clone takes both. }
    Base := GradientRaster(400, 300);
    Patch := ScaleRaster(Lena, 180, 180);
    Mask := DiscMask(180, 180);
    ClonedN := SeamlessCloneRaster(Patch, Base, Mask, 200, 150, scmNormal);
    ClonedM := SeamlessCloneRaster(Patch, Base, Mask, 200, 150, scmMonochrome);
    Perf.Stop('seamless', 'two modes');

    ClonedBg := Base.Clone;
    for Y := 0 to 179 do
      for X := 0 to 179 do
        if Mask.Pixel[X, Y] <> 0 then
            ClonedBg.Pixel[110 + X, 60 + Y] := Patch.Pixel[X, Y];

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BlankRaster(Patch);
    BlitRaster(Patch, ClonedBg, 4, 4, 104, 104);
    BlitRaster(Patch, ClonedN, 116, 4, 104, 104);
    BlitRaster(Patch, ClonedM, 228, 4, 104, 104);
    AddMetric('SEAM_PASTE_DIFF',
      CvFmtFloat(SeamDiff(ClonedBg, Base, Mask, 110, 60) * 255, 1));
    AddMetric('SEAM_NORMAL_DIFF',
      CvFmtFloat(SeamDiff(ClonedN, Base, Mask, 110, 60) * 255, 1));
    AddMetric('SEAM_MONO_DIFF',
      CvFmtFloat(SeamDiff(ClonedM, Base, Mask, 110, 60) * 255, 1));
    AddCard('Gradient continuity, not colour',
      'Paste ' + CvFmtFloat(SeamDiff(ClonedBg, Base, Mask, 110, 60) * 255, 0) +
      ', normal keeps the patch tone, monochrome ' +
      CvFmtFloat(SeamDiff(ClonedM, Base, Mask, 110, 60) * 255, 0) + ' at the rim.',
      'paste / normal / mono', Patch, CvAccentViolet);

    { ---- card 5: non local means ---------------------------------------- }

    NoisySmall := ScaleRaster(Noisy, 256, 256);
    NoisyP := TRasterPlane8.Create;
    NoisyP.BuildFromRaster(NoisySmall, gmAverage);
    Perf.Start;
    { H is compared against the patch sum of squares, so it has to be of the
      noise deviation's order: 12 barely moved a frame whose spread is 50. }
    Den12 := FastNlMeansDenoisingRaster(NoisySmall, FNlmH, 3, FNlmSearch);
    Den25 := FastNlMeansDenoisingRaster(NoisySmall, FNlmH * 1.9, 3, FNlmSearch);
    Perf.Stop('nlmeans', 'H 50 and 95');

    Clean := TRasterPlane8.Create;
    Clean.BuildFromRaster(Den12, gmAverage);

    { Noise is a high frequency term, so the spread around the mid grey says
      nothing useful about it; the mean absolute neighbour difference does. }
    Std0 := 0; Std1 := 0;
    for Y := 0 to NoisyP.Height - 1 do
      for X := 0 to NoisyP.Width - 2 do
        begin
          Std0 := Std0 + Abs(NoisyP.Pixel[X + 1, Y] - NoisyP.Pixel[X, Y]);
          Std1 := Std1 + Abs(Clean.Pixel[X + 1, Y] - Clean.Pixel[X, Y]);
        end;
    Std0 := Std0 / (NoisyP.Height * (NoisyP.Width - 1));
    Std1 := Std1 / (Clean.Height * (Clean.Width - 1));

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BlankRaster(Patch);
    BlitRaster(Patch, NoisySmall, 4, 4, 104, 104);
    BlitRaster(Patch, Den12, 116, 4, 104, 104);
    BlitRaster(Patch, Den25, 228, 4, 104, 104);
    AddMetric('NLM_HF_NOISY', CvFmtFloat(Std0, 2));
    AddMetric('NLM_HF_H12', CvFmtFloat(Std1, 2));
    AddCard('Patches vote, not neighbours',
      'H ' + CvFmtFloat(FNlmH, 0) + ' then ' + CvFmtFloat(FNlmH * 1.9, 0) +
      ', 3 px templates: neighbour difference ' + CvFmtFloat(Std0, 1) +
      ' drops to ' + CvFmtFloat(Std1, 1) + ' and the edges stay.',
      'diff ' + CvFmtFloat(Std0, 1) + ' to ' + CvFmtFloat(Std1, 1),
      Patch, CvAccentGreen);
    AddCardParam(CardCount - 1, 'NLMH', CvFmtFloat(FNlmH, 0));
    AddCardParam(CardCount - 1, 'NLMSEARCH', IntToStr(FNlmSearch));

    { ---- card 6: HLS and sub pixel corners ------------------------------ }

    Perf.Start;
    Hls := RasterToHLS(ScaleRaster(Lena, 256, 256), 180);
    HPart := ScaleRaster(Hls, 256, 256);
    HPlane := PlaneFromChannel(HPart, 0);
    LPlane := PlaneFromChannel(HPart, 1);
    Perf.Stop('hls', 'H range 180');

    { A checkerboard is the only honest test of sub pixel refinement: the
      corners are exactly at the block boundaries, so any movement is the
      solver's own, not the detector's. }
    Check := CheckerPlane(256, 32);
    SetLength(Corners, 4);
    Corners[0].X := 64;  Corners[0].Y := 64;
    Corners[1].X := 128; Corners[1].Y := 64;
    Corners[2].X := 64;  Corners[2].Y := 128;
    Corners[3].X := 160; Corners[3].Y := 160;
    Refined := CornerSubPixPlane(Check, Corners, FSubWin, 0,
      CVTOOLTermCriteria(30, 0.005));

    MaxLen := 0;
    Sum := 0;
    N := 0;
    for I := 0 to High(Corners) do
      begin
        OX := Sqrt(Sqr(Refined[I].X - Corners[I].X) + Sqr(Refined[I].Y - Corners[I].Y));
        Sum := Sum + OX;
        if OX > MaxLen then
            MaxLen := OX;
        Inc(N);
      end;

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BlankRaster(Patch);
    for Y := 0 to 159 do
      for X := 0 to 159 do
          Patch.Pixel[4 + X, 4 + Y] :=
            HueColor(HPlane.Pixel[X * 256 div 160, Y * 256 div 160], 180,
              LPlane.Pixel[X * 256 div 160, Y * 256 div 160]);
    Border(Patch, 4, 4, 160, 160);
    BlitPlane(Patch, Check, 172, 4, 160, 160);

    Pen := TCvPen.Create(Patch);
    try
      for I := 0 to High(Corners) do
        begin
          Pen.Cross(172 + Corners[I].X * 160 / 256, 4 + Corners[I].Y * 160 / 256,
            7, CvAccentCyan, 2);
          Pen.Disc(172 + Refined[I].X * 160 / 256, 4 + Refined[I].Y * 160 / 256,
            3, CvAccentRose);
        end;
      Pen.Finish;
    finally
      Pen.Free;
    end;

    AddMetric('SUBPIX_MEAN_SHIFT', CvFmtFloat(Sum / Max(1, N), 3));
    AddMetric('SUBPIX_MAX_SHIFT', CvFmtFloat(MaxLen, 3));
    AddCard('Hue is an angle, a corner is a saddle',
      'HLS puts hue in 180 levels; on a checkerboard the solver moves ' + IntToStr(N) +
      ' known corners by ' + CvFmtFloat(Sum / Max(1, N), 2) + ' px.',
      'corner shift ' + CvFmtFloat(Sum / Max(1, N), 2), Patch, CvAccentBlue);
    AddCardParam(CardCount - 1, 'SUBWIN', IntToStr(FSubWin));

    { ---- notes ---------------------------------------------------------- }

    AddNote('Otsu maximises between class variance, so a lighting gradient cuts ' +
      'the shadow in half; the adaptive pass divides by a local mean and survives it.');
    AddNote('A Hough peak is a vote count, not a measurement: one drawn edge lands ' +
      'in three neighbouring bins, so the merge is the step that turns votes into lines.');
    AddNote('Seamless clone solves a Poisson equation inside the mask, so the result ' +
      'agrees with the background at the boundary and with the patch inside.');

    OtsuP.Free;
    TriP.Free;
    AdapP.Free;
    EdgeP.Free;
    NoisyP.Free;
    Clean.Free;
    HPlane.Free;
    LPlane.Free;
    Check.Free;
    Bim.Free;
    BimO.Free;
    BimT.Free;
    Hls.Free;
    HPart.Free;
    Mask.Free;
    DocSmall.Free;
    Base.Free;
    A.Free;
  finally
    if BinT <> nil then BinT.Free;
    if BinE <> nil then BinE.Free;
    if ClonedN <> nil then ClonedN.Free;
    if ClonedM <> nil then ClonedM.Free;
    if ClonedBg <> nil then ClonedBg.Free;
    if NoisySmall <> nil then NoisySmall.Free;
    if Den12 <> nil then Den12.Free;
    if Den25 <> nil then Den25.Free;
    Doc.Free;
    Lena.Free;
    ShapesBg.Free;
    Noisy.Free;
  end;

  Perf.Stop('build', 'page');
  Perf.Free;
end;

function CreatePage: TCVPage;
begin
  Result := TCV630Page.Create;
end;

end.
