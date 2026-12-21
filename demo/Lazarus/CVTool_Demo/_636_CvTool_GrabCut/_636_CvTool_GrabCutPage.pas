unit _636_CvTool_GrabCutPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  GrabCut is an iterative graph cut: the rectangle only seeds the GMMs, and
  every later iteration relabels from the previous cut. This page pins the
  convergence by counting foreground pixels after 1, 3 and 6 iterations, then
  checks the result against an ellipse the page drew itself, so both the
  numbers and the picture have a known answer. }


{
  Ported from S:\CVTool_Demo\_636_CvTool_GrabCut\CV636Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.GrabCut;

type
  TCV636Page = class(TCVPage)
  private
    FIters: Integer;
    FMargin: Integer;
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
  G636Iters: Integer;
  G636Margin: Integer;

const
  SceneW = 256;
  SceneH = 256;
  { The object the page draws and then asks GrabCut to find. }
  EllipseX = 128;
  EllipseY = 128;
  EllipseRX = 62;
  EllipseRY = 46;

type
  { The scene and its ground truth, so every card can score the same mask. }
  TScene = record
    Raster: TMRaster;
    Truth: TRasterPlane8;
  end;

constructor TCV636Page.Create;
begin
  inherited Create('_636_CvTool_GrabCut',
    'GrabCut convergence',
    'The rectangle seeds, the iterations cut. Card one scores foreground pixels ' +
    'per iteration against a drawn ellipse; card five is the label census.');
  FIters := 6;
  FMargin := 68;
  G636Iters := 6;
  G636Margin := 68;
end;

{ ---- helpers ------------------------------------------------------------ }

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

procedure PutRect(const Dst: TMRaster; X1, Y1, X2, Y2: Integer; const Color: TRColor);
var
  X, Y, Tmp: Integer;
begin
  if X2 < X1 then
    begin Tmp := X1; X1 := X2; X2 := Tmp; end;
  if Y2 < Y1 then
    begin Tmp := Y1; Y1 := Y2; Y2 := Tmp; end;
  for Y := Y1 to Y2 do
    for X := X1 to X2 do
      if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
          Dst.Pixel[X, Y] := Color;
end;

procedure BlitScale(const Dst: TMRaster; const Src: TRasterPlane8;
  const X0, Y0, W, H: Integer);
var
  X, Y, SX, SY, V: Integer;
begin
  if (Src.Width <= 0) or (Src.Height <= 0) then
      Exit;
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

procedure BlitRasterScale(const Dst: TMRaster; const Src: TMRaster;
  const X0, Y0, W, H: Integer);
var
  X, Y, SX, SY: Integer;
begin
  if (Src.Width <= 0) or (Src.Height <= 0) then
      Exit;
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

procedure PutLine(const Dst: TMRaster; X1, Y1, X2, Y2: Integer; const Color: TRColor);
var
  DX, DY, SX, SY, E, E2, X, Y: Integer;
begin
  DX := Abs(X2 - X1);
  DY := Abs(Y2 - Y1);
  if X1 < X2 then SX := 1 else SX := -1;
  if Y1 < Y2 then SY := 1 else SY := -1;
  E := DX - DY;
  X := X1;
  Y := Y1;
  while True do
    begin
      if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
          Dst.Pixel[X, Y] := Color;
      if (X = X2) and (Y = Y2) then
          Break;
      E2 := 2 * E;
      if E2 > -DY then
        begin
          Dec(E, DY);
          Inc(X, SX);
        end;
      if E2 < DX then
        begin
          Inc(E, DX);
          Inc(Y, SY);
        end;
    end;
end;

{ Vertical bars with the value printed above each bar. }
procedure BarPlot(const Dst: TMRaster; const Values: array of Double;
  const Names: array of string; const Cols: array of TRColor;
  const Base, Height, FirstX, StepX, BarW: Integer);
var
  I, HH, X, N: Integer;
  MaxV: Double;
begin
  N := Length(Values);
  MaxV := 0;
  for I := 0 to N - 1 do
    if Values[I] > MaxV then
        MaxV := Values[I];
  if MaxV <= 0 then
      MaxV := 1;
  PutLine(Dst, FirstX - 6, Base + 1, FirstX + (N - 1) * StepX + BarW + 6, Base + 1, CvGrid);
  for I := 0 to N - 1 do
    begin
      HH := Round(Values[I] * (Height - 1) / MaxV);
      if HH < 1 then
          HH := 1;
      X := FirstX + I * StepX;
      PutRect(Dst, X, Base - HH, X + BarW, Base, Cols[I]);
      { The value goes under the name, not on top of the bar: a short bar puts
        the number straight into the caption otherwise. }
      Dst.DrawText(Names[I], X, Base + 7, 9, CvMuted);
      Dst.DrawText(CvFmtFloat(Values[I], 2), X, Base + 19, 9, CvDim);
    end;
end;

{ Extracted foreground over a checkerboard, so the alpha edge is visible. }
procedure ComposeChecker(const Dst: TMRaster; const Src: TMRaster;
  const X0, Y0, W, H: Integer);
var
  X, Y, SX, SY, C, A: Integer;
begin
  if (Src.Width <= 0) or (Src.Height <= 0) then
      Exit;
  for Y := 0 to H - 1 do
    begin
      SY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          SX := X * Src.Width div W;
          C := 40;
          if (((X div 8) + (Y div 8)) mod 2) = 0 then
              C := 58;
          A := Src.PixelAlpha[SX, SY];
          Dst.Pixel[X0 + X, Y0 + Y] := RColor(
            (TRColorEntry(Src.Pixel[SX, SY]).R * A + C * (255 - A)) div 255,
            (TRColorEntry(Src.Pixel[SX, SY]).G * A + C * (255 - A)) div 255,
            (TRColorEntry(Src.Pixel[SX, SY]).B * A + C * (255 - A)) div 255);
        end;
    end;
  Border(Dst, X0, Y0, W, H);
end;

procedure MaskFill(const Mask: TCVTOOLLabelMap; const X1, Y1, X2, Y2, Value: Integer);
var
  X, Y: Integer;
begin
  for Y := Y1 to Y2 do
    for X := X1 to X2 do
      if (X >= 0) and (X < Mask.Width) and (Y >= 0) and (Y < Mask.Height) then
          Mask[X, Y] := Value;
end;

procedure MaskDisc(const Mask: TCVTOOLLabelMap; const CX, CY, R, Value: Integer);
var
  X, Y: Integer;
begin
  for Y := CY - R to CY + R do
    for X := CX - R to CX + R do
      if (Sqr(X - CX) + Sqr(Y - CY) <= Sqr(R)) and (X >= 0) and (X < Mask.Width) and
        (Y >= 0) and (Y < Mask.Height) then
          Mask[X, Y] := Value;
end;

{ Deterministic scene: a noisy blue grey background and one orange ellipse.
  Both are noisy on purpose, so the GMMs have something to learn. }
procedure BuildScene(out S: TScene);
var
  X, Y, Rnd, V, N, C: Integer;
  DX, DY, T, Alpha: Double;
begin
  S.Raster := TMRaster.Create;
  S.Truth := TRasterPlane8.Create;
  S.Raster.SetSize(SceneW, SceneH, RColor(0, 0, 0));
  S.Truth.SetSize(SceneW, SceneH, 0);
  Rnd := 987654;
  { Differential probing (probe636) picked this scene: the ellipse sits only
    about 25 levels above the background and its edge is blended over three
    pixels, so the first graph cut under-cuts and later iterations recover the
    edge. A high contrast ellipse converged at iteration one with the count
    frozen at the true area, which makes the page teach nothing. }
  for Y := 0 to SceneH - 1 do
    for X := 0 to SceneW - 1 do
      begin
        Rnd := (Rnd * 1103515245 + 12345) and $7FFFFFFF;
        N := ((Rnd shr 14) mod 41 - 20) * 3;
        DX := (X - EllipseX) / EllipseRX;
        DY := (Y - EllipseY) / EllipseRY;
        T := (X - (EllipseX - EllipseRX)) / (2 * EllipseRX);
        Alpha := EnsureRange(0.5 - (DX * DX + DY * DY - 1.0) * 8, 0, 1);
        V := N div 2;
        C := Round(84 + 30 * T);
        S.Raster.Pixel[X, Y] := RColor(
          Min(255, Max(0, Round(C * Alpha + (60 + V) * (1 - Alpha)))),
          Min(255, Max(0, Round((C + 8) * Alpha + (78 + V) * (1 - Alpha)))),
          Min(255, Max(0, Round((C + 26) * Alpha + (106 + V) * (1 - Alpha)))));
        if DX * DX + DY * DY <= 1.0 then
            S.Truth.Pixel[X, Y] := 255
        else
            S.Truth.Pixel[X, Y] := 0;
      end;
end;

procedure FreeScene(var S: TScene);
begin
  if S.Truth <> nil then S.Truth.Free;
  if S.Raster <> nil then S.Raster.Free;
  S.Truth := nil;
  S.Raster := nil;
end;

{ Foreground is GC_FGD plus GC_PR_FGD, the same rule the extractor uses by
  default. }
function CountForeground(const Mask: TCVTOOLLabelMap): Int64;
var
  X, Y: Integer;
begin
  Result := 0;
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      if (Mask[X, Y] = CVTOOL_GC_FGD) or (Mask[X, Y] = CVTOOL_GC_PR_FGD) then
          Inc(Result);
end;

{ FGD only: the part the graph cut is certain about. }
function CountDefinite(const Mask: TCVTOOLLabelMap): Int64;
var
  X, Y: Integer;
begin
  Result := 0;
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      if Mask[X, Y] = CVTOOL_GC_FGD then
          Inc(Result);
end;

function MaskToPlane(const Mask: TCVTOOLLabelMap): TRasterPlane8;
var
  X, Y, V: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Mask.Width, Mask.Height, 0);
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      begin
        V := Mask[X, Y];
        if V = CVTOOL_GC_FGD then
            Result.Pixel[X, Y] := 255
        else if V = CVTOOL_GC_PR_FGD then
            Result.Pixel[X, Y] := 150
        else if V = CVTOOL_GC_PR_BGD then
            Result.Pixel[X, Y] := 60
        else
            Result.Pixel[X, Y] := 0;
      end;
end;

{ Intersection over union against the ellipse that was drawn. }
function IoUAgainst(const Mask: TCVTOOLLabelMap; const Truth: TRasterPlane8): Double;
var
  X, Y: Integer;
  Hit, Miss, Extra: Int64;
begin
  Hit := 0; Miss := 0; Extra := 0;
  for Y := 0 to Truth.Height - 1 do
    for X := 0 to Truth.Width - 1 do
      begin
        if (Mask[X, Y] = CVTOOL_GC_FGD) or (Mask[X, Y] = CVTOOL_GC_PR_FGD) then
          begin
            if Truth.Pixel[X, Y] = 255 then
                Inc(Hit)
            else
                Inc(Extra);
          end
        else if Truth.Pixel[X, Y] = 255 then
            Inc(Miss);
      end;
  if (Hit + Miss + Extra) > 0 then
      Result := Hit / (Hit + Miss + Extra)
  else
      Result := 0;
end;

{ ---- card 1: iterations ------------------------------------------------ }

procedure TCV636Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'ITERS') then
    begin
      FIters := EnsureRange(StrToIntDef(V, 6), 1, 16);
      G636Iters := FIters;
    end
  else if SameText(Name, 'MARGIN') then
    begin
      FMargin := EnsureRange(StrToIntDef(V, 68), 64, 110);
      G636Margin := FMargin;
    end;
end;

procedure BuildIterCard(const Page: TCVPage; const S: TScene; const Patch: TMRaster);
var
  M1, M3, M6: TCVTOOLLabelMap;
  P1, P3, P6: TRasterPlane8;
  A1, A3, A6: Int64;
  I1, I3, I6: Double;
  Rect1: TRect;
begin
  M1 := nil; M3 := nil; M6 := nil; P1 := nil; P3 := nil; P6 := nil;
  try
    Rect1 := Rect(EllipseX - 72, EllipseY - 58, EllipseX + 72, EllipseY + 58);
    M1 := GrabCutRasterMask(S.Raster, Rect1, 1);
    M3 := GrabCutRasterMask(S.Raster, Rect1, 3);
    M6 := GrabCutRasterMask(S.Raster, Rect1, G636Iters);
    A1 := CountForeground(M1);
    A3 := CountForeground(M3);
    A6 := CountForeground(M6);
    I1 := IoUAgainst(M1, S.Truth);
    I3 := IoUAgainst(M3, S.Truth);
    I6 := IoUAgainst(M6, S.Truth);
    P1 := MaskToPlane(M1);
    P3 := MaskToPlane(M3);
    P6 := MaskToPlane(M6);

    Page.AddMetric('ITER1_FG', IntToStr(A1));
    Page.AddMetric('ITER3_FG', IntToStr(A3));
    Page.AddMetric('ITER6_FG', IntToStr(A6));
    Page.AddMetric('ITER1_IOU', CvFmtFloat(I1, 4));
    Page.AddMetric('ITER3_IOU', CvFmtFloat(I3, 4));
    Page.AddMetric('ITER6_IOU', CvFmtFloat(I6, 4));
    Page.AddMetric('ITER6_DEFINITE', IntToStr(CountDefinite(M6)));

    BlankRaster(Patch);
    BlitScale(Patch, P1, 4, 26, 104, 104);
    BlitScale(Patch, P3, 116, 26, 104, 104);
    BlitScale(Patch, P6, 228, 26, 104, 104);
    Patch.DrawText('1 iteration', 4, 6, 9, CvMuted);
    Patch.DrawText('3 iterations', 116, 6, 9, CvMuted);
    Patch.DrawText(IntToStr(G636Iters) + ' iterations', 228, 6, 9, CvMuted);
    Patch.DrawText('fg ' + IntToStr(A1) + ' / ' + IntToStr(A3) + ' / ' + IntToStr(A6) +
      ' px', 4, 134, 9, CvAccentCyan);
    Patch.DrawText('iou ' + CvFmtFloat(I1, 3) + ' / ' + CvFmtFloat(I3, 3) + ' / ' +
      CvFmtFloat(I6, 3), 4, 146, 9, CvDim);
    Page.AddCard('Each iteration relabels from the last cut',
      'The rectangle only seeds the two GMMs. One pass under-cuts the blended ' +
      'edge, the third pass is the best of the three, the sixth drifts back: ' +
      'the cut is not monotone.',
      'best at 3: ' + CvFmtFloat(I3, 3), Patch, CvAccentBlue);
    Page.AddCardParam(Page.CardCount - 1, 'ITERS', IntToStr(G636Iters));
  finally
    if P6 <> nil then P6.Free;
    if P3 <> nil then P3.Free;
    if P1 <> nil then P1.Free;
    if M6 <> nil then M6.Free;
    if M3 <> nil then M3.Free;
    if M1 <> nil then M1.Free;
  end;
end;

{ ---- card 2: the rectangle is only a seed ------------------------------ }

procedure BuildRectCard(const Page: TCVPage; const S: TScene; const Patch: TMRaster);
var
  Tight, Half, Frame: TCVTOOLLabelMap;
  PT, PH, PF: TRasterPlane8;
  AT, AH, AF: Int64;
  IT, IH, IFR: Double;
begin
  Tight := nil; Half := nil; Frame := nil; PT := nil; PH := nil; PF := nil;
  try
    Tight := GrabCutRasterMask(S.Raster, Rect(EllipseX - G636Margin,
      EllipseY - Round(G636Margin * 0.76), EllipseX + G636Margin,
      EllipseY + Round(G636Margin * 0.76)), 5);
    { The right half of the ellipse is left outside the rectangle, and pixels
      outside a gcmRect seed are definite background by construction. }
    Half := GrabCutRasterMask(S.Raster, Rect(EllipseX - G636Margin,
      EllipseY - Round(G636Margin * 0.76), EllipseX - 4,
      EllipseY + Round(G636Margin * 0.76)), 5);
    Frame := GrabCutRasterMask(S.Raster, Rect(4, 4, SceneW - 4, SceneH - 4), 5);
    AT := CountForeground(Tight);
    AH := CountForeground(Half);
    AF := CountForeground(Frame);
    IT := IoUAgainst(Tight, S.Truth);
    IH := IoUAgainst(Half, S.Truth);
    IFR := IoUAgainst(Frame, S.Truth);
    PT := MaskToPlane(Tight);
    PH := MaskToPlane(Half);
    PF := MaskToPlane(Frame);

    Page.AddMetric('RECT_TIGHT_FG', IntToStr(AT));
    Page.AddMetric('RECT_HALF_FG', IntToStr(AH));
    Page.AddMetric('RECT_FRAME_FG', IntToStr(AF));
    Page.AddMetric('RECT_TIGHT_IOU', CvFmtFloat(IT, 4));
    Page.AddMetric('RECT_HALF_IOU', CvFmtFloat(IH, 4));
    Page.AddMetric('RECT_FRAME_IOU', CvFmtFloat(IFR, 4));

    BlankRaster(Patch);
    BlitScale(Patch, PT, 4, 26, 104, 104);
    BlitScale(Patch, PH, 116, 26, 104, 104);
    BlitScale(Patch, PF, 228, 26, 104, 104);
    Patch.DrawText('rect ' + IntToStr(G636Margin) + ' px around it', 4, 6, 9, CvMuted);
    Patch.DrawText('rect cuts it in half', 116, 6, 9, CvMuted);
    Patch.DrawText('rect is the frame', 228, 6, 9, CvMuted);
    Patch.DrawText('iou ' + CvFmtFloat(IT, 3) + ' / ' + CvFmtFloat(IH, 3) + ' / ' +
      CvFmtFloat(IFR, 3), 4, 134, 9, CvAccentCyan);
    Patch.DrawText('fg ' + IntToStr(AT) + ' / ' + IntToStr(AH) + ' / ' +
      IntToStr(AF) + ' px', 4, 146, 9, CvDim);
    Page.AddCard('The rectangle is a seed, and also a hard bound',
      'Everything outside the rectangle starts as definite background, so half ' +
      'an object can never be recovered; a frame-wide rect still converges.',
      'iou ' + CvFmtFloat(IT, 3) + ' vs ' + CvFmtFloat(IH, 3), Patch, CvAccentCyan);
    Page.AddCardParam(Page.CardCount - 1, 'MARGIN', IntToStr(G636Margin));
  finally
    if PF <> nil then PF.Free;
    if PH <> nil then PH.Free;
    if PT <> nil then PT.Free;
    if Frame <> nil then Frame.Free;
    if Half <> nil then Half.Free;
    if Tight <> nil then Tight.Free;
  end;
end;

{ ---- card 3: definite labels beat a rectangle -------------------------- }

procedure BuildMaskCard(const Page: TCVPage; const S: TScene; const Patch: TMRaster);
var
  Mask: TCVTOOLLabelMap;
  RectMask: TCVTOOLLabelMap;
  PI, PM, PR: TRasterPlane8;
  A0, A1, AF: Int64;
  IM, IR: Double;
begin
  Mask := nil; RectMask := nil; PI := nil; PM := nil; PR := nil;
  try
    { Scribbles: a probable foreground box, a definite disc inside the object
      and four definite background patches at the corners. }
    Mask := TCVTOOLLabelMap.Create;
    Mask.SetSize(SceneW, SceneH, CVTOOL_GC_PR_BGD);
    MaskFill(Mask, EllipseX - 74, EllipseY - 60, EllipseX + 74, EllipseY + 60, CVTOOL_GC_PR_FGD);
    MaskDisc(Mask, EllipseX, EllipseY, 26, CVTOOL_GC_FGD);
    MaskDisc(Mask, 20, 20, 26, CVTOOL_GC_BGD);
    MaskDisc(Mask, SceneW - 20, 20, 26, CVTOOL_GC_BGD);
    MaskDisc(Mask, 20, SceneH - 20, 26, CVTOOL_GC_BGD);
    MaskDisc(Mask, SceneW - 20, SceneH - 20, 26, CVTOOL_GC_BGD);
    A0 := CountDefinite(Mask);
    PI := MaskToPlane(Mask);
    RectMask := GrabCutRasterMask(S.Raster, Rect(EllipseX - 72, EllipseY - 58,
      EllipseX + 72, EllipseY + 58), 5);

    Page.AddMetric('MASK_GC_OK', BoolToStr(GrabCutRaster(S.Raster, Mask,
      Rect(0, 0, 0, 0), 5, gcmMask), True));
    A1 := CountForeground(Mask);
    AF := CountForeground(RectMask);
    IM := IoUAgainst(Mask, S.Truth);
    IR := IoUAgainst(RectMask, S.Truth);
    PM := MaskToPlane(Mask);
    PR := MaskToPlane(RectMask);

    Page.AddMetric('MASK_FG', IntToStr(A1));
    Page.AddMetric('MASK_DEFINITE_SEED', IntToStr(A0));
    Page.AddMetric('MASK_DEFINITE_END', IntToStr(CountDefinite(Mask)));
    Page.AddMetric('MASK_IOU', CvFmtFloat(IM, 4));
    Page.AddMetric('MASK_RECT_IOU', CvFmtFloat(IR, 4));

    BlankRaster(Patch);
    BlitScale(Patch, PI, 4, 26, 104, 104);
    BlitScale(Patch, PM, 116, 26, 104, 104);
    BlitScale(Patch, PR, 228, 26, 104, 104);
    Patch.DrawText('scribbled seed', 4, 6, 9, CvMuted);
    Patch.DrawText('5 iters, scribbled', 116, 6, 9, CvMuted);
    Patch.DrawText('5 iters, rect', 228, 6, 9, CvMuted);
    Patch.DrawText('iou ' + CvFmtFloat(IM, 3) + ' vs ' + CvFmtFloat(IR, 3),
      4, 134, 9, CvAccentCyan);
    Patch.DrawText('definite ' + IntToStr(A0) + ' then ' + IntToStr(CountDefinite(Mask)),
      4, 146, 9, CvDim);
    Page.AddCard('Scribbles start from both models, a rect from one',
      'The definite disc and the four corner patches hand the cut a known ' +
      'foreground colour and a known background colour before the first pass.',
      'iou ' + CvFmtFloat(IM, 3) + ' vs ' + CvFmtFloat(IR, 3), Patch, CvAccentViolet);
  finally
    if PR <> nil then PR.Free;
    if PM <> nil then PM.Free;
    if PI <> nil then PI.Free;
    if RectMask <> nil then RectMask.Free;
    if Mask <> nil then Mask.Free;
  end;
end;

{ ---- card 4: what probable pixels are worth ---------------------------- }

procedure BuildProbableCard(const Page: TCVPage; const S: TScene; const Patch: TMRaster);
var
  Mask: TCVTOOLLabelMap;
  Ex1, Ex2: TMRaster;
  PM: TRasterPlane8;
  A1, A2: Int64;
begin
  Mask := nil; Ex1 := nil; Ex2 := nil; PM := nil;
  try
    Mask := GrabCutRasterMask(S.Raster, Rect(EllipseX - 70, EllipseY - 56,
      EllipseX + 70, EllipseY + 56), 5);
    Ex1 := GrabCutExtractRaster(S.Raster, Mask, True);
    Ex2 := GrabCutExtractRaster(S.Raster, Mask, False);
    A1 := CountForeground(Mask);
    A2 := CountDefinite(Mask);
    Page.AddMetric('EXTRACT_WITH_PROBABLE', IntToStr(A1));
    Page.AddMetric('EXTRACT_STRICT', IntToStr(A2));
    Page.AddMetric('PROBABLE_PCT', CvFmtFloat((A1 - A2) * 100 / Max(1, A1), 1));

    BlankRaster(Patch);
    ComposeChecker(Patch, Ex1, 4, 26, 104, 104);
    ComposeChecker(Patch, Ex2, 116, 26, 104, 104);
    PM := MaskToPlane(Mask);
    BlitScale(Patch, PM, 228, 26, 104, 104);
    Patch.DrawText('with PR_FGD', 4, 6, 9, CvMuted);
    Patch.DrawText('definite FGD only', 116, 6, 9, CvMuted);
    Patch.DrawText('the label map', 228, 6, 9, CvMuted);
    Patch.DrawText('a rect run leaves no definitive pixel, so a strict extract', 4, 134, 9, CvDim);
    Patch.DrawText('is empty: ' + IntToStr(A2) + ' px against ' + IntToStr(A1),
      4, 146, 9, CvAccentCyan);
    Page.AddCard('A rect run leaves nothing definite behind',
      'GrabCutExtractRaster with IncludeProbable=False keeps labels 1 and 0 only. ' +
      'Rect mode never writes 1, so the strict extract is blank while the ' +
      'probable extract carries the whole object.',
      'strict ' + IntToStr(A2) + ' px', Patch, CvAccentLime);
  finally
    if Ex2 <> nil then Ex2.Free;
    if Ex1 <> nil then Ex1.Free;
    if PM <> nil then PM.Free;
    if Mask <> nil then Mask.Free;
  end;
end;

{ ---- card 5: the label census after a rect run -------------------------- }

function CountLabel(const Mask: TCVTOOLLabelMap; const Value: Integer): Int64;
var
  X, Y: Integer;
begin
  Result := 0;
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      if Mask[X, Y] = Value then
          Inc(Result);
end;

procedure BuildCensusCard(const Page: TCVPage; const S: TScene; const Patch: TMRaster);
var
  Mask: TCVTOOLLabelMap;
  Values: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  C0, C1, C2, C3: Int64;
  Total: Int64;
begin
  Mask := nil;
  try
    Mask := GrabCutRasterMask(S.Raster, Rect(EllipseX - 72, EllipseY - 58,
      EllipseX + 72, EllipseY + 58), 5);
    C0 := CountLabel(Mask, CVTOOL_GC_BGD);
    C1 := CountLabel(Mask, CVTOOL_GC_FGD);
    C2 := CountLabel(Mask, CVTOOL_GC_PR_BGD);
    C3 := CountLabel(Mask, CVTOOL_GC_PR_FGD);
    Total := Mask.Width * Mask.Height;

    Page.AddMetric('LABEL_BGD', IntToStr(C0));
    Page.AddMetric('LABEL_FGD', IntToStr(C1));
    Page.AddMetric('LABEL_PR_BGD', IntToStr(C2));
    Page.AddMetric('LABEL_PR_FGD', IntToStr(C3));
    Page.AddMetric('LABEL_TOTAL', IntToStr(Total));

    Values[0] := C0; Values[1] := C1; Values[2] := C2; Values[3] := C3;
    Names[0] := 'BGD 0'; Names[1] := 'FGD 1'; Names[2] := 'PRB 2'; Names[3] := 'PRF 3';
    Cols[0] := CvPanelRaised;
    Cols[1] := CvAccentGreen;
    Cols[2] := CvAccentBlue;
    Cols[3] := CvAccentCyan;

    BlankRaster(Patch);
    BarPlot(Patch, Values, Names, Cols, 96, 54, 40, 66, 44);
    Patch.DrawText('fg ' + IntToStr(C3) + ' probable, ' + IntToStr(C1) +
      ' definite, ' + IntToStr(Total) + ' px total', 4, 136, 9, CvAccentCyan);
    Page.AddCard('The cut only ever writes probable labels',
      'Rect mode starts with background outside and probable inside; every ' +
      'later pass rewrites 2 and 3. Label 1 stays empty unless you scribble it.',
      'FGD1 = ' + IntToStr(C1) + ' px', Patch, CvAccentGreen);
  finally
    if Mask <> nil then Mask.Free;
  end;
end;

{ ---- card 6: what an iteration costs ----------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const S: TScene; const Patch: TMRaster);
var
  Mask: TCVTOOLLabelMap;
  L1, L3, L6: TCvPerfLog;
  MS1, MS3, MS6: Double;
  Values: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  Rect1: TRect;
begin
  Mask := nil;
  L1 := TCvPerfLog.Create; L3 := TCvPerfLog.Create; L6 := TCvPerfLog.Create;
  try
    Rect1 := Rect(EllipseX - 72, EllipseY - 56, EllipseX + 72, EllipseY + 56);

    L1.Start;
    Mask := GrabCutRasterMask(S.Raster, Rect1, 1);
    L1.Stop('gc1', '1 iteration');
    MS1 := L1.TotalMS;
    Mask.Free;
    Mask := nil;

    L3.Start;
    Mask := GrabCutRasterMask(S.Raster, Rect1, 3);
    L3.Stop('gc3', '3 iterations');
    MS3 := L3.TotalMS;
    Mask.Free;
    Mask := nil;

    L6.Start;
    Mask := GrabCutRasterMask(S.Raster, Rect1, 6);
    L6.Stop('gc6', '6 iterations');
    MS6 := L6.TotalMS;
    Mask.Free;
    Mask := nil;

    Page.AddMetric('COST_ITER1_MS', CvFmtFloat(MS1, 1));
    Page.AddMetric('COST_ITER3_MS', CvFmtFloat(MS3, 1));
    Page.AddMetric('COST_ITER6_MS', CvFmtFloat(MS6, 1));
    Page.AddMetric('COST_FIRST_PASS_MS', CvFmtFloat(MS3 / 3, 1));

    Values[0] := MS1; Values[1] := MS3; Values[2] := MS6;
    Names[0] := '1 iter'; Names[1] := '3 iter'; Names[2] := '6 iter';
    Cols[0] := CvAccentBlue; Cols[1] := CvAccentCyan; Cols[2] := CvAccentGreen;

    BlankRaster(Patch);
    BarPlot(Patch, Values, Names, Cols, 96, 64, 60, 100, 60);
    Patch.DrawText('ms per call, 256 sq; first pass builds both GMMs', 4, 145, 9, CvDim);
    Page.AddCard('The first pass is the expensive one',
      'One call re-seeds the models; each later iteration is only the graph cut.',
      CvFmtFloat(MS1, 0) + ' ms first pass', Patch, CvAccentBlue);
  finally
    if Mask <> nil then Mask.Free;
    L6.Free; L3.Free; L1.Free;
  end;
end;

{ ---- page -------------------------------------------------------------- }

procedure TCV636Page.Build;
var
  S: TScene;
  Patch: TMRaster;
begin
  S.Raster := nil; S.Truth := nil;
  BuildScene(S);
  try
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BuildIterCard(Self, S, Patch);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BuildRectCard(Self, S, Patch);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BuildMaskCard(Self, S, Patch);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BuildProbableCard(Self, S, Patch);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BuildCensusCard(Self, S, Patch);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BuildCostCard(Self, S, Patch);
  finally
    FreeScene(S);
  end;

  AddNote('GrabCutRasterMask needs an RGB raster and a rectangle; the result is a label map with 0..3 values, foreground being 1 or 3.');
  AddNote('Definite labels survive every iteration: 1 and 0 are never relabelled, only 2 and 3 move.');
  AddNote('The image is capped at CVTOOLGrabCutMaxPixels (1e6) because the graph stores two directed edges per neighbour pair.');
end;

function CreatePage: TCVPage;
begin
  Result := TCV636Page.Create;
end;

end.
