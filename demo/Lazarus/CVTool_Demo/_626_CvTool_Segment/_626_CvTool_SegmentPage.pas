unit _626_CvTool_SegmentPage;

{ _626 - region growing, clustering and model based segmentation.

  Four units that all answer "which pixels belong together", and each answers a
  different question:

    FloodFill   connectivity decides topology. On a checkerboard every white
                square touches four or eight neighbours; one seed fills one
                square or half the frame. Tolerance decides extent: with a
                fixed range every pixel is compared to the seed, with a floating
                range to its neighbour.
    KMeans      clustering in one dimension. K centres, a mean squared distance
                as the objective, and a quantised image as the result.
    Watershed   a marker controlled split of touching blobs: the crest between
                two basins becomes a boundary instead of being averaged away.
    GrabCut     a colour model on both sides of a rectangle; the alpha copy
                shows the pixels the model actually accepted. }


{
  Ported from S:\CVTool_Demo\_626_CvTool_Segment\CV626Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.FloodFill,
  Z.MemoryRaster.CVTOOL.KMeans,
  Z.MemoryRaster.CVTOOL.Segmentation,
  Z.MemoryRaster.CVTOOL.GrabCut,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV626Page = class(TCVPage)
  private
    { Flood tolerance on the ramp, per channel colour tolerance, the middle
      cluster count, and the GrabCut iteration count. }
    FTol: Integer;
    FColorTol: Integer;
    FK: Integer;
    FGcIters: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

constructor TCV626Page.Create;
begin
  inherited Create('_626_CvTool_Segment', 'Flood fill, k-means, watershed, grabcut',
    'Two fill policies and the tolerance that decides extent, one dimensional k-means ' +
    'at three cluster counts, marker controlled watershed, and a grabcut rectangle ' +
    'turned into an alpha matte.');
  FTol := 8;
  FColorTol := 32;
  FK := 4;
  FGcIters := 3;
end;

procedure TCV626Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'TOL') then
      FTol := EnsureRange(StrToIntDef(V, 8), 0, 60)
  else if SameText(Name, 'CTOL') then
      FColorTol := EnsureRange(StrToIntDef(V, 32), 4, 96)
  else if SameText(Name, 'K') then
      FK := EnsureRange(StrToIntDef(V, 4), 2, 16)
  else if SameText(Name, 'GCITER') then
      FGcIters := EnsureRange(StrToIntDef(V, 3), 1, 8);
end;

{ ---- drawing helpers --------------------------------------------------- }

procedure FillRaster(const Dst: TMRaster; const C: TRColor);
var
  X, Y: Integer;
begin
  for Y := 0 to Dst.Height - 1 do
    for X := 0 to Dst.Width - 1 do
        Dst.Pixel[X, Y] := C;
end;

function Blank(const W, H: Integer): TMRaster;
begin
  Result := TMRaster.Create;
  Result.SetSize(W, H);
  FillRaster(Result, CvBgDeep);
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

{ Nearest neighbour scale of one raster into another. Alpha zero keeps whatever
  was underneath, which is how the grabcut matte is shown over a checkerboard. }
procedure BlitImage(const Dst, Src: TMRaster; const X0, Y0, W, H: Integer);
var
  X, Y, SX, SY: Integer;
  C: TRColor;
begin
  for Y := 0 to H - 1 do
    begin
      SY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          SX := X * Src.Width div W;
          if Src.PixelAlpha[SX, SY] >= 128 then
            begin
              C := Src.Pixel[SX, SY];
              Dst.Pixel[X0 + X, Y0 + Y] := C;
            end;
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

function Checker(const Size, Cell: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Size, Size, 0);
  for Y := 0 to Size - 1 do
    for X := 0 to Size - 1 do
      if ((X div Cell) + (Y div Cell)) mod 2 = 0 then
          Result.Pixel[X, Y] := 255;
end;

function Ramp(const W, H: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
        Result.Pixel[X, Y] := Byte(X * 255 div (W - 1));
end;

{ Paint the filled pixels white and everything else at a quarter brightness, so
  the region reads as a shape instead of a grey change. }
function ShowSelection(const Src, Filled: TRasterPlane8): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Src.Width, Src.Height, 0);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      if Filled.Pixel[X, Y] <> Src.Pixel[X, Y] then
          Result.Pixel[X, Y] := 255
      else
          Result.Pixel[X, Y] := Byte(Src.Pixel[X, Y] div 4);
end;

function CountFilled(const Src, Filled: TRasterPlane8): Integer;
var
  X, Y: Integer;
begin
  Result := 0;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      if Filled.Pixel[X, Y] <> Src.Pixel[X, Y] then
          Inc(Result);
end;

{ Three touching blobs on one canvas, each with a slightly different grey and a
  small modulation so a watershed has gradients to follow. }
function Blobs(const Size: Integer): TRasterPlane8;
var
  X, Y, K: Integer;
  Cx, Cy, R, V: array [0 .. 2] of Integer;
begin
  Cx[0] := 150; Cy[0] := 150; R[0] := 84; V[0] := 70;
  Cx[1] := 368; Cy[1] := 196; R[1] := 78; V[1] := 145;
  Cx[2] := 250; Cy[2] := 384; R[2] := 76; V[2] := 205;
  Result := TRasterPlane8.Create;
  Result.SetSize(Size, Size, 240);
  for Y := 0 to Size - 1 do
    for X := 0 to Size - 1 do
      for K := 0 to 2 do
        if (X - Cx[K]) * (X - Cx[K]) + (Y - Cy[K]) * (Y - Cy[K]) <= R[K] * R[K] then
            Result.Pixel[X, Y] := Byte(Min(V[K] + (X + Y) mod 19, 255));
end;

procedure TCV626Page.Build;
var
  Lena: TMRaster;
  Plate: TMRaster;
  Chk, D4, D8, Src8, Diff, S4, S8: TRasterPlane8;
  Rmp, T0, T8, T24: TRasterPlane8;
  Quant: array [0 .. 2] of TRasterPlane8;
  Model: TCVTOOLKMeansModel;
  KV: array [0 .. 2] of Integer;
  BlobP, Basin: TRasterPlane8;
  BlobR, BasinR, DstR, Cut, Back: TMRaster;
  Markers, GcMask: TCVTOOLLabelMap;
  ColorRes: TCVTOOLFloodFillColorResult;
  Perf: TCvPerfLog;
  I, X, Y, N, Area4, Area8, Fill0, Fill8, Fill24, CutPx: Integer;
begin
  Perf := TCvPerfLog.Create;
  Perf.Start;

  Lena := CvLoadImage('cvtool_lena.png');
  try
    { ---- card 1: connectivity is topology ------------------------------ }

    Perf.Start;
    Chk := Checker(64, 16);
    Src8 := Chk;
    { The *To forms resize an existing destination; they do not allocate one. }
    D4 := TRasterPlane8.Create;
    D8 := TRasterPlane8.Create;
    FloodFillPlaneTo(Chk, D4, 8, 8, 128, 0, 0, ffc4, True);
    Area4 := CountFilled(Src8, D4);
    FloodFillPlaneTo(Chk, D8, 8, 8, 128, 0, 0, ffc8, True);
    Area8 := CountFilled(Src8, D8);

    { Pixels the eight connected fill reached that the four connected one did
      not: the diagonal corners, as a picture. }
    Diff := TRasterPlane8.Create;
    Diff.SetSize(Chk.Width, Chk.Height, 0);
    for Y := 0 to Chk.Height - 1 do
      for X := 0 to Chk.Width - 1 do
        if (D8.Pixel[X, Y] <> Chk.Pixel[X, Y]) and (D4.Pixel[X, Y] = Chk.Pixel[X, Y]) then
            Diff.Pixel[X, Y] := 255;
    Perf.Stop('flood-connect', 'checker 64px, 4x4');

    Plate := Blank(336, 336);
    BlitPlane(Plate, Chk, 4, 4, 160, 160);
    S4 := ShowSelection(Chk, D4);
    S8 := ShowSelection(Chk, D8);
    BlitPlane(Plate, S4, 172, 4, 160, 160);
    BlitPlane(Plate, S8, 4, 172, 160, 160);
    BlitPlane(Plate, Diff, 172, 172, 160, 160);

    AddMetric('FILL_4AREA', IntToStr(Area4));
    AddMetric('FILL_8AREA', IntToStr(Area8));
    AddCard('Four neighbours or eight, never both',
      'One seed on a checkerboard: 4-connected fills ' + IntToStr(Area4) +
      ' px, 8-connected fills ' + IntToStr(Area8) + ' px.',
      '4: ' + IntToStr(Area4) + ' / 8: ' + IntToStr(Area8), Plate, CvAccentCyan);

    { ---- card 2: tolerance is a range around the seed ------------------- }

    Perf.Start;
    Rmp := Ramp(512, 512);
    Src8 := Rmp;
    T0 := TRasterPlane8.Create;
    T8 := TRasterPlane8.Create;
    T24 := TRasterPlane8.Create;
    FloodFillPlaneTo(Rmp, T0, 200, 256, 255, 0, 0, ffc4, True);
    Fill0 := CountFilled(Src8, T0);
    FloodFillPlaneTo(Rmp, T8, 200, 256, 255, FTol, FTol, ffc4, True);
    Fill8 := CountFilled(Src8, T8);
    FloodFillPlaneTo(Rmp, T24, 200, 256, 255, 24, 24, ffc4, True);
    Fill24 := CountFilled(Src8, T24);
    Perf.Stop('flood-range', 'ramp tol 0 8 24');

    Plate := Blank(336, 336);
    BlitPlane(Plate, Rmp, 4, 4, 160, 160);
    BlitPlane(Plate, ShowSelection(Rmp, T0), 172, 4, 160, 160);
    BlitPlane(Plate, ShowSelection(Rmp, T8), 4, 172, 160, 160);
    BlitPlane(Plate, ShowSelection(Rmp, T24), 172, 172, 160, 160);

    AddMetric('TOL_0', IntToStr(Fill0));
    AddMetric('TOL_8', IntToStr(Fill8));
    AddMetric('TOL_24', IntToStr(Fill24));
    AddCard('Tolerance is a band around the seed',
      'Fixed range on a 0..255 ramp: +-0 takes ' + IntToStr(Fill0) + ' px, +-' +
      IntToStr(FTol) + ' takes ' + IntToStr(Fill8) + ', +-24 takes ' +
      IntToStr(Fill24) + '.',
      '0/' + IntToStr(Fill0) + ' 24/' + IntToStr(Fill24), Plate, CvAccentRose);
    AddCardParam(CardCount - 1, 'TOL', IntToStr(FTol));

    { ---- card 3: colour fill with three tolerances ---------------------- }

    Perf.Start;
    DstR := TMRaster.Create;
    ColorRes := FloodFillRasterTo(Lena, DstR, 6, 6, RColor(255, 76, 110),
      RColor(FColorTol, FColorTol, FColorTol),
      RColor(FColorTol, FColorTol, FColorTol), ffc4, True);
    Perf.Stop('flood-colour', 'lena corner');

    Plate := Blank(336, 172);
    BlitImage(Plate, Lena, 4, 4, 160, 160);
    BlitImage(Plate, DstR, 172, 4, 160, 160);

    AddMetric('COLOR_AREA', IntToStr(ColorRes.Area));
    AddMetric('COLOR_RECT', IntToStr(ColorRes.Rect.Right - ColorRes.Rect.Left) + 'x' +
      IntToStr(ColorRes.Rect.Bottom - ColorRes.Rect.Top));
    AddCard('A colour fill uses one tolerance per channel',
      'Seed ' + IntToStr(ColorRes.SeedX) + ',' + IntToStr(ColorRes.SeedY) +
      ' with +-' + IntToStr(FColorTol) + ' per channel takes ' +
      IntToStr(ColorRes.Area) + ' px.',
      'area ' + IntToStr(ColorRes.Area), Plate, CvAccentViolet);
    AddCardParam(CardCount - 1, 'CTOL', IntToStr(FColorTol));

    { ---- card 4: k-means at three cluster counts ------------------------ }

    Perf.Start;
    BlobP := TRasterPlane8.Create;
    BlobP.BuildFromRaster(Lena, gmAverage);
    KV[0] := 2; KV[1] := FK; KV[2] := 8;
    for I := 0 to 2 do
        Quant[I] := KMeansQuantizePlane(BlobP, KV[I], 20, Model);
    Perf.Stop('kmeans', 'k 2 4 8');

    Plate := Blank(336, 336);
    BlitPlane(Plate, BlobP, 4, 4, 160, 160);
    BlitPlane(Plate, Quant[0], 172, 4, 160, 160);
    BlitPlane(Plate, Quant[1], 4, 172, 160, 160);
    BlitPlane(Plate, Quant[2], 172, 172, 160, 160);

    AddMetric('KM_ITER', IntToStr(Model.Iterations));
    AddMetric('KM_INERTIA', CvFmtFloat(Model.Inertia, 2));
    AddMetric('KM_C1', CvFmtFloat(Model.Centers[0], 1));
    AddMetric('KM_C2', CvFmtFloat(Model.Centers[1], 1));
    AddMetric('KM_C3', CvFmtFloat(Model.Centers[2], 1));
    AddCard('K-means is a staircase of greys',
      'K 2, ' + IntToStr(FK) + ' and 8. Each level is one centre; inertia ' +
      CvFmtFloat(Model.Inertia, 1) +
      ' is the mean squared distance of pixels to their centre.',
      'inertia ' + CvFmtFloat(Model.Inertia, 1), Plate, CvAccentGreen);
    AddCardParam(CardCount - 1, 'K', IntToStr(FK));

    { ---- card 5: marker controlled watershed ---------------------------- }

    Perf.Start;
    BlobP.Free;
    BlobP := Blobs(512);
    BlobR := BlobP.ToRaster;
    Markers := TCVTOOLLabelMap.Create;
    Markers.SetSize(512, 512, 0);
    Markers.Labels[150, 150] := 1;
    Markers.Labels[368, 196] := 2;
    Markers.Labels[250, 384] := 3;
    WatershedRaster(BlobR, Markers);

    BasinR := TMRaster.Create;
    BasinR.SetSize(512, 512);
    for Y := 0 to 511 do
      for X := 0 to 511 do
        begin
          N := Markers.Labels[X, Y];
          { The boundary is where a label meets a different one, drawn as a
            bright line. Basins alone are not enough: a basin can swallow the
            background and then its own blob is invisible inside it. }
          if ((X < 511) and (Markers.Labels[X + 1, Y] <> N)) or
             ((Y < 511) and (Markers.Labels[X, Y + 1] <> N)) or
             ((X > 0) and (Markers.Labels[X - 1, Y] <> N)) then
              BasinR.Pixel[X, Y] := RColor(246, 246, 246)
          else if N = 1 then
              BasinR.Pixel[X, Y] := RColor(38, 104, 132)
          else if N = 2 then
              BasinR.Pixel[X, Y] := RColor(140, 112, 36)
          else if N = 3 then
              BasinR.Pixel[X, Y] := RColor(146, 54, 76)
          else if N < 0 then
              BasinR.Pixel[X, Y] := RColor(240, 240, 240)
          else
              BasinR.Pixel[X, Y] := RColor(18, 22, 34);
        end;
    Perf.Stop('watershed', 'three markers');

    Plate := Blank(336, 172);
    BlitImage(Plate, BlobR, 4, 4, 160, 160);
    BlitImage(Plate, BasinR, 172, 4, 160, 160);

    AddMetric('WS_MARKERS', '3');
    AddCard('Markers decide what a watershed can find',
      'Three seeds in three touching blobs: 1, 2 and 3 become basins, the crest ' +
      'becomes a boundary, the rest stays unknown.',
      '3 basins', Plate, CvAccentCyan);

    { ---- card 6: grabcut rectangle to alpha ----------------------------- }

    Perf.Start;
    GcMask := GrabCutRasterMask(Lena, Rect(64, 56, 428, 470), FGcIters);
    Cut := GrabCutExtractRaster(Lena, GcMask, True);
    CutPx := 0;
    for Y := 0 to Cut.Height - 1 do
      for X := 0 to Cut.Width - 1 do
        if Cut.PixelAlpha[X, Y] > 0 then
            Inc(CutPx);
    Perf.Stop('grabcut', 'rect 3 iters');

    Plate := Blank(336, 172);
    BlitImage(Plate, Lena, 4, 4, 160, 160);
    { A checkerboard behind the matte makes zero alpha visible. }
    for Y := 0 to 159 do
      for X := 0 to 159 do
        if ((X div 11) + (Y div 11)) mod 2 = 0 then
            Plate.Pixel[172 + X, 4 + Y] := RColor(44, 48, 64)
        else
            Plate.Pixel[172 + X, 4 + Y] := RColor(28, 32, 46);
    BlitImage(Plate, Cut, 172, 4, 160, 160);

    AddMetric('GC_FG_PCT', CvFmtFloat(CutPx / (512 * 512) * 100, 1) + '%');
    AddCard('GrabCut turns a rectangle into a matte',
      'One rectangle around the face, ' + IntToStr(FGcIters) + ' iterations: ' +
      CvFmtFloat(CutPx / (512 * 512) * 100, 1) + '% of the pixels keep alpha.',
      'fg ' + CvFmtFloat(CutPx / (512 * 512) * 100, 1) + '%', Plate, CvAccentLime);
    AddCardParam(CardCount - 1, 'GCITER', IntToStr(FGcIters));

    { ---- notes --------------------------------------------------------- }

    AddNote('Connectivity is a decision about neighbours, not about pixels: ' +
      '4-connected and 8-connected produce different objects from the same bytes.');
    AddNote('A floating range compares each pixel with its neighbours, so a ' +
      'gradient is a path; a fixed range compares every pixel with the seed.');
    AddNote('Watershed needs positive markers; GrabCut needs a rectangle or a mask ' +
      'and works on colour, so flat grey input gives it nothing to separate.');

    Markers.Free;
    GcMask.Free;
    DstR.Free;
    Cut.Free;
    BasinR.Free;
    BlobR.Free;
    BlobP.Free;
    Chk.Free;
    Rmp.Free;
    D4.Free;
    D8.Free;
    S4.Free;
    S8.Free;
    T0.Free;
    T8.Free;
    T24.Free;
    Diff.Free;
    for I := 0 to 2 do
        Quant[I].Free;
  finally
    Lena.Free;
  end;

  Perf.Stop('build', 'page');
  Perf.Free;
end;

function CreatePage: TCVPage;
begin
  Result := TCV626Page.Create;
end;

end.
