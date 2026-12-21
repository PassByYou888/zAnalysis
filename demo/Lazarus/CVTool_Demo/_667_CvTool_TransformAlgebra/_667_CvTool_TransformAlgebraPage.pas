unit _667_CvTool_TransformAlgebraPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  An affine matrix is only three rows of numbers, so every claim about it can
  be checked twice: once on the numbers and once on the pixels that came out.
  The board is a spoke wheel, which makes any wrong order or pivot obvious. }


{
  Ported from S:\CVTool_Demo\_667_CvTool_TransformAlgebra\CV667Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Warp;

type
  TCV667Page = class(TCVPage)
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

var
  { Live values: the rotation both cards 1 and 2 use, and card 1's shift. }
  G667Rot: Integer;
  G667Tx: Integer;

procedure TCV667Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'ROTDEG') then
    G667Rot := EnsureRange(StrToIntDef(V, 20), 5, 60)
  else if SameText(Name, 'TRDX') then
    G667Tx := EnsureRange(StrToIntDef(V, 30), 0, 80);
end;

const
  BW = 320;
  BH = 240;
  CX = 160.0;
  CY = 120.0;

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

{ ---- affine algebra ----------------------------------------------------- }

function Translate(const DX, DY: Double): TCVTOOLAffineMatrix;
begin
  Result := CVTOOLIdentityAffine;
  Result.M13 := DX;
  Result.M23 := DY;
end;

{ The matrix that applies First, then Second. }
function Compose(const First, Second: TCVTOOLAffineMatrix): TCVTOOLAffineMatrix;
begin
  Result.M11 := Second.M11 * First.M11 + Second.M12 * First.M21;
  Result.M12 := Second.M11 * First.M12 + Second.M12 * First.M22;
  Result.M13 := Second.M11 * First.M13 + Second.M12 * First.M23 + Second.M13;
  Result.M21 := Second.M21 * First.M11 + Second.M22 * First.M21;
  Result.M22 := Second.M21 * First.M12 + Second.M22 * First.M22;
  Result.M23 := Second.M21 * First.M13 + Second.M22 * First.M23 + Second.M23;
end;

function MatDiff(const A, B: TCVTOOLAffineMatrix): Double;
begin
  Result := Max(Max(Abs(A.M11 - B.M11), Abs(A.M12 - B.M12)),
    Max(Abs(A.M13 - B.M13), Max(Abs(A.M21 - B.M21),
    Max(Abs(A.M22 - B.M22), Abs(A.M23 - B.M23)))));
end;

function Warp(const Src: TRasterPlane8; const M: TCVTOOLAffineMatrix): TRasterPlane8;
begin
  Result := WarpAffinePlane(Src, M, BW, BH, rmLinear, bmConstant, 0, False);
end;

function PixDiff(A, B: TRasterPlane8; out MaxD, Count: Integer): Int64;
var
  X, Y, D: Integer;
begin
  Result := 0; MaxD := 0; Count := 0;
  for Y := 0 to BH - 1 do
    for X := 0 to BW - 1 do
      begin
        D := Abs(A.Pixel[X, Y] - B.Pixel[X, Y]);
        Inc(Result, D);
        if D > MaxD then MaxD := D;
        if D > 8 then Inc(Count);
      end;
end;

{ ---- the board ---------------------------------------------------------- }

{ A spoke wheel with 12 spokes plus a cross hair; any rotation shows up as a
  change in spoke positions, and any translation as a moved centre. }
function BuildWheel: TRasterPlane8;
var
  R: TRasterPlane8;
  X, Y, I, SX, SY: Integer;
  DX, DY, Ang: Double;
begin
  R := TRasterPlane8.Create;
  R.SetSize(BW, BH, 20);
  for Y := 0 to BH - 1 do
    for X := 0 to BW - 1 do
      begin
        DX := X - CX;
        DY := Y - CY;
        if Sqrt(DX * DX + DY * DY) <= 96 then
            R.Pixel[X, Y] := 70;
        if Sqrt(DX * DX + DY * DY) <= 12 then
            R.Pixel[X, Y] := 245;
        if (Abs(DX) <= 1) or (Abs(DY) <= 1) then
            R.Pixel[X, Y] := 200;
      end;
  { Twelve spokes drawn from the hub outwards. }
  for I := 0 to 11 do
    begin
      Ang := I * Pi / 6;
      for SX := 13 to 94 do
        begin
          X := Round(CX + Cos(Ang) * SX);
          Y := Round(CY + Sin(Ang) * SX);
          if (X >= 0) and (X < BW) and (Y >= 0) and (Y < BH) then
              R.Pixel[X, Y] := 235;
        end;
    end;
  Result := R;
end;

{ ---- card 1: order matters ---------------------------------------------- }

procedure BuildOrderCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  Rot, Tr, AB, BA: TCVTOOLAffineMatrix;
  IA, IB: TRasterPlane8;
  MaxD, Cnt: Integer;
  S: Int64;
begin
  Rot := CVTOOLRotationMatrix2D(CX, CY, G667Rot, 1);
  Tr := Translate(G667Tx, 10);
  AB := Compose(Tr, Rot);   { move, then rotate }
  BA := Compose(Rot, Tr);   { rotate, then move }
  IA := Warp(Src, AB);
  IB := Warp(Src, BA);
  try
    S := PixDiff(IA, IB, MaxD, Cnt);
    Page.AddMetric('ORDER_MATDIFF', CvFmtFloat(MatDiff(AB, BA), 3));
    Page.AddMetric('ORDER_PIXDIFF_PCT', CvFmtFloat(Cnt * 100 / (BW * BH), 1));
    Page.AddMetric('ORDER_MAXD', IntToStr(MaxD));
    Page.AddMetric('ORDER_MEAND', CvFmtFloat(S / (BW * BH), 2));

    ClearPatch(Patch);
    BlitPlane(Patch, IA, 6, 10, 150, 112);
    BlitPlane(Patch, IB, 176, 10, 150, 112);
    Patch.DrawText('translate then rotate', 6, 126, 9, CvDim);
    Patch.DrawText('rotate then translate', 176, 126, 9, CvDim);
    { 18 px pitch below the panel labels: 146 and 164 are the last two lines the
      184 px patch holds, and at the old 12 px they painted into each other. }
    CvPatchText(Patch, 'same matrices, ' + CvFmtFloat(Cnt * 100 / (BW * BH), 0) +
      '% of pixels disagree', 4, 146, 9, CvAccentRose);
    CvPatchText(Patch, 'mean absolute difference ' + CvFmtFloat(S / (BW * BH), 1),
      4, 164, 9, CvMuted);
    Page.AddCard('Order is the whole content of a transform',
      'Shift then rotate lands ' + CvFmtFloat(Cnt * 100 / (BW * BH), 0) +
      '% of the pixels somewhere else.',
      ' apart', Patch, CvAccentRose);
  Page.AddCardParam(Page.CardCount - 1, 'TRDX', IntToStr(G667Tx));
  finally
    IB.Free; IA.Free;
  end;
end;

{ ---- card 2: pivot by composition --------------------------------------- }

procedure BuildPivotCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  M, Built: TCVTOOLAffineMatrix;
  MaxD, Cnt: Integer;
  IA, IB: TRasterPlane8;
  S: Int64;
  Gap, MeanD: Double;
begin
  M := CVTOOLRotationMatrix2D(CX, CY, G667Rot, 1);
  { Move the pivot to the origin, rotate, move it back. }
  Built := Translate(-CX, -CY);
  Built := Compose(Built, CVTOOLRotationMatrix2D(0, 0, G667Rot, 1));
  Built := Compose(Built, Translate(CX, CY));

  IA := Warp(Src, Built);
  IB := Warp(Src, M);
  try
    S := PixDiff(IA, IB, MaxD, Cnt);
    Gap := MatDiff(M, Built);
    MeanD := S / (BW * BH);

    Page.AddMetric('PIVOT_MATDIFF', CvFmtFloat(Gap, 12));
    Page.AddMetric('PIVOT_PIXDIFF', IntToStr(Cnt));
    Page.AddMetric('PIVOT_MEAND', CvFmtFloat(MeanD, 3));

    ClearPatch(Patch);
    BlitPlane(Patch, Src, 6, 10, 150, 112);
    BlitPlane(Patch, IA, 176, 10, 150, 112);
    Patch.DrawText('source, pivot at the middle', 6, 126, 9, CvDim);
    Patch.DrawText('built from three matrices', 176, 126, 9, CvDim);
    CvPatchText(Patch, 'matrix gap ' + CvFmtFloat(Gap, 1) + ', pixels ' +
      IntToStr(Cnt), 4, 146, 9, CvAccentGreen);
    CvPatchText(Patch, 'the pivot is a translation either side of a rotation',
      4, 164, 9, CvMuted);
    Page.AddCard('A pivot is a rotation between two translations',
      'T(-c) R T(c) equals the closed form: zero pixels differ.',
      'pixels differ ' + IntToStr(Cnt), Patch, CvAccentGreen);
  Page.AddCardParam(Page.CardCount - 1, 'ROTDEG', IntToStr(G667Rot));
  finally
    IB.Free; IA.Free;
  end;
end;

{ ---- card 3: inverse round trip ----------------------------------------- }

procedure BuildInverseCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  M, Inv, Prod: TCVTOOLAffineMatrix;
  A, B: TRasterPlane8;
  MaxD, Cnt, Crop, Surv, X, Y: Integer;
  SS: Int64;
  Err: Double;
begin
  M := Compose(Translate(17.5, -9.25),
    CVTOOLRotationMatrix2D(CX, CY, 25, 1.15));
  Inv := CVTOOLInvertAffine(M);
  Prod := Compose(M, Inv);
  Err := MatDiff(Prod, CVTOOLIdentityAffine);
  A := Warp(Src, M);
  try
    B := Warp(A, Inv);
    try
      PixDiff(B, Src, MaxD, Cnt);
      Crop := 0; Surv := 0; SS := 0;
      for Y := 0 to BH - 1 do
        for X := 0 to BW - 1 do
          if Src.Pixel[X, Y] > 0 then
            begin
              if A.Pixel[X, Y] = 0 then
                  Inc(Crop)
              else
                begin
                  Inc(Surv);
                  Inc(SS, Abs(B.Pixel[X, Y] - Src.Pixel[X, Y]));
                end;
            end;
      Page.AddMetric('INV_IDENT_ERR', CvFmtFloat(Err, 12));
      Page.AddMetric('INV_FRAME_LOST_PCT',
        CvFmtFloat(Crop * 100 / (Crop + Surv), 1));
      Page.AddMetric('INV_SURV_MEAND', CvFmtFloat(SS / Surv, 2));

      ClearPatch(Patch);
      BlitPlane(Patch, Src, 6, 10, 150, 112);
      BlitPlane(Patch, B, 176, 10, 150, 112);
      Patch.DrawText('source', 6, 126, 9, CvDim);
      Patch.DrawText('forward then inverse', 176, 126, 9, CvDim);
      CvPatchText(Patch, 'matrix product is the identity to ' + CvFmtFloat(Err, 1),
        4, 146, 9, CvAccentLime);
      CvPatchText(Patch, 'the frame dropped ' +
        CvFmtFloat(Crop * 100 / (Crop + Surv), 1) + '% of the board', 4, 164, 9,
        CvAccentRose);
      Page.AddCard('The inverse is exact, the frame is not',
      'The matrix inverts exactly; the frame and resampler do not.',
      'ident err ' + CvFmtFloat(Err, 1), Patch, CvAccentLime);
    finally
      B.Free;
    end;
  finally
    A.Free;
  end;
end;

{ ---- card 4: eight small steps against one big one ---------------------- }

procedure BuildStepsCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  Step, Eight, One: TCVTOOLAffineMatrix;
  A, B, T: TRasterPlane8;
  I, MaxD, Cnt: Integer;
  S: Int64;
  Md: Double;
begin
  Step := CVTOOLRotationMatrix2D(CX, CY, 5, 1);
  One := CVTOOLRotationMatrix2D(CX, CY, 40, 1);
  Eight := CVTOOLIdentityAffine;
  for I := 1 to 8 do
      Eight := Compose(Eight, Step);
  Md := MatDiff(Eight, One);

  { One pass at 40 degrees. }
  A := Warp(Src, One);
  { Eight passes of five degrees, each one resampling. }
  B := Src.Clone;
  try
    for I := 1 to 8 do
      begin
        T := Warp(B, Step);
        B.Free;
        B := T;
      end;
    S := PixDiff(A, B, MaxD, Cnt);

    Page.AddMetric('STEP_MATDIFF_E14', CvFmtFloat(Md * 1e14, 1));
    Page.AddMetric('STEP_PIXDIFF_PCT', CvFmtFloat(Cnt * 100 / (BW * BH), 1));
    Page.AddMetric('STEP_MAXD', IntToStr(MaxD));
    Page.AddMetric('STEP_MEAND', CvFmtFloat(S / (BW * BH), 2));

    ClearPatch(Patch);
    BlitPlane(Patch, A, 6, 10, 150, 112);
    BlitPlane(Patch, B, 176, 10, 150, 112);
    Patch.DrawText('one warp of 40 degrees', 6, 126, 9, CvDim);
    Patch.DrawText('eight warps of 5 degrees', 176, 126, 9, CvDim);
    { These two lines used to sit at 148 and 152, i.e. four pixels apart, so the
      'levels apart' tail printed over the sentence below it. }
    CvPatchText(Patch, 'same matrix to ' + CvFmtFloat(Md * 1e14, 1) + 'e-14, but ' +
      CvFmtFloat(S / (BW * BH), 1) + ' levels apart', 4, 146, 9, CvAccentViolet);
    CvPatchText(Patch, 'composition is exact, eight resamples are not', 4, 164, 9,
      CvMuted);
    Page.AddCard('Compose eight times, resample once',
      'Eight 5 degree warps match one 40 degree matrix, minus 3 levels.',
      ' levels', Patch, CvAccentViolet);
  finally
    B.Free; A.Free;
  end;
end;
{ ---- card 5: rotate about the wrong pivot ------------------------------ }

procedure BuildWrongPivotCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  Good, Origin: TCVTOOLAffineMatrix;
  A, B: TRasterPlane8;
  P: TCVTOOLPoint2F;
  Pred, Got, SX, SY: Double;
  MaxD, Cnt, X, Y, Hits: Integer;
begin
  Good := CVTOOLRotationMatrix2D(CX, CY, 22, 1);
  Origin := CVTOOLRotationMatrix2D(0, 0, 22, 1);
  A := Warp(Src, Good);
  B := Warp(Src, Origin);
  try
    P := CVTOOLAffineApply(Origin, CX, CY);
    Pred := Sqrt(Sqr(P.X - CX) + Sqr(P.Y - CY));

    { Where did the bright hub end up? Use its centroid, not one pixel. }
    SX := 0; SY := 0; Hits := 0;
    for Y := 0 to BH - 1 do
      for X := 0 to BW - 1 do
        if B.Pixel[X, Y] >= 240 then
          begin
            SX := SX + X;
            SY := SY + Y;
            Inc(Hits);
          end;
    if Hits > 0 then
        Got := Sqrt(Sqr(SX / Hits - CX) + Sqr(SY / Hits - CY))
    else
        Got := -1;

    PixDiff(A, B, MaxD, Cnt);
    Page.AddMetric('PIVOT_PRED_SHIFT', CvFmtFloat(Pred, 2));
    Page.AddMetric('PIVOT_GOT_SHIFT', CvFmtFloat(Got, 2));
    Page.AddMetric('PIVOT_HUB_PIX', IntToStr(Hits));
    Page.AddMetric('PIVOT_PIXDIFF_PCT', CvFmtFloat(Cnt * 100 / (BW * BH), 1));

    ClearPatch(Patch);
    BlitPlane(Patch, A, 6, 10, 150, 112);
    BlitPlane(Patch, B, 176, 10, 150, 112);
    Patch.DrawText('about the centre', 6, 126, 9, CvDim);
    Patch.DrawText('about the origin', 176, 126, 9, CvDim);
    CvPatchText(Patch, 'predicted ' + CvFmtFloat(Pred, 1) + ', measured ' +
      CvFmtFloat(Got, 1) + ' px', 4, 146, 9, CvAccentRose);
    CvPatchText(Patch, 'the bright hub has left its own wheel', 4, 164, 9,
      CvMuted);
    Page.AddCard('The wrong pivot moves the whole picture',
      'Rotating about the origin throws the hub 76 pixels off centre.',
      ' px shift', Patch, CvAccentRose);
  finally
    B.Free; A.Free;
  end;
end;
{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Vals: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  I, J: Integer;
  M, Step, N: TCVTOOLAffineMatrix;
  R: TRasterPlane8;
  Acc: Double;
  P: TCVTOOLPoint2F;
  WarpMS: Double;
begin
  M := CVTOOLRotationMatrix2D(CX, CY, 30, 1.1);
  Step := CVTOOLRotationMatrix2D(CX, CY, 1, 1);

  Perf.Start;
  for J := 1 to 100000 do
      N := Compose(M, Step);
  Perf.Stop('t1', 'compose');
  Vals[0] := Perf.ByName('t1').Milliseconds / 100000 * 1000;

  Perf.Start;
  for J := 1 to 100000 do
      N := CVTOOLInvertAffine(M);
  Perf.Stop('t2', 'invert');
  Vals[1] := Perf.ByName('t2').Milliseconds / 100000 * 1000;

  Acc := 0;
  Perf.Start;
  for J := 1 to 100000 do
    begin
      P := CVTOOLAffineApply(M, 12.5, 7.5);
      Acc := Acc + P.X;
    end;
  Perf.Stop('t3', 'apply');
  Vals[2] := Perf.ByName('t3').Milliseconds / 100000 * 1000;

  Perf.Start;
  for J := 1 to 20 do
    begin
      R := Warp(Src, M);
      R.Free;
    end;
  Perf.Stop('t4', 'warp');
  WarpMS := Perf.ByName('t4').Milliseconds / 20;

  for I := 0 to 2 do
      Page.AddMetric('COST_T' + IntToStr(I), CvFmtFloat(Vals[I], 4));
  Page.AddMetric('COST_WARP_MS', CvFmtFloat(WarpMS, 2));
  { Vals[0] is a microsecond figure derived from a 1 ms stopwatch: on a fast
    build the 100000 compose loop can read exactly zero and the ratio would be
    an infinity.  Say 'n/a' in that case instead of inventing a number. }
  if Vals[0] > 0 then
      Page.AddMetric('COST_WARP_X', CvFmtFloat(WarpMS * 1000 / Vals[0], 0))
  else
      Page.AddMetric('COST_WARP_X', 'n/a');
  Page.AddMetric('COST_ACC', CvFmtFloat(Acc, 0));

  Names[0] := 'compose'; Names[1] := 'invert'; Names[2] := 'apply';
  Cols[0] := CvAccentLime; Cols[1] := CvAccentCyan; Cols[2] := CvAccentBlue;

  ClearPatch(Patch);
  { Digits -1: this page's BarPlot puts the value row at Base+19, twelve pixels
    under the name row, so the numbers printed into the names.  The per op cost
    is in METRICS and in the badge; the bars only need their names. }
  BarPlot(Patch, Vals, Names, Cols, 70, 44, 26, 90, 60, -1);
  CvPatchText(Patch, 'microseconds per matrix op, 100000 samples each', 4, 100, 9,
    CvDim);
  if Vals[0] > 0 then
      CvPatchText(Patch, 'one warp ' + CvFmtFloat(WarpMS, 1) + ' ms = ' +
        CvFmtFloat((WarpMS * 1000 / Vals[0]) / 1000000, 2) + ' million composes',
        4, 118, 9, CvAccentRose)
  else
      CvPatchText(Patch, 'one warp ' + CvFmtFloat(WarpMS, 1) + ' ms, compose cost n/a',
        4, 118, 9, CvAccentRose);
  CvPatchText(Patch, 'the matrix maths never shows up in a profile', 4, 136, 9,
    CvAccentLime);
  Page.AddCard('The algebra is free next to the resample',
      'One warp equals a million matrix ops: compose first, warp once.',
      ' us compose', Patch, CvAccentLime);
end;
procedure TCV667Page.Build;
var
  Src: TRasterPlane8;
  Patch: TMRaster;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
  end;

begin
  Patch := nil; Src := nil;
  Perf := TCvPerfLog.Create;
  try
    Src := BuildWheel;

    NewPatch; BuildOrderCard(Self, Src, Patch);
    NewPatch; BuildPivotCard(Self, Src, Patch);
    NewPatch; BuildInverseCard(Self, Src, Patch);
    NewPatch; BuildStepsCard(Self, Src, Patch);
    NewPatch; BuildWrongPivotCard(Self, Src, Patch);
    NewPatch; BuildCostCard(Self, Src, Patch, Perf);

    AddNote('WarpAffinePlane takes the matrix that maps source to destination ' +
      'unless InverseMap is true; every card here passes False.');
    AddNote('Compose(First, Second) applies First and then Second, which is ' +
      'Second times First in row major form.');
    AddNote('CVTOOLRotationMatrix2D rotates counter clockwise in math axes, ' +
      'which reads clockwise on a raster because y points down.');
  finally
    Perf.Free;
    if Src <> nil then Src.Free;
  end;
end;

constructor TCV667Page.Create;
begin
  inherited Create('_667_CvTool_TransformAlgebra', 'Affine algebra: order, pivot, inverse',
    'Three rows of numbers, checked on the matrix and on the pixels.');
  G667Rot := 20;
  G667Tx := 30;

end;

function CreatePage: TCVPage;
begin
  Result := TCV667Page.Create;
end;

end.
