unit _634_CvTool_ClahePage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  CLAHE has exactly two knobs, the tile count and the clip limit, so every
  card sweeps one knob and measures the side effect the sweep causes: noise
  amplification, hue drift when the colour wrapper equalises R, G and B
  independently, and the cost of the histogram pass itself. }


{
  Ported from S:\CVTool_Demo\_634_CvTool_Clahe\CV634Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Clahe;

type
  TCV634Page = class(TCVPage)
  private
    { The cards are drawn by standalone helpers, so the live values sit at unit
      level; the fields only mirror them for the report. }
    FTiles: Integer;
    FClip: Integer;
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
  G634Tiles: Integer;
  G634Clip: Integer;

constructor TCV634Page.Create;
begin
  inherited Create('_634_CvTool_Clahe',
    'CLAHE, tile by tile',
    'Two knobs, tiles and clip limit. Each card sweeps one of them and measures ' +
    'what the sweep costs: local contrast, noise, seams, clipping and hue.');
  FTiles := 16;
  FClip := 4;
  G634Tiles := 16;
  G634Clip := 4;
end;

procedure TCV634Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'TILES') then
    begin
      FTiles := EnsureRange(StrToIntDef(V, 16), 2, 32);
      G634Tiles := FTiles;
    end
  else if SameText(Name, 'CLIP') then
    begin
      FClip := EnsureRange(StrToIntDef(V, 4), 1, 32);
      G634Clip := FClip;
    end;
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

{ Nearest stretch of one plane into a square box, framed. }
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

function CropPlane(const Src: TRasterPlane8; const X0, Y0, W, H: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      if (X0 + X < Src.Width) and (Y0 + Y < Src.Height) then
          Result.Pixel[X, Y] := Src.Pixel[X0 + X, Y0 + Y]
      else
          Result.Pixel[X, Y] := 0;
end;

{ Mean and sigma of the destination samples whose source value is below Cut:
  the ink strokes of a page scan. }
procedure InkStats(const Src, Dst: TRasterPlane8; const Cut: Integer;
  out Mean, Sigma: Double; out Count: Int64);
var
  X, Y, V: Integer;
  Sum, SumSq: Double;
begin
  Sum := 0;
  SumSq := 0;
  Count := 0;
  for Y := 0 to Dst.Height - 1 do
    for X := 0 to Dst.Width - 1 do
      if Src.Pixel[X, Y] < Cut then
        begin
          V := Dst.Pixel[X, Y];
          Sum := Sum + V;
          SumSq := SumSq + V * V;
          Inc(Count);
        end;
  if Count > 0 then
    begin
      Mean := Sum / Count;
      Sigma := Sqrt(Max(0, SumSq / Count - Mean * Mean));
    end
  else
    begin
      Mean := 0;
      Sigma := 0;
    end;
end;

function SigmaPlane(const Src: TRasterPlane8; const X0, Y0, W, H: Integer): Double;
var
  X, Y, V, Count: Integer;
  Sum, SumSq: Double;
begin
  Sum := 0;
  SumSq := 0;
  Count := 0;
  for Y := Y0 to Y0 + H - 1 do
    for X := X0 to X0 + W - 1 do
      if (X >= 0) and (X < Src.Width) and (Y >= 0) and (Y < Src.Height) then
        begin
          V := Src.Pixel[X, Y];
          Sum := Sum + V;
          SumSq := SumSq + V * V;
          Inc(Count);
        end;
  if Count <= 1 then
      Result := 0
  else
      Result := Sqrt(Max(0, SumSq / Count - Sqr(Sum / Count)));
end;

{ Same statistics, but only over the columns [X0, X0 + W) and only over the
  samples whose source value is below Cut: the ink of a page scan. }
function InkSigmaRegion(const Src, Dst: TRasterPlane8;
  const X0, W, Cut: Integer): Double;
var
  X, Y, V, Count: Integer;
  Sum, SumSq: Double;
begin
  Sum := 0;
  SumSq := 0;
  Count := 0;
  for Y := 0 to Dst.Height - 1 do
    for X := X0 to Min(Dst.Width, X0 + W) - 1 do
      if Src.Pixel[X, Y] < Cut then
        begin
          V := Dst.Pixel[X, Y];
          Sum := Sum + V;
          SumSq := SumSq + V * V;
          Inc(Count);
        end;
  if Count <= 1 then
      Result := 0
  else
      Result := Sqrt(Max(0, SumSq / Count - Sqr(Sum / Count)));
end;

function ClippedPct(const Src: TRasterPlane8): Double;
var
  X, Y, V, Count, Total: Integer;
begin
  Count := 0;
  Total := 0;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        V := Src.Pixel[X, Y];
        Inc(Total);
        if (V = 0) or (V = 255) then
            Inc(Count);
      end;
  if Total = 0 then
      Result := 0
  else
      Result := Count * 100.0 / Total;
end;

{ Vertical bars with the value printed above each bar. }
procedure BarPlot(const Dst: TMRaster; const Values: array of Double;
  const Names: array of string; const Cols: array of TRColor;
  const Base, Height, FirstX, StepX, BarW: Integer);
var
  I, HH, X, N, VY: Integer;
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
      Dst.DrawText(Names[I], X, Base + 8, 9, CvMuted);
      { The value sits above its bar, but never closer than 26 px to the base:
        on a short bar Base - HH - 13 landed one glyph height above the name
        and the two rows painted into each other. }
      VY := Base - HH - 13;
      if VY > Base - 26 then
          VY := Base - 26;
      Dst.DrawText(CvFmtFloat(Values[I], 2), X, VY, 9, CvDim);
    end;
end;

{ One value per column of Src, plotted into a box. }
procedure PlotColumns(const Dst: TMRaster; const Values: array of Double;
  const BX, BY, BW, BH: Integer; const MinV, MaxV: Double; const Color: TRColor);
var
  I, N, PX, PY, PrevX, PrevY: Integer;
  T: Double;
begin
  N := Length(Values);
  if (N < 2) or (MaxV <= MinV) then
      Exit;
  PrevX := BX;
  PrevY := BY + BH - 1;
  for I := 0 to N - 1 do
    begin
      T := (Values[I] - MinV) / (MaxV - MinV);
      if T < 0 then T := 0;
      if T > 1 then T := 1;
      PX := BX + Round(I * (BW - 1) / (N - 1));
      PY := BY + BH - 1 - Round(T * (BH - 1));
      PutLine(Dst, PrevX, PrevY, PX, PY, Color);
      PrevX := PX;
      PrevY := PY;
    end;
end;

{ Hue in degrees, or -1 when the pixel is too dark or too grey to have one. }
function HueOf(const R, G, B: Integer): Double;
var
  MaxC, MinC, D: Integer;
  H: Double;
begin
  MaxC := Max(R, Max(G, B));
  MinC := Min(R, Min(G, B));
  D := MaxC - MinC;
  if (MaxC < 40) or (D * 5 < MaxC) then
    begin
      Result := -1;
      Exit;
    end;
  if MaxC = R then
      H := 60 * ((G - B) / D)
  else if MaxC = G then
      H := 60 * (2 + (B - R) / D)
  else
      H := 60 * (4 + (R - G) / D);
  if H < 0 then
      H := H + 360;
  Result := H;
end;

{ Mean absolute hue change over the pixels that have a hue in both images. }
function MeanHueShift(const A, B: TMRaster): Double;
var
  X, Y, Sum, Cnt, D: Integer;
  RA, GA, BA, RB, GB, BB: Integer;
  HA, HB: Double;
begin
  Sum := 0;
  Cnt := 0;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      begin
        RA := TRColorEntry(A.Pixel[X, Y]).R;
        GA := TRColorEntry(A.Pixel[X, Y]).G;
        BA := TRColorEntry(A.Pixel[X, Y]).B;
        RB := TRColorEntry(B.Pixel[X, Y]).R;
        GB := TRColorEntry(B.Pixel[X, Y]).G;
        BB := TRColorEntry(B.Pixel[X, Y]).B;
        HA := HueOf(RA, GA, BA);
        HB := HueOf(RB, GB, BB);
        if (HA >= 0) and (HB >= 0) then
          begin
            D := Round(Abs(HA - HB));
            if D > 180 then
                D := 360 - D;
            Inc(Sum, D);
            Inc(Cnt);
          end;
      end;
  if Cnt = 0 then
      Result := 0
  else
      Result := Sum / Cnt;
end;

{ ---- card 1: the tile count -------------------------------------------- }

procedure BuildTilesCard(const Page: TCVPage; const DocPlane: TRasterPlane8;
  const Patch: TMRaster);
var
  Base, P1, P4, P8, P16: TRasterPlane8;
  M, S1, S4, S8, S16: Double;
  N: Int64;
begin
  Base := CropPlane(DocPlane, 220, 140, 256, 256);
  P1 := nil; P4 := nil; P8 := nil; P16 := nil;
  try
    P1 := CLAHEPlane(Base, 0, 1, 1);
    P4 := CLAHEPlane(Base, 2, 4, 4);
    P8 := CLAHEPlane(Base, 2, 8, 8);
    P16 := CLAHEPlane(Base, 2, G634Tiles, G634Tiles);

    BlankRaster(Patch);
    BlitScale(Patch, Base, 4, 26, 78, 78);
    BlitScale(Patch, P1, 86, 26, 78, 78);
    BlitScale(Patch, P4, 168, 26, 78, 78);
    BlitScale(Patch, P16, 250, 26, 78, 78);
    Patch.DrawText('source crop', 4, 8, 9, CvMuted);
    Patch.DrawText('1x1 global', 86, 8, 9, CvMuted);
    Patch.DrawText('4x4', 168, 8, 9, CvMuted);
    Patch.DrawText(IntToStr(G634Tiles) + 'x' + IntToStr(G634Tiles), 250, 8, 9, CvMuted);

    InkStats(Base, P1, 128, M, S1, N);
    InkStats(Base, P4, 128, M, S4, N);
    InkStats(Base, P8, 128, M, S8, N);
    InkStats(Base, P16, 128, M, S16, N);
    Page.AddMetric('INK_SIGMA_1X1', CvFmtFloat(S1, 2));
    Page.AddMetric('INK_SIGMA_4X4', CvFmtFloat(S4, 2));
    Page.AddMetric('INK_SIGMA_8X8', CvFmtFloat(S8, 2));
    Page.AddMetric('INK_SIGMA_FINE', CvFmtFloat(S16, 2));
    Page.AddMetric('INK_PIXELS', IntToStr(N));

    { This page's patch is 336x172, so the last usable caption row is 154.  The
      sigma numbers do not fit one line (51 characters), so the label moved onto
      its own row and the numbers got the row under it. }
    CvPatchText(Patch, 'ink sigma, pixels darker than 128:',
      4, 110, 9, CvDim);
    CvPatchText(Patch, '1x1 ' + CvFmtFloat(S1, 2) + '  4x4 ' + CvFmtFloat(S4, 2) +
      '  8x8 ' + CvFmtFloat(S8, 2) + '  16x16 ' + CvFmtFloat(S16, 2), 4, 128, 9,
      CvAccentCyan);
    CvPatchText(Patch, 'one histogram per patch, so the gain is local', 4, 146, 9,
      CvDim);
    Page.AddCard('Tiles decide how local the equalisation is',
      'One tile is global HE; a ' + IntToStr(G634Tiles) + 'x' + IntToStr(G634Tiles) +
      ' grid lifts the ink contrast furthest.',
      CvFmtFloat(S1, 2) + ' to ' + CvFmtFloat(S16, 2), Patch, CvAccentBlue);
    Page.AddCardParam(Page.CardCount - 1, 'TILES', IntToStr(G634Tiles));
  finally
    if P16 <> nil then P16.Free;
    if P8 <> nil then P8.Free;
    if P4 <> nil then P4.Free;
    if P1 <> nil then P1.Free;
    Base.Free;
  end;
end;

{ ---- card 2: the clip limit -------------------------------------------- }

procedure BuildClipCard(const Page: TCVPage; const Patch: TMRaster);
var
  Flat, C1, C4, C16, C0: TRasterPlane8;
  X, Y, Rnd: Integer;
  Values: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
begin
  Flat := TRasterPlane8.Create;
  Flat.SetSize(128, 128, 0);
  Rnd := 12345;
  for Y := 0 to 127 do
    for X := 0 to 127 do
      begin
        Rnd := (Rnd * 1103515245 + 12345) and $7FFFFFFF;
        Flat.Pixel[X, Y] := Byte(125 + ((Rnd shr 16) mod 7));
      end;
  C1 := nil; C4 := nil; C16 := nil; C0 := nil;
  try
    C1 := CLAHEPlane(Flat, 1, 8, 8);
    C4 := CLAHEPlane(Flat, G634Clip, 8, 8);
    C16 := CLAHEPlane(Flat, 16, 8, 8);
    C0 := CLAHEPlane(Flat, 0, 8, 8);

    Values[0] := SigmaPlane(Flat, 16, 16, 96, 96);
    Values[1] := SigmaPlane(C1, 16, 16, 96, 96);
    Values[2] := SigmaPlane(C4, 16, 16, 96, 96);
    Values[3] := SigmaPlane(C16, 16, 16, 96, 96);
    Page.AddMetric('NOISE_SIGMA_IN', CvFmtFloat(Values[0], 2));
    Page.AddMetric('NOISE_SIGMA_CLIP1', CvFmtFloat(Values[1], 2));
    Page.AddMetric('NOISE_SIGMA_CLIPMID', CvFmtFloat(Values[2], 2));
    Page.AddMetric('NOISE_SIGMA_CLIP16', CvFmtFloat(Values[3], 2));
    Page.AddMetric('NOISE_SIGMA_NOCLIP', CvFmtFloat(SigmaPlane(C0, 16, 16, 96, 96), 2));

    Names[0] := 'input'; Names[1] := 'clip 1'; Names[2] := 'clip ' + IntToStr(G634Clip);
    Names[3] := 'clip 16';
    Cols[0] := CvAccentRose; Cols[1] := CvAccentBlue;
    Cols[2] := CvAccentCyan; Cols[3] := CvAccentLime;

    BlankRaster(Patch);
    BarPlot(Patch, Values, Names, Cols, 124, 76, 30, 78, 46);
    { Two context lines at the top, one result line under the bar names at 132:
      152 is the next free row. }
    CvPatchText(Patch, 'flat 128 with +0..6 noise, 8x8 tiles', 4, 8, 9, CvMuted);
    CvPatchText(Patch, 'sigma inside a 96 px window', 4, 26, 9, CvDim);
    CvPatchText(Patch, 'clip 0, no clipping, reaches ' + CvFmtFloat(SigmaPlane(C0, 16, 16, 96, 96), 2),
      4, 152, 9, CvDim);
    Page.AddCard('The clip limit is what keeps noise down',
      'A flat patch carries no contrast, so every clip factor stretches noise; ' +
      'the limit decides by how much.',
      CvFmtFloat(Values[1], 2) + ' to ' + CvFmtFloat(Values[3], 2), Patch, CvAccentCyan);
    Page.AddCardParam(Page.CardCount - 1, 'CLIP', IntToStr(G634Clip));
  finally
    if C0 <> nil then C0.Free;
    if C16 <> nil then C16.Free;
    if C4 <> nil then C4.Free;
    if C1 <> nil then C1.Free;
    Flat.Free;
  end;
end;

{ ---- card 3: interpolation leaves no seams ----------------------------- }

procedure BuildSeamCard(const Page: TCVPage; const Patch: TMRaster);
var
  Ramp, Outp: TRasterPlane8;
  ColMean, Smooth: array of Double;
  X, Y, V, I, K, WSum, WCnt, BoundarySum, InteriorSum, BoundaryCnt, InteriorCnt: Integer;
  MaxJump, BoundaryMean: Double;
begin
  Ramp := TRasterPlane8.Create;
  Ramp.SetSize(256, 256, 0);
  for Y := 0 to 255 do
    for X := 0 to 255 do
        Ramp.Pixel[X, Y] := Byte(40 + X * 175 div 255);
  Outp := nil;
  try
    Outp := CLAHEPlane(Ramp, 2, 8, 8);

    SetLength(ColMean, 255);
    for X := 0 to 254 do
      begin
        V := 0;
        for Y := 0 to 255 do
            V := V + Abs(Outp.Pixel[X + 1, Y] - Outp.Pixel[X, Y]);
        ColMean[X] := V / 256;
      end;

    { A single column difference is quantised to 0/1/2, so the raw series is
      noisy by construction; a 5 column mean is what shows a step. }
    SetLength(Smooth, 255);
    for I := 0 to 254 do
      begin
        WSum := 0;
        WCnt := 0;
        for K := I - 2 to I + 2 do
          if (K >= 0) and (K <= 254) then
            begin
              WSum := WSum + Round(ColMean[K]);
              Inc(WCnt);
            end;
        Smooth[I] := WSum / Max(1, WCnt);
      end;

    { An 8x8 grid on 256 px puts a tile edge every 32 columns. A nearest tile
      lookup would jump there; bilinear interpolation must not. }
    BoundarySum := 0; BoundaryCnt := 0;
    InteriorSum := 0; InteriorCnt := 0;
    MaxJump := 0;
    for X := 1 to 254 do
      if (X mod 32) = 0 then
        begin
          if Smooth[X] > MaxJump then
              MaxJump := Smooth[X];
          BoundarySum := BoundarySum + Round(Smooth[X]);
          Inc(BoundaryCnt);
        end
      else
        begin
          InteriorSum := InteriorSum + Round(Smooth[X]);
          Inc(InteriorCnt);
        end;
    BoundaryMean := BoundarySum / Max(1, BoundaryCnt);
    Page.AddMetric('SEAM_MEAN_JUMP', CvFmtFloat(BoundaryMean, 2));
    Page.AddMetric('INTERIOR_MEAN_JUMP', CvFmtFloat(InteriorSum / Max(1, InteriorCnt), 2));
    Page.AddMetric('SEAM_MAX_JUMP', CvFmtFloat(MaxJump, 2));
    Page.AddMetric('SEAM_RATIO', CvFmtFloat(BoundaryMean / Max(0.01,
      InteriorSum / Max(1, InteriorCnt)), 3));

    BlankRaster(Patch);
    PlotColumns(Patch, Smooth, 4, 30, 328, 92, 0, 2.0, CvAccentLime);
    Patch.DrawText('5 column mean of |I(x+1)-I(x)|', 4, 10, 9, CvMuted);
    CvPatchText(Patch, 'tile edges at 32, 64, ... must not step the curve', 4, 128,
      9, CvDim);
    CvPatchText(Patch, 'ramp, clip 2: boundary ' +
      CvFmtFloat(BoundaryMean, 2) + ' vs interior ' +
      CvFmtFloat(InteriorSum / Max(1, InteriorCnt), 2), 4, 146, 9, CvDim);
    Page.AddCard('Tiles are interpolated, so no seams appear',
      'A linear ramp equalised per tile: the column difference stays flat across edges.',
      'ratio ' + CvFmtFloat(BoundaryMean / Max(0.01, InteriorSum / Max(1, InteriorCnt)), 2),
      Patch, CvAccentLime);
  finally
    if Outp <> nil then Outp.Free;
    Ramp.Free;
  end;
end;

{ ---- card 4: global HE versus CLAHE under a light ramp ----------------- }

procedure BuildRampCard(const Page: TCVPage; const DocPlane: TRasterPlane8;
  const Patch: TMRaster);
var
  Scene, G, C: TRasterPlane8;
  X, Y, V: Integer;
  Lit: Double;
  InkIn, InkGlobal, InkClahe: Double;
begin
  { A page scan under a light falloff: the same paper and ink, lit from 30% on
    the left to 100% on the right. }
  Scene := TRasterPlane8.Create;
  Scene.SetSize(240, 240, 0);
  for Y := 0 to 239 do
    for X := 0 to 239 do
      begin
        Lit := 0.30 + 0.70 * X / 239;
        V := DocPlane.Pixel[200 + X, 120 + Y];
        Scene.Pixel[X, Y] := Byte(Min(255, Round(V * Lit)));
      end;
  G := nil; C := nil;
  try
    G := CLAHEPlane(Scene, 0, 1, 1);
    C := CLAHEPlane(Scene, 2, 8, 8);

    InkIn := InkSigmaRegion(Scene, Scene, 0, 80, 60);
    InkGlobal := InkSigmaRegion(Scene, G, 0, 80, 60);
    InkClahe := InkSigmaRegion(Scene, C, 0, 80, 60);
    Page.AddMetric('INK_SIGMA_DARK_IN', CvFmtFloat(InkIn, 2));
    Page.AddMetric('INK_SIGMA_DARK_GLOBAL', CvFmtFloat(InkGlobal, 2));
    Page.AddMetric('INK_SIGMA_DARK_CLAHE', CvFmtFloat(InkClahe, 2));
    Page.AddMetric('CLIPPED_PCT_GLOBAL', CvFmtFloat(ClippedPct(G), 1));
    Page.AddMetric('CLIPPED_PCT_CLAHE', CvFmtFloat(ClippedPct(C), 1));

    BlankRaster(Patch);
    BlitScale(Patch, Scene, 4, 26, 104, 104);
    BlitScale(Patch, G, 116, 26, 104, 104);
    BlitScale(Patch, C, 228, 26, 104, 104);
    Patch.DrawText('light 30..100%', 4, 8, 9, CvMuted);
    Patch.DrawText('global HE, 1x1', 116, 8, 9, CvMuted);
    Patch.DrawText('CLAHE 8x8 clip 2', 228, 8, 9, CvMuted);
    CvPatchText(Patch, 'ink sigma in the dark third: ' + CvFmtFloat(InkIn, 1) + ' / ' +
      CvFmtFloat(InkGlobal, 1) + ' / ' + CvFmtFloat(InkClahe, 1), 4, 134, 9, CvAccentCyan);
    CvPatchText(Patch, 'one global LUT spends its range on the bright paper,', 4, 152,
      9, CvDim);
    Page.AddCard('Global HE gives the dark third one shared LUT',
      'The same page under a 30..100% light falloff: CLAHE restores the ink ' +
      'contrast that one global mapping cannot.',
      CvFmtFloat(InkGlobal, 1) + ' vs ' + CvFmtFloat(InkClahe, 1) + ' sigma',
      Patch, CvAccentViolet);
  finally
    if C <> nil then C.Free;
    if G <> nil then G.Free;
    Scene.Free;
  end;
end;

{ ---- card 5: per channel equalisation drifts hue ----------------------- }

procedure BuildHueCard(const Page: TCVPage; const Lena: TMRaster; const Patch: TMRaster);
var
  Luma, LumaOut, DiffMap: TRasterPlane8;
  Tmp, ChanOut, LumaRaster: TMRaster;
  X, Y, L0, L1, V: Integer;
  Ratio: Double;
  DriftChan, DriftLuma: Double;
begin
  Luma := nil; LumaOut := nil; DiffMap := nil; ChanOut := nil;
  Tmp := TMRaster.Create;
  LumaRaster := TMRaster.Create;
  try
    Tmp.SetSize(256, 256, RColor(0, 0, 0));
    for Y := 0 to 255 do
      for X := 0 to 255 do
          Tmp.Pixel[X, Y] := Lena.Pixel[X + 128, Y + 128];

    ChanOut := CLAHERaster(Tmp, 2, 8, 8);
    Luma := TRasterPlane8.Create;
    Luma.BuildFromRaster(Tmp, gmAverage);
    LumaOut := CLAHEPlane(Luma, 2, 8, 8);

    { Luma preserving: scale each pixel by newL/oldL so the channel ratios
      survive. That is what a Lab-L CLAHE does, done by hand here. }
    LumaRaster.SetSize(256, 256, RColor(0, 0, 0));
    for Y := 0 to 255 do
      for X := 0 to 255 do
        begin
          L0 := Luma.Pixel[X, Y];
          L1 := LumaOut.Pixel[X, Y];
          if L0 <= 0 then
              Ratio := 1
          else
              Ratio := L1 / L0;
          LumaRaster.Pixel[X, Y] := RColor(
            Byte(Min(255, Round(TRColorEntry(Tmp.Pixel[X, Y]).R * Ratio))),
            Byte(Min(255, Round(TRColorEntry(Tmp.Pixel[X, Y]).G * Ratio))),
            Byte(Min(255, Round(TRColorEntry(Tmp.Pixel[X, Y]).B * Ratio))));
        end;

    DriftChan := MeanHueShift(Tmp, ChanOut);
    DriftLuma := MeanHueShift(Tmp, LumaRaster);
    Page.AddMetric('HUE_DRIFT_PER_CHANNEL', CvFmtFloat(DriftChan, 2));
    Page.AddMetric('HUE_DRIFT_LUMA', CvFmtFloat(DriftLuma, 2));

    DiffMap := TRasterPlane8.Create;
    DiffMap.SetSize(256, 256, 0);
    for Y := 0 to 255 do
      for X := 0 to 255 do
        begin
          V := Abs(TRColorEntry(ChanOut.Pixel[X, Y]).R - TRColorEntry(Tmp.Pixel[X, Y]).R) +
            Abs(TRColorEntry(ChanOut.Pixel[X, Y]).G - TRColorEntry(Tmp.Pixel[X, Y]).G) +
            Abs(TRColorEntry(ChanOut.Pixel[X, Y]).B - TRColorEntry(Tmp.Pixel[X, Y]).B);
          DiffMap.Pixel[X, Y] := Byte(Min(255, V div 2));
        end;

    BlankRaster(Patch);
    BlitScale(Patch, DiffMap, 4, 26, 104, 104);
    Patch.DrawText('sum |dRGB| / 2, per channel', 4, 8, 9, CvMuted);
    Patch.DrawText('8x8 tiles, clip 2', 226, 8, 9, CvMuted);
    { The image ends at 130; the two drift lines go at 136 and 154 so they do not
      touch each other or the crops. }
    CvPatchText(Patch, 'per channel drift ' + CvFmtFloat(DriftChan, 1) + ' deg', 4, 136, 9, CvAccentRose);
    CvPatchText(Patch, 'luma path drift ' + CvFmtFloat(DriftLuma, 1) + ' deg', 4, 154, 9, CvAccentLime);
    
    Page.AddCard('Equalising R, G, B separately shifts hue',
      'The colour wrapper runs the plane routine three times; a luma pass keeps ' +
      'the channel ratios and the hue.',
      CvFmtFloat(DriftChan, 1) + ' vs ' + CvFmtFloat(DriftLuma, 1) + ' deg',
      Patch, CvAccentRose);
  finally
    if DiffMap <> nil then DiffMap.Free;
    if LumaOut <> nil then LumaOut.Free;
    if Luma <> nil then Luma.Free;
    if ChanOut <> nil then ChanOut.Free;
    LumaRaster.Free;
    Tmp.Free;
  end;
end;

{ ---- card 6: what the tile count costs --------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Lena: TMRaster; const Patch: TMRaster);
var
  Full, P: TRasterPlane8;
  L1, L2, L3, L4: TCvPerfLog;
  I, Iters: Integer;
  MS1, MS2, MS3, MS4: Double;
  Values: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
begin
  Full := nil; P := nil;
  L1 := TCvPerfLog.Create; L2 := TCvPerfLog.Create;
  L3 := TCvPerfLog.Create; L4 := TCvPerfLog.Create;
  try
    Full := TRasterPlane8.Create;
    Full.BuildFromRaster(Lena, gmAverage);
    Iters := 10;

    { One warm up call: the first CLAHE allocation faults in pages and would
      otherwise be charged to the 1x1 block only. }
    P := CLAHEPlane(Full, 2, 8, 8);
    P.Free;
    P := nil;

    { The blocks run from the fastest grid to the slowest one: if the single
      tile case is still last and still the slowest, the difference is real. }
    L3.Start;
    for I := 1 to Iters do
      begin
        P := CLAHEPlane(Full, 2, 8, 8);
        P.Free;
        P := nil;
      end;
    L3.Stop('t8', '8x8');
    MS3 := L3.TotalMS / Iters;

    L2.Start;
    for I := 1 to Iters do
      begin
        P := CLAHEPlane(Full, 2, 4, 4);
        P.Free;
        P := nil;
      end;
    L2.Stop('t4', '4x4');
    MS2 := L2.TotalMS / Iters;

    L4.Start;
    for I := 1 to Iters do
      begin
        P := CLAHEPlane(Full, 2, 16, 16);
        P.Free;
        P := nil;
      end;
    L4.Stop('t16', '16x16');
    MS4 := L4.TotalMS / Iters;

    L1.Start;
    for I := 1 to Iters do
      begin
        P := CLAHEPlane(Full, 2, 1, 1);
        P.Free;
        P := nil;
      end;
    L1.Stop('t1', '1x1');
    MS1 := L1.TotalMS / Iters;

    Page.AddMetric('COST_TILES_1', CvFmtFloat(MS1, 2));
    Page.AddMetric('COST_TILES_4', CvFmtFloat(MS2, 2));
    Page.AddMetric('COST_TILES_8', CvFmtFloat(MS3, 2));
    Page.AddMetric('COST_TILES_16', CvFmtFloat(MS4, 2));

    Values[0] := MS1; Values[1] := MS2; Values[2] := MS3; Values[3] := MS4;
    Names[0] := '1x1'; Names[1] := '4x4'; Names[2] := '8x8'; Names[3] := '16x16';
    Cols[0] := CvAccentBlue; Cols[1] := CvAccentCyan;
    Cols[2] := CvAccentGreen; Cols[3] := CvAccentLime;

    BlankRaster(Patch);
    { Base 100 leaves the names at 108..126, so both captions fit above 154. }
    BarPlot(Patch, Values, Names, Cols, 100, 84, 30, 78, 46);
    CvPatchText(Patch, 'ms per call on 512 sq, 10 calls averaged', 4, 134, 9, CvDim);
    CvPatchText(Patch, 'one tile is the outlier; 4x4 up is flat near ' + CvFmtFloat(MS3, 1), 4, 152, 9, CvDim);
    Page.AddCard('A finer grid is not more expensive',
      'Measured 8x8 first to keep warm up off the single tile: 1x1 is the slowest ' +
      'of the four, 4x4 up is flat.',
      CvFmtFloat(MS1, 2) + ' vs ' + CvFmtFloat(MS3, 2) + ' ms', Patch, CvAccentBlue);
  finally
    L4.Free; L3.Free; L2.Free; L1.Free;
    if P <> nil then P.Free;
    if Full <> nil then Full.Free;
  end;
end;

{ ---- page -------------------------------------------------------------- }

procedure TCV634Page.Build;
var
  Patch: TMRaster;
  Doc, Lena: TMRaster;
  DocPlane: TRasterPlane8;
begin
  Doc := CvLoadImage('cvtool_doc.png');
  Lena := CvLoadImage('cvtool_lena.png');
  DocPlane := TRasterPlane8.Create;
  try
    DocPlane.BuildFromRaster(Doc, gmAverage);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BuildTilesCard(Self, DocPlane, Patch);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BuildClipCard(Self, Patch);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BuildSeamCard(Self, Patch);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BuildRampCard(Self, DocPlane, Patch);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BuildHueCard(Self, Lena, Patch);

    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
    BuildCostCard(Self, Lena, Patch);
  finally
    DocPlane.Free;
    Lena.Free;
    Doc.Free;
  end;

  AddNote('CLAHEPlane takes (ClipLimit, TilesX, TilesY): ClipLimit <= 0 disables clipping and both tile counts must be at least 1.');
  AddNote('The clip limit is a multiple of the mean bin count of the tile, so the same number cuts different absolute heights at different tile sizes.');
  AddNote('CLAHERaster runs the plane routine on R, G and B independently and keeps alpha, so saturated colours drift in hue; the luma path on card 5 is what a Lab-L CLAHE would do.');
end;

function CreatePage: TCVPage;
begin
  Result := TCV634Page.Create;
end;

end.
