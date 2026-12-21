unit _275_KMeansPaletteLabScene;

{
  Render_Demo 275 - K-Means Palette Lab: the scene.

  Ported from S:\Render_Demo\_275_KMeansPaletteLab\_275_KMeansPaletteLabFrm.pas
  (TDemoPaletteLab).

  A 160 x 160 test raster (smooth gradients, three hard edged discs, one bright
  bar, a small noise floor) is colour quantised with Z.Learn.KM: k-means++ over
  the RGB triples of every second pixel, then a 32 x 32 x 32 nearest-centre
  lookup table so the full image costs one table read per pixel instead of a
  k-way distance scan.

  Sixteen palette cells sorted by pixel share, the measured PSNR / MSE / bits per
  pixel, and an eight bin histogram of the maximum channel error per pixel.

  Port note: the Delphi build converted every raster to a TBitmap before drawing
  (MemoryBitmapToBitmap).  Here the rasters are drawn directly - the LCL OpenGL
  backend accepts a TMRaster - so that bridge and its copy are gone.  The
  palette is rebuilt only when K or the restart count changes.

  Live: COLOURS, RESTARTS.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.Learn.KM,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoPaletteLab = class(TDemoScene)
  private
    FSrc: TMRaster;
    FQnt: TMRaster;
    FPalR, FPalG, FPalB, FPalCount: array of Integer;
    FMSE, FPSNR, FBpp: Double;
    FStatus: ShortInt;
    FBuildMs, FClusterMs: Double;
    FHist: array [0 .. 7] of Integer;
    FCacheK, FCacheRestarts: Integer;
    FInited: Boolean;
    procedure BuildSource;
    procedure EnsurePalette(K, Restarts: Integer);
    procedure DrawImagePanel(D: TDrawEngine; const R: TDERect; APic: TMRaster;
      const ATitle, ANote, AFoot: string);
    procedure DrawPalettePanel(D: TDrawEngine; const R: TDERect);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewPaletteScene: TDemoScene;

implementation

const
  PANEL_TOP = 222;
  IMG_W = 160;
  IMG_H = 160;
  MAX_K = 16;

function PalHash(A, B: Integer): Double;
var
  H: Int64;
begin
  H := (Int64(A) * 73856093) xor (Int64(B) * 19349663);
  H := (H xor (H shr 12)) * 1274126177;
  H := H xor (H shr 16);
  Result := (H and $FFFFFF) / $1000000;
end;

constructor TDemoPaletteLab.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '51_k_means_palette_lab';
  Meta.Title := 'K-Means Palette Lab';
  Meta.Subtitle := 'colour quantisation driven by Z.Learn.KM, measured in PSNR';
  Meta.Description := 'KMeansCluster over RGB samples: palette centres, quantised raster, MSE, PSNR, bits per pixel.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'COLOURS', 2.0, 16.0, 8.0, '');
  SetLiveParamSpec(1, 'RESTARTS', 1.0, 4.0, 2.0, '');
end;

destructor TDemoPaletteLab.Destroy;
begin
  FreeAndNil(FSrc);
  FreeAndNil(FQnt);
  inherited Destroy;
end;

{ A test image with smooth gradients plus hard edged shapes: gradients expose
  banding, hard edges expose colour bleeding, and the noise floor keeps MSE away
  from zero.  Fixed by hash, so every run quantises the same pixels. }
procedure TDemoPaletteLab.BuildSource;
var
  X, Y: Integer;
  U, V, N, Dist: Double;
  R, G, B: Byte;
begin
  if FSrc <> nil then
      Exit;
  FSrc := TMRaster.Create;
  FSrc.SetSize(IMG_W, IMG_H, RColor(12, 18, 28, 255));
  for Y := 0 to IMG_H - 1 do
    for X := 0 to IMG_W - 1 do
      begin
        U := X / (IMG_W - 1);
        V := Y / (IMG_H - 1);
        N := (PalHash(X, Y) - 0.5) * 10;
        R := Byte(Round(Min(255, Max(0, 32 + 44 * U + N))));
        G := Byte(Round(Min(255, Max(0, 58 + 120 * V + N))));
        B := Byte(Round(Min(255, Max(0, 108 + 88 * (1 - U) + N))));

        Dist := Sqrt(Sqr(U - 0.28) + Sqr(V - 0.30));
        if Dist < 0.16 then
          begin
            R := 236;
            G := 122;
            B := 64;
          end;
        Dist := Sqrt(Sqr(U - 0.74) + Sqr(V - 0.34));
        if Dist < 0.125 then
          begin
            R := 78;
            G := 202;
            B := 152;
          end;
        Dist := Sqrt(Sqr(U - 0.54) + Sqr(V - 0.76));
        if Dist < 0.145 then
          begin
            R := 96;
            G := 112;
            B := 232;
          end;
        if (V > 0.55) and (V < 0.60) and (U > 0.10) and (U < 0.90) then
          begin
            R := 238;
            G := 234;
            B := 218;
          end;

        FSrc.Pixel[X, Y] := RColor(R, G, B, 255);
      end;
end;

procedure TDemoPaletteLab.EnsurePalette(K, Restarts: Integer);
var
  Samples: TKMFloat2DArray;
  KArray: TKMFloat2DArray;
  KIndex: TKMIntegerArray;
  X, Y, I, J, BestIdx, N, Cr, Cg, Cb, Bin: Integer;
  R0, G0, B0, R1, G1, B1: Byte;
  Best, SumSq, Diff, MaxDiff: Double;
  LU: array of Byte;
  Watch, WatchCluster: Double;
  TmpI: Integer;
begin
  if FInited and (K = FCacheK) and (Restarts = FCacheRestarts) then
      Exit;

  BuildSource;
  Watch := PerfMs;

  { Every second pixel in both axes is enough to find the centres; the full
    image is still quantised against those centres below. }
  N := 0;
  SetLength(Samples, (IMG_W div 2) * (IMG_H div 2));
  for Y := 0 to (IMG_H div 2) - 1 do
    for X := 0 to (IMG_W div 2) - 1 do
      begin
        SetLength(Samples[N], 3);
        R0 := FSrc.PixelRed[X * 2, Y * 2];
        G0 := FSrc.PixelGreen[X * 2, Y * 2];
        B0 := FSrc.PixelBlue[X * 2, Y * 2];
        Samples[N][0] := R0;
        Samples[N][1] := G0;
        Samples[N][2] := B0;
        Inc(N);
      end;
  SetLength(Samples, N);

  WatchCluster := PerfMs;
  FStatus := KMeansCluster(Samples, 3, K, Restarts, KArray, KIndex);
  FClusterMs := PerfMs - WatchCluster;

  { Palette in display order: largest cluster first. }
  SetLength(FPalR, K);
  SetLength(FPalG, K);
  SetLength(FPalB, K);
  SetLength(FPalCount, K);
  for I := 0 to K - 1 do
    begin
      FPalR[I] := Round(KArray[0][I]);
      FPalG[I] := Round(KArray[1][I]);
      FPalB[I] := Round(KArray[2][I]);
      FPalCount[I] := 0;
    end;

  FreeAndNil(FQnt);
  FQnt := TMRaster.Create;
  FQnt.SetSize(IMG_W, IMG_H, RColor(12, 18, 28, 255));

  { Nearest-centre lookup on a 32 x 32 x 32 RGB lattice: 32768 entries computed
    once, then every pixel is one table read instead of a k-way distance scan.
    Eight levels per step is fine enough that the assignment is exact here. }
  SetLength(LU, 32768);
  for Cr := 0 to 31 do
    for Cg := 0 to 31 do
      for Cb := 0 to 31 do
        begin
          BestIdx := 0;
          Best := 1.0e30;
          R0 := Cr * 8 + 4;
          G0 := Cg * 8 + 4;
          B0 := Cb * 8 + 4;
          for J := 0 to K - 1 do
            begin
              Diff := Sqr(R0 - FPalR[J]) + Sqr(G0 - FPalG[J]) + Sqr(B0 - FPalB[J]);
              if Diff < Best then
                begin
                  Best := Diff;
                  BestIdx := J;
                end;
            end;
          LU[(Cr shl 10) or (Cg shl 5) or Cb] := BestIdx;
        end;

  SumSq := 0;
  FillChar(FHist, SizeOf(FHist), 0);
  for Y := 0 to IMG_H - 1 do
    for X := 0 to IMG_W - 1 do
      begin
        R0 := FSrc.PixelRed[X, Y];
        G0 := FSrc.PixelGreen[X, Y];
        B0 := FSrc.PixelBlue[X, Y];
        BestIdx := LU[((R0 shr 3) shl 10) or ((G0 shr 3) shl 5) or (B0 shr 3)];
        Inc(FPalCount[BestIdx]);
        R1 := Byte(FPalR[BestIdx]);
        G1 := Byte(FPalG[BestIdx]);
        B1 := Byte(FPalB[BestIdx]);
        FQnt.Pixel[X, Y] := RColor(R1, G1, B1, 255);

        SumSq := SumSq + Sqr(R0 - R1) + Sqr(G0 - G1) + Sqr(B0 - B1);
        MaxDiff := Abs(R0 - R1);
        if Abs(G0 - G1) > MaxDiff then
            MaxDiff := Abs(G0 - G1);
        if Abs(B0 - B1) > MaxDiff then
            MaxDiff := Abs(B0 - B1);
        Bin := Min(7, Round(MaxDiff) div 8);
        Inc(FHist[Bin]);
      end;

  FMSE := SumSq / (IMG_W * IMG_H * 3);
  if FMSE <= 0.0001 then
      FPSNR := 99.0
  else
      FPSNR := 10 * Log10(255 * 255 / FMSE);
  if K > 1 then
      FBpp := Log2(K)
  else
      FBpp := 0;

  { Sort the palette by cluster size, largest first. }
  for I := 0 to K - 2 do
    for J := I + 1 to K - 1 do
      if FPalCount[J] > FPalCount[I] then
        begin
          TmpI := FPalR[I];
          FPalR[I] := FPalR[J];
          FPalR[J] := TmpI;
          TmpI := FPalG[I];
          FPalG[I] := FPalG[J];
          FPalG[J] := TmpI;
          TmpI := FPalB[I];
          FPalB[I] := FPalB[J];
          FPalB[J] := TmpI;
          TmpI := FPalCount[I];
          FPalCount[I] := FPalCount[J];
          FPalCount[J] := TmpI;
        end;

  FBuildMs := PerfMs - Watch;
  FCacheK := K;
  FCacheRestarts := Restarts;
  FInited := True;
end;

procedure TDemoPaletteLab.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  ColW, Gap, X, Y, H: Single;
  K, Restarts: Integer;
begin
  K := Round(Ctx.LiveParam[0]);
  Restarts := Round(Ctx.LiveParam[1]);
  EnsurePalette(K, Restarts);

  DrawHeader(D, Ctx, 'LEARNING  /  08', 'K-Means Palette Lab',
    'k-means++ centres over RGB  /  quantised raster  /  PSNR and bits per pixel');

  Gap := 16;
  ColW := (Ctx.Width - 62 - 62 - 2 * Gap) / 3;
  Y := PANEL_TOP;
  H := Ctx.Height - 92;

  X := 62;
  DrawImagePanel(D, RectV2(X, Y, X + ColW, H), FSrc, 'SOURCE IMAGE',
    'gradients, three discs, one bright bar, noise floor',
    Format('24 bit source, %d px per plane', [IMG_W * IMG_H]));
  X := X + ColW + Gap;
  DrawImagePanel(D, RectV2(X, Y, X + ColW, H), FQnt, 'QUANTISED IMAGE',
    Format('nearest of %d centres replaces every pixel', [K]),
    Format('cost %.2f bpp vs 24 bpp  =  %.1f x smaller',
    [FBpp, 24 / Max(0.01, FBpp)]));
  X := X + ColW + Gap;
  DrawPalettePanel(D, RectV2(X, Y, X + ColW, H));

  DrawFooter(D, Ctx, 'LIVE: colour count / restarts   /   Z.Learn.KM');
end;

procedure TDemoPaletteLab.DrawImagePanel(D: TDrawEngine; const R: TDERect;
  APic: TMRaster; const ATitle, ANote, AFoot: string);
var
  Arena: TDERect;
  PicSrc, PicDst: TDERect;
  M, X0, Y0, W: Single;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  W := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, ATitle, 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W, ANote, 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  M := Min(Arena[1, 0] - Arena[0, 0] - 48, Arena[1, 1] - Arena[0, 1] - 64);
  X0 := (Arena[0, 0] + Arena[1, 0]) * 0.5 - M * 0.5;
  Y0 := (Arena[0, 1] + Arena[1, 1]) * 0.5 - M * 0.5 - 8;
  PicSrc := RectV2(0, 0, IMG_W, IMG_H);
  PicDst := RectV2(X0, Y0, X0 + M, Y0 + M);
  if APic <> nil then
      D.DrawPicture(APic, PicSrc, PicDst, 1.0);
  D.DrawBox(PicDst, C(0.28, 0.40, 0.54, 0.9), 1);

  TextAt(D, R[0, 0] + 18, R[1, 1] - 88, W, AFoot, 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 62, W,
    'every pixel is a real byte triple', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 36, W,
    'one raster blit per frame, no per pixel drawing', 11,
    C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoPaletteLab.DrawPalettePanel(D: TDrawEngine; const R: TDERect);
var
  Arena: TDERect;
  I, Col, Row, X, Y, Cnt: Integer;
  CellW, CellH, BarW, Step, MaxHist: Single;
  S: string;
  W: Single;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  W := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, 'PALETTE AND COST', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W,
    'centres sorted by pixel share, error below', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  CellW := (Arena[1, 0] - Arena[0, 0] - 24) / 4;
  CellH := 52;
  for I := 0 to Min(MAX_K - 1, High(FPalR)) do
    begin
      Col := I mod 4;
      Row := I div 4;
      X := Round(Arena[0, 0] + 12 + Col * CellW);
      Y := Round(Arena[0, 1] + 8 + Row * CellH);
      D.FillBox(RectV2(X, Y, X + CellW - 6, Y + 32),
        C(FPalR[I] / 255, FPalG[I] / 255, FPalB[I] / 255, 1.0));
      D.DrawBox(RectV2(X, Y, X + CellW - 6, Y + 32), C(0.30, 0.40, 0.52, 0.8), 1);
      { Share rides inside the swatch on a dark chip and the hex sits underneath:
        the source packed both into one 9 pt string, which bled into the next
        column once the cell was 77 px wide instead of 116. }
      Cnt := FPalCount[I];
      S := Format('%.2x%.2x%.2x', [FPalR[I], FPalG[I], FPalB[I]]);
      TextAt(D, X + 2, Y + 35, CellW - 8, S, 8, MutedColor);
      D.FillBox(RectV2(X + CellW - 40, Y + 18, X + CellW - 8, Y + 31),
        C(0.05, 0.07, 0.09, 0.78));
      TextAt(D, X + CellW - 40, Y + 20, 32,
        Format('%.0f%%', [Cnt / (IMG_W * IMG_H) * 100]), 8, InkColor);
    end;

  { Cost: two lines, because the source's single line overflowed the narrow
    window column (332 px) once the timing fields were appended. }
  TextAt(D, Arena[0, 0] + 22, Arena[0, 1] + 232, W - 44,
    Format('PSNR %.2f dB   MSE %.1f   %.2f bpp', [FPSNR, FMSE, FBpp]), 12, InkColor);
  TextAt(D, Arena[0, 0] + 22, Arena[0, 1] + 256, W - 44,
    Format('build %.0f ms   cluster %.0f ms', [FBuildMs, FClusterMs]), 11, MutedColor);
  TextAt(D, Arena[0, 0] + 22, Arena[0, 1] + 278, W - 44,
    Format('k = %d   restarts = %d   status = %d', [FCacheK, FCacheRestarts, FStatus]),
    11, MutedColor);

  { Error histogram: max channel error per pixel, eight 32 level bins.  Step and
    bar width follow the arena, the source's fixed 48 px pitch needed 384 px. }
  TextAt(D, Arena[0, 0] + 22, Arena[0, 1] + 306, W - 44,
    'MAX CHANNEL ERROR PER PIXEL  (8 BINS)', 11, InkColor);
  MaxHist := 1;
  for I := 0 to 7 do
    if FHist[I] > MaxHist then
        MaxHist := FHist[I];
  Step := (Arena[1, 0] - Arena[0, 0] - 44) / 8;
  BarW := Min(34.0, Step - 12);
  if BarW < 8 then
      BarW := 8;
  for I := 0 to 7 do
    begin
      X := Round(Arena[0, 0] + 22 + I * Step);
      D.FillBox(RectV2(X, Arena[1, 1] - 20 - 60 * FHist[I] / MaxHist, X + BarW,
        Arena[1, 1] - 20), C(0.95, 0.66, 0.30, 0.50));
      TextAt(D, X - 3, Arena[1, 1] - 16, 44, IntToStr(I * 8), 9, MutedColor);
    end;
  D.DrawLine(Vec2(Arena[0, 0] + 18, Arena[1, 1] - 20),
    Vec2(Arena[1, 0] - 18, Arena[1, 1] - 20), C(0.22, 0.30, 0.40, 1.0), 1);
end;

procedure TDemoPaletteLab.Report(const ALog: TStrings);
begin
  ALog.Add(Format('palette: k=%d restarts=%d status=%d psnr=%.2f mse=%.1f ' +
    'bpp=%.2f build_ms=%.0f cluster_ms=%.0f',
    [FCacheK, FCacheRestarts, FStatus, FPSNR, FMSE, FBpp, FBuildMs, FClusterMs]));
end;

function NewPaletteScene: TDemoScene;
begin
  Result := TDemoPaletteLab.Create;
end;

end.
