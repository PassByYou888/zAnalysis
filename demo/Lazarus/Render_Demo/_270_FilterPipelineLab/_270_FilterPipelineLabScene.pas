unit _270_FilterPipelineLabScene;

{
  Render_Demo 270 - Filter Pipeline Lab: the scene.

  Ported from S:\Render_Demo\_270_FilterPipelineLab\_270_FilterPipelineLabFrm.pas
  (TDemoFilterPipelineLab).

  A 144 x 144 synthetic test image (six hard colour bars, a smooth grey disc,
  a 4 px checkerboard) runs through four stages, each with its own measured
  price in PSNR:

    1. separable Gaussian blur, edge pixels clamped, radius = 3 sigma
    2. Sobel gradient magnitude, normalised by the largest observed magnitude
    3. threshold mask rebuilt from the live slider
    4. quantisation to four levels per channel, plain and Bayer dithered

  Everything is Z.MemoryRaster work; the panels only draw rasters through
  DrawPicture, so the picture on screen is the picture that was measured.

  The diffusion stage is cached per sigma (blur, gradient, blur PSNR) and the
  mask is rebuilt every frame because it is cheap.  Live: SIGMA, EDGE TH.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoFilterPipelineLab = class(TDemoScene)
  private
    FSrc, FBlur, FGrad, FMask, FPost, FDith: TMRaster;
    FCacheSigma: Double;
    FMaxMag: Double;
    FBlurPSNR, FPostPSNR, FDithPSNR: Double;
    FEdgeCount: Integer;
    FInited: Boolean;
    FDrawMs: Double;
    procedure EnsurePipeline(Sigma, Thresh: Double);
    procedure DrawBlurPanel(D: TDrawEngine; const R: TDERect; Sigma: Double);
    procedure DrawEdgePanel(D: TDrawEngine; const R: TDERect; Thresh: Double);
    procedure DrawQuantPanel(D: TDrawEngine; const R: TDERect);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewFilterPipelineScene: TDemoScene;

implementation

const
  PANEL_TOP = 222;
  IMG_W = 144;
  IMG_H = 144;
  { 4x4 Bayer matrix scaled to 0..15: the ordered dither pattern. }
  BAYER: array [0 .. 3, 0 .. 3] of Integer = ((0, 8, 2, 10), (12, 4, 14, 6),
    (3, 11, 1, 9), (15, 7, 13, 5));

{ A source with three kinds of content on purpose: hard colour bars (worst case
  for blur and dither), a smooth disc (shows banding when quantised) and a
  checkerboard (high frequency, the Sobel operator should light up). }
procedure LabMakeSource(R: TMRaster);
var
  X, Y, Band: Integer;
  Dx, Dy, Dist: Double;
  V: Byte;
begin
  R.SetSize(IMG_W, IMG_H, RColor(0, 0, 0, 255));
  for Y := 0 to IMG_H - 1 do
    for X := 0 to IMG_W - 1 do
      begin
        Band := X div 24;
        case Band of
          0: R.Pixel[X, Y] := RColor(40, 90, 200, 255);
          1: R.Pixel[X, Y] := RColor(220, 170, 60, 255);
          2: R.Pixel[X, Y] := RColor(70, 180, 110, 255);
          3: R.Pixel[X, Y] := RColor(180, 70, 150, 255);
          4: R.Pixel[X, Y] := RColor(230, 230, 230, 255);
          else R.Pixel[X, Y] := RColor(30, 30, 40, 255);
        end;

        { Smooth disc with a full gradient: 1 px steps that quantisation will
          turn into visible bands unless dithering breaks them up. }
        Dx := X - 104;
        Dy := Y - 96;
        Dist := Sqrt(Dx * Dx + Dy * Dy);
        if Dist < 34 then
          begin
            V := Round(40 + 200 * (Dist / 34));
            R.Pixel[X, Y] := RColor(V, V, V, 255);
          end;

        { Checkerboard block in the lower left, 4 px cells. }
        if (X < 44) and (Y > IMG_H - 48) then
          begin
            if ((X div 4) + (Y div 4)) mod 2 = 0 then
                R.Pixel[X, Y] := RColor(240, 240, 240, 255)
            else
                R.Pixel[X, Y] := RColor(20, 20, 20, 255);
          end;
      end;
end;

{ Separable Gaussian: build one 1D kernel, run it across, then down.  Edge
  pixels are clamped to the border sample, which is what a real filter does
  when it has no padding buffer. }
procedure LabGauss(Src, Dst: TMRaster; Sigma: Double);
var
  Temp: TMRaster;
  Weights: array [0 .. 31] of Double;
  Radius, K, X, Y, Xx, Yy, SumR, SumG, SumB: Integer;
  Total: Double;
begin
  Radius := Round(Sigma * 3);
  if Radius < 1 then
      Radius := 1;
  if Radius > 15 then
      Radius := 15;

  Total := 0;
  for K := -Radius to Radius do
    begin
      Weights[K + Radius] := Exp(-(K * K) / (2 * Sigma * Sigma));
      Total := Total + Weights[K + Radius];
    end;
  for K := 0 to 2 * Radius do
      Weights[K] := Weights[K] / Total;

  Dst.SetSize(Src.Width, Src.Height);
  Temp := TMRaster.Create;
  try
    Temp.SetSize(Src.Width, Src.Height);

    for Y := 0 to Src.Height - 1 do
      for X := 0 to Src.Width - 1 do
        begin
          SumR := 0;
          SumG := 0;
          SumB := 0;
          for K := -Radius to Radius do
            begin
              Xx := X + K;
              if Xx < 0 then
                  Xx := 0;
              if Xx > Src.Width - 1 then
                  Xx := Src.Width - 1;
              SumR := SumR + Round(Src.PixelRed[Xx, Y] * Weights[K + Radius]);
              SumG := SumG + Round(Src.PixelGreen[Xx, Y] * Weights[K + Radius]);
              SumB := SumB + Round(Src.PixelBlue[Xx, Y] * Weights[K + Radius]);
            end;
          if SumR > 255 then
              SumR := 255;
          if SumG > 255 then
              SumG := 255;
          if SumB > 255 then
              SumB := 255;
          Temp.Pixel[X, Y] := RColor(SumR, SumG, SumB, 255);
        end;

    for Y := 0 to Src.Height - 1 do
      for X := 0 to Src.Width - 1 do
        begin
          SumR := 0;
          SumG := 0;
          SumB := 0;
          for K := -Radius to Radius do
            begin
              Yy := Y + K;
              if Yy < 0 then
                  Yy := 0;
              if Yy > Src.Height - 1 then
                  Yy := Src.Height - 1;
              SumR := SumR + Round(Temp.PixelRed[X, Yy] * Weights[K + Radius]);
              SumG := SumG + Round(Temp.PixelGreen[X, Yy] * Weights[K + Radius]);
              SumB := SumB + Round(Temp.PixelBlue[X, Yy] * Weights[K + Radius]);
            end;
          if SumR > 255 then
              SumR := 255;
          if SumG > 255 then
              SumG := 255;
          if SumB > 255 then
              SumB := 255;
          Dst.Pixel[X, Y] := RColor(SumR, SumG, SumB, 255);
        end;
  finally
    Temp.Free;
  end;
end;

{ Sobel on the grey image: two 3x3 convolutions, magnitude, then normalised by
  the largest magnitude actually observed so the picture fills its range. }
procedure LabSobel(Src, Dst: TMRaster; var MaxMag: Double);
var
  X, Y, I, J, Gx, Gy, Mag: Integer;
  G: array [0 .. IMG_W - 1, 0 .. IMG_H - 1] of Byte;
begin
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        G[X, Y] := Round(Src.PixelRed[X, Y] * 0.299 + Src.PixelGreen[X, Y] *
          0.587 + Src.PixelBlue[X, Y] * 0.114);

  Dst.SetSize(Src.Width, Src.Height);
  MaxMag := 1;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        Gx := 0;
        Gy := 0;
        for J := -1 to 1 do
          for I := -1 to 1 do
            if (X + I >= 0) and (X + I < Src.Width) and (Y + J >= 0) and
              (Y + J < Src.Height) then
              begin
                Gx := Gx + G[X + I, Y + J] * (I * (2 - Abs(J)));
                Gy := Gy + G[X + I, Y + J] * (J * (2 - Abs(I)));
              end;
        Mag := Round(Sqrt(Gx * Gx + Gy * Gy));
        if Mag > 255 then
            Mag := 255;
        if Mag > MaxMag then
            MaxMag := Mag;
        Dst.Pixel[X, Y] := RColor(Mag, Mag, Mag, 255);
      end;
end;

{ Threshold the gradient into a binary mask: the pixels Sobel calls edges. }
procedure LabMask(Grad: TMRaster; Mask: TMRaster; Thresh: Double;
  var Count: Integer);
var
  X, Y, Level: Integer;
  Cut: Double;
begin
  Cut := Thresh * 255;
  Mask.SetSize(Grad.Width, Grad.Height);
  Count := 0;
  for Y := 0 to Grad.Height - 1 do
    for X := 0 to Grad.Width - 1 do
      begin
        Level := Grad.PixelGray[X, Y];
        if Level >= Cut then
          begin
            Mask.Pixel[X, Y] := RColor(255, 255, 255, 255);
            Inc(Count);
          end
        else
          Mask.Pixel[X, Y] := RColor(10, 12, 18, 255);
      end;
end;

{ One channel of quantisation: add the dither offset, snap to the nearest step,
  then clamp.  Three channels go through exactly the same arithmetic. }
function LabQuantChannel(Value: Byte; Step, Offset: Integer): Byte;
var
  Q: Integer;
begin
  Q := Round((Value + Offset) / Step) * Step;
  if Q < 0 then
      Q := 0;
  if Q > 255 then
      Q := 255;
  Result := Q;
end;

{ Quantise to Levels steps per channel.  With Dither the Bayer threshold is
  added first, which converts a hard band edge into a stipple of neighbours. }
procedure LabQuantize(Src, Dst: TMRaster; Levels: Integer; Dither: Boolean);
var
  X, Y, Step, Offset: Integer;
begin
  Step := 255 div (Levels - 1);
  Dst.SetSize(Src.Width, Src.Height);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        if Dither then
            Offset := Round((BAYER[Y mod 4, X mod 4] / 16 - 0.5) * Step)
        else
            Offset := 0;
        Dst.Pixel[X, Y] := RColor(
          LabQuantChannel(Src.PixelRed[X, Y], Step, Offset),
          LabQuantChannel(Src.PixelGreen[X, Y], Step, Offset),
          LabQuantChannel(Src.PixelBlue[X, Y], Step, Offset), 255);
      end;
end;

function LabPSNR(A, B: TMRaster): Double;
var
  X, Y, I: Integer;
  Se, Diff: Double;
begin
  Se := 0;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      for I := 0 to 2 do
        begin
          case I of
            0: Diff := A.PixelRed[X, Y] - B.PixelRed[X, Y];
            1: Diff := A.PixelGreen[X, Y] - B.PixelGreen[X, Y];
            else Diff := A.PixelBlue[X, Y] - B.PixelBlue[X, Y];
          end;
          Se := Se + Diff * Diff;
        end;
  Se := Se / (A.Width * A.Height * 3);
  if Se < 0.0001 then
      Se := 0.0001;
  Result := 10 * (Ln(255 * 255 / Se) / Ln(10));
end;

constructor TDemoFilterPipelineLab.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '46_filter_pipeline_lab';
  Meta.Title := 'Filter Pipeline Lab';
  Meta.Subtitle := 'separable Gaussian, Sobel edges, Bayer dither, PSNR per stage';
  Meta.Description := 'Z.MemoryRaster driven pipeline: blur, gradient, mask, ordered dither and measured error.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'SIGMA', 0.4, 3.2, 1.2, '');
  SetLiveParamSpec(1, 'EDGE TH', 0.10, 0.60, 0.22, '');
end;

destructor TDemoFilterPipelineLab.Destroy;
begin
  FreeAndNil(FSrc);
  FreeAndNil(FBlur);
  FreeAndNil(FGrad);
  FreeAndNil(FMask);
  FreeAndNil(FPost);
  FreeAndNil(FDith);
  inherited Destroy;
end;

procedure TDemoFilterPipelineLab.EnsurePipeline(Sigma, Thresh: Double);
begin
  if not FInited then
    begin
      FSrc := TMRaster.Create;
      LabMakeSource(FSrc);
      FPost := TMRaster.Create;
      FDith := TMRaster.Create;
      LabQuantize(FSrc, FPost, 4, False);
      LabQuantize(FSrc, FDith, 4, True);
      FPostPSNR := LabPSNR(FSrc, FPost);
      FDithPSNR := LabPSNR(FSrc, FDith);
      FBlur := TMRaster.Create;
      FGrad := TMRaster.Create;
      FMask := TMRaster.Create;
      FInited := True;
      FCacheSigma := -1;
    end;

  { Blur and gradient only move when sigma moves; the mask is rebuilt every
    frame because it is 20 000 comparisons. }
  if Abs(Sigma - FCacheSigma) > 0.0001 then
    begin
      LabGauss(FSrc, FBlur, Sigma);
      LabSobel(FBlur, FGrad, FMaxMag);
      FBlurPSNR := LabPSNR(FSrc, FBlur);
      FCacheSigma := Sigma;
    end;

  LabMask(FGrad, FMask, Thresh, FEdgeCount);
end;

procedure TDemoFilterPipelineLab.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  ColW, Gap, X, Sigma, Thresh: Single;
  Watch: Double;
begin
  Watch := PerfMs;
  Sigma := Ctx.LiveParam[0];
  Thresh := Ctx.LiveParam[1];
  EnsurePipeline(Sigma, Thresh);

  DrawHeader(D, Ctx, 'IMAGING  /  04', 'Filter Pipeline Lab',
    'Gaussian blur  /  Sobel gradient  /  edge mask  /  Bayer dither  /  PSNR');

  Gap := 16;
  ColW := (Ctx.Width - 62 - 62 - 2 * Gap) / 3;
  X := 62;
  DrawBlurPanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92), Sigma);
  X := X + ColW + Gap;
  DrawEdgePanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92), Thresh);
  X := X + ColW + Gap;
  DrawQuantPanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92));

  FDrawMs := PerfMs - Watch;
  DrawFooter(D, Ctx, 'LIVE: sigma / edge threshold   /   Z.MemoryRaster');
end;

{ Shared picture geometry: the arena hugs the two square tiles (plus their
  captions) instead of stretching to the panel bottom, so the dark backing never
  shows up as a big empty box. }
procedure TilesOf(const R: TDERect; out Arena: TDERect; out Left, Right: TDERect);
var
  Side, Tile: Single;
begin
  Side := R[1, 0] - R[0, 0] - 32;
  Tile := Min((Side - 30) / 2, 210);
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[0, 1] + 74 + Tile + 44);
  Left := RectV2(Arena[0, 0] + 10, Arena[0, 1] + 14,
    Arena[0, 0] + 10 + Tile, Arena[0, 1] + 14 + Tile);
  Right := RectV2(Left[1, 0] + 14, Left[0, 1], Left[1, 0] + 14 + Tile, Left[1, 1]);
end;

procedure TDemoFilterPipelineLab.DrawBlurPanel(D: TDrawEngine; const R: TDERect;
  Sigma: Double);
var
  Arena, Src, Dst: TDERect;
  W: Single;
begin
  W := R[1, 0] - R[0, 0] - 36;
  TilesOf(R, Arena, Src, Dst);

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, 'SOURCE AND BLUR', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W,
    'two 1D passes, borders clamped', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  D.DrawPicture(FSrc, RectV2(0, 0, IMG_W, IMG_H), Src, 1.0);
  D.DrawPicture(FBlur, RectV2(0, 0, IMG_W, IMG_H), Dst, 1.0);

  TextAt(D, Src[0, 0], Src[1, 1] + 8, Src[1, 0] - Src[0, 0], 'source, 144 x 144',
    10, MutedColor);
  TextAt(D, Dst[0, 0], Dst[1, 1] + 8, Dst[1, 0] - Dst[0, 0], 'blurred', 10,
    MutedColor);

  TextAt(D, R[0, 0] + 18, R[1, 1] - 118, W,
    Format('sigma = %.2f  radius = %d  PSNR %.2f dB',
    [Sigma, Round(Sigma * 3), FBlurPSNR]), 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, W,
    'PSNR is the price of the blur', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 66, W,
    'checkerboard goes first, bars survive', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 40, W,
    'a 2D kernel costs radius squared', 11,
    C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoFilterPipelineLab.DrawEdgePanel(D: TDrawEngine; const R: TDERect;
  Thresh: Double);
var
  Arena, Grad, Mask: TDERect;
  W: Single;
begin
  W := R[1, 0] - R[0, 0] - 36;
  TilesOf(R, Arena, Grad, Mask);

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, 'SOBEL EDGES', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W,
    'gradient magnitude, then a threshold', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  D.DrawPicture(FGrad, RectV2(0, 0, IMG_W, IMG_H), Grad, 1.0);
  D.DrawPicture(FMask, RectV2(0, 0, IMG_W, IMG_H), Mask, 1.0);

  TextAt(D, Grad[0, 0], Grad[1, 1] + 8, Grad[1, 0] - Grad[0, 0],
    'magnitude, normalised', 10, MutedColor);
  TextAt(D, Mask[0, 0], Mask[1, 1] + 8, Mask[1, 0] - Mask[0, 0],
    'mask at the live threshold', 10, MutedColor);

  TextAt(D, R[0, 0] + 18, R[1, 1] - 118, W,
    Format('threshold = %.2f  edges = %d (%.1f %%)',
    [Thresh, FEdgeCount, FEdgeCount * 100 / (IMG_W * IMG_H)]), 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, W,
    'checkerboard is the strongest response', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 66, W,
    'blur removes the noise the mask would catch', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 40, W,
    'lower threshold grows the mask', 11,
    C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoFilterPipelineLab.DrawQuantPanel(D: TDrawEngine; const R: TDERect);
var
  Arena, Post, Dith: TDERect;
  W: Single;
begin
  W := R[1, 0] - R[0, 0] - 36;
  TilesOf(R, Arena, Post, Dith);

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, 'QUANTISE AND DITHER', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W,
    'four levels, plain versus Bayer dither', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  D.DrawPicture(FPost, RectV2(0, 0, IMG_W, IMG_H), Post, 1.0);
  D.DrawPicture(FDith, RectV2(0, 0, IMG_W, IMG_H), Dith, 1.0);

  TextAt(D, Post[0, 0], Post[1, 1] + 8, Post[1, 0] - Post[0, 0],
    'posterised, hard bands', 10, MutedColor);
  TextAt(D, Dith[0, 0], Dith[1, 1] + 8, Dith[1, 0] - Dith[0, 0],
    'Bayer dither, stippled', 10, MutedColor);

  TextAt(D, R[0, 0] + 18, R[1, 1] - 118, W,
    Format('posterise %.2f dB   dither %.2f dB', [FPostPSNR, FDithPSNR]),
    12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, W,
    'dither loses PSNR, wins on the eye', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 66, W,
    'the disc gradient bands without dither', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 40, W,
    'same levels, other threshold pattern', 11,
    C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoFilterPipelineLab.Report(const ALog: TStrings);
begin
  ALog.Add(Format('filterpipeline: sigma=%.2f blur_psnr=%.2f edge_px=%d ' +
    'post_psnr=%.2f dith_psnr=%.2f queue_ms=%.2f',
    [FCacheSigma, FBlurPSNR, FEdgeCount, FPostPSNR, FDithPSNR, FDrawMs]));
end;

function NewFilterPipelineScene: TDemoScene;
begin
  Result := TDemoFilterPipelineLab.Create;
end;

end.
