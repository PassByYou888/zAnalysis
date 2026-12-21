unit _267_ImageCodecQualityLabScene;

{
  Render_Demo 267 - Image Codec Quality Lab: the scene.

  Ported from S:\Render_Demo\_267_ImageCodecQualityLab\_267_ImageCodecQualityLabFrm.pas
  (TDemoImageCodecLab).

  A 96 x 96 test image (gradient, bright disc, checker field, diagonal ramp) is
  pushed through the Z.MemoryRaster codecs: one PNG round trip and four JPEG
  quality steps.  PSNR is measured on the decoded pixels and an 8 x 8 block error
  map is drawn from the selected step, so the numbers on screen come from a real
  encode and a real decode.

  Port notes:

  1. The source converted every raster to a TBitmap because FMX can only draw an
     FMX bitmap.  In LCL the engine takes a TMRaster directly, so the bitmaps and
     the bridge are gone and the panels show the actual decoded rasters.
  2. The three panels are authored at 485 px each.  The windowed canvas is
     narrower, so the column width, the sweep cells and the error map cell size
     are all derived from the panel arena; nothing is allowed to overflow.

  Live parameter: JPEG QUALITY step (0..3), which selects the block error source.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.PascalStrings, Z.MemoryStream, Z.Geometry2D, Z.MemoryRaster,
  Z.MemoryRaster.JPEG.Type_LIB, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoImageCodecLab = class(TDemoScene)
  private
    FSrc: TMRaster;
    FDecoded: array [0 .. 3] of TMRaster;
    FQuality: array [0 .. 3] of Integer;
    FBytes: array [0 .. 3] of Integer;
    FPSNR: array [0 .. 3] of Double;
    FPNGBytes: Integer;
    FPNGPSNR: Double;
    FInited: Boolean;
    FDrawMs: Double;
    FSel: Integer;
    procedure BuildPipeline;
    procedure DrawSourcePanel(D: TDrawEngine; const R: TDERect);
    procedure DrawSweepPanel(D: TDrawEngine; const R: TDERect; Selected: Integer);
    procedure DrawErrorPanel(D: TDrawEngine; const R: TDERect; Selected: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewImageCodecScene: TDemoScene;

implementation

const
  PANEL_TOP = 222;
  SRC_SIZE = 96;
  PSNR_CAP = 99.0;

{ PSNR over the three colour channels, capped so a lossless round trip prints a
  readable number instead of an infinity. }
function LabPSNR(const A, B: TMRaster): Double;
var
  X, Y: Integer;
  DR, DG, DB, Sum: Double;
  Count: Integer;
begin
  if (A.Width <> B.Width) or (A.Height <> B.Height) then
      Exit(-1);
  Sum := 0;
  Count := 0;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      begin
        DR := A.PixelRed[X, Y] - B.PixelRed[X, Y];
        DG := A.PixelGreen[X, Y] - B.PixelGreen[X, Y];
        DB := A.PixelBlue[X, Y] - B.PixelBlue[X, Y];
        Sum := Sum + DR * DR + DG * DG + DB * DB;
        Inc(Count, 3);
      end;
  Sum := Sum / Count;
  if Sum <= 0.000001 then
      Result := PSNR_CAP
  else
      Result := 10 * (Ln(255 * 255 / Sum) / Ln(10));
end;

{ A textured test image: vertical gradient, a bright disc, a checker field and a
  diagonal ramp.  Mixing flat areas with hard edges is what makes JPEG loss
  visible: flat areas survive, edges ring. }
procedure LabBuildSource(R: TMRaster; W, H: Integer);
var
  X, Y: Integer;
  V, D, T: Double;
  Cr, Cg, Cb: Byte;
begin
  R.SetSize(W, H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        V := 40 + 120 * (X / W);
        T := X / W + Y / H;
        D := Sqrt(Sqr(X - W * 0.32) + Sqr(Y - H * 0.34));
        if D < W * 0.20 then
            V := 235
        else if ((X div 6) + (Y div 6)) and 1 = 1 then
            V := V * 0.62;
        if T > 1.25 then
            V := V + 45;
        Cr := Round(Min(255, Max(0, V)));
        Cg := Round(Min(255, Max(0, V * 0.80 + 10)));
        Cb := Round(Min(255, Max(0, 220 - V * 0.55)));
        R.Pixel[X, Y] := RColor(Cr, Cg, Cb, 255);
      end;
end;

{ Mean absolute channel error of one block, used by the error map. }
function LabBlockError(const A, B: TMRaster; X0, Y0, Step: Integer): Double;
var
  X, Y: Integer;
  Sum: Double;
  Count: Integer;
begin
  Sum := 0;
  Count := 0;
  for Y := Y0 to Min(Y0 + Step - 1, A.Height - 1) do
    for X := X0 to Min(X0 + Step - 1, A.Width - 1) do
      begin
        Sum := Sum + Abs(A.PixelRed[X, Y] - B.PixelRed[X, Y]);
        Sum := Sum + Abs(A.PixelGreen[X, Y] - B.PixelGreen[X, Y]);
        Sum := Sum + Abs(A.PixelBlue[X, Y] - B.PixelBlue[X, Y]);
        Inc(Count, 3);
      end;
  if Count = 0 then
      Result := 0
  else
      Result := Sum / Count;
end;

constructor TDemoImageCodecLab.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '43_image_codec_lab';
  Meta.Title := 'Image Codec Quality Lab';
  Meta.Subtitle := 'PNG lossless round trip versus JPEG quality sweep, measured in PSNR';
  Meta.Description := 'Z.MemoryRaster with the PNG and JPEG codecs: encode, decode, measure, map the error.';
  inherited Create(Meta);
  FQuality[0] := 100;
  FQuality[1] := 80;
  FQuality[2] := 60;
  FQuality[3] := 40;
  SetLiveParamSpec(0, 'JPEG STEP', 0.0, 3.0, 1.0, '');
end;

destructor TDemoImageCodecLab.Destroy;
var
  I: Integer;
begin
  for I := 0 to 3 do
      DisposeObject(FDecoded[I]);
  DisposeObject(FSrc);
  inherited Destroy;
end;

procedure TDemoImageCodecLab.BuildPipeline;
var
  Ms: TMemoryStream64;
  I, Q: Integer;
  Tmp: TMRaster;
  PngName, JpgName: string;
begin
  FSrc := TMRaster.Create;
  LabBuildSource(FSrc, SRC_SIZE, SRC_SIZE);

  { PNG: TMRaster picks the encoder from the extension, so a real file round trip
    is the shortest honest measurement.  The file is left next to the exe as an
    artifact - it is the lossless reference the JPEG steps are compared against.
    (Do not pull Z.MemoryRaster.PNG in directly: that unit forces a recompile of
    Z.MemoryRaster whose implementation uses units that are not on the search
    path, and the whole project fails to link.) }
  PngName := ArtifactPath('_png_roundtrip.png');
  Tmp := TMRaster.Create;
  try
    FSrc.SaveToFile(PngName);
    FPNGBytes := FileBytes(PngName);
    Tmp.LoadFromFile(PngName);
    FPNGPSNR := LabPSNR(FSrc, Tmp);
  finally
    DisposeObject(Tmp);
  end;

  { JPEG: one encode and one decode per quality step.  The quality has to come
    from SaveToJpegYCbCrStream, not from the file extension, so the stream is
    encoded with the explicit quality and then written out for inspection. }
  for I := 0 to 3 do
    begin
      Q := FQuality[I];
      Ms := TMemoryStream64.Create;
      FDecoded[I] := TMRaster.Create;
      try
        FSrc.SaveToJpegYCbCrStream(Ms, TJpegQuality(Q));
        FBytes[I] := Ms.Size;
        JpgName := ArtifactPath(Format('_jpeg_q%d.jpg', [Q]));
        Ms.Position := 0;
        Ms.SaveToFile(JpgName);
        Ms.Position := 0;
        FDecoded[I].LoadFromStream(Ms);
        FPSNR[I] := LabPSNR(FSrc, FDecoded[I]);
      finally
        DisposeObject(Ms);
      end;
    end;

  FInited := True;
end;

procedure TDemoImageCodecLab.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  ColW, Gap, X: Single;
  Sel: Integer;
  Watch: Double;
begin
  Watch := PerfMs;
  if not FInited then
      BuildPipeline;

  Sel := Round(Ctx.LiveParam[0]);
  if Sel < 0 then
      Sel := 0;
  if Sel > 3 then
      Sel := 3;
  FSel := Sel;

  DrawHeader(D, Ctx, 'IMAGING  /  01', 'Image Codec Quality Lab',
    'PNG lossless  /  JPEG quality sweep  /  PSNR and block error map');

  { Three equal columns across the live content rect.  At the 1600 page width the
    columns land on the source's 485 px; in the window they shrink and every
    panel derives its own cell sizes from its arena. }
  Gap := 16;
  ColW := (Ctx.Width - 62 - 62 - 2 * Gap) / 3;
  X := 62;
  DrawSourcePanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92));
  X := X + ColW + Gap;
  DrawSweepPanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92), Sel);
  X := X + ColW + Gap;
  DrawErrorPanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92), Sel);

  FDrawMs := PerfMs - Watch;
  DrawFooter(D, Ctx, 'LIVE: jpeg step  /  Z.MemoryRaster + PNG + JPEG');
end;

procedure TDemoImageCodecLab.DrawSourcePanel(D: TDrawEngine; const R: TDERect);
var
  Arena, PicSrc, PicDst: TDERect;
  Px, Side: Integer;
  W: Single;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  W := R[1, 0] - R[0, 0] - 36;
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, 'SOURCE AND PNG', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W,
    'generated in memory, then round tripped', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  { The raster is drawn straight through DrawPicture, so the panel shows the very
    pixels that went through the codec.  1:1 nearest sampling keeps the 96 px
    source blocky on purpose: the ringing is the subject. }
  Side := Round(Min(Min(300, Arena[1, 0] - Arena[0, 0] - 48),
    Arena[1, 1] - Arena[0, 1] - 48));
  PicSrc := RectV2(0, 0, FSrc.Width, FSrc.Height);
  PicDst := RectV2(Arena[0, 0] + 24, Arena[0, 1] + 24,
    Arena[0, 0] + 24 + Side, Arena[0, 1] + 24 + Side);
  D.DrawPicture(FSrc, PicSrc, PicDst, 1.0);
  D.DrawBox(PicDst, C(0.30, 0.42, 0.55, 0.9), 1);

  Px := FSrc.Width * FSrc.Height;
  TextAt(D, R[0, 0] + 18, R[1, 1] - 132, W,
    Format('source %d x %d = %d pixels, RGBA', [FSrc.Width, FSrc.Height, Px]),
    11, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 106, W,
    Format('PNG %d bytes, %.2f bits per pixel', [FPNGBytes, FPNGBytes * 8 / Px]),
    11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 80, W,
    Format('PNG round trip = %.1f dB (lossless cap)', [FPNGPSNR]), 11, GreenColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 50, W,
    'decode is exact: no ringing, no blur', 11, MutedColor);
end;

procedure TDemoImageCodecLab.DrawSweepPanel(D: TDrawEngine; const R: TDERect;
  Selected: Integer);
var
  Arena: TDERect;
  Cell, LabelH, Gap: Integer;
  I, Col, Row: Integer;
  Cx, Cy: Single;
  PicSrc, PicDst: TDERect;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, R[1, 0] - R[0, 0] - 36, 'JPEG QUALITY SWEEP',
    16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, R[1, 0] - R[0, 0] - 36,
    'SaveToJpegYCbCrStream then LoadFromStream', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  { Cell size is height-limited: two rows plus their labels have to fit the arena,
    and the source's 176 px cells overflowed the 404 px arena at 900 px height. }
  Gap := 14;
  LabelH := 34;
  Cell := Round(Min(176, Min((Arena[1, 0] - Arena[0, 0] - 32) / 2,
    (Arena[1, 1] - Arena[0, 1] - 28 - 2 * LabelH) / 2)));
  if Cell < 40 then
      Cell := 40;

  for I := 0 to 3 do
    begin
      Col := I mod 2;
      Row := I div 2;
      Cx := Arena[0, 0] + 18 + Col * (Cell + Gap);
      Cy := Arena[0, 1] + 14 + Row * (Cell + LabelH + 22);
      PicDst := RectV2(Cx, Cy, Cx + Cell, Cy + Cell);
      PicSrc := RectV2(0, 0, FDecoded[I].Width, FDecoded[I].Height);
      D.DrawPicture(FDecoded[I], PicSrc, PicDst, 1.0);

      if I = Selected then
          D.DrawBox(RectV2(PicDst[0, 0] - 2, PicDst[0, 1] - 2,
            PicDst[1, 0] + 2, PicDst[1, 1] + 2), AccentColor, 2)
      else
          D.DrawBox(PicDst, C(0.24, 0.32, 0.42, 0.8), 1);

      TextAt(D, Cx, Cy + Cell + 6, Cell + 20,
        Format('q = %d   %d B', [FQuality[I], FBytes[I]]), 11, InkColor);
      TextAt(D, Cx, Cy + Cell + 24, Cell + 20,
        Format('%.1f dB', [FPSNR[I]]), 11, GreenColor);
    end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - 60, R[1, 0] - R[0, 0] - 36,
    'lower quality: fewer bytes, more ringing', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 34, R[1, 0] - R[0, 0] - 36,
    'highlighted cell feeds the error map', 11, C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoImageCodecLab.DrawErrorPanel(D: TDrawEngine; const R: TDERect;
  Selected: Integer);
var
  Arena, Map: TDERect;
  Blocks, Bx, Cell, I, J, Step: Integer;
  MaxErr, E, Ratio: Double;
  Col: TDEColor;
  SideW, XStep, CurveBase: Single; Bars: TArrayVec2;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, R[1, 0] - R[0, 0] - 36, 'BLOCK ERROR MAP',
    16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, R[1, 0] - R[0, 0] - 36,
    'mean absolute channel error per 8 x 8 block', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  Step := 8;
  Blocks := (FSrc.Width + Step - 1) div Step;

  { The map has to leave room for its four read-outs on the right; 150 px is what
    the widest of them needs, so the cell is capped by (arena - 20 - 150). }
  SideW := 150;
  Cell := Round(Min(16, (Arena[1, 0] - Arena[0, 0] - 20 - SideW) / Blocks));
  if Cell < 8 then
      Cell := 8;
  Map := RectV2(Arena[0, 0] + 20, Arena[0, 1] + 20,
    Arena[0, 0] + 20 + Blocks * Cell, Arena[0, 1] + 20 + Blocks * Cell);

  MaxErr := 0.001;
  for J := 0 to Blocks - 1 do
    for I := 0 to Blocks - 1 do
      begin
        E := LabBlockError(FSrc, FDecoded[Selected], I * Step, J * Step, Step);
        if E > MaxErr then
            MaxErr := E;
      end;

  for J := 0 to Blocks - 1 do
    for I := 0 to Blocks - 1 do
      begin
        E := LabBlockError(FSrc, FDecoded[Selected], I * Step, J * Step, Step);
        Ratio := E / MaxErr;
        { Dark blue to amber to red: a plain heat ramp, readable at a glance. }
        Col := C(0.12 + 0.82 * Ratio, 0.16 + 0.34 * (1 - Ratio),
          0.24 * (1 - Ratio) + 0.06, 1.0);
        D.FillBox(RectV2(Map[0, 0] + I * Cell, Map[0, 1] + J * Cell,
          Map[0, 0] + I * Cell + Cell - 1, Map[0, 1] + J * Cell + Cell - 1), Col);
      end;
  D.DrawBox(Map, C(0.30, 0.42, 0.55, 0.9), 1);

  Bx := Round(Map[1, 0]) + 16;
  TextAt(D, Bx, Map[0, 1] + 4, SideW, 'max err', 11, MutedColor);
  TextAt(D, Bx, Map[0, 1] + 24, SideW, Format('%.1f', [MaxErr]), 16, InkColor);

  { Bits per pixel and the PSNR of the selected step, printed next to the map. }
  TextAt(D, Bx, Map[0, 1] + 64, SideW,
    Format('q = %d', [FQuality[Selected]]), 11, MutedColor);
  TextAt(D, Bx, Map[0, 1] + 84, SideW,
    Format('%d B', [FBytes[Selected]]), 16, InkColor);
  TextAt(D, Bx, Map[0, 1] + 112, SideW,
    Format('%.2f bpp', [FBytes[Selected] * 8 / (FSrc.Width * FSrc.Height)]), 11, MutedColor);
  TextAt(D, Bx, Map[0, 1] + 138, SideW,
    Format('%.1f dB', [FPSNR[Selected]]), 16, GreenColor);

  { PSNR against the four quality steps: a small shape under the map, so the
    trade-off is not only four numbers.  20 dB is the baseline, 7 px per dB. }
  SetLength(Bars, 4);
  XStep := (Arena[1, 0] - Arena[0, 0] - 52) / 3;
  CurveBase := Arena[1, 1] - 96;
  for I := 0 to 3 do
    begin
      Bars[I] := Vec2(Arena[0, 0] + 26 + I * XStep, CurveBase - (FPSNR[I] - 20) * 7);
      if Bars[I][1] < Arena[0, 1] + 30 then
          Bars[I][1] := Arena[0, 1] + 30;
    end;
  D.DrawArrayLine(Bars, False, C(0.35, 0.62, 0.90, 0.9), 2);
  for I := 0 to 3 do
    begin
      D.FillEllipse(Bars[I], 5, C(0.40, 0.80, 0.60, 1.0));
      TextAt(D, Bars[I][0] - 18, Bars[I][1] + 6, 56, Format('q%d', [FQuality[I]]),
        10, MutedColor);
    end;
  TextAt(D, R[0, 0] + 18, R[1, 1] - 80, R[1, 0] - R[0, 0] - 36,
    'curve: PSNR per step, 20 dB baseline', 10, MutedColor);

  TextAt(D, R[0, 0] + 18, R[1, 1] - 54, R[1, 0] - R[0, 0] - 36,
    'flat areas stay dark, the disc rim lights up first', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 30, R[1, 0] - R[0, 0] - 36,
    'the encoder is 4:2:0, so saturated edges cost dB', 11, AccentColor);
end;

procedure TDemoImageCodecLab.Report(const ALog: TStrings);
begin
  ALog.Add(Format('imagecodec: png=%dB psnr=%.1f jpeg%d=%dB/%.1fdB sel=%d queue_ms=%.2f',
    [FPNGBytes, FPNGPSNR, FQuality[FSel], FBytes[FSel], FPSNR[FSel], FSel, FDrawMs]));
end;

function NewImageCodecScene: TDemoScene;
begin
  Result := TDemoImageCodecLab.Create;
end;

end.
