unit _298_ShadowCacheLabScene;

{ Delphi 13 / FMX demo _298_ShadowCacheLab, ported to Lazarus 4.8 + FPC 3.2.2.

  The page is the same six photo plates as _297, but arranged as a field of up to
  ninety six strips, all of them shadowed, and all of them sharing six cached
  blurs.  The argument of the page is the one number a per instance shadow cannot
  give you: building the blur of a plate costs tens of milliseconds, queueing a
  strip that reuses it costs a fraction of one.

  PORT NOTE - THE SHADOW IS OURS NOW
  ----------------------------------
  The FMX demo asks the engine for the shadow (BeginCaptureShadow) and the engine
  keeps a blurred copy inside each TDETexture, which is exactly the cache the page
  measures.  The LCL / OpenGL backend ignores the shadow flag on DrawPicture, so a
  straight port would cast nothing while still reporting the shadow parameters.

  The blur is therefore built here, and the cache is ours - which makes the page
  more honest than the original, because the cache is no longer something the demo
  has to take on trust:

    * the plate of a kind is built the first time that kind is asked for, and kept;
    * it is keyed on the sigma, so BLUR invalidates every kind that is later drawn;
    * the build is timed, and the time of a strip includes the build it had to pay,
      which is what puts the step in the first six points of the chart.

  Reads its own six cards, written beside the exe on first run:
    _298_ShadowCacheLab_tex0.png .. _tex5.png

  Live: STRIPS (instances in the field), OFFSET (px), BLUR (sigma).
}

{$MODE DELPHI}{$H+}{$POINTERMATH ON}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  Z.DrawEngine, Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base,
  { The series registry is filled by unit initialisation: naming the series unit is
    what makes 'line' resolvable, and leaving it out is a run time error. }
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.AlphaCards;

const
  TEX_W = CARD_W;
  TEX_H = CARD_H;
  TEX_KINDS = CARD_KINDS;

  { The blur plate is padded so it can feather outwards, and built at half
    resolution because a soft shadow has no high frequencies to preserve. }
  SHADOW_PAD = 40;
  SHADOW_DOWN = 2;
  SHADOW_PAD_H = SHADOW_PAD div SHADOW_DOWN;
  SHADOW_W_H = TEX_W div SHADOW_DOWN + SHADOW_PAD_H * 2;
  SHADOW_H_H = TEX_H div SHADOW_DOWN + SHADOW_PAD_H * 2;
  SHADOW_PASSES = 3;
  SHADOW_ALPHA = 0.55;

  MAT_W = 512;
  MAT_H = 256;

  INST_MIN = 8;
  INST_MAX = 96;
  INST_DEF = 24;
  OFF_MIN = 2;
  OFF_MAX = 26;
  OFF_DEF = 14;
  BLUR_MIN = 1;
  BLUR_MAX = 16;
  BLUR_DEF = 6;

  { Seconds between two strips landing: the field fills in front of the viewer. }
  DEAL_TIME = 0.012;

  STRIP_ASPECT = 2.6667;
  FIELD_INSET = 6.0;
  STRIP_K = 1.0;
  DRIFT_AMP = 0.05;
  ZOOM_MIN = 0.96;
  ZOOM_MAX = 1.05;

  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
  TStrip = record
    CX, CY: Single;
    W, H: Single;
    Angle: Single;
    Kind: Integer;
  end;

  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  TShadowCacheScene = class(TDemoScene)
  private
    Inst: array [0 .. INST_MAX - 1] of TStrip;
    { Microseconds of queue time for one strip, measured per strip.  The first
      strip of a kind carries the blur build, the rest carry one blend. }
    InstUs: array [0 .. INST_MAX - 1] of Single;
    { The frame that built the plates, kept so the chart can still show it on a
      later, warm frame.  Recaptured whenever a plate is rebuilt. }
    ChartUs: array [0 .. INST_MAX - 1] of Single;
    ChartN: Integer;
    ChartCaptured: Boolean;

    Photos: array [0 .. TEX_KINDS - 1] of TMRaster;
    Shadows: array [0 .. TEX_KINDS - 1] of TMRaster;
    ShadowSigma: array [0 .. TEX_KINDS - 1] of Single;
    BlurMs: array [0 .. TEX_KINDS - 1] of Single;
    Mat: TMRaster;

    PngLoaded: Integer;
    PngPainted: Integer;
    CornerAl: Integer;
    BodyAl: Integer;
    CutAl: Integer;
    ShadowCorner: Integer;
    ShadowBody: Integer;
    ShadowCut: Integer;

    ColdMs: Double;
    PeakBuild: Double;
    Builds: Integer;
    Rebuilds: Integer;
    SigmaMoves: Integer;
    ColdDone: Boolean;

    FChart: TChart;
    FChartOk: Boolean;
    FChartRenders: Integer;
    FChartRows: Integer;
    FChartError: string;
    FChartMs: Double;

    SampleCount: Integer;
    LastTime: Double;
    Live: Integer;
    FieldCount: Integer;
    FOff: Single;
    FBlur: Single;
    BlurRadius: Integer;

    SubmitMs: Double;
    { The part of the submit that was plate building.  Kept apart from the queue so
      the page can quote the queue on a cold frame as well as on a warm one: on the
      build frame the two differ by the whole cost of the page's argument. }
    FrameBuildMs: Double;
    QueueMs: Double;
    FrameMs: Double;
    PicMpx: Single;
    ShadMpx: Single;

    FirstUs: Single;
    SteadyUs: Single;
    PeakUs: Single;

    StageW: Single;
    StageH: Single;

    procedure EnsurePhotos;
    procedure BuildMat;
    procedure BuildShadowFor(const AKind: Integer; const ASigma: Single);
    procedure EnsureShadowOf(const AKind: Integer);
    procedure ProbeAlpha;
    procedure LayoutStrips(const Rc: TDERect; const ATime, APad: Single);
    procedure DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
      const Lay: TPageLayout; const ATime: Double);
    procedure DrawAlphaProof(D: TDrawEngine; const Rc: TDERect);
    procedure DrawSignal(D: TDrawEngine; const Rc: TDERect);
    procedure DrawCards(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewShadowCacheScene: TDemoScene;

implementation

{ ------------------------------ small helpers ------------------------------ }

function SignedBounce(const X: Single): Single;
begin
  { A ping pong in 0..1: rise for half a period, fall for the other half, with no
    discontinuity at the turn - that is what makes a drift read as a drift. }
  Result := Abs(Frac(X) * 2 - 1);
end;

function FitsText(D: TDrawEngine; const S: string; const ASize,
  AMaxW: Single): Boolean;
begin
  Result := (S = '') or (D.GetTextSize(S, ASize)[0] * 1.20 <= AMaxW);
end;

{ Clamp through parameters, never through a cast: in FPC `Single(1)` is a hard
  reinterpretation of the memory at that address, not a conversion, so it reads 0. }
function ClampS(const V, AMin, AMax: Single): Single;
begin
  if V < AMin then
      Result := AMin
  else if V > AMax then
      Result := AMax
  else
      Result := V;
end;

function ColumnRect(const R: TDERect; const AIndex, ACount: Integer;
  const AGutter: Single): TDERect;
var
  W: Single;
begin
  W := (R[1, 0] - R[0, 0] - (ACount - 1) * AGutter) / ACount;
  Result := RectV2(R[0, 0] + AIndex * (W + AGutter), R[0, 1],
    R[0, 0] + AIndex * (W + AGutter) + W, R[1, 1]);
end;

function LayoutOf(const AW, AH: Integer): TPageLayout;
var
  Top, StageW_: Single;
begin
  Result.Content := RectV2(62, 218, AW - 62, AH - 74);
  Top := Round((Result.Content[1, 1] - Result.Content[0, 1]) * 0.70);
  StageW_ := (Result.Content[1, 0] - Result.Content[0, 0] - GUTTER) *
    STAGE_FRACTION;
  Result.StageCell := RectV2(Result.Content[0, 0], Result.Content[0, 1],
    Result.Content[0, 0] + StageW_, Result.Content[0, 1] + Top);
  Result.SignalCell := RectV2(Result.StageCell[1, 0] + GUTTER,
    Result.Content[0, 1], Result.Content[1, 0], Result.Content[0, 1] + Top);
  Result.CardRow := RectV2(Result.Content[0, 0], Result.StageCell[1, 1] + GUTTER,
    Result.Content[1, 0], Result.Content[1, 1]);
end;

function CellBoxOf(const R: TDERect): TDERect;
begin
  Result := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);
end;

procedure CellChrome(D: TDrawEngine; const R: TDERect; Accent: TDEColor;
  const ANum, ATitle, ANote, ANoteShort: string);
var
  Box: TDERect;
  Note: string;
begin
  Box := CellBoxOf(R);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[1, 0], R[1, 1]), PanelColor);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), Accent);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 40, ANum, 10, Accent);
  TextAt(D, R[0, 0] + 46, R[0, 1] + 9, R[1, 0] - R[0, 0] - 60, ATitle, 15,
    InkColor);
  Note := ANote;
  if not FitsText(D, Note, 10, R[1, 0] - R[0, 0] - 36) then
      Note := ANoteShort;
  TextAt(D, R[0, 0] + 18, R[0, 1] + 32, R[1, 0] - R[0, 0] - 36, Note, 10,
    MutedColor);
  D.FillBox(Box, C(0.024, 0.035, 0.055, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
end;

{ ------------------------------- the shadow ------------------------------- }

{ Three box passes per axis: a moving average three times over is within a couple
  of percent of a gaussian and costs one add and one subtract per pixel, which is
  what makes "six of these once" a cost with a size rather than a pause. }
procedure ShadowBoxBlur(var A: array of Integer; const AW, AH,
  AR: Integer; var B: array of Integer);
var
  X, Y, I, Sum, Span, L, R: Integer;
begin
  if AR < 1 then
      Exit;
  Span := AR * 2 + 1;
  for Y := 0 to AH - 1 do
    begin
      Sum := 0;
      for I := -AR to AR do
        begin
          L := I;
          if L < 0 then
              L := 0;
          if L > AW - 1 then
              L := AW - 1;
          Inc(Sum, A[Y * AW + L]);
        end;
      for X := 0 to AW - 1 do
        begin
          B[Y * AW + X] := Sum div Span;
          L := X - AR;
          R := X + AR + 1;
          if L < 0 then
              L := 0;
          if R > AW - 1 then
              R := AW - 1;
          Inc(Sum, A[Y * AW + R] - A[Y * AW + L]);
        end;
    end;
  for X := 0 to AW - 1 do
    begin
      Sum := 0;
      for I := -AR to AR do
        begin
          L := I;
          if L < 0 then
              L := 0;
          if L > AH - 1 then
              L := AH - 1;
          Inc(Sum, B[L * AW + X]);
        end;
      for Y := 0 to AH - 1 do
        begin
          A[Y * AW + X] := Sum div Span;
          L := Y - AR;
          R := Y + AR + 1;
          if L < 0 then
              L := 0;
          if R > AH - 1 then
              R := AH - 1;
          Inc(Sum, B[R * AW + X] - B[L * AW + X]);
        end;
    end;
end;

{ --------------------------------- the page ------------------------------- }

constructor TShadowCacheScene.Create;
var
  I: Integer;
begin
  Meta.FileBase := '_298_ShadowCacheLab';
  Meta.Title := 'SHADOW CACHE FIELD';
  Meta.Subtitle :=
    'one shadow per texture and not per instance: a field of strips over six cached blurs';
  Meta.Description :=
    'six RGBA plates -> one blurred plate per kind, built on first use -> ninety six strips blend the six';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'STRIPS', INST_MIN, INST_MAX, INST_DEF, ' strips');
  SetLiveParamSpec(1, 'OFFSET', OFF_MIN, OFF_MAX, OFF_DEF, ' px');
  SetLiveParamSpec(2, 'BLUR', BLUR_MIN, BLUR_MAX, BLUR_DEF, ' sigma');

  for I := 0 to TEX_KINDS - 1 do
    begin
      Photos[I] := TMRaster.Create;
      Shadows[I] := TMRaster.Create;
      ShadowSigma[I] := -1;
      BlurMs[I] := 0;
    end;
  Mat := TMRaster.Create;

  { A chart is a feature, not a precondition: built under a guard so a series that
    failed to register costs this cell and not the page. }
  try
    FChart := TChart.Create;
    FChart.ApplyTheme('dark');
    FChart.Title := 'QUEUE PER STRIP';
    FChart.ShowTitle := True;
    FChart.ShowSubTitle := False;
    FChart.ShowAxes := True;
    FChart.Legend.Position := clpTop;
    FChart.Data.AddColumn('i');
    FChart.Data.AddColumn('m');
    FChart.Data.AddColumn('a');
    with FChart.AddSeries('line', 'i', 'm',
      'smooth=false;linewidth=1.6;marker=none') do
      begin
        Name := 'strip';
        Color := C(0.40, 0.88, 1.00, 1);
      end;
    with FChart.AddSeries('line', 'i', 'a',
      'smooth=false;linewidth=2.4;marker=none') do
      begin
        Name := 'average';
        Color := C(1.00, 0.72, 0.30, 1);
      end;
  except
    on E: Exception do
      begin
        Trace('chart:create-raised ' + E.ClassName + ': ' + E.Message);
        FreeAndNil(FChart);
      end;
  end;

  FChartOk := False;
  FChartError := '';
  FChartRows := 0;
  FChartMs := 0;
  FChartRenders := 0;

  PngLoaded := 0;
  PngPainted := 0;
  CornerAl := 0;
  BodyAl := 0;
  CutAl := 0;
  ShadowCorner := 0;
  ShadowBody := 0;
  ShadowCut := 0;
  ColdMs := 0;
  PeakBuild := 0;
  Builds := 0;
  Rebuilds := 0;
  SigmaMoves := 0;
  ColdDone := False;
  SampleCount := 0;
  LastTime := 0;
  Live := 0;
  FieldCount := INST_DEF;
  FOff := OFF_DEF;
  FBlur := BLUR_DEF;
  BlurRadius := 0;
  SubmitMs := 0;
  FrameMs := 0;
  PicMpx := 0;
  ShadMpx := 0;
  FirstUs := 0;
  SteadyUs := 0;
  PeakUs := 0;
  StageW := 0;
  StageH := 0;
end;

destructor TShadowCacheScene.Destroy;
var
  I: Integer;
begin
  FChart.Free;
  for I := 0 to TEX_KINDS - 1 do
    begin
      Photos[I].Free;
      Shadows[I].Free;
    end;
  Mat.Free;
  inherited;
end;

procedure TShadowCacheScene.EnsurePhotos;
var
  I: Integer;
  P: string;
begin
  if Photos[0].Width = TEX_W then
      Exit;
  { The same six plates _297 shows, read from disk when present and painted when
    not, so an exe dropped in an empty folder heals itself.  Both counts are
    reported: read and painted are different claims. }
  PngLoaded := 0;
  PngPainted := 0;
  for I := 0 to TEX_KINDS - 1 do
    begin
      P := ArtifactPath(Format('_tex%d.png', [I]));
      if FileExists(P) then
        begin
          try
            Photos[I].LoadFromFile(P);
            Inc(PngLoaded);
          except
            BuildCard(I, Photos[I]);
            Inc(PngPainted);
          end;
        end
      else
        begin
          BuildCard(I, Photos[I]);
          try
            Photos[I].SaveToFile(P);
          except
            { A read only folder is not a reason to fail the page. }
          end;
          Inc(PngPainted);
        end;
      if Photos[I].Width <> TEX_W then
        begin
          BuildCard(I, Photos[I]);
          Dec(PngLoaded);
        end;
    end;
  ProbeAlpha;
end;

{ The mat: a warm paper, lit from the middle, because a near black shadow at 0.55
  alpha only reads against something lighter than itself. }
procedure TShadowCacheScene.BuildMat;
var
  X, Y: Integer;
  U, V, Vig, Weave, Base: Single;
  R, G, B: Integer;
begin
  if Mat.Width = MAT_W then
      Exit;
  Mat.SetSize(MAT_W, MAT_H);
  for Y := 0 to MAT_H - 1 do
    begin
      V := Y / (MAT_H - 1);
      for X := 0 to MAT_W - 1 do
        begin
          U := X / (MAT_W - 1);
          Base := 0.84 - 0.06 * V;
          Weave := 0.010 * Sin(X * 0.55) + 0.009 * Sin(Y * 0.47);
          Vig := 1 - 0.16 * Sqr(Min(Abs(U - 0.5) * 2, 1)) -
            0.14 * Sqr(Min(Abs(V - 0.5) * 2, 1));
          R := Round(255 * (Base + Weave) * Vig);
          G := Round(255 * (Base * 0.975 + Weave) * Vig);
          B := Round(255 * (Base * 0.925 + Weave) * Vig);
          Mat.Pixel[X, Y] := RColor(ClampByte(R), ClampByte(G), ClampByte(B), 255);
        end;
    end;
  Mat.ReadyBits;
end;

procedure TShadowCacheScene.BuildShadowFor(const AKind: Integer;
  const ASigma: Single);
var
  I, X, Y, W2, H2, R, Al: Integer;
  A, Buf: array of Integer;
begin
  if Photos[AKind].Width <> TEX_W then
      Exit;
  if Shadows[AKind] = nil then
      Exit;
  W2 := SHADOW_W_H;
  H2 := SHADOW_H_H;
  R := Round(ASigma / SHADOW_DOWN);
  if R < 1 then
      R := 1;
  if R > SHADOW_PAD_H - 2 then
      R := SHADOW_PAD_H - 2;

  SetLength(A, W2 * H2);
  SetLength(Buf, W2 * H2);
  for Y := 0 to H2 - 1 do
    for X := 0 to W2 - 1 do
      begin
        Al := 0;
        if (X >= SHADOW_PAD_H) and (Y >= SHADOW_PAD_H) and
          ((X - SHADOW_PAD_H) * SHADOW_DOWN < TEX_W) and
          ((Y - SHADOW_PAD_H) * SHADOW_DOWN < TEX_H) then
            Al := Photos[AKind].PixelAlpha[(X - SHADOW_PAD_H) * SHADOW_DOWN,
              (Y - SHADOW_PAD_H) * SHADOW_DOWN];
        A[Y * W2 + X] := Al;
      end;

  for I := 1 to SHADOW_PASSES do
      ShadowBoxBlur(A, W2, H2, R, Buf);

  Shadows[AKind].SetSize(W2, H2);
  for Y := 0 to H2 - 1 do
    for X := 0 to W2 - 1 do
      begin
        Al := A[Y * W2 + X];
        if Al <= 0 then
            Shadows[AKind].Pixel[X, Y] := RColor(0, 0, 0, 0)
        else
            Shadows[AKind].Pixel[X, Y] := RColor(7, 9, 14, ClampByte(Al));
      end;
  Shadows[AKind].ReadyBits;
  SetLength(A, 0);
  SetLength(Buf, 0);
end;

{ The cache.  Unlike the wall demo this one builds a plate when a kind is first
  drawn, not when the sigma moves: that is what makes the first strip of each kind
  carry the cost and every later strip carry one blend, which is the whole shape of
  the chart.  The first build of a kind is added to ColdMs, so the reported cold
  cost does not depend on how many strips happened to be dealt in the first frame. }
procedure TShadowCacheScene.EnsureShadowOf(const AKind: Integer);
var
  T0: Double;
  Dt: Double;
  FirstBuild: Boolean;
begin
  if (ShadowSigma[AKind] >= 0) and (Abs(ShadowSigma[AKind] - FBlur) <= 0.01) then
      Exit;
  FirstBuild := ShadowSigma[AKind] < 0;
  if not FirstBuild then
    begin
      Inc(Rebuilds);
      { A rebuild changes what the plot is about, so the captured frame is dropped
        and the next frame that holds enough strips is recorded in its place. }
      ChartCaptured := False;
    end;
  T0 := PerfMs;
  BuildShadowFor(AKind, FBlur);
  Dt := PerfMs - T0;
  ShadowSigma[AKind] := FBlur;
  BlurMs[AKind] := Dt;
  Inc(Builds);
  FrameBuildMs := FrameBuildMs + Dt;
  if Dt > PeakBuild then
      PeakBuild := Dt;
  if FirstBuild then
      ColdMs := ColdMs + Dt;
end;

procedure TShadowCacheScene.ProbeAlpha;
begin
  if Photos[0].Width <> TEX_W then
      Exit;
  BodyAl := Photos[0].PixelAlpha[256, 96];
  CornerAl := Photos[0].PixelAlpha[2, 2];
  CutAl := Photos[0].PixelAlpha[505, 10];
end;

{ The field is a lattice of strips inside the cell, shrunk by the reach of the
  current shadow offset so a shadow lands on the mat and not on the page captions. }
procedure TShadowCacheScene.LayoutStrips(const Rc: TDERect; const ATime,
  APad: Single);
var
  I, Cols, Rows, Col, Row, LastN: Integer;
  X0, Y0, X1, Y1, BoxW, BoxH, H, W, CW, CH, CX, CY, Tilt, BW, BH,
    CosA, SinA, SX, SY, SZ: Single;
begin
  X0 := Rc[0, 0] + FIELD_INSET + APad;
  Y0 := Rc[0, 1] + FIELD_INSET + APad;
  X1 := Rc[1, 0] - FIELD_INSET - APad;
  Y1 := Rc[1, 1] - FIELD_INSET - APad;
  BoxW := X1 - X0;
  BoxH := Y1 - Y0;
  if (BoxW < 60) or (BoxH < 60) then
      Exit;

  { Grow rows until the lattice holds the count, then settle on the rows the count
    actually needs so the field fills the cell instead of hanging in its top half. }
  Rows := 1;
  Cols := 1;
  repeat
    H := BoxH / Rows * 0.92;
    W := H * STRIP_ASPECT;
    Cols := Trunc(BoxW / W);
    if Cols < 1 then
        Cols := 1;
    if Cols * Rows >= Live then
        Break;
    Inc(Rows);
  until (Rows >= INST_MAX) or (H < 6);
  Rows := (Live + Cols - 1) div Cols;
  if Rows < 1 then
      Rows := 1;

  CW := BoxW / Cols;
  CH := BoxH / Rows;
  H := Min(CH * 0.92, CW * STRIP_K / STRIP_ASPECT);
  W := H * STRIP_ASPECT;

  { The count rarely divides by the column count, so the last row carries fewer
    strips: they are spread over the full width rather than leaving holes. }
  LastN := Live - (Rows - 1) * Cols;

  for I := 0 to INST_MAX - 1 do
    begin
      Col := I mod Cols;
      Row := (I div Cols) mod Rows;
      SX := SignedBounce(ATime * (0.26 + 0.05 * (I mod 5)) + I * 0.37);
      SY := SignedBounce(ATime * (0.19 + 0.04 * (I mod 4)) + I * 0.61);
      SZ := ZOOM_MIN + (ZOOM_MAX - ZOOM_MIN) *
        SignedBounce(ATime * 0.31 + I * 0.53);
      if (Row = Rows - 1) and (LastN > 0) and (LastN < Cols) then
        begin
          CX := X0 + BoxW * (Col + 0.5) / LastN +
            (SX - 0.5) * DRIFT_AMP * BoxW / LastN;
          CY := Y0 + (Row + 0.5) * CH + (SY - 0.5) * DRIFT_AMP * CH;
        end
      else
        begin
          CX := X0 + (Col + 0.5) * CW + (SX - 0.5) * DRIFT_AMP * CW;
          CY := Y0 + (Row + 0.5) * CH + (SY - 0.5) * DRIFT_AMP * CH;
        end;
      Tilt := DegToRad(4.5 * Sin(ATime * 0.5 + I * 0.8));

      Inst[I].W := W * SZ;
      Inst[I].H := H * SZ;
      Inst[I].Angle := Tilt;
      Inst[I].Kind := (I * 3 + I div Max(Cols, 1)) mod TEX_KINDS;

      { The axis aligned box of a rotated strip, so the clamp holds the picture
        itself inside the stage and not just its centre. }
      CosA := Abs(Cos(Tilt));
      SinA := Abs(Sin(Tilt));
      BW := (Inst[I].W * CosA + Inst[I].H * SinA) * 0.5;
      BH := (Inst[I].W * SinA + Inst[I].H * CosA) * 0.5;
      Inst[I].CX := Min(Max(CX, X0 + BW), X1 - BW);
      Inst[I].CY := Min(Max(CY, Y0 + BH), Y1 - BH);
    end;
end;

procedure TShadowCacheScene.DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
  const Lay: TPageLayout; const ATime: Double);
var
  I, K: Integer;
  Box: TDERect;
  SourP, DestP, SourS, DestS: TDERect;
  SX, SY, OffX, OffY, T0, Us: Single;
  Sum: Double;
  SteadyN: Integer;
begin
  Box := CellBoxOf(Lay.StageCell);
  StageW := Box[1, 0] - Box[0, 0];
  StageH := Box[1, 1] - Box[0, 1];

  DrawHeader(D, Ctx, '298 CACHE', 'SHADOW CACHE FIELD',
    'one shadow per texture, not per instance: a field of strips over six cached blurs');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'INSTANCE FIELD',
    'every strip is shadowed, and all of them blend the same six cached plates',
    'every strip blends one of six cached plates');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'BUILD FRAME',
    'microseconds per strip in the frame that built the six plates, and the running average',
    'the frame that built the plates, and the average');

  if (StageW < 60) or (StageH < 60) then
      Exit;

  SourP := RectV2(0, 0, MAT_W, MAT_H);
  D.DrawPicture(Mat, SourP, Box, 0, 1);

  LayoutStrips(Box, ATime, FOff * 1.35);
  OffX := FOff;
  OffY := FOff * 1.35;

  PicMpx := 0;
  ShadMpx := 0;
  Sum := 0;
  SteadyN := 0;
  FrameBuildMs := 0;
  T0 := PerfMs;
  for I := 0 to Live - 1 do
    begin
      if I > INST_MAX - 1 then
          Break;
      K := Inst[I].Kind;
      if Photos[K].Width <> TEX_W then
          Continue;

      { The measured part: this is where a strip pays for its plate if it is the
        first of its kind under this sigma, and pays only a blend if it is not. }
      Us := PerfMs;
      EnsureShadowOf(K);

      SX := Inst[I].W / TEX_W;
      SY := Inst[I].H / TEX_H;

      SourS := RectV2(0, 0, Shadows[K].Width, Shadows[K].Height);
      DestS := RectV2(Inst[I].CX - Inst[I].W * 0.5 - SHADOW_PAD * SX + OffX,
        Inst[I].CY - Inst[I].H * 0.5 - SHADOW_PAD * SY + OffY,
        Inst[I].CX + Inst[I].W * 0.5 + SHADOW_PAD * SX + OffX,
        Inst[I].CY + Inst[I].H * 0.5 + SHADOW_PAD * SY + OffY);
      D.DrawPicture(Shadows[K], SourS, DestS, Inst[I].Angle, SHADOW_ALPHA);

      SourP := RectV2(0, 0, TEX_W, TEX_H);
      DestP := RectV2(Inst[I].CX - Inst[I].W * 0.5,
        Inst[I].CY - Inst[I].H * 0.5,
        Inst[I].CX + Inst[I].W * 0.5, Inst[I].CY + Inst[I].H * 0.5);
      D.DrawPicture(Photos[K], SourP, DestP, Inst[I].Angle, 1.0);

      InstUs[I] := (PerfMs - Us) * 1000;
      { The first strip of the very first frame is the one number that proves a
        plate was built on demand rather than up front, so it is kept and not
        overwritten by the warm frames that follow. }
      if (I = 0) and (SampleCount = 0) then
          FirstUs := InstUs[0];
      if InstUs[I] > PeakUs then
          PeakUs := InstUs[I];
      { The average is taken from the seventh strip on, so the six builds of the
        first lap do not smear the number the page quotes as the steady cost. }
      if I >= TEX_KINDS then
        begin
          Sum := Sum + InstUs[I];
          Inc(SteadyN);
        end;

      PicMpx := PicMpx + Inst[I].W * Inst[I].H * 0.000001;
      ShadMpx := ShadMpx + (Inst[I].W + OffX) * (Inst[I].H + OffY) * 0.000001;
    end;
  SubmitMs := PerfMs - T0;
  QueueMs := SubmitMs - FrameBuildMs;
  if SteadyN > 0 then
      SteadyUs := Sum / SteadyN
  else
      SteadyUs := 0;

  { Capture the frame that had to build the plates: on a warm frame every strip is
    a blend, and a chart of it would be a flat line that says nothing.  The cell is
    titled for what it shows, so this is a labelled snapshot and not a lie. }
  if (not ChartCaptured) and (Live > TEX_KINDS) then
    begin
      for I := 0 to Live - 1 do
          ChartUs[I] := InstUs[I];
      ChartN := Live;
      ChartCaptured := True;
    end;

  DrawAlphaProof(D, Box);
end;

{ A swatch of one plate on a dark card plate at the bottom left of the stage: the
  transparent margin and the die cut corner let the plate show through, which is
  the shortest way to prove that a strip carries an alpha shape. }
procedure TShadowCacheScene.DrawAlphaProof(D: TDrawEngine; const Rc: TDERect);
const
  PW = 186;
  PH = 86;
var
  Plate, Dest, Sour: TDERect;
begin
  if Photos[0].Width <> TEX_W then
      Exit;
  if (Rc[1, 0] - Rc[0, 0]) < PW + 40 then
      Exit;
  Plate := RectV2(Rc[0, 0] + 14, Rc[1, 1] - PH - 14,
    Rc[0, 0] + 14 + PW, Rc[1, 1] - 14);
  D.FillBox(Plate, C(0.045, 0.055, 0.075, 1));
  D.DrawBox(Plate, C(0.30, 0.40, 0.55, 0.8), 1);
  Dest := RectV2(Plate[0, 0] + 10, Plate[0, 1] + 8, Plate[1, 0] - 10,
    Plate[0, 1] + 8 + (PW - 20) / 2.67);
  Sour := RectV2(0, 0, TEX_W, TEX_H);
  D.DrawPicture(Photos[0], Sour, Dest, 0, 1.0);
  TextAt(D, Plate[0, 0] + 10, Plate[1, 1] - 20, PW - 20,
    'PNG RGBA  alpha 0 / 255  die cut', 9, MutedColor);
end;

procedure TShadowCacheScene.DrawSignal(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, M: Integer;
  Diag, Cap: string;
  Acc: Double;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
  if FChart = nil then
    begin
      TextCenter(D, Plot, 'chart unavailable, see the run log', 12, AmberColor);
      Exit;
    end;
  M := ChartN;
  if M > INST_MAX then
      M := INST_MAX;
  if M < 3 then
    begin
      TextCenter(D, Plot, 'dealing the strips', 12, MutedColor);
      Exit;
    end;

  { Two series on one axis: the queue time of one strip, and the running average.
    The average starts at the plate builds and decays towards the steady cost, which
    is the cache becoming irrelevant to the count. }
  Acc := 0;
  for I := 0 to M - 1 do
    begin
      Acc := Acc + ChartUs[I];
      FChart.Data.SetNumber('i', I, I);
      FChart.Data.SetNumber('m', I, ChartUs[I]);
      FChart.Data.SetNumber('a', I, Acc / (I + 1));
    end;
  FChart.Data.RowCount := M;
  FChartRows := M;
  FChart.ClearReferences;

  FChartOk := FChart.Render(D, Plot, ccmScreen);
  Inc(FChartRenders);
  if not FChartOk then
      FChartError := FChart.LastError
  else
      FChartError := '';
  Diag := FChart.LastDiagnostics;

  { Two caption lines, each with a shorter fallback: the window renders this cell
    422 px wide and a sentence that fits the 1600 px page would run under the sidebar
    there, which reads as a clipped caption and is exactly what a page must not do. }
  Cap := Format('queue %.0f us per strip / six plates cost %.0f ms once',
    [SteadyUs, ColdMs]);
  if not FitsText(D, Cap, 10, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := Format('%.0f us per strip / %.0f ms of plates', [SteadyUs, ColdMs]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 10, InkColor);
  Cap := 'spikes are the plate builds, the tail is one blend';
  if not FitsText(D, Cap, 9.5, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := 'the builds spike once, then it is a blend';
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 9.5, MutedColor);
  if Pos('valid=false', Diag) > 0 then
      TextAt(D, Rc[0, 0] + 18, Rc[0, 1] + 40, Rc[1, 0] - Rc[0, 0] - 36,
        'a series is invalid', 10, AmberColor);
end;

procedure TShadowCacheScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardH, Pitch, Y: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  { The hero number is the queue, not the frame: the page's claim is about the cost
    of a strip, and a first frame that also uploads textures to the GL backend would
    put a number here that has nothing to do with caching.  The frame time is in the
    footer, where it is context rather than headline. }
  Labels[0] := 'QUEUE TOTAL';
  Values[0] := Format('%.2f ms', [QueueMs]);
  Notes[0] := Format('builds %.1f this frame / %d strips', [FrameBuildMs, Live]);
  Accents[0] := AccentColor;

  Labels[1] := 'COMPOSITE';
  Values[1] := Format('%.2f Mpx', [PicMpx + ShadMpx]);
  Notes[1] := Format('%.2f picture / %.2f shadow', [PicMpx, ShadMpx]);
  Accents[1] := GreenColor;

  { The number that proves the cache: six plates cost tens of milliseconds and every
    strip after the sixth is a fraction of one. }
  Labels[2] := 'SHADOW BUILD';
  Values[2] := Format('%.1f ms', [ColdMs]);
  Notes[2] := Format('%d builds %d rebuilds / %d sigma moves', [Builds, Rebuilds,
    SigmaMoves]);
  Accents[2] := AmberColor;

  Labels[3] := 'STRIPS';
  Values[3] := Format('%d / %d', [Live, FieldCount]);
  Notes[3] := Format('%.0f px / sigma %.0f / queue %.0f us', [FOff, FBlur, SteadyUs]);
  Accents[3] := PinkColor;

  CardH := Rc[1, 1] - Rc[0, 1];
  if CardH < 76 then
    begin
      Pitch := (CardH - 4) / 4;
      if Pitch < 20 then
          Exit;
      for K := 0 to 3 do
        begin
          Y := Rc[0, 1] + 2 + K * Pitch;
          TextAt(D, Rc[0, 0] + 44, Y, 200, Labels[K], 9, MutedColor);
          TextAt(D, Rc[0, 0] + 150, Y - 1, 150, Values[K], 10, InkColor);
          TextAt(D, Rc[0, 0] + 300, Y + 1, Rc[1, 0] - Rc[0, 0] - 310, Notes[K],
            8.5, Accents[K]);
        end;
      Exit;
    end;
  for K := 0 to 3 do
      StatCard(D, ColumnRect(Rc, K, 4, CARD_GUTTER), Labels[K], Values[K],
        Notes[K], Accents[K]);
end;

{ ------------------------------- the verdict ------------------------------ }

function TShadowCacheScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  Tot, Cnt, X, Y: Integer;
  RCov: Double;
begin
  Ok := True;
  ALog.Add(Format('cache:strips live=%d of %d frames=%d', [Live, FieldCount,
    SampleCount]));
  ALog.Add(Format('cache:area pic=%.3f shad=%.3f mpx total=%.3f', [PicMpx, ShadMpx,
    PicMpx + ShadMpx]));
  ALog.Add(Format('cache:time submit=%.3f queue=%.3f build=%.3f frame=%.3f',
    [SubmitMs, QueueMs, FrameBuildMs, FrameMs]));
  ALog.Add(Format('cache:queue first=%.0f us steady=%.0f us peak=%.0f us',
    [FirstUs, SteadyUs, PeakUs]));
  ALog.Add(Format('cache:build cold=%.2f peak=%.2f builds=%d rebuilds=%d sigma_moves=%d',
    [ColdMs, PeakBuild, Builds, Rebuilds, SigmaMoves]));
  ALog.Add(Format('cache:plates ms k0=%.2f k1=%.2f k2=%.2f k3=%.2f k4=%.2f k5=%.2f',
    [BlurMs[0], BlurMs[1], BlurMs[2], BlurMs[3], BlurMs[4], BlurMs[5]]));
  ALog.Add(Format('cache:blur sigma=%.1f radius=%d passes=%d pad=%d down=%d alpha=%.2f',
    [FBlur, BlurRadius, SHADOW_PASSES, SHADOW_PAD, SHADOW_DOWN, SHADOW_ALPHA]));
  ALog.Add(Format('cache:alpha png_loaded=%d png_painted=%d corner=%d body=%d cut=%d',
    [PngLoaded, PngPainted, CornerAl, BodyAl, CutAl]));
  ALog.Add('chart:render ok=' + BoolToStr(FChartOk, True) + Format(' renders=%d',
    [FChartRenders]));
  if FChart <> nil then
      ALog.Add(Format('chart:rows=%d series=%d', [FChartRows, FChart.SeriesCount]))
  else
      ALog.Add('chart:rows=0 series=0 (no chart object)');

  { A live window renders one or two frames at the start of the deal, so the field
    is legitimately incomplete and the gate below cannot be applied. }
  if (Live < FieldCount) and (LastTime < FieldCount * DEAL_TIME) then
    begin
      ALog.Add(Format('cache:note still dealing %d of %d at t=%.2f s', [Live,
        FieldCount, LastTime]));
      ALog.Add('cache:state=live');
      Result := True;
      Exit;
    end;

  if Live < INST_MIN then
    begin
      ALog.Add(Format('cache:fail only %d strips were dealt', [Live]));
      Ok := False;
    end;
  if Live < FieldCount then
    begin
      ALog.Add(Format('cache:fail %d of %d strips were dealt', [Live, FieldCount]));
      Ok := False;
    end;
  if PicMpx < 0.10 then
    begin
      ALog.Add(Format('cache:fail the picture area is only %.3f Mpx', [PicMpx]));
      Ok := False;
    end;
  if ShadMpx < 0.13 then
    begin
      ALog.Add(Format('cache:fail the shadow area is only %.3f Mpx', [ShadMpx]));
      Ok := False;
    end;

  { The claim: the six plates are built once, each on first use, and a strip after
    them is a blend.  Three numbers carry it - the builds exist, the first strip is
    much dearer than the steady one, and the whole field queues for less than the
    plates cost to build. }
  if ColdMs < 2 then
    begin
      ALog.Add(Format('cache:fail only %.2f ms of blur was built', [ColdMs]));
      Ok := False;
    end;
  if Builds < TEX_KINDS then
    begin
      ALog.Add(Format('cache:fail only %d plates were built of %d kinds', [Builds,
        TEX_KINDS]));
      Ok := False;
    end;
  if SteadyUs <= 0 then
    begin
      ALog.Add('cache:fail the per strip queue time was never measured');
      Ok := False;
    end
  else if SteadyUs > 500 then
    begin
      ALog.Add(Format('cache:fail one strip queues in %.0f us, which is not a blend',
        [SteadyUs]));
      Ok := False;
    end;
  if FirstUs <= SteadyUs * 2 then
    begin
      ALog.Add(Format('cache:fail the first strip of the first frame took %.0f us ' +
        'against a steady %.0f us, so no plate was built on it', [FirstUs, SteadyUs]));
      Ok := False;
    end;
  if PeakUs < 1000 then
    begin
      ALog.Add(Format('cache:fail the dearest strip was %.0f us, so no plate build ' +
        'was ever measured', [PeakUs]));
      Ok := False;
    end;
  if (ColdMs > 0) and (QueueMs >= ColdMs) then
    begin
      ALog.Add(Format('cache:fail queueing %d strips took %.3f ms of pure queue, no ' +
        'cheaper than the %.3f ms of plates', [Live, QueueMs, ColdMs]));
      Ok := False;
    end
  else
      ALog.Add(Format('cache:claim %d strips queue in %.3f ms against %.3f ms of ' +
        'plate build', [Live, QueueMs, ColdMs]));

  { The alpha of a strip has to be the alpha of its plate, and the shadow has to be
    that alpha blurred: empty at the die cut, solid behind the body.  A rectangular
    shadow would read the same at both points. }
  if (CornerAl > 0) or (BodyAl < 250) or (CutAl > 0) then
    begin
      ALog.Add('cache:fail the strip alpha does not match the plate');
      Ok := False;
    end;
  if (PngLoaded + PngPainted) < TEX_KINDS then
    begin
      ALog.Add(Format('cache:fail only %d of %d strips came from a file',
        [PngLoaded + PngPainted, TEX_KINDS]));
      Ok := False;
    end;
  if Shadows[0].Width > 0 then
    begin
      ShadowCorner := Shadows[0].PixelAlpha[SHADOW_PAD_H div 2 + 1,
        SHADOW_PAD_H div 2 + 1];
      ShadowBody := Shadows[0].PixelAlpha[SHADOW_PAD_H + (TEX_W div
        SHADOW_DOWN) div 2, SHADOW_PAD_H + (TEX_H div SHADOW_DOWN) div 2];
      ShadowCut := Shadows[0].PixelAlpha[SHADOW_PAD_H + 505 div SHADOW_DOWN,
        SHADOW_PAD_H + 10 div SHADOW_DOWN];
      ALog.Add(Format('cache:shadowprobe size=%dx%d corner=%d body=%d cut=%d',
        [Shadows[0].Width, Shadows[0].Height, ShadowCorner, ShadowBody, ShadowCut]));
      if ShadowBody < 200 then
        begin
          ALog.Add(Format('cache:fail the plate is only %d in the body, it is not ' +
            'the alpha', [ShadowBody]));
          Ok := False;
        end;
      if ShadowCut > ShadowBody - 20 then
        begin
          ALog.Add(Format('cache:fail the plate reads %d at the die cut and %d in ' +
            'the body, so it came from a rectangle', [ShadowCut, ShadowBody]));
          Ok := False;
        end;

      { Coverage on a lattice: a plate that lost its alpha would be invisible here
        while still being drawn. }
      Cnt := 0;
      Tot := 0;
      for Y := 0 to Shadows[0].Height - 1 do
        for X := 0 to Shadows[0].Width - 1 do
          if ((X mod 11) = 0) and ((Y mod 11) = 0) then
            begin
              Inc(Tot);
              if Shadows[0].PixelAlpha[X, Y] > 8 then
                  Inc(Cnt);
            end;
      RCov := Cnt * 100 / Max(1, Tot);
      ALog.Add(Format('cache:shadowcov cover=%.1f%%', [RCov]));
      if (RCov < 20) or (RCov > 95) then
        begin
          ALog.Add(Format('cache:fail the blurred plate covers %.1f %%', [RCov]));
          Ok := False;
        end;
    end;

  if FChartRows < 3 then
    begin
      ALog.Add(Format('cache:fail the chart holds %d rows', [FChartRows]));
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('cache:fail the chart did not render');
      Ok := False;
    end;
  if FChart = nil then
    begin
      ALog.Add('cache:fail the chart object was never built');
      Ok := False;
    end
  else if FChart.SeriesCount < 2 then
    begin
      ALog.Add('cache:fail the chart has fewer than two series');
      Ok := False;
    end;

  if Ok then
      ALog.Add('cache:state=ok')
  else
      ALog.Add('cache:state=fail');
  Result := Ok;
end;

procedure TShadowCacheScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  OldSigma: Single;
  T0: Double;
begin
  T0 := PerfMs;
  EnsurePhotos;
  BuildMat;

  Lay := LayoutOf(Ctx.Width, Ctx.Height);

  FieldCount := Trunc(ClampS(Ctx.LiveParam[0], INST_MIN, INST_MAX));
  FOff := ClampS(Ctx.LiveParam[1], OFF_MIN, OFF_MAX);
  OldSigma := FBlur;
  FBlur := ClampS(Ctx.LiveParam[2], BLUR_MIN, BLUR_MAX);
  BlurRadius := Round(FBlur);
  if BlurRadius < 1 then
      BlurRadius := 1;

  { The sigma is the key the plates are held against.  Moving it does not rebuild
    anything by itself: the plates go stale and the next strip of each kind pays.
    That is why one counter is about moves and the other about builds. }
  if ColdDone and (Abs(OldSigma - FBlur) > 0.01) then
      Inc(SigmaMoves);

  { Deal the field: strip N lands DEAL_TIME seconds after strip 0, then stops. }
  Live := 1 + Trunc(Ctx.Time / DEAL_TIME);
  if Live > FieldCount then
      Live := FieldCount;
  if Live > INST_MAX then
      Live := INST_MAX;
  if Live < 1 then
      Live := 1;

  DrawPage(D, Ctx, Lay, Ctx.Time);
  DrawSignal(D, Lay.SignalCell);
  FrameMs := PerfMs - T0;
  DrawCards(D, Lay.CardRow);
  DrawFooter(D, Ctx, Format('the plates are keyed on sigma: %d builds, %d rebuilds, ' +
    '%.0f us per strip afterwards, %.1f ms frame', [Builds, Rebuilds, SteadyUs,
    FrameMs]));

  if not ColdDone then
      ColdDone := True;
  LastTime := Ctx.Time;
  Inc(SampleCount);
end;

procedure TShadowCacheScene.Report(const ALog: TStrings);
begin
  EnsurePhotos;
  BuildMat;
  CheckReadings(ALog);
end;

function NewShadowCacheScene: TDemoScene;
begin
  Result := TShadowCacheScene.Create;
end;

end.
