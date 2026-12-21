unit _323_ShadowWallLabScene;

{ Delphi 13 / FMX demo _297_ShadowWallLab, ported to Lazarus 4.8 + FPC 3.2.2
  as _323_ShadowWallLab (the 297 number is taken by the alpha texture generator).

  The page is a full screen wall of photo cards, each one a 512 x 192 RGBA plate
  with a rounded corner and a die cut top right corner, and each one casting a
  blurred shadow of its own alpha channel.

  PORT NOTE - THE SHADOW IS OURS NOW
  ----------------------------------
  The FMX demo casts its shadows with D.BeginCaptureShadow / EndCaptureShadow: the
  engine blurs the alpha of a TDETexture and queues a black copy under the picture.
  The LCL / OpenGL backend has no such branch at all - its DrawPicture accepts only
  a TMRaster and ignores the shadow flag - so a straight port would draw six clean
  cards and cast nothing, while the log happily reported "shadow alpha=0.58".

  So the shadow is built here, explicitly, and that turns out to be the better demo:

    * the alpha of the card is lifted into a padded coverage buffer;
    * three box passes per axis approximate the gaussian (radius = sigma);
    * the result becomes a dark plate whose alpha is the blurred coverage;
    * it is drawn under the card, offset, rotated with the card, at SHADOW_ALPHA.

  The cache claim survives exactly as in the original, and is now measurable
  instead of implied: a blur is keyed on the sigma, so moving BLUR throws all six
  away and the next frame pays to rebuild them.  The log reports the build time of
  the cold frame and of the steady frame separately, which is the whole point of
  the page - a shadow pass is a per texture cost paid once, not a per frame cost.

  Reads its own six cards, written beside the exe on first run:
    _323_ShadowWallLab_tex0.png .. _tex5.png

  Live: LAYERS (cards in the pile), OFFSET (px), BLUR (sigma).
}

{$MODE DELPHI}{$H+}{$POINTERMATH ON}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  Z.DrawEngine, Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base,
  { The series registry is filled by unit initialisation, so the unit that owns the
    series type has to be named here.  Leaving it out is not a compile error: the
    chart raises 'Unknown chart series type' the first time it is asked for a line. }
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.AlphaCards;

const
  TEX_W = CARD_W;
  TEX_H = CARD_H;
  TEX_KINDS = CARD_KINDS;

  { The shadow buffer needs room for the blur to spread outwards, or the blur eats
    into the card instead of feathering past it.  40 px covers a sigma of 13 with the
    three pass kernel used below; beyond that the edge flattens, which is visible in
    the numbers rather than hidden. }
  SHADOW_PAD = 40;
  SHADOW_PASSES = 3;
  SHADOW_ALPHA = 0.58;

  { A soft shadow carries no high frequencies, so the plate is built at half
    resolution and stretched when it is drawn: six blurs then cost a quarter of what
    they would at full size, and nothing in the picture can tell.  The cost of the
    cold frame is reported, so the saving is a number and not a claim. }
  SHADOW_DOWN = 2;
  SHADOW_PAD_H = SHADOW_PAD div SHADOW_DOWN;
  SHADOW_W_H = TEX_W div SHADOW_DOWN + SHADOW_PAD_H * 2;
  SHADOW_H_H = TEX_H div SHADOW_DOWN + SHADOW_PAD_H * 2;

  MAT_W = 512;
  MAT_H = 256;

  MAX_CARDS = 16;
  CELL_COLS = 3;
  CELL_ROWS = 3;

  LAYERS_MIN = 1;
  LAYERS_MAX = 16;
  LAYERS_DEF = 10;
  OFF_MIN = 2;
  OFF_MAX = 26;
  OFF_DEF = 18;
  BLUR_MIN = 1;
  BLUR_MAX = 16;
  BLUR_DEF = 7;

  { Seconds between two cards landing, so the pile builds up in front of the viewer
    instead of appearing complete. }
  DEAL_TIME = 0.14;

  CARD_DRIFT = 1.15;

  { Bounce: a ping pong wave drives both the travel across the stage and the zoom of
    each card.  The travel is a fraction of the stage box, so the wall bounces off the
    four walls instead of leaving them.  The fraction is deliberately small: the point
    of the page is a wall of pictures, so the cards have to keep reading as a wall, and
    a card that wandered a quarter of the box would bury the ones under it and hide the
    very shadows this page is about. }
  BOUNCE_AMP = 0.12;
  BOUNCE_SMIN = 0.88;
  BOUNCE_SMAX = 1.12;

  RING = 64;

  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
  { One card: where it is drawn and which picture it shows.  Angles are radians;
    the layout is rebuilt every frame so the drift is free. }
  TCard = record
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

  TShadowWallScene = class(TDemoScene)
  private
    Cards: array [0 .. MAX_CARDS - 1] of TCard;
    Photos: array [0 .. TEX_KINDS - 1] of TMRaster;
    Shadows: array [0 .. TEX_KINDS - 1] of TMRaster;
    Mat: TMRaster;

    ShadowSigma: Single;
    ShadowReady: Boolean;
    BuiltThisFrame: Integer;
    ColdMs: Double;
    SteadyMs: Double;
    PeakBuild: Double;
    ColdDone: Boolean;
    SigmaMoves: Integer;

    FChart: TChart;
    FChartOk: Boolean;
    FChartRenders: Integer;
    FChartRows: Integer;
    FChartError: string;
    FChartMs: Double;

    SampleCount: Integer;
    LastTime: Double;

    Live: Integer;
    Layers: Integer;
    FOff: Single;
    FBlur: Single;
    BlurRadius: Integer;

    SubmitMs: Double;
    FrameMs: Double;
    PicMpx: Single;
    ShadMpx: Single;

    StageW: Single;
    StageH: Single;

    CornerAl: Integer;
    BodyAl: Integer;
    CutAl: Integer;
    PngLoaded: Integer;
    PngPainted: Integer;
    ShadowCorner: Integer;
    ShadowBody: Integer;
    ShadowCut: Integer;

    procedure EnsurePhotos;
    procedure BuildMat;
    procedure BuildShadowFor(const AKind: Integer; const ASigma: Single);
    procedure EnsureShadows(const ASigma: Single);
    procedure ProbeShadow;
    procedure LayoutCards(const Rc: TDERect; const ATime: Double);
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

function NewShadowWallScene: TDemoScene;

implementation

{ ------------------------------ small helpers ------------------------------ }

function SignedBounce(const X: Single): Single;
begin
  { A ping pong in 0..1: it rises for half a period and falls for the other half,
    with no discontinuity at the turn, which is why the bounce reads as a bounce. }
  Result := Abs(Frac(X) * 2 - 1);
end;

function FitsText(D: TDrawEngine; const S: string; const ASize,
  AMaxW: Single): Boolean;
begin
  Result := (S = '') or (D.GetTextSize(S, ASize)[0] * 1.20 <= AMaxW);
end;

{ Clamp through parameters, never through a cast.  In FPC a typecast such as
  Single(1) is not a value conversion but a hard reinterpretation of the memory at
  that address, so `Single(OFF_MIN)` silently reads 0.  Passing the integer to a
  Single parameter converts it properly, and the branches below say what they mean
  without depending on which Min/Max overload the compiler happens to pick. }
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
  D.FillBox(Box, C(0.020, 0.030, 0.050, 1));
  D.DrawBox(Box, C(0.20, 0.28, 0.40, 0.55), 1);
end;

{ ------------------------------- the shadow ------------------------------- }

{ Three box passes per axis.  A box blur is a moving average, so three of them give
  a curve that is within a couple of percent of a gaussian while costing one add and
  one subtract per pixel - which is what makes "rebuild six of these on a slider
  move" a cost a person can feel rather than a pause they cannot explain.

  A is read and written, B is scratch, so the caller can loop the passes without
  copying anything back.  Edges replicate, or the plate would darken at the border
  and the shadow would gain a frame it should not have. }
procedure ShadowBoxBlur(var A: array of Integer; const AW, AH,
  AR: Integer; var B: array of Integer);
var
  X, Y, I, Sum, Span, L, R: Integer;
begin
  if AR < 1 then
      Exit;
  Span := AR * 2 + 1;
  { Horizontal, edges replicated so the buffer does not darken at the border. }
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
  { Vertical. }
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

constructor TShadowWallScene.Create;
var
  I: Integer;
begin
  Meta.FileBase := '_323_ShadowWallLab';
  Meta.Title := 'ALPHA SHADOW WALL';
  Meta.Subtitle :=
    'every card is a photo with a shaped alpha, and every card casts a blurred shadow of that shape';
  Meta.Description :=
    'RGBA cards -> padded coverage buffer -> three pass gaussian -> offset shadow under the picture';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'LAYERS', LAYERS_MIN, LAYERS_MAX, LAYERS_DEF, ' cards');
  SetLiveParamSpec(1, 'OFFSET', OFF_MIN, OFF_MAX, OFF_DEF, ' px');
  SetLiveParamSpec(2, 'BLUR', BLUR_MIN, BLUR_MAX, BLUR_DEF, ' sigma');

  for I := 0 to TEX_KINDS - 1 do
    begin
      Photos[I] := TMRaster.Create;
      Shadows[I] := TMRaster.Create;
    end;
  Mat := TMRaster.Create;

  { The chart is built in a try block on purpose: a demo constructor that raises
    before the form exists takes the whole page down with a modal box, and a missing
    chart must degrade to a page without a chart instead. }
  try
  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'AREA PER CARD';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Legend.Position := clpTop;
  FChart.Data.AddColumn('i');
  FChart.Data.AddColumn('p');
  FChart.Data.AddColumn('s');
  with FChart.AddSeries('line', 'i', 'p',
    'smooth=false;linewidth=2.2;marker=none') do
    begin
      Name := 'picture';
      Color := C(0.40, 0.80, 1.00, 1);
    end;
  with FChart.AddSeries('line', 'i', 's',
    'smooth=false;linewidth=2.2;marker=none') do
    begin
      Name := 'shadow';
      Color := C(1.00, 0.70, 0.30, 1);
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

  ShadowSigma := -1;
  ShadowReady := False;
  BuiltThisFrame := 0;
  ColdMs := 0;
  SteadyMs := 0;
  PeakBuild := 0;
  ColdDone := False;
  SigmaMoves := 0;
  SampleCount := 0;
  LastTime := 0;
  Live := 0;
  Layers := LAYERS_DEF;
  FOff := OFF_DEF;
  FBlur := BLUR_DEF;
  BlurRadius := 0;
  SubmitMs := 0;
  FrameMs := 0;
  PicMpx := 0;
  ShadMpx := 0;
  StageW := 0;
  StageH := 0;
  CornerAl := 0;
  BodyAl := 0;
  CutAl := 0;
  PngLoaded := 0;
  PngPainted := 0;
  ShadowCorner := 0;
  ShadowBody := 0;
  ShadowCut := 0;
end;

destructor TShadowWallScene.Destroy;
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

procedure TShadowWallScene.EnsurePhotos;
var
  I: Integer;
  P: string;
begin
  if Photos[0].Width = TEX_W then
      Exit;
  { The six cards are the same plates the alpha demo shows.  They are read from
    disk when all six files are present, and rebuilt otherwise, so an exe dropped in
    an empty folder heals itself instead of drawing six black rectangles.  Both
    counts are reported, because "read from disk" and "painted by code" are not the
    same claim and the log should not blur them. }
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
            { A damaged file must not stop the page: the arithmetic copy follows. }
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
  BodyAl := Photos[0].PixelAlpha[256, 96];
  CornerAl := Photos[0].PixelAlpha[2, 2];
  CutAl := Photos[0].PixelAlpha[505, 10];
end;

{ A mat, not a black plate: a shadow can only be read against something lighter than
  itself, and the FMX original used a photo of a table for exactly that reason.  This
  one is a warm paper wall, painted here so the demo needs no extra file: at 0.58
  alpha a near black shadow lands around a third of the paper's brightness, which is
  the range a person reads as shade. }
procedure TShadowWallScene.BuildMat;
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
          { The wall is lit from the middle: a wider, softer vignette than a texture
            would need, because the shadow contrast has to survive at the corners. }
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

procedure TShadowWallScene.BuildShadowFor(const AKind: Integer;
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
  { Sigma is in card pixels; the buffer is coarser, so the radius follows it. }
  R := Round(ASigma / SHADOW_DOWN);
  if R < 1 then
      R := 1;
  if R > SHADOW_PAD_H - 2 then
      R := SHADOW_PAD_H - 2;

  SetLength(A, W2 * H2);
  SetLength(Buf, W2 * H2);

  { Lift the alpha into the padded buffer.  Outside the card the coverage is zero,
    which is what lets the blur feather outwards instead of clipping at the plate. }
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
            { A shadow is not black at full strength: the plate is a cool near black,
              so it reads as shade on a warm mat rather than as a hole. }
            Shadows[AKind].Pixel[X, Y] := RColor(7, 9, 14, ClampByte(Al));
      end;
  Shadows[AKind].ReadyBits;
  SetLength(A, 0);
  SetLength(Buf, 0);
end;

{ The cache.  Keyed on the sigma, because that is the only input the blur has: same
  sigma, same plate, and a slider move throws all six away. }
procedure TShadowWallScene.EnsureShadows(const ASigma: Single);
var
  K: Integer;
  T0: Double;
  Dt: Double;
begin
  BuiltThisFrame := 0;
  Dt := 0;
  if (not ShadowReady) or (Abs(ShadowSigma - ASigma) > 0.01) then
    begin
      T0 := PerfMs;
      for K := 0 to TEX_KINDS - 1 do
          BuildShadowFor(K, ASigma);
      Dt := PerfMs - T0;
      BuiltThisFrame := TEX_KINDS;
      if ShadowReady then
          Inc(SigmaMoves);
      ShadowSigma := ASigma;
      ShadowReady := True;
      if Dt > PeakBuild then
          PeakBuild := Dt;
    end;
  BlurRadius := Round(ASigma);
  if BlurRadius < 1 then
      BlurRadius := 1;
  if ColdDone then
      SteadyMs := Dt
  else
    begin
      ColdMs := Dt;
      ColdDone := True;
    end;
end;

{ The three points that tell a shaped shadow from a rectangular one.  They are read
  during the render, not only in the report, because the card row on the page has to
  show the numbers of the plate that is actually on screen.

  The plate is half resolution, so card coordinates are mapped onto it rather than
  assumed to be one to one. }
procedure TShadowWallScene.ProbeShadow;
begin
  if (Shadows[0] = nil) or (Shadows[0].Width <= 0) then
      Exit;
  ShadowCorner := Shadows[0].PixelAlpha[SHADOW_PAD_H div 2 + 1,
    SHADOW_PAD_H div 2 + 1];
  ShadowBody := Shadows[0].PixelAlpha[SHADOW_PAD_H + (TEX_W div SHADOW_DOWN) div 2,
    SHADOW_PAD_H + (TEX_H div SHADOW_DOWN) div 2];
  ShadowCut := Shadows[0].PixelAlpha[SHADOW_PAD_H + 505 div SHADOW_DOWN,
    SHADOW_PAD_H + 10 div SHADOW_DOWN];
end;

{ The wall is a three by three sheet of photo cards that meets the stage edge to
  edge, so the stage is literally a full screen of pictures.  The tenth layer and
  beyond pile up in the middle: that is where the big soft shadow and the extra fill
  come from. }
procedure TShadowWallScene.LayoutCards(const Rc: TDERect; const ATime: Double);
const
  ANG: array [0 .. 5] of Single = (-9.5, 7.2, -4.4, 10.5, -7.8, 3.6);
var
  I, Col, Row, Ring: Integer;
  BoxW, BoxH, CW, CH, W, H, CX, CY, Tilt, HW, HH, S, CosA, SinA: Single;
  SX, SY, SZ: Single;
begin
  BoxW := Rc[1, 0] - Rc[0, 0];
  BoxH := Rc[1, 1] - Rc[0, 1];
  if (BoxW < 40) or (BoxH < 40) then
      Exit;

  CW := BoxW / CELL_COLS;
  CH := BoxH / CELL_ROWS;

  for I := 0 to MAX_CARDS - 1 do
    begin
      Col := I mod CELL_COLS;
      Row := (I div CELL_COLS) mod CELL_ROWS;
      Ring := I div (CELL_COLS * CELL_ROWS);

      S := 0.94 + 0.12 * Abs(Sin(I * 1.7 + 0.9));
      if Ring = 0 then
        begin
          W := CW * 1.02 * S;
          H := CH * 1.02 * S;
          CX := Rc[0, 0] + (Col + 0.5) * CW + CW * 0.02 * Sin(I * 2.3);
          CY := Rc[0, 1] + (Row + 0.5) * CH + CH * 0.02 * Cos(I * 1.7);
        end
      else
        begin
          W := BoxW * 0.52 * S;
          H := W / 2.55;
          CX := (Rc[0, 0] + Rc[1, 0]) * 0.5 + BoxW * 0.10 * Sin(I * 1.9);
          CY := (Rc[0, 1] + Rc[1, 1]) * 0.5 + BoxH * 0.13 * Cos(I * 1.4);
        end;

      { Bounce: the card travels across the stage and zooms, both on ping pong waves
        with a per card rate and phase so ten cards never move in step.  The clamp
        below is what turns the travel into a bounce off the walls. }
      SX := SignedBounce(ATime * (0.45 + 0.08 * (I mod 5)) + I * 0.37);
      SY := SignedBounce(ATime * (0.34 + 0.06 * (I mod 4)) + I * 0.61);
      CX := CX + (SX - 0.5) * BOUNCE_AMP * BoxW;
      CY := CY + (SY - 0.5) * BOUNCE_AMP * BoxH;
      SZ := BOUNCE_SMIN + (BOUNCE_SMAX - BOUNCE_SMIN) *
        SignedBounce(ATime * 0.36 + I * 0.53);
      W := W * SZ;
      H := H * SZ;

      Tilt := DegToRad(ANG[I mod 6] + CARD_DRIFT * Sin(ATime * 0.62 + I * 0.87));

      { Keep the rotated card - and therefore its shadow - inside the stage box.
        Z.DrawEngine has no clip rectangle, so a card that overhangs the box would
        paint its picture and its shadow over the page captions. }
      CosA := Abs(Cos(Tilt));
      SinA := Abs(Sin(Tilt));
      HW := (W * CosA + H * SinA) * 0.5;
      HH := (W * SinA + H * CosA) * 0.5;
      if (HW * 2 > BoxW) and (HW > 0) then
        begin
          S := BoxW / (HW * 2);
          W := W * S;
          H := H * S;
          HW := HW * S;
          HH := HH * S;
        end;
      if (HH * 2 > BoxH) and (HH > 0) then
        begin
          S := BoxH / (HH * 2);
          W := W * S;
          H := H * S;
          HW := HW * S;
          HH := HH * S;
        end;
      CX := Min(Max(CX, Rc[0, 0] + HW), Rc[1, 0] - HW);
      CY := Min(Max(CY, Rc[0, 1] + HH), Rc[1, 1] - HH);

      Cards[I].CX := CX;
      Cards[I].CY := CY;
      Cards[I].W := W;
      Cards[I].H := H;
      Cards[I].Angle := Tilt;
      Cards[I].Kind := (I + 2 * (I div 3) + Ring * 3) mod TEX_KINDS;
    end;
end;

procedure TShadowWallScene.DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
  const Lay: TPageLayout; const ATime: Double);
var
  I, K: Integer;
  Box: TDERect;
  SourP, DestP, SourS, DestS: TDERect;
  SX, SY, OffX, OffY: Single;
  T0: Double;
begin
  Box := CellBoxOf(Lay.StageCell);
  StageW := Box[1, 0] - Box[0, 0];
  StageH := Box[1, 1] - Box[0, 1];

  DrawHeader(D, Ctx, '297 SHADOW', 'ALPHA SHADOW WALL',
    'every card is a photo with a shaped alpha, and every card casts a blurred shadow of that shape');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'FULL SCREEN CARD WALL',
    'the cards bounce off the stage walls and zoom: the shadow follows the alpha, not the size',
    'the cards bounce and zoom inside the stage');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'COMPOSITE AREA',
    'picture and shadow megapixels, card by card: the shadow pass doubles the fill',
    'picture and shadow area per card');

  if (StageW < 40) or (StageH < 40) then
      Exit;

  SourP := RectV2(0, 0, MAT_W, MAT_H);
  D.DrawPicture(Mat, SourP, Box, 0, 1);

  LayoutCards(Box, ATime);
  OffX := FOff;
  OffY := FOff * 1.35;

  PicMpx := 0;
  ShadMpx := 0;
  T0 := PerfMs;
  for I := 0 to Live - 1 do
    begin
      if I > MAX_CARDS - 1 then
          Break;
      K := Cards[I].Kind;
      if (Photos[K].Width <> TEX_W) or (Shadows[K].Width <= 0) then
          Continue;

      SX := Cards[I].W / TEX_W;
      SY := Cards[I].H / TEX_H;

      { Shadow first, then the picture, one card at a time.  Queuing every shadow
        first would land them all on the mat under the whole pile; this way card N's
        shadow falls on the cards already drawn under it and the pile reads as a
        pile. }
      SourS := RectV2(0, 0, Shadows[K].Width, Shadows[K].Height);
      DestS := RectV2(Cards[I].CX - Cards[I].W * 0.5 - SHADOW_PAD * SX + OffX,
        Cards[I].CY - Cards[I].H * 0.5 - SHADOW_PAD * SY + OffY,
        Cards[I].CX + Cards[I].W * 0.5 + SHADOW_PAD * SX + OffX,
        Cards[I].CY + Cards[I].H * 0.5 + SHADOW_PAD * SY + OffY);
      D.DrawPicture(Shadows[K], SourS, DestS, Cards[I].Angle, SHADOW_ALPHA);

      SourP := RectV2(0, 0, TEX_W, TEX_H);
      DestP := RectV2(Cards[I].CX - Cards[I].W * 0.5,
        Cards[I].CY - Cards[I].H * 0.5,
        Cards[I].CX + Cards[I].W * 0.5, Cards[I].CY + Cards[I].H * 0.5);
      D.DrawPicture(Photos[K], SourP, DestP, Cards[I].Angle, 1.0);

      PicMpx := PicMpx + Cards[I].W * Cards[I].H * 0.000001;
      ShadMpx := ShadMpx + (Cards[I].W + OffX) * (Cards[I].H + OffY) * 0.000001;
    end;
  SubmitMs := PerfMs - T0;

  DrawAlphaProof(D, Box);
end;

{ A swatch of one card on a dark plate at the bottom left of the stage: the
  transparent margin and the die cut corner let the plate show through, which is the
  shortest way for this page to prove that a card carries an alpha channel. }
procedure TShadowWallScene.DrawAlphaProof(D: TDrawEngine; const Rc: TDERect);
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

procedure TShadowWallScene.DrawSignal(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, M: Integer;
  Diag, Cap: string;
  Shad: Single;
  T0: Double;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
  if FChart = nil then
    begin
      { The chart is a feature, not a precondition: if it could not be built the
        cell says so and the rest of the page still measures the shadow. }
      TextCenter(D, Plot, 'chart unavailable, see the run log', 12, AmberColor);
      Exit;
    end;
  M := Live;
  if M > MAX_CARDS then
      M := MAX_CARDS;
  if M < 3 then
    begin
      TextCenter(D, Plot, 'dealing the cards', 12, MutedColor);
      Exit;
    end;

  for I := 0 to M - 1 do
    begin
      Shad := (Cards[I].W + FOff) * (Cards[I].H + FOff * 1.35) * 0.000001;
      FChart.Data.SetNumber('i', I, I);
      FChart.Data.SetNumber('p', I, Cards[I].W * Cards[I].H * 0.000001);
      FChart.Data.SetNumber('s', I, Shad);
    end;
  FChart.Data.RowCount := M;
  FChartRows := M;
  FChart.ClearReferences;

  T0 := PerfMs;
  FChartOk := FChart.Render(D, Plot, ccmScreen);
  FChartMs := PerfMs - T0;
  Inc(FChartRenders);
  if not FChartOk then
      FChartError := FChart.LastError
  else
      FChartError := '';
  Diag := FChart.LastDiagnostics;

  { Each caption has a fallback.  The window renders this cell 422 px wide, and a
    sentence that fits the 1600 px page would run under the sidebar there - a
    clipped caption is the one thing a page must never ship. }
  Cap := Format('%.3f Mpx picture  +  %.3f Mpx shadow  =  %.3f Mpx blended',
    [PicMpx, ShadMpx, PicMpx + ShadMpx]);
  if not FitsText(D, Cap, 10, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := Format('%.3f + %.3f = %.3f Mpx', [PicMpx, ShadMpx, PicMpx + ShadMpx]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 10, InkColor);
  Cap := 'per card, so moving OFFSET pulls the shadow curve off the picture curve';
  if not FitsText(D, Cap, 10, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := 'OFFSET pulls the shadow curve off the picture curve';
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 10, MutedColor);
  if Pos('valid=false', Diag) > 0 then
      TextAt(D, Rc[0, 0] + 18, Rc[0, 1] + 40, Rc[1, 0] - Rc[0, 0] - 36,
        'a series is invalid', 10, AmberColor);
end;

procedure TShadowWallScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardH, Pitch, Y, Over: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  if StageW * StageH > 0 then
      Over := (PicMpx + ShadMpx) / (StageW * StageH * 0.000001)
  else
      Over := 0;

  Labels[0] := 'FRAME TIME';
  Values[0] := Format('%.2f ms', [FrameMs]);
  Notes[0] := Format('cells only / submit %.2f / %d cards', [SubmitMs, Live]);
  Accents[0] := AccentColor;

  Labels[1] := 'COMPOSITE';
  Values[1] := Format('%.2f Mpx', [PicMpx + ShadMpx]);
  Notes[1] := Format('%.2f picture / %.2f shadow / x%.1f stage', [PicMpx,
    ShadMpx, Over]);
  Accents[1] := GreenColor;

  { The one number that proves a blur was built: the cold frame pays for six of
    them, and no later frame pays again unless the sigma moves. }
  Labels[2] := 'SHADOW BUILD';
  Values[2] := Format('%.1f ms', [PeakBuild]);
  Notes[2] := Format('cold %.1f  /  now %.2f  /  %d sigma moves', [ColdMs,
    SteadyMs, SigmaMoves]);
  Accents[2] := AmberColor;

  Labels[3] := 'CUT SHADOW';
  Values[3] := Format('%d / %d', [ShadowCut, ShadowBody]);
  Notes[3] := Format('alpha at the cut / in the body, sigma %.0f', [FBlur]);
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

function TShadowWallScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  Tot, Cnt, X, Y: Integer;
  RCov: Double;
begin
  Ok := True;
  ALog.Add(Format('wall:cards live=%d layers=%d frames=%d', [Live, Layers,
    SampleCount]));
  ALog.Add(Format('wall:area pic=%.3f shad=%.3f mpx total=%.3f', [PicMpx, ShadMpx,
    PicMpx + ShadMpx]));
  ALog.Add(Format('wall:time submit=%.3f frame=%.3f', [SubmitMs, FrameMs]));
  ALog.Add(Format('wall:build cold=%.2f peak=%.2f steady=%.2f sigma_moves=%d built=%d',
    [ColdMs, PeakBuild, SteadyMs, SigmaMoves, BuiltThisFrame]));
  ALog.Add(Format('wall:blur sigma=%.1f radius=%d passes=%d pad=%d down=%d alpha=%.2f',
    [FBlur, BlurRadius, SHADOW_PASSES, SHADOW_PAD, SHADOW_DOWN, SHADOW_ALPHA]));
  ALog.Add('chart:render ok=' + BoolToStr(FChartOk, True) + Format(' ms=%.2f renders=%d',
    [FChartMs, FChartRenders]));
  if FChart <> nil then
      ALog.Add(Format('chart:rows=%d series=%d', [FChartRows, FChart.SeriesCount]))
  else
      ALog.Add('chart:rows=0 series=0 (no chart object)');

  { A live window renders one or two frames at the start of the deal, so the pile is
    legitimately incomplete and the gate below cannot be applied. }
  if (Live < Layers) and (LastTime < Layers * DEAL_TIME) then
    begin
      ALog.Add(Format('wall:note still dealing %d of %d at t=%.2f s', [Live, Layers,
        LastTime]));
      ALog.Add('wall:state=live');
      Result := True;
      Exit;
    end;

  if Live < 3 then
    begin
      ALog.Add(Format('wall:fail only %d cards were dealt', [Live]));
      Ok := False;
    end;
  if Live < Layers then
    begin
      ALog.Add(Format('wall:fail %d of %d cards were dealt', [Live, Layers]));
      Ok := False;
    end;
  if PicMpx < 0.22 then
    begin
      ALog.Add(Format('wall:fail the picture area is only %.3f Mpx', [PicMpx]));
      Ok := False;
    end;
  if ShadMpx < 0.20 then
    begin
      ALog.Add(Format('wall:fail the shadow area is only %.3f Mpx', [ShadMpx]));
      Ok := False;
    end;

  { The claim on the page is that a blur is built once per sigma.  If the cold
    frame cost nothing, no blur ran, and the page is lying about its own shadow. }
  if ColdMs < 5 then
    begin
      ALog.Add(Format('wall:fail the cold build was only %.2f ms, so no blur ran',
        [ColdMs]));
      Ok := False;
    end;
  if SteadyMs > 0.01 then
    begin
      ALog.Add(Format('wall:fail a steady frame still rebuilt the blur (%.2f ms)',
        [SteadyMs]));
      Ok := False;
    end;
  if BuiltThisFrame > 0 then
    begin
      ALog.Add(Format('wall:fail %d blurs were rebuilt on a steady frame',
        [BuiltThisFrame]));
      Ok := False;
    end;

  { The alpha of a card has to be the alpha of its plate: transparent in the margin,
    transparent in the die cut corner, opaque in the body. }
  ALog.Add(Format('wall:alpha png_loaded=%d png_painted=%d corner=%d body=%d cut=%d',
    [PngLoaded, PngPainted, CornerAl, BodyAl, CutAl]));
  if (CornerAl > 0) or (BodyAl < 250) or (CutAl > 0) then
    begin
      ALog.Add('wall:fail the card alpha does not match the plate');
      Ok := False;
    end;
  if (PngLoaded + PngPainted) < TEX_KINDS then
    begin
      ALog.Add(Format('wall:fail only %d of %d cards came from a file',
        [PngLoaded + PngPainted, TEX_KINDS]));
      Ok := False;
    end;

  { And the shadow has to be that alpha, blurred: almost nothing at the cut corner,
    full strength behind the body.  A rectangle shadow would read the same at both
    points, which is exactly the mistake this demo exists to show.  The plate is
    half resolution, so the probes map card pixels onto it instead of assuming a
    one to one copy. }
  if Shadows[0].Width > 0 then
    begin
      ProbeShadow;
      ALog.Add(Format('wall:shadowprobe corner=%d body=%d cut=%d', [ShadowCorner,
        ShadowBody, ShadowCut]));
      if ShadowBody < 200 then
        begin
          ALog.Add(Format('wall:fail the shadow is only %d in the body, it is not ' +
            'the alpha', [ShadowBody]));
          Ok := False;
        end;
      if ShadowCut > ShadowBody - 20 then
        begin
          ALog.Add(Format('wall:fail the shadow reads %d at the die cut and %d in ' +
            'the body, so it came from a rectangle', [ShadowCut, ShadowBody]));
          Ok := False;
        end;

      { Coverage of the blurred plate, sampled on a lattice: a shadow that lost its
        alpha would be invisible here while still being drawn. }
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
      ALog.Add(Format('wall:shadowcov size=%dx%d cover=%.1f%%',
        [Shadows[0].Width, Shadows[0].Height, RCov]));
      if (RCov < 20) or (RCov > 95) then
        begin
          ALog.Add(Format('wall:fail the blurred plate covers %.1f %%', [RCov]));
          Ok := False;
        end;
    end;

  if FChartRows < 3 then
    begin
      ALog.Add(Format('wall:fail the chart holds %d rows', [FChartRows]));
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('wall:fail the chart did not render');
      Ok := False;
    end;
  if FChart = nil then
    begin
      ALog.Add('wall:fail the chart object was never built');
      Ok := False;
    end
  else
    begin
      if FChart.SeriesCount < 2 then
        begin
          ALog.Add('wall:fail the chart has fewer than two series');
          Ok := False;
        end;
    end;

  if Ok then
      ALog.Add('wall:state=ok')
  else
      ALog.Add('wall:state=fail');
  Result := Ok;
end;

procedure TShadowWallScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  T0: Double;
begin
  T0 := PerfMs;
  EnsurePhotos;
  BuildMat;

  Lay := LayoutOf(Ctx.Width, Ctx.Height);

  Layers := Trunc(ClampS(Ctx.LiveParam[0], LAYERS_MIN, LAYERS_MAX));
  FOff := ClampS(Ctx.LiveParam[1], OFF_MIN, OFF_MAX);
  FBlur := ClampS(Ctx.LiveParam[2], BLUR_MIN, BLUR_MAX);

  EnsureShadows(FBlur);
  ProbeShadow;

  { Deal the pile: card N lands DEAL_TIME seconds after card 0, then stops. }
  Live := 1 + Trunc(Ctx.Time / DEAL_TIME);
  if Live > Layers then
      Live := Layers;
  if Live > MAX_CARDS then
      Live := MAX_CARDS;
  if Live < 1 then
      Live := 1;

  DrawPage(D, Ctx, Lay, Ctx.Time);
  DrawSignal(D, Lay.SignalCell);

  { Measured here and not at the very end: the card row has to print a number, so
    its own cost cannot be inside the number it prints.  What is left out is stated
    on the card instead of being quietly included. }
  FrameMs := PerfMs - T0;

  DrawCards(D, Lay.CardRow);
  DrawFooter(D, Ctx, Format('blur is keyed on sigma, so moving it rebuilds six ' +
    'plates: cold %.1f ms, steady %.2f ms', [ColdMs, SteadyMs]));

  LastTime := Ctx.Time;
  Inc(SampleCount);
end;

procedure TShadowWallScene.Report(const ALog: TStrings);
begin
  EnsurePhotos;
  BuildMat;
  CheckReadings(ALog);
end;

function NewShadowWallScene: TDemoScene;
begin
  Result := TShadowWallScene.Create;
end;

end.
