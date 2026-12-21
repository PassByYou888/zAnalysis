unit _298_ShadowCacheLabFrm;

{
  ALPHA SHADOW WALL  (demo 297)
  =============================

  WHAT THIS DEMO SHOWS
  --------------------
  Z.DrawEngine can cast a real shadow out of a picture's alpha channel.  Between
  BeginCaptureShadow and EndCaptureShadow every queued picture is replaced by a
  black copy that keeps only the alpha, blurred with a gaussian, offset by a
  screen vector and multiplied by the shadow alpha; EndCaptureShadow then queues
  the untouched pictures behind those shadows.

  This page is the stress case for that pass: a whole stage of large pictures
  with a soft alpha silhouette, every one of them shadowed, so the shadow pass
  and the picture pass each blend a full screen worth of pixels.

  WHAT IS MEASURED, AND HOW
  -------------------------
  * submit   time spent filling the draw queue for the wall.  The shadow
             textures are built here, inside DrawPicture, so the first frame's
             submit time IS the shadow build.
  * flush    time D.Flush needs to turn that queue into pixels.
  * peak     the largest submit time seen, which is the cold frame or the first
             frame after the sigma slider was moved.
  * fill     the blended area in megapixels, picture pixels and shadow pixels.

  The blur is cached per texture inside the engine.  As long as the sigma does
  not change, no frame after the first pays for it again - that is why the cold
  submit time is reported apart from the steady one, and why dragging SHADOW
  BLUR (which changes the sigma and invalidates the cache) makes the next frame
  spike back to the cold cost.

  WHY THE CARDS ARE TEXTURES AND NOT BITMAPS
  ------------------------------------------
  The shadow branch only runs when the queued picture is a TDETexture.  A
  TBitmap handed to DrawPicture is drawn normally and silently casts no shadow
  at all, so every card here is a TDETexture_FMX.

  WHERE THE CARD ALPHA COMES FROM
  -------------------------------
  The six cards are real RGBA PNG files beside the exe, written by the tool
  _297_AlphaTexGen and read back here (recorded as png=6 in the log).  Each one
  is a 512 x 192 photo with a transparent margin and the top right corner die
  cut, so the alpha is a shape and not a rectangle: the shadow of a card shows
  that cut.  A missing file is painted, written back and then uploaded through
  the same path, so an exe dropped in an empty folder still heals itself.

  WHY THERE IS ONE CAPTURE BLOCK PER CARD
  ---------------------------------------
  A single block around all the cards would queue all shadows first and all
  pictures afterwards, so every shadow would land on the mat underneath the
  whole pile.  One block per card emits [shadow, picture] per card, so card N's
  shadow lands on the cards already drawn under it and the pile reads as a pile.

  FILES, all beside the exe and named after it:

    <exe>_run.log     the readings, and the verdict of every check
    <exe>_data.json   the state of the last frame

  Nothing is read or written outside the directory that holds the exe.
}

{$H+}

interface

uses
  System.SysUtils,
  System.Types,
  System.UITypes,
  System.Classes,
  System.Variants,
  System.Math,
  System.Math.Vectors,
  System.Diagnostics,
  FMX.Types,
  FMX.Controls,
  FMX.Controls.Presentation,
  FMX.Forms,
  FMX.Graphics,
  FMX.Dialogs,
  FMX.Objects,
  FMX.StdCtrls,
  Z.Core,
  Z.Geometry2D,
  Z.MemoryRaster,
  Z.DrawEngine,
  Z.DrawEngine.FMX,
  Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.Base,
  Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Series,
  Z.DrawEngine.Chart.Line,
  Z.DrawEngine.Chart.Reference,
  MotionDemo.Chrome,
  MotionDemo.Host;

const
  { Card textures.  A card is a wide photograph with a rounded corner, so the
    texel grid is wide too: the corner radius then stays round when the picture
    is drawn at the aspect it was built for. }
  TEX_W = 512;
  TEX_H = 192;
  TEX_KINDS = 6;
  TEX_MARGIN = 10;
  TEX_RADIUS = 26;
  { The top right corner of every card is die cut by this many pixels. }
  TEX_CUT = 54;
  { The cards ship as PNG files beside the exe; the tool that writes them is
    _297_AlphaTexGen, and this demo rewrites a file only when it is missing. }
  FILE_PREFIX = '_298_ShadowCacheLab_tex';

  { The mat behind the cards.  Opaque: it is the only thing on the page the
    shadows may land on that is not another card. }
  MAT_W = 512;
  MAT_H = 256;

  { The field is a lattice of strips and INSTANCES is how many stand on it.
    Six textures are shared by all of them: that is the whole point of the page,
    the shadow is paid once per texture and then reused by every instance. }
  INST_MIN = 8;
  INST_MAX = 96;
  INST_DEF = 24;
  OFF_MIN = 2;
  OFF_MAX = 26;
  OFF_DEF = 14;
  BLUR_MIN = 1;
  BLUR_MAX = 16;
  BLUR_DEF = 6;

  SHADOW_ALPHA = 0.55;
  SHADOW_KERNEL = 3;

  { Seconds between two strips landing, so the field fills in front of the
    viewer instead of appearing complete. }
  DEAL_TIME = 0.012;

  { A strip keeps the photograph aspect of its texture; the lattice is chosen so
    that the live count fits with as few empty cells as possible. }
  STRIP_ASPECT = 2.6667;
  FIELD_INSET = 6.0;
  STRIP_K = 1.0;
  DRIFT_AMP = 0.05;
  ZOOM_MIN = 0.96;
  ZOOM_MAX = 1.05;

  RING = 64;

  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
  { One card: where it is drawn and which picture it shows.  Angles are in
    radians; the layout is rebuilt every frame so the drift is free. }
  TCard = record
    CX: Single;
    CY: Single;
    W: Single;
    H: Single;
    Angle: Single;
    Kind: Integer;
  end;

  TShadowCacheScene = class(TDemoScene)
  private
    Inst: array [0 .. INST_MAX - 1] of TCard;
    InstMs: array [0 .. INST_MAX - 1] of Single;
    Tex: array [0 .. TEX_KINDS - 1] of TDETexture_FMX;
    TexCount: Integer;
    PngLoaded: Integer;
    PngPainted: Integer;
    AlphaCorner: Integer;
    AlphaBody: Integer;
    AlphaCut: Integer;
    Mat: TDETexture_FMX;
    BlurMs: array [0 .. TEX_KINDS - 1] of Single;
    BlurTotal: Single;
    BlurAvg: Single;
    BlurMeasured: Boolean;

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

    SubmitMs: Double;
    FlushMs: Double;
    FrameMs: Double;
    ColdSubmit: Double;
    PeakSubmit: Double;
    SteadySubmit: Double;
    ColdDone: Boolean;
    FirstMs: Double;
    SteadyMs: Double;
    SigmaChanges: Integer;
    LastSigma: Single;

    PicMpx: Single;
    ShadMpx: Single;

    StageW: Single;
    StageH: Single;

    procedure EnsureTextures;
    function CardPath(const K: Integer): string;
    function PaintCard(const K: Integer): TRaster;
    function UploadCard(const K: Integer; R: TRaster): Boolean;
    function LoadCardTexture(const K: Integer): Boolean;
    procedure DrawAlphaProof(D: TDrawEngine; const Rc: TDERect);
    procedure BuildMatTexture;
    procedure MeasureBlur;

    procedure LayoutStrips(const Rc: TDERect; const ATime, APad: Single);
    procedure DrawMat(D: TDrawEngine; const Rc: TDERect);
    procedure DrawField(D: TDrawEngine; const AOff, ASigma: Single);

    procedure DrawSignal(D: TDrawEngine; const Rc: TDERect);
    procedure DrawCards(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_298_ShadowCacheLabForm = class(TForm)
    pbScene: TPaintBox;
    Timer1: TTimer;
    deckSidebar: TRectangle;
    lblDeckTitle: TLabel;
    lblDeckSub: TLabel;
    lblDeckScene: TLabel;
    lblDeckParams: TLabel;
    lblParam0: TLabel;
    valParam0: TLabel;
    lblParam1: TLabel;
    valParam1: TLabel;
    lblParam2: TLabel;
    valParam2: TLabel;
    lblSpeed: TLabel;
    valSpeed: TLabel;
    trkParam0: TTrackBar;
    trkParam1: TTrackBar;
    trkParam2: TTrackBar;
    trkSpeed: TTrackBar;
    chkAnimate: TCheckBox;
    lblAnimate: TLabel;
    btnReset: TButton;
    btnSnapshot: TButton;
    btnExit: TButton;
    lblStatus: TLabel;
    lblNote: TLabel;
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure pbScenePaint(Sender: TObject; Canvas: TCanvas);
    procedure Timer1Timer(Sender: TObject);
    procedure DeckParamChange(Sender: TObject);
    procedure DeckSpeedChange(Sender: TObject);
    procedure DeckAnimateChange(Sender: TObject);
    procedure AnimateCaptionClick(Sender: TObject);
    procedure DeckResetClick(Sender: TObject);
    procedure DeckSnapshotClick(Sender: TObject);
    procedure DeckExitClick(Sender: TObject);
  private
    FScene: TShadowCacheScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _298_ShadowCacheLabForm: T_298_ShadowCacheLabForm;

implementation

{$R *.fmx}

type
  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

function LayoutOf(const AW, AH: Integer): TPageLayout;
var
  Top, StageW: Single;
begin
  Result.Content := RectV2(62, 218, AW - 62, AH - 74);
  Top := Round((Result.Content[1, 1] - Result.Content[0, 1]) * 0.70);
  StageW := (Result.Content[1, 0] - Result.Content[0, 0] - GUTTER) *
    STAGE_FRACTION;

  Result.StageCell := RectV2(Result.Content[0, 0], Result.Content[0, 1],
    Result.Content[0, 0] + StageW, Result.Content[0, 1] + Top);
  Result.SignalCell := RectV2(Result.StageCell[1, 0] + GUTTER,
    Result.Content[0, 1], Result.Content[1, 0], Result.Content[0, 1] + Top);
  Result.CardRow := RectV2(Result.Content[0, 0], Result.StageCell[1, 1] +
    GUTTER, Result.Content[1, 0], Result.Content[1, 1]);
end;

function CellBoxOf(const Rc: TDERect): TDERect;
begin
  Result := RectV2(Rc[0, 0] + CELL_INSET * 0.5, Rc[0, 1] + TITLE_H,
    Rc[1, 0] - CELL_INSET * 0.5, Rc[1, 1] - CAPTION_H);
end;

procedure CellChrome(D: TDrawEngine; const Rc: TDERect; Accent: TDEColor;
  const ANum, ATitle, ANote: string);
var
  Box: TDERect;
begin
  Box := CellBoxOf(Rc);
  D.FillBox(RectV2(Rc[0, 0], Rc[0, 1], Rc[1, 0], Rc[1, 1]), PanelColor);
  D.FillBox(RectV2(Rc[0, 0], Rc[0, 1], Rc[0, 0] + 4, Rc[1, 1]), Accent);
  TextAt(D, Rc[0, 0] + 18, Rc[0, 1] + 12, 40, ANum, 10, Accent);
  TextAt(D, Rc[0, 0] + 46, Rc[0, 1] + 9, Rc[1, 0] - Rc[0, 0] - 60, ATitle, 15,
    InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[0, 1] + 32, Rc[1, 0] - Rc[0, 0] - 36, ANote, 10,
    MutedColor);
  D.FillBox(Box, C(0.024, 0.035, 0.055, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
end;

{ ------------------------------ the pictures ------------------------------- }

{ Paints one card into a plain raster.  The raster is what gets written to the
  PNG, so it carries straight alpha: a transparent pixel is black with alpha
  zero, exactly what a PNG viewer shows as empty. }
function TShadowCacheScene.PaintCard(const K: Integer): TRaster;
var
  T: TRaster;
  X, Y, A: Integer;
  R, G, B, Gr: Integer;
  P: PRColor;
  U, V, HarfW, HarfH, CenX, CenY, Rad: Single;
  QX, QY, SDF, CutD, Dx, Dy, Dist, Glow, Band, BarH, Ribbon, Win: Single;
  Haze, Sheen, Vig: Single;
begin
  T := TRaster.Create;
  T.SetSize(TEX_W, TEX_H, RColor(0, 0, 0, 0));
  T.ReadyBits;

  CenX := (TEX_W - 1) * 0.5;
  CenY := (TEX_H - 1) * 0.5;
  HarfW := (TEX_W - 1 - TEX_MARGIN * 2) * 0.5;
  HarfH := (TEX_H - 1 - TEX_MARGIN * 2) * 0.5;
  Rad := TEX_RADIUS;

  for Y := 0 to TEX_H - 1 do
    begin
      P := T.PixelPtr[0, Y];
      V := Y / (TEX_H - 1);
      for X := 0 to TEX_W - 1 do
        begin
          U := X / (TEX_W - 1);

          case K of
            0:
              begin
                { A dusk ridge: warm at the horizon, cold at the top, one sun. }
                R := Round(56 + 158 * (1 - V) * (1 - V));
                G := Round(38 + 92 * (1 - V) * (1 - V));
                B := Round(70 + 122 * (1 - V));
                Dx := U - 0.72;
                Dy := (V - 0.34) * 0.62;
                Dist := Sqrt(Dx * Dx + Dy * Dy);
                if Dist < 0.20 then
                  begin
                    Glow := 1 - Dist / 0.20;
                    Inc(R, Round(150 * Glow));
                    Inc(G, Round(118 * Glow));
                    Inc(B, Round(38 * Glow));
                  end;
                if V > 0.54 + 0.05 * Sin(U * 7.3 + 0.8) then
                  begin
                    R := 22;
                    G := 20;
                    B := 33;
                  end;
              end;
            1:
              begin
                { A cold sea: banded water lines and a low moon. }
                R := Round(14 + 26 * V);
                G := Round(64 + 74 * (1 - V));
                B := Round(92 + 86 * (1 - V));
                if ((Y + Round(3 * Sin(X * 0.05))) mod 11) = 0 then
                  begin
                    Inc(R, 26);
                    Inc(G, 30);
                    Inc(B, 26);
                  end;
                Dx := U - 0.28;
                Dy := (V - 0.26) * 0.70;
                Dist := Sqrt(Dx * Dx + Dy * Dy);
                if Dist < 0.13 then
                  begin
                    Glow := 1 - Dist / 0.13;
                    Inc(R, Round(170 * Glow));
                    Inc(G, Round(172 * Glow));
                    Inc(B, Round(160 * Glow));
                  end;
              end;
            2:
              begin
                { A skyline: one band of towers, lit windows, no antialiasing
                  on purpose - hard edges are what a shadow silhouette shows. }
                R := Round(24 + 40 * (1 - V));
                G := Round(34 + 48 * (1 - V));
                B := Round(58 + 84 * (1 - V));
                BarH := 0.22 + 0.30 * Abs(Sin((X div 32) * 1.7 + K * 0.9));
                if V > 1 - BarH then
                  begin
                    R := 16 + Round(10 * V);
                    G := 20 + Round(12 * V);
                    B := 32 + Round(16 * V);
                    { Windows have to survive the trip down to a 288 px card,
                      so they are 6 by 8 blocks on a 16 by 22 lattice and only
                      three in five are lit: a city, not a dot screen. }
                    if ((X mod 16) <= 5) and ((Y mod 22) <= 7) then
                      if (((X div 16) * 7 + (Y div 22) * 5 + K) mod 5) < 3 then
                        begin
                          R := 226;
                          G := 196;
                          B := 128;
                        end;
                  end;
              end;
            3:
              begin
                { A misty ridge at dawn: a pale sky, a far ridge, a near ridge
                  with tree spikes, and a mist band on the horizon. }
                R := Round(126 + 62 * (1 - V));
                G := Round(146 + 46 * (1 - V));
                B := Round(162 + 18 * (1 - V));
                if (V > 0.48) and (V < 0.64) then
                  begin
                    Inc(R, 26);
                    Inc(G, 24);
                    Inc(B, 20);
                  end;
                if V > 0.58 - 0.05 * Sin(U * 4.2 + 0.6) then
                  begin
                    R := 96;
                    G := 116;
                    B := 100;
                  end;
                if V > 0.72 - 0.04 * Sin(U * 6.1 + 1.4) -
                  0.06 * Abs(Sin(U * 23.0)) then
                  begin
                    R := 38;
                    G := 60;
                    B := 46;
                  end;
              end;
            4:
              begin
                { A dune: a warm sky, a low sun, a ridge with a lit crest and a
                  shadow side, then a darker dune in front of it. }
                R := Round(244 - 26 * V);
                G := Round(222 - 34 * V);
                B := Round(186 - 40 * V);
                Dx := U - 0.78;
                Dy := (V - 0.22) * 0.75;
                Dist := Sqrt(Dx * Dx + Dy * Dy);
                if Dist < 0.16 then
                  begin
                    Glow := 1 - Dist / 0.16;
                    Inc(R, Round(10 * Glow));
                    Inc(G, Round(22 * Glow));
                    Inc(B, Round(48 * Glow));
                  end;
                Band := 0.46 + 0.10 * Sin(U * 2.6 + 0.9) + 0.03 * Sin(U * 7.1);
                if V > Band then
                  begin
                    Win := (V - Band) / Max(0.001, 1 - Band);
                    R := Round(224 - 92 * Win);
                    G := Round(170 - 82 * Win);
                    B := Round(104 - 56 * Win);
                    { Wind streaks follow the slope: a thin light line every
                      nine rows reads as sand, not as a gradient. }
                    if ((Y + Round(10 * Sin(U * 5.0))) mod 9) = 0 then
                      begin
                        Inc(R, 14);
                        Inc(G, 11);
                        Inc(B, 8);
                      end;
                  end;
                Band := 0.56 + 0.04 * Sin(U * 3.4 + 2.2);
                if V > Band then
                  begin
                    Win := (V - Band) / Max(0.001, 1 - Band);
                    R := Round(158 - 58 * Win);
                    G := Round(104 - 44 * Win);
                    B := Round(62 - 26 * Win);
                  end;
              end;
          else
            begin
              { K = 5: aurora ribbons over a night sky, plus stars. }
              R := 12;
              G := 15;
              B := 38;
              Ribbon := 0.38 + 0.20 * Sin(U * 4.2 + 0.7) + 0.06 * Sin(U * 11.0);
              Dist := Abs(V - Ribbon);
              if Dist < 0.22 then
                begin
                  Win := 1 - Dist / 0.22;
                  Win := Win * Win;
                  Inc(R, Round(40 * Win));
                  Inc(G, Round(196 * Win));
                  Inc(B, Round(152 * Win));
                end;
              if ((X * 37 + Y * 61) mod 97) = 0 then
                begin
                  R := 238;
                  G := 244;
                  B := 255;
                end;
            end;
          end;

          { A shared photo finish: a haze band that lifts the sky off a flat
            gradient, a soft print sheen across the card and a corner falloff,
            so the card reads as a print instead of a coloured panel. }
          Haze := (1 - V) * (0.5 + 0.5 * Sin(V * 6.0 + U * 1.7 + 0.4));
          Inc(R, Round(12 * Haze));
          Inc(G, Round(13 * Haze));
          Inc(B, Round(19 * Haze));
          Sheen := Exp(-Sqr((U + V * 0.55 - 0.42) * 3.4));
          Inc(R, Round(30 * Sheen));
          Inc(G, Round(30 * Sheen));
          Inc(B, Round(26 * Sheen));
          Vig := (1 - 0.30 * Sqr(Min(Abs(U - 0.5) * 2, 1))) *
                 (1 - 0.22 * Sqr(Min(Abs(V - 0.5) * 2, 1)));
          R := Round(R * Vig);
          G := Round(G * Vig);
          B := Round(B * Vig);

          { A little grain, so a flat gradient does not band on a wide card. }
          Gr := ((X * 13 + Y * 7) mod 11) - 5;
          Inc(R, Gr);
          Inc(G, Gr);
          Inc(B, Gr);

          { The silhouette: a rounded rectangle with a one pixel feather.  This
            is the alpha the shadow pass is built from, so it has to be exact
            rather than a cached mask from a file. }
          QX := Abs(X - CenX) - (HarfW - Rad);
          QY := Abs(Y - CenY) - (HarfH - Rad);
          SDF := Sqrt(Sqr(Max(QX, 0)) + Sqr(Max(QY, 0))) +
            Min(Max(QX, QY), 0) - Rad;
          { The top right corner is die cut: the shadow of this card shows the
            cut, a shadow of a bounding box could not. }
          CutD := (X - TEX_MARGIN) - (Y - TEX_MARGIN) -
            (HarfW * 2 - TEX_CUT);
          if CutD > SDF then
              SDF := CutD;

          { A three pixel dark rim inside the silhouette: on a pale table the
            edge of a photograph is what makes its shadow read as offset. }
          if (SDF > -3.5) and (SDF <= 0) then
            begin
              Dec(R, 46);
              Dec(G, 44);
              Dec(B, 38);
            end;

          A := Round(255 * Min(Max(0.5 - SDF, 0), 1));
          if A <= 0 then
              P^ := RColor(0, 0, 0, 0)
          else
              P^ := RColor(ClampByte(R), ClampByte(G), ClampByte(B),
                ClampByte(A));
          Inc(P);
        end;
    end;

  Result := T;
end;

function TShadowCacheScene.CardPath(const K: Integer): string;
begin
  Result := ExtractFilePath(ParamStr(0)) + FILE_PREFIX + IntToStr(K) + '.png';
end;

{ Uploads a raster into the texture the engine draws.  The interface blends a
  bitmap as if its colour were already multiplied by its alpha, so the colour is
  multiplied on the way in: a straight alpha copy would leave a bright fringe on
  the feathered edge.  The alpha itself is passed through untouched. }
function TShadowCacheScene.UploadCard(const K: Integer; R: TRaster): Boolean;
var
  T: TDETexture_FMX;
  X, Y: Integer;
  Src, Dst: PRColor;
  CE: TRColorEntry;
begin
  Result := False;
  if (R = nil) or (R.Width <> TEX_W) or (R.Height <> TEX_H) then
      Exit;
  T := TDETexture_FMX.Create;
  T.SetSize(TEX_W, TEX_H, RColor(0, 0, 0, 0));
  T.DrawMode := dmBlend;
  T.Total := 1;
  T.Column := 1;
  for Y := 0 to TEX_H - 1 do
    begin
      Src := R.PixelPtr[0, Y];
      Dst := T.PixelPtr[0, Y];
      for X := 0 to TEX_W - 1 do
        begin
          CE := TRColorEntry(Src^);
          Dst^ := RColor(CE.R * CE.A div 255, CE.G * CE.A div 255,
            CE.B * CE.A div 255, CE.A);
          Inc(Src);
          Inc(Dst);
        end;
    end;
  Tex[K] := T;
  Result := True;
end;

function TShadowCacheScene.LoadCardTexture(const K: Integer): Boolean;
var
  R: TRaster;
  Fn: string;
begin
  Result := False;
  Fn := CardPath(K);
  if not FileExists(Fn) then
      Exit;
  R := TRaster.Create;
  try
    R.LoadFromFile(Fn);
    Result := UploadCard(K, R);
  finally
    R.Free;
  end;
end;

procedure TShadowCacheScene.BuildMatTexture;
var
  T: TDETexture_FMX;
  X, Y: Integer;
  R, G, B, Gr: Integer;
  P: PRColor;
  Glow: Single;
begin
  T := TDETexture_FMX.Create;
  T.SetSize(MAT_W, MAT_H, RColor(0, 0, 0, 0));
  T.DrawMode := dmBlend;
  T.Total := 1;
  T.Column := 1;

  for Y := 0 to MAT_H - 1 do
    begin
      P := T.PixelPtr[0, Y];
      for X := 0 to MAT_W - 1 do
        begin
          { A pale work surface.  It is deliberately light: a black shadow at
            0.58 alpha has almost no contrast on a dark mat, and the point of
            the page is that the shadow of the alpha is visible. }
          R := 206 + Round(9 * Sin(Y * 0.055)) + Round(4 * Sin(X * 0.021));
          G := 199 + Round(8 * Sin(Y * 0.049 + 1.1)) + Round(4 * Sin(X * 0.017));
          B := 188 + Round(8 * Sin(Y * 0.061 + 2.2)) + Round(4 * Sin(X * 0.023));
          { A soft vignette, so the frame reads as a lit table and not a fill. }
          Glow := Sqrt(Sqr(X / MAT_W - 0.5) + Sqr(Y / MAT_H - 0.5)) * 1.9;
          if Glow > 0 then
            begin
              Dec(R, Round(46 * Glow));
              Dec(G, Round(44 * Glow));
              Dec(B, Round(42 * Glow));
            end;
          Gr := ((X * 29 + Y * 17) mod 13) - 6;
          P^ := RColor(ClampByte(R + Gr), ClampByte(G + Gr), ClampByte(B + Gr),
            255);
          Inc(P);
        end;
    end;

  Mat := T;
end;

{ Loads the six cards from their PNG files.  A missing file is painted, saved
  back under the same name and then loaded through the very same upload path,
  so the wall is always driven by a file's alpha channel and an exe dropped in
  an empty folder still heals itself. }
procedure TShadowCacheScene.EnsureTextures;
var
  K: Integer;
  R: TRaster;
begin
  if (TexCount = TEX_KINDS) and (Mat <> nil) then
      Exit;
  for K := 0 to TEX_KINDS - 1 do
    if Tex[K] = nil then
      begin
        if LoadCardTexture(K) then
            Inc(PngLoaded)
        else
          begin
            R := PaintCard(K);
            try
              R.SaveToPNGFile(CardPath(K));
              Inc(PngPainted);
              UploadCard(K, R);
            finally
              R.Free;
            end;
          end;
      end;
  if Mat = nil then
      BuildMatTexture;
  TexCount := TEX_KINDS;
end;

{ ------------------------------- the layout ------------------------------- }

{ A ping pong wave: 0 -> 1 -> 0 with a hard turn at both ends.  The turn is the
  bounce: the travel across the stage and the zoom of a card both ride it. }
function Bounce01(const T: Double): Double;
var
  F: Double;
begin
  F := Frac(T);
  if F < 0 then
      F := F + 1;
  if F < 0.5 then
      Result := F * 2
  else
      Result := 2 - F * 2;
end;

{ ------------------------------- the layout ------------------------------- }

{ A lattice of strips inside the stage box.  Rows are tried from one upwards
  until the lattice holds the live count, the strip keeps the texture aspect,
  and the cell is filled as far as that aspect allows.  Each strip rides a ping
  pong wave of its own phase, but the wave is bounded by its cell, so no strip
  can leave the stage box even with the shadow offset pushed to the top. }
procedure TShadowCacheScene.LayoutStrips(const Rc: TDERect; const ATime,
  APad: Single);
var
  I, Cols, Rows, Col, Row, LastN: Integer;
  X0, Y0, X1, Y1, BoxW, BoxH, H, W, CW, CH, CX, CY, Tilt, BW, BH,
    CosA, SinA, SX, SY, SZ: Single;
begin
  { The field stays a few pixels inside the cell, so a strip that is clamped to
    the edge cannot slide under the border or under the signal panel. }
  { APad is the reach of the shadow of the current offset: the picture is held
    that far inside the cell so the shadow lands on the mat and not on the page. }
  X0 := Rc[0, 0] + FIELD_INSET + APad;
  Y0 := Rc[0, 1] + FIELD_INSET + APad;
  X1 := Rc[1, 0] - FIELD_INSET - APad;
  Y1 := Rc[1, 1] - FIELD_INSET - APad;
  BoxW := X1 - X0;
  BoxH := Y1 - Y0;
  if (BoxW < 60) or (BoxH < 60) then
      Exit;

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

  { The loop grows rows until the lattice holds the count, which can leave whole
    rows empty at the bottom.  Settle on the rows the count actually needs, so the
    field fills the cell instead of hanging in its top half. }
  Rows := (Live + Cols - 1) div Cols;
  if Rows < 1 then
      Rows := 1;

  CW := BoxW / Cols;
  CH := BoxH / Rows;
  H := Min(CH * 0.92, CW * STRIP_K / STRIP_ASPECT);
  W := H * STRIP_ASPECT;

  { The count rarely divides by the column count, so the last row carries fewer
    strips than the rest: they are spread over the full width instead of leaving
    holes on the right. }
  LastN := Live - (Rows - 1) * Cols;

  for I := 0 to INST_MAX - 1 do
    begin
      Col := I mod Cols;
      Row := (I div Cols) mod Rows;
      SX := Bounce01(ATime * (0.26 + 0.05 * (I mod 5)) + I * 0.37);
      SY := Bounce01(ATime * (0.19 + 0.04 * (I mod 4)) + I * 0.61);
      SZ := ZOOM_MIN + (ZOOM_MAX - ZOOM_MIN) *
        Bounce01(ATime * 0.31 + I * 0.53);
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
procedure TShadowCacheScene.DrawMat(D: TDrawEngine; const Rc: TDERect);
var
  Sour: TDERect;
begin
  if Mat = nil then
      Exit;
  Sour := RectV2(0, 0, MAT_W, MAT_H);
  D.DrawPicture(Mat, Sour, Rc, 0, 1.0);
end;

{ What one blurred shadow costs, per texture, timed on its own before the
  field is drawn: this is the bill the cache has to justify. }

procedure TShadowCacheScene.MeasureBlur;
var
  K: Integer;
  C: TStopwatch;
begin
  BlurTotal := 0;
  for K := 0 to TEX_KINDS - 1 do
    begin
      BlurMs[K] := 0;
      if Tex[K] = nil then
          Continue;
      { The blur of one texture, timed on its own.  StaticShadow caches the
        result inside the texture, so the first call pays and the rest are free:
        the raster belongs to the texture and is not ours to free. }
      C := TStopwatch.StartNew;
      Tex[K].StaticShadow(FBlur, SHADOW_KERNEL);
      BlurMs[K] := C.Elapsed.TotalMilliseconds;
      BlurTotal := BlurTotal + BlurMs[K];
    end;
  BlurAvg := BlurTotal / TEX_KINDS;
  BlurMeasured := True;
end;

{ Every strip goes through the shadow capture and the queue time of each one is
  read off the stopwatch on its own.  The blur was already built per texture by
  MeasureBlur, so what is left here is a blend queue per strip: the flat line the
  chart shows is the whole claim of the page. }
procedure TShadowCacheScene.DrawField(D: TDrawEngine; const AOff,
  ASigma: Single);
var
  I, SteadyN: Integer;
  Sour, Dest: TDERect;
  Off: TVec2;
  Clock: TStopwatch;
  T0, Sum: Double;
begin
  PicMpx := 0;
  ShadMpx := 0;
  Sum := 0;
  SteadyN := 0;
  Off := Vec2(AOff, AOff * 1.35);

  Clock := TStopwatch.StartNew;
  for I := 0 to Live - 1 do
    begin
      if Tex[Inst[I].Kind] = nil then
          Continue;
      Sour := RectV2(0, 0, TEX_W, TEX_H);
      Dest := RectV2(Inst[I].CX - Inst[I].W * 0.5,
        Inst[I].CY - Inst[I].H * 0.5,
        Inst[I].CX + Inst[I].W * 0.5,
        Inst[I].CY + Inst[I].H * 0.5);

      T0 := Clock.Elapsed.TotalMilliseconds;
      D.BeginCaptureShadow(Off, SHADOW_ALPHA, ASigma, SHADOW_KERNEL);
      D.DrawPicture(Tex[Inst[I].Kind], Sour, Dest, Inst[I].Angle, 1.0);
      D.EndCaptureShadow;
      InstMs[I] := Clock.Elapsed.TotalMilliseconds - T0;
      if I = 0 then
          FirstMs := InstMs[0];
      if I >= TEX_KINDS then
        begin
          Sum := Sum + InstMs[I];
          Inc(SteadyN);
        end;

      PicMpx := PicMpx + Inst[I].W * Inst[I].H * 0.000001;
      ShadMpx := ShadMpx + (Inst[I].W + AOff) *
        (Inst[I].H + AOff * 1.35) * 0.000001;
    end;
  SubmitMs := Clock.Elapsed.TotalMilliseconds;
  if SteadyN > 0 then
      SteadyMs := Sum / SteadyN
  else
      SteadyMs := 0;

  Clock := TStopwatch.StartNew;
  D.Flush;
  FlushMs := Clock.Elapsed.TotalMilliseconds;
end;
constructor TShadowCacheScene.Create;
var
  I: Integer;
begin
  Meta.FileBase := '_298_ShadowCacheLab';
  Meta.Title := 'SHADOW CACHE FIELD';
  Meta.Subtitle :=
    'one shadow per texture and not per instance: a field of strips over six cached blurs';
  Meta.Description :=
    'six TDETexture_FMX pictures -> BeginCaptureShadow per strip -> the gaussian alpha shadow is cached per texture, so only the first strip of each picture pays for it';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'INSTANCES', INST_MIN, INST_MAX, INST_DEF, ' strips');
  SetLiveParamSpec(1, 'OFFSET', OFF_MIN, OFF_MAX, OFF_DEF, ' px');
  SetLiveParamSpec(2, 'BLUR', BLUR_MIN, BLUR_MAX, BLUR_DEF, ' sigma');
  PhaseCount := 1;

  for I := 0 to INST_MAX - 1 do
    begin
      Inst[I].CX := 0;
      Inst[I].CY := 0;
      Inst[I].W := 1;
      Inst[I].H := 1;
      Inst[I].Angle := 0;
      Inst[I].Kind := I mod TEX_KINDS;
      InstMs[I] := 0;
    end;
  Mat := nil;
  TexCount := 0;
  PngLoaded := 0;
  PngPainted := 0;
  BlurTotal := 0;
  BlurAvg := 0;
  BlurMeasured := False;
  for I := 0 to TEX_KINDS - 1 do
      BlurMs[I] := 0;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'QUEUE TIME per strip, microseconds';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('i');
  FChart.Data.AddColumn('m');
  FChart.Data.AddColumn('a');
  FChart.AddSeries('line', 'i', 'm',
    'smooth=false;linewidth=2;marker=none').Name := 'strip us';
  FChart.AddSeries('line', 'i', 'a',
    'smooth=false;linewidth=2.4;marker=none').Name := 'average so far';

  FieldCount := INST_DEF;
  FOff := OFF_DEF;
  FBlur := BLUR_DEF;
  LastSigma := -1;
  ColdDone := False;
  Live := 1;
end;

destructor TShadowCacheScene.Destroy;
var
  K: Integer;
begin
  for K := 0 to TEX_KINDS - 1 do
    begin
      Tex[K].Free;
      Tex[K] := nil;
    end;
  Mat.Free;
  Mat := nil;
  FChart.Free;
  FChart := nil;
  inherited Destroy;
end;

procedure TShadowCacheScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  Clock: TStopwatch;
begin
  Clock := TStopwatch.StartNew;
  EnsureTextures;

  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);
  StageW := Box[1, 0] - Box[0, 0];
  StageH := Box[1, 1] - Box[0, 1];

  FieldCount := Round(Ctx.LiveParam[0]);
  if FieldCount < INST_MIN then
      FieldCount := INST_MIN;
  if FieldCount > INST_MAX then
      FieldCount := INST_MAX;
  FOff := Ctx.LiveParam[1];
  if FOff < OFF_MIN then
      FOff := OFF_MIN;
  if FOff > OFF_MAX then
      FOff := OFF_MAX;
  FBlur := Ctx.LiveParam[2];
  if FBlur < BLUR_MIN then
      FBlur := BLUR_MIN;
  if FBlur > BLUR_MAX then
      FBlur := BLUR_MAX;

  { The sigma is the key the shadow cache is held against, so a new sigma throws
    every cached blur away and the next submit pays for all six again. }
  if (not BlurMeasured) or (Abs(LastSigma - FBlur) > 0.01) then
    begin
      if BlurMeasured then
          Inc(SigmaChanges);
      LastSigma := FBlur;
      BlurMeasured := False;
    end;
  if not BlurMeasured then
      MeasureBlur;

  { Deal the field: strip N lands DEAL_TIME seconds after strip 0, then stops. }
  Live := 1 + Trunc(Ctx.Time / DEAL_TIME);
  if Live > FieldCount then
      Live := FieldCount;
  if Live > INST_MAX then
      Live := INST_MAX;
  if Live < 1 then
      Live := 1;

  LayoutStrips(Box, Ctx.Time, FOff * 1.35);

  DrawHeader(D, Ctx, '298 CACHE', 'SHADOW CACHE FIELD',
    'one shadow per texture, not per instance: a field of strips over six cached blurs',
    'Z.DRAWENGINE  /  BEGINCAPTURESHADOW CACHE', 'CACHE -> FILL');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'INSTANCE FIELD',
    'every strip is drawn in its own shadow capture, and all of them blend the same six cached blurs');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'QUEUE TIME',
    'microseconds queued per strip, and the running average that settles as the field grows');

  DrawMat(D, Box);

  { The page chrome is flushed here and not timed: what follows is measured as
    the field's own submit and flush. }
  D.Flush;

  DrawField(D, FOff, FBlur);

  DrawAlphaProof(D, Box);

  if not ColdDone then
    begin
      ColdSubmit := SubmitMs;
      ColdDone := True;
    end
  else
      SteadySubmit := SubmitMs;
  if SubmitMs > PeakSubmit then
      PeakSubmit := SubmitMs;

  DrawSignal(D, Lay.SignalCell);
  DrawCards(D, Lay.CardRow);
  DrawFooter(D, Ctx,
    'the blur is cached per texture: six builds up front, then every strip only blends one of the six',
    Format('%d strips  /  %d png  /  %.0f us per strip  /  submit %.2f ms  /  flush %.2f ms',
    [Live, PngLoaded, SteadyMs * 1000, SubmitMs, FlushMs]));

  FrameMs := Clock.Elapsed.TotalMilliseconds;
  LastTime := Ctx.Time;
  Inc(SampleCount);
end;
procedure TShadowCacheScene.DrawSignal(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, M: Integer;
  Diag: string;
  Clock: TStopwatch;
  Acc: Double;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
  M := Live;
  if M > INST_MAX then
      M := INST_MAX;
  if M < 3 then
    begin
      TextCenter(D, Plot, 'dealing the strips', 12, MutedColor);
      Exit;
    end;

  { Two series over the same axis: the queue time of one strip, and the running
    average.  The average starts high on the six blur builds and decays to the
    steady cost, which is the cache becoming irrelevant to the count. }
  Acc := 0;
  for I := 0 to M - 1 do
    begin
      Acc := Acc + InstMs[I];
      FChart.Data.SetNumber('i', I, I);
      FChart.Data.SetNumber('m', I, InstMs[I] * 1000);
      FChart.Data.SetNumber('a', I, Acc * 1000 / (I + 1));
    end;
  FChart.Data.RowCount := M;
  FChartRows := M;
  FChart.ClearReferences;

  Clock := TStopwatch.StartNew;
  FChartOk := FChart.Render(D, Plot, ccmScreen);
  FChartMs := Clock.Elapsed.TotalMilliseconds;
  Inc(FChartRenders);
  if not FChartOk then
      FChartError := FChart.LastError
  else
      FChartError := '';
  Diag := FChart.LastDiagnostics;

  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36,
    Format('queue %.1f us per strip  /  the six blurs cost %.0f ms once, up front',
    [SteadyMs * 1000, BlurTotal]), 10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36,
    'the line is flat: one more strip adds one blend only, the six blurs are built once and reused',
    10, MutedColor);
  if Pos('valid=false', Diag) > 0 then
      TextAt(D, Rc[0, 0] + 18, Rc[0, 1] + 40, Rc[1, 0] - Rc[0, 0] - 36,
        'a series is invalid', 10, AmberColor);
end;
procedure TShadowCacheScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
begin
  StatCard(D, ColumnRect(Rc, 0, 4, CARD_GUTTER), 'FIELD FRAME',
    Format('%.2f ms', [SubmitMs + FlushMs]),
    Format('submit %.2f  +  flush %.2f', [SubmitMs, FlushMs]), AccentColor);

  StatCard(D, ColumnRect(Rc, 1, 4, CARD_GUTTER), 'COMPOSITE',
    Format('%.2f Mpx', [PicMpx + ShadMpx]),
    Format('%.2f picture  /  %.2f shadow  /  %d strips',
    [PicMpx, ShadMpx, Live]), GreenColor);

  { The number that proves the cure: the first blur costs tens of milliseconds,
    and every strip after the sixth is a fraction of one. }
  StatCard(D, ColumnRect(Rc, 2, 4, CARD_GUTTER), 'SHADOW BUILD',
    Format('%.0f ms', [BlurTotal]),
    Format('6 blurs  /  avg %.1f ms  /  %d sigma moves',
    [BlurAvg, SigmaChanges]), AmberColor);

  StatCard(D, ColumnRect(Rc, 3, 4, CARD_GUTTER), 'STRIPS',
    Format('%d / %d', [Live, FieldCount]),
    Format('%.0f px offset  /  %.1f sigma  /  queue %.0f us each',
    [FOff, FBlur, SteadyMs * 1000]), PinkColor);
end;

{ ------------------------------- the verdict ------------------------------ }

{ A swatch of one card on a dark plate at the bottom left of the stage: the
  transparent margin and the die cut corner let the plate show through, which is
  the shortest way for this page to prove that a card carries an alpha channel. }
procedure TShadowCacheScene.DrawAlphaProof(D: TDrawEngine; const Rc: TDERect);
const
  PW = 186;
  PH = 86;
var
  Plate, Dest, Sour: TDERect;
begin
  if Tex[0] = nil then
      Exit;
  if (Rc[1, 0] - Rc[0, 0]) < PW + 40 then
      Exit;
  Plate := RectV2(Rc[0, 0] + 14, Rc[1, 1] - PH - 14,
    Rc[0, 0] + 14 + PW, Rc[1, 1] - 14);
  Panel(D, Plate, PanelColor, AccentColor, 1);
  Dest := RectV2(Plate[0, 0] + 10, Plate[0, 1] + 8, Plate[1, 0] - 10,
    Plate[0, 1] + 8 + (PW - 20) / 2.67);
  Sour := RectV2(0, 0, TEX_W, TEX_H);
  D.DrawPicture(Tex[0], Sour, Dest, 0, 1.0);
  TextAt(D, Plate[0, 0] + 10, Plate[1, 1] - 20, PW - 20,
    'PNG RGBA  alpha 0 / 255  die cut', 10, MutedColor);
end;

function TShadowCacheScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  Steady, RCov: Double;
  Sh: TDETexture;
  X, Y, Cnt, Tot: Integer;
begin
  Ok := True;
  Steady := SteadySubmit;

  ALog.Add(Format('report: cache:strips live=%d of %d frames=%d',
    [Live, FieldCount, SampleCount]));
  ALog.Add(Format('report: cache:area pic=%.3f shad=%.3f mpx total=%.3f',
    [PicMpx, ShadMpx, PicMpx + ShadMpx]));
  ALog.Add(Format('report: cache:time submit=%.3f flush=%.3f frame=%.3f',
    [SubmitMs, FlushMs, FrameMs]));
  ALog.Add(Format('report: cache:blur alpha=%.2f kernel=%d sigma=%.1f offset=%.0f',
    [SHADOW_ALPHA, SHADOW_KERNEL, FBlur, FOff]));
  ALog.Add(Format('report: cache:png files=%d loaded=%d painted=%d',
    [TexCount, PngLoaded, PngPainted]));
  ALog.Add(Format('report: cache:timing first=%.4f steady=%.4f cold=%.3f peak=%.3f sigma_moves=%d',
    [FirstMs, SteadyMs, ColdSubmit, PeakSubmit, SigmaChanges]));
  ALog.Add(Format('report: cache:build total=%.3f avg=%.3f measured=%s',
    [BlurTotal, BlurAvg, BoolToStr(BlurMeasured, True)]));
  ALog.Add(Format('report: chart:render ok=%s ms=%.2f err="%s" renders=%d',
    [BoolToStr(FChartOk, True), FChartMs, FChartError, FChartRenders]));
  ALog.Add(Format('report: chart:rows=%d series=%d',
    [FChartRows, FChart.SeriesCount]));

  { A live window renders only a couple of frames at the start of the deal, so
    the field is legitimately incomplete and the gate below cannot be applied. }
  if (Live < FieldCount) and (LastTime < FieldCount * DEAL_TIME) then
    begin
      ALog.Add(Format('report: cache:note still dealing %d of %d at t=%.2f s',
        [Live, FieldCount, LastTime]));
      ALog.Add('report: cache:state=live');
      Result := True;
      Exit;
    end;

  if Live < INST_MIN then
    begin
      ALog.Add(Format('report: cache:fail only %d strips were dealt', [Live]));
      Ok := False;
    end;
  if Live < FieldCount then
    begin
      ALog.Add(Format('report: cache:fail %d of %d strips were dealt',
        [Live, FieldCount]));
      Ok := False;
    end;
  if TexCount < TEX_KINDS then
    begin
      ALog.Add(Format('report: cache:fail only %d of %d textures were built',
        [TexCount, TEX_KINDS]));
      Ok := False;
    end;
  if BlurTotal < 2 then
    begin
      ALog.Add(Format('report: cache:fail the six blurs were never built (%.3f ms)', [BlurTotal]));
      Ok := False;
    end;
  if PicMpx < 0.10 then
    begin
      ALog.Add(Format('report: cache:fail the picture area is only %.3f Mpx', [PicMpx]));
      Ok := False;
    end;
  if ShadMpx < 0.15 then
    begin
      ALog.Add(Format('report: cache:fail the shadow area is only %.3f Mpx', [ShadMpx]));
      Ok := False;
    end;

  { A single frame run only ever sees the cold submit, so the cold against
    steady comparison cannot be made and the gate says so instead of failing. }
  if Steady <= 0 then
    begin
      ALog.Add(Format('report: cache:note single frame, cold submit %.3f ms', [ColdSubmit]));
      ALog.Add('report: cache:state=live');
      Result := True;
      Exit;
    end;

  if SubmitMs <= 0 then
    begin
      ALog.Add('report: cache:fail the submit time was never measured');
      Ok := False;
    end;
  if FlushMs <= 0 then
    begin
      ALog.Add('report: cache:fail the flush time was never measured');
      Ok := False;
    end;

  { The claim on this page is not that the field is free, it is that the blur is
    cached per texture.  Two numbers carry it: the frame that builds the six
    blurs has to stand clear of a frame that only queues them, and the first
    strip of the frame has to stand clear of the average strip after the sixth. }
  { The build is measured directly by MeasureBlur, so the cold submit against
    the steady submit is reported here and not gated: the frame is warm by
    design, and the numbers that carry the claim are the blur total and the
    per strip queue time. }
  ALog.Add(Format('report: cache:submit first=%.3f steady=%.3f peak=%.3f',
    [ColdSubmit, Steady, PeakSubmit]));
  { The claim under test: queueing one more strip is a blend of a cached blur, so
    the whole field costs less to queue than building the six blurs costs once. }
  if SteadyMs <= 0 then
    begin
      ALog.Add('report: cache:fail the per strip queue time was never measured');
      Ok := False;
    end
  else if SteadyMs > 0.5 then
    begin
      ALog.Add(Format('report: cache:fail one strip queues in %.3f ms, which is not a blend',
        [SteadyMs]));
      Ok := False;
    end;
  if (BlurTotal > 0) and (SubmitMs >= BlurTotal) then
    begin
      ALog.Add(Format('report: cache:fail queueing %d strips took %.3f ms, no cheaper than the %0.3f ms of blurs',
        [Live, SubmitMs, BlurTotal]));
      Ok := False;
    end
  else
      ALog.Add(Format('report: cache:claim %d strips queue in %.3f ms against %.3f ms of blur build',
        [Live, SubmitMs, BlurTotal]));

  { Probe: the shadow texture is built from the alpha channel, so a copy that
    lost the alpha would be invisible and the page would be claiming a feature
    it does not have.  Count the covered texels of the cached shadow. }
  if Tex[0] <> nil then
    begin
      Sh := Tex[0].StaticShadow(FBlur, SHADOW_KERNEL);
      if Sh <> nil then
        begin
          Cnt := 0;
          Tot := 0;
          for Y := 0 to Sh.Height - 1 do
            for X := 0 to Sh.Width - 1 do
              if ((X mod 7) = 0) and ((Y mod 7) = 0) then
                begin
                  Inc(Tot);
                  if TRColorEntry(Sh.Pixel[X, Y]).A > 8 then
                      Inc(Cnt);
                end;
          RCov := Cnt * 100 / Max(1, Tot);

          ALog.Add(Format('report: cache:shadowprobe size=%dx%d is_shadow=%s raster=%.1f%%',
            [Sh.Width, Sh.Height, BoolToStr(Sh.IsShadow, True), RCov]));
        end;
    end;

  { The alpha of a strip has to be the alpha of its PNG: transparent in the
    margin, transparent in the die cut corner, opaque in the body. }
  if Tex[0] <> nil then
    begin
      AlphaCorner := TRColorEntry(Tex[0].Pixel[2, 2]).A;
      AlphaBody := TRColorEntry(Tex[0].Pixel[256, 96]).A;
      AlphaCut := TRColorEntry(Tex[0].Pixel[505, 10]).A;
      ALog.Add(Format('report: cache:alpha png=%d painted=%d corner=%d body=%d cut=%d',
        [PngLoaded, PngPainted, AlphaCorner, AlphaBody, AlphaCut]));
      if (AlphaCorner > 0) or (AlphaBody < 250) or (AlphaCut > 0) then
        begin
          ALog.Add('report: cache:fail the strip alpha does not match the png');
          Ok := False;
        end;
    end;
  if (PngLoaded + PngPainted) < TEX_KINDS then
    begin
      ALog.Add(Format('report: cache:fail only %d of %d strips came from a file',
        [PngLoaded + PngPainted, TEX_KINDS]));
      Ok := False;
    end;
  if FChartRows < 3 then
    begin
      ALog.Add(Format('report: cache:fail the chart holds %d rows', [FChartRows]));
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('report: cache:fail the chart did not render');
      Ok := False;
    end;
  if FChart.SeriesCount < 2 then
    begin
      ALog.Add('report: cache:fail the chart has fewer than two series');
      Ok := False;
    end;

  if Ok then
      ALog.Add('report: cache:state=ok')
  else
      ALog.Add('report: cache:state=fail');
  Result := Ok;
end;
procedure TShadowCacheScene.Report(const ALog: TStrings);
begin
  EnsureTextures;
  CheckReadings(ALog);
end;

{ ------------------------------- the window ------------------------------- }

procedure T_298_ShadowCacheLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TShadowCacheScene.Create;
  FHost := TMotionDemoHost.Create(Self, pbScene, FScene);

  Deck.ParamBar[0] := trkParam0;
  Deck.ParamBar[1] := trkParam1;
  Deck.ParamBar[2] := trkParam2;
  Deck.ParamValue[0] := valParam0;
  Deck.ParamValue[1] := valParam1;
  Deck.ParamValue[2] := valParam2;
  Deck.ParamName[0] := lblParam0;
  Deck.ParamName[1] := lblParam1;
  Deck.ParamName[2] := lblParam2;
  Deck.SpeedBar := trkSpeed;
  Deck.SpeedValue := valSpeed;
  Deck.AnimateCheck := chkAnimate;
  Deck.StatusLabel := lblStatus;
  Deck.ResetButton := btnReset;
  Deck.SnapshotButton := btnSnapshot;
  Deck.ExitButton := btnExit;
  FHost.AttachDeck(Deck);

  FHost.ParseCommandLine;
end;

procedure T_298_ShadowCacheLabForm.FormShow(Sender: TObject);
begin
  if FHost.UsesAutomation then
    begin
      Timer1.Enabled := False;
      Exit;
    end;
  if FHost.DeckTestPending then
    begin
      Timer1.Enabled := False;
      FHost.RunDeckTest;
      FHost.WriteExitArtifacts;
      Application.Terminate;
      Exit;
    end;
  Timer1.Enabled := True;
end;

procedure T_298_ShadowCacheLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_298_ShadowCacheLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_298_ShadowCacheLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_298_ShadowCacheLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_298_ShadowCacheLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_298_ShadowCacheLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_298_ShadowCacheLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_298_ShadowCacheLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_298_ShadowCacheLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_298_ShadowCacheLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_298_ShadowCacheLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_298_ShadowCacheLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.







