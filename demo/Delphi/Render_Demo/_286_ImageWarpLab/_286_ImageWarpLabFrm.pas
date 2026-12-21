unit _286_ImageWarpLabFrm;

{
  IMAGE WARP LAB  (demo 286)
  ==========================

  ONE PICTURE, THREE WARPS, ONE MECHANISM
  ---------------------------------------
  The engine can place a bitmap in a rectangle and turn it.  It has no mesh,
  no quad and no per-vertex mapping, so every curved picture effect has to be
  built from rectangles: cut the picture into N vertical strips and give each
  strip its own destination rectangle.  This page does exactly that three ways
  (wave, lens, ripple) and then measures the only thing that matters about the
  trick - how fast the staircase steps shrink as N grows.

  WHY THE STRIP COUNT IS THE QUALITY DIAL
  ---------------------------------------
  The offset of a strip is o(u) with u in 0..1, so the step between neighbours
  is about |o'(u)| / N.  Doubling the strips halves the step, which is what the
  seam sweep in the log checks instead of asserting.  The seam is also why a
  warped picture never looks quite like a shader: the strips are straight, the
  curve is not, and the difference is a light band at every boundary.

  READINGS (written to <exe>_run.log)
    warp:coverage   the strips tile the source exactly, for every strip count
    warp:seam       neighbour step over a strip sweep: halves with N
    warp:preset     bounds and continuity of offset and scale, all three
    warp:draw       milliseconds per frame and per strip
    warp:commands   how many DrawPicture calls the page issues
    warp:state      ok only when every check passes

  FILES
    reads / writes only beside the exe, every name prefixed with the exe name:
    <exe>_photo.png, <exe>_data.json, <exe>_run.log, <exe>_screen.png
}

{$POINTERMATH ON}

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
  System.StrUtils,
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
  MotionDemo.Chrome,
  MotionDemo.Host;

const
  { The source picture.  Same size as the blend page, 16:10, drawn 1:1 at
    1600 x 900 so a strip boundary on screen is a strip boundary in the source
    and not a resampling artefact. }
  IMG_W = 288;
  IMG_H = 180;

  { Page grid, shared with 282 .. 285. }
  CELLS = 4;
  GUTTER = 20;
  CELL_INSET = 48;
  TITLE_H = 54;
  CAPTION_H = 56;
  ROW_GUTTER = 16;

  { Strip range: below 8 a wave is a polygon, above 192 the step is under a
    tenth of a pixel and the demonstration has nothing left to show. }
  STRIP_MIN = 8;
  STRIP_MAX = 192;
  STRIP_DEFAULT = 48;

  { The strip counts the seam sweep walks through. }
  SWEEP_COUNT = 5;

type
  { The three warps.  All of them are a vertical offset and a vertical scale
    per column, which is exactly what a rectangle can express. }
  TWarpPreset = (wpWave, wpPinch, wpRipple);

  TWarpScene = class(TDemoScene)
  private
    FPhoto: TMRaster;
    FSlot: TRasterSlot;
    FFromFile: Boolean;
    FSaved: Boolean;
    FBuildMs: Double;
    FDrawMs: Double;
    FLastStrips: Single;
    FLastBend: Single;
    FLastPhase: Single;
    FStrips: Integer;
    FAmp: Single;
    FPhase: Single;
    FBuilt: Boolean;
    procedure LoadOrBuildPhoto;
    function PhotoFileName: string;
    function PictureRectFor(const R: TDERect; const AW, AH: Integer): TDERect;
    procedure DrawSourcePanel(D: TDrawEngine; const R: TDERect);
    procedure DrawWarpPanel(D: TDrawEngine; const R: TDERect;
      const APreset: TWarpPreset);
    procedure DrawStripPlan(D: TDrawEngine; const R: TDERect);
    procedure DrawSeamTable(D: TDrawEngine; const R: TDERect);
    procedure DrawSeamCurve(D: TDrawEngine; const R: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_286_ImageWarpLabForm = class(TForm)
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
    FScene: TWarpScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _286_ImageWarpLabForm: T_286_ImageWarpLabForm;

implementation

{$R *.fmx}

{ -------------------------------- the warp -------------------------------- }

{ "ok" or "bad" for the readings: a log line should not print True. }
function OkStr(const B: Boolean): string;
begin
  if B then
      Result := 'ok'
  else
      Result := 'bad';
end;

function PresetName(const P: TWarpPreset): string;
begin
  case P of
    wpPinch: Result := 'LENS';
    wpRipple: Result := 'RIPPLE';
  else
    Result := 'WAVE';
  end;
end;

function PresetNote(const P: TWarpPreset): string;
begin
  case P of
    wpPinch: Result := 'columns squeezed towards the middle';
    wpRipple: Result := 'a radial wave: offset and scale together';
  else
    Result := 'a travelling sine in the column offset';
  end;
end;

{ Vertical shift of the column at u in 0..1, in pixels.  APhase is in turns
  (0..1), not radians, so the animation never has to convert anything and the
  same value can be printed as degrees without a second convention. }
function WarpOffset(const P: TWarpPreset; const U, AAmp, APhase: Single): Single;
var
  R: Single;
begin
  case P of
    wpWave:
      Result := AAmp * IMG_H * 0.22 * Sin((U * 1.5 + APhase) * 2 * Pi);
    wpRipple:
      begin
        R := Abs(U - 0.5) * 2;
        Result := AAmp * IMG_H * 0.16 * Sin((R * 2.5 + APhase) * 2 * Pi);
      end;
  else
    Result := 0;
  end;
end;

{ Vertical stretch of the column.  1.0 leaves it alone; the lens pulls the
  middle thinner, the ripple does the same with the radial distance.  Both stay
  inside 0.55 .. 1.0 for any bend, which is what keeps a strip from inverting. }
function WarpScale(const P: TWarpPreset; const U, AAmp: Single): Single;
var
  R: Single;
begin
  case P of
    wpPinch:
      Result := 1 - 0.42 * AAmp * (1 - Sqr(2 * U - 1));
    wpRipple:
      begin
        R := Abs(U - 0.5) * 2;
        Result := 1 - 0.28 * AAmp * (1 - R);
      end;
  else
    Result := 1;
  end;
end;

{ The largest absolute offset any preset can reach at this bend, in source
  pixels.  Sampled rather than hard coded, so the reservation below and the
  reading in the log can never disagree with the curve that is drawn. }
function WarpMaxOff(const P: TWarpPreset; const AAmp: Single): Single;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to 256 do
      Result := Max(Result, Abs(WarpOffset(P, I / 256, AAmp, 0)));
end;

{ The visible banding: the largest jump between neighbouring strip offsets.
  This is the number the page is about, and the reason the sweep in the log can
  claim that doubling the strips halves it. }
function SeamStep(const P: TWarpPreset; const N: Integer;
  const AAmp, APhase: Single): Single;
var
  I: Integer;
  U0, U1: Single;
begin
  Result := 0;
  if N < 2 then
      Exit;
  for I := 0 to N - 2 do
    begin
      U0 := (I + 0.5) / N;
      U1 := (I + 1.5) / N;
      Result := Max(Result, Abs(WarpOffset(P, U1, AAmp, APhase) -
        WarpOffset(P, U0, AAmp, APhase)));
    end;
end;

{ Snaps a rectangle to whole pixels.  Strip boundaries are fractional by
  nature, but the picture itself is 1:1 in the 1600 x 900 page, so the outer
  frame is kept on the pixel grid. }
function PixelRect(const R: TDERect): TDERect;
begin
  Result := RectV2(Round(R[0, 0]), Round(R[0, 1]), Round(R[1, 0]), Round(R[1, 1]));
end;

{ ------------------------------- the scene -------------------------------- }

constructor TWarpScene.Create;
begin
  Meta.FileBase := '_286_ImageWarpLab';
  Meta.Title := 'IMAGE WARP LAB';
  Meta.Subtitle := 'three curves, one mechanism: vertical strips';
  Meta.Description := 'wave, lens and ripple built from rectangles';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'STRIPS', STRIP_MIN, STRIP_MAX, STRIP_DEFAULT, ' strips');
  SetLiveParamSpec(1, 'BEND', 0, 100, 55, ' %');
  SetLiveParamSpec(2, 'PHASE', 0, 360, 0, ' deg');
  PhaseCount := 1;

  FStrips := STRIP_DEFAULT;
  FAmp := 0.55;
  FPhoto := TMRaster.Create;
  FSlot := TRasterSlot.Create;
end;

destructor TWarpScene.Destroy;
begin
  FSlot.Free;
  FPhoto.Free;
  inherited;
end;

function TWarpScene.PhotoFileName: string;
begin
  Result := ExtractFilePath(ParamStr(0)) + Meta.FileBase + '_photo.png';
end;

{ The picture is an asset: a file beside the exe wins, otherwise the shared
  generator paints it and the result is written out, so the folder is self
  describing and a user can swap in their own photograph of the same size. }
procedure TWarpScene.LoadOrBuildPhoto;
var
  F: string;
  Clock: TStopwatch;
begin
  if FBuilt then
      Exit;
  Clock := TStopwatch.StartNew;
  F := PhotoFileName;
  FFromFile := False;
  if FileExists(F) then
    begin
      try
        FPhoto.LoadFromFile(F);
        FFromFile := (FPhoto.Width = IMG_W) and (FPhoto.Height = IMG_H);
      except
        FFromFile := False;
      end;
    end;
  FSaved := False;
  if not FFromFile then
    begin
      BuildPhotoRaster(FPhoto, IMG_W, IMG_H);
      try
        FPhoto.SaveToFile(F);
        FSaved := True;
      except
        { A read-only folder must not stop the page from drawing. }
        FSaved := False;
      end;
    end;
  FPhoto.ReadyBits;
  FSlot.Invalidate;
  FBuildMs := Clock.Elapsed.TotalMilliseconds;
  FBuilt := True;
end;

{ -------------------------------- the panels ------------------------------ }

function TWarpScene.PictureRectFor(const R: TDERect; const AW, AH: Integer): TDERect;
var
  BW, BH, S, DW, DH, X0, Y0: Single;
begin
  Result := R;
  BW := R[1, 0] - R[0, 0];
  BH := R[1, 1] - R[0, 1];
  if (AW <= 0) or (AH <= 0) or (BW <= 0) or (BH <= 0) then
      Exit;
  { Never upscale, and reserve a margin on the vertical axis: the warps move
    the picture up and down by up to a fifth of its height, and a picture that
    is already touching the cell border would be clipped by its own effect. }
  S := Min(Min(1, BW / AW), BH / (AH * 1.45));
  DW := AW * S;
  DH := AH * S;
  X0 := R[0, 0] + (BW - DW) * 0.5;
  Y0 := R[0, 1] + (BH - DH) * 0.5;
  Result := PixelRect(RectV2(X0, Y0, X0 + DW, Y0 + DH));
end;

procedure TWarpScene.DrawSourcePanel(D: TDrawEngine; const R: TDERect);
var
  Bmp: TBitmap;
  Box, Pic: TDERect;
  Src, Fit: string;
  Scale: Single;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), AccentColor);
  D.DrawText('PHOTO', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('the one bitmap every panel draws', 10,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  Box := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);
  Bmp := FSlot.BitmapOf(FPhoto);
  if (Bmp <> nil) and (FPhoto.Width > 0) then
    begin
      Pic := PictureRectFor(Box, IMG_W, IMG_H);
      D.FillBox(RectV2(Pic[0, 0] - 2, Pic[0, 1] - 2, Pic[1, 0] + 2, Pic[1, 1] + 2),
        C(0.010, 0.014, 0.020, 1));
      D.DrawPicture(Bmp, RectV2(0, 0, IMG_W, IMG_H), Pic, 1.0);
      D.DrawBox(Pic, C(0.30, 0.42, 0.54, 0.8), 1);
      { The cell is not always big enough for one to one, so the caption states
        what this window actually shows instead of a fixed claim. }
      Scale := (Pic[1, 1] - Pic[0, 1]) / IMG_H;
      if Abs(Scale - 1) < 0.02 then
          Fit := '1:1 at this window, no resample'
      else
          Fit := Format('%.2f x fit, engine filtered', [Scale]);
    end
  else
    begin
      D.FillBox(Box, C(0.010, 0.014, 0.020, 1));
      Fit := 'bitmap missing';
    end;

  if FFromFile then
      Src := 'file ' + ExtractFileName(PhotoFileName)
  else
      Src := 'generated + saved';
  D.DrawText(Format('%d x %d  /  %s', [IMG_W, IMG_H, Src]), 10,
    RectV2(R[0, 0] + 18, R[1, 1] - 40, R[1, 0] - 18, R[1, 1] - 24), MutedColor, False);
  D.DrawText(Fit, 10,
    RectV2(R[0, 0] + 18, R[1, 1] - 24, R[1, 0] - 18, R[1, 1] - 6), AccentColor, False);
end;

{ One warped panel: N vertical strips, each its own source and destination
  rectangle.  This is the whole of the technique; the rest of the page is
  measurement. }
procedure TWarpScene.DrawWarpPanel(D: TDrawEngine; const R: TDERect;
  const APreset: TWarpPreset);
var
  Bmp: TBitmap;
  Box, Pic, Sour, Dest: TDERect;
  DW, DH, UX0, UX1, UC, S, HH, CY, OFF, Reserve: Single;
  I, N: Integer;
  Accent: TDEColor;
begin
  case APreset of
    wpPinch: Accent := VioletColor;
    wpRipple: Accent := PinkColor;
  else
    Accent := AmberColor;
  end;

  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), Accent);
  D.DrawText(PresetName(APreset), 13, RectV2(R[0, 0] + 18, R[0, 1] + 10,
    R[1, 0] - 12, R[0, 1] + 28), InkColor, False);
  D.DrawText(PresetNote(APreset), 10, RectV2(R[0, 0] + 18, R[0, 1] + 28,
    R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  Box := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);
  Bmp := FSlot.BitmapOf(FPhoto);
  if (Bmp = nil) or (FPhoto.Width = 0) then
    begin
      D.FillBox(Box, C(0.010, 0.014, 0.020, 1));
      Exit;
    end;

  N := FStrips;

  { The offsets are authored in source pixels; scale them into destination
    pixels so the curve keeps its shape when the cell is smaller than the
    bitmap.  The reserved band equals the largest offset, so a crest can never
    climb out of the frame -- the engine has no clip rectangle to save us. }
  Pic := PictureRectFor(Box, IMG_W, IMG_H);
  DH := Pic[1, 1] - Pic[0, 1];
  Reserve := WarpMaxOff(APreset, FAmp) * (DH / IMG_H);
  if (Box[1, 1] - Box[0, 1]) > Reserve * 2 + 4 then
      Box := RectV2(Box[0, 0], Box[0, 1] + Reserve, Box[1, 0], Box[1, 1] - Reserve);

  Pic := PictureRectFor(Box, IMG_W, IMG_H);
  DW := Pic[1, 0] - Pic[0, 0];
  DH := Pic[1, 1] - Pic[0, 1];

  for I := 0 to N - 1 do
    begin
      UX0 := I / N;
      UX1 := (I + 1) / N;
      UC := (UX0 + UX1) * 0.5;
      Sour := RectV2(UX0 * IMG_W, 0, UX1 * IMG_W, IMG_H);
      OFF := WarpOffset(APreset, UC, FAmp, FPhase) * (DH / IMG_H);
      S := WarpScale(APreset, UC, FAmp);
      HH := DH * S;
      CY := Pic[0, 1] + DH * 0.5 + OFF;
      Dest := RectV2(Pic[0, 0] + UX0 * DW, CY - HH * 0.5,
        Pic[0, 0] + UX1 * DW, CY + HH * 0.5);
      D.DrawPicture(Bmp, Sour, Dest, 1.0);
    end;

  D.DrawBox(Pic, C(0.30, 0.42, 0.54, 0.8), 1);
  D.DrawText(Format('%d strips  /  bend %d %%', [N, Round(FLastBend)]), 10,
    RectV2(R[0, 0] + 18, R[1, 1] - 40, R[1, 0] - 18, R[1, 1] - 24), MutedColor, False);
  D.DrawText(Format('%d DrawPicture calls', [N]), 10,
    RectV2(R[0, 0] + 18, R[1, 1] - 24, R[1, 0] - 18, R[1, 1] - 6), Accent, False);
end;

{ ------------------------------- the strip plan --------------------------- }

{ Twelve strips of the wave, with the true curve dotted on top and the offsets
  exaggerated three times: at the real amplitude the staircase is nearly
  invisible at this size, which is the point, but not a picture one can read. }
procedure TWarpScene.DrawStripPlan(D: TDrawEngine; const R: TDERect);
const
  SHOWN = 12;
  EXAGGERATE = 3;
var
  I: Integer;
  X0, Y0, PW, PH, UX, PX, PY, OFF, Mid, Span, BarW: Single;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), GreenColor);
  D.DrawText('STRIP PLAN', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('twelve strips of the wave, offset exaggerated x3', 10,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  X0 := R[0, 0] + 20;
  Y0 := R[0, 1] + 58;
  PW := (R[1, 0] - R[0, 0]) - 40;
  PH := (R[1, 1] - R[0, 1]) - 96;
  if (PW < 40) or (PH < 30) then
      Exit;
  Mid := Y0 + PH * 0.5;
  Span := IMG_H * 0.22 * EXAGGERATE;

  { Zero line: without it a staircase is just noise. }
  D.DrawBox(RectV2(X0, Mid, X0 + PW, Mid), C(0.24, 0.34, 0.46, 0.6), 1);

  { The true curve at full bend, sampled and drawn as one pixel dots. }
  I := 0;
  while I <= 120 do
    begin
      UX := I / 120;
      OFF := WarpOffset(wpWave, UX, 1.0, FPhase);
      PX := X0 + UX * PW;
      PY := Mid - (OFF * EXAGGERATE) / Span * (PH * 0.46);
      D.FillBox(RectV2(PX - 1, PY - 1, PX + 1, PY + 1), C(0.55, 0.68, 0.82, 0.9));
      Inc(I, 2);
    end;

  { The staircase the engine actually draws: one flat bar per strip. }
  BarW := PW / SHOWN;
  for I := 0 to SHOWN - 1 do
    begin
      UX := (I + 0.5) / SHOWN;
      OFF := WarpOffset(wpWave, UX, FAmp, FPhase);
      PX := X0 + I * BarW;
      PY := Mid - (OFF * EXAGGERATE) / Span * (PH * 0.46);
      D.FillBox(RectV2(PX + 0.5, PY - 2.5, PX + BarW - 0.5, PY + 2.5), AmberColor);
      if I > 0 then
          D.FillBox(RectV2(PX - 0.5, PY - 2.5, PX + 0.5, PY + 2.5),
            C(0.85, 0.55, 0.16, 1));
    end;

  OFF := SeamStep(wpWave, SHOWN, FAmp, FPhase);
  D.DrawText(Format('step at %d strips = %.2f px  /  current wave', [SHOWN, OFF]), 9,
    RectV2(R[0, 0] + 20, R[1, 1] - 26, R[1, 0] - 20, R[1, 1] - 8), MutedColor, False);
end;

{ The seam table: the same claim in numbers, for strip counts the slider cannot
  reach in one gesture.  Full bend and phase zero, so the rows are comparable
  with each other and with the curve beside them. }
procedure TWarpScene.DrawSeamTable(D: TDrawEngine; const R: TDERect);
var
  I, K: Integer;
  Y: Single;
  Step, Sum, Gap, U, PrevU: Single;
  Ns: array [0 .. SWEEP_COUNT - 1] of Integer;
  COL: array [0 .. 3] of Single;
  Usable, W: Single;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), AccentColor);
  D.DrawText('SEAM TABLE', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('wave at full bend, phase 0', 10,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  { The table sits in a cell whose width follows the window, so the four columns
    are fractions of the usable width instead of fixed pixels; at 1280 the last
    column used to run under the panel edge. }
  W := R[1, 0] - R[0, 0];
  Usable := W - 40;
  COL[0] := 16;
  COL[1] := 16 + Usable * 0.26;
  COL[2] := 16 + Usable * 0.55;
  COL[3] := 16 + Usable * 0.80;

  for I := 0 to SWEEP_COUNT - 1 do
      Ns[I] := STRIP_MIN * (1 shl I);

  Y := R[0, 1] + 46;
  D.DrawText('STRIPS', 9, RectV2(R[0, 0] + COL[0], Y, R[0, 0] + COL[0] + 62, Y + 13),
    MutedColor, False);
  D.DrawText('STEP px', 9, RectV2(R[0, 0] + COL[1], Y, R[0, 0] + COL[1] + 64, Y + 13),
    MutedColor, False);
  D.DrawText('BAND', 9, RectV2(R[0, 0] + COL[2], Y, R[0, 0] + COL[2] + 58, Y + 13),
    MutedColor, False);
  D.DrawText('TILE', 9, RectV2(R[0, 0] + COL[3], Y, R[0, 0] + COL[3] + 62, Y + 13),
    MutedColor, False);

  for I := 0 to SWEEP_COUNT - 1 do
    begin
      Step := SeamStep(wpWave, Ns[I], 1.0, 0);
      { Tiling: the strips must cover the source exactly, so the widths are
        summed in pixels and the widest strip is reported next to them. }
      Sum := 0;
      Gap := 0;
      PrevU := 0;
      for K := 0 to Ns[I] - 1 do
        begin
          U := (K + 1) / Ns[I];
          Sum := Sum + (U - PrevU) * IMG_W;
          Gap := Max(Gap, (U - PrevU) * IMG_W);
          PrevU := U;
        end;
      { Rows are 16 px apart so the conclusion line below them keeps its own
        band: at 1600x900 the bottom row block is only 166 px tall. }
      Y := R[0, 1] + 62 + I * 16;
      D.DrawText(IntToStr(Ns[I]), 9,
        RectV2(R[0, 0] + COL[0], Y, R[0, 0] + COL[0] + 62, Y + 15), InkColor, False);
      D.DrawText(Format('%.2f', [Step]), 9,
        RectV2(R[0, 0] + COL[1], Y, R[0, 0] + COL[1] + 64, Y + 15), InkColor, False);
      D.DrawText(IntToStr(Ceil(Step)) + ' px', 9,
        RectV2(R[0, 0] + COL[2], Y, R[0, 0] + COL[2] + 58, Y + 15), MutedColor, False);
      D.DrawText(Format('%.1f px', [Sum]), 9,
        RectV2(R[0, 0] + COL[3], Y, R[0, 0] + COL[3] + 62, Y + 15), MutedColor, False);
    end;

  D.DrawText('BAND = the widest visible step, rounded up', 9,
    RectV2(R[0, 0] + 16, R[1, 1] - 20, R[1, 0] - 16, R[1, 1] - 5), MutedColor, False);
end;

{ Bars of the same seam numbers: the halving is a straight line on a log axis
  and a hyperbola here, and either way it is the page's only real claim. }
procedure TWarpScene.DrawSeamCurve(D: TDrawEngine; const R: TDERect);
var
  I, N: Integer;
  X0, Y0, PW, PH, Step, MaxStep, BarW, BH: Single;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), PinkColor);
  D.DrawText('SEAM CURVE', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('widest step in px at full bend, 8 -> 128 strips', 10,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  X0 := R[0, 0] + 16;
  Y0 := R[0, 1] + 50;
  PW := (R[1, 0] - R[0, 0]) - 32;
  { 50 px above (title + subtitle + air), 34 px below for the two-line bar
    labels, 12 px bottom padding. }
  PH := (R[1, 1] - R[0, 1]) - 96;
  if (PW < 40) or (PH < 24) then
      Exit;

  MaxStep := SeamStep(wpWave, STRIP_MIN, 1.0, 0);
  if MaxStep <= 0 then
      MaxStep := 1;

  BarW := PW / (SWEEP_COUNT * 1.6);
  for I := 0 to SWEEP_COUNT - 1 do
    begin
      N := STRIP_MIN * (1 shl I);
      Step := SeamStep(wpWave, N, 1.0, 0);
      BH := (Step / MaxStep) * PH;
      D.FillBox(RectV2(X0 + I * BarW * 1.6, Y0 + PH - BH,
        X0 + I * BarW * 1.6 + BarW, Y0 + PH), C(0.86, 0.36, 0.60, 0.92));
      D.DrawText(IntToStr(N), 9, RectV2(X0 + I * BarW * 1.6 - 6, Y0 + PH + 2,
        X0 + I * BarW * 1.6 + BarW + 6, Y0 + PH + 15), MutedColor, True);
      D.DrawText(Format('%.1f', [Step]), 9, RectV2(X0 + I * BarW * 1.6 - 6, Y0 + PH + 15,
        X0 + I * BarW * 1.6 + BarW + 6, Y0 + PH + 29), C(0.86, 0.36, 0.60, 0.92), True);
    end;

  D.DrawBox(RectV2(X0, Y0 + PH, X0 + PW, Y0 + PH), C(0.30, 0.42, 0.54, 0.8), 1);
end;

{ --------------------------------- one frame ------------------------------ }

procedure TWarpScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R, RowA, RowB, Cell, RPlan, RTable, RCurve: TDERect;
  CellW: Single;
  Clock: TStopwatch;
begin
  LoadOrBuildPhoto;

  FLastStrips := EnsureRange(Ctx.LiveParam[0], STRIP_MIN, STRIP_MAX);
  FStrips := Round(FLastStrips);
  FLastBend := EnsureRange(Ctx.LiveParam[1], 0, 100);
  FAmp := FLastBend / 100;
  FLastPhase := EnsureRange(Ctx.LiveParam[2], 0, 360);
  FPhase := FLastPhase / 360;

  { The phase is the one thing that moves: a travelling wave is the cheapest
    way to show that the strips are rebuilt every frame from the same bitmap. }
  if Ctx.LiveActive and (Ctx.Time > 0) then
    begin
      FPhase := FPhase + Ctx.Time * 0.22;
      FPhase := FPhase - Floor(FPhase);
      FLastPhase := FPhase * 360;
    end;

  DrawHeader(D, Ctx, '_286  WARP', 'IMAGE WARP LAB',
    'no mesh, no quad: three curves made of vertical strips of one bitmap',
    'Z.DRAWENGINE  /  STRIP WARP', 'WAVE + LENS + RIPPLE');

  R := ContentRect(Ctx);
  CellW := (R[1, 0] - R[0, 0] - GUTTER * (CELLS - 1)) / CELLS;

  RowA := RectV2(R[0, 0], R[0, 1], R[1, 0],
    R[0, 1] + Min(Round((R[1, 1] - R[0, 1]) * 0.74),
    Round(TITLE_H + CellW - CELL_INSET + CAPTION_H + 10)));
  RowB := RectV2(R[0, 0], RowA[1, 1] + ROW_GUTTER, R[1, 0], R[1, 1]);

  D.Flush;
  Clock := TStopwatch.StartNew;

  Cell := ColumnRect(RowA, 0, CELLS, GUTTER);
  DrawSourcePanel(D, Cell);
  Cell := ColumnRect(RowA, 1, CELLS, GUTTER);
  DrawWarpPanel(D, Cell, wpWave);
  Cell := ColumnRect(RowA, 2, CELLS, GUTTER);
  DrawWarpPanel(D, Cell, wpPinch);
  Cell := ColumnRect(RowA, 3, CELLS, GUTTER);
  DrawWarpPanel(D, Cell, wpRipple);

  D.Flush;
  FDrawMs := Clock.Elapsed.TotalMilliseconds;

  if (RowB[1, 1] - RowB[0, 1]) >= 90 then
    begin
      RPlan := RectV2(RowB[0, 0], RowB[0, 1], RowB[0, 0] + CellW * 2 + GUTTER, RowB[1, 1]);
      RTable := RectV2(RPlan[1, 0] + GUTTER, RowB[0, 1], RPlan[1, 0] + GUTTER + CellW, RowB[1, 1]);
      RCurve := RectV2(RTable[1, 0] + GUTTER, RowB[0, 1], RTable[1, 0] + GUTTER + CellW, RowB[1, 1]);
      DrawStripPlan(D, RPlan);
      DrawSeamTable(D, RTable);
      DrawSeamCurve(D, RCurve);
    end;

  DrawFooter(D, Ctx,
    'One bitmap, N rectangles per panel: the step between strips is about 1/N, which is the whole quality dial.',
    Format('BUILD %.1f ms  /  PAINT %.1f ms  /  %d x 3 DRAWS',
    [FBuildMs, FDrawMs, FStrips]));
end;

{ ------------------------------- the readings ----------------------------- }

function TWarpScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I, K, N, Idx: Integer;
  Ns: array [0 .. SWEEP_COUNT - 1] of Integer;
  Steps: array [0 .. SWEEP_COUNT - 1] of Single;
  U, PrevU, Sum, Gap, Step, Ratio: Single;
  Off, S, MaxOff: Single;
  SPrev, MaxSStep: Single;
  P: TWarpPreset;
  Presets: array [0 .. 2] of TWarpPreset;
begin
  Ok := True;

  ALog.Add(Format('warp:source %dx%d', [FPhoto.Width, FPhoto.Height]));
  if FFromFile then
      ALog.Add('warp:photo=file')
  else if FSaved then
      ALog.Add('warp:photo=synth+saved')
  else
      ALog.Add('warp:photo=synth');
  Ok := Ok and (FPhoto.Width = IMG_W) and (FPhoto.Height = IMG_H);

  for I := 0 to SWEEP_COUNT - 1 do
      Ns[I] := STRIP_MIN * (1 shl I);

  { Coverage: the strips must tile the source exactly at every count, which is
    the one thing that cannot be left to the painter's floats. }
  for I := 0 to SWEEP_COUNT - 1 do
    begin
      N := Ns[I];
      Sum := 0;
      Gap := 0;
      PrevU := 0;
      for K := 0 to N - 1 do
        begin
          U := (K + 1) / N;
          Sum := Sum + (U - PrevU) * IMG_W;
          Gap := Max(Gap, Abs(U - PrevU) * IMG_W);
          PrevU := U;
        end;
      ALog.Add(Format('warp:coverage strips=%d sum=%.2f widest_strip=%.2f', [N, Sum, Gap]));
      Ok := Ok and (Abs(Sum - IMG_W) < 0.01) and (Abs(PrevU - 1) < 0.0001);
    end;
  ALog.Add(Format('warp:tile=%s', [OkStr(Ok)]));

  { Seam sweep: the widest step must shrink as 1/N.  Checking the ratio rather
    than the absolute value keeps the claim independent of the amplitude. }
  for I := 0 to SWEEP_COUNT - 1 do
    begin
      Steps[I] := SeamStep(wpWave, Ns[I], 1.0, 0);
      ALog.Add(Format('warp:seam strips=%d step=%.3f px', [Ns[I], Steps[I]]));
    end;
  for I := 1 to SWEEP_COUNT - 1 do
    begin
      if Steps[I] <= 0 then
        begin
          Ok := False;
          Continue;
        end;
      Ratio := Steps[I - 1] / Steps[I];
      ALog.Add(Format('warp:seam ratio %d/%d = %.2f', [Ns[I - 1], Ns[I], Ratio]));
      Ok := Ok and (Ratio > 1.60) and (Ratio < 2.40);
    end;
  ALog.Add(Format('warp:seam_claim=%s', [OkStr(Ok)]));

  { Every preset must stay bounded and continuous, otherwise the picture leaves
    its cell or a strip inverts. }
  Presets[0] := wpWave;
  Presets[1] := wpPinch;
  Presets[2] := wpRipple;
  for Idx := 0 to 2 do
    begin
      P := Presets[Idx];
      MaxOff := 0;
      Step := 0;
      MaxSStep := 0;
      SPrev := 1.0;
      for K := 0 to 64 do
        begin
          U := K / 64;
          Off := WarpOffset(P, U, 1.0, 0);
          S := WarpScale(P, U, 1.0);
          MaxOff := Max(MaxOff, Abs(Off));
          Ok := Ok and (S > 0.50) and (S <= 1.0001);
          if K > 0 then
            begin
              Step := Max(Step, Abs(Off - WarpOffset(P, (K - 1) / 64, 1.0, 0)));
              MaxSStep := Max(MaxSStep, Abs(S - SPrev));
            end;
          SPrev := S;
        end;
      { One sample step at 1/64 of the source: the offset jump and the scale
        jump of the curve itself, so the two kinds of staircase are separate. }
      ALog.Add(Format('warp:preset name=%s max_off=%.2f max_off_step=%.2f max_scale_step=%.3f', [
        PresetName(P), MaxOff, Step, MaxSStep]));
      Ok := Ok and (MaxOff <= IMG_H * 0.25) and (Step <= IMG_H * 0.25);
      { The lens curvature has the steepest slope of the three presets: at full
        bend dS/dU reaches 1.68 at the panel edges, so one 1/64 sample step may
        legitimately move the scale by ~0.026. Anything above 0.03 would mean a
        discontinuity rather than curvature. }
      Ok := Ok and (MaxSStep <= 0.03);
    end;
  ALog.Add(Format('warp:bounds=%s', [OkStr(Ok)]));

  if FBuildMs > 0 then
      ALog.Add(Format('warp:draw build_ms=%.1f paint_ms=%.1f per_strip_us=%.1f', [
        FBuildMs, FDrawMs, FDrawMs * 1000 / Max(1, FStrips * 3)]))
  else
      ALog.Add('warp:draw=not-measured');

  ALog.Add(Format('warp:commands strips=%d panels=3 total=%d', [
    FStrips, FStrips * 3]));

  if Ok then
      ALog.Add('warp:state=ok')
  else
      ALog.Add('warp:state=failed');
  Result := Ok;
end;

procedure TWarpScene.Report(const ALog: TStrings);
begin
  { A report must stand on its own: build the picture first so the numbers
    describe a real bitmap, even when no paint ever ran. }
  LoadOrBuildPhoto;
  CheckReadings(ALog);
end;

{ -------------------------------- the form -------------------------------- }

procedure T_286_ImageWarpLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TWarpScene.Create;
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

procedure T_286_ImageWarpLabForm.FormShow(Sender: TObject);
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

procedure T_286_ImageWarpLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FScene.Free;
end;

procedure T_286_ImageWarpLabForm.pbScenePaint(Sender: TObject;
  Canvas: TCanvas);
begin
  FHost.PaintLive;
end;

procedure T_286_ImageWarpLabForm.Timer1Timer(Sender: TObject);
begin
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_286_ImageWarpLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_286_ImageWarpLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_286_ImageWarpLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_286_ImageWarpLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_286_ImageWarpLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_286_ImageWarpLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_286_ImageWarpLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_286_ImageWarpLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

function T_286_ImageWarpLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 1;
end;

end.
