unit _285_ImageBlendLabFrm;

{
  IMAGE BLEND LAB  (demo 285)
  ===========================

  WHAT THIS DEMO DOES
  -------------------
  Two 288 x 180 pictures, one photograph and one painted overlay, combined four
  ways on a single page:

    PHOTO A        the base picture, untouched
    OVERLAY B      the layer laid on top, built from arithmetic so it needs no
                   asset and has a full dynamic range on purpose
    ENGINE ALPHA   DrawPicture(A) then DrawPicture(B, alpha): the only blend the
                   engine API offers, and the only one an application should
                   ever ask it for
    CPU COMPOSITE  A and B mixed per channel by NORMAL, SCREEN, MULTIPLY or
                   DIFFERENCE, then weighted against A by a luminance mask
                   taken from A itself

  WHY IT IS A SEPARATE PAGE
  -------------------------
  282 placed a picture, 283 resampled one, 284 cut pieces out of one.  This page
  is the first one that owns two pictures at once, which is where the engine
  stops helping: a constant alpha is a cross fade, not a blend mode, and every
  UI layer with a soft edge or a "lighten" look is composited by the caller.

  THE MATH, WRITTEN ONCE
  ----------------------
    normal      out = lerp(a, b, t)
    screen      out = 255 - (255 - a) * (255 - b) / 255
    multiply    out = a * b / 255
    difference  out = |a - b|
    mask        m   = smoothstep(40, 200, luma(a))
    final       out = lerp(a, blend(a, b), m * level)

  The compositor is integer arithmetic in 1/256 units; the table on the page
  compares it against the same algebra evaluated in floating point, so a
  rounding mistake shows up as a number and not as a slightly wrong picture.

  READINGS (written to <exe>_run.log)
    blnd:source   sizes and provenance of both pictures
    blnd:mode     the four modes over a 16 x 16 pair sweep, checked against
                  algebraic identities that do not depend on the code
    blnd:alpha    the alpha ramp: endpoints exact, monotone in between
    blnd:mask     mask weight monotone and exact at both ends, and level 0
                  compared against A pixel for pixel on the real rasters
    blnd:raster   the composite is the size of its inputs
    blnd:draw     build, composite and paint milliseconds
    blnd:engine   what the engine can do, stated as information
    blnd:state    ok only when every check passes

  FILES
    reads / writes only beside the exe, every name prefixed with the exe name:
    <exe>_photo.png, <exe>_overlay.png, <exe>_mask.png, <exe>_blend.png,
    <exe>_data.json, <exe>_run.log, <exe>_screen.png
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
  { Working size of both pictures.  16:10 fits the picture area of a page cell
    at 1600 x 900 at exactly 1:1, so the composite shown and the composite
    computed are the same pixels; 52 thousand of them stay far below a
    millisecond, which is what makes a per-frame rebuild affordable. }
  BLEND_W = 288;
  BLEND_H = 180;

  { Page grid, shared with 282 .. 284 so the four pages read as one series. }
  CELLS = 4;
  GUTTER = 20;
  CELL_INSET = 48;
  TITLE_H = 54;
  CAPTION_H = 56;
  ROW_GUTTER = 16;

  { Nine swatches of the alpha ramp: 0 .. 100 in eighths. }
  RAMP_STEPS = 9;

  { The smoothstep band of the luminance mask, in luma levels.  Below 40 the
    base is dark and the layer is not applied at all; above 200 it is applied
    in full; in between it fades, which is the only part that looks like a
    mask and not like a hard cut. }
  MASK_LO = 40;
  MASK_HI = 200;

type
  { The four modes the CPU compositor offers.  The order is the order of the
    slider, of the table rows and of the enum, so the page cannot disagree
    with itself about which mode is which. }
  TBlendMode = (bmNormal, bmScreen, bmMultiply, bmDifference);

  TBlendScene = class(TDemoScene)
  private
    FA: TMRaster;                 { the photograph, the base layer }
    FB: TMRaster;                 { the overlay, the top layer }
    FMask: TMRaster;              { mask weights as a grey picture }
    FOut: TMRaster;               { the composite the page shows }
    FRampA: TMRaster;             { flat colours for the alpha ramp swatches }
    FRampB: TMRaster;
    FSlotA: TRasterSlot;
    FSlotB: TRasterSlot;
    FSlotMask: TRasterSlot;
    FSlotOut: TRasterSlot;
    FSlotRampA: TRasterSlot;
    FSlotRampB: TRasterSlot;
    FFromFileA: Boolean;
    FFromFileB: Boolean;
    FSavedA: Boolean;
    FSavedB: Boolean;
    FBuildMs: Double;
    FCompMs: Double;
    FDrawMs: Double;
    FLastMode: Single;
    FLastAlpha: Single;
    FLastMask: Single;
    FMode: TBlendMode;
    FMaskMean: Double;
    FCompKey: string;
    FBuilt: Boolean;
    FComposited: Boolean;
    procedure LoadOrBuildSources;
    procedure BuildOverlay;
    procedure BuildMask;
    procedure BuildRampPair;
    procedure CompositeInto(Dst: TMRaster; const ALevel: Single);
    procedure RefreshComposite;
    procedure ModeRow(const AMode: TBlendMode; out MeanA, MeanB, MeanOut: Double;
      out MaxDelta: Integer);
    function PhotoFileName: string;
    function OverlayFileName: string;
    function MaskFileName: string;
    function BlendFileName: string;
    function PictureRectFor(const R: TDERect; const AW, AH: Integer): TDERect;
    procedure DrawStillPanel(D: TDrawEngine; const R: TDERect; ASlot: TRasterSlot;
      ARaster: TMRaster; const ATitle, ANote, AFoot1, AFoot2: string;
      Accent: TDEColor);
    procedure DrawEnginePanel(D: TDrawEngine; const R: TDERect);
    procedure DrawModeTable(D: TDrawEngine; const R: TDERect);
    procedure DrawMaskPanel(D: TDrawEngine; const R: TDERect);
    procedure DrawAlphaRamp(D: TDrawEngine; const R: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_285_ImageBlendLabForm = class(TForm)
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
    FScene: TBlendScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _285_ImageBlendLabForm: T_285_ImageBlendLabForm;

implementation

{$R *.fmx}

{ ---------------------------- the arithmetic ------------------------------ }

{ "ok" or "bad" for the readings: a log line should not print True. }
function OkStr(const B: Boolean): string;
begin
  if B then
      Result := 'ok'
  else
      Result := 'bad';
end;

{ Channel K of a packed colour: 0 red, 1 green, 2 blue.  Kept in one place so
  the compositor, the table and the checks all agree about channel order. }
function ChanOf(const C: TRColor; const K: Integer): Integer;
begin
  case K of
    0: Result := (C shr 16) and $FF;
    1: Result := (C shr 8) and $FF;
  else
    Result := C and $FF;
  end;
end;

{ One channel of one blend mode, in integers, 0 .. 255 in and out.  The normal
  mode returns B because the alpha lerp is what fades it in; the other three
  are the whole mode.  Division rounds rather than truncates, which is what
  keeps two-tone tests exact at both ends of the range:
    multiply with 255 must give back A, screen with 0 must give back A. }
function BlendByte(const A, B: Integer; const AMode: TBlendMode): Integer;
begin
  case AMode of
    bmNormal: Result := B;
    bmScreen: Result := 255 - ((255 - A) * (255 - B) + 127) div 255;
    bmMultiply: Result := (A * B + 127) div 255;
    bmDifference: Result := Abs(A - B);
  else
    Result := B;
  end;
end;

{ The same mode written in floating point, on purpose.  The compositor is
  integer arithmetic with its own rounding, and this is the algebra the table
  on the page compares it against: one off-by-one in the integer version shows
  up here as a number instead of as a slightly wrong picture. }
function AnalyticByte(const A, B: Integer; const AMode: TBlendMode): Double;
begin
  case AMode of
    bmScreen: Result := 255 - (255 - A) * (255 - B) / 255;
    bmMultiply: Result := A * B / 255;
    bmDifference: Result := Abs(A - B);
  else
    Result := B;
  end;
end;

{ Blend A toward B by W/256.  W is kept in 1/256 units so the endpoints are
  exact and not almost exact: W = 0 returns A, W = 256 returns B, and no
  rounding can leak a level into a fully transparent or fully opaque step. }
function LerpW(const A, B, W: Integer): Integer;
begin
  if W <= 0 then
      Result := A
  else if W >= 256 then
      Result := B
  else
      Result := (A * (256 - W) + B * W + 128) shr 8;
end;

{ Rec.601 luma, integer, 0 .. 255.  The mask is built from this and nothing
  else, so a grey version of A and the mask of A are the same picture with
  different weights. }
function LumaOf(const C: TRColor): Integer;
begin
  Result := (ChanOf(C, 0) * 77 + ChanOf(C, 1) * 150 + ChanOf(C, 2) * 29) shr 8;
end;

{ Mask weight for one luma level, in 1/256 units.  Smoothstep rather than a
  clamp: a linear ramp shows its kink on a wide gradient, a smoothstep does
  not, and the price is three multiplications per pixel. }
function MaskWeightOf(const Luma: Integer): Integer;
var
  T: Single;
begin
  if Luma <= MASK_LO then
      Exit(0);
  if Luma >= MASK_HI then
      Exit(256);
  T := (Luma - MASK_LO) / (MASK_HI - MASK_LO);
  T := T * T * (3 - 2 * T);
  Result := Round(T * 256);
end;

{ A percentage from the deck translated into 1/256 units. }
function WeightOf(const APercent: Single): Integer;
begin
  if APercent <= 0 then
      Exit(0);
  if APercent >= 100 then
      Exit(256);
  Result := Round(APercent * 2.56);
end;

{ One pixel of the composite: mix three channels by the mode, then weight the
  result against the base by W/256.  Outside the class because the self check
  recomputes the same expression on sample values, and the only difference
  between the picture and the log is then the weight that went in. }
function CompositePixel(const CA, CB: TRColor; const AMode: TBlendMode;
  const W: Integer): TRColor;
var
  ARv, AGv, ABv, BRv, BGv, BBv: Integer;
begin
  ARv := ChanOf(CA, 0);
  AGv := ChanOf(CA, 1);
  ABv := ChanOf(CA, 2);
  BRv := ChanOf(CB, 0);
  BGv := ChanOf(CB, 1);
  BBv := ChanOf(CB, 2);
  Result := RColor(
    ClampByte(LerpW(ARv, BlendByte(ARv, BRv, AMode), W)),
    ClampByte(LerpW(AGv, BlendByte(AGv, BGv, AMode), W)),
    ClampByte(LerpW(ABv, BlendByte(ABv, BBv, AMode), W)),
    255);
end;

function ModeNameOf(const AMode: TBlendMode): string;
begin
  case AMode of
    bmScreen: Result := 'SCREEN';
    bmMultiply: Result := 'MULTIPLY';
    bmDifference: Result := 'DIFFERENCE';
  else
    Result := 'NORMAL';
  end;
end;

function ModeFormulaOf(const AMode: TBlendMode): string;
begin
  case AMode of
    bmScreen: Result := '255 - (255-a)(255-b)/255';
    bmMultiply: Result := 'a * b / 255';
    bmDifference: Result := '|a - b|';
  else
    Result := 'lerp(a, b, t)';
  end;
end;

{ Snaps a destination rectangle to whole device pixels.  The composite is drawn
  1:1 at 1600 x 900, and a fractional offset would resample every one of those
  pixels into a slightly different shade - the classic reason a composited
  layer looks soft next to its own source. }
function PixelRect(const R: TDERect): TDERect;
begin
  Result := RectV2(Round(R[0, 0]), Round(R[0, 1]), Round(R[1, 0]), Round(R[1, 1]));
end;

{ ------------------------------- the scene -------------------------------- }

constructor TBlendScene.Create;
begin
  Meta.FileBase := '_285_ImageBlendLab';
  Meta.Title := 'IMAGE BLEND LAB';
  Meta.Subtitle := 'one engine alpha, four compositor modes, one mask';
  Meta.Description := 'two pictures mixed by the engine and by hand';
  inherited Create(Meta);

  { Defaults: SCREEN and a full mask, because that is the pair that visibly
    cannot be produced by an alpha blend.  NORMAL is one slider step away and
    is the case where the compositor and the engine must agree. }
  SetLiveParamSpec(0, 'BLEND MODE', 1, 4, 2, ' of 4');
  SetLiveParamSpec(1, 'ENGINE ALPHA', 0, 100, 55, ' %');
  SetLiveParamSpec(2, 'MASK LEVEL', 0, 100, 100, ' %');
  PhaseCount := 1;

  FMode := bmScreen;
  FA := TMRaster.Create;
  FB := TMRaster.Create;
  FMask := TMRaster.Create;
  FOut := TMRaster.Create;
  FRampA := TMRaster.Create;
  FRampB := TMRaster.Create;
  FSlotA := TRasterSlot.Create;
  FSlotB := TRasterSlot.Create;
  FSlotMask := TRasterSlot.Create;
  FSlotOut := TRasterSlot.Create;
  FSlotRampA := TRasterSlot.Create;
  FSlotRampB := TRasterSlot.Create;
end;

destructor TBlendScene.Destroy;
begin
  FSlotRampB.Free;
  FSlotRampA.Free;
  FSlotOut.Free;
  FSlotMask.Free;
  FSlotB.Free;
  FSlotA.Free;
  FRampB.Free;
  FRampA.Free;
  FOut.Free;
  FMask.Free;
  FB.Free;
  FA.Free;
  inherited;
end;

function TBlendScene.PhotoFileName: string;
begin
  Result := ExtractFilePath(ParamStr(0)) + Meta.FileBase + '_photo.png';
end;

function TBlendScene.OverlayFileName: string;
begin
  Result := ExtractFilePath(ParamStr(0)) + Meta.FileBase + '_overlay.png';
end;

function TBlendScene.MaskFileName: string;
begin
  Result := ExtractFilePath(ParamStr(0)) + Meta.FileBase + '_mask.png';
end;

function TBlendScene.BlendFileName: string;
begin
  Result := ExtractFilePath(ParamStr(0)) + Meta.FileBase + '_blend.png';
end;

{ Both pictures are assets: a file beside the exe wins, the built-in generator
  is the fallback, and a generated picture is written out so the folder is self
  describing and a user can repaint either layer by hand.  A file of the wrong
  size is rebuilt rather than resampled: the page promises 1:1 and a resample
  would quietly break that promise. }
procedure TBlendScene.LoadOrBuildSources;
var
  F: string;
  Clock: TStopwatch;
begin
  if FBuilt then
      Exit;
  Clock := TStopwatch.StartNew;

  F := PhotoFileName;
  FFromFileA := False;
  if FileExists(F) then
    begin
      try
        FA.LoadFromFile(F);
        FFromFileA := (FA.Width = BLEND_W) and (FA.Height = BLEND_H);
      except
        FFromFileA := False;
      end;
    end;
  FSavedA := False;
  if not FFromFileA then
    begin
      BuildPhotoRaster(FA, BLEND_W, BLEND_H);
      try
        FA.SaveToFile(F);
        FSavedA := True;
      except
        { A read-only folder must not stop the page from drawing. }
        FSavedA := False;
      end;
    end;
  FA.ReadyBits;

  F := OverlayFileName;
  FFromFileB := False;
  if FileExists(F) then
    begin
      try
        FB.LoadFromFile(F);
        FFromFileB := (FB.Width = BLEND_W) and (FB.Height = BLEND_H);
      except
        FFromFileB := False;
      end;
    end;
  FSavedB := False;
  if not FFromFileB then
    begin
      BuildOverlay;
      try
        FB.SaveToFile(F);
        FSavedB := True;
      except
        FSavedB := False;
      end;
    end;
  FB.ReadyBits;

  FSlotA.Invalidate;
  FSlotB.Invalidate;
  BuildMask;
  BuildRampPair;
  FBuildMs := Clock.Elapsed.TotalMilliseconds;
  FBuilt := True;
end;

{ Two flat 16 x 16 colours for the alpha ramp.  Both are files free: they are
  two channels values each, and the point of the swatch strip is the alpha
  between them, not the content. }
procedure TBlendScene.BuildRampPair;

  procedure FillFlat(Ras: TMRaster; const R, G, B: Byte);
  var
    X, Y: Integer;
    P: PRColor;
  begin
    if (Ras.Width <> 16) or (Ras.Height <> 16) then
        Ras.SetSize(16, 16);
    Ras.ReadyBits;
    for Y := 0 to 15 do
      begin
        P := Ras.PixelPtr[0, Y];
        for X := 0 to 15 do
            P[X] := RColor(R, G, B, 255);
      end;
  end;

begin
  FillFlat(FRampA, 36, 74, 140);
  FillFlat(FRampB, 236, 168, 64);
  FSlotRampA.Invalidate;
  FSlotRampB.Invalidate;
end;

{ The overlay is built to be a hard counterpart to the photograph: it has a
  full ramp, three saturated lobes, one hard black bar and one hard white ring.
  Each blend mode needs something to be visibly wrong about, so the bar goes
  black under MULTIPLY, the ring disappears under DIFFERENCE only where the
  photograph is not also white, and SCREEN lifts the dark corners. }
procedure TBlendScene.BuildOverlay;
const
  LOBES = 3;
  LOBE_COL: array [0 .. LOBES - 1, 0 .. 2] of Integer =
    ((16, 186, 246), (250, 62, 188), (252, 188, 62));
  LOBE_POS: array [0 .. LOBES - 1, 0 .. 1] of Single =
    ((0.28, 0.32), (0.72, 0.68), (0.18, 0.80));
var
  X, Y, R, G, B, Base, K2: Integer;
  P: PRColor;
  DX, DY, D, K: Single;
  CXR, CYR, BarX0, BarX1, BarY0, BarY1, ChkX0, ChkY0, ChkCell: Integer;
  RR: Single;
  RingCX, RingCY, RingR2: Single;
  DR: Single;
begin
  if (FB.Width <> BLEND_W) or (FB.Height <> BLEND_H) then
      FB.SetSize(BLEND_W, BLEND_H);
  FB.ReadyBits;

  BarX0 := Round(BLEND_W * 0.600);
  BarX1 := Round(BLEND_W * 0.760);
  BarY0 := Round(BLEND_H * 0.080);
  BarY1 := Round(BLEND_H * 0.400);
  ChkX0 := Round(BLEND_W * 0.600);
  ChkY0 := Round(BLEND_H * 0.560);
  ChkCell := Max(2, Round(BLEND_H / 30));
  RingCX := BLEND_W * 0.50;
  RingCY := BLEND_H * 0.52;
  RingR2 := BLEND_H * 0.30;

  for Y := 0 to BLEND_H - 1 do
    begin
      P := FB.PixelPtr[0, Y];
      for X := 0 to BLEND_W - 1 do
        begin
          { The base is a diagonal ramp, dark at the top left and bright at the
            bottom right: multiply needs darks, screen needs lights. }
          Base := Round(255 * (0.68 * X / Max(1, BLEND_W - 1) +
            0.32 * Y / Max(1, BLEND_H - 1)));
          R := Base;
          G := Base;
          B := Base;

          { Three soft colour lobes, added so a saturated area exists where the
            photograph is a muted landscape. }
          for K2 := 0 to LOBES - 1 do
            begin
              CXR := Round(BLEND_W * LOBE_POS[K2, 0]);
              CYR := Round(BLEND_H * LOBE_POS[K2, 1]);
              RR := BLEND_H * 0.46;
              DX := (X - CXR) / RR;
              DY := (Y - CYR) / RR;
              D := Sqrt(DX * DX + DY * DY);
              if D < 1 then
                begin
                  K := (1 - D);
                  K := K * K;
                  R := R + Round(LOBE_COL[K2, 0] * K * 0.55);
                  G := G + Round(LOBE_COL[K2, 1] * K * 0.55);
                  B := B + Round(LOBE_COL[K2, 2] * K * 0.55);
                end;
            end;

          { The hard white ring: D I F F E R E N C E is the only mode that shows
            a three pixel structure with no contrast of its own. }
          DR := Sqrt(Sqr(X - RingCX) + Sqr(Y - RingCY));
          if Abs(DR - RingR2) <= 1.5 then
            begin
              R := 236;
              G := 236;
              B := 236;
            end;

          { The hard black bar: multiply turns it into a hole. }
          if (X >= BarX0) and (X <= BarX1) and (Y >= BarY0) and (Y <= BarY1) then
            begin
              R := 6;
              G := 6;
              B := 10;
            end;

          { A mid grey checker, the one area where every mode should land on a
            predictable value. }
          if (X >= ChkX0) and (Y >= ChkY0) and
            (((X - ChkX0) div ChkCell + (Y - ChkY0) div ChkCell) and 1 = 1) then
            begin
              R := 168;
              G := 168;
              B := 176;
            end;

          P[X] := RColor(ClampByte(R), ClampByte(G), ClampByte(B), 255);
        end;
    end;
end;

{ The mask is the luminance of the base, smoothstepped, stored as a grey
  picture so the page can show it.  Mean weight is kept for the log: it is the
  single number that says "how much of the layer this mask lets through". }
procedure TBlendScene.BuildMask;
var
  X, Y, W: Integer;
  PA, PM: PRColor;
  Sum: Double;
begin
  if (FMask.Width <> BLEND_W) or (FMask.Height <> BLEND_H) then
      FMask.SetSize(BLEND_W, BLEND_H);
  FMask.ReadyBits;
  Sum := 0;
  for Y := 0 to BLEND_H - 1 do
    begin
      PA := FA.PixelPtr[0, Y];
      PM := FMask.PixelPtr[0, Y];
      for X := 0 to BLEND_W - 1 do
        begin
          W := MaskWeightOf(LumaOf(PA[X]));
          PM[X] := RColor(ClampByte(W), ClampByte(W), ClampByte(W), 255);
          Sum := Sum + W / 256;
        end;
    end;
  FMaskMean := Sum / (BLEND_W * BLEND_H);
  FSlotMask.Invalidate;
end;

{ The compositor.  ALevel is passed in rather than read from the deck so the
  self check can ask the same code for a level 0 composite and compare it with
  the base picture pixel for pixel. }
procedure TBlendScene.CompositeInto(Dst: TMRaster; const ALevel: Single);
var
  X, Y, LW, MG, W: Integer;
  PA, PB, PM, PD: PRColor;
  Clock: TStopwatch;
begin
  if (Dst.Width <> BLEND_W) or (Dst.Height <> BLEND_H) then
      Dst.SetSize(BLEND_W, BLEND_H);
  Dst.ReadyBits;
  LW := WeightOf(ALevel);
  Clock := TStopwatch.StartNew;
  for Y := 0 to BLEND_H - 1 do
    begin
      PA := FA.PixelPtr[0, Y];
      PB := FB.PixelPtr[0, Y];
      { The weights come from the mask picture, not from a second evaluation of
        the mask function: the picture the panel shows and the weights the
        composite uses are then the same bytes, by construction. }
      PM := FMask.PixelPtr[0, Y];
      PD := Dst.PixelPtr[0, Y];
      for X := 0 to BLEND_W - 1 do
        begin
          MG := ChanOf(PM[X], 0);
          W := (MG * LW + 128) shr 8;
          if W > 256 then
              W := 256;
          PD[X] := CompositePixel(PA[X], PB[X], FMode, W);
        end;
    end;
  FCompMs := Clock.Elapsed.TotalMilliseconds;
end;

procedure TBlendScene.RefreshComposite;
var
  Key: string;
begin
  Key := Format('%d/%d', [Ord(FMode), Round(FLastMask)]);
  if FComposited and (Key = FCompKey) then
      Exit;
  CompositeInto(FOut, FLastMask);
  FCompKey := Key;
  FComposited := True;
  FSlotOut.Invalidate;
end;

{ Mean levels and the worst integer-versus-float disagreement for one mode,
  sampled on a grid rather than on every pixel: the numbers have to be stable
  enough to print, and 24 x 15 samples already cross every structure the
  overlay has. }
procedure TBlendScene.ModeRow(const AMode: TBlendMode; out MeanA, MeanB,
  MeanOut: Double; out MaxDelta: Integer);
var
  X, Y, K, AV, BV, Got: Integer;
  CA, CB: TRColor;
  SA, SB, SO: Double;
  N: Integer;
  D: Double;
begin
  SA := 0;
  SB := 0;
  SO := 0;
  N := 0;
  MaxDelta := 0;
  Y := 0;
  while Y < BLEND_H do
    begin
      X := 0;
      while X < BLEND_W do
        begin
          CA := FA.Pixel[X, Y];
          CB := FB.Pixel[X, Y];
          for K := 0 to 2 do
            begin
              AV := ChanOf(CA, K);
              BV := ChanOf(CB, K);
              Got := BlendByte(AV, BV, AMode);
              D := Abs(Got - AnalyticByte(AV, BV, AMode));
              if D > MaxDelta then
                  MaxDelta := Round(D);
              SA := SA + AV;
              SB := SB + BV;
              SO := SO + Got;
              Inc(N);
            end;
          Inc(X, 12);
        end;
      Inc(Y, 12);
    end;
  if N = 0 then
      N := 1;
  MeanA := SA / N;
  MeanB := SB / N;
  MeanOut := SO / N;
end;

{ -------------------------------- the panels ------------------------------ }

function TBlendScene.PictureRectFor(const R: TDERect; const AW, AH: Integer): TDERect;
var
  BW, BH, S, DW, DH, X0, Y0: Single;
begin
  Result := R;
  BW := R[1, 0] - R[0, 0];
  BH := R[1, 1] - R[0, 1];
  if (AW <= 0) or (AH <= 0) or (BW <= 0) or (BH <= 0) then
      Exit;
  { Never upscale: the picture is 1:1 whenever the cell has room for it, and
    only a narrow live window makes it shrink. }
  S := Min(Min(1, BW / AW), BH / AH);
  DW := AW * S;
  DH := AH * S;
  X0 := R[0, 0] + (BW - DW) * 0.5;
  Y0 := R[0, 1] + (BH - DH) * 0.5;
  Result := PixelRect(RectV2(X0, Y0, X0 + DW, Y0 + DH));
end;

procedure TBlendScene.DrawStillPanel(D: TDrawEngine; const R: TDERect;
  ASlot: TRasterSlot; ARaster: TMRaster; const ATitle, ANote, AFoot1,
  AFoot2: string; Accent: TDEColor);
var
  Bmp: TBitmap;
  Box, Pic: TDERect;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), Accent);
  D.DrawText(ATitle, 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText(ANote, 10, RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12,
    R[0, 1] + 46), MutedColor, False);

  Box := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);
  Bmp := ASlot.BitmapOf(ARaster);
  if (Bmp <> nil) and (ARaster.Width > 0) then
    begin
      Pic := PictureRectFor(Box, ARaster.Width, ARaster.Height);
      { The dark plate sits under the picture only.  Filling the whole cell
        would read as a letterbox the picture engine added, and no engine added
        one: the picture is 1:1 and the cell simply has room around it. }
      D.FillBox(RectV2(Pic[0, 0] - 2, Pic[0, 1] - 2, Pic[1, 0] + 2, Pic[1, 1] + 2),
        C(0.010, 0.014, 0.020, 1));
      D.DrawPicture(Bmp, RectV2(0, 0, ARaster.Width, ARaster.Height), Pic, 1.0);
      D.DrawBox(Pic, C(0.30, 0.42, 0.54, 0.8), 1);
    end
  else
      D.FillBox(Box, C(0.010, 0.014, 0.020, 1));

  D.DrawText(AFoot1, 10, RectV2(R[0, 0] + 18, R[1, 1] - 40, R[1, 0] - 18,
    R[1, 1] - 24), MutedColor, False);
  D.DrawText(AFoot2, 10, RectV2(R[0, 0] + 18, R[1, 1] - 24, R[1, 0] - 18,
    R[1, 1] - 6), Accent, False);
end;

{ The engine panel is two DrawPicture calls into one destination rectangle.
  That is the entire blending vocabulary of the API: one constant alpha over
  the whole layer, no mode, no mask. }
procedure TBlendScene.DrawEnginePanel(D: TDrawEngine; const R: TDERect);
var
  BmpA, BmpB: TBitmap;
  Box, Pic: TDERect;
  Alpha01: Single;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), AmberColor);
  D.DrawText('ENGINE ALPHA', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('two DrawPicture calls, one alpha', 10,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  Box := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);

  BmpA := FSlotA.BitmapOf(FA);
  BmpB := FSlotB.BitmapOf(FB);
  if (BmpA <> nil) and (BmpB <> nil) then
    begin
      Pic := PictureRectFor(Box, FA.Width, FA.Height);
      D.FillBox(RectV2(Pic[0, 0] - 2, Pic[0, 1] - 2, Pic[1, 0] + 2, Pic[1, 1] + 2),
        C(0.010, 0.014, 0.020, 1));
      D.DrawPicture(BmpA, RectV2(0, 0, FA.Width, FA.Height), Pic, 1.0);
      Alpha01 := FLastAlpha / 100;
      D.DrawPicture(BmpB, RectV2(0, 0, FB.Width, FB.Height), Pic, Alpha01);
      D.DrawBox(Pic, C(0.30, 0.42, 0.54, 0.8), 1);
    end;

  D.DrawText(Format('alpha = %d %%  /  the whole layer moves together', [Round(FLastAlpha)]),
    10, RectV2(R[0, 0] + 18, R[1, 1] - 40, R[1, 0] - 18, R[1, 1] - 24), MutedColor, False);
  D.DrawText('DrawPicture(A, 1.0); DrawPicture(B, alpha)', 10,
    RectV2(R[0, 0] + 18, R[1, 1] - 24, R[1, 0] - 18, R[1, 1] - 6), AmberColor, False);
end;

procedure TBlendScene.DrawModeTable(D: TDrawEngine; const R: TDERect);
const
  COL: array [0 .. 5] of Single = (16, 132, 372, 448, 524, 600);
  WID: array [0 .. 5] of Single = (112, 236, 72, 72, 72, 104);
var
  I, MD, MaxAll: Integer;
  Y, RowY, Step: Single;
  MA, MB, MO: Double;
  AModes: array [0 .. 3] of TBlendMode;
  RowInk, DeltaInk: TDEColor;
  S: string;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), GreenColor);
  D.DrawText('MODE TABLE', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('integer compositor checked against the same algebra in floating point',
    10, RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  AModes[0] := bmNormal;
  AModes[1] := bmScreen;
  AModes[2] := bmMultiply;
  AModes[3] := bmDifference;

  { The four rows share whatever height the cell has: 24 px in the 1600 x 900
    page, less in a narrow live window where the bottom row is taller but the
    panel is the same.  The closing summary gets its own 26 px either way. }
  Step := (R[1, 1] - R[0, 1] - 88) / 4;
  if Step > 24 then
      Step := 24;
  if Step < 14 then
      Step := 14;

  Y := R[0, 1] + 46;
  D.DrawText('MODE', 9, RectV2(R[0, 0] + COL[0], Y, R[0, 0] + COL[0] + WID[0], Y + 14),
    MutedColor, False);
  D.DrawText('FORMULA', 9, RectV2(R[0, 0] + COL[1], Y, R[0, 0] + COL[1] + WID[1], Y + 14),
    MutedColor, False);
  D.DrawText('A', 9, RectV2(R[0, 0] + COL[2], Y, R[0, 0] + COL[2] + WID[2], Y + 14),
    MutedColor, False);
  D.DrawText('B', 9, RectV2(R[0, 0] + COL[3], Y, R[0, 0] + COL[3] + WID[3], Y + 14),
    MutedColor, False);
  D.DrawText('OUT', 9, RectV2(R[0, 0] + COL[4], Y, R[0, 0] + COL[4] + WID[4], Y + 14),
    MutedColor, False);
  D.DrawText('DELTA', 9, RectV2(R[0, 0] + COL[5], Y, R[0, 0] + COL[5] + WID[5], Y + 14),
    MutedColor, False);

  MaxAll := 0;
  for I := 0 to 3 do
    begin
      ModeRow(AModes[I], MA, MB, MO, MD);
      if MD > MaxAll then
          MaxAll := MD;
      RowY := R[0, 1] + 62 + I * Step;
      { IfThen has no colour overload in the shared unit, so the row ink is
        chosen here rather than guessed at by the compiler. }
      if AModes[I] = FMode then
          RowInk := AmberColor
      else
          RowInk := InkColor;
      if MD = 0 then
          DeltaInk := GreenColor
      else
          DeltaInk := AmberColor;
      if AModes[I] = FMode then
          D.FillBox(RectV2(R[0, 0] + 8, RowY - 3, R[1, 0] - 8, RowY + Step - 6),
            C(0.10, 0.20, 0.26, 0.55));
      D.DrawText(ModeNameOf(AModes[I]), 10,
        RectV2(R[0, 0] + COL[0], RowY, R[0, 0] + COL[0] + WID[0], RowY + 16),
        RowInk, False);
      D.DrawText(ModeFormulaOf(AModes[I]), 9,
        RectV2(R[0, 0] + COL[1], RowY + 1, R[0, 0] + COL[1] + WID[1], RowY + 17),
        MutedColor, False);
      D.DrawText(Format('%.1f', [MA]), 9,
        RectV2(R[0, 0] + COL[2], RowY + 1, R[0, 0] + COL[2] + WID[2], RowY + 17),
        MutedColor, False);
      D.DrawText(Format('%.1f', [MB]), 9,
        RectV2(R[0, 0] + COL[3], RowY + 1, R[0, 0] + COL[3] + WID[3], RowY + 17),
        MutedColor, False);
      D.DrawText(Format('%.1f', [MO]), 9,
        RectV2(R[0, 0] + COL[4], RowY + 1, R[0, 0] + COL[4] + WID[4], RowY + 17),
        InkColor, False);
      D.DrawText(Format('%d', [MD]), 9,
        RectV2(R[0, 0] + COL[5], RowY + 1, R[0, 0] + COL[5] + WID[5], RowY + 17),
        DeltaInk, False);
    end;

  S := Format('max |integer - float| = %d level(s) over all four modes', [MaxAll]);
  D.DrawText(S, 9, RectV2(R[0, 0] + 16, R[1, 1] - 22, R[1, 0] - 16, R[1, 1] - 6),
    MutedColor, False);
end;

procedure TBlendScene.DrawMaskPanel(D: TDrawEngine; const R: TDERect);
var
  Bmp: TBitmap;
  Box, Pic: TDERect;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), VioletColor);
  D.DrawText('LUMA MASK', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('smoothstep 40 .. 200 of the base luma', 10,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  Box := RectV2(R[0, 0] + 14, R[0, 1] + 50, R[1, 0] - 14, R[1, 1] - 30);
  Bmp := FSlotMask.BitmapOf(FMask);
  if (Bmp <> nil) and (FMask.Width > 0) then
    begin
      Pic := PictureRectFor(Box, FMask.Width, FMask.Height);
      D.FillBox(RectV2(Pic[0, 0] - 2, Pic[0, 1] - 2, Pic[1, 0] + 2, Pic[1, 1] + 2),
        C(0.010, 0.014, 0.020, 1));
      D.DrawPicture(Bmp, RectV2(0, 0, FMask.Width, FMask.Height), Pic, 1.0);
      D.DrawBox(Pic, C(0.30, 0.42, 0.54, 0.8), 1);
    end
  else
      D.FillBox(Box, C(0.010, 0.014, 0.020, 1));

  D.DrawText(Format('mean m = %.2f   /   level %d %%', [FMaskMean, Round(FLastMask)]),
    9, RectV2(R[0, 0] + 14, R[1, 1] - 24, R[1, 0] - 14, R[1, 1] - 8), MutedColor, False);
end;

{ Nine swatches of the same pair: the engine alpha stepped from 0 to 100.
  A cross fade is linear in the API, so the nine steps should read as an even
  ramp - and if they do not, the alpha is not a lerp and that is a library bug
  worth knowing about before it reaches a UI. }
procedure TBlendScene.DrawAlphaRamp(D: TDrawEngine; const R: TDERect);
var
  BmpA, BmpB: TBitmap;
  X0, Y0, SW, SH, Gap, Alpha01: Single;
  I, Idx: Integer;
  Dest: TDERect;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), AccentColor);
  D.DrawText('ALPHA RAMP', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('nine steps of alpha over one flat pair', 10,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  { A photograph squeezed into a 30 px swatch is noise, not a ramp.  A flat
    blue and a flat amber make the nine engine alphas read as one bar, which is
    exactly the claim: alpha is a linear cross fade and nothing else. }
  BmpA := FSlotRampA.BitmapOf(FRampA);
  BmpB := FSlotRampB.BitmapOf(FRampB);
  if (BmpA = nil) or (BmpB = nil) then
      Exit;

  Gap := 6;
  X0 := R[0, 0] + 16;
  Y0 := R[0, 1] + 54;
  SW := ((R[1, 0] - R[0, 0]) - 32 - (RAMP_STEPS - 1) * Gap) / RAMP_STEPS;
  SH := 44;
  for I := 0 to RAMP_STEPS - 1 do
    begin
      Dest := PixelRect(RectV2(X0 + I * (SW + Gap), Y0, X0 + I * (SW + Gap) + SW, Y0 + SH));
      D.DrawPicture(BmpA, RectV2(0, 0, FRampA.Width, FRampA.Height), Dest, 1.0);
      Alpha01 := I / (RAMP_STEPS - 1);
      D.DrawPicture(BmpB, RectV2(0, 0, FRampB.Width, FRampB.Height), Dest, Alpha01);
      D.DrawBox(Dest, C(0.24, 0.34, 0.46, 0.9), 1);
      D.DrawText(Format('%d', [Round(Alpha01 * 100)]), 9,
        RectV2(Dest[0, 0] - 2, Y0 + SH + 2, Dest[1, 0] + 2, Y0 + SH + 16), MutedColor, True);
    end;

  Idx := Round(FLastAlpha / 100 * (RAMP_STEPS - 1));
  D.DrawBox(RectV2(X0 + Idx * (SW + Gap) - 2, Y0 - 2,
    X0 + Idx * (SW + Gap) + SW + 2, Y0 + SH + 2), AmberColor, 2);
  D.DrawText(Format('live %d %%', [Round(FLastAlpha)]), 9,
    RectV2(R[0, 0] + 16, R[1, 1] - 24, R[1, 0] - 16, R[1, 1] - 8), AmberColor, False);
end;

{ --------------------------------- one frame ------------------------------ }

procedure TBlendScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R, RowA, RowB, Cell, RTable, RMask, RRamp: TDERect;
  CellW: Single;
  Clock: TStopwatch;
  P: Single;
  SrcA, SrcB, NoteOut, FootOut: string;
begin
  LoadOrBuildSources;

  FLastMode := EnsureRange(Ctx.LiveParam[0], 1, 4);
  FMode := TBlendMode(Round(FLastMode) - 1);
  FLastAlpha := EnsureRange(Ctx.LiveParam[1], 0, 100);
  FLastMask := EnsureRange(Ctx.LiveParam[2], 0, 100);

  { The engine alpha is the only free quantity: a triangle sweep shows the
    whole cross fade without the user touching the deck, and the still page
    stays reproducible because Time only moves while ANIMATE is on. }
  if Ctx.LiveActive and (Ctx.Time > 0) then
    begin
      P := Ctx.Time * 0.20;
      P := P - Floor(P);
      if P > 0.5 then
          P := 1 - P;
      FLastAlpha := P * 200;
    end;

  RefreshComposite;

  DrawHeader(D, Ctx, '_285  BLEND', 'IMAGE BLEND LAB',
    'two pictures: one alpha blend from the engine, four modes composed by hand',
    'Z.DRAWENGINE  /  TWO SOURCE PICTURES', 'ALPHA + COMPOSITE');

  R := ContentRect(Ctx);
  CellW := (R[1, 0] - R[0, 0] - GUTTER * (CELLS - 1)) / CELLS;

  RowA := RectV2(R[0, 0], R[0, 1], R[1, 0],
    R[0, 1] + Min(Round((R[1, 1] - R[0, 1]) * 0.74),
    Round(TITLE_H + CellW - CELL_INSET + CAPTION_H + 10)));
  RowB := RectV2(R[0, 0], RowA[1, 1] + ROW_GUTTER, R[1, 0], R[1, 1]);

  { Provenance is part of the caption: a picture that came from a file and a
    picture that was generated look the same on screen, and a user deleting an
    asset has to be able to tell which one the page just rebuilt. }
  if FFromFileA then
      SrcA := 'file ' + ExtractFileName(PhotoFileName)
  else
      SrcA := 'generated + saved';
  if FFromFileB then
      SrcB := 'file ' + ExtractFileName(OverlayFileName)
  else
      SrcB := 'generated + saved';
  NoteOut := Format('%d x %d  /  %s', [BLEND_W, BLEND_H, SrcA]);
  FootOut := Format('%s  /  mask %d %%', [ModeNameOf(FMode), Round(FLastMask)]);

  { The engine books picture commands and rasterises them on flush, so the
    honest cost of painting is the flush that closes the row. }
  D.Flush;
  Clock := TStopwatch.StartNew;

  Cell := ColumnRect(RowA, 0, CELLS, GUTTER);
  DrawStillPanel(D, Cell, FSlotA, FA, 'PHOTO A', 'the base picture',
    NoteOut, 'its luma drives the mask', AccentColor);

  Cell := ColumnRect(RowA, 1, CELLS, GUTTER);
  DrawStillPanel(D, Cell, FSlotB, FB, 'OVERLAY B', 'the layer on top',
    Format('%d x %d  /  %s', [BLEND_W, BLEND_H, SrcB]),
    'ramp, three lobes, one hard ring and bar', VioletColor);

  Cell := ColumnRect(RowA, 2, CELLS, GUTTER);
  DrawEnginePanel(D, Cell);

  { IntToStr rather than %d: a locale with a digit group separator turns
    51840 into "51 840" in the caption, which reads like two numbers. }
  Cell := ColumnRect(RowA, 3, CELLS, GUTTER);
  DrawStillPanel(D, Cell, FSlotOut, FOut, 'CPU COMPOSITE', FootOut,
    Format('%s px  /  %.2f ms', [IntToStr(BLEND_W * BLEND_H), FCompMs]),
    'rebuilt only when mode or mask changes', GreenColor);

  D.Flush;
  FDrawMs := Clock.Elapsed.TotalMilliseconds;

  if (RowB[1, 1] - RowB[0, 1]) >= 90 then
    begin
      RTable := RectV2(RowB[0, 0], RowB[0, 1], RowB[0, 0] + CellW * 2 + GUTTER, RowB[1, 1]);
      RMask := RectV2(RTable[1, 0] + GUTTER, RowB[0, 1], RTable[1, 0] + GUTTER + CellW, RowB[1, 1]);
      RRamp := RectV2(RMask[1, 0] + GUTTER, RowB[0, 1], RMask[1, 0] + GUTTER + CellW, RowB[1, 1]);
      DrawModeTable(D, RTable);
      DrawMaskPanel(D, RMask);
      DrawAlphaRamp(D, RRamp);
    end;

  { A one line footer: at 1280 the page is 1156 px wide and a two clause note
    runs into the timing line on the right. }
  DrawFooter(D, Ctx,
    'Engine: one alpha. Every other mode and every mask belongs to the caller.',
    Format('BUILD %.1f ms  /  COMPOSITE %.2f ms  /  PAINT %.1f ms',
    [FBuildMs, FCompMs, FDrawMs]));
end;

{ ------------------------------- the readings ----------------------------- }

function TBlendScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I, K, VA, VB, AV, BV, T, W, Got, Pairs: Integer;
  MaxDelta: Integer;
  E: Double;
  MA, MB, MO: Double;
  X, Y, Level0Max, Level100Diff: Integer;
  Tmp0, Tmp100: TMRaster;
  Prev, MW: Integer;
  Monotone: Boolean;
  CA, CB, CO: TRColor;
  D2: Double;
  Ref: Double;
  Bad: Integer;
  AModes: array [0 .. 3] of TBlendMode;
begin
  Ok := True;

  ALog.Add(Format('blnd:source a=%dx%d b=%dx%d mask=%dx%d', [
    FA.Width, FA.Height, FB.Width, FB.Height, FMask.Width, FMask.Height]));
  if FFromFileA then
      ALog.Add('blnd:photo=file')
  else if FSavedA then
      ALog.Add('blnd:photo=synth+saved')
  else
      ALog.Add('blnd:photo=synth');
  if FFromFileB then
      ALog.Add('blnd:overlay=file')
  else if FSavedB then
      ALog.Add('blnd:overlay=synth+saved')
  else
      ALog.Add('blnd:overlay=synth');

  Ok := Ok and (FA.Width = BLEND_W) and (FA.Height = BLEND_H);
  Ok := Ok and (FB.Width = BLEND_W) and (FB.Height = BLEND_H);
  Ok := Ok and (FMask.Width = BLEND_W) and (FMask.Height = BLEND_H);

  { The four modes against identities that hold for any correct
    implementation, plus the float form of the same algebra.  Sixteen levels
    per channel is 256 pairs, enough to hit the rounding boundaries at 0, 255
    and the mid values where a truncating divide drifts. }
  AModes[0] := bmNormal;
  AModes[1] := bmScreen;
  AModes[2] := bmMultiply;
  AModes[3] := bmDifference;
  Pairs := 0;
  MaxDelta := 0;
  for I := 0 to 3 do
    begin
      for VA := 0 to 15 do
        for VB := 0 to 15 do
          begin
            Inc(Pairs);
            AV := VA * 17;
            BV := VB * 17;
            Got := BlendByte(AV, BV, AModes[I]);
            E := AnalyticByte(AV, BV, AModes[I]);
            if Abs(Got - E) > MaxDelta then
                MaxDelta := Round(Abs(Got - E));
            if Abs(Got - E) > 1 then
                Ok := False;
            case AModes[I] of
              bmNormal:
                begin
                  { the mode itself is a pass through; the alpha does the fade }
                  if Got <> BV then
                      Ok := False;
                end;
              bmScreen:
                begin
                  if (BV = 0) and (Got <> AV) then
                      Ok := False;
                  if (BV = 255) and (Got <> 255) then
                      Ok := False;
                  if Got < Max(AV, BV) then
                      Ok := False;
                end;
              bmMultiply:
                begin
                  if (BV = 255) and (Got <> AV) then
                      Ok := False;
                  if (BV = 0) and (Got <> 0) then
                      Ok := False;
                  if Got > Min(AV, BV) then
                      Ok := False;
                end;
              bmDifference:
                begin
                  if Got <> Abs(AV - BV) then
                      Ok := False;
                  if Got <> BlendByte(BV, AV, bmDifference) then
                      Ok := False;
                  if (AV = BV) and (Got <> 0) then
                      Ok := False;
                end;
            end;
          end;
      ALog.Add(Format('blnd:mode name=%s pairs=256 max_delta=%d', [
        ModeNameOf(AModes[I]), MaxDelta]));
    end;
  ALog.Add(Format('blnd:modes=%s total_pairs=%d max_delta=%d', [
    OkStr(Ok), Pairs, MaxDelta]));

  { Alpha: the endpoints must be exact and the ramp monotone, or a cross fade
    is not a cross fade. }
  Monotone := True;
  for VA := 0 to 15 do
    for VB := 0 to 15 do
      begin
        AV := VA * 17;
        BV := VB * 17;
        if LerpW(AV, BV, 0) <> AV then
            Ok := False;
        if LerpW(AV, BV, 256) <> BV then
            Ok := False;
        Prev := LerpW(AV, BV, 0);
        for T := 1 to 8 do
          begin
            W := Round(T * 32);
            Got := LerpW(AV, BV, W);
            if BV >= AV then
              begin
                if Got < Prev then
                    Monotone := False;
              end
            else if Got > Prev then
                Monotone := False;
            if (Got < Min(AV, BV)) or (Got > Max(AV, BV)) then
                Monotone := False;
            Prev := Got;
          end;
      end;
  ALog.Add(Format('blnd:alpha=%s ramp=0..256 step32 endpoints=exact monotone=%s', [
    OkStr(Ok and Monotone), OkStr(Monotone)]));
  Ok := Ok and Monotone;

  { Mask: monotone in luma, exact at both ends, and the real rasters compared
    at level 0, where the output must be the base picture byte for byte. }
  Monotone := True;
  Prev := MaskWeightOf(0);
  for I := 1 to 255 do
    begin
      MW := MaskWeightOf(I);
      if MW < Prev then
          Monotone := False;
      Prev := MW;
    end;
  Ok := Ok and Monotone and (MaskWeightOf(0) = 0) and (MaskWeightOf(255) = 256);
  ALog.Add(Format('blnd:mask_curve=%s m(0)=%d m(255)=%d mean=%.3f', [
    OkStr(Monotone and (MaskWeightOf(0) = 0) and (MaskWeightOf(255) = 256)),
    MaskWeightOf(0), MaskWeightOf(255), FMaskMean]));

  Tmp0 := TMRaster.Create;
  Tmp100 := TMRaster.Create;
  try
    CompositeInto(Tmp0, 0);
    CompositeInto(Tmp100, 100);
    Level0Max := RasterMaxDiff(Tmp0, FA);
    Level100Diff := RasterMaxDiff(Tmp100, FA);
    ALog.Add(Format('blnd:mask_level0 max_diff_vs_a=%d', [Level0Max]));
    if Level0Max <> 0 then
        Ok := False;

    { At full level the output must equal lerp(a, mix, m) with m computed in
      floating point, and it must differ from the base somewhere: a mask that
      returns the base everywhere is a mask that does nothing. }
    Bad := 0;
    Y := 0;
    while Y < BLEND_H do
      begin
        X := 0;
        while X < BLEND_W do
          begin
            CA := FA.Pixel[X, Y];
            CB := FB.Pixel[X, Y];
            CO := Tmp100.Pixel[X, Y];
            for K := 0 to 2 do
              begin
                AV := ChanOf(CA, K);
                BV := ChanOf(CB, K);
                D2 := MaskWeightOf(LumaOf(CA)) / 256;
                Ref := AV + (BlendByte(AV, BV, FMode) - AV) * D2;
                if Abs(ChanOf(CO, K) - Ref) > 1 then
                    Inc(Bad);
              end;
            Inc(X, 17);
          end;
        Inc(Y, 17);
      end;
    ALog.Add(Format('blnd:mask_level100 max_diff_vs_a=%d out_of_tolerance=%d', [
      Level100Diff, Bad]));
    if (Bad <> 0) or (Level100Diff = 0) then
        Ok := False;
  finally
    Tmp100.Free;
    Tmp0.Free;
  end;

  { Size of the composite the page actually shows. }
  ALog.Add(Format('blnd:raster out=%dx%d in=%dx%d', [
    FOut.Width, FOut.Height, FA.Width, FA.Height]));
  Ok := Ok and (FOut.Width = FA.Width) and (FOut.Height = FA.Height);

  { The table numbers, so the log and the page cannot tell different stories. }
  for I := 0 to 3 do
    begin
      ModeRow(AModes[I], MA, MB, MO, MaxDelta);
      ALog.Add(Format('blnd:table mode=%s mean_a=%.1f mean_b=%.1f mean_out=%.1f delta=%d', [
        ModeNameOf(AModes[I]), MA, MB, MO, MaxDelta]));
      if MaxDelta > 1 then
          Ok := False;
    end;

  if FBuildMs > 0 then
      ALog.Add(Format('blnd:draw build_ms=%.1f composite_ms=%.2f paint_ms=%.1f', [
        FBuildMs, FCompMs, FDrawMs]))
  else
      ALog.Add('blnd:draw=not-measured');

  { Honest statement about the library: the engine blends by a constant alpha
    only.  This line is information, not a pass or fail. }
  ALog.Add('blnd:engine alpha_only=1 modes=1 mask=0 (engine blends by alpha; modes and masks are the caller''s)');

  if Ok then
      ALog.Add('blnd:state=ok')
  else
      ALog.Add('blnd:state=failed');
  Result := Ok;
end;

procedure TBlendScene.Report(const ALog: TStrings);
begin
  { A report must stand on its own: if no paint ran, build and composite with
    the default parameters so every number describes a real picture. }
  LoadOrBuildSources;
  if not FComposited then
    begin
      FMode := bmScreen;
      FLastMask := 100;
      FLastAlpha := 55;
      RefreshComposite;
    end;
  try
    FOut.SaveToFile(BlendFileName);
    FMask.SaveToFile(MaskFileName);
  except
    { A read-only folder must not fail the run. }
  end;
  CheckReadings(ALog);
end;

{ -------------------------------- the form -------------------------------- }

procedure T_285_ImageBlendLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TBlendScene.Create;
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

procedure T_285_ImageBlendLabForm.FormShow(Sender: TObject);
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

procedure T_285_ImageBlendLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FScene.Free;
end;

procedure T_285_ImageBlendLabForm.pbScenePaint(Sender: TObject;
  Canvas: TCanvas);
begin
  FHost.PaintLive;
end;

procedure T_285_ImageBlendLabForm.Timer1Timer(Sender: TObject);
begin
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_285_ImageBlendLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_285_ImageBlendLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_285_ImageBlendLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_285_ImageBlendLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_285_ImageBlendLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_285_ImageBlendLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_285_ImageBlendLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_285_ImageBlendLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

function T_285_ImageBlendLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 1;
end;

end.
