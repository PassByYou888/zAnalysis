unit _285_ImageBlendLabScene;
{ IMAGE BLEND LAB.

  Ported from S:\Render_Demo\_285_ImageBlendLab (Delphi 13 / FMX).

  Two 288 x 180 pictures and three questions the page answers side by side:

    PHOTO A / OVERLAY B   the two source layers, drawn as they are
    ENGINE ALPHA          the whole blend vocabulary of the engine: two
                          DrawPicture calls, one constant alpha, no mode
    CPU COMPOSITE         the same two layers mixed by a hand written compositor
                          that offers four modes and a per pixel mask

  Below them: a table that checks the integer compositor against the same
  algebra in floating point for every mode, the luma mask itself (smoothstep
  40 .. 200 of the base), and a nine step alpha ramp that shows a cross fade is
  linear in the API and nothing else.

  Differences from the Delphi source, all forced by this port:
    * DrawPicture takes a TMRaster, so the TRasterSlot bridge is gone;
    * the page rectangle comes from Ctx instead of the fixed 1600 ContentRect;
    * the mode table columns are fractions of the panel, because the live window
      gives the panel 548 px and the fixed 604 px column table of the original
      would have run off the right edge;
    * captions are 10 pt and shortened to fit a 264 px panel. }

{$MODE DELPHI}{$H+}
{ The compositor walks rows through typed colour pointers; FPC needs pointer
  arithmetic switched on for P[index] on a typed pointer. }
{$POINTERMATH ON}

interface

uses
  SysUtils,
  Classes,
  Math,
  Z.Core,
  Z.Geometry2D,
  Z.MemoryRaster,
  Z.DrawEngine,
  RenderDemo.Scene,
  RenderDemo.Kit;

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
    base is dark and the layer is not applied at all; above 200 it is applied in
    full; in between it fades, which is the only part that looks like a mask and
    not like a hard cut. }
  MASK_LO = 40;
  MASK_HI = 200;

type
  { The four modes the CPU compositor offers.  The order is the order of the
    slider, of the table rows and of the enum, so the page cannot disagree with
    itself about which mode is which. }
  TBlendMode = (bmNormal, bmScreen, bmMultiply, bmDifference);

  TBlendScene = class(TDemoScene)
  private
    FA: TMRaster;                 { the photograph, the base layer }
    FB: TMRaster;                 { the overlay, the top layer }
    FMask: TMRaster;              { mask weights as a grey picture }
    FOut: TMRaster;               { the composite the page shows }
    FRampA: TMRaster;             { flat colours for the alpha ramp swatches }
    FRampB: TMRaster;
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
    function PictureRectFor(const R: TDERect; const AW, AH: Integer): TDERect;
    procedure DrawStillPanel(D: TDrawEngine; const R: TDERect; ARaster: TMRaster;
      const ATitle, ANote, AFoot1, AFoot2: string; Accent: TDEColor);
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

function NewBlendScene: TDemoScene;

implementation

{ ---------------------------- the arithmetic ------------------------------ }

function ClampByte(const V: Integer): Byte;
begin
  if V < 0 then
      Result := 0
  else if V > 255 then
      Result := 255
  else
      Result := V;
end;

function ClampF(const V, ALo, AHi: Single): Single;
begin
  if V < ALo then
      Result := ALo
  else if V > AHi then
      Result := AHi
  else
      Result := V;
end;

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
  mode returns B because the alpha lerp is what fades it in; the other three are
  the whole mode.  Division rounds rather than truncates, which is what keeps
  two-tone tests exact at both ends of the range:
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
  integer arithmetic with its own rounding, and this is the algebra the table on
  the page compares it against: one off-by-one in the integer version shows up
  here as a number instead of as a slightly wrong picture. }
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
  exact and not almost exact: W = 0 returns A, W = 256 returns B, and no rounding
  can leak a level into a fully transparent or fully opaque step. }
function LerpW(const A, B, W: Integer): Integer;
begin
  if W <= 0 then
      Result := A
  else if W >= 256 then
      Result := B
  else
      Result := (A * (256 - W) + B * W + 128) shr 8;
end;

{ Rec.601 luma, integer, 0 .. 255.  The mask is built from this and nothing else,
  so a grey version of A and the mask of A are the same picture with different
  weights. }
function LumaOf(const C: TRColor): Integer;
begin
  Result := (ChanOf(C, 0) * 77 + ChanOf(C, 1) * 150 + ChanOf(C, 2) * 29) shr 8;
end;

{ Mask weight for one luma level, in 1/256 units.  Smoothstep rather than a
  clamp: a linear ramp shows its kink on a wide gradient, a smoothstep does not,
  and the price is three multiplications per pixel. }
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
  pixels into a slightly different shade - the classic reason a composited layer
  looks soft next to its own source. }
function PixelRect(const R: TDERect): TDERect;
begin
  Result := RectV2(Round(R[0, 0]), Round(R[0, 1]), Round(R[1, 0]), Round(R[1, 1]));
end;

{ Largest per channel difference between two rasters, or -1 when the sizes do
  not match.  The motion demos got this from the shared chrome unit; this port
  keeps its own copy so the image pages do not depend on a motion unit. }
function RasterMaxDiff(const A, B: TMRaster): Integer;
var
  X, Y, D, V: Integer;
  PA, PB: PRColor;
begin
  Result := -1;
  if (A.Width <> B.Width) or (A.Height <> B.Height) then
      Exit;
  Result := 0;
  for Y := 0 to A.Height - 1 do
    begin
      PA := A.PixelPtr[0, Y];
      PB := B.PixelPtr[0, Y];
      for X := 0 to A.Width - 1 do
        begin
          for V := 0 to 2 do
            begin
              D := ChanOf(PA[X], V) - ChanOf(PB[X], V);
              if D < 0 then
                  D := -D;
              if D > Result then
                  Result := D;
            end;
        end;
    end;
end;

{ ------------------------------- the sources ------------------------------ }

{ The base photograph.  A muted landscape on purpose: a sky that falls from
  bright at the top to dark at the horizon, water below with a specular column,
  two ridges, a sun disc and a little high frequency detail.  What matters here
  is the luma spread, because that spread is what the mask panel shows and what
  makes the four blend modes look different from each other. }
procedure BuildPhoto(A: TMRaster; const AW, AH: Integer);
var
  x, y, hY, v, dx, dy, r2, ridge: Integer;
  sky, band, k: Single;
  P: PRColor;
begin
  if (A.Width <> AW) or (A.Height <> AH) then
      A.SetSize(AW, AH);
  A.ReadyBits;
  hY := Round(AH * 0.58);
  for y := 0 to AH - 1 do
    begin
      P := A.PixelPtr[0, y];
      for x := 0 to AW - 1 do
        begin
          if y < hY then
            begin
              { Sky: 214 at the top down to 58 at the horizon, plus a soft glow
                around the sun so the mask has a bright island to react to. }
              sky := y / Max(1, hY);
              v := Round(214 - 156 * sky);
              dx := Abs(x - Round(AW * 0.74));
              dy := Abs(y - Round(AH * 0.22));
              r2 := dx * dx + dy * dy;
              if r2 < Sqr(AH div 6) then
                  v := 244
              else if r2 < Sqr(AH div 2) then
                  v := Min(255, v + Round(26 * (1 - Sqrt(r2) / (AH / 2))));
              band := Sin(y * 0.20 + Sin(x * 0.032) * 1.8);
              if band > 0.86 then
                  v := v + 8;
            end
          else
            begin
              { Water: dark, with a specular column under the sun and a fine
                horizontal ripple that the difference mode turns into contrast. }
              k := (y - hY) / Max(1, AH - hY);
              v := Round(34 + 26 * k);
              dx := Abs(x - Round(AW * 0.74));
              if dx < AW div 22 then
                  v := v + Round(70 * (1 - dx / (AW / 22)) * (0.4 + 0.6 * k));
              if ((y + (x div 3)) mod 9) <= 1 then
                  v := v + 12;
            end;

          ridge := 0;
          if y > hY - Round(AH * 0.20) - Round(AH * 0.10 * Sin(x * 0.021 + 1.2)) then
              ridge := 1;
          if y > hY - Round(AH * 0.10) - Round(AH * 0.06 * Sin(x * 0.043 + 2.6)) then
              ridge := 2;
          if (ridge > 0) and (y < hY) then
            begin
              v := 30 + ridge * 10;
              if ((x * 7 + y * 3) mod 23) <= 2 then
                  v := v + 16;
            end;

          P^ := RColor(ClampByte((v * 80) div 100), ClampByte((v * 90) div 100),
            ClampByte(v), 255);
          Inc(P);
        end;
    end;
end;

{ ------------------------------- the scene -------------------------------- }

constructor TBlendScene.Create;
var
  M: TDemoMeta;
begin
  M.FileBase := '_285_ImageBlendLab';
  M.Title := 'IMAGE BLEND LAB';
  M.Subtitle := 'one engine alpha, four compositor modes, one mask';
  M.Description := 'two pictures mixed by the engine and by hand';
  inherited Create(M);

  { Defaults: SCREEN and a full mask, because that is the pair that visibly
    cannot be produced by an alpha blend.  NORMAL is one slider step away and is
    the case where the compositor and the engine must agree. }
  SetLiveParamSpec(0, 'BLEND MODE', 1, 4, 2, ' of 4');
  SetLiveParamSpec(1, 'ENGINE ALPHA', 0, 100, 55, ' %');
  SetLiveParamSpec(2, 'MASK LEVEL', 0, 100, 100, ' %');

  FMode := bmScreen;
  FA := TMRaster.Create;
  FB := TMRaster.Create;
  FMask := TMRaster.Create;
  FOut := TMRaster.Create;
  FRampA := TMRaster.Create;
  FRampB := TMRaster.Create;
end;

destructor TBlendScene.Destroy;
begin
  DisposeObject(FRampB);
  DisposeObject(FRampA);
  DisposeObject(FOut);
  DisposeObject(FMask);
  DisposeObject(FB);
  DisposeObject(FA);
  inherited Destroy;
end;

{ Both pictures are assets: a file beside the exe wins, the built-in generator
  is the fallback, and a generated picture is written out so the folder is self
  describing and a user can repaint either layer by hand.  A file of the wrong
  size is rebuilt rather than resampled: the page promises 1:1 and a resample
  would quietly break that promise. }
procedure TBlendScene.LoadOrBuildSources;
var
  F: string;
  Clock: Double;
begin
  if FBuilt then
      Exit;
  Clock := PerfMs;

  F := ArtifactPath('_photo.png');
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
      BuildPhoto(FA, BLEND_W, BLEND_H);
      try
        FA.SaveToFile(F);
        FSavedA := True;
      except
        { A read-only folder must not stop the page from drawing. }
        FSavedA := False;
      end;
    end;
  FA.ReadyBits;

  F := ArtifactPath('_overlay.png');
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

  BuildMask;
  BuildRampPair;
  FBuildMs := PerfMs - Clock;
  FBuilt := True;
end;

{ Two flat 16 x 16 colours for the alpha ramp.  Both are file free: they are two
  channel values each, and the point of the swatch strip is the alpha between
  them, not the content. }
procedure TBlendScene.BuildRampPair;

  procedure FillFlat(Ras: TMRaster; const AR, AG, AB: Byte);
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
            P[X] := RColor(AR, AG, AB, 255);
      end;
  end;

begin
  FillFlat(FRampA, 36, 74, 140);
  FillFlat(FRampB, 236, 168, 64);
end;

{ The overlay is built to be a hard counterpart to the photograph: it has a full
  ramp, three saturated lobes, one hard black bar and one hard white ring.  Each
  blend mode needs something to be visibly wrong about, so the bar goes black
  under MULTIPLY, the ring disappears under DIFFERENCE only where the photograph
  is not also white, and SCREEN lifts the dark corners. }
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
  RingCX, RingCY, RingR2, DR: Single;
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

          { The hard white ring: DIFFERENCE is the only mode that shows a three
            pixel structure with no contrast of its own. }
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
            ((((X - ChkX0) div ChkCell) + ((Y - ChkY0) div ChkCell)) and 1 = 1) then
            begin
              R := 168;
              G := 168;
              B := 176;
            end;

          P[X] := RColor(ClampByte(R), ClampByte(G), ClampByte(B), 255);
        end;
    end;
end;

{ The mask is the luminance of the base, smoothstepped, stored as a grey picture
  so the page can show it.  Mean weight is kept for the log: it is the single
  number that says "how much of the layer this mask lets through". }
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
end;

{ The compositor.  ALevel is passed in rather than read from the deck so the
  self check can ask the same code for a level 0 composite and compare it with
  the base picture pixel for pixel. }
procedure TBlendScene.CompositeInto(Dst: TMRaster; const ALevel: Single);
var
  X, Y, LW, MG, W: Integer;
  PA, PB, PM, PD: PRColor;
  Clock: Double;
begin
  if (Dst.Width <> BLEND_W) or (Dst.Height <> BLEND_H) then
      Dst.SetSize(BLEND_W, BLEND_H);
  Dst.ReadyBits;
  LW := WeightOf(ALevel);
  Clock := PerfMs;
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
  FCompMs := PerfMs - Clock;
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
end;

{ Mean levels and the worst integer-versus-float disagreement for one mode,
  sampled on a grid rather than on every pixel: the numbers have to be stable
  enough to print, and 24 x 15 samples already cross every structure the overlay
  has. }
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
  { Never upscale: the picture is 1:1 whenever the cell has room for it, and only
    a narrow live window makes it shrink. }
  S := Min(Min(1, BW / AW), BH / AH);
  DW := AW * S;
  DH := AH * S;
  X0 := R[0, 0] + (BW - DW) * 0.5;
  Y0 := R[0, 1] + (BH - DH) * 0.5;
  Result := PixelRect(RectV2(X0, Y0, X0 + DW, Y0 + DH));
end;

procedure TBlendScene.DrawStillPanel(D: TDrawEngine; const R: TDERect;
  ARaster: TMRaster; const ATitle, ANote, AFoot1, AFoot2: string; Accent: TDEColor);
var
  Box, Pic: TDERect;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), Accent);
  D.DrawText(ATitle, 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText(ANote, 12, RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12,
    R[0, 1] + 46), MutedColor, False);

  Box := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);
  if (ARaster <> nil) and (ARaster.Width > 0) then
    begin
      Pic := PictureRectFor(Box, ARaster.Width, ARaster.Height);
      { The dark plate sits under the picture only.  Filling the whole cell would
        read as a letterbox the picture engine added, and no engine added one:
        the picture is 1:1 and the cell simply has room around it. }
      D.FillBox(RectV2(Pic[0, 0] - 2, Pic[0, 1] - 2, Pic[1, 0] + 2, Pic[1, 1] + 2),
        C(0.010, 0.014, 0.020, 1));
      D.DrawPicture(ARaster, RectV2(0, 0, ARaster.Width, ARaster.Height), Pic, 1.0);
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
  That is the entire blending vocabulary of the API: one constant alpha over the
  whole layer, no mode, no mask. }
procedure TBlendScene.DrawEnginePanel(D: TDrawEngine; const R: TDERect);
var
  Box, Pic: TDERect;
  Alpha01: Single;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), AmberColor);
  D.DrawText('ENGINE ALPHA', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('two DrawPicture calls, one alpha', 12,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  Box := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);

  if (FA.Width > 0) and (FB.Width > 0) then
    begin
      Pic := PictureRectFor(Box, FA.Width, FA.Height);
      D.FillBox(RectV2(Pic[0, 0] - 2, Pic[0, 1] - 2, Pic[1, 0] + 2, Pic[1, 1] + 2),
        C(0.010, 0.014, 0.020, 1));
      D.DrawPicture(FA, RectV2(0, 0, FA.Width, FA.Height), Pic, 1.0);
      Alpha01 := FLastAlpha / 100;
      D.DrawPicture(FB, RectV2(0, 0, FB.Width, FB.Height), Pic, Alpha01);
      D.DrawBox(Pic, C(0.30, 0.42, 0.54, 0.8), 1);
    end;

  D.DrawText(Format('alpha %d %%   /   whole layer', [Round(FLastAlpha)]),
    10, RectV2(R[0, 0] + 18, R[1, 1] - 40, R[1, 0] - 18, R[1, 1] - 24), MutedColor, False);
  D.DrawText('A 1.0, then B at alpha', 10,
    RectV2(R[0, 0] + 18, R[1, 1] - 24, R[1, 0] - 18, R[1, 1] - 6), AmberColor, False);
end;

procedure TBlendScene.DrawModeTable(D: TDrawEngine; const R: TDERect);
var
  I, MD, MaxAll: Integer;
  Y, RowY, Step, PW, Pad: Single;
  MA, MB, MO: Double;
  AModes: array [0 .. 3] of TBlendMode;
  RowInk, DeltaInk: TDEColor;
  S: string;
  Full: Boolean;
  CName, CForm, CA, CB, COut, CDel: Single;
  WName, WForm, WA, WB, WOut, WDel: Single;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), GreenColor);
  D.DrawText('MODE TABLE', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('integer compositor against the same algebra in floats', 12,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  AModes[0] := bmNormal;
  AModes[1] := bmScreen;
  AModes[2] := bmMultiply;
  AModes[3] := bmDifference;

  { Column geometry as fractions of the panel.  The 1600 page gives this panel
    728 px and the live window 548, so fixed offsets would run off the edge in
    the window; the fractions keep the same six columns legible at both sizes.
    Below 660 px the two means columns drop out: A and B mean levels do not
    depend on the mode, so they say nothing a narrow panel cannot say in words. }
  PW := R[1, 0] - R[0, 0];
  Pad := 16;
  Full := PW >= 660;
  if Full then
    begin
      CName := Pad;
      WName := PW * 0.18;
      CForm := PW * 0.21;
      WForm := PW * 0.33;
      CA := PW * 0.55;
      WA := PW * 0.10;
      CB := PW * 0.66;
      WB := PW * 0.10;
      COut := PW * 0.77;
      WOut := PW * 0.10;
      CDel := PW * 0.88;
      WDel := PW * 0.11;
    end
  else
    begin
      CName := Pad;
      WName := PW * 0.24;
      CForm := PW * 0.26;
      WForm := PW * 0.42;
      CA := 0;
      WA := 0;
      CB := 0;
      WB := 0;
      COut := PW * 0.70;
      WOut := PW * 0.14;
      CDel := PW * 0.85;
      WDel := PW * 0.14;
    end;

  { The four rows share whatever height the cell has: 24 px in the 1600 x 900
    page, more in a narrow live window where the bottom row is taller but the
    panel is the same.  The closing summary gets its own 26 px either way. }
  Step := (R[1, 1] - R[0, 1] - 88) / 4;
  if Step > 24 then
      Step := 24;
  if Step < 14 then
      Step := 14;

  Y := R[0, 1] + 46;
  D.DrawText('MODE', 12, RectV2(R[0, 0] + CName, Y, R[0, 0] + CName + WName, Y + 14),
    MutedColor, False);
  D.DrawText('FORMULA', 12, RectV2(R[0, 0] + CForm, Y, R[0, 0] + CForm + WForm, Y + 14),
    MutedColor, False);
  if Full then
    begin
      D.DrawText('A', 12, RectV2(R[0, 0] + CA, Y, R[0, 0] + CA + WA, Y + 14),
        MutedColor, False);
      D.DrawText('B', 12, RectV2(R[0, 0] + CB, Y, R[0, 0] + CB + WB, Y + 14),
        MutedColor, False);
    end;
  D.DrawText('OUT', 12, RectV2(R[0, 0] + COut, Y, R[0, 0] + COut + WOut, Y + 14),
    MutedColor, False);
  D.DrawText('DELTA', 12, RectV2(R[0, 0] + CDel, Y, R[0, 0] + CDel + WDel, Y + 14),
    MutedColor, False);

  MaxAll := 0;
  for I := 0 to 3 do
    begin
      ModeRow(AModes[I], MA, MB, MO, MD);
      if MD > MaxAll then
          MaxAll := MD;
      RowY := R[0, 1] + 62 + I * Step;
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
      D.DrawText(ModeNameOf(AModes[I]), 12,
        RectV2(R[0, 0] + CName, RowY, R[0, 0] + CName + WName, RowY + 16),
        RowInk, False);
      D.DrawText(ModeFormulaOf(AModes[I]), 12,
        RectV2(R[0, 0] + CForm, RowY + 1, R[0, 0] + CForm + WForm, RowY + 17),
        MutedColor, False);
      if Full then
        begin
          D.DrawText(Format('%.1f', [MA]), 12,
            RectV2(R[0, 0] + CA, RowY + 1, R[0, 0] + CA + WA, RowY + 17),
            MutedColor, False);
          D.DrawText(Format('%.1f', [MB]), 12,
            RectV2(R[0, 0] + CB, RowY + 1, R[0, 0] + CB + WB, RowY + 17),
            MutedColor, False);
        end;
      D.DrawText(Format('%.1f', [MO]), 12,
        RectV2(R[0, 0] + COut, RowY + 1, R[0, 0] + COut + WOut, RowY + 17),
        InkColor, False);
      D.DrawText(Format('%d', [MD]), 12,
        RectV2(R[0, 0] + CDel, RowY + 1, R[0, 0] + CDel + WDel, RowY + 17),
        DeltaInk, False);
    end;

  S := Format('max |int - float| = %d level(s)', [MaxAll]);
  D.DrawText(S, 9, RectV2(R[0, 0] + 16, R[1, 1] - 22, R[1, 0] - 16, R[1, 1] - 6),
    MutedColor, False);
end;

procedure TBlendScene.DrawMaskPanel(D: TDrawEngine; const R: TDERect);
var
  Box, Pic: TDERect;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), VioletColor);
  D.DrawText('LUMA MASK', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('smoothstep 40 .. 200 of base luma', 12,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  Box := RectV2(R[0, 0] + 14, R[0, 1] + 50, R[1, 0] - 14, R[1, 1] - 30);
  if (FMask <> nil) and (FMask.Width > 0) then
    begin
      Pic := PictureRectFor(Box, FMask.Width, FMask.Height);
      D.FillBox(RectV2(Pic[0, 0] - 2, Pic[0, 1] - 2, Pic[1, 0] + 2, Pic[1, 1] + 2),
        C(0.010, 0.014, 0.020, 1));
      D.DrawPicture(FMask, RectV2(0, 0, FMask.Width, FMask.Height), Pic, 1.0);
      D.DrawBox(Pic, C(0.30, 0.42, 0.54, 0.8), 1);
    end
  else
      D.FillBox(Box, C(0.010, 0.014, 0.020, 1));

  D.DrawText(Format('mean m = %.2f   /   level %d %%', [FMaskMean, Round(FLastMask)]),
    9, RectV2(R[0, 0] + 14, R[1, 1] - 24, R[1, 0] - 14, R[1, 1] - 8), MutedColor, False);
end;

{ Nine swatches of the same pair: the engine alpha stepped from 0 to 100.  A cross
  fade is linear in the API, so the nine steps should read as an even ramp - and
  if they do not, the alpha is not a lerp and that is a library bug worth knowing
  about before it reaches a UI. }
procedure TBlendScene.DrawAlphaRamp(D: TDrawEngine; const R: TDERect);
var
  X0, Y0, SW, SH, Gap, Alpha01: Single;
  I, Idx: Integer;
  Dest: TDERect;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), AccentColor);
  D.DrawText('ALPHA RAMP', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('nine steps of alpha over one flat pair', 12,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  { A photograph squeezed into a 30 px swatch is noise, not a ramp.  A flat blue
    and a flat amber make the nine engine alphas read as one bar, which is
    exactly the claim: alpha is a linear cross fade and nothing else. }
  Gap := 6;
  X0 := R[0, 0] + 16;
  Y0 := R[0, 1] + 54;
  SW := ((R[1, 0] - R[0, 0]) - 32 - (RAMP_STEPS - 1) * Gap) / RAMP_STEPS;
  SH := 44;
  for I := 0 to RAMP_STEPS - 1 do
    begin
      Dest := PixelRect(RectV2(X0 + I * (SW + Gap), Y0, X0 + I * (SW + Gap) + SW,
        Y0 + SH));
      D.DrawPicture(FRampA, RectV2(0, 0, FRampA.Width, FRampA.Height), Dest, 1.0);
      Alpha01 := I / (RAMP_STEPS - 1);
      D.DrawPicture(FRampB, RectV2(0, 0, FRampB.Width, FRampB.Height), Dest, Alpha01);
      D.DrawBox(Dest, C(0.24, 0.34, 0.46, 0.9), 1);
      D.DrawText(Format('%d', [Round(Alpha01 * 100)]), 12,
        RectV2(Dest[0, 0] - 2, Y0 + SH + 2, Dest[1, 0] + 2, Y0 + SH + 16),
        MutedColor, True);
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
  Clock: Double;
  P: Single;
  SrcA, SrcB, NoteOut, FootOut: string;
begin
  LoadOrBuildSources;

  FLastMode := ClampF(Ctx.LiveParam[0], 1, 4);
  FMode := TBlendMode(Round(FLastMode) - 1);
  FLastAlpha := ClampF(Ctx.LiveParam[1], 0, 100);
  FLastMask := ClampF(Ctx.LiveParam[2], 0, 100);

  { The engine alpha is the only free quantity: a triangle sweep shows the whole
    cross fade without the user touching the deck, and the still page stays
    reproducible because Time only moves while ANIMATE is on. }
  if Ctx.LiveActive and (Ctx.Time > 0) then
    begin
      P := Ctx.Time * 0.20;
      P := P - Floor(P);
      if P > 0.5 then
          P := 1 - P;
      FLastAlpha := P * 200;
      { P never reaches 0.5 for long, so the sweep stays inside 0 .. 100. }
      if FLastAlpha > 100 then
          FLastAlpha := 100;
    end;

  RefreshComposite;

  DrawHeader(D, Ctx, '_285  BLEND', 'IMAGE BLEND LAB',
    'two pictures: one alpha blend from the engine, four modes composed by hand');

  R := RectV2(62, 232, Ctx.Width - 62, Ctx.Height - 92);
  CellW := (R[1, 0] - R[0, 0] - GUTTER * (CELLS - 1)) / CELLS;

  { The top row is sized for the pictures, not for the grid: 54 px of title,
    56 px of caption, 180 px of 1:1 picture and 10 px of breathing room is all
    the row needs, and every pixel it does not take is a pixel the mask panel
    below gets to show its own 288 x 180 picture instead of a thumbnail. }
  RowA := RectV2(R[0, 0], R[0, 1], R[1, 0],
    R[0, 1] + Min(TITLE_H + CAPTION_H + 10 + BLEND_H,
    Round((R[1, 1] - R[0, 1]) * 0.62)));
  RowB := RectV2(R[0, 0], RowA[1, 1] + ROW_GUTTER, R[1, 0], R[1, 1]);

  { Provenance is part of the caption: a picture that came from a file and a
    picture that was generated look the same on screen, and a user deleting an
    asset has to be able to tell which one the page just rebuilt. }
  if FFromFileA then
      SrcA := 'file'
  else
      SrcA := 'generated + saved';
  if FFromFileB then
      SrcB := 'file'
  else
      SrcB := 'generated + saved';
  NoteOut := Format('%d x %d  /  %s', [BLEND_W, BLEND_H, SrcA]);
  FootOut := Format('%s  /  mask %d %%', [ModeNameOf(FMode), Round(FLastMask)]);

  { Picture commands are queued and rasterised on flush, so the honest cost of
    painting is the flush that closes the row. }
  D.Flush;
  Clock := PerfMs;

  Cell := RectV2(RowA[0, 0], RowA[0, 1], RowA[0, 0] + CellW, RowA[1, 1]);
  DrawStillPanel(D, Cell, FA, 'PHOTO A', 'the base picture',
    NoteOut, 'its luma drives the mask', AccentColor);

  Cell := RectV2(RowA[0, 0] + CellW + GUTTER, RowA[0, 1],
    RowA[0, 0] + CellW * 2 + GUTTER, RowA[1, 1]);
  DrawStillPanel(D, Cell, FB, 'OVERLAY B', 'the layer on top',
    Format('%d x %d  /  %s', [BLEND_W, BLEND_H, SrcB]),
    'ramp, lobes, ring and bar', VioletColor);

  Cell := RectV2(RowA[0, 0] + (CellW + GUTTER) * 2, RowA[0, 1],
    RowA[0, 0] + CellW * 3 + GUTTER * 2, RowA[1, 1]);
  DrawEnginePanel(D, Cell);

  { IntToStr rather than %d: a locale with a digit group separator turns 51840
    into "51 840" in the caption, which reads like two numbers. }
  Cell := RectV2(RowA[0, 0] + (CellW + GUTTER) * 3, RowA[0, 1],
    RowA[0, 0] + CellW * 4 + GUTTER * 3, RowA[1, 1]);
  DrawStillPanel(D, Cell, FOut, 'CPU COMPOSITE', FootOut,
    Format('%s px  /  %.2f ms', [IntToStr(BLEND_W * BLEND_H), FCompMs]),
    'rebuilt on mode or mask change', GreenColor);

  D.Flush;
  FDrawMs := PerfMs - Clock;

  if (RowB[1, 1] - RowB[0, 1]) >= 90 then
    begin
      RTable := RectV2(RowB[0, 0], RowB[0, 1], RowB[0, 0] + CellW * 2 + GUTTER, RowB[1, 1]);
      RMask := RectV2(RTable[1, 0] + GUTTER, RowB[0, 1], RTable[1, 0] + GUTTER + CellW,
        RowB[1, 1]);
      RRamp := RectV2(RMask[1, 0] + GUTTER, RowB[0, 1], RMask[1, 0] + GUTTER + CellW,
        RowB[1, 1]);
      DrawModeTable(D, RTable);
      DrawMaskPanel(D, RMask);
      DrawAlphaRamp(D, RRamp);
    end;

  DrawFooter(D, Ctx,
    'Engine: one alpha. Every other mode and every mask belongs to the caller.');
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

  { The four modes against identities that hold for any correct implementation,
    plus the float form of the same algebra.  Sixteen levels per channel is 256
    pairs, enough to hit the rounding boundaries at 0, 255 and the mid values
    where a truncating divide drifts. }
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

  { Alpha: the endpoints must be exact and the ramp monotone, or a cross fade is
    not a cross fade. }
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

  { Mask: monotone in luma, exact at both ends, and the real rasters compared at
    level 0, where the output must be the base picture byte for byte. }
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
    DisposeObject(Tmp100);
    DisposeObject(Tmp0);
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
  { A report must stand on its own: if no paint ran, build and composite with the
    default parameters so every number describes a real picture. }
  LoadOrBuildSources;
  if not FComposited then
    begin
      FMode := bmScreen;
      FLastMask := 100;
      FLastAlpha := 55;
      RefreshComposite;
    end;
  try
    FOut.SaveToFile(ArtifactPath('_blend.png'));
    FMask.SaveToFile(ArtifactPath('_mask.png'));
  except
    { A read-only folder must not fail the run. }
  end;
  CheckReadings(ALog);
end;

function NewBlendScene: TDemoScene;
begin
  Result := TBlendScene.Create;
end;

end.
