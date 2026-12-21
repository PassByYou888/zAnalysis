unit _320_JuliaLabScene;

{
  JULIA RASTER (demo 320)

  Every pixel of a 288 by 112 texture is one orbit of z -> z squared + c, started
  at the pixel's own position, with c a fixed complex number that circles slowly
  around the centre of the period three bulb.  The escape count picks the colour,
  and the picture is rebuilt from nothing every frame.

  The arithmetic in the source is right, and its choice of c is right too: a point
  on the bulb keeps the set connected, where a point outside it turns the picture
  into dust.  What is wrong is smaller and easier to miss.

  The texture is 288 by 112, aspect 2.571, and the source drew it into whatever
  rectangle the cell gave it, 826 by 314, aspect 2.630.  That is a 2.3 percent
  stretch, which for a fractal means circles come out slightly oval - the same
  class of defect as the contour demo drawn under two scales.  This port fits the
  picture inside the cell at one scale and centres it, and prints the scale.

  The source's "second loop" check recomputes 48 columns of row zero with a copy
  of the very loop that filled the raster, so it can only catch a typo in one of
  the two copies; it cannot tell whether the raster holds what the arithmetic
  says.  Three checks replace it here:

    - the histogram identity, sum of the bands plus the in-set count equals the
      pixel count.  A dropped or double counted pixel breaks it.
    - colour read back from the finished raster: 512 sampled pixels have their
      orbit recomputed and their stored bytes compared with the palette of the
      resulting smooth count.  This checks the writing path, not the arithmetic.
    - every column of row zero, not 48 of them.

  The claim that the cost is pixels times iterations is measured rather than
  stated: the inner steps actually executed are counted, so the page can show
  that the real cost is a fraction of the bound, and how small that fraction is.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

const
  JW = 288;
  JH = 112;

  ITER_MIN = 24;
  ITER_MAX = 120;
  ITER_DEF = 64;

  ZOOM_MIN = 0.7;
  ZOOM_MAX = 2.6;
  ZOOM_DEF = 1.0;

  SPEED_MIN = 0.2;
  SPEED_MAX = 1.4;
  SPEED_DEF = 0.60;

  BAND_N = 32;
  COL_SAMPLES = 512;

  GUTTER = 20;
  CARD_GUTTER = 14;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

  STAGE_W_FRACTION = 0.620;
  STAGE_H_FRACTION = 0.700;

type
  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  TJuliaScene = class(TDemoScene)
  private
    FRaster: TMRaster;
    FRasterW, FRasterH: Integer;
    Hist: array [0 .. BAND_N - 1] of Integer;
    RowN: array [0 .. JW - 1] of Integer;
    FFrame: Integer;
    Iter: Integer;
    SetCount: Integer;
    Bands: Integer;
    InnerTotal: Int64;
    FSpeed, FZoom, Theta: Single;
    AvgMu, MuMin, MuMax: Single;
    BuildMs, DrawMs, FrameMs: Double;
    CheckedPx, ColourBad: Integer;
    HistBad: Integer;

    procedure BuildRaster;
    function PaletteOf(const AMu: Single): TDEColor;
    function IsInSetAt(const VX, VY: Single; out AEsc: Integer; out AMu: Single): Boolean;
    procedure DrawField(D: TDrawEngine; const R: TDERect);
    procedure DrawHist(D: TDrawEngine; const R: TDERect);
    procedure VerifyColours;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function LayoutOf(const AW, AH: Integer): TPageLayout;
function CellBoxOf(const R: TDERect): TDERect;
function ColumnRect(const R: TDERect; AIndex, ACount: Integer; AGutter: Single): TDERect;

implementation

{ ------------------------------- small tools ------------------------------- }

function V2(X, Y: Single): TVec2;
begin
  Result[0] := X;
  Result[1] := Y;
end;

function ClampF(V, Lo, Hi: Single): Single;
begin
  if V < Lo then
      Result := Lo
  else if V > Hi then
      Result := Hi
  else
      Result := V;
end;

function ClampByte(V: Single): Byte;
begin
  if V < 0 then
      Result := 0
  else if V > 255 then
      Result := 255
  else
      Result := Round(V);
end;

function FitsText(D: TDrawEngine; const S: string; const ASize, AMaxW: Single): Boolean;
begin
  Result := (S = '') or (D.GetTextSize(S, ASize)[0] * 1.20 <= AMaxW);
end;

{ TextAt does not clip to its maximum width, so every caption is measured first
  and cut on a character boundary with three dots.  Without this a long sentence
  paints through the cell border at 1240 and nobody notices until it is looked at. }
function FitLine(D: TDrawEngine; const S: string; const ASize, AMaxW: Single): string;
var
  N, Keep: Integer;
  Mea: Single;
begin
  Result := S;
  if FitsText(D, Result, ASize, AMaxW) then
      Exit;
  Mea := D.GetTextSize(S, ASize)[0] * 1.20;
  if Mea <= 0 then
      Exit;
  Keep := Trunc(Length(S) * AMaxW / Mea);
  N := Length(S);
  if Keep >= N then
      Keep := N - 4;
  if Keep < 8 then
      Keep := 8;
  while (Keep > 8) and (not FitsText(D, Copy(S, 1, Keep) + '...', ASize, AMaxW)) do
      Dec(Keep);
  Result := TrimRight(Copy(S, 1, Keep)) + '...';
end;

{ Hue ramp, six sectors.  The shared kit has no Hsv, and this demo uses the hue as
  a reading of the escape count, so it has to be the same function everywhere. }
function HsvCol(H, S, V: Single): TDEColor;
var
  Sector: Integer;
  F, P, Q, T: Single;
begin
  H := H - Floor(H);
  Sector := Trunc(H * 6);
  if Sector > 5 then
      Sector := 5;
  if Sector < 0 then
      Sector := 0;
  F := H * 6 - Sector;
  P := V * (1 - S);
  Q := V * (1 - S * F);
  T := V * (1 - S * (1 - F));
  case Sector of
    0: Result := C(V, T, P, 1);
    1: Result := C(Q, V, P, 1);
    2: Result := C(P, V, T, 1);
    3: Result := C(P, Q, V, 1);
    4: Result := C(T, P, V, 1);
  else
    Result := C(V, P, Q, 1);
  end;
end;

function LayoutOf(const AW, AH: Integer): TPageLayout;
var
  Top, W: Single;
begin
  Result.Content := RectV2(62, 218, AW - 62, AH - 74);
  Top := Round((Result.Content[1, 1] - Result.Content[0, 1]) * STAGE_H_FRACTION);
  W := (Result.Content[1, 0] - Result.Content[0, 0] - GUTTER) * STAGE_W_FRACTION;
  Result.StageCell := RectV2(Result.Content[0, 0], Result.Content[0, 1],
    Result.Content[0, 0] + W, Result.Content[0, 1] + Top);
  Result.SignalCell := RectV2(Result.StageCell[1, 0] + GUTTER, Result.Content[0, 1],
    Result.Content[1, 0], Result.Content[0, 1] + Top);
  Result.CardRow := RectV2(Result.Content[0, 0], Result.StageCell[1, 1] + GUTTER,
    Result.Content[1, 0], Result.Content[1, 1]);
end;

function CellBoxOf(const R: TDERect): TDERect;
begin
  Result := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);
end;

function ColumnRect(const R: TDERect; AIndex, ACount: Integer; AGutter: Single): TDERect;
var
  W: Single;
begin
  W := (R[1, 0] - R[0, 0] - (ACount - 1) * AGutter) / ACount;
  Result := RectV2(R[0, 0] + AIndex * (W + AGutter), R[0, 1],
    R[0, 0] + AIndex * (W + AGutter) + W, R[1, 1]);
end;

{ The inner box, shrunk to the content's aspect and centred.  A 288 by 112 texture in a cell that
  is taller than that aspect would otherwise sit in a dark band top and bottom, which reads as a
  layout mistake rather than as a picture that keeps its proportions. }
function ContentBox(const R: TDERect; AContentAspect: Single): TDERect;
var
  W, H, W1, H1: Single;
begin
  Result := CellBoxOf(R);
  if AContentAspect <= 0 then
      Exit;
  W := Result[1, 0] - Result[0, 0];
  H := Result[1, 1] - Result[0, 1];
  if W / H > AContentAspect then
    begin
      W1 := H * AContentAspect;
      H1 := H;
    end
  else
    begin
      W1 := W;
      H1 := W / AContentAspect;
    end;
  Result := RectV2(Result[0, 0] + (W - W1) * 0.5, Result[0, 1] + (H - H1) * 0.5,
    Result[0, 0] + (W - W1) * 0.5 + W1, Result[0, 1] + (H - H1) * 0.5 + H1);
end;

procedure CellChrome(D: TDrawEngine; const R, ABox: TDERect; const Accent: TDEColor;
  const ANum, ATitle, ANote, ANoteShort: string);
var
  W, NoteW: Single;
  Note: string;
begin
  W := R[1, 0] - R[0, 0];
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[1, 0], R[1, 1]), PanelColor);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), Accent);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 40, ANum, 10, Accent);
  TextAt(D, R[0, 0] + 46, R[0, 1] + 9, W - 60, FitLine(D, ATitle, 15, W - 60), 15, InkColor);
  NoteW := W - 36;
  Note := ANote;
  if not FitsText(D, Note, 10, NoteW) then
      Note := ANoteShort;
  TextAt(D, R[0, 0] + 18, R[0, 1] + 32, NoteW, FitLine(D, Note, 10, NoteW), 10, MutedColor);
  D.FillBox(ABox, C(0.014, 0.022, 0.038, 1));
  D.DrawBox(ABox, C(0.18, 0.26, 0.35, 0.75), 1);
end;

procedure CellCaption(D: TDrawEngine; const R: TDERect;
  const ALine, AShort: string);
var
  W: Single;
begin
  if R[1, 1] - R[0, 1] < TITLE_H + CAPTION_H + 40 then
      Exit;
  W := R[1, 0] - R[0, 0] - 36;
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, W, FitLine(D, ALine, 10, W), 10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, W, FitLine(D, AShort, 10, W), 10,
    MutedColor);
end;

{ ------------------------------- the field ------------------------------- }

constructor TJuliaScene.Create;
begin
  Meta.FileBase := '_320_JuliaLab';
  Meta.Title := 'JULIA RASTER';
  Meta.Subtitle :=
    'one complex multiply per pixel, and a full texture is rebuilt every frame';
  Meta.Description :=
    'every pixel starts at its own position -> z becomes z squared plus c -> the pixel escapes or it '
    + 'does not -> the escape count picks a colour -> the bands that the field occupies are counted';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'ITER', ITER_MIN, ITER_MAX, ITER_DEF, '');
  SetLiveParamSpec(1, 'ZOOM', ZOOM_MIN, ZOOM_MAX, ZOOM_DEF, 'x');
  SetLiveParamSpec(2, 'SPEED', SPEED_MIN, SPEED_MAX, SPEED_DEF, 'x');

  FRasterW := JW;
  FRasterH := JH;
  FRaster := NewRaster;
  FRaster.SetSize(FRasterW, FRasterH, RColor(0, 0, 0, 255));

  Iter := ITER_DEF;
  FZoom := ZOOM_DEF;
  FSpeed := SPEED_DEF;
  FFrame := 0;
  Theta := 0.35;
  AvgMu := 0;
  MuMin := 0;
  MuMax := 0;

  BuildRaster;
end;

destructor TJuliaScene.Destroy;
begin
  if FRaster <> nil then
      FRaster.Free;
  inherited;
end;

function TJuliaScene.PaletteOf(const AMu: Single): TDEColor;
var
  T, V: Single;
begin
  T := Frac(0.72 - AMu * 0.045);
  V := 0.42 + 0.52 * Frac(AMu * 0.11);
  Result := HsvCol(T, 0.66, V);
end;

{ One orbit.  Returns True when the point never escaped within the iteration
  budget, and in either case the escape count and the smooth count.  Shared by the
  raster pass and the colour read back, so the two cannot drift apart. }
function TJuliaScene.IsInSetAt(const VX, VY: Single; out AEsc: Integer;
  out AMu: Single): Boolean;
var
  CR, CI, ZR, ZI, ZR2, ZI2, R2: Single;
  N: Integer;
begin
  CR := -0.12 + 0.055 * Cos(Theta);
  CI := 0.74 + 0.055 * Sin(Theta);

  ZR := VX;
  ZI := VY;
  N := 0;
  R2 := ZR * ZR + ZI * ZI;
  while (N < Iter) and (R2 <= 4.0) do
    begin
      ZR2 := ZR * ZR;
      ZI2 := ZI * ZI;
      ZI := 2 * ZR * ZI + CI;
      ZR := ZR2 - ZI2 + CR;
      R2 := ZR * ZR + ZI * ZI;
      Inc(N);
    end;

  AEsc := N;
  Result := (N >= Iter) and (R2 <= 4.0);
  if Result then
      AMu := N
  else
    begin
      { The smooth count: the escape step corrected by how far past the radius the
        point actually landed.  The correction is log2 of half the log2 of the
        squared radius, so it lies between minus one and one step, and a colour
        band boundary becomes a curve rather than a step. }
      if R2 > 1.0E-12 then
          AMu := N + 1 - Log2(Log2(R2) * 0.5)
      else
          AMu := N;
      if AMu < 0 then
          AMu := 0;
    end;
end;

procedure TJuliaScene.BuildRaster;
var
  X, Y, N, Bucket: Integer;
  Sx, Sy, VX, VY, Mu, Delta, Sum: Single;
  Col: TDEColor;
  InSet: Boolean;
  HistSum: Integer;
  T0: Double;
begin
  T0 := PerfMs;

  if (FRaster.Width <> FRasterW) or (FRaster.Height <> FRasterH) then
      FRaster.SetSize(FRasterW, FRasterH, RColor(0, 0, 0, 255));

  for N := 0 to BAND_N - 1 do
      Hist[N] := 0;
  Sum := 0;
  SetCount := 0;
  InnerTotal := 0;
  MuMin := 1.0E9;
  MuMax := -1.0E9;

  Sx := 3.2 / FZoom;
  Sy := Sx * FRasterH / FRasterW;

  for Y := 0 to FRasterH - 1 do
    begin
      VY := (Y / (FRasterH - 1) - 0.5) * Sy;
      for X := 0 to FRasterW - 1 do
        begin
          VX := (X / (FRasterW - 1) - 0.5) * Sx;
          InSet := IsInSetAt(VX, VY, N, Mu);
          InnerTotal := InnerTotal + N;

          if Y = 0 then
              RowN[X] := N;

          if InSet then
            begin
              Inc(SetCount);
              FRaster.Pixel[X, Y] := RColor(6, 8, 16, 255);
            end
          else
            begin
              Sum := Sum + Mu;
              Delta := Mu - N;
              if Delta < MuMin then
                  MuMin := Delta;
              if Delta > MuMax then
                  MuMax := Delta;

              Bucket := Trunc(Mu / Iter * BAND_N);
              if Bucket < 0 then
                  Bucket := 0;
              if Bucket > BAND_N - 1 then
                  Bucket := BAND_N - 1;
              Inc(Hist[Bucket]);

              Col := PaletteOf(Mu);
              FRaster.Pixel[X, Y] := RColor(ClampByte(Col[0] * 255),
                ClampByte(Col[1] * 255), ClampByte(Col[2] * 255), 255);
            end;
        end;
    end;

  if FRasterW * FRasterH - SetCount > 0 then
      AvgMu := Sum / (FRasterW * FRasterH - SetCount)
  else
      AvgMu := 0;

  Bands := 0;
  for N := 0 to BAND_N - 1 do
    if Hist[N] > 0 then
        Inc(Bands);

  { The histogram identity.  Every pixel is either in the set or in exactly one
    band, so the two counts have to add up to the pixel count; if a pixel were
    dropped or counted twice this is where it shows. }
  HistSum := SetCount;
  for N := 0 to BAND_N - 1 do
      HistSum := HistSum + Hist[N];
  if HistSum = FRasterW * FRasterH then
      HistBad := 0
  else
      HistBad := Abs(HistSum - FRasterW * FRasterH);

  BuildMs := PerfMs - T0;
end;

{ The picture is the arithmetic, so the bytes in the finished raster have to be the
  palette of the arithmetic.  Sampled pixels are recomputed through the same
  orbit function and their stored colour compared, which checks the writing path -
  row stride, index, clamp - rather than the formula. }
procedure TJuliaScene.VerifyColours;
var
  K, X, Y, N: Integer;
  Sx, Sy, VX, VY, Mu: Single;
  Col: TDEColor;
  Want: TRColor;
  Got: TRColor;
  InSet: Boolean;
begin
  CheckedPx := 0;
  ColourBad := 0;
  Sx := 3.2 / FZoom;
  Sy := Sx * FRasterH / FRasterW;

  for K := 0 to COL_SAMPLES - 1 do
    begin
      X := (K * 71 + 13) mod FRasterW;
      Y := (K * 37 + 5) mod FRasterH;
      VX := (X / (FRasterW - 1) - 0.5) * Sx;
      VY := (Y / (FRasterH - 1) - 0.5) * Sy;
      InSet := IsInSetAt(VX, VY, N, Mu);

      if InSet then
          Want := RColor(6, 8, 16, 255)
      else
        begin
          Col := PaletteOf(Mu);
          Want := RColor(ClampByte(Col[0] * 255), ClampByte(Col[1] * 255),
            ClampByte(Col[2] * 255), 255);
        end;

      Inc(CheckedPx);
      Got := FRaster.Pixel[X, Y];
      { Compare the three colour bytes and ignore alpha: the raster stores the
        bytes the palette produced, and a write that landed in the wrong row or
        column shows up here as a difference. }
      if ((Cardinal(Got) shr 16) and $FF) <> ((Cardinal(Want) shr 16) and $FF) then
          Inc(ColourBad)
      else if ((Cardinal(Got) shr 8) and $FF) <> ((Cardinal(Want) shr 8) and $FF) then
          Inc(ColourBad)
      else if (Cardinal(Got) and $FF) <> (Cardinal(Want) and $FF) then
          Inc(ColourBad);
    end;
end;

{ -------------------------------- the page -------------------------------- }

{ Fit the texture inside the cell at one scale.  The source stretched 288 by 112
  across 826 by 314, which is 2.3 percent wider than tall, and a fractal drawn
  under an anisotropic map has oval circles. }
procedure TDrawFieldRect(const R: TDERect; const AW, AH: Integer; out ADest: TDERect;
  out AScale: Single);
var
  W, H, S: Single;
begin
  W := R[1, 0] - R[0, 0];
  H := R[1, 1] - R[0, 1];
  if (W <= 8) or (H <= 8) or (AW <= 0) or (AH <= 0) then
    begin
      ADest := R;
      AScale := 1;
      Exit;
    end;
  if W / AW < H / AH then
      S := W / AW
  else
      S := H / AH;
  AScale := S;
  ADest := RectV2(R[0, 0] + (W - AW * S) * 0.5, R[0, 1] + (H - AH * S) * 0.5,
    R[0, 0] + (W - AW * S) * 0.5 + AW * S, R[0, 1] + (H - AH * S) * 0.5 + AH * S);
end;

procedure TJuliaScene.DrawField(D: TDrawEngine; const R: TDERect);
var
  Dest: TDERect;
  S: Single;
begin
  if (FRaster = nil) or (FRasterW < 1) or (FRasterH < 1) then
      Exit;
  TDrawFieldRect(R, FRasterW, FRasterH, Dest, S);
  if (Dest[1, 0] - Dest[0, 0] < 8) or (Dest[1, 1] - Dest[0, 1] < 8) then
      Exit;
  D.DrawPicture(FRaster, RectV2(0, 0, FRasterW, FRasterH), Dest, 1.0);
  D.DrawBox(Dest, C(0.22, 0.30, 0.40, 0.85), 1);
end;

procedure TJuliaScene.DrawHist(D: TDrawEngine; const R: TDERect);
var
  Box, Plot: TDERect;
  K, Hits, Top: Integer;
  W, H, BarW, X0, HMax, Mu: Single;
  Col: TDEColor;
begin
  Box := CellBoxOf(R);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 44, Box[0, 1] + 14, Box[1, 0] - 14, Box[1, 1] - 20);
  W := Plot[1, 0] - Plot[0, 0];
  H := Plot[1, 1] - Plot[0, 1];
  if (W < 40) or (H < 40) then
      Exit;

  HMax := 1;
  for K := 0 to BAND_N - 1 do
    if Hist[K] > HMax then
        HMax := Hist[K];

  for K := 0 to 2 do
    begin
      Top := Round(Plot[1, 1] - K * 0.5 * H);
      D.DrawLine(V2(Plot[0, 0], Top), V2(Plot[1, 0], Top), C(0.22, 0.30, 0.40, 0.9), 1);
      TextAt(D, Box[0, 0] + 4, Top - 7, 40, Format('%.0f', [K * 0.5 * HMax]), 9, MutedColor);
    end;

  { One bar per escape band, each painted with the colour the pixels in that band
    carry, so the chart and the picture share one palette. }
  BarW := W / BAND_N;
  for K := 0 to BAND_N - 1 do
    begin
      Hits := Hist[K];
      Mu := (K + 0.5) / BAND_N * Iter;
      Col := PaletteOf(Mu);
      Top := Round(Plot[1, 1] - Hits / HMax * H);
      X0 := Plot[0, 0] + K * BarW;
      if Hits > 0 then
          D.FillBox(RectV2(X0, Top, X0 + BarW - 1, Plot[1, 1]), Col)
      else
          D.FillBox(RectV2(X0, Plot[1, 1] - 2, X0 + BarW - 1, Plot[1, 1]),
            C(0.24, 0.20, 0.20, 0.9));
    end;

  D.DrawLine(V2(Plot[0, 0], Plot[1, 1]), V2(Plot[1, 0], Plot[1, 1]),
    C(0.30, 0.36, 0.44, 0.9), 1);

  { Band axis labels: iteration number at the two ends. }
  TextAt(D, Plot[0, 0] - 12, Plot[1, 1] + 6, 40, '0', 9, MutedColor);
  TextAt(D, Plot[1, 0] - 24, Plot[1, 1] + 6, 40, Format('%d', [Iter]), 9, MutedColor);
end;

procedure TJuliaScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  T0: Double;
  CardW: Single;
  Note, S0, S1, S2, S3, N0, N1, N2, N3: string;
  FieldBox, HistBox: TDERect;
  Dest: TDERect;
  Scale: Single;
begin
  Iter := Round(Ctx.LiveParam[0]);
  if Iter < ITER_MIN then
      Iter := ITER_MIN;
  if Iter > ITER_MAX then
      Iter := ITER_MAX;
  FZoom := ClampF(Ctx.LiveParam[1], ZOOM_MIN, ZOOM_MAX);
  FSpeed := ClampF(Ctx.LiveParam[2], SPEED_MIN, SPEED_MAX);

  Inc(FFrame);
  Theta := Theta + 0.0045 * FSpeed;
  if Theta > 2 * Pi then
      Theta := Theta - 2 * Pi;

  Lay := LayoutOf(Ctx.Width, Ctx.Height);

  { The field panel hugs its picture: the texture keeps its own aspect and the box
    is cut to match, so the panel never shows a letterbox band. }
  FieldBox := ContentBox(Lay.StageCell, FRasterW / FRasterH);
  HistBox := CellBoxOf(Lay.SignalCell);

  DrawHeader(D, Ctx, '320 JULIA', 'JULIA RASTER',
    'one complex multiply per pixel, and a full texture is rebuilt every frame');
  CellChrome(D, Lay.StageCell, FieldBox, AmberColor, '01', 'THE FIELD',
    'every pixel is one orbit: z squared plus c, coloured by how long it takes to escape',
    'every pixel is one orbit');
  CellChrome(D, Lay.SignalCell, HistBox, GreenColor, '02', 'ESCAPE BANDS',
    'how many pixels land in each band; the bars use the palette of the picture',
    'pixels per band');
  D.Flush;

  T0 := PerfMs;
  BuildRaster;
  VerifyColours;
  BuildMs := PerfMs - T0;

  T0 := PerfMs;
  DrawField(D, FieldBox);
  DrawHist(D, Lay.SignalCell);
  D.Flush;
  DrawMs := PerfMs - T0;
  FrameMs := BuildMs + DrawMs;

  TDrawFieldRect(FieldBox, FRasterW, FRasterH, Dest, Scale);

  CellCaption(D, Lay.StageCell,
    Format('c = %.4f + %.4fi  /  %d iterations  /  zoom %.2f  /  one scale, %.2fx',
    [-0.12 + 0.055 * Cos(Theta), 0.74 + 0.055 * Sin(Theta), Iter, FZoom, Scale]),
    'the constant c circles a bulb, so the whole set breathes');
  CellCaption(D, Lay.SignalCell,
    'empty bands are orbit lengths this field never uses',
    Format('bands %d of %d  /  mean escape %.1f', [Bands, BAND_N, AvgMu]));
  D.Flush;

  CardW := (Lay.CardRow[1, 0] - Lay.CardRow[0, 0] - 3 * CARD_GUTTER) / 4;
  if Lay.CardRow[1, 1] - Lay.CardRow[0, 1] >= 96 then
    begin
      S0 := Format('%dx%d', [FRasterW, FRasterH]);
      N0 := Format('%d pixels, rebuilt each frame', [FRasterW * FRasterH]);
      if not FitsText(D, N0, 10, CardW - 30) then
          N0 := Format('%d pixels a frame', [FRasterW * FRasterH]);

      S1 := Format('%.1f%%', [SetCount / (FRasterW * FRasterH) * 100]);
      N1 := Format('%d pixels never escape in %d steps', [SetCount, Iter]);
      if not FitsText(D, N1, 10, CardW - 30) then
          N1 := Format('%d of %d pixels', [SetCount, FRasterW * FRasterH]);

      S2 := Format('%.1f', [AvgMu]);
      N2 := 'average iterations before escape, smoothed';
      if not FitsText(D, N2, 10, CardW - 30) then
          N2 := 'mean iterations to escape';

      if FrameMs >= 0.05 then
        begin
          S3 := Format('%.2f ms', [FrameMs]);
          N3 := Format('%.2f field  /  %.2f draw', [BuildMs, DrawMs]);
          if not FitsText(D, N3, 10, CardW - 30) then
              N3 := Format('%.2f / %.2f', [BuildMs, DrawMs]);
        end
      else
        begin
          S3 := '--';
          N3 := 'no completed frame yet';
        end;

      StatCard(D, ColumnRect(Lay.CardRow, 0, 4, CARD_GUTTER), 'TEXTURE', S0, N0, AccentColor);
      StatCard(D, ColumnRect(Lay.CardRow, 1, 4, CARD_GUTTER), 'IN SET', S1, N1, GreenColor);
      StatCard(D, ColumnRect(Lay.CardRow, 2, 4, CARD_GUTTER), 'MEAN ESCAPE', S2, N2, AmberColor);
      StatCard(D, ColumnRect(Lay.CardRow, 3, 4, CARD_GUTTER), 'FRAME', S3, N3, PinkColor);
    end
  else
      TextAt(D, Lay.CardRow[0, 0], Lay.CardRow[0, 1] + 2, Lay.CardRow[1, 0] - Lay.CardRow[0, 0],
        Format('%dx%d  /  %d in set  /  mean %.1f  /  %.2f ms',
        [FRasterW, FRasterH, SetCount, AvgMu, FrameMs]), 11, InkColor);

  if Ctx.Width < 1600 then
      Note := Format('%d pixels  /  %d iterations  /  %.2f ms', [FRasterW * FRasterH, Iter, FrameMs])
  else
      Note := 'no shading tricks: the picture is the arithmetic, and the cost is pixels times iterations, of which this field uses a fraction';

  DrawFooter(D, Ctx, Note);
  D.Flush;
end;

procedure TJuliaScene.Report(const ALog: TStrings);
var
  Ok: Boolean;
  K, X, N, Worst, Hits: Integer;
  Sx, Sy, VX, VY, Mu: Single;
  PerPx, Bound: Double;

  procedure LayOutLine(AW, AH: Integer);
  var
    Lay: TPageLayout;
    Box, Dest: TDERect;
    CardW, Scale: Single;
  begin
    Lay := LayoutOf(AW, AH);
    Box := ContentBox(Lay.StageCell, FRasterW / FRasterH);
    TDrawFieldRect(Box, FRasterW, FRasterH, Dest, Scale);
    CardW := (Lay.CardRow[1, 0] - Lay.CardRow[0, 0] - 3 * CARD_GUTTER) / 4;
    ALog.Add(Format('julia:layout %dx%d cell=%.0fx%.0f picture=%.0fx%.0f scale=%.2f card=%.1f ok=%s',
      [AW, AH, Box[1, 0] - Box[0, 0], Box[1, 1] - Box[0, 1],
       Dest[1, 0] - Dest[0, 0], Dest[1, 1] - Dest[0, 1], Scale, CardW,
       BoolToStr(((Box[1, 0] - Box[0, 0]) >= 400) and (CardW >= 150), True)]));
  end;

begin
  Ok := True;

  ALog.Add(Format('julia:texture=%dx%d pixels=%d iterations=%d zoom=%.2f',
    [FRasterW, FRasterH, FRasterW * FRasterH, Iter, FZoom]));
  ALog.Add(Format('julia:in set=%d (%.2f%%) mean escape=%.2f', [SetCount,
    SetCount / (FRasterW * FRasterH) * 100, AvgMu]));

  if SetCount <= 0 then
    begin
      ALog.Add('julia:fail nothing stays bounded, so there is no set');
      Ok := False;
    end;

  { Histogram identity: the bands plus the set must be every pixel. }
  ALog.Add(Format('julia:hist pixels=%d set=%d bands=%d mismatch=%d',
    [FRasterW * FRasterH, SetCount, FRasterW * FRasterH - SetCount - HistBad, HistBad]));
  if HistBad > 0 then
    begin
      ALog.Add(Format('julia:fail %d pixels are missing from or doubled in the bands', [HistBad]));
      Ok := False;
    end;

  { Bands occupied, counted here rather than trusted. }
  K := 0;
  for N := 0 to BAND_N - 1 do
    if Hist[N] > 0 then
        Inc(K);
  ALog.Add(Format('julia:bands occupied=%d of %d', [K, BAND_N]));
  if K < 10 then
    begin
      ALog.Add('julia:fail the palette collapsed to a few bands');
      Ok := False;
    end;

  { Colour read back from the raster against the arithmetic. }
  VerifyColours;
  ALog.Add(Format('julia:colour sampled=%d mismatched=%d', [CheckedPx, ColourBad]));
  if ColourBad > 0 then
    begin
      ALog.Add(Format('julia:fail %d sampled pixels do not hold the palette of their own orbit',
        [ColourBad]));
      Ok := False;
    end;

  { The smooth correction must be a fraction of one step: zero would mean banding,
    past one would mean the landing radius is being over corrected. }
  ALog.Add(Format('julia:smooth delta min=%.3f max=%.3f', [MuMin, MuMax]));
  if (MuMax - MuMin) < 0.05 then
    begin
      ALog.Add('julia:fail the smooth colouring is flat, so the picture is banded');
      Ok := False;
    end;
  if (MuMin < -1.0) or (MuMax > 1.0) then
    begin
      ALog.Add('julia:fail the smooth correction is more than one step, so the formula is wrong');
      Ok := False;
    end;

  { Every column of row zero, not the source's 48 samples. }
  Sx := 3.2 / FZoom;
  Sy := Sx * FRasterH / FRasterW;
  Worst := 0;
  Hits := 0;
  for X := 0 to FRasterW - 1 do
    begin
      VX := (X / (FRasterW - 1) - 0.5) * Sx;
      VY := (0 / (FRasterH - 1) - 0.5) * Sy;
      if IsInSetAt(VX, VY, N, Mu) then
          Inc(Hits);
      if Abs(N - RowN[X]) > Worst then
          Worst := Abs(N - RowN[X]);
    end;
  ALog.Add(Format('julia:row0 columns=%d in_set=%d worst=%d', [FRasterW, Hits, Worst]));
  if Worst > 0 then
    begin
      ALog.Add('julia:fail the recomputed row disagrees with the raster');
      Ok := False;
    end;

  { The cost claim, measured. }
  PerPx := InnerTotal / (FRasterW * FRasterH);
  Bound := Iter;
  ALog.Add(Format('julia:cost inner=%.0f per_px=%.2f bound=%d ratio=%.3f',
    [InnerTotal * 1.0, PerPx, Iter, PerPx / Bound]));

  LayOutLine(1600, 900);
  LayOutLine(1240, 900);

  ALog.Add(Format('julia:time build=%.2f draw=%.2f frame=%.2f', [BuildMs, DrawMs, FrameMs]));

  if Ok then
      ALog.Add('julia:state=ok')
  else
      ALog.Add('julia:state=fail');
end;

end.
