unit MotionDemo.Kit;

{
  SHARED GEOMETRY, COLOUR AND MATHS FOR THE LAB SERIES (299 .. 308)
  ================================================================

  Every lab page has the same skeleton: one wide stage cell for the picture,
  one signal cell for a chart, one row of reading cards, and the page chrome
  that MotionDemo.Chrome already draws.  That skeleton, plus the handful of
  small functions the labs share (a heat ramp, an HSV conversion, value noise
  and fbm, a polyline, a raster upload), lives here so that a lab unit is only
  its algorithm and its readings.

  Nothing in this unit allocates a texture or keeps state: every routine is a
  pure function of its arguments, which keeps the ten labs independent of each
  other and of the order they are built in.
}

interface

uses
  System.SysUtils,
  System.Math,
  System.Types,
  System.Classes,
  Z.Core,
  Z.Geometry2D,
  Z.MemoryRaster,
  Z.DrawEngine,
  Z.DrawEngine.FMX,
  MotionDemo.Chrome;

const
  KIT_GUTTER = 20;
  KIT_CELL_INSET = 48;
  KIT_TITLE_H = 54;
  KIT_CAPTION_H = 58;
  KIT_STAGE_FRACTION = 0.615;

type
  { Four bands of the page: the stage, the signal, and the card row.  Content
    is the whole authoring area, kept so a lab can put a caption under a cell. }
  TLabLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

function LabLayout(const AW, AH: Integer): TLabLayout;
function CellBoxOf(const Rc: TDERect): TDERect;

{ Stage or signal cell: background, accent edge, number, title, note line and
  the dark plot box the picture or chart is drawn into. }
procedure CellChrome(D: TDrawEngine; const Rc: TDERect; Accent: TDEColor;
  const ANum, ATitle, ANote: string);

{ Blue to red ramp over 0..1: the labs colour a scalar with it so a number on
  the page and the colour in the picture always agree. }
function Heat(const T: Single): TDEColor;
function Hsv(const H, S, V: Single; const A: Single = 1.0): TDEColor;

{ Integer hash in 0..1.  Deterministic on every machine, so two runs of the
  same exe are bit identical and a capture can be compared with a live frame. }
function HashF(const N: Integer): Single; overload;
function HashF(const N, M: Integer): Single; overload;

{ Value noise on the integer lattice with a smoothstep between the corners,
  and four octaves of it.  Range 0..1. }
function VNoise(const X, Y: Single): Single;
function Fbm(const X, Y: Single; const Oct: Integer): Single;

{ A polyline: one DrawLine per segment, so a trail of five points is four
  commands and not one texture and one blend. }
procedure Stroke(D: TDrawEngine; const Pts: TArrayVec2; const Color: TDEColor;
  const W: Single = 1.0);

{ A raster to a drawable texture, alpha premultiplied the way the FMX path
  composites.  The caller owns the result. }
function UploadRaster(const R: TRaster): TDETexture_FMX;

function ClampF(const V, Lo, Hi: Single): Single;

implementation

function ClampF(const V, Lo, Hi: Single): Single;
begin
  if V < Lo then
      Result := Lo
  else if V > Hi then
      Result := Hi
  else
      Result := V;
end;

function LabLayout(const AW, AH: Integer): TLabLayout;
var
  Top, StageW: Single;
begin
  Result.Content := RectV2(62, 218, AW - 62, AH - 74);
  Top := Round((Result.Content[1, 1] - Result.Content[0, 1]) * 0.70);
  StageW := (Result.Content[1, 0] - Result.Content[0, 0] - KIT_GUTTER) *
    KIT_STAGE_FRACTION;

  Result.StageCell := RectV2(Result.Content[0, 0], Result.Content[0, 1],
    Result.Content[0, 0] + StageW, Result.Content[0, 1] + Top);
  Result.SignalCell := RectV2(Result.StageCell[1, 0] + KIT_GUTTER,
    Result.Content[0, 1], Result.Content[1, 0], Result.Content[0, 1] + Top);
  Result.CardRow := RectV2(Result.Content[0, 0], Result.StageCell[1, 1] +
    KIT_GUTTER, Result.Content[1, 0], Result.Content[1, 1]);
end;

function CellBoxOf(const Rc: TDERect): TDERect;
begin
  Result := RectV2(Rc[0, 0] + KIT_CELL_INSET * 0.5, Rc[0, 1] + KIT_TITLE_H,
    Rc[1, 0] - KIT_CELL_INSET * 0.5, Rc[1, 1] - KIT_CAPTION_H);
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

function Hsv(const H, S, V: Single; const A: Single): TDEColor;
var
  Hh, F, P, Q, T: Single;
  I: Integer;
begin
  Hh := Frac(Abs(H)) * 6;
  I := Trunc(Hh);
  F := Hh - I;
  P := V * (1 - S);
  Q := V * (1 - S * F);
  T := V * (1 - S * (1 - F));
  case I mod 6 of
    0: Result := C(V, T, P, A);
    1: Result := C(Q, V, P, A);
    2: Result := C(P, V, T, A);
    3: Result := C(P, Q, V, A);
    4: Result := C(T, P, V, A);
  else
    Result := C(V, P, Q, A);
  end;
end;

function Heat(const T: Single): TDEColor;
const
  STOPS: array [0 .. 4] of Single = (0.0, 0.30, 0.55, 0.78, 1.0);
  RAMP: array [0 .. 4, 0 .. 2] of Single = (
    (0.16, 0.36, 0.96), (0.14, 0.82, 0.90), (0.30, 0.90, 0.42),
    (0.98, 0.84, 0.24), (0.96, 0.30, 0.26));
var
  V, U: Single;
  I: Integer;
begin
  V := ClampF(T, 0, 1);
  for I := 0 to 3 do
    if V <= STOPS[I + 1] then
      begin
        U := (V - STOPS[I]) / (STOPS[I + 1] - STOPS[I]);
        Result := C(RAMP[I, 0] + (RAMP[I + 1, 0] - RAMP[I, 0]) * U,
          RAMP[I, 1] + (RAMP[I + 1, 1] - RAMP[I, 1]) * U,
          RAMP[I, 2] + (RAMP[I + 1, 2] - RAMP[I, 2]) * U, 1.0);
        Exit;
      end;
  Result := C(RAMP[4, 0], RAMP[4, 1], RAMP[4, 2], 1.0);
end;

function HashF(const N: Integer): Single;
var
  H: UInt32;
begin
  H := UInt32(N) * 2654435761;
  H := H xor (H shr 15);
  H := H * 2246822519;
  H := H xor (H shr 13);
  Result := (H and $FFFFFF) / $1000000;
end;

function HashF(const N, M: Integer): Single;
begin
  Result := HashF(N * 73856093 xor M * 19349663);
end;

function VNoise(const X, Y: Single): Single;
var
  IX, IY: Integer;
  FX, FY, SX, SY, A, B, Cc, D: Single;
begin
  IX := Floor(X);
  IY := Floor(Y);
  FX := X - IX;
  FY := Y - IY;
  SX := FX * FX * (3 - 2 * FX);
  SY := FY * FY * (3 - 2 * FY);
  A := HashF(IX, IY);
  B := HashF(IX + 1, IY);
  Cc := HashF(IX, IY + 1);
  D := HashF(IX + 1, IY + 1);
  Result := (A + (B - A) * SX) + ((Cc + (D - Cc) * SX) - (A + (B - A) * SX)) * SY;
end;

function Fbm(const X, Y: Single; const Oct: Integer): Single;
var
  I: Integer;
  A, F, Sum, Norm: Single;
begin
  Sum := 0;
  Norm := 0;
  A := 0.5;
  F := 1;
  for I := 0 to Oct - 1 do
    begin
      Sum := Sum + VNoise(X * F, Y * F) * A;
      Norm := Norm + A;
      A := A * 0.5;
      F := F * 2.03;
    end;
  if Norm > 0 then
      Result := Sum / Norm
  else
      Result := 0;
end;

procedure Stroke(D: TDrawEngine; const Pts: TArrayVec2; const Color: TDEColor;
  const W: Single);
var
  I: Integer;
begin
  for I := 1 to High(Pts) do
      D.DrawLine(Pts[I - 1], Pts[I], Color, W);
end;

function UploadRaster(const R: TRaster): TDETexture_FMX;
var
  T: TDETexture_FMX;
  X, Y: Integer;
  Src, Dst: PRColor;
  CE: TRColorEntry;
begin
  Result := nil;
  if (R = nil) or (R.Width <= 0) or (R.Height <= 0) then
      Exit;
  T := TDETexture_FMX.Create;
  T.SetSize(R.Width, R.Height, RColor(0, 0, 0, 0));
  T.DrawMode := dmBlend;
  T.Total := 1;
  T.Column := 1;
  for Y := 0 to R.Height - 1 do
    begin
      Src := R.PixelPtr[0, Y];
      Dst := T.PixelPtr[0, Y];
      for X := 0 to R.Width - 1 do
        begin
          CE := TRColorEntry(Src^);
          Dst^ := RColor(CE.R * CE.A div 255, CE.G * CE.A div 255,
            CE.B * CE.A div 255, CE.A);
          Inc(Src);
          Inc(Dst);
        end;
    end;
  Result := T;
end;

end.
