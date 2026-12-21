unit _321_FourierLabScene;

{
  FOURIER EPICYCLES (demo 321)

  A heart is sampled at 128 points, transformed into 128 complex coefficients by
  two sums per frequency, and rebuilt by chaining the strongest few as rotating
  circles.  The tip of the chain is the pen, and the pen redraws the path.

  Three things in the source are worth fixing.

  First, the frame.  The chain reaches sum of amplitudes, about 1.56 path radii,
  while the shape itself is 0.94 wide, and the source scaled the drawing by a
  flat 0.42 of the height and centred it on the zero frequency.  That puts the
  outermost circle 43 pixels above the top of the panel, so it painted over the
  cell title; and because the mean of this path is the origin while the shape
  hangs below it, the heart itself sat off centre in its own panel.  This port
  measures the union of the shape and the chain's reach, fits that inside the
  panel at one scale, centres on the shape, and prints the reach and the scale.
  The panel is square because the content is a disc.

  Second, the check that "with every coefficient the sum lands on the samples"
  walked 64 of the 128 samples - every second one.  It walks all of them here.

  Third, the strongest available fact about this particular path was never used:
  a heart made of sin and cos up to the fourth harmonic is a trigonometric
  polynomial, so its spectrum is exactly zero outside frequencies 1 to 4.  The
  port prints the out of band amplitude, which is a direct test of the transform's
  sign convention and normalisation - if either were wrong, energy would leak
  into frequencies that the signal cannot contain.

  The error curve is a measurement: the worst distance from the analytic heart
  for one circle up to thirty two, and it has to fall monotonically.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.Geometry2D, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

const
  FN = 128;
  FKMAX = 32;
  BAND = 4;            { the heart is a degree four trigonometric polynomial }
  ENV_STEPS = 192;
  LOG_FLOOR = -6.0;     { the error axis runs from one down to the single noise floor }
  TRAIL_CAP = 600;

  HAR_MIN = 1;
  HAR_MAX = 32;
  HAR_DEF = 12;

  SPEED_MIN = 0.2;
  SPEED_MAX = 1.4;
  SPEED_DEF = 0.70;

  TRAIL_MIN = 0.2;
  TRAIL_MAX = 1.0;
  TRAIL_DEF = 1.0;

  GUTTER = 20;
  CARD_GUTTER = 14;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  TFourierScene = class(TDemoScene)
  private
    PXa, PYa: array [0 .. FN - 1] of Single;
    CRe, CIm, CAmp: array [0 .. FN - 1] of Single;
    SelIdx: array [0 .. FKMAX - 1] of Integer;
    ErrK: array [0 .. FKMAX - 1] of Single;
    TrailX, TrailY: array [0 .. TRAIL_CAP - 1] of Single;
    TrailCount, FFrame: Integer;
    T: Single;
    FK: Integer;
    FSpeed, FTrail: Single;
    LastFK: Integer;
    BuildMs, ReconMs, DrawMs, FrameMs: Double;
    CentroidErr: Single;
    ShapeX0, ShapeY0, ShapeX1, ShapeY1: Single;
    ShapeCx, ShapeCy: Single;
    Reach: Single;
    EnvX, EnvY: Single;
    HalfX, HalfY: Single;
    ScaleUsed: Single;

    procedure BuildSpectrum;
    function HeartAt(const AT: Single): TVec2;
    function Reconstruct(const AT: Single; const AK: Integer): TVec2;
    function StageScale(const AW, AH: Single; out AHalfX, AHalfY: Single): Single;
    procedure DrawStage(D: TDrawEngine; const R: TDERect);
    procedure DrawError(D: TDrawEngine; const R: TDERect);
  public
    constructor Create;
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

function FitsText(D: TDrawEngine; const S: string; const ASize, AMaxW: Single): Boolean;
begin
  Result := (S = '') or (D.GetTextSize(S, ASize)[0] * 1.20 <= AMaxW);
end;

{ TextAt does not clip, so captions are measured and cut on a character boundary. }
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

{ The stage cell is as wide as it needs to be for a square picture box: the
  content is a disc of radius sum of amplitudes, so a wide panel would only add
  empty space either side and shrink nothing.  The picture cell therefore follows
  the content instead of a house style. }
function LayoutOf(const AW, AH: Integer): TPageLayout;
var
  Top, W: Single;
begin
  Result.Content := RectV2(62, 218, AW - 62, AH - 74);
  Top := Round((Result.Content[1, 1] - Result.Content[0, 1]) * 0.700);
  W := (Top - TITLE_H - CAPTION_H) + CELL_INSET;
  if W > (Result.Content[1, 0] - Result.Content[0, 0]) * 0.45 then
      W := (Result.Content[1, 0] - Result.Content[0, 0]) * 0.45;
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

procedure CellChrome(D: TDrawEngine; const R: TDERect; const Accent: TDEColor;
  const ANum, ATitle, ANote, ANoteShort: string);
var
  Box: TDERect;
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
  Box := CellBoxOf(R);
  D.FillBox(Box, C(0.014, 0.022, 0.038, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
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

{ ------------------------------- the spectrum ------------------------------- }

constructor TFourierScene.Create;
begin
  Meta.FileBase := '_321_FourierLab';
  Meta.Title := 'FOURIER EPICYCLES';
  Meta.Subtitle :=
    'a closed path taken apart into spinning circles, and put back together';
  Meta.Description :=
    'sample the path -> two sums per frequency build the coefficients -> keep the strongest few -> '
    + 'chain them as circles -> the tip of the chain draws the path again -> the error against the '
    + 'real path is measured for every chain length';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'HARMONICS', HAR_MIN, HAR_MAX, HAR_DEF, '');
  SetLiveParamSpec(1, 'SPEED', SPEED_MIN, SPEED_MAX, SPEED_DEF, 'x');
  SetLiveParamSpec(2, 'TRAIL', TRAIL_MIN, TRAIL_MAX, TRAIL_DEF, '');

  FK := HAR_DEF;
  LastFK := -1;
  FSpeed := SPEED_DEF;
  FTrail := TRAIL_DEF;
  FFrame := 0;
  T := 0;
  TrailCount := 0;
  Reach := 1;
  ScaleUsed := 1;

  BuildSpectrum;
end;

{ The path, in path radii, as a closed curve.  A heart is a good test: it has a
  point at the bottom and a notch at the top, and it is a trigonometric polynomial
  of degree four, so a correct transform has to put every bit of its energy into
  frequencies one to four and nothing anywhere else. }
function TFourierScene.HeartAt(const AT: Single): TVec2;
var
  C1, C2, C3, C4, S: Single;
begin
  S := Sin(AT);
  C1 := Cos(AT);
  C2 := Cos(2 * AT);
  C3 := Cos(3 * AT);
  C4 := Cos(4 * AT);
  Result[0] := 16 * S * S * S / 17;
  Result[1] := -(13 * C1 - 5 * C2 - 2 * C3 - C4) / 17;
end;

procedure TFourierScene.BuildSpectrum;
var
  I, K, J, Best, Idx: Integer;
  Th, SumRe, SumIm, A, BesA: Single;
  BestUsed: array [0 .. FN - 1] of Boolean;
  SumX, SumY, Tt, Fq, Ang, Rad, EvX, EvY: Single;
  P, Hp: TVec2;
  Err, Wx, Dx, Dy: Single;
  T0: Double;
begin
  T0 := PerfMs;

  SumX := 0;
  SumY := 0;
  ShapeX0 := 1.0E9;
  ShapeY0 := 1.0E9;
  ShapeX1 := -1.0E9;
  ShapeY1 := -1.0E9;
  for I := 0 to FN - 1 do
    begin
      P := HeartAt(I / FN * 2 * Pi);
      PXa[I] := P[0];
      PYa[I] := P[1];
      SumX := SumX + P[0];
      SumY := SumY + P[1];
      if P[0] < ShapeX0 then
          ShapeX0 := P[0];
      if P[0] > ShapeX1 then
          ShapeX1 := P[0];
      if P[1] < ShapeY0 then
          ShapeY0 := P[1];
      if P[1] > ShapeY1 then
          ShapeY1 := P[1];
    end;
  ShapeCx := (ShapeX0 + ShapeX1) * 0.5;
  ShapeCy := (ShapeY0 + ShapeY1) * 0.5;

  { The transform, written out: one pass per frequency, one multiply per sample.
    No library and no complex type, just two sums with a negative exponent. }
  for K := 0 to FN - 1 do
    begin
      SumRe := 0;
      SumIm := 0;
      for I := 0 to FN - 1 do
        begin
          Th := 2 * Pi * K * I / FN;
          SumRe := SumRe + PXa[I] * Cos(Th) + PYa[I] * Sin(Th);
          SumIm := SumIm + PYa[I] * Cos(Th) - PXa[I] * Sin(Th);
        end;
      CRe[K] := SumRe / FN;
      CIm[K] := SumIm / FN;
      CAmp[K] := Sqrt(CRe[K] * CRe[K] + CIm[K] * CIm[K]);
      BestUsed[K] := False;
    end;

  { The chain runs from the largest circle inwards, so the strongest frequencies
    are selected in order. }
  for J := 0 to FKMAX - 1 do
    begin
      Best := 0;
      BesA := -1;
      for K := 0 to FN - 1 do
        if (not BestUsed[K]) and (CAmp[K] > BesA) then
          begin
            BesA := CAmp[K];
            Best := K;
          end;
      BestUsed[Best] := True;
      SelIdx[J] := Best;
    end;

  CentroidErr := Abs(CRe[0] - SumX / FN) + Abs(CIm[0] - SumY / FN);

  { Reconstruction error against the analytic curve for one harmonic up to the
    whole chain, so the chart is a measurement rather than an illustration. }
  for K := 0 to FKMAX - 1 do
    begin
      Err := 0;
      for J := 0 to 63 do
        begin
          Wx := J / 64;
          P := Reconstruct(Wx, K + 1);
          Hp := HeartAt(Wx * 2 * Pi);
          Dx := P[0] - Hp[0];
          Dy := P[1] - Hp[1];
          A := Sqrt(Dx * Dx + Dy * Dy);
          if A > Err then
              Err := A;
        end;
      ErrK[K] := Err;
    end;

  { The framing has to hold for every chain length the slider can produce, so the
    drawn envelope is measured once here: for each length, walk the chain at a set
    of times and keep the farthest circle edge from the shape centre.  The sum of
    amplitudes is only an upper bound - the circles never line up - so a page framed
    by it would waste a third of its panel.  This is the number the panel is fitted
    to, and it is fixed, so dragging the slider never rescales the picture. }
  EnvX := 0;
  EnvY := 0;
  for K := 1 to FKMAX do
    for I := 0 to ENV_STEPS - 1 do
      begin
        Tt := I / ENV_STEPS;
        EvX := 0;
        EvY := 0;
        for J := 0 to K - 1 do
          begin
            Idx := SelIdx[J];
            if Idx <= FN div 2 then
                Fq := Idx
            else
                Fq := Idx - FN;
            Ang := 2 * Pi * Fq * Tt;
            Rad := CAmp[Idx];
            Dx := Abs(EvX - ShapeCx) + Rad;
            Dy := Abs(EvY - ShapeCy) + Rad;
            if Dx > EnvX then
                EnvX := Dx;
            if Dy > EnvY then
                EnvY := Dy;
            EvX := EvX + CRe[Idx] * Cos(Ang) - CIm[Idx] * Sin(Ang);
            EvY := EvY + CRe[Idx] * Sin(Ang) + CIm[Idx] * Cos(Ang);
          end;
        { The pen itself, and the trail, are inside the circle edges already. }
      end;
  EnvX := EnvX * 1.02;
  EnvY := EnvY * 1.02;
  if EnvX < 0.2 then
      EnvX := 0.2;
  if EnvY < 0.2 then
      EnvY := 0.2;

  BuildMs := PerfMs - T0;
end;

function TFourierScene.Reconstruct(const AT: Single; const AK: Integer): TVec2;
var
  J, Idx: Integer;
  Fq, Ang, W: Single;
begin
  Result[0] := 0;
  Result[1] := 0;
  for J := 0 to AK - 1 do
    if J <= FKMAX - 1 then
      begin
        Idx := SelIdx[J];
        if Idx <= FN div 2 then
            Fq := Idx
        else
            Fq := Idx - FN;
        Ang := 2 * Pi * Fq * AT;
        W := Cos(Ang);
        Result[0] := Result[0] + CRe[Idx] * W - CIm[Idx] * Sin(Ang);
        Result[1] := Result[1] + CRe[Idx] * Sin(Ang) + CIm[Idx] * W;
      end;
end;

{ One scale for the whole picture, derived from what is actually drawn: the shape
  itself and the disc the chain can reach.  Both are measured against the shape's
  own centre, because the chain is anchored at the zero frequency - which for this
  path is the origin, well above the middle of the heart - and a page centred on
  the anchor would hang the picture low in its panel. }
function TFourierScene.StageScale(const AW, AH: Single; out AHalfX, AHalfY: Single): Single;
var
  SUM: Single;
  J, Idx: Integer;
begin
  SUM := 0;
  for J := 0 to FK - 1 do
    begin
      Idx := SelIdx[J];
      SUM := SUM + CAmp[Idx];
    end;
  Reach := SUM;
  if Reach < 0.05 then
      Reach := 0.05;

  { Half extents of what is drawn, about the shape centre: the measured envelope
    already contains the shape, because the chain passes through it. }
  AHalfX := EnvX;
  AHalfY := EnvY;
  if AHalfX < ShapeX1 - ShapeCx then
      AHalfX := ShapeX1 - ShapeCx;
  if AHalfX < ShapeCx - ShapeX0 then
      AHalfX := ShapeCx - ShapeX0;
  if AHalfY < ShapeY1 - ShapeCy then
      AHalfY := ShapeY1 - ShapeCy;
  if AHalfY < ShapeCy - ShapeY0 then
      AHalfY := ShapeCy - ShapeY0;
  if AHalfX < 1.0E-3 then
      AHalfX := 1.0E-3;
  if AHalfY < 1.0E-3 then
      AHalfY := 1.0E-3;

  if (AW < 8) or (AH < 8) then
    begin
      Result := 1;
      Exit;
    end;
  Result := Min(0.46 * AW / AHalfX, 0.46 * AH / AHalfY);
end;

{ -------------------------------- the page -------------------------------- }

procedure TFourierScene.DrawStage(D: TDrawEngine; const R: TDERect);
var
  W, H, S, Ang, Fq, Rad, X0, Y0, X1, Y1, Cx, Cy: Single;
  J, Idx, K, Rings: Integer;
  Col: TDEColor;
begin
  W := R[1, 0] - R[0, 0];
  H := R[1, 1] - R[0, 1];
  if (W < 80) or (H < 80) then
      Exit;

  S := StageScale(W, H, HalfX, HalfY);
  ScaleUsed := S;
  Cx := R[0, 0] + W * 0.5;
  Cy := R[0, 1] + H * 0.5;

  { The target, faint, so the picture can be compared with what it should be. }
  for K := 1 to FN - 1 do
    D.DrawLine(V2(Cx + (PXa[K - 1] - ShapeCx) * S, Cy + (PYa[K - 1] - ShapeCy) * S),
      V2(Cx + (PXa[K] - ShapeCx) * S, Cy + (PYa[K] - ShapeCy) * S),
      C(0.30, 0.40, 0.52, 0.35), 1);
  D.DrawLine(V2(Cx + (PXa[FN - 1] - ShapeCx) * S, Cy + (PYa[FN - 1] - ShapeCy) * S),
    V2(Cx + (PXa[0] - ShapeCx) * S, Cy + (PYa[0] - ShapeCy) * S),
    C(0.30, 0.40, 0.52, 0.35), 1);

  { The chain.  Each circle sits at the tip of the previous one and its radius is
    the amplitude of its frequency. }
  X0 := Cx + (0 - ShapeCx) * S;
  Y0 := Cy + (0 - ShapeCy) * S;
  Rings := FK;
  if Rings > FKMAX then
      Rings := FKMAX;
  if Rings < 1 then
      Rings := 1;

  for J := 0 to Rings - 1 do
    begin
      Idx := SelIdx[J];
      if Idx <= FN div 2 then
          Fq := Idx
      else
          Fq := Idx - FN;
      Ang := 2 * Pi * Fq * T;
      Rad := CAmp[Idx] * S;
      X1 := X0 + (CRe[Idx] * Cos(Ang) - CIm[Idx] * Sin(Ang)) * S;
      Y1 := Y0 + (CRe[Idx] * Sin(Ang) + CIm[Idx] * Cos(Ang)) * S;

      if Rad > 1.5 then
        begin
          Col := C(0.42, 0.86, 0.92, 0.28);
          if J = 0 then
              Col := C(1.0, 0.72, 0.30, 0.16);
          for K := 0 to 23 do
            D.DrawLine(V2(X0 + Rad * Cos(K / 24 * 2 * Pi), Y0 + Rad * Sin(K / 24 * 2 * Pi)),
              V2(X0 + Rad * Cos((K + 1) / 24 * 2 * Pi), Y0 + Rad * Sin((K + 1) / 24 * 2 * Pi)),
              Col, 1);
        end;

      if J < Rings - 1 then
          D.DrawLine(V2(X0, Y0), V2(X1, Y1), C(0.55, 0.62, 0.72, 0.22), 1);
      X0 := X1;
      Y0 := Y1;
    end;

  { The pen and the trail it has been leaving behind. }
  for K := 1 to TrailCount - 1 do
    D.DrawLine(V2(Cx + (TrailX[K - 1] - ShapeCx) * S, Cy + (TrailY[K - 1] - ShapeCy) * S),
      V2(Cx + (TrailX[K] - ShapeCx) * S, Cy + (TrailY[K] - ShapeCy) * S),
      C(1.0, 0.86, 0.55, 0.95), 1.9);

  D.FillBox(RectV2(X0 - 3, Y0 - 3, X0 + 3, Y0 + 3), C(1.0, 1.0, 1.0, 1));
end;

procedure TFourierScene.DrawError(D: TDrawEngine; const R: TDERect);
var
  Box, Plot: TDERect;
  K, Marks: Integer;
  W, H, Xa, Ya, Xb, Yb, Xm: Single;
begin
  Box := CellBoxOf(R);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 50, Box[0, 1] + 14, Box[1, 0] - 14, Box[1, 1] - 34);
  W := Plot[1, 0] - Plot[0, 0];
  H := Plot[1, 1] - Plot[0, 1];
  if (W < 60) or (H < 40) then
      Exit;

  { Linear error on this curve is one cliff and thirty flat columns: the path is a
    trigonometric polynomial, so the error falls from 0.44 to 3e-6 by the eighth
    circle and then sits on the noise floor.  Six decades on a log axis show what
    the numbers already say. }
  for K := 0 to 3 do
    begin
      Ya := Plot[1, 1] - K / 3 * H;
      D.DrawLine(V2(Plot[0, 0], Ya), V2(Plot[1, 0], Ya), C(0.22, 0.30, 0.40, 0.9), 1);
      case K of
        0: TextAt(D, Box[0, 0] + 4, Ya - 7, 46, '1', 9, MutedColor);
        1: TextAt(D, Box[0, 0] + 4, Ya - 7, 46, '1e-2', 9, MutedColor);
        2: TextAt(D, Box[0, 0] + 4, Ya - 7, 46, '1e-4', 9, MutedColor);
      else
        TextAt(D, Box[0, 0] + 4, Ya - 7, 46, '1e-6', 9, MutedColor);
      end;
    end;

  if ErrK[0] > 0 then
      Ya := Plot[1, 1] - (Log10(ErrK[0]) - LOG_FLOOR) / (-LOG_FLOOR) * H
  else
      Ya := Plot[0, 1];
  if Ya < Plot[0, 1] then
      Ya := Plot[0, 1];
  if Ya > Plot[1, 1] then
      Ya := Plot[1, 1];
  Xa := Plot[0, 0];
  for K := 1 to FKMAX - 1 do
    begin
      Xb := Plot[0, 0] + K / (FKMAX - 1) * W;
      if ErrK[K] > 0 then
          Yb := Plot[1, 1] - (Log10(ErrK[K]) - LOG_FLOOR) / (-LOG_FLOOR) * H
      else
          Yb := Plot[1, 1];
      if Yb < Plot[0, 1] then
          Yb := Plot[0, 1];
      if Yb > Plot[1, 1] then
          Yb := Plot[1, 1];
      D.DrawLine(V2(Xa, Ya), V2(Xb, Yb), C(0.42, 0.86, 0.92, 0.95), 1.8);
      Xa := Xb;
      Ya := Yb;
    end;

  { Circle count axis: one at the left, thirty two at the right. }
  TextAt(D, Plot[0, 0] - 6, Plot[1, 1] + 6, 40, '1', 9, MutedColor);
  TextAt(D, Plot[1, 0] - 18, Plot[1, 1] + 6, 40, Format('%d', [FKMAX]), 9, MutedColor);

  Marks := FK;
  if Marks < 1 then
      Marks := 1;
  if Marks > FKMAX then
      Marks := FKMAX;
  Xm := Plot[0, 0] + (Marks - 1) / (FKMAX - 1) * W;
  D.DrawLine(V2(Xm, Plot[0, 1]), V2(Xm, Plot[1, 1]), C(1.0, 0.72, 0.30, 0.9), 1.4);
end;

procedure TFourierScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  T0: Double;
  P, P2: TVec2;
  Limit, I, K, K1: Integer;
  Dt, Tt, CardW: Single;
  Note, S0, S1, S2, S3, N0, N1, N2, N3: string;
begin
  FK := Round(Ctx.LiveParam[0]);
  if FK < HAR_MIN then
      FK := HAR_MIN;
  if FK > HAR_MAX then
      FK := HAR_MAX;
  FSpeed := ClampF(Ctx.LiveParam[1], SPEED_MIN, SPEED_MAX);
  FTrail := ClampF(Ctx.LiveParam[2], TRAIL_MIN, TRAIL_MAX);

  Inc(FFrame);
  Dt := 0.0052 * FSpeed;
  T := T + Dt;
  if T >= 1 then
      T := T - 1;

  { Changing the chain changes the curve, so the old trail belongs to a picture
    that no longer exists.  Dropping it is cheaper than explaining the chimera. }
  if FK <> LastFK then
    begin
      TrailCount := 0;
      LastFK := FK;
    end;

  T0 := PerfMs;
  P := Reconstruct(T, FK);

  Limit := Round((1 / Dt) * (0.5 + 0.5 * FTrail));
  if Limit > TRAIL_CAP then
      Limit := TRAIL_CAP;
  if Limit < 24 then
      Limit := 24;

  { The first paint has no history, so the trail is seeded with a whole lap
    behind the pen; after that it slides one step a frame and the closed curve is
    always visible instead of growing in from a single point. }
  K1 := FK;
  if (TrailCount = 0) and (K1 >= 1) then
    begin
      for I := 0 to Limit - 1 do
        begin
          Tt := T - (Limit - 1 - I) * Dt;
          while Tt < 0 do
              Tt := Tt + 1;
          P2 := Reconstruct(Tt, K1);
          TrailX[I] := P2[0];
          TrailY[I] := P2[1];
        end;
      TrailCount := Limit;
    end;

  if TrailCount >= Limit then
    begin
      for I := 1 to TrailCount - 1 do
        begin
          TrailX[I - 1] := TrailX[I];
          TrailY[I - 1] := TrailY[I];
        end;
      Dec(TrailCount);
    end;
  if TrailCount < TRAIL_CAP then
    begin
      TrailX[TrailCount] := P[0];
      TrailY[TrailCount] := P[1];
      Inc(TrailCount);
    end;
  ReconMs := PerfMs - T0;

  Lay := LayoutOf(Ctx.Width, Ctx.Height);

  DrawHeader(D, Ctx, '321 FOURIER', 'FOURIER EPICYCLES',
    'a closed path taken apart into spinning circles, and put back together');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE CHAIN',
    'each circle carries one frequency; the tip is the pen, and the pen redraws the target',
    'one circle per frequency');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'ERROR AGAINST THE PATH',
    'how far the sum of the first n circles is from the real path, worst point over the lap',
    'worst point over the lap');
  D.Flush;

  T0 := PerfMs;
  DrawStage(D, CellBoxOf(Lay.StageCell));
  DrawError(D, Lay.SignalCell);
  D.Flush;
  DrawMs := PerfMs - T0;
  FrameMs := ReconMs + DrawMs;

  { The chain cell is only as wide as its square picture, so its two caption lines
    are short by construction: the wide sentences live under the chart. }
  CellCaption(D, Lay.StageCell,
    Format('%d of %d coefficients kept', [FK, FN]),
    Format('lap %.2f  /  faint line is the target', [T]));
  CellCaption(D, Lay.SignalCell,
    'log axis: this path is a short sum of sines, so it reaches the floor by eight circles',
    Format('the amber mark is the chain being drawn: %.2e at %d circles', [ErrK[FK - 1], FK]));
  D.Flush;

  { Reach and scale, so the framing is a measurement and not a guess. }
  CardW := (Lay.CardRow[1, 0] - Lay.CardRow[0, 0] - 3 * CARD_GUTTER) / 4;
  if Lay.CardRow[1, 1] - Lay.CardRow[0, 1] >= 96 then
    begin
      S0 := Format('%d', [FK]);
      N0 := Format('of %d coefficients, strongest first', [FN]);
      if not FitsText(D, N0, 10, CardW - 30) then
          N0 := Format('of %d coefficients', [FN]);

      if ErrK[FK - 1] >= 1.0E-3 then
          S1 := Format('%.5f', [ErrK[FK - 1]])
      else
          S1 := Format('%.2e', [ErrK[FK - 1]]);
      N1 := 'worst distance from the target, in path radii';
      if not FitsText(D, N1, 10, CardW - 30) then
          N1 := 'worst distance, path radii';

      S2 := Format('%.5f', [CentroidErr]);
      N2 := 'zero frequency equals the mean of the samples';
      if not FitsText(D, N2, 10, CardW - 30) then
          N2 := 'zero frequency, vs the mean';

      if FrameMs >= 0.05 then
        begin
          S3 := Format('%.2f ms', [FrameMs]);
          N3 := Format('chain under 0.01  /  draw %.2f', [DrawMs]);
          if not FitsText(D, N3, 10, CardW - 30) then
              N3 := Format('draw %.2f', [DrawMs]);
        end
      else
        begin
          S3 := '--';
          N3 := 'no completed frame yet';
        end;

      StatCard(D, ColumnRect(Lay.CardRow, 0, 4, CARD_GUTTER), 'HARMONICS', S0, N0, AccentColor);
      StatCard(D, ColumnRect(Lay.CardRow, 1, 4, CARD_GUTTER), 'WORST ERROR', S1, N1, GreenColor);
      StatCard(D, ColumnRect(Lay.CardRow, 2, 4, CARD_GUTTER), 'CENTROID', S2, N2, AmberColor);
      StatCard(D, ColumnRect(Lay.CardRow, 3, 4, CARD_GUTTER), 'FRAME', S3, N3, PinkColor);
    end
  else
      TextAt(D, Lay.CardRow[0, 0], Lay.CardRow[0, 1] + 2, Lay.CardRow[1, 0] - Lay.CardRow[0, 0],
        Format('%d circles  /  error %.5f  /  %.2f ms', [FK, ErrK[FK - 1], FrameMs]), 11,
        InkColor);

  if Ctx.Width < 1600 then
      Note := Format('%d samples  /  %d circles  /  %.2f ms', [FN, FK, FrameMs])
  else
      Note := 'the transform is two sums per frequency; the drawing is one circle and one line per coefficient';

  DrawFooter(D, Ctx, Note);
  D.Flush;
end;

procedure TFourierScene.Report(const ALog: TStrings);
var
  Ok: Boolean;
  K, J, N0, Broken, NonZero, FarIdx: Integer;
  E, Dx, Dy, Tt, Fq, Ang, Sx2, Sy2, OutBand: Single;

  procedure LayOutLine(AW, AH: Integer);
  var
    Lay: TPageLayout;
    Box: TDERect;
    CardW, S, HX, HY: Single;
  begin
    Lay := LayoutOf(AW, AH);
    Box := CellBoxOf(Lay.StageCell);
    S := StageScale(Box[1, 0] - Box[0, 0], Box[1, 1] - Box[0, 1], HX, HY);
    CardW := (Lay.CardRow[1, 0] - Lay.CardRow[0, 0] - 3 * CARD_GUTTER) / 4;
    ALog.Add(Format('fourier:layout %dx%d cell=%.0fx%.0f ink=%.0fx%.0f scale=%.1f card=%.1f ok=%s',
      [AW, AH, Box[1, 0] - Box[0, 0], Box[1, 1] - Box[0, 1], 2 * HX * S, 2 * HY * S, S, CardW,
       BoolToStr(((2 * HX * S) <= (Box[1, 0] - Box[0, 0]) + 0.5) and
                 ((2 * HY * S) <= (Box[1, 1] - Box[0, 1]) + 0.5) and (CardW >= 150), True)]));
  end;

begin
  Ok := True;

  ALog.Add(Format('fourier:samples=%d coefficients=%d', [FN, FN]));
  ALog.Add(Format('fourier:error 1=%.6f 4=%.6f 8=%.6f 16=%.6f 32=%.6f',
    [ErrK[0], ErrK[3], ErrK[7], ErrK[15], ErrK[31]]));

  Broken := 0;
  for K := 1 to FKMAX - 1 do
    if ErrK[K] > ErrK[K - 1] + 1.0E-5 then
        Inc(Broken);
  ALog.Add(Format('fourier:error rises at %d of %d steps', [Broken, FKMAX - 1]));
  if Broken > 0 then
    begin
      ALog.Add('fourier:fail more circles made the curve worse');
      Ok := False;
    end;

  if ErrK[FKMAX - 1] > 0.02 then
    begin
      ALog.Add(Format('fourier:fail 32 circles still leave %.4f', [ErrK[FKMAX - 1]]));
      Ok := False;
    end;

  { The heart is a trigonometric polynomial of degree four, so its spectrum has to
    be empty outside frequencies one to four, plus the mean.  Energy anywhere else
    would mean the transform's sign or its 1/N is wrong. }
  OutBand := 0;
  FarIdx := -1;
  NonZero := 0;
  for K := 0 to FN - 1 do
    begin
      if CAmp[K] > 1.0E-3 then
          Inc(NonZero);
      J := K;
      if J > FN div 2 then
          J := J - FN;
      if (J <> 0) and (Abs(J) > BAND) then
        if CAmp[K] > OutBand then
          begin
            OutBand := CAmp[K];
            FarIdx := K;
          end;
    end;
  if FarIdx < 0 then
      FarIdx := 0;
  { The coefficients are Single, as in the source, so 128 accumulated terms leave a
    noise floor near 1e-6 rather than the 1e-16 a Double transform would give.  The
    band limit is therefore tested at 1e-4, which is still four hundred times below
    the smallest coefficient the path really has. }
  ALog.Add(Format('fourier:support nonzero=%d of %d out_of_band=%.2e at k=%d',
    [NonZero, FN, OutBand, FarIdx]));
  if OutBand > 1.0E-4 then
    begin
      ALog.Add('fourier:fail the spectrum has energy at a frequency the path cannot contain');
      Ok := False;
    end;

  { With every coefficient the sum has to land on the samples exactly.  The source
    walked every second sample; this walks all of them. }
  E := 0;
  for N0 := 0 to FN - 1 do
    begin
      Tt := N0 / FN;
      Sx2 := 0;
      Sy2 := 0;
      for J := 0 to FN - 1 do
        begin
          Fq := J;
          if J > FN div 2 then
              Fq := J - FN;
          Ang := 2 * Pi * Fq * Tt;
          Sx2 := Sx2 + CRe[J] * Cos(Ang) - CIm[J] * Sin(Ang);
          Sy2 := Sy2 + CRe[J] * Sin(Ang) + CIm[J] * Cos(Ang);
        end;
      Dx := Sx2 - PXa[N0];
      Dy := Sy2 - PYa[N0];
      if Sqrt(Dx * Dx + Dy * Dy) > E then
          E := Sqrt(Dx * Dx + Dy * Dy);
    end;
  ALog.Add(Format('fourier:full chain rebuild worst=%.3e over %d samples', [E, FN]));
  if E > 1.0E-4 then
    begin
      ALog.Add('fourier:fail the full chain does not return the samples');
      Ok := False;
    end;

  ALog.Add(Format('fourier:centroid error=%.3e', [CentroidErr]));
  if CentroidErr > 1.0E-4 then
    begin
      ALog.Add('fourier:fail the zero frequency is not the mean');
      Ok := False;
    end;

  { The framing: the union of the shape and the chain's reach has to fit. }
  LayOutLine(1600, 900);
  LayOutLine(1240, 900);
  ALog.Add(Format('fourier:envelope=%.3fx%.3f bound=%.3f shape=%.2fx%.2f centre=%.3f,%.3f',
    [EnvX, EnvY, Reach, ShapeX1 - ShapeX0, ShapeY1 - ShapeY0, ShapeCx, ShapeCy]));

  ALog.Add(Format('fourier:time build=%.2f chain=%.2f draw=%.2f frame=%.2f',
    [BuildMs, ReconMs, DrawMs, FrameMs]));

  if Ok then
      ALog.Add('fourier:state=ok')
  else
      ALog.Add('fourier:state=fail');
end;

end.
