unit Z.Industry.Flash;

{

  357 - flash width at the shut-off edge of an injection moulded part.

  The mould closes on a shut-off face.  When that face wears, every shot grows
  a thin sheet of material that spills past the tool edge - flash.  The customer
  limit is usually 0.15 mm, and the shop floor checks it with a fingernail, so
  the first real number arrives after a few hundred shots, when the fix is
  already a mould pull.

  The image is synthetic on purpose: six zones along one part edge, each with a
  flash width that is known by construction (20 / 28 / 36 / 48 / 60 / 72 px at
  200 px per mm = 0.10 / 0.14 / 0.18 / 0.24 / 0.30 / 0.36 mm).  Five routes read
  the same strip and are scored against that truth:

    R1  one global door, rightmost pixel per row, median over the zone
    R2  a per-row door from the local min/max of the same window
    R3  the strongest falling gradient, no interpolation
    R4  the same gradient, parabola refined to sub-pixel
    R5  a profile walk that keeps going while the pixel is still above paper

  The point of five routes is the disagreement: a fixed door cuts the
  semi-transparent tip off, a gradient peak sits where the fade starts, and a
  walk swallows the tip whole.  All three biases are visible on the last page.

}

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Z.Diagnostics,
  Z.Core, Z.MemoryRaster, Z.MemoryRaster.CVTOOL.Base;

const
  FlZoneCount = 6;
  FlZoneH = 88;
  FlImageW = 1280;
  FlImageH = 560;
  FlTopMargin = 16;
  FlToolX = 520;
  FlRouteCount = 5;

type
  TFlModel = record
    PxPerMM: Double;
    MaterialLevel: Integer;
    BackLevel: Integer;
    EdgeBlur: Integer;
    Noise: Integer;
    LightTilt: Double;
    TipFloor: Double;
    TipLen: Double;
    ToolX: Integer;
  end;

  TFlResult = record
    Valid: Boolean;
    Route: Integer;
    WidthMM: array [0 .. FlZoneCount - 1] of Double;
    ErrMM: array [0 .. FlZoneCount - 1] of Double;
    MAE: Double;
    Worst: Integer;
    Ms: Double;
    Mask: TRasterPlane8;
  end;

function FlModel: TFlModel;
function FlTruthPx: TArray<Integer>;
function FlTruthMM: TArray<Double>;
function FlMakeStrip(const M: TFlModel): TMRaster;
function FlAnalyze(const Plane: TRasterPlane8; const Route: Integer;
  const M: TFlModel): TFlResult;
procedure FlRelease(var R: TFlResult);
function FlRouteName(const Route: Integer): string;
function FlRouteSteps(const Route: Integer): string;
function FlZoneRect(const Index: Integer; out Y1, Y2: Integer): Boolean;
function FlZoneLabel(const Index: Integer): string;
function FlTruthText(const Index: Integer): string;
function FlWidthText(const Value: Double): string;
function FlPlaneRaster(const Plane: TRasterPlane8): TMRaster;
function FlCropZone(const Src: TMRaster; const Index, Size: Integer): TMRaster;
function FlOverlayRaster(const Src: TMRaster; const Mask: TRasterPlane8): TMRaster;

implementation

function FlModel: TFlModel;
begin
  Result.PxPerMM := 200;
  Result.MaterialLevel := 210;
  Result.BackLevel := 36;
  Result.EdgeBlur := 2;
  Result.Noise := 4;
  Result.LightTilt := 0.10;
  Result.TipFloor := 0.18;
  Result.TipLen := 0.45;
  Result.ToolX := FlToolX;
end;

function FlTruthPx: TArray<Integer>;
begin
  SetLength(Result, FlZoneCount);
  Result[0] := 20;
  Result[1] := 28;
  Result[2] := 36;
  Result[3] := 48;
  Result[4] := 60;
  Result[5] := 72;
end;

function FlTruthMM: TArray<Double>;
var
  I: Integer;
  Px: TArray<Integer>;
begin
  Px := FlTruthPx;
  SetLength(Result, FlZoneCount);
  for I := 0 to FlZoneCount - 1 do
      Result[I] := Px[I] / FlModel.PxPerMM;
end;

{ Deterministic hash noise: same picture every run, no Random. }
function FlNoise(const X, Y, Amp: Integer): Integer;
var
  H: Cardinal;
begin
  H := Cardinal(X) * 73856093 xor Cardinal(Y) * 19349663;
  H := (H xor (H shr 13)) * 1274126177;
  Result := Integer(H mod Cardinal(Amp * 2 + 1)) - Amp;
end;

function FlZoneRect(const Index: Integer; out Y1, Y2: Integer): Boolean;
begin
  Result := (Index >= 0) and (Index < FlZoneCount);
  if not Result then
      Exit;
  Y1 := FlTopMargin + Index * FlZoneH;
  Y2 := Y1 + FlZoneH - 1;
end;

function FlMakeStrip(const M: TFlModel): TMRaster;
var
  X, Y, Z, W, Rise, Run, Mat, Back: Integer;
  A, Light: Double;
  V, T: Integer;
  Row: TArray<Integer>;
  Wpx: TArray<Integer>;
begin
  Wpx := FlTruthPx;
  Result := NewRaster;
  Result.SetSize(FlImageW, FlImageH);
  for Y := 0 to FlImageH - 1 do
    begin
      Z := (Y - FlTopMargin) div FlZoneH;
      if Z < 0 then
          Z := 0;
      if Z > FlZoneCount - 1 then
          Z := FlZoneCount - 1;
      W := Wpx[Z];
      Rise := Round(W * (1 - M.TipLen));
      Run := W - Rise;
      Back := M.BackLevel + FlNoise(7, Y, M.Noise div 2);
      for X := 0 to FlImageW - 1 do
        begin
          Light := 1 + M.LightTilt * (0.5 - X / FlImageW);
          Mat := Round(M.MaterialLevel * Light);
          if X < M.ToolX then
              A := 1.0
          else if X < M.ToolX + Rise then
              A := 1.0
          else if X < M.ToolX + Rise + Run then
              A := 1.0 - (1.0 - M.TipFloor) * ((X - M.ToolX - Rise) / Max(1, Run))
          else
              A := 0.0;
          V := Round(Back + A * (Mat - Back)) + FlNoise(X, Y, M.Noise);
          if V < 0 then
              V := 0;
          if V > 255 then
              V := 255;
          Result.Pixel[X, Y] := RColor(Round(V), Round(V), Round(V));
        end;
    end;
  { the tool edge and the tip are both softened by the lens, not sharp: one
    3-tap horizontal pass per EdgeBlur step.  The row is copied first: a blur
    that reads what it has already written smears bright material far into the
    background, and every later measurement inherits that smear. }
  SetLength(Row, FlImageW);
  for Z := 1 to M.EdgeBlur do
    begin
      for Y := 0 to FlImageH - 1 do
        begin
          for X := 0 to FlImageW - 1 do
              Row[X] := Result.Pixel[X, Y] and $FF;
          for X := 0 to FlImageW - 1 do
            begin
              W := Row[Max(0, X - 1)];
              V := Row[Min(FlImageW - 1, X + 1)];
              T := (W + 2 * Row[X] + V) div 4;
              Result.Pixel[X, Y] := RColor(T, T, T);
            end;
        end;
    end;
  Row := nil;
end;

function FlZoneMiddle(const Index: Integer): Integer;
var
  Y1, Y2: Integer;
begin
  if FlZoneRect(Index, Y1, Y2) then
      Result := (Y1 + Y2) div 2
  else
      Result := 0;
end;

{ ---- R1: one global door ------------------------------------------------ }

function FlOtsu(const Plane: TRasterPlane8): Integer;
var
  Hist: array [0 .. 255] of Integer;
  X, Y, T, Best, SumAll, Sum0: Integer;
  { the class weights are Doubles on purpose: 1280 x 560 pixels times a squared
    mean difference overflows a 32 bit Integer and silently returns a door that
    sits in the paper }
  W0, W1, Mu0, Mu1, Between, BestBetween: Double;
begin
  FillChar(Hist, SizeOf(Hist), 0);
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
        Inc(Hist[Plane.Pixel[X, Y]]);
  SumAll := 0;
  for T := 0 to 255 do
      Inc(SumAll, T * Hist[T]);
  W0 := 0;
  Sum0 := 0;
  Best := 128;
  BestBetween := -1;
  for T := 0 to 255 do
    begin
      W0 := W0 + Hist[T];
      Sum0 := Sum0 + T * Hist[T];
      W1 := Plane.Width * Plane.Height - W0;
      if (W0 <= 0) or (W1 <= 0) then
          Continue;
      Mu0 := Sum0 / W0;
      Mu1 := (SumAll - Sum0) / W1;
      Between := W0 * W1 * (Mu0 - Mu1) * (Mu0 - Mu1);
      if Between > BestBetween then
        begin
          BestBetween := Between;
          Best := T;
        end;
    end;
  Result := Best;
end;

function FlRightmost(const Plane: TRasterPlane8; const Y, FromX, ToX,
  Door: Integer): Integer;
var
  X: Integer;
begin
  Result := FromX - 1;
  for X := Min(ToX, Plane.Width - 1) downto Max(0, FromX) do
      if Plane.Pixel[X, Y] >= Door then
        begin
          Result := X;
          Exit;
        end;
end;

function FlMedianOf(const Values: TArray<Integer>): Double;
var
  I, J, T: Integer;
begin
  Result := 0;
  if Length(Values) = 0 then
      Exit;
  for I := 1 to High(Values) do
    begin
      T := Values[I];
      J := I - 1;
      while (J >= 0) and (Values[J] > T) do
        begin
          Values[J + 1] := Values[J];
          Dec(J);
        end;
      Values[J + 1] := T;
    end;
  if Odd(Length(Values)) then
      Result := Values[Length(Values) div 2]
  else
      Result := (Values[Length(Values) div 2 - 1] + Values[Length(Values) div 2]) / 2;
end;



{ ---- R2: effective width, material counted in proportion ------------------ }

{ Mean level of a horizontal slice.  Used as the material and the paper level
  of that row: it removes the lamp tilt without needing a door at all. }
function FlRowLevel(const Plane: TRasterPlane8; const Y, FromX,
  ToX: Integer): Double;
var
  X, N: Integer;
begin
  Result := 0;
  N := 0;
  for X := Max(0, FromX) to Min(Plane.Width - 1, ToX) do
    begin
      Result := Result + Plane.Pixel[X, Y];
      Inc(N);
    end;
  if N > 0 then
      Result := Result / N;
end;

{ Sum (v - paper) across the profile and divide by (material - paper): every
  pixel counts in proportion to how much material it holds, so a faint tip
  still contributes its share - but only its share. }
function FlEffectiveWidth(const Plane: TRasterPlane8; const Y, FromX,
  ToX: Integer; out Mat, Paper: Double): Double;
var
  X: Integer;
begin
  Mat := FlRowLevel(Plane, Y, FromX - 90, FromX - 40);
  Paper := FlRowLevel(Plane, Y, ToX + 40, ToX + 100);
  Result := 0;
  if Mat - Paper < 1 then
      Exit;
  for X := Max(0, FromX) to Min(Plane.Width - 1, ToX) do
      Result := Result + (Plane.Pixel[X, Y] - Paper) / (Mat - Paper);
end;

{ ---- R3 / R4: the falling gradient ------------------------------------- }

{ R4: the local half level, then a linear interpolation of the crossing between
  the last sample above it and the first below.  This is the sub-pixel edge the
  gradient route only approximates. }
function FlHalfCrossing(const Plane: TRasterPlane8; const Y, FromX,
  ToX: Integer): Double;
var
  X: Integer;
  Mat, Paper, Door, V0, V1: Double;
begin
  Mat := FlRowLevel(Plane, Y, FromX - 90, FromX - 40);
  Paper := FlRowLevel(Plane, Y, ToX + 40, ToX + 100);
  Door := (Mat + Paper) / 2;
  Result := ToX;
  for X := Max(1, FromX) to Min(Plane.Width - 2, ToX) do
    if Plane.Pixel[X, Y] < Door then
      begin
        V0 := Plane.Pixel[X - 1, Y];
        V1 := Plane.Pixel[X, Y];
        if Abs(V0 - V1) > 1e-6 then
            Result := X - 1 + (V0 - Door) / (V0 - V1)
        else
            Result := X;
        Exit;
      end;
end;

function FlGradientPeak(const Plane: TRasterPlane8; const Y, FromX,
  ToX: Integer; out Sub: Double): Double;
var
  X, BestX: Integer;
  G, Peak, GL, GR, Den: Double;
begin
  BestX := FromX;
  Peak := 0;
  for X := Max(1, FromX) to Min(Plane.Width - 2, ToX) do
    begin
      G := (Plane.Pixel[X + 1, Y] - Plane.Pixel[X - 1, Y]) / 2;
      if G < Peak then
        begin
          Peak := G;
          BestX := X;
        end;
    end;
  Sub := 0;
  if (BestX > 1) and (BestX < Plane.Width - 2) then
    begin
      GL := (Plane.Pixel[BestX, Y] - Plane.Pixel[BestX - 2, Y]) / 2;
      GR := (Plane.Pixel[BestX + 2, Y] - Plane.Pixel[BestX, Y]) / 2;
      Den := GL - 2 * Peak + GR;
      if Abs(Den) > 1e-6 then
          Sub := 0.5 * (GL - GR) / Den;
      if Abs(Sub) > 1 then
          Sub := 0;
    end;
  Result := BestX + Sub;
end;

{ ---- R5: a walk that keeps going while the pixel is above paper --------- }

function FlWalkTip(const Plane: TRasterPlane8; const Y, FromX, ToX,
  PaperDoor: Integer): Integer;
var
  X: Integer;
begin
  Result := FromX;
  for X := Max(0, FromX) to Min(Plane.Width - 2, ToX) do
    begin
      if Plane.Pixel[X, Y] <= PaperDoor then
          Exit(X);
      Result := X;
    end;
end;

function FlAnalyze(const Plane: TRasterPlane8; const Route: Integer;
  const M: TFlModel): TFlResult;
var
  Z, Y, Y1, Y2, I, Door, Rows: Integer;
  Tip: TArray<Integer>;
  TipF: array of Double;
  Truth: TArray<Double>;
  Sum, Err, Lo, Hi: Double;
  Peak, Sub: Double;
  Watch: TZStopwatch;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Route := Route;
  Watch := TZStopwatch.StartNew;
  Truth := FlTruthMM;
  Door := FlOtsu(Plane);
  Result.Valid := True;

  SetLength(Tip, 0);
  SetLength(TipF, 0);

  for Z := 0 to FlZoneCount - 1 do
    begin
      if not FlZoneRect(Z, Y1, Y2) then
          Continue;
      Rows := 0;
      SetLength(Tip, 0);
      SetLength(TipF, 0);
      for Y := Y1 + 8 to Y2 - 8 do
        begin
          case Route of
            1: begin
                 SetLength(Tip, Rows + 1);
                 Tip[Rows] := FlRightmost(Plane, Y, M.ToolX - 30, M.ToolX + 180, Door) - M.ToolX;
               end;
            2: begin
                 SetLength(TipF, Rows + 1);
                 TipF[Rows] := FlEffectiveWidth(Plane, Y, M.ToolX,
                   M.ToolX + 240, Lo, Hi);
               end;
            3: begin
                 SetLength(TipF, Rows + 1);
                 Peak := FlGradientPeak(Plane, Y, M.ToolX - 20, M.ToolX + 160, Sub);
                 TipF[Rows] := Peak - M.ToolX;
               end;
            4: begin
                 SetLength(TipF, Rows + 1);
                 TipF[Rows] := FlHalfCrossing(Plane, Y, M.ToolX - 20,
                   M.ToolX + 200) - M.ToolX;
               end;
            5: begin
                 SetLength(Tip, Rows + 1);
                 Tip[Rows] := FlWalkTip(Plane, Y, M.ToolX - 20, M.ToolX + 180,
                   M.BackLevel + 10) - M.ToolX;
               end;
          end;
          Inc(Rows);
        end;
      case Route of
        1, 5: Result.WidthMM[Z] := FlMedianOf(Tip) / M.PxPerMM;
        2, 3, 4: begin
                 Result.WidthMM[Z] := 0;
                 if Length(TipF) > 0 then
                   begin
                     Sum := 0;
                     for I := 0 to High(TipF) do
                         Sum := Sum + TipF[I];
                     Result.WidthMM[Z] := (Sum / Length(TipF)) / M.PxPerMM;
                   end;
               end;
      end;
    end;

  Sum := 0;
  Result.Worst := 0;
  Err := 0;
  for Z := 0 to FlZoneCount - 1 do
    begin
      Result.ErrMM[Z] := Result.WidthMM[Z] - Truth[Z];
      Sum := Sum + Abs(Result.ErrMM[Z]);
      if Abs(Result.ErrMM[Z]) > Err then
        begin
          Err := Abs(Result.ErrMM[Z]);
          Result.Worst := Z;
        end;
    end;
  Result.MAE := Sum / FlZoneCount;
  Result.Ms := Watch.Elapsed.TotalMilliseconds;
end;

procedure FlRelease(var R: TFlResult);
begin
  if R.Mask <> nil then
      R.Mask.Free;
  R.Mask := nil;
end;

function FlRouteName(const Route: Integer): string;
begin
  case Route of
    1: Result := 'R1 global door';
    2: Result := 'R2 effective width';
    3: Result := 'R3 gradient';
    4: Result := 'R4 sub-pixel';
    5: Result := 'R5 profile walk';
  else
    Result := '?';
  end;
end;

function FlRouteSteps(const Route: Integer): string;
begin
  case Route of
    1: Result := 'gray -> histogram -> one door -> rightmost pixel -> median';
    2: Result := 'gray -> window min/max -> door -> rightmost pixel -> median';
    3: Result := 'gray -> +/-1 gradient -> strongest falling -> mean of rows';
    4: Result := 'gray -> +/-1 gradient -> parabola on the peak -> mean of rows';
    5: Result := 'gray -> walk right while above paper -> tip -> median';
  else
    Result := '';
  end;
end;

function FlZoneLabel(const Index: Integer): string;
begin
  Result := 'Z' + IntToStr(Index + 1);
end;

function FlTruthText(const Index: Integer): string;
begin
  Result := Format('%.2f mm', [FlTruthMM[Index]]);
end;

function FlWidthText(const Value: Double): string;
begin
  Result := Format('%.3f mm', [Value]);
end;

function FlPlaneRaster(const Plane: TRasterPlane8): TMRaster;
var
  X, Y: Integer;
begin
  Result := NewRaster;
  Result.SetSize(Plane.Width, Plane.Height);
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
        Result.Pixel[X, Y] := RColor(Plane.Pixel[X, Y], Plane.Pixel[X, Y],
          Plane.Pixel[X, Y]);
end;

function FlCropZone(const Src: TMRaster; const Index, Size: Integer): TMRaster;
var
  Y1, Y2, X, Y, CX, CY, Half: Integer;
begin
  Result := nil;
  if (Src = nil) or not FlZoneRect(Index, Y1, Y2) then
      Exit;
  Half := Size div 2;
  CX := FlToolX - 20 + Size div 3;
  CY := (Y1 + Y2) div 2;
  Result := NewRaster;
  Result.SetSize(Size, Size);
  for Y := 0 to Size - 1 do
    for X := 0 to Size - 1 do
        Result.Pixel[X, Y] := Src.Pixel[
          Min(Src.Width - 1, Max(0, CX - Half + X)),
          Min(Src.Height - 1, Max(0, CY - Half + Y))];
end;

function FlOverlayRaster(const Src: TMRaster; const Mask: TRasterPlane8): TMRaster;
var
  X, Y: Integer;
begin
  Result := NewRaster;
  Result.SetSize(Src.Width, Src.Height);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      if (Mask <> nil) and (Mask.Pixel[X, Y] <> 0) then
          Result.Pixel[X, Y] := RColor(196, 92, 62)
      else
          Result.Pixel[X, Y] := Src.Pixel[X, Y];
end;

end.
