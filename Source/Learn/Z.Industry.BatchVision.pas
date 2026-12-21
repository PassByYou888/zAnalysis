unit Z.Industry.BatchVision;

{

  BatchVision - one call for a whole inspection folder.

  The photo demos 371..402 audit six frames at a time, one domain per demo.
  A real line does not work that way: it hands you a folder of a few hundred
  frames and wants one answer - which of these are out of spec, how far out,
  and what do I do with them.  That whole job is this unit.

      R := RunBatchVision('D:\fab\lot2401', '*.jpg', BvSpec(bvDark));

  What comes back is every field of view, its reading under three thresholds,
  a 4-point score, a per-frame roll-up in points per hundred fields, a verdict,
  and the seconds it took.  Nothing else has to be re-derived downstream.

  Why fields of view: a wide frame of a moving web is never uniformly lit, so a
  single threshold over the whole frame is a number that means nothing at the
  edge.  Cutting the frame into a grid and scoring each cell is what an AOI
  head does, and it makes the sample count honest - 8 frames x 36 cells is 288
  independent readings, not 8.

  The three thresholds, and why all three are kept:

    R1 fixed     s > 0.45 on the cue.  What a recipe sheet says.  Blind to
                 exposure drift between frames.
    R2 Otsu      per-cell histogram cut.  Follows drifting light, but a clean
                 cell has a flat histogram and Otsu will cut noise in half.
    R3 median+mad  median + 3.5 MAD, floored.  Survives a bright gradient and
                 a speck of dust, the two things that actually happen.

  A cell whose spread is under MinContrast is reported with QcOk = False and
  scores zero: a flat cell cannot be judged, and pretending otherwise is how
  inspection systems earn a bad name.

}

{$H+}

{$DEFINE FPC_DELPHI_MODE}
{ Z.Define.inc is what turns that define into delphi mode plus the
  library-wide switches.  Without it fpc 3.2.2 builds this unit in its
  default mode, where TArray<T> has to be written specialize TArray<T>. }
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Classes, Math,
  { fpc 3.2.2 has no System.IOUtils, no System.Threading and no TArray.Sort<T>: the three small operations this unit needs from them
  live in the implementation section below. }
  Z.Core, Z.MemoryRaster;

const
  { How many ways of answering the same question this engine knows.  Three is
    what a recipe sheet would list; a line that has been running for years
    knows more, and the ones it rejects are as informative as the ones it
    keeps.  See BvRouteName. }
  BvMaxRoute = 8;

type
  TBvCue = (bvDark, bvBright, bvEdge, bvGreen, bvRust, bvChroma);

  TBvSpec = record
    Cue: TBvCue;
    GridX, GridY: Integer;      { fields of view across and down }
    FailPct: Double;            { defect area % that scores 4 points }
    WarnPct: Double;            { defect area % that scores 2 points }
    MinContrast: Double;        { below this spread a cell is not judged }
    ResidualFloor: Double;      { a residual this small is texture, not a defect }
    AnalyseWidth: Integer;      { resample width per field of view }
    DowngradeAt: Double;        { points per 100 fields }
    RejectAt: Double;
    RouteCount: Integer;        { 1..8 routes to read; 0 or 3 = the classic three }
    PrimaryRoute: Integer;      { which of them is the line's own cut; 0 = last }
  end;

  TBvFov = record
    Photo, Row, Col: Integer;
    A1, A2, A3: Double;         { defect area % per route, first three }
    P1, P2, P3: Integer;        { 4-point score per route, first three }
    A: array [0 .. BvMaxRoute - 1] of Double;   { all routes, 0-based }
    PR: array [0 .. BvMaxRoute - 1] of Integer;
    QcOk: Boolean;
    Med, Mad: Double;
  end;

  TBvPhoto = record
    FileName, Title: string;
    Width, Height: Integer;
    Fovs, Bad: Integer;
    Pts1, Pts2, Pts3: Integer;
    Yard1, Yard2, Yard3: Double;
    Pt: array [0 .. BvMaxRoute - 1] of Integer;
    Yd: array [0 .. BvMaxRoute - 1] of Double;
    Verdict: Integer;           { 0 pass, 1 downgrade, 2 reject }
    Thumb: TMRaster;            { borrowed view, freed by FreeBatchVision }
  end;

  TBvResult = record
    Spec: TBvSpec;
    Photos: array of TBvPhoto;
    Fovs: array of TBvFov;
    PhotoCount, FovCount, Rejected: Integer;
    PassN, WarnN, FailN: Integer;
    Pts1, Pts2, Pts3: Integer;
    Yard1, Yard2, Yard3: Double;
    RouteCount: Integer;
    PrimaryRoute: Integer;      { 1-based; the route the verdict is taken from }
    Pt: array [0 .. BvMaxRoute - 1] of Integer;
    Yd: array [0 .. BvMaxRoute - 1] of Double;
    MeanArea, MaxArea: Double;
    WorstPhoto, WorstFov: Integer;
    Seconds: Double;
    Note: string;
  end;

function BvSpec(const ACue: TBvCue): TBvSpec;
function BvCueName(const ACue: TBvCue): string;
function BvRouteName(const Route: Integer): string;
function Score4(const AreaPct, Warn, Fail: Double): Integer;
function BvYard(const Points, Fovs: Integer): Double;
function BvVerdictOf(const YardScore, DowngradeAt, RejectAt: Double): Integer;
function RunBatchVision(const ADir, AMask: string; const ASpec: TBvSpec;
  out R: TBvResult): Boolean;
procedure FreeBatchVision(var R: TBvResult);
function BvToCsv(const R: TBvResult; const FileName: string): Integer;
function BvSummary(const R: TBvResult): string;
function BvVerdictText(const V: Integer): string;

implementation

{ ---- the three things delphi took from System.* and fpc does not have ---- }

{ shell sort: no recursion, no allocation, and the sizes here are a few
  hundred file names or a few thousand profile values. }
procedure BvSortDblAsc(var V: TArray<Double>);
var
  I, J, Gap: Integer;
  T: Double;
begin
  Gap := Length(V) div 2;
  while Gap > 0 do
  begin
    for I := Gap to High(V) do
    begin
      T := V[I];
      J := I;
      while (J >= Gap) and (V[J - Gap] > T) do
      begin
        V[J] := V[J - Gap];
        Dec(J, Gap);
      end;
      V[J] := T;
    end;
    Gap := Gap div 2;
  end;
end;

procedure BvSortStrAsc(var V: TArray<string>);
var
  I, J, Gap: Integer;
  T: string;
begin
  Gap := Length(V) div 2;
  while Gap > 0 do
  begin
    for I := Gap to High(V) do
    begin
      T := V[I];
      J := I;
      while (J >= Gap) and (V[J - Gap] > T) do
      begin
        V[J] := V[J - Gap];
        Dec(J, Gap);
      end;
      V[J] := T;
    end;
    Gap := Gap div 2;
  end;
end;

function BvDirExists(const ADir: string): Boolean;
begin
  Result := DirectoryExists(ADir);
end;

{ TDirectory.GetFiles, non recursive, full paths, in whatever order the
  filesystem hands them out - the caller sorts afterwards. }
function BvListFiles(const ADir: string): TArray<string>;
var
  SR: TSearchRec;
  N: Integer;
begin
  SetLength(Result, 0);
  N := 0;
  if FindFirst(IncludeTrailingPathDelimiter(ADir) + '*', faAnyFile, SR) = 0 then
  try
    repeat
      if (SR.Name <> '.') and (SR.Name <> '..') and
         ((SR.Attr and faDirectory) = 0) then
      begin
        if N >= Length(Result) then
          SetLength(Result, N * 2 + 16);
        Result[N] := IncludeTrailingPathDelimiter(ADir) + SR.Name;
        Inc(N);
      end;
    until FindNext(SR) <> 0;
  finally
    FindClose(SR);
  end;
  SetLength(Result, N);
end;

{ string.Split without the delphi string helper. }
function BvSplitSemi(const S: string): TArray<string>;
var
  I, N, Start: Integer;
begin
  SetLength(Result, 0);
  N := 0;
  Start := 1;
  for I := 1 to Length(S) do
    if S[I] = ';' then
    begin
      SetLength(Result, N + 1);
      Result[N] := Copy(S, Start, I - Start);
      Inc(N);
      Start := I + 1;
    end;
  SetLength(Result, N + 1);
  Result[N] := Copy(S, Start, Length(S) - Start + 1);
end;

function BvSpec(const ACue: TBvCue): TBvSpec;
begin
  Result := Default(TBvSpec);
  Result.Cue := ACue;
  Result.GridX := 6;
  Result.GridY := 6;
  Result.FailPct := 6.0;
  Result.WarnPct := 2.0;
  Result.MinContrast := 0.06;
  Result.ResidualFloor := 0.06;
  Result.AnalyseWidth := 160;
  Result.DowngradeAt := 24.0;
  Result.RejectAt := 48.0;
end;

function BvCueName(const ACue: TBvCue): string;
begin
  case ACue of
    bvDark: Result := '暗点';
    bvBright: Result := '亮点';
    bvEdge: Result := '纹理';
    bvGreen: Result := '绿色优势';
    bvRust: Result := '红蓝差';
    bvChroma: Result := '彩度';
  else
    Result := '未知';
  end;
end;

function BvRouteName(const Route: Integer): string;
begin
  case Route of
    1: Result := '固定阈值';
    2: Result := '逐视场 Otsu';
    3: Result := '中位数 + MAD';
    4: Result := '双背景比值';
    5: Result := '顶帽形态学';
    6: Result := '梯度滞后';
    7: Result := '局部信噪比';
    8: Result := '面积闸门';
  else
    Result := '未定义';
  end;
end;

function Score4(const AreaPct, Warn, Fail: Double): Integer;
begin
  if AreaPct >= Fail then
    Result := 4
  else if AreaPct >= Warn then
    Result := 2
  else if AreaPct >= Warn / 4 then
    Result := 1
  else
    Result := 0;
end;

function BvYard(const Points, Fovs: Integer): Double;
begin
  if Fovs <= 0 then
    Exit(0);
  Result := Points * 100.0 / Fovs;
end;

function BvVerdictOf(const YardScore, DowngradeAt, RejectAt: Double): Integer;
begin
  if YardScore >= RejectAt then
    Result := 2
  else if YardScore >= DowngradeAt then
    Result := 1
  else
    Result := 0;
end;

function BvVerdictText(const V: Integer): string;
begin
  case V of
    0: Result := '合格';
    1: Result := '降等';
    2: Result := '判废';
  else
    Result := '—';
  end;
end;

{ ---------- the reading core ---------- }

{ collect the cue value of one sampled pixel: 0 = clean, 1 = strong defect }
function CueAt(const Ras: TMRaster; const X, Y, Step, Cue: Integer): Double;
var
  Col, Col2: TRColor;
  Rc, Gc, Bc, R2, G2, B2, MX, MN, D: Integer;
  G1, G3: Double;
begin
  Col := Ras.Pixel[X, Y];
  Rc := (Col shr 16) and $FF;
  Gc := (Col shr 8) and $FF;
  Bc := Col and $FF;
  MX := Max(Rc, Max(Gc, Bc));
  MN := Min(Rc, Min(Gc, Bc));
  G1 := (0.299 * Rc + 0.587 * Gc + 0.114 * Bc) / 255.0;
  case TBvCue(Cue) of
    bvDark:
      Result := 1 - G1;
    bvBright:
      Result := G1;
    bvEdge:
      begin
        { horizontal neighbour difference, the cheapest honest texture measure }
        if X + Step < Ras.Width then
          Col2 := Ras.Pixel[X + Step, Y]
        else
          Col2 := Col;
        R2 := (Col2 shr 16) and $FF;
        G2 := (Col2 shr 8) and $FF;
        B2 := Col2 and $FF;
        G3 := (0.299 * R2 + 0.587 * G2 + 0.114 * B2) / 255.0;
        Result := Min(1.0, Abs(G1 - G3) * 6.0);
      end;
    bvGreen:
      Result := Max(0.0, (Gc - Max(Rc, Bc)) / 255.0 * 2.0);
    bvRust:
      begin
        D := Rc - Bc;
        if D < 0 then
          D := 0;
        Result := Min(1.0, D / 255.0 * 2.0);
      end;
    bvChroma:
      Result := (MX - MN) / 255.0;
  else
    Result := 0;
  end;
  if Result < 0 then
    Result := 0;
  if Result > 1 then
    Result := 1;
end;

{ Otsu cut over a 0..63 histogram of s, returned as a 0..1 threshold }
function OtsuCut(const Hist: array of Integer; const Total: Integer): Double;
var
  T, Sum, SumB, WB, WF, MB, MF, VarMax, V: Double;
  I, N, Cum: Integer;
  Best: Integer;
begin
  N := Length(Hist);
  if Total <= 0 then
    Exit(-1);
  Sum := 0;
  for I := 0 to N - 1 do
    Sum := Sum + I * Hist[I];
  WB := 0;
  SumB := 0;
  VarMax := -1;
  Best := -1;
  Cum := 0;
  for I := 0 to N - 1 do
    begin
      Cum := Cum + Hist[I];
      if Cum = 0 then
        Continue;
      if Cum = Total then
        Break;
      WB := Cum;
      WF := Total - Cum;
      SumB := SumB + I * Hist[I];
      MB := SumB / WB;
      MF := (Sum - SumB) / WF;
      V := WB * WF * (MB - MF) * (MB - MF);
      if V > VarMax then
        begin
          VarMax := V;
          Best := I;
        end;
    end;
  if Best < 0 then
    Result := -1
  else
    Result := (Best + 0.5) / N;
end;

function MedianOf(var A: array of Double; const N: Integer): Double;
var
  I, J: Integer;
  T: Double;
begin
  { insertion sort: the cell arrays are small and this runs once per cell }
  for I := 1 to N - 1 do
    begin
      T := A[I];
      J := I - 1;
      while (J >= 0) and (A[J] > T) do
        begin
          A[J + 1] := A[J];
          Dec(J);
        end;
      A[J + 1] := T;
    end;
  if N = 0 then
    Result := 0
  else if Odd(N) then
    Result := A[N div 2]
  else
    Result := (A[N div 2 - 1] + A[N div 2]) / 2;
end;

procedure BlurPassH(const Src: TArray<Double>; const Cols, Rows, R: Integer;
  var Dst: TArray<Double>);
var
  X, Y, X0, X1, N, I: Integer;
  Sum: Double;
begin
  for Y := 0 to Rows - 1 do
    begin
      Sum := 0;
      N := 0;
      for I := 0 to Min(R, Cols - 1) do
        begin
          Sum := Sum + Src[Y * Cols + I];
          Inc(N);
        end;
      for X := 0 to Cols - 1 do
        begin
          Dst[Y * Cols + X] := Sum / N;
          X1 := X + R + 1;
          X0 := X - R;
          if X1 < Cols then
            begin
              Sum := Sum + Src[Y * Cols + X1];
              Inc(N);
            end;
          if X0 >= 0 then
            begin
              Sum := Sum - Src[Y * Cols + X0];
              Dec(N);
            end;
        end;
    end;
end;

procedure BlurPassV(const Src: TArray<Double>; const Cols, Rows, R: Integer;
  var Dst: TArray<Double>);
var
  X, Y, Y0, Y1, N, I: Integer;
  Sum: Double;
begin
  for X := 0 to Cols - 1 do
    begin
      Sum := 0;
      N := 0;
      for I := 0 to Min(R, Rows - 1) do
        begin
          Sum := Sum + Src[I * Cols + X];
          Inc(N);
        end;
      for Y := 0 to Rows - 1 do
        begin
          Dst[Y * Cols + X] := Sum / N;
          Y1 := Y + R + 1;
          Y0 := Y - R;
          if Y1 < Rows then
            begin
              Sum := Sum + Src[Y1 * Cols + X];
              Inc(N);
            end;
          if Y0 >= 0 then
            begin
              Sum := Sum - Src[Y0 * Cols + X];
              Dec(N);
            end;
        end;
    end;
end;

{ Separable box blur: the local background a defect has to stand out from.
  Two sliding passes, so the cost does not grow with the window. }
procedure LocalBackground(const S: TArray<Double>; const Cols, Rows, R: Integer;
  out B: TArray<Double>);
var
  Tmp: TArray<Double>;
begin
  SetLength(Tmp, Cols * Rows);
  SetLength(B, Cols * Rows);
  BlurPassH(S, Cols, Rows, R, Tmp);
  BlurPassV(Tmp, Cols, Rows, R, B);
end;

{ ---------------- routes four to eight ----------------

  Three thresholds are what a recipe sheet carries.  A line that has been
  sampling the same product for years carries more, and the extra ones are not
  variations on a theme - each answers a question the first three cannot:

    R4  two-background ratio  defuses the light gradient that walks across a
                              wide frame, which is what makes R1 useless on a
                              conveyor and R2 unstable on a web
    R5  top-hat               a morphological opening removes everything wider
                              than the structuring element, so what survives is
                              exactly a defect of that size
    R6  gradient, dual level  a scratch is a slope, not a level; hysteresis
                              keeps the faint tail of a groove that a fixed cut
                              throws away
    R7  local contrast ratio  normalises by the local standard deviation, so a
                              coarse grain and a smooth face land on one scale
    R8  blob area gate        the same residual as R3, but a blob under the gate
                              is dust, not a defect - the post-process every AOI
                              line adds and almost no paper mentions

}

function PercentileOf(var A: TArray<Double>; const N: Integer;
  const P: Double): Double;
var
  T: TArray<Double>;
  K: Integer;
begin
  Result := 0;
  if N <= 0 then
    Exit;
  T := Copy(A, 0, N);
  BvSortDblAsc(T);
  K := Trunc(P * (N - 1));
  if K < 0 then
    K := 0;
  if K > N - 1 then
    K := N - 1;
  Result := T[K];
end;

{ grey opening: erode then dilate, separable, radius R }
procedure MorphOpen(const S: TArray<Double>; const Cols, Rows, R: Integer;
  out O: TArray<Double>);
var
  A, B: TArray<Double>;
  X, Y, K, X0, X1, Y0, Y1, N: Integer;
  M: Double;
begin
  N := Cols * Rows;
  SetLength(A, N);
  SetLength(B, N);
  SetLength(O, N);
  for Y := 0 to Rows - 1 do
    for X := 0 to Cols - 1 do
      begin
        M := S[Y * Cols + X];
        X0 := Max(0, X - R);
        X1 := Min(Cols - 1, X + R);
        for K := X0 to X1 do
          if S[Y * Cols + K] < M then
            M := S[Y * Cols + K];
        A[Y * Cols + X] := M;
      end;
  for Y := 0 to Rows - 1 do
    for X := 0 to Cols - 1 do
      begin
        M := A[Y * Cols + X];
        Y0 := Max(0, Y - R);
        Y1 := Min(Rows - 1, Y + R);
        for K := Y0 to Y1 do
          if A[K * Cols + X] < M then
            M := A[K * Cols + X];
        B[Y * Cols + X] := M;
      end;
  for Y := 0 to Rows - 1 do
    for X := 0 to Cols - 1 do
      begin
        M := B[Y * Cols + X];
        X0 := Max(0, X - R);
        X1 := Min(Cols - 1, X + R);
        for K := X0 to X1 do
          if B[Y * Cols + K] > M then
            M := B[Y * Cols + K];
        A[Y * Cols + X] := M;
      end;
  for Y := 0 to Rows - 1 do
    for X := 0 to Cols - 1 do
      begin
        M := A[Y * Cols + X];
        Y0 := Max(0, Y - R);
        Y1 := Min(Rows - 1, Y + R);
        for K := Y0 to Y1 do
          if A[K * Cols + X] > M then
            M := A[K * Cols + X];
        O[Y * Cols + X] := M;
      end;
end;

{ count of points above HI, grown through LO until nothing changes }
function LaggedCount(const M: TArray<Double>; const Cols, Rows: Integer;
  const Hi, Lo: Double): Integer;
var
  Flag: TArray<Boolean>;
  X, Y, K, X0, X1, Y0, Y1, Pass: Integer;
  Changed: Boolean;
begin
  SetLength(Flag, Cols * Rows);
  for K := 0 to Cols * Rows - 1 do
    Flag[K] := M[K] >= Hi;
  for Pass := 1 to 4 do
    begin
      Changed := False;
      for Y := 0 to Rows - 1 do
        for X := 0 to Cols - 1 do
          begin
            K := Y * Cols + X;
            if Flag[K] or (M[K] < Lo) then
              Continue;
            X0 := Max(0, X - 1);
            X1 := Min(Cols - 1, X + 1);
            Y0 := Max(0, Y - 1);
            Y1 := Min(Rows - 1, Y + 1);
            if ((X1 > X) and Flag[K + 1]) or
               ((X0 < X) and Flag[K - 1]) or
               ((Y1 > Y) and Flag[K + Cols]) or
               ((Y0 < Y) and Flag[K - Cols]) then
              begin
                Flag[K] := True;
                Changed := True;
              end;
          end;
      if not Changed then
        Break;
    end;
  Result := 0;
  for K := 0 to Cols * Rows - 1 do
    if Flag[K] then
      Inc(Result);
end;

{ points inside 4-connected blobs of at least Amin points }
function BlobCount(const Mask: TArray<Boolean>; const Cols, Rows: Integer;
  const Amin: Integer): Integer;
var
  Seen: TArray<Boolean>;
  Queue: TArray<Integer>;
  Head, Tail, K, X, Y, X0, X1, Y0, Y1, Cur, Area: Integer;
begin
  SetLength(Seen, Cols * Rows);
  SetLength(Queue, Cols * Rows);
  Result := 0;
  for K := 0 to Cols * Rows - 1 do
    begin
      if Seen[K] or (not Mask[K]) then
        Continue;
      Head := 0;
      Tail := 1;
      Queue[0] := K;
      Seen[K] := True;
      Area := 0;
      while Head < Tail do
        begin
          Cur := Queue[Head];
          Inc(Head);
          Inc(Area);
          Y := Cur div Cols;
          X := Cur mod Cols;
          X0 := Max(0, X - 1);
          X1 := Min(Cols - 1, X + 1);
          Y0 := Max(0, Y - 1);
          Y1 := Min(Rows - 1, Y + 1);
          if (X1 > X) and Mask[Cur + 1] and (not Seen[Cur + 1]) then
            begin
              Seen[Cur + 1] := True;
              Queue[Tail] := Cur + 1;
              Inc(Tail);
            end;
          if (X0 < X) and Mask[Cur - 1] and (not Seen[Cur - 1]) then
            begin
              Seen[Cur - 1] := True;
              Queue[Tail] := Cur - 1;
              Inc(Tail);
            end;
          if (Y1 > Y) and Mask[Cur + Cols] and (not Seen[Cur + Cols]) then
            begin
              Seen[Cur + Cols] := True;
              Queue[Tail] := Cur + Cols;
              Inc(Tail);
            end;
          if (Y0 < Y) and Mask[Cur - Cols] and (not Seen[Cur - Cols]) then
            begin
              Seen[Cur - Cols] := True;
              Queue[Tail] := Cur - Cols;
              Inc(Tail);
            end;
        end;
      if Area >= Amin then
        Inc(Result, Area);
    end;
end;

procedure ReadFov(const Ras: TMRaster; const X0, Y0, X1, Y1, AW, Cue: Integer;
  const Spec: TBvSpec; out F: TBvFov);
var
  StepX, StepY, Step, W, H, X, Y, I, N, NB, Total, Bucket: Integer;
  Cols, Rows, RW: Integer;
  S, BG, E: TArray<Double>;
  Sorted: TArray<Double>;
  Hist: array [0 .. 63] of Integer;
  Sum, Med, Mad, Th2, Th3, Lo, Hi: Double;
  Sum1, Sum2, Sum3: Double;
  Cnt1, Cnt2, Cnt3: Integer;
  RC, K, K1, Amin: Integer;
  BG2, Q, TH, GXp, GYp, MG, Z, S2, B2, Sig: TArray<Double>;
  Cnt: array [0 .. BvMaxRoute - 1] of Integer;
  MedX, MadX, ThX, Diag: Double;
  Mask: TArray<Boolean>;
begin
  F := Default(TBvFov);
  W := X1 - X0;
  H := Y1 - Y0;
  if (W < 8) or (H < 8) then
    Exit;
  Step := Max(1, W div Max(16, AW));
  StepX := Step;
  StepY := Step;
  N := (W div StepX) * (H div StepY);
  if N < 16 then
    Exit;
  SetLength(S, N);
  I := 0;
  for Y := 0 to (H div StepY) - 1 do
    for X := 0 to (W div StepX) - 1 do
      begin
        S[I] := CueAt(Ras, X0 + X * StepX, Y0 + Y * StepY, StepX, Cue);
        Inc(I);
      end;

  Sum := 0;
  Lo := 1;
  Hi := 0;
  for I := 0 to N - 1 do
    begin
      Sum := Sum + S[I];
      if S[I] < Lo then
        Lo := S[I];
      if S[I] > Hi then
        Hi := S[I];
    end;
  F.Med := 0;
  F.Mad := 0;

  { QC: a flat cell has no reading.  Spread, not level, is what matters. }
  if (Hi - Lo) >= Spec.MinContrast then
    F.QcOk := True;

  { R1: the recipe threshold }
  Cnt1 := 0;
  for I := 0 to N - 1 do
    if S[I] > 0.45 then
      Inc(Cnt1);

  { R2: Otsu over this cell's own histogram }
  for I := 0 to 63 do
    Hist[I] := 0;
  Total := 0;
  for I := 0 to N - 1 do
    begin
      Bucket := Trunc(S[I] * 63.999);
      if Bucket < 0 then
        Bucket := 0;
      if Bucket > 63 then
        Bucket := 63;
      Inc(Hist[Bucket]);
      Inc(Total);
    end;
  Th2 := OtsuCut(Hist, Total);
  if (Th2 < 0.20) or (Th2 > 0.80) then
    Th2 := 0.45;
  Cnt2 := 0;
  for I := 0 to N - 1 do
    if S[I] > Th2 then
      Inc(Cnt2);

  { R3: what stands out from its own neighbourhood.  The cue alone is a level,
    and a level says nothing - a dark fabric is dark all over.  Subtracting a
    local background leaves only what is locally wrong, and median + 3.5 MAD
    over that residual survives both a light gradient and a speck of dust. }
  Cols := W div StepX;
  Rows := H div StepY;
  RW := Max(2, Cols div 16);
  LocalBackground(S, Cols, Rows, RW, BG);
  SetLength(E, N);
  for I := 0 to N - 1 do
    E[I] := S[I] - BG[I];
  SetLength(Sorted, N);
  for I := 0 to N - 1 do
    Sorted[I] := E[I];
  Med := MedianOf(Sorted, N);
  for I := 0 to N - 1 do
    Sorted[I] := Abs(E[I] - Med);
  Mad := MedianOf(Sorted, N);
  Th3 := Med + 3.5 * Mad;
  if Th3 < Spec.ResidualFloor then
    Th3 := Spec.ResidualFloor;
  Cnt3 := 0;
  for I := 0 to N - 1 do
    if E[I] > Th3 then
      Inc(Cnt3);

  F.Med := Med;
  F.Mad := Mad;
  Sum1 := Cnt1 * 100.0 / N;
  Sum2 := Cnt2 * 100.0 / N;
  Sum3 := Cnt3 * 100.0 / N;
  if not F.QcOk then
    begin
      { still recorded, but it does not score: a flat cell is not evidence }
      Sum1 := 0;
      Sum2 := 0;
      Sum3 := 0;
    end;
  F.A1 := Sum1;
  F.A2 := Sum2;
  F.A3 := Sum3;
  F.P1 := Score4(Sum1, Spec.WarnPct, Spec.FailPct);
  F.P2 := Score4(Sum2, Spec.WarnPct, Spec.FailPct);
  F.P3 := Score4(Sum3, Spec.WarnPct, Spec.FailPct);

  { ---- routes four to eight, computed only when the lot asks for them ---- }
  Cnt[0] := Cnt1;
  Cnt[1] := Cnt2;
  Cnt[2] := Cnt3;
  for K := 3 to BvMaxRoute - 1 do
    Cnt[K] := 0;

  RC := Spec.RouteCount;
  if (RC <= 0) or (RC > BvMaxRoute) then
    RC := 3;

  if RC >= 4 then
    begin
      { R4: ratio against a much wider background.  A gradient across the frame
        cancels in the ratio, which is the whole point. }
      LocalBackground(S, Cols, Rows, Max(RW * 3, Cols div 3), BG2);
      SetLength(Q, N);
      for I := 0 to N - 1 do
        Q[I] := (S[I] + 0.02) / (BG2[I] + 0.02);
      SetLength(Sorted, N);
      for I := 0 to N - 1 do
        Sorted[I] := Q[I];
      MedX := MedianOf(Sorted, N);
      for I := 0 to N - 1 do
        Sorted[I] := Abs(Q[I] - MedX);
      MadX := MedianOf(Sorted, N);
      ThX := MedX + 3.0 * MadX;
      if ThX < 1.04 then
        ThX := 1.04;
      for I := 0 to N - 1 do
        if Q[I] > ThX then
          Inc(Cnt[3]);
    end;

  if RC >= 5 then
    begin
      { R5: top-hat.  Anything wider than the element is background, so this
        route is blind to a broad stain and sharp on a pin-hole. }
      MorphOpen(E, Cols, Rows, Max(1, Cols div 24), TH);
      for I := 0 to N - 1 do
        TH[I] := E[I] - TH[I];
      SetLength(Sorted, N);
      for I := 0 to N - 1 do
        Sorted[I] := TH[I];
      MedX := MedianOf(Sorted, N);
      for I := 0 to N - 1 do
        Sorted[I] := Abs(TH[I] - MedX);
      MadX := MedianOf(Sorted, N);
      ThX := MedX + 3.0 * MadX;
      if ThX < Spec.ResidualFloor * 0.5 then
        ThX := Spec.ResidualFloor * 0.5;
      for I := 0 to N - 1 do
        if TH[I] > ThX then
          Inc(Cnt[4]);
    end;

  if RC >= 6 then
    begin
      { R6: gradient with hysteresis.  A scratch has a faint tail; a single cut
        at the strong level keeps only the peak of it. }
      SetLength(GXp, N);
      SetLength(GYp, N);
      SetLength(MG, N);
      for Y := 0 to Rows - 1 do
        for X := 0 to Cols - 1 do
          begin
            K1 := Y * Cols + X;
            if X + 1 < Cols then
              GXp[K1] := S[K1 + 1] - S[K1]
            else
              GXp[K1] := 0;
            if Y + 1 < Rows then
              GYp[K1] := S[K1 + Cols] - S[K1]
            else
              GYp[K1] := 0;
            MG[K1] := Abs(GXp[K1]) + Abs(GYp[K1]);
          end;
      SetLength(Sorted, N);
      for I := 0 to N - 1 do
        Sorted[I] := MG[I];
      MedX := MedianOf(Sorted, N);
      for I := 0 to N - 1 do
        Sorted[I] := Abs(MG[I] - MedX);
      MadX := MedianOf(Sorted, N);
      ThX := MedX + 4.0 * MadX;
      if ThX < Spec.ResidualFloor * 0.5 then
        ThX := Spec.ResidualFloor * 0.5;
      Cnt[5] := LaggedCount(MG, Cols, Rows, ThX, ThX / 2.5);
    end;

  if RC >= 7 then
    begin
      { R7: divide the residual by the local spread, so a coarse grain and a
        smooth face are read on one scale. }
      SetLength(S2, N);
      for I := 0 to N - 1 do
        S2[I] := S[I] * S[I];
      LocalBackground(S2, Cols, Rows, RW, B2);
      SetLength(Sig, N);
      SetLength(Z, N);
      for I := 0 to N - 1 do
        begin
          Diag := B2[I] - BG[I] * BG[I];
          if Diag < 0 then
            Diag := 0;
          Sig[I] := Sqrt(Diag);
          Z[I] := E[I] / (Sig[I] + 0.03);
        end;
      for I := 0 to N - 1 do
        if Z[I] > 3.0 then
          Inc(Cnt[6]);
    end;

  if RC >= 8 then
    begin
      { R8: the same residual as R3, but a blob under the gate is dust. }
      SetLength(Mask, N);
      for I := 0 to N - 1 do
        Mask[I] := E[I] > Th3;
      Amin := Max(3, N div 400);
      Cnt[7] := BlobCount(Mask, Cols, Rows, Amin);
    end;

  for K := 0 to BvMaxRoute - 1 do
    begin
      if F.QcOk then
        F.A[K] := Cnt[K] * 100.0 / N
      else
        F.A[K] := 0;
      F.PR[K] := Score4(F.A[K], Spec.WarnPct, Spec.FailPct);
    end;
end;

function FitsMask(const FileName, Mask: string): Boolean;
var
  Ext: string;
  M: TArray<string>;
  I: Integer;
begin
  Result := False;
  Ext := LowerCase(ExtractFileExt(FileName));
  if Ext = '.gray8' then
    Exit(False);
  M := BvSplitSemi(Mask);
  for I := 0 to High(M) do
    if (M[I] <> '') and (Ext = LowerCase(M[I])) then
      Exit(True);
end;

function RunBatchVision(const ADir, AMask: string; const ASpec: TBvSpec;
  out R: TBvResult): Boolean;
var
  Files: TArray<string>;
  Ras: TMRaster;
  I, P, GX, GY, Rr, Cc, Fx, Fy, N, FovIdx: Integer;
  X0, Y0, X1, Y1, PW, PH: Integer;
  Thumbs: TArray<TMRaster>;
  LocalFovs: TArray<TArray<TBvFov>>;
  TotalFields: Integer;
  LocalSpec: TBvSpec;
  T0: TDateTime;
  Sum, MaxA: Double;
  Pts1, Pts2, Pts3: Integer;
  RC, KT: Integer;
  Pts: array [0 .. BvMaxRoute - 1] of Integer;
  PRV: Integer;
  F: TBvFov;

  { Phase 2 as a nested procedure: fpc 3.2.2 has no anonymous methods, and
    it also keeps the frame body a plain subroutine that a debugger can step
    into.  Integer index to match TFPCParallel_P32. }
  procedure DoFrame(PP: Integer);
  var
    Rr2, Cc2, KK, PWa, PHa, FX0, FY0, FX1, FY1: Integer;
    FF: TBvFov;
  begin
    if Thumbs[PP] = nil then
      Exit;
    PWa := Thumbs[PP].Width;
    PHa := Thumbs[PP].Height;
    SetLength(LocalFovs[PP], GX * GY);
    KK := 0;
    for Rr2 := 0 to GY - 1 do
      for Cc2 := 0 to GX - 1 do
        begin
          FX0 := Cc2 * PWa div GX;
          FX1 := (Cc2 + 1) * PWa div GX;
          FY0 := Rr2 * PHa div GY;
          FY1 := (Rr2 + 1) * PHa div GY;
          ReadFov(Thumbs[PP], FX0, FY0, FX1, FY1, LocalSpec.AnalyseWidth,
            Ord(LocalSpec.Cue), LocalSpec, FF);
          FF.Photo := PP;
          FF.Row := Rr2;
          FF.Col := Cc2;
          LocalFovs[PP][KK] := FF;
          Inc(KK);
        end;
  end;
begin
  R := Default(TBvResult);
  R.Spec := ASpec;
  Result := False;
  RC := ASpec.RouteCount;
  if (RC <= 0) or (RC > BvMaxRoute) then
    RC := 3;
  { The verdict comes from one route, not from all of them: a line may read the
    lot eight ways and still sign the roll off on the single cut its own history
    agrees with.  0 means "the richest one", which is the last. }
  PRV := ASpec.PrimaryRoute;
  if (PRV <= 0) or (PRV > RC) then
    PRV := RC;
  R.RouteCount := RC;
  R.PrimaryRoute := PRV;
  LocalSpec := ASpec;
  LocalSpec.RouteCount := RC;
  LocalSpec.PrimaryRoute := PRV;
  if not BvDirExists(ADir) then
    begin
      R.Note := 'folder missing: ' + ADir;
      Exit;
    end;
  T0 := Now;

  Files := BvListFiles(ADir);
  { keep the folder order stable so two runs are comparable }
  for I := 0 to High(Files) do
    if not FitsMask(Files[I], AMask) then
      Files[I] := '';
  N := 0;
  for I := 0 to High(Files) do
    if Files[I] <> '' then
      begin
        Files[N] := Files[I];
        Inc(N);
      end;
  SetLength(Files, N);
  BvSortStrAsc(Files);

  GX := Max(1, ASpec.GridX);
  GY := Max(1, ASpec.GridY);
  SetLength(R.Photos, Length(Files));
  R.PhotoCount := 0;
  R.FovCount := 0;
  Pts1 := 0;
  Pts2 := 0;
  Pts3 := 0;
  Sum := 0;
  MaxA := 0;
  R.WorstPhoto := -1;
  R.WorstFov := -1;

  { Phase 1, serial: decode every frame once.  The raster loader is not probed
    for thread safety, so it stays on this thread; the arithmetic below is what
    actually costs, and that part runs in parallel. }
  for P := 0 to High(Files) do
    begin
      Ras := NewRaster;
      try
        try
          Ras.LoadFromFile(Files[P]);
        except
          DisposeObject(Ras);
          Ras := nil;
        end;
        if (Ras = nil) or (Ras.Width < 32) or (Ras.Height < 32) then
          begin
            Inc(R.Rejected);
            Continue;
          end;

        Inc(R.PhotoCount);
        R.Photos[P].FileName := ExtractFileName(Files[P]);
        R.Photos[P].Title := ChangeFileExt(ExtractFileName(Files[P]), '');
        R.Photos[P].Width := Ras.Width;
        R.Photos[P].Height := Ras.Height;
        R.Photos[P].Thumb := Ras;
        Ras := nil;                       { ownership moves into the result }
      finally
        if Ras <> nil then
          DisposeObject(Ras);
      end;
    end;

  { Phase 2, parallel: frames are independent and the fields inside a frame
    share nothing but its raster, so one frame is one unit of work. }
  SetLength(Thumbs, Length(Files));
  for I := 0 to High(Files) do
    Thumbs[I] := R.Photos[I].Thumb;
  SetLength(LocalFovs, Length(Files));
  for KT := 0 to BvMaxRoute - 1 do
    Pts[KT] := 0;
  { serial order into LocalFovs, parallel work inside; the fold in phase 3
    keeps frame order, so both paths give identical results. }
  {$IFDEF FPC}
  FPCParallelFor(DoFrame, 0, High(Files));
  {$ELSE FPC}
  DelphiParallelFor(procedure (PP: Integer)
    var
      Rr2, Cc2, KK, PWa, PHa, FX0, FY0, FX1, FY1: Integer;
      FF: TBvFov;
    begin
      if Thumbs[PP] = nil then
        Exit;
      PWa := Thumbs[PP].Width;
      PHa := Thumbs[PP].Height;
      SetLength(LocalFovs[PP], GX * GY);
      KK := 0;
      for Rr2 := 0 to GY - 1 do
        for Cc2 := 0 to GX - 1 do
          begin
            FX0 := Cc2 * PWa div GX;
            FX1 := (Cc2 + 1) * PWa div GX;
            FY0 := Rr2 * PHa div GY;
            FY1 := (Rr2 + 1) * PHa div GY;
            ReadFov(Thumbs[PP], FX0, FY0, FX1, FY1, LocalSpec.AnalyseWidth,
              Ord(LocalSpec.Cue), LocalSpec, FF);
            FF.Photo := PP;
            FF.Row := Rr2;
            FF.Col := Cc2;
            LocalFovs[PP][KK] := FF;
            Inc(KK);
          end;
    end, 0, High(Files));
  {$ENDIF FPC}

  { Phase 3, serial: fold the fields back in frame order so the two paths give
    byte-identical results. }
  TotalFields := 0;
  for P := 0 to High(LocalFovs) do
    Inc(TotalFields, Length(LocalFovs[P]));
  SetLength(R.Fovs, TotalFields);
  FovIdx := 0;
  for P := 0 to High(Files) do
    begin
      if R.Photos[P].Thumb = nil then
        Continue;
      R.Photos[P].Fovs := 0;
      R.Photos[P].Bad := 0;
      R.Photos[P].Pts1 := 0;
      R.Photos[P].Pts2 := 0;
      R.Photos[P].Pts3 := 0;
      for KT := 0 to BvMaxRoute - 1 do
        R.Photos[P].Pt[KT] := 0;

      for I := 0 to High(LocalFovs[P]) do
        begin
          F := LocalFovs[P][I];
          R.Fovs[FovIdx] := F;
          Inc(R.Photos[P].Fovs);
          if not F.QcOk then
            Inc(R.Photos[P].Bad);
          Inc(R.Photos[P].Pts1, F.P1);
          Inc(R.Photos[P].Pts2, F.P2);
          Inc(R.Photos[P].Pts3, F.P3);
          Inc(Pts1, F.P1);
          Inc(Pts2, F.P2);
          Inc(Pts3, F.P3);
          for KT := 0 to RC - 1 do
            begin
              Inc(R.Photos[P].Pt[KT], F.PR[KT]);
              Inc(Pts[KT], F.PR[KT]);
            end;
          Sum := Sum + F.A[PRV - 1];
          if F.A[PRV - 1] > MaxA then
            begin
              MaxA := F.A[PRV - 1];
              R.WorstPhoto := P;
              R.WorstFov := FovIdx;
            end;
          { every field lands in exactly one bucket, 1 point included }
          case F.PR[PRV - 1] of
            0: Inc(R.PassN);
            1, 2: Inc(R.WarnN);
          else
            Inc(R.FailN);
          end;
          Inc(R.FovCount);
          Inc(FovIdx);
        end;

        R.Photos[P].Yard1 := BvYard(R.Photos[P].Pts1, R.Photos[P].Fovs);
        R.Photos[P].Yard2 := BvYard(R.Photos[P].Pts2, R.Photos[P].Fovs);
        R.Photos[P].Yard3 := BvYard(R.Photos[P].Pts3, R.Photos[P].Fovs);
        for KT := 0 to RC - 1 do
          R.Photos[P].Yd[KT] := BvYard(R.Photos[P].Pt[KT],
            R.Photos[P].Fovs);
        R.Photos[P].Verdict := BvVerdictOf(R.Photos[P].Yd[PRV - 1],
          ASpec.DowngradeAt, ASpec.RejectAt);
    end;

  R.Pts1 := Pts1;
  R.Pts2 := Pts2;
  R.Pts3 := Pts3;
  R.Yard1 := BvYard(Pts1, R.FovCount);
  R.Yard2 := BvYard(Pts2, R.FovCount);
  R.Yard3 := BvYard(Pts3, R.FovCount);
  for KT := 0 to RC - 1 do
    begin
      R.Pt[KT] := Pts[KT];
      R.Yd[KT] := BvYard(Pts[KT], R.FovCount);
    end;
  if R.FovCount > 0 then
    R.MeanArea := Sum / R.FovCount;
  R.MaxArea := MaxA;
  R.Seconds := (Now - T0) * 86400.0;
  R.Note := Format('%d 张 · %d 个视场 · %.2f 秒',
    [R.PhotoCount, R.FovCount, R.Seconds]);
  Result := R.FovCount > 0;
end;

procedure FreeBatchVision(var R: TBvResult);
var
  I: Integer;
begin
  for I := 0 to High(R.Photos) do
    if R.Photos[I].Thumb <> nil then
      begin
        DisposeObject(R.Photos[I].Thumb);
        R.Photos[I].Thumb := nil;
      end;
  R := Default(TBvResult);
end;

function BvToCsv(const R: TBvResult; const FileName: string): Integer;
var
  L: TStringList;
  I: Integer;
  F: TBvFov;
  QcText: string;
  Buf: UTF8String;
  FS: TFileStream;
const
  Bom: array [0 .. 2] of Byte = ($EF, $BB, $BF);
begin
  Result := 0;
  L := TStringList.Create;
  try
    L.Add('photo,fov,row,col,area_r1,area_r2,area_r3,pts_r1,pts_r2,pts_r3,qc');
    for I := 0 to High(R.Fovs) do
      begin
        F := R.Fovs[I];
        if F.QcOk then
          QcText := 'ok'
        else
          QcText := 'flat';
        L.Add(Format('%s,%d,%d,%d,%.2f,%.2f,%.2f,%d,%d,%d,%s', [
          R.Photos[F.Photo].FileName, I, F.Row, F.Col,
          F.A1, F.A2, F.A3, F.P1, F.P2, F.P3,
          QcText]));
        Inc(Result);
      end;
    L.Add('');
    L.Add('photo,fovs,bad,pts_r1,pts_r2,pts_r3,yard_r1,yard_r2,yard_r3,verdict');
    for I := 0 to High(R.Photos) do
      L.Add(Format('%s,%d,%d,%d,%d,%d,%.1f,%.1f,%.1f,%s', [
        R.Photos[I].FileName, R.Photos[I].Fovs, R.Photos[I].Bad,
        R.Photos[I].Pts1, R.Photos[I].Pts2, R.Photos[I].Pts3,
        R.Photos[I].Yard1, R.Photos[I].Yard2, R.Photos[I].Yard3,
        BvVerdictText(R.Photos[I].Verdict)]));
    { fpc 3.2.2 has no TStrings.SaveToFile overload that takes an encoding,
      and the file names in this csv are Chinese: Excel reads utf-8 as ansi
      unless the bom is there, so it is written by hand. }
    Buf := UTF8Encode(L.Text);
    FS := TFileStream.Create(FileName, fmCreate);
    try
      FS.WriteBuffer(Bom, SizeOf(Bom));
      if Length(Buf) > 0 then
        FS.WriteBuffer(Buf[1], Length(Buf));
    finally
      FS.Free;
    end;
  finally
    L.Free;
  end;
end;

function BvSummary(const R: TBvResult): string;
begin
  Result := Format('%d 张 / %d 视场 / 合格 %d · 警示 %d · 超限 %d / %.1f 分每百视场',
    [R.PhotoCount, R.FovCount, R.PassN, R.WarnN, R.FailN, R.Yard3]);
end;

end.
