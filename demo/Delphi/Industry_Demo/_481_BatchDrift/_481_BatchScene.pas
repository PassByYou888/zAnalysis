unit _481_BatchScene;

{

  481 - a lot, not a part.

  480 judged one lens twice: same object, two shots, is it still the same place.
  481 goes one step out: twenty four parts off one line, one fixture, one
  exposure.  Nothing moves much and nobody is comparing two photographs of the
  same thing - which is exactly why the question changes.

  The question is not "is this part good".  It is "is this line still where it
  was".  Those two answers come apart, and the gap is the demo:

    per part    each part against a template, local residuals, one adaptive
                threshold.  Twenty three pass; the one with a real pit fails.
                The drift never shows, because drift is a slow whole-field
                offset and the template is rebuilt from the same drifting lot -
                a frog in a pot of warming water.
    per lot     each part's whole-field offset against part number, with
                control limits taken from the first fourteen parts.  The limit
                breaks at part 17, seven parts before anything looked wrong.

  Four things had to be right, and each one is a page:

    template    one part is not a template.  The first part of a lot always has
                its own two marks, and a single-part template turns those two
                into forty six "changes" across the lot.  The template is a
                per-pixel trimmed mean of the aligned lot: with 24 samples a
                defect is the maximum, so dropping max and min drops it.
    alignment   this part carries no fiducials, it is a plain disc.  Placement
                repeats to about 1.5 px, so alignment is a projection
                correlation: sum each column and each row, slide the profiles,
                take the peak, interpolate the sub-pixel part.
    threshold   a fixed level is a ruler that ignores the part.  The residual
                scale is measured per lot (MAD), the threshold is six of those,
                and carrying the old fixed 12 costs exactly one missed defect.
    trend       a slope, not a pass mark.  A part can sit inside every limit
                while the lot slides.  The numbers that say so are the slope
                over the last ten parts and the part where the limit first
                broke.

  Everything is synthetic and says so.  What is not synthetic is the order of
  the steps and the fact that the two verdicts are allowed to disagree.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.Types,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  _481_BatchDeck;

const
  CImg = 640;
  Ccx = 320;
  Ccy = 320;
  RLens = 300;
  PxMM = 0.05;
  LotN = 24;
  DefMax = 3;
  { the drift starts at this part and climbs this much per part }
  DriftStart = 14;
  DriftPer = 0.32;
  BaseLevel = 100.0;
  NoiseA = 2.2;
  { six sigma of a MAD estimate, and the fixed level 480 used to carry }
  ThSigma = 6.0;
  ThrFixed = 12.0;
  { a blob has to be this big before it counts as a defect }
  MinArea = 12;

type
  TBlob = record
    Cx, Cy: Double;
    Area: Integer;
    Peak: Double;
  end;

  TSlice = record
    { the truth: a whole-field offset in levels, a placement in px, and the
      local marks planted on this part }
    Bias: Double;
    Jx, Jy: Double;
    DefN: Integer;
    DefX: array [0 .. DefMax - 1] of Double;
    DefY: array [0 .. DefMax - 1] of Double;
    DefPeak: array [0 .. DefMax - 1] of Double;
    { what the chain measured }
    Meas: Double;
    AlX, AlY: Double;
    Resid: Double;
    Local: Integer;
    Sev: Double;
    Ok: Boolean;
    Breach: Boolean;
  end;

  TBatchScene = class
  private
    FLot: array [0 .. LotN - 1] of TArray<Byte>;
    FTmpl: TArray<Double>;
    FSlice: array [0 .. LotN - 1] of TSlice;
    FThumb: array [0 .. LotN - 1] of TMRaster;
    FRasTmpl: TMRaster;
    FRasFirst: TMRaster;
    FRasBefore: TMRaster;
    FRasAfter: TMRaster;
    FSeed: Cardinal;
    FSigma: Double;
    FThr: Double;
    FSlip: Double;
    FAlErr: Double;
    FResid: Double;
    FResidUn: Double;
    FProfAl: array [0 .. 29] of Double;
    FProfUn: array [0 .. 29] of Double;
    FMissed: Integer;
    FPhantom: Integer;
    FClean: Integer;
    FNgSlice: Integer;
    FOk: Integer;
    FNg: Integer;
    FSlopeSeg: Double;
    FSlopeAll: Double;
    FBreach: Integer;
    FLimitLo, FLimitHi, FLimitMid: Double;
    FDriftEnd: Double;
    FVerdict: string;
    FFrameMs: Double;
    FReport: string;
    FHist: array [0 .. 96] of Integer;
    FHistMax: Integer;
    FHistSlice: Integer;
    procedure Page1(const C: TLearnCanvas; const W, H: Integer);
    procedure Page2(const C: TLearnCanvas; const W, H: Integer);
    procedure Page3(const C: TLearnCanvas; const W, H: Integer);
    procedure Page4(const C: TLearnCanvas; const W, H: Integer);
    procedure Page5(const C: TLearnCanvas; const W, H: Integer);
    procedure Page6(const C: TLearnCanvas; const W, H: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    procedure Render(const C: TLearnCanvas; const W, H: Integer;
      const Page: Integer);
    procedure WriteCsv(const AFile: string);
    function Report: string;
    function NextRand: Double;
  end;

implementation

{ ---- helpers, declared before the methods that use them ------------------ }

function ShiftImage(const Src: TArray<Byte>; const Dx, Dy: Double): TArray<Byte>;
  forward;
procedure Profiles(const Src: TArray<Byte>; out Col, Row: TArray<Double>);
  forward;
function BestShift(const A, B: TArray<Double>; const MaxS: Integer;
  out Sub: Double): Integer; forward;
function BoxMean(const Src: TArray<Double>; const R: Integer): TArray<Double>;
  forward;
function SplitDiff(const Src: TArray<Byte>; const Tmpl: TArray<Double>;
  const AlX, AlY: Double; out High: TArray<Double>): Double; forward;
function FindBlobs(const H: TArray<Double>; const Thr: Double;
  out Lst: TArray<TBlob>): Integer; forward;
procedure Card(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, Sub: string; const Accent: TRColor); forward;
procedure Bar(const C: TLearnCanvas; const X, Y, W, H, V, VMax: Integer;
  const Col: TRColor); forward;
procedure Tag(const C: TLearnCanvas; const X, Y: Integer; const T: string;
  const Col: TRColor); forward;

function SevColor(const N: Integer): TRColor;
begin
  case N of
    0: Result := $00605040;
    1: Result := $00708040;
    2: Result := $00C0A030;
    3: Result := $00E08020;
  else
    Result := $00E04030;
  end;
end;

procedure Para(const C: TLearnCanvas; const X, Y, MaxW, Size, LineH: Integer;
  const Col: TRColor; const Text: string);
var
  P, MaxC, Line, L: Integer;
begin
  { CJK has no spaces, so a paragraph wraps by character count; the ASCII
    inside is short (numbers and units) and survives it }
  MaxC := Max(8, MaxW div (Size + 1));
  L := Length(Text);
  P := 1;
  Line := 0;
  while P <= L do
    begin
      C.DrawText(Copy(Text, P, MaxC), X, Y + Line * LineH, Size, Col);
      Inc(P, MaxC);
      Inc(Line);
    end;
end;

procedure Card(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, Sub: string; const Accent: TRColor);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.FillRect(X, Y, X + 3, Y + H, Accent);
  C.DrawText(Title, X + 18, Y + 14, 13, VDemoText);
  if Sub <> '' then
      C.DrawText(Sub, X + 18, Y + 38, 10, VDemoMuted);
end;

procedure Bar(const C: TLearnCanvas; const X, Y, W, H, V, VMax: Integer;
  const Col: TRColor);
var
  N: Integer;
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoGrid);
  if VMax <= 0 then
      Exit;
  N := Round(W * V / VMax);
  if N > W then
      N := W;
  if N > 0 then
      C.FillRect(X, Y, X + N, Y + H, Col);
end;

procedure Tag(const C: TLearnCanvas; const X, Y: Integer; const T: string;
  const Col: TRColor);
begin
  C.FillRect(X, Y, X + 62, Y + 18, Col);
  C.DrawTextFit(T, X + 6, Y + 4, 9, 54, VDemoBg);
end;

{ the raw levels sit in 100..121: on a 0..255 grey nothing is visible, so the
  window is stretched to 88..124 and the drift shows as a visible brightening
  from the first row of thumbnails to the last }
function LevelColor(const V: Double): TRColor;
var
  G: Integer;
begin
  { a 14-level window: the dome is 18, so the centre clips, but the drift is 3
    levels and it has to be visible next to it }
  G := Round((V - 97) * 255 / 13);
  G := Max(0, Min(255, G));
  Result := RColor(G, G, G);
end;

{ the 360 px panels keep a wider window: at that size the noise is visible on
  its own and a 14 level stretch would turn it into gravel }
function PanelColor(const V: Double): TRColor;
var
  G: Integer;
begin
  G := Round((V - 95) * 255 / 22);
  G := Max(0, Min(255, G));
  Result := RColor(G, G, G);
end;

{ bilinear shift of a whole frame, used once per part at generation time }
function ShiftImage(const Src: TArray<Byte>; const Dx, Dy: Double): TArray<Byte>;
var
  Ix, Iy, X0, Y0, X1, Y1: Integer;
  Fx, Fy, V: Double;
begin
  SetLength(Result, CImg * CImg);
  for Iy := 0 to CImg - 1 do
    for Ix := 0 to CImg - 1 do
      begin
        Fx := Ix - Dx;
        Fy := Iy - Dy;
        if (Fx < 0) or (Fy < 0) or (Fx > CImg - 1) or (Fy > CImg - 1) then
          begin
            Result[Iy * CImg + Ix] := 3;
            Continue;
          end;
        X0 := Trunc(Fx);
        Y0 := Trunc(Fy);
        X1 := Min(CImg - 1, X0 + 1);
        Y1 := Min(CImg - 1, Y0 + 1);
        Fx := Fx - X0;
        Fy := Fy - Y0;
        V := Src[Y0 * CImg + X0] * (1 - Fx) * (1 - Fy) +
          Src[Y0 * CImg + X1] * Fx * (1 - Fy) +
          Src[Y1 * CImg + X0] * (1 - Fx) * Fy +
          Src[Y1 * CImg + X1] * Fx * Fy;
        Result[Iy * CImg + Ix] := Max(0, Min(255, Round(V)));
      end;
end;

{ column sums and row sums: a defect touches a handful of pixels, a projection
  touches a whole line, so the profiles are about placement and not about the
  parts of the picture that changed }
procedure Profiles(const Src: TArray<Byte>; out Col, Row: TArray<Double>);
var
  Ix, Iy: Integer;
begin
  SetLength(Col, CImg);
  SetLength(Row, CImg);
  for Ix := 0 to CImg - 1 do
      Col[Ix] := 0;
  for Iy := 0 to CImg - 1 do
      Row[Iy] := 0;
  for Iy := 0 to CImg - 1 do
    for Ix := 0 to CImg - 1 do
      begin
        Col[Ix] := Col[Ix] + Src[Iy * CImg + Ix];
        Row[Iy] := Row[Iy] + Src[Iy * CImg + Ix];
      end;
  { correlate the difference, not the profile.  A 640-wide dome is almost the
    same curve wherever it sits, so the raw sums carry no placement; the step at
    the rim and the three rings are what carry it.  Differencing also cancels a
    constant level change, which is exactly the drift we are trying to leave
    out of the alignment }
  for Ix := CImg - 1 downto 1 do
      Col[Ix] := Col[Ix] - Col[Ix - 1];
  Col[0] := 0;
  for Iy := CImg - 1 downto 1 do
      Row[Iy] := Row[Iy] - Row[Iy - 1];
  Row[0] := 0;
end;

{ the integer shift that best lines A up with B, plus the sub-pixel part from
  the parabola through the peak and its two neighbours }
function BestShift(const A, B: TArray<Double>; const MaxS: Integer;
  out Sub: Double): Integer;
var
  S, I, N, Best: Integer;
  MA, MB, Sum, BestV: Double;
  V: array [-12 .. 12] of Double;
begin
  N := Length(A);
  MA := 0;
  for I := 0 to N - 1 do
      MA := MA + A[I];
  MA := MA / N;

  for S := -MaxS to MaxS do
    begin
      Sum := 0;
      MB := 0;
      for I := 0 to N - 1 do
        if (I + S >= 0) and (I + S <= N - 1) then
            MB := MB + B[I + S];
      MB := MB / N;
      for I := 0 to N - 1 do
        if (I + S >= 0) and (I + S <= N - 1) then
            Sum := Sum + (A[I] - MA) * (B[I + S] - MB);
      V[S] := Sum;
    end;

  Best := 0;
  BestV := V[0];
  for S := -MaxS to MaxS do
    if V[S] > BestV then
      begin
        BestV := V[S];
        Best := S;
      end;
  Sub := 0;
  if (Best > -MaxS) and (Best < MaxS) then
    begin
      Sum := V[Best - 1] - 2 * V[Best] + V[Best + 1];
      if Abs(Sum) > 1E-9 then
          Sub := 0.5 * (V[Best - 1] - V[Best + 1]) / Sum;
      if Abs(Sub) > 0.5 then
          Sub := 0;
    end;
  Result := Best;
end;

{ mean of a square window from an integral image: the slow field of the
  difference is drift, the fast field that is left is a defect, and this is the
  whole of the separation }
function BoxMean(const Src: TArray<Double>; const R: Integer): TArray<Double>;
var
  Ix, Iy, W, X0, X1, Y0, Y1: Integer;
  II: TArray<Double>;
  S: Double;
begin
  W := CImg + 1;
  SetLength(II, W * W);
  for Iy := 0 to CImg do
      II[Iy * W] := 0;
  for Ix := 0 to CImg do
      II[Ix] := 0;
  for Iy := 0 to CImg - 1 do
    begin
      S := 0;
      for Ix := 0 to CImg - 1 do
        begin
          S := S + Src[Iy * CImg + Ix];
          II[(Iy + 1) * W + (Ix + 1)] := II[Iy * W + (Ix + 1)] + S;
        end;
    end;
  SetLength(Result, CImg * CImg);
  for Iy := 0 to CImg - 1 do
    for Ix := 0 to CImg - 1 do
      begin
        X0 := Max(0, Ix - R);
        X1 := Min(CImg - 1, Ix + R);
        Y0 := Max(0, Iy - R);
        Y1 := Min(CImg - 1, Iy + R);
        S := II[(Y1 + 1) * W + (X1 + 1)] - II[Y0 * W + (X1 + 1)] -
          II[(Y1 + 1) * W + X0] + II[Y0 * W + X0];
        Result[Iy * CImg + Ix] := S / ((X1 - X0 + 1) * (Y1 - Y0 + 1));
      end;
end;

{ the aligned difference of one part against a template, split into the slow
  field and what is left.  Returns the slow field's mean over the disc, which
  is that part's drift in levels }
function SplitDiff(const Src: TArray<Byte>; const Tmpl: TArray<Double>;
  const AlX, AlY: Double; out High: TArray<Double>): Double;
var
  Ix, Iy, X0, Y0, X1, Y1, N: Integer;
  Fx, Fy, V, Sum: Double;
  Diff, Low: TArray<Double>;
begin
  SetLength(Diff, CImg * CImg);
  for Iy := 0 to CImg - 1 do
    for Ix := 0 to CImg - 1 do
      begin
        Fx := Ix + AlX;
        Fy := Iy + AlY;
        if (Fx < 1) or (Fy < 1) or (Fx > CImg - 2) or (Fy > CImg - 2) then
          begin
            Diff[Iy * CImg + Ix] := 0;
            Continue;
          end;
        X0 := Trunc(Fx);
        Y0 := Trunc(Fy);
        X1 := X0 + 1;
        Y1 := Y0 + 1;
        Fx := Fx - X0;
        Fy := Fy - Y0;
        V := Src[Y0 * CImg + X0] * (1 - Fx) * (1 - Fy) +
          Src[Y0 * CImg + X1] * Fx * (1 - Fy) +
          Src[Y1 * CImg + X0] * (1 - Fx) * Fy +
          Src[Y1 * CImg + X1] * Fx * Fy;
        Diff[Iy * CImg + Ix] := V - Tmpl[Iy * CImg + Ix];
      end;

  Low := BoxMean(Diff, 20);
  SetLength(High, CImg * CImg);
  Sum := 0;
  N := 0;
  for Iy := 0 to CImg - 1 do
    for Ix := 0 to CImg - 1 do
      begin
        High[Iy * CImg + Ix] := Diff[Iy * CImg + Ix] - Low[Iy * CImg + Ix];
        if Sqr(Ix - Ccx) + Sqr(Iy - Ccy) <= Sqr(RLens - 40) then
          begin
            Sum := Sum + Low[Iy * CImg + Ix];
            Inc(N);
          end;
      end;
  if N > 0 then
      Result := Sum / N
  else
      Result := 0;
end;

function FindBlobs(const H: TArray<Double>; const Thr: Double;
  out Lst: TArray<TBlob>): Integer;
var
  Mask: TArray<Boolean>;
  Stack: TArray<Integer>;
  Ix, Iy, I, Sp, N, K, L, A: Integer;
  Sx, Sy, Peak, Dx, Dy: Double;
  B: TBlob;
begin
  SetLength(Mask, CImg * CImg);
  for Iy := 0 to CImg - 1 do
    for Ix := 0 to CImg - 1 do
      begin
        Dx := Ix - Ccx;
        Dy := Iy - Ccy;
        Mask[Iy * CImg + Ix] := (H[Iy * CImg + Ix] >= Thr) and
          (Sqr(Dx) + Sqr(Dy) <= Sqr(RLens - 24));
      end;
  Lst := nil;
  SetLength(Stack, CImg * CImg);
  for Iy := 0 to CImg - 1 do
    for Ix := 0 to CImg - 1 do
      if Mask[Iy * CImg + Ix] then
        begin
          Sp := 0;
          Stack[0] := Iy * CImg + Ix;
          Mask[Iy * CImg + Ix] := False;
          N := 0;
          Sx := 0;
          Sy := 0;
          Peak := 0;
          while Sp >= 0 do
            begin
              I := Stack[Sp];
              Dec(Sp);
              Inc(N);
              Sx := Sx + (I mod CImg);
              Sy := Sy + (I div CImg);
              if H[I] > Peak then
                  Peak := H[I];
              for K := -1 to 1 do
                for L := -1 to 1 do
                  begin
                    if (I mod CImg + K < 0) or (I mod CImg + K > CImg - 1) or
                       (I div CImg + L < 0) or (I div CImg + L > CImg - 1) then
                        Continue;
                    A := (I div CImg + L) * CImg + (I mod CImg + K);
                    if Mask[A] then
                      begin
                        Mask[A] := False;
                        Inc(Sp);
                        Stack[Sp] := A;
                      end;
                  end;
            end;
          if N >= MinArea then
            begin
              B.Cx := Sx / N;
              B.Cy := Sy / N;
              B.Area := N;
              B.Peak := Peak;
              SetLength(Lst, Length(Lst) + 1);
              Lst[Length(Lst) - 1] := B;
            end;
        end;
  Result := Length(Lst);
end;

{ ---- the scene ----------------------------------------------------------- }

constructor TBatchScene.Create;
begin
  inherited Create;
  FSeed := $481B47;
end;

destructor TBatchScene.Destroy;
var
  I: Integer;
begin
  for I := 0 to LotN - 1 do
      FreeAndNil(FThumb[I]);
  FreeAndNil(FRasTmpl);
  FreeAndNil(FRasFirst);
  FreeAndNil(FRasBefore);
  FreeAndNil(FRasAfter);
  inherited Destroy;
end;

function TBatchScene.NextRand: Double;
begin
  FSeed := FSeed * 1103515245 + 12345;
  Result := ((FSeed shr 8) and $FFFFFF) / $1000000;
end;

procedure TBatchScene.Prepare;
var
  Start: TDateTime;
  I, K, N, Bin, Cut, Acc, Need: Integer;
  H, T: TArray<Double>;
  Lst: TArray<TBlob>;
  ColA, RowA, ColB, RowB: TArray<Double>;
  Sum, V, Mn, Mx, Sxx, Sxy, Sx, Sy, Sig14, M14: Double;
  SsA, SsU: Double;
  Cut2, NnA, NnU, X0, Y0: Integer;
  Fx, Fy: Double;
  Hist: array [0 .. 511] of Integer;
  CntA, CntU: array [0 .. 29] of Integer;
  Ck: TStringList;
begin
  Start := Now;

  { ---- the lot ---- }
  for I := 0 to LotN - 1 do
    begin
      FSeed := Cardinal($481000) + Cardinal(I) * 7919;
      SetLength(FLot[I], CImg * CImg);
      with FSlice[I] do
        begin
          if I < DriftStart then
              Bias := 0.35 * Sin(I * 1.9)
          else
              Bias := (I - DriftStart + 1) * DriftPer;
          Jx := (NextRand - 0.5) * 3.0;
          Jy := (NextRand - 0.5) * 3.0;
          DefN := 0;
          if I = 0 then
            begin
              { the first part of every lot carries two marks of its own.  This
                is why a single-part template cannot work, so it is data, not a
                footnote }
              DefN := 2;
              DefX[0] := 250; DefY[0] := 230; DefPeak[0] := 46;
              DefX[1] := 392; DefY[1] := 366; DefPeak[1] := 34;
            end
          else if I = 11 then
            begin
              { one part really is bad: a pit at grade three }
              DefN := 1;
              DefX[0] := 372; DefY[0] := 262; DefPeak[0] := 62;
            end
          else if I = 6 then
            begin
              { the weak one: 8 levels, well under the old fixed 12 and well over
                a measured threshold.  This is the threshold page }
              DefN := 1;
              DefX[0] := 231; DefY[0] := 405; DefPeak[0] := 12;
            end

        end;
    end;

  for I := 0 to LotN - 1 do
    begin
      for K := 0 to CImg - 1 do
        for N := 0 to CImg - 1 do
          begin
            Sum := Sqr(K - Ccx) + Sqr(N - Ccy);
            if Sqrt(Sum) > RLens then
                V := 3 + (NextRand - 0.5) * 2.4
            else
              begin
                { a gentle dome: centre brighter than rim by about 18 levels.
                  Any template has to live with it, and any whole-field
                  statistic sees it move when the lamp or the film moves }
                V := BaseLevel + 18 * Exp(-Sqr(Sqrt(Sum) / RLens) * 1.7);
                { three thin rings belong to the fixture, not to the part: they
                  are identical on all 24 and they are what makes a 1.5 px
                  placement error cost something in the residual }
                if Abs(Sqrt(Sum) - 92) < 1.6 then
                    V := V + 7;
                if Abs(Sqrt(Sum) - 168) < 1.4 then
                    V := V - 5;
                if Abs(Sqrt(Sum) - 236) < 1.8 then
                    V := V + 6;
                V := V + FSlice[I].Bias;
                V := V + (NextRand - 0.5) * 2 * NoiseA;
              end;
            FLot[I][K * CImg + N] := Max(0, Min(255, Round(V)));
          end;

      with FSlice[I] do
        for K := 0 to DefN - 1 do
          begin
            N := Max(4, Round(2.0 + DefPeak[K] / 25));
            for Bin := Max(0, Round(DefY[K] - N - 2)) to
              Min(CImg - 1, Round(DefY[K] + N + 2)) do
              for Cut := Max(0, Round(DefX[K] - N - 2)) to
                Min(CImg - 1, Round(DefX[K] + N + 2)) do
                begin
                  Sum := Sqrt(Sqr(Cut - DefX[K]) + Sqr(Bin - DefY[K]));
                  if Sum <= N then
                    begin
                      V := FLot[I][Bin * CImg + Cut] +
                        DefPeak[K] * (1 - 0.4 * Sum / N);
                      FLot[I][Bin * CImg + Cut] := Min(255, Round(V));
                    end
                  else if Sum <= N + 1.2 then
                    begin
                      V := FLot[I][Bin * CImg + Cut] + DefPeak[K] * 0.2;
                      FLot[I][Bin * CImg + Cut] := Min(255, Round(V));
                    end;
                end;
          end;

      if (Abs(FSlice[I].Jx) > 0.01) or (Abs(FSlice[I].Jy) > 0.01) then
          FLot[I] := ShiftImage(FLot[I], FSlice[I].Jx, FSlice[I].Jy);
    end;

  { ---- alignment ---- }
  Profiles(FLot[0], ColA, RowA);
    FSlip := 0;
    FAlErr := 0;
    N := 0;
    for I := 0 to LotN - 1 do
      begin
        Profiles(FLot[I], ColB, RowB);
        Sum := 0;
        V := 0;
        K := BestShift(ColA, ColB, 8, Sum);
        Mn := BestShift(RowA, RowB, 8, V);
        FSlice[I].AlX := K + Sum;
        FSlice[I].AlY := Mn + V;
        FAlErr := FAlErr + Abs(FSlice[I].AlX - FSlice[I].Jx) +
          Abs(FSlice[I].AlY - FSlice[I].Jy);
        if I > 0 then
          begin
            FSlip := FSlip + Sqrt(Sqr(FSlice[I].AlX) + Sqr(FSlice[I].AlY));
            Inc(N);
          end;
      end;
  if N > 0 then
      FSlip := FSlip / N;
  FAlErr := FAlErr / (LotN * 2);

  { ---- the template: trimmed mean of the aligned lot ---- }
  SetLength(FTmpl, CImg * CImg);
  for K := 0 to CImg - 1 do
    for N := 0 to CImg - 1 do
      begin
        Sum := 0;
        Mn := 1E9;
        Mx := -1E9;
        Cut := 0;
        for I := 0 to LotN - 1 do
          begin
            { bilinear, because Round would put a 1 px error into every ring on
              every part and the template would then carry that error back into
              all 24 differences }
            Fx := N + FSlice[I].AlX;
            Fy := K + FSlice[I].AlY;
            if (Fx < 1) or (Fy < 1) or (Fx > CImg - 2) or (Fy > CImg - 2) then
                Continue;
            X0 := Trunc(Fx);
            Y0 := Trunc(Fy);
            Fx := Fx - X0;
            Fy := Fy - Y0;
            V := FLot[I][Y0 * CImg + X0] * (1 - Fx) * (1 - Fy) +
              FLot[I][Y0 * CImg + X0 + 1] * Fx * (1 - Fy) +
              FLot[I][(Y0 + 1) * CImg + X0] * (1 - Fx) * Fy +
              FLot[I][(Y0 + 1) * CImg + X0 + 1] * Fx * Fy;
            Sum := Sum + V;
            if V < Mn then
                Mn := V;
            if V > Mx then
                Mx := V;
            Inc(Cut);
          end;
        if Cut >= 4 then
            FTmpl[K * CImg + N] := (Sum - Mn - Mx) / (Cut - 2)
        else if Cut > 0 then
            FTmpl[K * CImg + N] := Sum / Cut
        else
            FTmpl[K * CImg + N] := 0;
      end;

  { ---- the ruler: MAD of what is left after the slow field ---- }
  SplitDiff(FLot[0], FTmpl, FSlice[0].AlX, FSlice[0].AlY, H);
  FillChar(Hist, SizeOf(Hist), 0);
  Cut := 0;
  for K := 0 to CImg - 1 do
    for N := 0 to CImg - 1 do
      if Sqr(K - Ccx) + Sqr(N - Ccy) <= Sqr(RLens - 40) then
        begin
          Bin := Round(Abs(H[K * CImg + N]) * 8);
          if Bin > 511 then
              Bin := 511;
          Inc(Hist[Bin]);
          Inc(Cut);
        end;
  Need := Cut div 2;
  Acc := 0;
  I := 0;
  for Bin := 0 to 511 do
    begin
      Acc := Acc + Hist[Bin];
      if Acc >= Need then
        begin
          I := Bin;
          Break;
        end;
    end;
  FSigma := 1.4826 * I / 8;
  if FSigma < 0.4 then
      FSigma := 0.4;
  FThr := ThSigma * FSigma;

  { ---- per part, with that ruler ---- }
  FClean := 0;
  for I := 0 to LotN - 1 do
    begin
      FSlice[I].Meas := SplitDiff(FLot[I], FTmpl, FSlice[I].AlX, FSlice[I].AlY, H);
      FSlice[I].Local := FindBlobs(H, FThr, Lst);
      FSlice[I].Sev := 0;
      for K := 0 to Length(Lst) - 1 do
        if Lst[K].Peak > FSlice[I].Sev then
            FSlice[I].Sev := Lst[K].Peak;
      FSlice[I].Ok := FSlice[I].Local = 0;
      { and, while the list is in hand: does any of it land on a spot that
        only the first part has?  Against the lot template the answer must be
        no, and that is the "clean" number on the template page }
      if I > 0 then
        for K := 0 to Length(Lst) - 1 do
          for N := 0 to FSlice[0].DefN - 1 do
            if Sqrt(Sqr(Lst[K].Cx - FSlice[0].DefX[N]) +
              Sqr(Lst[K].Cy - FSlice[0].DefY[N])) < 22 then
              begin
                Inc(FClean);
                Break;
              end;
      Sum := 0;
      Cut := 0;
      for K := 0 to CImg - 1 do
        for N := 0 to CImg - 1 do
          if Sqr(K - Ccx) + Sqr(N - Ccy) <= Sqr(RLens - 40) then
            begin
              Sum := Sum + Sqr(H[K * CImg + N]);
              Inc(Cut);
            end;
      FSlice[I].Resid := Sqrt(Sum / Max(1, Cut));
    end;

  { ---- what a fixed 12 would have missed ---- }
  FMissed := 0;
  for I := 0 to LotN - 1 do
    if FSlice[I].DefN > 0 then
      begin
        SplitDiff(FLot[I], FTmpl, FSlice[I].AlX, FSlice[I].AlY, H);
        FindBlobs(H, ThrFixed, Lst);
        for K := 0 to FSlice[I].DefN - 1 do
          begin
            Sum := 0;
            V := 0;
            for Bin := 0 to Length(Lst) - 1 do
              if Sqrt(Sqr(Lst[Bin].Cx - FSlice[I].DefX[K]) +
                Sqr(Lst[Bin].Cy - FSlice[I].DefY[K])) < 10 then
                  Sum := Sum + 1;
            if Sum < 1 then
                Inc(FMissed);
          end;
      end;

  { ---- the counter-example: the first part as the template ---- }
  FPhantom := 0;
  T := nil;
  SetLength(T, CImg * CImg);
  for K := 0 to CImg - 1 do
    for N := 0 to CImg - 1 do
      begin
        Sx := K + Round(FSlice[0].AlY);
        Sy := N + Round(FSlice[0].AlX);
        Sx := Min(CImg - 1, Max(0, Sx));
        Sy := Min(CImg - 1, Max(0, Sy));
        T[K * CImg + N] := FLot[0][Round(Sx) * CImg + Round(Sy)];
      end;
  for I := 1 to LotN - 1 do
    begin
      SplitDiff(FLot[I], T, FSlice[I].AlX, FSlice[I].AlY, H);
      { the template is the brighter one at those two spots, so the blob is
        negative: flip it before the finder, which only looks upward }
      for K := 0 to CImg * CImg - 1 do
          H[K] := -H[K];
      FindBlobs(H, FThr, Lst);
      for K := 0 to Length(Lst) - 1 do
        for N := 0 to FSlice[0].DefN - 1 do
          if Sqrt(Sqr(Lst[K].Cx - FSlice[0].DefX[N]) +
            Sqr(Lst[K].Cy - FSlice[0].DefY[N])) < 22 then
            begin
              Inc(FPhantom);
              Break;
            end;

    end;
  T := nil;

  { ---- the two verdicts ---- }
  { which failing part is the worst: that is the one a line holds back first }
  FOk := 0;
  FNg := 0;
  FNgSlice := 0;
  Sum := -1;
  for I := 0 to LotN - 1 do
    if FSlice[I].Ok then
        Inc(FOk)
    else
      begin
        Inc(FNg);
        if FSlice[I].Sev > Sum then
          begin
            Sum := FSlice[I].Sev;
            FNgSlice := I + 1;
          end;
      end;

  { the template came out of this lot, so every measurement is relative to the
    lot's own mean level.  A drift can only be read against a fixed baseline,
    so the first fourteen parts - the ones before anything moved - define zero }
  M14 := 0;
  for I := 0 to DriftStart - 1 do
      M14 := M14 + FSlice[I].Meas;
  M14 := M14 / DriftStart;
  for I := 0 to LotN - 1 do
      FSlice[I].Meas := FSlice[I].Meas - M14;

  { control limits from the first fourteen: the lot before the drift started }
  M14 := 0;
  for I := 0 to DriftStart - 1 do
      M14 := M14 + FSlice[I].Meas;
  M14 := M14 / DriftStart;
  Sig14 := 0;
  for I := 0 to DriftStart - 1 do
      Sig14 := Sig14 + Sqr(FSlice[I].Meas - M14);
  Sig14 := Sqrt(Sig14 / (DriftStart - 1));
  if Sig14 < 0.05 then
      Sig14 := 0.05;
  FLimitMid := M14;
  FLimitLo := M14 - 3 * Sig14;
  FLimitHi := M14 + 3 * Sig14;

  FBreach := 0;
  for I := 0 to LotN - 1 do
    begin
      FSlice[I].Breach := (FSlice[I].Meas > FLimitHi) or
        (FSlice[I].Meas < FLimitLo);
      if FSlice[I].Breach and (FBreach = 0) then
          FBreach := I + 1;
    end;

  { the slope over the last ten parts: the number that says "sliding", and the
    slope over all twenty four, which says less because it averages the calm
    with the slide }
  Sum := 0;
  Sx := 0;
  Sy := 0;
  Sxx := 0;
  Sxy := 0;
  Cut := 0;
  for I := LotN - 10 to LotN - 1 do
    begin
      Sum := Sum + FSlice[I].Meas;
      Sx := Sx + I;
      Sxx := Sxx + Sqr(I);
      Sxy := Sxy + I * FSlice[I].Meas;
      Inc(Cut);
    end;
  Sy := Sum;
  FSlopeSeg := (Cut * Sxy - Sx * Sy) / Max(1E-9, Cut * Sxx - Sqr(Sx));

  Sx := 0;
  Sy := 0;
  Sxx := 0;
  Sxy := 0;
  for I := 0 to LotN - 1 do
    begin
      Sx := Sx + I;
      Sy := Sy + FSlice[I].Meas;
      Sxx := Sxx + Sqr(I);
      Sxy := Sxy + I * FSlice[I].Meas;
    end;
  FSlopeAll := (LotN * Sxy - Sx * Sy) / Max(1E-9, LotN * Sxx - Sqr(Sx));

  FDriftEnd := FSlice[LotN - 1].Meas;

  if (FSlopeSeg > 0.18) and (FBreach > 0) then
      FVerdict := 'DRIFT'
  else if FNg > 0 then
      FVerdict := 'PART-NG'
  else
      FVerdict := 'IN-CONTROL';

  { which part the threshold page is about: the one carrying the weakest real
    defect.  On a clean part there is nothing to the right of either ruler and
    the page would have nothing to point at }
  I := -1;
  Sum := 1E9;
  for K := 0 to LotN - 1 do
    if (FSlice[K].Sev > 0) and (FSlice[K].Sev < Sum) then
      begin
        Sum := FSlice[K].Sev;
        I := K;
      end;
  if I < 0 then
      I := LotN - 1;
  FHistSlice := I + 1;

  { the residual distribution of that part, for the threshold page }
  FillChar(FHist, SizeOf(FHist), 0);
  FHistMax := 1;
  SplitDiff(FLot[I], FTmpl, FSlice[I].AlX, FSlice[I].AlY, H);
  for K := 0 to CImg - 1 do
    for N := 0 to CImg - 1 do
      if Sqr(K - Ccx) + Sqr(N - Ccy) <= Sqr(RLens - 40) then
        begin
          Bin := Round((H[K * CImg + N] + 10) * 4);
          if Bin < 0 then
              Bin := 0;
          if Bin > 96 then
              Bin := 96;
          Inc(FHist[Bin]);
          if FHist[Bin] > FHistMax then
              FHistMax := FHist[Bin];
        end;

  FFrameMs := (Now - Start) * 24 * 60 * 60 * 1000;



  FReport := Format('481 batch drift  lot %d  ok %d  ng %d  ng_slice %d  ' +
    'thr %.1f  thr_fixed %.1f  missed %d  phantom %d  clean %d  ' +
    'slip %.2f px  slope %.3f  slope_all %.3f  breach %d  rise %.2f  ' +
    'verdict %s  frame %.0f ms',
    [LotN, FOk, FNg, FNgSlice, FThr, ThrFixed, FMissed, FPhantom, FClean,
     FSlip, FSlopeSeg, FSlopeAll, FBreach, FDriftEnd, FVerdict, FFrameMs]);

  Ck := TStringList.Create;
  try
    Ck.Add('check lot ' + IntToStr(Ord(LotN = 24)));
    Ck.Add('check ng ' + IntToStr(Ord(FNg = 3)));
    Ck.Add('check ngslice ' + IntToStr(Ord(FNgSlice = 12)));
    Ck.Add('check thr ' + IntToStr(Ord((FThr > 4.0) and (FThr < 11.0))));
    Ck.Add('check missed ' + IntToStr(Ord(FMissed >= 1)));
    Ck.Add('check phantom ' + IntToStr(Ord(FPhantom >= 40)));
    Ck.Add('check clean ' + IntToStr(Ord(FClean = 0)));
    Ck.Add('check slope ' + IntToStr(Ord((FSlopeSeg > 0.24) and
      (FSlopeSeg < 0.45))));
    Ck.Add('check breach ' + IntToStr(Ord((FBreach >= 15) and
      (FBreach <= 20))));
    Ck.Add('check rise ' + IntToStr(Ord(FDriftEnd > 2.4)));
    Ck.Add('check verdict ' + IntToStr(Ord(FVerdict = 'DRIFT')));
    Ck.Add('check frame ' + IntToStr(Ord((FFrameMs > 0) and
      (FFrameMs < 8000))));
    { count the failures here instead of grepping the text: "check ng 0" does
      not contain "check 0" and the grep silently passed }
    Cut := 0;
    for K := 0 to Ck.Count - 1 do
      if Ck[K][Length(Ck[K])] = '0' then
          Inc(Cut);
    FReport := FReport + sLineBreak + TrimRight(Ck.Text);
    if Cut > 0 then
        FReport := FReport + sLineBreak + 'TOTAL_FAIL=1'
    else
        FReport := FReport + sLineBreak + 'TOTAL_FAIL=0';
  finally
    Ck.Free;
  end;
  { ---- pictures ---- }
  FRasTmpl := NewRaster;
  FRasTmpl.SetSize(CImg, CImg, TRColor($00000000));
  FRasFirst := NewRaster;
  FRasFirst.SetSize(CImg, CImg, TRColor($00000000));
  for K := 0 to CImg - 1 do
    for N := 0 to CImg - 1 do
      begin
        Sum := 0;
        for X0 := -1 to 1 do
          for Y0 := -1 to 1 do
              Sum := Sum + FTmpl[Max(0, Min(CImg - 1, K + X0)) * CImg +
                Max(0, Min(CImg - 1, N + Y0))];
        FRasTmpl.ScanLine[K][N] := PanelColor(Sum / 9);
        Sum := 0;
        for X0 := -1 to 1 do
          for Y0 := -1 to 1 do
              Sum := Sum + FLot[0][Max(0, Min(CImg - 1, K + X0)) * CImg +
                Max(0, Min(CImg - 1, N + Y0))];
        FRasFirst.ScanLine[K][N] := PanelColor(Sum / 9);
      end;

  for I := 0 to LotN - 1 do
    begin
      FThumb[I] := NewRaster;
      FThumb[I].SetSize(128, 128, TRColor($00000000));
      { a block mean, not a point sample: one pixel out of every five keeps the
        per-pixel noise and throws away the dome }
      for K := 0 to 127 do
        for N := 0 to 127 do
          begin
            Sum := 0;
            for X0 := 0 to 4 do
              for Y0 := 0 to 4 do
                  Sum := Sum + FLot[I][(K * 5 + X0) * CImg + (N * 5 + Y0)];
            FThumb[I].ScanLine[K][N] := LevelColor(Sum / 25);
          end;
    end;

  { ---- residual against radius, with and without the alignment ---- }
  FillChar(CntA, SizeOf(CntA), 0);
  FillChar(CntU, SizeOf(CntU), 0);
  for K := 0 to 29 do
    begin
      FProfAl[K] := 0;
      FProfUn[K] := 0;
    end;
  SsA := 0;
  SsU := 0;
  NnA := 0;
  NnU := 0;
  for Bin := 0 to 1 do
    begin
      if Bin = 0 then
          SplitDiff(FLot[LotN - 1], FTmpl, FSlice[LotN - 1].AlX,
            FSlice[LotN - 1].AlY, H)
      else
          SplitDiff(FLot[LotN - 1], FTmpl, 0, 0, H);
      for K := 0 to CImg - 1 do
        for N := 0 to CImg - 1 do
          begin
            Cut2 := Trunc(Sqrt(Sqr(K - Ccy) + Sqr(N - Ccx)) / 10);
            if Cut2 > 29 then
                Continue;
            { the profile is drawn all the way to the rim, because the rim is
              where a placement error shows; the single RMS number stays inside
              265, because the rim is also where the template's own edge lives }
            if Bin = 0 then
              begin
                FProfAl[Cut2] := FProfAl[Cut2] + Sqr(H[K * CImg + N]);
                Inc(CntA[Cut2]);
                if Cut2 <= 26 then
                  begin
                    SsA := SsA + Sqr(H[K * CImg + N]);
                    Inc(NnA);
                  end;
              end
            else
              begin
                FProfUn[Cut2] := FProfUn[Cut2] + Sqr(H[K * CImg + N]);
                Inc(CntU[Cut2]);
                if Cut2 <= 26 then
                  begin
                    SsU := SsU + Sqr(H[K * CImg + N]);
                    Inc(NnU);
                  end;
              end;
          end;
    end;
  for K := 0 to 29 do
    begin
      if CntA[K] > 0 then
          FProfAl[K] := Sqrt(FProfAl[K] / CntA[K]);
      if CntU[K] > 0 then
          FProfUn[K] := Sqrt(FProfUn[K] / CntU[K]);
    end;
  FResid := Sqrt(SsA / Max(1, NnA));
  FResidUn := Sqrt(SsU / Max(1, NnU));
end;

{ ---- pages --------------------------------------------------------------- }

procedure TBatchScene.Page1(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y: Integer;
  T: TRColor;
begin
  DeckHeader(C, W, 1, 6, '总览',
    '挑得出两片，挑不出这一批',
    Format('24 片：单件 %d 过 / %d 判废；过程第 %d 片越控制限',
      [FOk, FNg, FBreach]),
    '两个判据各答一半，缺一半就会把漂移放出去。', VDemoAmber);

  Card(C, 24, 96, 470, 548, '这一批 24 片',
    '红框 = 越控制限；右上角白点 = 判废', VDemoBlue);
  for I := 0 to LotN - 1 do
    begin
      X := 48 + (I mod 6) * 72;
      Y := 158 + (I div 6) * 96;
      C.DrawRaster(FThumb[I], RectV2(0, 0, 128, 128),
        RectV2(X, Y, X + 66, Y + 66), False, 1.0);
      if FSlice[I].Breach then
        begin
          C.FillRect(X, Y, X + 66, Y + 2, VDemoRed);
          C.FillRect(X, Y + 64, X + 66, Y + 66, VDemoRed);
          C.FillRect(X, Y, X + 2, Y + 66, VDemoRed);
          C.FillRect(X + 64, Y, X + 66, Y + 66, VDemoRed);
        end;
      if FSlice[I].Ok then
          T := VDemoGreen
      else
          T := VDemoRed;
      C.FillRect(X + 56, Y + 4, X + 62, Y + 10, T);
      if FSlice[I].Breach then
          T := VDemoRed
      else
          T := VDemoMuted;
      C.DrawText(IntToStr(I + 1), X + 2, Y + 70, 9, T);
      C.DrawText(Format('%.1f', [FSlice[I].Meas]), X + 32, Y + 70, 9, T);
    end;

  Card(C, 508, 96, 440, 258, '单件判定',
    '一片一片看：局部残差超门限就判废', VDemoGreen);
  C.DrawText(Format('%d 过 · %d 判废', [FOk, FNg]), 528, 148, 24, VDemoGreen);
  C.DrawText(Format('判废 %d 片，最重的是 %d 号片 %.0f 级',
    [FNg, FNgSlice, FSlice[FNgSlice - 1].Sev]), 528, 192, 11, VDemoText);
  C.DrawText(Format('自适应门限 %.1f 级（6σ，σ = %.2f）', [FThr, FSigma]),
    528, 218, 11, VDemoText);
  C.DrawText('逐片看，这一批几乎全过。', 528, 250, 11, VDemoMuted);
  C.DrawText('可那 21 片也在漂：从第 15 片起', 528, 276, 11, VDemoAmber);
  C.DrawText('整片偏移一路往上，模板把它吃了。', 528, 300, 11, VDemoAmber);

  Card(C, 508, 368, 440, 276, '过程判定',
    '整片偏移对片号，比的是控制限', VDemoRed);
  C.DrawText(FVerdict, 528, 424, 24, VDemoRed);
  C.DrawText(Format('斜率 %.2f 级/片；末端 %.2f 级', [FSlopeSeg, FDriftEnd]),
    528, 472, 11, VDemoText);
  C.DrawText(Format('控制限 %.2f .. %.2f（前 14 片）', [FLimitLo, FLimitHi]),
    528, 498, 11, VDemoText);
  C.DrawText(Format('第 %d 片首次越限，比肉眼早 %d 片', [FBreach, LotN - FBreach]),
    528, 524, 11, VDemoText);
  C.DrawText('单件全过 + 过程越限 = 停线查工艺，', 528, 556, 11, VDemoAmber);
  C.DrawText('不是挑几片报废。', 528, 580, 11, VDemoAmber);
  C.DrawText(Format('整批斜率只有 %.2f：把平稳段和', [FSlopeAll]), 528, 610, 10,
    VDemoMuted);
  C.DrawText('漂移段一起平均了。', 528, 628, 9, VDemoMuted);

  Card(C, 962, 96, 454, 548, '两个判据为什么必须同时看', '', VDemoBlue);
  C.DrawText('1  单件判据答「这一片好不好」', 980, 142, 11, VDemoText);
  Para(C, 980, 166, 400, 10, 14, VDemoMuted,
    '它拿模板比局部，看的是形状与位置；对整片亮度的慢变化几乎无感，' +
    '因为那个变化被模板一起吃进去了。');
  C.DrawText('2  过程判据答「这条线还在原地吗」', 980, 230, 11, VDemoText);
  Para(C, 980, 254, 400, 10, 14, VDemoMuted,
    '它不看形状，只看整片偏移的时间趋势；天然看不见单片麻点，' +
    '因为它要的就是把局部平均掉。');
  C.DrawText('3  两个都说「没问题」才算没问题', 980, 318, 11, VDemoText);
  Para(C, 980, 342, 400, 10, 14, VDemoMuted,
    '只信单件：21 片放行，整批漂到 3 级也没人喊。只信趋势：' +
    '一片真麻点会被当成噪声抹平。');
  C.FillRect(980, 420, 1396, 422, VDemoGrid);
  C.DrawText('这一批的结论', 980, 436, 12, VDemoAmber);
  C.DrawText(Format('单件 %d 过 / %d 废；过程 %s。', [FOk, FNg, FVerdict]),
    980, 464, 12, VDemoText);
  Para(C, 980, 492, 400, 10, 14, VDemoAmber,
    '先停线查镀膜、照明、夹具，再谈挑片：漂移是工艺给的，' +
    '不是片子自己长的。');
  C.DrawText(Format('装夹重复性 %.1f px；残差 %.2f 级；单帧 %.0f ms',
    [FSlip, FResid, FFrameMs]), 980, 566, 10, VDemoMuted);
  C.DrawText('（24 片、三段全扫）', 980, 586, 10, VDemoMuted);

  DeckPageFooter(C, W, H, 1, 6, '总览',
    '格子里的小字是实测整片偏移，单位：级');
end;

procedure TBatchScene.Page2(const C: TLearnCanvas; const W, H: Integer);
var
  I, X0, Y0: Integer;
begin
  DeckHeader(C, W, 2, 6, '模板',
    '拿一片当模板，就等于拿它的缺陷当标准',
    '模板只能从整批里长出来，不能从一片里挑',
    '第一片自带的两处标记，会被读成「每一片都缺了这两处」。', VDemoRed);

  Card(C, 24, 96, 700, 548, '首件当模板',
    '第 1 片自己的两处标记成了全批的标准', VDemoRed);
  C.DrawRaster(FRasFirst, RectV2(0, 0, CImg, CImg),
    RectV2(64, 152, 424, 512), False, 1.0);
  for I := 0 to FSlice[0].DefN - 1 do
    begin
      X0 := 64 + Round(FSlice[0].DefX[I] * 360 / CImg);
      Y0 := 152 + Round(FSlice[0].DefY[I] * 360 / CImg);
      C.FillRect(X0 - 12, Y0 - 12, X0 + 12, Y0 - 10, VDemoRed);
      C.FillRect(X0 - 12, Y0 + 10, X0 + 12, Y0 + 12, VDemoRed);
      C.FillRect(X0 - 12, Y0 - 12, X0 - 10, Y0 + 12, VDemoRed);
      C.FillRect(X0 + 10, Y0 - 12, X0 + 12, Y0 + 12, VDemoRed);
    end;
  C.DrawText(Format('%d 处「变化」', [FPhantom]), 444, 168, 20, VDemoRed);
  Para(C, 444, 208, 252, 10, 15, VDemoText,
    '23 片 × 2 处 = 46。每一片都被判成「缺了两个东西」，而它们本来就没有。');
  C.DrawText('这不是配准问题，是模板问题：', 444, 312, 10, VDemoAmber);
  Para(C, 444, 332, 252, 10, 15, VDemoAmber,
    '模板只有一片，它的缺陷就成了标准。');
  Para(C, 444, 400, 252, 10, 15, VDemoMuted,
    Format('实测 %d 处，全部落在红框里；红框是首件自己那两处。', [FPhantom]));
  Para(C, 444, 470, 252, 9, 13, VDemoMuted,
    '这就是为什么模板必须从整批里长出来：它得先学会「这一批本来长什么样」。');

  Card(C, 740, 96, 676, 548, '整批当模板',
    '24 片对齐后逐像素截尾均值：丢最大与最小，就丢了那处缺陷', VDemoGreen);
  C.DrawRaster(FRasTmpl, RectV2(0, 0, CImg, CImg),
    RectV2(780, 152, 1140, 512), False, 1.0);
  for I := 0 to FSlice[0].DefN - 1 do
    begin
      X0 := 780 + Round(FSlice[0].DefX[I] * 360 / CImg);
      Y0 := 152 + Round(FSlice[0].DefY[I] * 360 / CImg);
      C.FillRect(X0 - 12, Y0 - 12, X0 + 12, Y0 - 10, VDemoGreen);
      C.FillRect(X0 - 12, Y0 + 10, X0 + 12, Y0 + 12, VDemoGreen);
      C.FillRect(X0 - 12, Y0 - 12, X0 - 10, Y0 + 12, VDemoGreen);
      C.FillRect(X0 + 10, Y0 - 12, X0 + 12, Y0 + 12, VDemoGreen);
    end;
  C.DrawText(Format('%d 处「变化」', [FClean]), 1156, 168, 20, VDemoGreen);
  Para(C, 1156, 208, 252, 10, 15, VDemoText,
    '同一位置、同一判据，零处。模板里没有那两处标记，它们只在首件上有。');
  Para(C, 1156, 290, 252, 9, 13, VDemoMuted,
    '为什么用截尾均值而不是中位数：24 个样本取中位数要逐像素排序，' +
    '而缺陷在 24 个里只占 1 个、它就是最大值；丢掉最大与最小，' +
    '结果一样，代价是 1/10。');
  Para(C, 1156, 396, 252, 9, 13, VDemoMuted,
    '为什么不用平均：一处 60 级缺陷平均进 24 片，模板上留 2.5 级幽灵，' +
    '比重测的噪声还高，门限得跟着抬。');

  DeckPageFooter(C, W, H, 2, 6, '模板',
    '两张图同色标、同尺寸 360 px，可直接对比');
end;

procedure TBatchScene.Page3(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y, PX, PY: Integer;
  Lo, MU, MA: Double;

  function XOf(const R: Integer): Integer;
  begin
    { the argument is the radius bin, 0 .. 30, each bin ten pixels wide }
    Result := 100 + Round(R / 30 * 470);
  end;

  function YOf(const Val: Double): Integer;
  var
    L: Double;
  begin
    { two decades, because the rim ring is two orders above the noise }
    L := Ln(Max(0.3, Val) / 0.3) / Ln(30 / 0.3);
    Result := 500 - Round(L * 300);
  end;

begin
  DeckHeader(C, W, 3, 6, '对齐',
    '这一片没有基准点，只有装夹的重复性',
    '列和、行和做互相关，取峰值，抛物线插值到亚像素',
    '没有对齐的差，边缘会自己长出一圈假缺陷。', VDemoAmber);

  Card(C, 24, 96, 640, 548, '残差随半径',
    '第 24 片 vs 整批模板；去掉慢场后的 RMS，纵轴对数', VDemoAmber);

  { grid and axes }
  C.FillRect(100, 200, 570, 500, $00151512);
  C.LineF(100, 500, 570, 500, VDemoGrid, False);
  C.LineF(100, 200, 100, 500, VDemoGrid, False);
  Lo := 0.3;
  while Lo <= 30 do
    begin
      Y := YOf(Lo);
      C.LineF(100, Y, 570, Y, VDemoGrid, False);
      if Lo < 1 then
          C.DrawText(Format('%.1f', [Lo]), 62, Y - 6, 9, VDemoMuted)
      else
          C.DrawText(Format('%.0f', [Lo]), 66, Y - 6, 9, VDemoMuted);
      Lo := Lo * 3.1623;
    end;
  C.DrawText('级', 62, 212, 9, VDemoMuted);
  C.DrawText('0', 96, 506, 9, VDemoMuted);
  C.DrawText('100', 246, 506, 9, VDemoMuted);
  C.DrawText('200', 396, 506, 9, VDemoMuted);
  C.DrawText('300 px 半径', 540, 506, 9, VDemoMuted);
  C.DrawText('最后三格是圆边：那里是模板边缘，只画不统计', 100, 522, 9, VDemoMuted);

  { unaligned first: it is the one that climbs }
  for I := 0 to 29 do
    begin
      PX := XOf(I);
      PY := YOf(FProfUn[I]);
      C.FillRect(PX - 2, PY - 2, PX + 2, PY + 2, VDemoRed);
      if I > 0 then
          C.LineF(XOf(I - 1), YOf(FProfUn[I - 1]), PX, PY,
            VDemoRed, False);
    end;
  for I := 0 to 29 do
    begin
      PX := XOf(I);
      PY := YOf(FProfAl[I]);
      if I > 0 then
          C.LineF(XOf(I - 1), YOf(FProfAl[I - 1]), PX, PY,
            VDemoGreen, False);
      C.FillRect(PX - 2, PY - 2, PX + 2, PY + 2, VDemoGreen);
    end;

  C.DrawText('红线 = 未对齐', 380, 190, 10, VDemoRed);
  C.DrawText('绿线 = 对齐后', 480, 190, 10, VDemoGreen);

  C.DrawText(Format('未对齐：整片 RMS %.1f 级', [FResidUn]), 100, 540, 11,
    VDemoRed);
  C.DrawText(Format('对齐后：整片 RMS %.2f 级', [FResid]), 100, 562, 11,
    VDemoGreen);
  C.DrawText(Format('装夹重复性实测 %.1f px（逐片对齐求出，非标称）', [FSlip]), 100,
    584, 10, VDemoMuted);

  Card(C, 680, 96, 736, 548, '没有基准点，怎么对齐', '', VDemoBlue);
  C.DrawText('480 有基准点：三个点定刚体，残差 0.14 px。', 700, 142, 11,
    VDemoText);
  C.DrawText('这一片没有：镜片是光板，件上没有任何可认的标记。', 700, 166, 11,
    VDemoText);
  C.DrawText(Format('能用的只有装夹重复性：实测 %.1f px，纯平移。', [FSlip]),
    700, 190, 11, VDemoText);
  C.DrawText('所以不用角点、不用模板匹配，用投影：', 700, 222, 11, VDemoAmber);
  Para(C, 700, 246, 660, 10, 14, VDemoMuted,
    '把每帧的列加起来得到一条 640 长的一维曲线，行同理，两条曲线在 ±8 px ' +
    '内滑动取相关峰，再用峰两侧三点做抛物线插值，拿到亚像素平移。');
  Para(C, 700, 296, 660, 10, 14, VDemoMuted,
    '第一个坑：直接拿列和去相关，光滑穹顶几乎不带位置——整体挪 1.5 px，' +
    '曲线只差一点坡度，噪声一比就淹了。所以先做一阶差分再相关：' +
    '差出来的是圆边和夹具纹路的台阶，顺带把整片亮度漂移也差掉了。');
  MU := 0;
  MA := 0;
  for I := 27 to 29 do
    begin
      if FProfUn[I] > MU then
          MU := FProfUn[I];
      if FProfAl[I] > MA then
          MA := FProfAl[I];
    end;
  C.DrawText('左图就是这句话的证据：', 700, 366, 11, VDemoAmber);
  Para(C, 700, 390, 660, 10, 14, VDemoText,
    Format('绿线按测得值校正，红线不校正。前 26 格两条线都趴在 1 级上下——' +
      '光滑片子上，偏 1.5 px 无关痛痒；可从第 27 格起（圆边）红线翻到 ' +
      '%.0f 级，绿线还在 %.0f 级。整片 RMS 差 %.1f 到 %.2f 级。',
      [MU, MA, FResidUn, FResid]));
  Para(C, 700, 456, 660, 10, 14, VDemoText,
    '也就是说：光板上唯一能认出位置的东西就是圆的边界，而边界恰好是'
    + '模板自己最虚的地方。这就是 480 给件加基准点的理由。');
  C.DrawText('代价写在这里：', 700, 512, 11, VDemoAmber);
  Para(C, 700, 536, 660, 10, 14, VDemoMuted,
    Format('只做平移、不做转角——夹具是定位销，转角小于 0.1° 在这个尺度上是 ' +
      '0.3 px，已经进了残差；装夹重复性超过 4 px 投影峰会钝，必须回 480。' +
      '这条曲线与真值差 %.2f px（csv 的 place_true 与 place_al 两列可对）。',
      [FAlErr]));

  DeckPageFooter(C, W, H, 3, 6, '对齐', '第 24 片 vs 整批模板');
end;

procedure TBatchScene.Page4(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, BH, XZ, XW: Integer;
  V: Double;
begin
  DeckHeader(C, W, 4, 6, '门限',
    '门限不是选出来的，是量出来的',
    '局部残差的 MAD × 1.4826 × 6σ；固定 12 级会漏掉一处',
    '尺子必须跟着这批片子走，不能跟着上一批。', VDemoAmber);

  Card(C, 24, 96, 640, 548, '残差的分布',
    Format('第 %d 片：残差最小的那处真缺陷，去掉慢场后逐像素，0.25 级一格',
    [FHistSlice]), VDemoAmber);

  XZ := 90 + Round((0 + 10) / 24 * 510);
  C.FillRect(90, 200, 600, 500, $00151512);
  C.LineF(90, 500, 600, 500, VDemoGrid, False);
  for I := 0 to 96 do
    begin
      V := -10 + I * 0.25;
      X := 90 + Round((V + 10) / 24 * 510);
      BH := Round(FHist[I] / FHistMax * 300);
      if BH < 1 then
          Continue;
      C.FillRect(X, 500 - BH, X + 5, 500, VDemoBlue);
    end;
  { the two rulers }
  X := 90 + Round((FThr + 10) / 24 * 510);
  C.LineF(X, 196, X, 500, VDemoGreen, True);
  C.DrawText(Format('%.1f', [FThr]), X + 4, 206, 10, VDemoGreen);
  X := 90 + Round((ThrFixed + 10) / 24 * 510);
  C.LineF(X, 196, X, 500, VDemoRed, True);
  C.DrawText(Format('%.0f', [ThrFixed]), X + 4, 226, 10, VDemoRed);

  { the histogram is a spike at zero; what matters is two dots off to the
    right, so point at the bigger one instead of hoping it is visible }
  BH := 0;
  XW := 0;
  for I := Round((FThr + 10) / 0.25) to 96 do
    if FHist[I] > BH then
      begin
        BH := FHist[I];
        XW := I;
      end;
  if XW > 0 then
    begin
      X := 90 + Round((XW * 0.25) / 24 * 510);
      C.LineF(X, 462, X, 500, VDemoAmber, True);
      C.DrawText(Format('门限之外只有这一处：第 %d 片的麻点，峰 %.1f 级',
        [FHistSlice, FSlice[FHistSlice - 1].Sev]), X + 6, 468, 9, VDemoAmber);
    end;

  C.DrawText('-10', 78, 510, 9, VDemoMuted);
  C.DrawText('0', XZ - 3, 510, 9, VDemoMuted);
  C.DrawText('+14', 586, 510, 9, VDemoMuted);
  C.DrawText('个像素', 96, 208, 9, VDemoMuted);
  Para(C, 90, 528, 500, 10, 14, VDemoAmber,
    '绿线右边、红线左边只有一颗弱麻点：它真的存在，旧门限看不见。');

  Card(C, 680, 96, 736, 548, '门限为什么要量出来', '', VDemoBlue);
  C.DrawText(Format('这批实测 σ = %.2f 级，6σ = %.1f 级。', [FSigma, FThr]),
    700, 142, 12, VDemoGreen);
  C.DrawText(Format('480 用的固定门限是 %.0f 级。', [ThrFixed]), 700, 170, 11,
    VDemoText);
  C.DrawText(Format('两者之间那一档，这次漏了 %d 处。', [FMissed]), 700, 196,
    11, VDemoRed);
  Para(C, 700, 226, 690, 10, 14, VDemoMuted,
    Format('固定门限不是「更保守」，是「不知道这批的噪声有多大」。%.0f 是当初噪声 ' +
    '2 级时定的；这批 σ = %.1f，%.0f 就等于 %.0fσ，弱缺陷一律放行。',
    [ThrFixed, FSigma, ThrFixed, ThrFixed / FSigma]));
  C.DrawText('为什么用 MAD 不用标准差：', 700, 300, 11, VDemoAmber);
  Para(C, 700, 324, 690, 10, 14, VDemoMuted,
    '标准差被缺陷自己拉大——一片 60 级的麻点会让整批的 σ 偏大，门限跟着抬高，' +
    '越坏越看不见。MAD 取的是中间那半数像素的离散度，缺陷不进这个统计。');
  C.DrawText('为什么是 6σ：', 700, 400, 11, VDemoAmber);
  Para(C, 700, 424, 690, 10, 14, VDemoMuted,
    '410k 个像素，单边 3σ 也会给几十个假点；6σ 在正态下是十亿分之一，' +
    '实际残差有厚尾，所以还要加最小面积 12 px 这一道。');
  Para(C, 700, 490, 690, 10, 14, VDemoMuted,
    '门限也要按批统计：每天的 σ 写进控制图，σ 自己往上走，' +
    '就是光学系统开始脏了。');
  Para(C, 700, 546, 690, 10, 14, VDemoMuted,
    '这一页的两个数（σ 与门限）都来自这一批，没有任何一个是手填的。');

  DeckPageFooter(C, W, H, 4, 6, '门限',
    '绿线 = 本批 6σ；红线 = 旧固定门限');
end;

procedure TBatchScene.Page5(const C: TLearnCanvas; const W, H: Integer);
var
  I, X, Y, X0, Y0, X1, Y1, PX0, PX1, PY0, PY1: Integer;
  Lo, Hi, Span, Fit1: Double;
  Col: TRColor;
begin
  DeckHeader(C, W, 5, 6, '趋势',
    '一片一片看，永远看不出这一条线在往上走',
    '整片偏移（级）对片号；控制限取前 14 片 ±3σ',
    '越限的是过程，不是某一片。', VDemoRed);

  Card(C, 24, 96, 1392, 548, '整片偏移 vs 片号',
    '灰带 = 前 14 片的 ±3σ 控制区；红点 = 越限片；橙线 = 后 10 片拟合',
    VDemoBlue);

  Lo := Min(FLimitLo, -1) - 0.6;
  Hi := FLimitHi + 0.6;
  for I := 0 to LotN - 1 do
    begin
      if FSlice[I].Meas < Lo then
          Lo := FSlice[I].Meas - 0.4;
      if FSlice[I].Meas > Hi then
          Hi := FSlice[I].Meas + 0.4;
    end;
  Span := Max(1, Hi - Lo);

  PX0 := 130;
  PX1 := 1300;
  PY0 := 206;
  PY1 := 560;

  C.FillRect(PX0, PY1 - Round((FLimitHi - Lo) / Span * (PY1 - PY0)), PX1,
    PY1 - Round((FLimitLo - Lo) / Span * (PY1 - PY0)), $001B1F16);
  C.LineF(PX0, PY1 - Round((FLimitHi - Lo) / Span * (PY1 - PY0)), PX1,
    PY1 - Round((FLimitHi - Lo) / Span * (PY1 - PY0)), VDemoGreen, True);
  C.LineF(PX0, PY1 - Round((FLimitLo - Lo) / Span * (PY1 - PY0)), PX1,
    PY1 - Round((FLimitLo - Lo) / Span * (PY1 - PY0)), VDemoGreen, True);

  Y := Ceil(Lo);
  while Y <= Floor(Hi) do
    begin
      PY0 := PY1 - Round((Y - Lo) / Span * (PY1 - 206));
      C.LineF(PX0 - 6, PY0, PX0, PY0, VDemoGrid, False);
      C.DrawText(Format('%d', [Y]), PX0 - 30, PY0 - 6, 9, VDemoMuted);
      Inc(Y);
    end;
  C.LineF(PX0, PY1, PX1, PY1, VDemoGrid, False);

  for I := 0 to LotN - 2 do
    begin
      X0 := PX0 + Round(I * (PX1 - PX0) / (LotN - 1));
      Y0 := PY1 - Round((FSlice[I].Meas - Lo) / Span * (PY1 - 206));
      X1 := PX0 + Round((I + 1) * (PX1 - PX0) / (LotN - 1));
      Y1 := PY1 - Round((FSlice[I + 1].Meas - Lo) / Span * (PY1 - 206));
      C.LineF(X0, Y0, X1, Y1, VDemoText, False);
    end;

  for I := 0 to LotN - 1 do
    begin
      X := PX0 + Round(I * (PX1 - PX0) / (LotN - 1));
      Y := PY1 - Round((FSlice[I].Meas - Lo) / Span * (PY1 - 206));
      if FSlice[I].Breach then
          Col := VDemoRed
      else
          Col := VDemoAmber;
      C.FillRect(X - 4, Y - 4, X + 4, Y + 4, Col);
      if (I = 0) or (I mod 4 = 3) or (I = LotN - 1) then
          C.DrawText(IntToStr(I + 1), X - 6, 568, 9, VDemoMuted);
    end;

  { where the line first left the band: a vertical mark, because that one part
    is the whole point of the page }
  if (FBreach >= 1) and (FBreach <= LotN) then
    begin
      X := PX0 + Round((FBreach - 1) * (PX1 - PX0) / (LotN - 1));
      { dotted, so it reads as a note and not as data }
      Y := 206;
      while Y < PY1 do
        begin
          C.LineF(X, Y, X, Min(Y + 4, PY1), $00603A50, False);
          Inc(Y, 9);
        end;
      C.DrawText(Format('%d', [FBreach]), X - 3, 190, 9, VDemoRed);
    end;

  I := LotN - 10;
  Fit1 := FSlice[I].Meas + FSlopeSeg * (LotN - 1 - I);
  X0 := PX0 + Round(I * (PX1 - PX0) / (LotN - 1));
  Y0 := PY1 - Round((FSlice[I].Meas - Lo) / Span * (PY1 - 206));
  X1 := PX1;
  Y1 := PY1 - Round((Fit1 - Lo) / Span * (PY1 - 206));
  C.LineF(X0, Y0, X1, Y1, VDemoAmber, True);

  C.DrawText(Format('斜率 %.2f 级/片（后 10 片）', [FSlopeSeg]), 132, 160, 11,
    VDemoAmber);
  C.DrawText(Format('前 14 片 均值 %.2f', [FLimitMid]), 452, 160, 11,
    VDemoGreen);
  C.DrawText(Format('第 %d 片越限', [FBreach]), 700, 160, 11, VDemoRed);
  C.DrawText(Format('末端 %.2f 级', [FDriftEnd]), 900, 160, 11, VDemoText);
  C.DrawText(Format('整批斜率 %.2f', [FSlopeAll]), 1080, 160, 11, VDemoMuted);
  C.DrawText('片号', PX1 + 10, 586, 9, VDemoMuted);

  DeckPageFooter(C, W, H, 5, 6, '趋势',
    '越限后才查：镀膜厚度、照明、夹具 —— 三样都会让整片一起变');
end;

procedure TBatchScene.Page6(const C: TLearnCanvas; const W, H: Integer);
begin
  DeckHeader(C, W, 6, 6, '出口',
    '三条出口，外加一条「先别判」',
    '放行 / 挑片 / 停线查工艺；统计本身不可信时补拍',
    '「放行」不等于「可以一直放行」。', VDemoMuted);

  Card(C, 24, 100, 348, 380, '放行', '整批在控，单片无缺陷', VDemoGreen);
  C.DrawText('0 批', 44, 152, 24, VDemoGreen);
  Para(C, 44, 196, 300, 10, 14, VDemoText,
    '这一批不适用：过程已经越限。');
  Para(C, 44, 240, 300, 10, 14, VDemoMuted,
    '放行的前提是两条同时成立：单件全过、过程在控。少一条都是假放行。');
  Para(C, 44, 330, 300, 10, 14, VDemoMuted,
    '放行也要带条件：σ 与斜率写进批记录，下一批接着比。');

  Card(C, 384, 100, 348, 380, '挑片', '单件判废，过程在控', VDemoAmber);
  C.DrawText(Format('%d 片', [FNg]), 404, 152, 24, VDemoAmber);
  Para(C, 404, 196, 300, 10, 14, VDemoText,
    Format('%d 号片是装夹划伤（两处）；%d 号片是那颗弱麻点；%d 号片一处 3 级麻点。',
    [1, 7, 12]));
  Para(C, 404, 258, 300, 10, 14, VDemoMuted,
    '过程在控时，挑片是对的：问题在那一片，不在工艺。');
  Para(C, 404, 330, 300, 10, 14, VDemoAmber,
    '本案过程越限，所以这三片先挂着——它们可能只是漂移的受害者。');

  Card(C, 744, 100, 348, 380, '停线查工艺', '过程越限，单件也许全过', VDemoRed);
  C.DrawText('1 次', 764, 152, 24, VDemoRed);
  Para(C, 764, 196, 300, 10, 14, VDemoText,
    Format('第 %d 片越限，斜率 %.2f 级/片，末端 %.2f 级。',
    [FBreach, FSlopeSeg, FDriftEnd]));
  Para(C, 764, 258, 300, 10, 14, VDemoMuted,
    '三个来源，按发生率排：镀膜厚度、照明衰减、夹具基准面。三者都让整片一起变，' +
    '单件判据全都看不见。');
  Para(C, 764, 350, 300, 10, 14, VDemoRed,
    '停线不是停机：先复测标准片，把 σ 与偏移重新定一次。');

  Card(C, 1104, 100, 312, 380, '补拍 / 先别判', '统计本身不可信时', VDemoMuted);
  C.DrawText('0 次', 1124, 152, 24, VDemoMuted);
  Para(C, 1124, 196, 268, 10, 14, VDemoText,
    '触发条件：模板样本少于 8 片、装夹重复性超过 4 px、或 σ 超过 3 级。');
  Para(C, 1124, 280, 268, 10, 14, VDemoMuted,
    Format('本案 24 片、%.1f px、σ = %.2f，都不触发。', [FSlip, FSigma]));
  Para(C, 1124, 352, 268, 10, 14, VDemoAmber,
    '宁可停机重拍，也不判。');

  Card(C, 24, 496, 700, 148, '这一批怎么处置', '单件 + 过程，两条一起读',
    VDemoText);
  C.DrawText(Format('单件 %d 过 / %d 废；过程 %s（第 %d 片越限，末端 %.2f 级）。',
    [FOk, FNg, FVerdict, FBreach, FDriftEnd]), 44, 548, 11, VDemoText);
  C.DrawText('先按「停线查工艺」走：复测标准片、查镀膜与照明；', 44, 576, 10,
    VDemoAmber);
  C.DrawText('复测通过后，再单独复判 ' + IntToStr(FNgSlice) + ' 号片。', 44,
    598, 10, VDemoAmber);
  C.DrawText('只按单件判据处置，这一批会整批放行。', 44, 624, 10, VDemoMuted);

  Card(C, 744, 496, 672, 148, '五条坦白', '', VDemoMuted);
  C.DrawText('1  24 片都是合成图：慢场是高斯穹顶，漂移是直线，噪声是均匀分布。',
    764, 530, 9, VDemoMuted);
  C.DrawText('2  只做平移对齐，不做转角；转角超过 0.1° 要回到基准点方案。',
    764, 552, 9, VDemoMuted);
  C.DrawText('3  控制限取自本批前 14 片，真实产线要从历史批次取。', 764, 574,
    9, VDemoMuted);
  C.DrawText('4  斜率阈值 0.18 级/片由这条演示线反推，不是行业值。', 764, 596,
    9, VDemoMuted);
  C.DrawText('5  ' + IntToStr(FOk) + ' 片「干净」只是局部判据的结论，过程判据并不认。', 764, 618,
    9, VDemoMuted);

  DeckPageFooter(C, W, H, 6, 6, '出口', '三条出口 + 一条不判');
end;
procedure TBatchScene.Render(const C: TLearnCanvas; const W, H: Integer;
  const Page: Integer);
begin
  case Page of
    0: Page1(C, W, H);
    1: Page2(C, W, H);
    2: Page3(C, W, H);
    3: Page4(C, W, H);
    4: Page5(C, W, H);
  else
    Page6(C, W, H);
  end;
end;

function TBatchScene.Report: string;
begin
  Result := FReport;
end;

procedure TBatchScene.WriteCsv(const AFile: string);
var
  L: TStringList;
  I: Integer;
begin
  L := TStringList.Create;
  try
    L.Add('slice,bias_true,bias_meas,place_true_x,place_true_y,' +
      'place_al_x,place_al_y,resid,local,sev,defn,ok,breach');
    for I := 0 to LotN - 1 do
      L.Add(Format('%d,%.3f,%.3f,%.2f,%.2f,%.2f,%.2f,%.2f,%d,%.1f,%d,%s,%s',
        [I + 1, FSlice[I].Bias, FSlice[I].Meas, FSlice[I].Jx, FSlice[I].Jy,
         FSlice[I].AlX, FSlice[I].AlY, FSlice[I].Resid, FSlice[I].Local,
         FSlice[I].Sev, FSlice[I].DefN,
         BoolToStr(FSlice[I].Ok, True), BoolToStr(FSlice[I].Breach, True)]));
    L.SaveToFile(AFile);
  finally
    L.Free;
  end;
end;

end.
