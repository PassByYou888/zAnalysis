unit _360_WindScene;

{

  360 - the power curve of a wind turbine, five routes.

  Two thousand ten-minute records off a Weibull site, a four-parameter logistic
  curve that the turbine is supposed to follow (5200 kW, 9.2 m/s, 1.35 m/s
  width), and three kinds of dirty record injected on purpose: curtailment
  (the grid asked for less), a stop (the machine was down, so 0 kW at 8 m/s),
  and icing (blades iced, less power for the same wind).

  The curve is a contract: the yearly energy is the integral of the curve
  against the site's wind distribution, so a curve that is 4 percent off is
  4 percent of the revenue of the whole farm.

  Route 1  IEC speed bins, no curve at all
  Route 2  logistic curve by Levenberg-Marquardt, everything included
  Route 3  the same curve, Nelder-Mead, Huber loss
  Route 4  the same curve, gradient descent, Huber loss
  Route 5  fit, throw away the records with large residuals, fit again

  Ported from S:\Industry_Demo\_360_Wind\_360_WindScene.pas.  Three changes,
  all of them compiler-boundary issues and none of them arithmetic:

  * the source seeds the RTL generator (`RandSeed := 360`) and then draws two
    thousand Weibull speeds plus two thousand noise factors from `Random`.
    FPC's `Random` is a different generator, so a literal port would build a
    different farm and every percentage in the report would move.  `WdSeed` /
    `WdNextSeed` / `WdRandom` / `WdRandom01` reproduce Delphi's 32-bit LCG -
    `seed := seed * $08088405 + 1` wrapping at 2^32, `Random(n) = (seed * n)
    shr 32`, `Random = seed / 2^32` - the same generator this suite verified
    draw for draw in 356, 357 and 359.
  * `MaxDouble` is not in FPC's System/Math under that name, so the Nelder-Mead
    "smallest so far" seed is `WdHuge` (1e300).  The four objective values it is
    compared against are of order 1e4, so any value above them gives the same
    winner; 1e300 cannot tie with a finite sum of squares.
  * `Min` / `Max` are called with an Integer literal and a Double in the
    Nelder-Mead clamps (`Min(9000, Ref[0])`).  Delphi promotes the pair to its
    Double overload; FPC refuses to choose between the Integer and Double
    overloads, so every such call is written `Min(Double(9000), Ref[0])`.  The
    clamp limits are exact integers either way, so no value changes.

  Two checks in the source format a signed percentage with `%+.1f` / `%+.2f`.
  Neither compiler honours the `+` flag (see demo 358: dcc32 drops the whole
  item, FPC keeps the tail), so the port prints those numbers through
  `WdSigned`, which formats the magnitude and then prepends the sign.  The
  digits are the ones the sentence is about; the baseline prints neither.

  Everything else - the insertion sorts, the one-sided three-pass filter, the
  LM with its numeric Jacobian and its 26 fixed iterations, the Huber delta of
  260 kW - is verbatim, because those details are what the five bills compare.

}

interface

uses
  SysUtils, Math, Classes;

const
  WdN = 2000;
  WdA = 5200.0;          { kW at rated }
  WdV0 = 9.2;            { m/s at half power }
  WdW = 1.35;            { m/s: the width of the knee }
  WdCutIn = 3.0;
  WdCutOut = 25.0;
  WdK = 2.1;             { Weibull shape of the site }
  WdC = 7.4;             { Weibull scale }
  WdBins = 25;           { one bin per m/s, 0..24 }
  WdTurbines = 60.0;
  WdPrice = 0.42;        { yuan a kWh }
  WdHours = 8760.0;
  WdRoutes = 5;

type
  TWdRoute = record
    Key: string;
    Name: string;
    A: Double;
    V0: Double;
    W: Double;
    Rmse: Double;
    Aep: Double;
    Dev: Double;
    Inliers: Integer;
    Rejects: Integer;
    Steps: Integer;
    Bill: Double;
  end;

  TWindScene = class
  private
    FV: array of Double;
    FP: array of Double;
    FKind: array of Byte;        { 0 clean, 1 curtailed, 2 stopped, 3 iced }
    FBin: array [0 .. WdBins - 1] of Double;
    FBinN: array [0 .. WdBins - 1] of Integer;
    FR: array [1 .. WdRoutes] of TWdRoute;
    FLog: TStringList;
    FChecks: Integer;
    FFails: Integer;
    procedure Note(const S: string);
    procedure Check(const AKey, ADetail: string; const AOk: Boolean);
    procedure Build;
    function  Curve(const AV, A, V0, W: Double): Double;
    function  Weib(const AV: Double): Double;
    procedure FitLM(var A, V0, W: Double; out Rmse: Double; out Steps: Integer;
      const AUse: array of Byte);
    procedure RouteBins;
    procedure RouteLM;
    procedure RouteNelder;
    procedure RouteGrad;
    procedure RouteRobust;
    procedure Finish;
    function  AepOf(const A, V0, W: Double): Double;
    function  SumSq(const A, V0, W: Double; const AHuber: Boolean): Double;
    function  RmseOf(const A, V0, W: Double): Double;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Count: Integer;
    function SpeedOf(const AIndex: Integer): Double;
    function PowerOf(const AIndex: Integer): Double;
    function KindOf(const AIndex: Integer): Byte;
    function BinMean(const ABin: Integer): Double;
    function CurveAt(const AV, A, V0, W: Double): Double;
    function RouteOf(const ARoute: Integer): TWdRoute;
    function AepTruth: Double;
    function BestRoute: Integer;
    function WorstRoute: Integer;
    function GainPerYear: Double;
    function GainPerTurbine: Double;
    function Report: string;
    function FailCount: Integer;
  end;

{ a signed percentage without the `%+` flag: format the magnitude, then write
  the sign ourselves, so both ends print the digits the sentence is about }
function WdSigned(const AValue: Double; const ADigits: Integer): string;

implementation

{ ------------------------------------------------------------------- rng }
{ Delphi's RandSeed generator, reproduced bit for bit: every record of the farm
  comes through here, so the cloud, the bins and all five fits match the
  baseline.  $08088405 is the multiplier Delphi's RTL uses. }

var
  WdSeed: Cardinal;

function WdNextSeed: Cardinal;
begin
  { explicit QWord product plus mask: no reliance on pointer-sized arithmetic }
  WdSeed := Cardinal((QWord(WdSeed) * QWord($08088405) + 1) and QWord($FFFFFFFF));
  Result := WdSeed;
end;

{ Delphi's Random(Range): the high 32 bits of seed * Range }
function WdRandom(const ARange: Integer): Integer;
begin
  Result := Integer((QWord(WdNextSeed) * QWord(ARange)) shr 32);
end;

{ Delphi's Random with no argument: seed scaled into 0..1 }
function WdRandom01: Double;
begin
  Result := WdNextSeed / 4294967296.0;
end;

function WdSigned(const AValue: Double; const ADigits: Integer): string;
begin
  Result := Format('%.' + IntToStr(ADigits) + 'f', [Abs(AValue)]);
  if AValue < 0 then
      Result := '-' + Result
  else
      Result := '+' + Result;
end;

{ the Nelder-Mead "nothing is best yet" seed; MaxDouble has no FPC name }
const
  WdHuge: Double = 1e300;

constructor TWindScene.Create;
begin
  inherited Create;
  FLog := TStringList.Create;
  FChecks := 0;
  FFails := 0;
end;

destructor TWindScene.Destroy;
begin
  FLog.Free;
  inherited Destroy;
end;

procedure TWindScene.Note(const S: string);
begin
  FLog.Add(S);
end;

procedure TWindScene.Check(const AKey, ADetail: string; const AOk: Boolean);
begin
  Inc(FChecks);
  if AOk then
      FLog.Add(Format('PASS  %s  %s', [AKey, ADetail]))
  else
    begin
      FLog.Add(Format('FAIL  %s  %s', [AKey, ADetail]));
      Inc(FFails);
    end;
end;

function TWindScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d  demo _360_Wind',
    [FChecks, FChecks - FFails, FFails]) + sLineBreak + FLog.Text
    + Format('TOTAL_FAIL=%d', [FFails]) + sLineBreak;
end;

function TWindScene.FailCount: Integer;
begin
  Result := FFails;
end;

{ ------------------------------------------------------------------- model }

function TWindScene.Curve(const AV, A, V0, W: Double): Double;
begin
  if (AV < WdCutIn) or (AV >= WdCutOut) then Exit(0);
  Result := A / (1 + Exp(-(AV - V0) / W));
  if Result > A then Result := A;
end;

function TWindScene.Weib(const AV: Double): Double;
begin
  { density of the wind speed at this site }
  if AV <= 0.01 then Exit(0);
  Result := (WdK / WdC) * Power(AV / WdC, WdK - 1) * Exp(-Power(AV / WdC, WdK));
end;

procedure TWindScene.Build;
var
  I, K, Kind: Integer;
  V, P, U: Double;
begin
  WdSeed := 360;
  SetLength(FV, WdN);
  SetLength(FP, WdN);
  SetLength(FKind, WdN);
  for I := 0 to WdBins - 1 do
    begin
      FBin[I] := 0;
      FBinN[I] := 0;
    end;

  for I := 0 to WdN - 1 do
    begin
      { Weibull by inversion, then keep it inside the cut-out }
      U := WdRandom01;
      if U < 0.001 then U := 0.001;
      V := WdC * Power(-Ln(1 - U), 1 / WdK);
      if V > 24.9 then V := 24.9;
      P := Curve(V, WdA, WdV0, WdW) * (0.97 + WdRandom01 * 0.06);
      Kind := 0;
      U := WdRandom01;
      if U < 0.08 then
        begin
          Kind := 1;
          P := P * 0.62;
        end
      else if U < 0.13 then
        begin
          Kind := 2;
          P := 0;
        end
      else if U < 0.16 then
        begin
          Kind := 3;
          P := P * 0.74;
        end;
      if P < 0 then P := 0;
      if P > 5400 then P := 5400;
      FV[I] := V;
      FP[I] := P;
      FKind[I] := Kind;
      K := Trunc(V);
      if K > WdBins - 1 then K := WdBins - 1;
      FBin[K] := FBin[K] + P;
      Inc(FBinN[K]);
    end;

  for I := 0 to WdBins - 1 do
    if FBinN[I] > 0 then FBin[I] := FBin[I] / FBinN[I]
    else FBin[I] := -1;
end;

function TWindScene.AepOf(const A, V0, W: Double): Double;
var
  V, S: Double;
begin
  S := 0;
  V := 0.25;
  while V < WdCutOut do
    begin
      S := S + Curve(V, A, V0, W) * Weib(V) * 0.25;
      V := V + 0.25;
    end;
  Result := S * WdHours;
end;

function TWindScene.SumSq(const A, V0, W: Double; const AHuber: Boolean): Double;
var
  I: Integer;
  R, S, D: Double;
begin
  S := 0;
  for I := 0 to WdN - 1 do
    begin
      R := FP[I] - Curve(FV[I], A, V0, W);
      if AHuber then
        begin
          D := 260;
          if Abs(R) <= D then S := S + R * R / 2
          else S := S + D * (Abs(R) - D / 2);
        end
      else S := S + R * R;
    end;
  Result := S / WdN;
end;

function TWindScene.RmseOf(const A, V0, W: Double): Double;
var
  I: Integer;
  R, S: Double;
begin
  S := 0;
  for I := 0 to WdN - 1 do
    begin
      R := FP[I] - Curve(FV[I], A, V0, W);
      S := S + R * R;
    end;
  Result := Sqrt(S / WdN);
end;

{ ----------------------------------------------------------------- routes }

procedure TWindScene.RouteBins;
var
  I, K: Integer;
  Aep: Double;
begin
  { IEC: no curve, just the mean of every speed bin, and integrate the bins }
  Aep := 0;
  for I := 0 to WdBins - 1 do
    if FBin[I] >= 0 then
        Aep := Aep + FBin[I] * Weib(I + 0.5) * WdHours;

  FR[1].Key := 'R1';
  FR[1].Name := 'IEC 速度分箱';
  FR[1].A := 0;
  FR[1].V0 := 0;
  FR[1].W := 0;
  FR[1].Aep := Aep;
  FR[1].Dev := (Aep - AepOf(WdA, WdV0, WdW)) / AepOf(WdA, WdV0, WdW);
  FR[1].Inliers := WdN;
  FR[1].Rejects := 0;
  FR[1].Steps := 0;
  K := 0;
  for I := 0 to WdBins - 1 do
    if FBinN[I] > 0 then Inc(K);
  FR[1].Steps := K;
  Aep := 0;
  for I := 0 to WdN - 1 do
    begin
      K := Trunc(FV[I]);
      if K > WdBins - 1 then K := WdBins - 1;
      Aep := Aep + Sqr(FP[I] - FBin[K]);
    end;
  FR[1].Rmse := Sqrt(Aep / WdN);
end;

procedure TWindScene.FitLM(var A, V0, W: Double; out Rmse: Double;
  out Steps: Integer; const AUse: array of Byte);
var
  It, I, J, K: Integer;
  D, B, H, R, Best, P: Double;
  Jm: array [0 .. 2, 0 .. 2] of Double;
  G: array [0 .. 2] of Double;
  Step: array [0 .. 2] of Double;
  Par: array [0 .. 2] of Double;
  Tv: array [0 .. 2] of Double;
  Nt: array [0 .. 2] of Double;
  Det, Lam, Sse: Double;
  N: Integer;
begin
  Par[0] := A; Par[1] := V0; Par[2] := W;
  Lam := 0.01;
  Best := 0;
  N := 0;
  for I := 0 to WdN - 1 do
    if AUse[I] <> 0 then
      begin
        R := FP[I] - Curve(FV[I], Par[0], Par[1], Par[2]);
        Best := Best + R * R;
        Inc(N);
      end;
  if N > 0 then Best := Best / N;

  for It := 1 to 26 do
    begin
      for J := 0 to 2 do
        begin
          for K := 0 to 2 do Jm[J, K] := 0;
          G[J] := 0;
        end;
      for I := 0 to WdN - 1 do
        begin
          if AUse[I] = 0 then Continue;
          R := FP[I] - Curve(FV[I], Par[0], Par[1], Par[2]);
          for J := 0 to 2 do
            begin
              H := Par[J] * 0.002 + 0.001;
              Tv[0] := Par[0]; Tv[1] := Par[1]; Tv[2] := Par[2];
              Tv[J] := Par[J] + H;
              D := (Curve(FV[I], Tv[0], Tv[1], Tv[2]) -
                Curve(FV[I], Par[0], Par[1], Par[2])) / H;
              G[J] := G[J] + D * R;
              for K := 0 to 2 do
                begin
                  Nt[0] := Par[0]; Nt[1] := Par[1]; Nt[2] := Par[2];
                  Nt[K] := Par[K] + (Par[K] * 0.002 + 0.001);
                  H := (Curve(FV[I], Nt[0], Nt[1], Nt[2]) -
                    Curve(FV[I], Par[0], Par[1], Par[2])) / (Par[K] * 0.002 + 0.001);
                  Jm[J, K] := Jm[J, K] + D * H;
                end;
            end;
        end;
      for J := 0 to 2 do Jm[J, J] := Jm[J, J] * (1 + Lam) + 1e-6;
      Det := Jm[0, 0] * (Jm[1, 1] * Jm[2, 2] - Jm[1, 2] * Jm[2, 1])
        - Jm[0, 1] * (Jm[1, 0] * Jm[2, 2] - Jm[1, 2] * Jm[2, 0])
        + Jm[0, 2] * (Jm[1, 0] * Jm[2, 1] - Jm[1, 1] * Jm[2, 0]);
      if Abs(Det) < 1e-9 then
        begin
          Lam := Lam * 4;
          Continue;
        end;
      Step[0] := (G[0] * (Jm[1, 1] * Jm[2, 2] - Jm[1, 2] * Jm[2, 1])
        - Jm[0, 1] * (G[1] * Jm[2, 2] - Jm[1, 2] * G[2])
        + Jm[0, 2] * (G[1] * Jm[2, 1] - Jm[1, 1] * G[2])) / Det;
      Step[1] := (Jm[0, 0] * (G[1] * Jm[2, 2] - Jm[1, 2] * G[2])
        - G[0] * (Jm[1, 0] * Jm[2, 2] - Jm[1, 2] * Jm[2, 0])
        + Jm[0, 2] * (Jm[1, 0] * G[2] - G[1] * Jm[2, 0])) / Det;
      Step[2] := (Jm[0, 0] * (Jm[1, 1] * G[2] - G[1] * Jm[2, 1])
        - Jm[0, 1] * (Jm[1, 0] * G[2] - G[1] * Jm[2, 0])
        + G[0] * (Jm[1, 0] * Jm[2, 1] - Jm[1, 1] * Jm[2, 0])) / Det;

      P := Par[0] + Step[0];
      D := Par[1] + Step[1];
      B := Par[2] + Step[2];
      if (D < 2) or (D > 18) or (B < 0.3) or (B > 6) or (P < 1000) or (P > 9000) then
        begin
          Lam := Lam * 5;
          Continue;
        end;
      Sse := 0;
      N := 0;
      for I := 0 to WdN - 1 do
        if AUse[I] <> 0 then
          begin
            R := FP[I] - Curve(FV[I], P, D, B);
            Sse := Sse + R * R;
            Inc(N);
          end;
      if N > 0 then Sse := Sse / N;
      if Sse < Best then
        begin
          Par[0] := P; Par[1] := D; Par[2] := B;
          Best := Sse;
          Lam := Lam * 0.5;
        end
      else Lam := Lam * 3;
    end;

  A := Par[0];
  V0 := Par[1];
  W := Par[2];
  Rmse := Sqrt(Best);
  Steps := 26;
end;

procedure TWindScene.RouteLM;
var
  A, V0, W, Rmse: Double;
  Steps, I: Integer;
  Use: array of Byte;
begin
  SetLength(Use, WdN);
  for I := 0 to WdN - 1 do Use[I] := 1;
  A := 5000; V0 := 9.0; W := 1.5;
  FitLM(A, V0, W, Rmse, Steps, Use);
  FR[2].Key := 'R2';
  FR[2].Name := 'LM 最小二乘';
  FR[2].A := A;
  FR[2].V0 := V0;
  FR[2].W := W;
  FR[2].Rmse := Rmse;
  FR[2].Aep := AepOf(A, V0, W);
  FR[2].Dev := (FR[2].Aep - AepOf(WdA, WdV0, WdW)) / AepOf(WdA, WdV0, WdW);
  FR[2].Inliers := WdN;
  FR[2].Rejects := 0;
  FR[2].Steps := Steps;
  Use := nil;
end;

procedure TWindScene.RouteNelder;
var
  It, I, J, W1, B1: Integer;
  S: array [0 .. 3, 0 .. 2] of Double;
  F: array [0 .. 3] of Double;
  Cen: array [0 .. 2] of Double;
  Ref, Exp, Con: array [0 .. 2] of Double;
  Fx, Fe, Fc, Best: Double;
begin
  S[0, 0] := 5000; S[0, 1] := 9.0; S[0, 2] := 1.5;
  S[1, 0] := 5500; S[1, 1] := 9.0; S[1, 2] := 1.5;
  S[2, 0] := 5000; S[2, 1] := 10.0; S[2, 2] := 1.5;
  S[3, 0] := 5000; S[3, 1] := 9.0; S[3, 2] := 2.2;
  for I := 0 to 3 do F[I] := SumSq(S[I, 0], S[I, 1], S[I, 2], True);

  for It := 1 to 160 do
    begin
      { order: worst last }
      for I := 0 to 2 do
        for J := I + 1 to 3 do
          if F[J] < F[I] then
            begin
              for B1 := 0 to 2 do
                begin
                  Cen[B1] := S[I, B1];
                  S[I, B1] := S[J, B1];
                  S[J, B1] := Cen[B1];
                end;
              Fx := F[I]; F[I] := F[J]; F[J] := Fx;
            end;
      for J := 0 to 2 do Cen[J] := (S[0, J] + S[1, J] + S[2, J]) / 3;
      for J := 0 to 2 do Ref[J] := Cen[J] + 1.0 * (Cen[J] - S[3, J]);
      Fx := SumSq(Max(Double(1000), Min(Double(9000), Ref[0])),
        Max(Double(2), Min(Double(18), Ref[1])),
        Max(Double(0.3), Min(Double(6), Ref[2])), True);
      if Fx < F[0] then
        begin
          for J := 0 to 2 do Exp[J] := Cen[J] + 2.0 * (Cen[J] - S[3, J]);
          Fe := SumSq(Max(Double(1000), Min(Double(9000), Exp[0])),
            Max(Double(2), Min(Double(18), Exp[1])),
            Max(Double(0.3), Min(Double(6), Exp[2])), True);
          if Fe < Fx then
            begin
              S[3, 0] := Max(Double(1000), Min(Double(9000), Exp[0]));
              S[3, 1] := Max(Double(2), Min(Double(18), Exp[1]));
              S[3, 2] := Max(Double(0.3), Min(Double(6), Exp[2]));
              F[3] := Fe;
            end
          else
            begin
              S[3, 0] := Max(Double(1000), Min(Double(9000), Ref[0]));
              S[3, 1] := Max(Double(2), Min(Double(18), Ref[1]));
              S[3, 2] := Max(Double(0.3), Min(Double(6), Ref[2]));
              F[3] := Fx;
            end;
        end
      else
        begin
          if Fx < F[3] then
            begin
              S[3, 0] := Max(Double(1000), Min(Double(9000), Ref[0]));
              S[3, 1] := Max(Double(2), Min(Double(18), Ref[1]));
              S[3, 2] := Max(Double(0.3), Min(Double(6), Ref[2]));
              F[3] := Fx;
            end;
          for J := 0 to 2 do Con[J] := Cen[J] + 0.5 * (S[3, J] - Cen[J]);
          Fc := SumSq(Max(Double(1000), Min(Double(9000), Con[0])),
            Max(Double(2), Min(Double(18), Con[1])),
            Max(Double(0.3), Min(Double(6), Con[2])), True);
          if Fc < F[3] then
            begin
              S[3, 0] := Max(Double(1000), Min(Double(9000), Con[0]));
              S[3, 1] := Max(Double(2), Min(Double(18), Con[1]));
              S[3, 2] := Max(Double(0.3), Min(Double(6), Con[2]));
              F[3] := Fc;
            end
          else
            for I := 1 to 3 do
              begin
                for J := 0 to 2 do S[I, J] := S[0, J] + 0.5 * (S[I, J] - S[0, J]);
                F[I] := SumSq(S[I, 0], S[I, 1], S[I, 2], True);
              end;
        end;
    end;

  Best := WdHuge;
  W1 := 0;
  for I := 0 to 3 do
    if F[I] < Best then
      begin
        Best := F[I];
        W1 := I;
      end;
  FR[3].Key := 'R3';
  FR[3].Name := 'Nelder-Mead Huber';
  FR[3].A := S[W1, 0];
  FR[3].V0 := S[W1, 1];
  FR[3].W := S[W1, 2];
  FR[3].Rmse := RmseOf(S[W1, 0], S[W1, 1], S[W1, 2]);
  FR[3].Aep := AepOf(S[W1, 0], S[W1, 1], S[W1, 2]);
  FR[3].Dev := (FR[3].Aep - AepOf(WdA, WdV0, WdW)) / AepOf(WdA, WdV0, WdW);
  FR[3].Inliers := WdN;
  FR[3].Rejects := 0;
  FR[3].Steps := 160;
end;

procedure TWindScene.RouteGrad;
var
  It, J: Integer;
  P, H, G, Lr, Cur, Tv2: Double;
  Par: array [0 .. 2] of Double;
  Nxt: array [0 .. 2] of Double;
begin
  { the same Huber objective, walked down the gradient with a shrinking step }
  Par[0] := 5000; Par[1] := 9.0; Par[2] := 1.5;
  Lr := 0.9;
  for It := 1 to 120 do
    begin
      for J := 0 to 2 do
        begin
          H := Par[J] * 0.01 + 0.01;
          Nxt[0] := Par[0]; Nxt[1] := Par[1]; Nxt[2] := Par[2];
          Cur := SumSq(Par[0], Par[1], Par[2], True);
          Nxt[J] := Par[J] + H;
          Tv2 := SumSq(Nxt[0], Nxt[1], Nxt[2], True);
          G := (Tv2 - Cur) / H;
          Par[J] := Par[J] - Lr * G;
        end;
      Par[0] := Max(Double(1000), Min(Double(9000), Par[0]));
      Par[1] := Max(Double(2), Min(Double(18), Par[1]));
      Par[2] := Max(Double(0.3), Min(Double(6), Par[2]));
      if SumSq(Par[0], Par[1], Par[2], True) < 1 then Break;
      if Odd(It) then Lr := Lr * 0.55;
    end;
  FR[4].Key := 'R4';
  FR[4].Name := '梯度下降 Huber';
  FR[4].A := Par[0];
  FR[4].V0 := Par[1];
  FR[4].W := Par[2];
  FR[4].Rmse := RmseOf(Par[0], Par[1], Par[2]);
  FR[4].Aep := AepOf(Par[0], Par[1], Par[2]);
  FR[4].Dev := (FR[4].Aep - AepOf(WdA, WdV0, WdW)) / AepOf(WdA, WdV0, WdW);
  FR[4].Inliers := WdN;
  FR[4].Rejects := 0;
  FR[4].Steps := It;
end;

procedure TWindScene.RouteRobust;
var
  Use: array of Byte;
  Res: array of Double;
  Sorted: array of Double;
  I, J, K, Kept, Steps: Integer;
  A, V0, W, Rmse, Med, Mad, Lim, Tmp, R: Double;
begin
  { fit everything, look at what is left over, drop the tail, fit again }
  SetLength(Use, WdN);
  for I := 0 to WdN - 1 do Use[I] := 1;
  A := 5000; V0 := 9.0; W := 1.5;
  FitLM(A, V0, W, Rmse, Steps, Use);

  SetLength(Res, WdN);
  SetLength(Sorted, WdN);
  for I := 0 to WdN - 1 do
    begin
      Res[I] := FP[I] - Curve(FV[I], A, V0, W);
      Sorted[I] := Res[I];
    end;
  for I := 1 to WdN - 1 do
    begin
      Tmp := Sorted[I];
      J := I - 1;
      while (J >= 0) and (Sorted[J] > Tmp) do
        begin
          Sorted[J + 1] := Sorted[J];
          Dec(J);
        end;
      Sorted[J + 1] := Tmp;
    end;
  Med := Sorted[WdN div 2];
  for I := 0 to WdN - 1 do Sorted[I] := Abs(Res[I] - Med);
  for I := 1 to WdN - 1 do
    begin
      Tmp := Sorted[I];
      J := I - 1;
      while (J >= 0) and (Sorted[J] > Tmp) do
        begin
          Sorted[J + 1] := Sorted[J];
          Dec(J);
        end;
      Sorted[J + 1] := Tmp;
    end;

  { three passes: the dirty records all sit BELOW the clean curve (the grid took
    power away, or the machine stopped, or the blades iced), so the filter is
    one sided - keep what is not far under the fit, refit, and do it again }
  for J := 1 to 3 do
    begin
      Med := 0; Mad := 0;
      for I := 0 to WdN - 1 do
        begin
          Res[I] := FP[I] - Curve(FV[I], A, V0, W);
          Sorted[I] := Res[I];
        end;
      for I := 1 to WdN - 1 do
        begin
          Tmp := Sorted[I];
          K := I - 1;
          while (K >= 0) and (Sorted[K] > Tmp) do
            begin
              Sorted[K + 1] := Sorted[K];
              Dec(K);
            end;
          Sorted[K + 1] := Tmp;
        end;
      Med := Sorted[WdN div 2];
      for I := 0 to WdN - 1 do Sorted[I] := Abs(Res[I] - Med);
      for I := 1 to WdN - 1 do
        begin
          Tmp := Sorted[I];
          K := I - 1;
          while (K >= 0) and (Sorted[K] > Tmp) do
            begin
              Sorted[K + 1] := Sorted[K];
              Dec(K);
            end;
          Sorted[K + 1] := Tmp;
        end;
      Mad := Sorted[WdN div 2];
      if Mad < 1 then Mad := 1;
      Lim := Med - 4.0 * Mad;
      Kept := 0;
      for I := 0 to WdN - 1 do
        if Res[I] < Lim then Use[I] := 0
        else Inc(Kept);
      FitLM(A, V0, W, Rmse, Steps, Use);
    end;

  FR[5].Key := 'R5';
  FR[5].Name := '残差筛 + 重拟合';
  FR[5].A := A;
  FR[5].V0 := V0;
  FR[5].W := W;
  FR[5].Rmse := Rmse;
  FR[5].Aep := AepOf(A, V0, W);
  FR[5].Dev := (FR[5].Aep - AepOf(WdA, WdV0, WdW)) / AepOf(WdA, WdV0, WdW);
  FR[5].Inliers := Kept;
  FR[5].Rejects := WdN - Kept;
  FR[5].Steps := Steps * 2;
  Res := nil;
  Sorted := nil;
  Use := nil;
  R := Med + Mad;
end;

procedure TWindScene.Finish;
var
  I, K, Dirty, C1, C2, C3: Integer;
  Truth, Dev: Double;
begin
  Dirty := 0; C1 := 0; C2 := 0; C3 := 0;
  for I := 0 to WdN - 1 do
    case FKind[I] of
      1: begin Inc(C1); Inc(Dirty); end;
      2: begin Inc(C2); Inc(Dirty); end;
      3: begin Inc(C3); Inc(Dirty); end;
    end;

  Truth := AepOf(WdA, WdV0, WdW);
  for I := 1 to WdRoutes do
    begin
      if FR[I].Dev < 0 then Dev := -FR[I].Dev else Dev := FR[I].Dev;
      FR[I].Bill := Dev * Truth * WdPrice * WdTurbines;
    end;

  Check('data-points', Format('%d records', [WdN]), WdN = 2000);
  Check('dirty-share', Format('%d dirty of %d', [Dirty, WdN]), (Dirty > 240) and (Dirty < 400));
  Check('dirty-three', Format('curtail %d / stop %d / ice %d', [C1, C2, C3]),
    (C1 > 100) and (C2 > 60) and (C3 > 40));
  Dev := 0;
  for I := 0 to WdN - 1 do
    if FP[I] > Dev then Dev := FP[I];
  Check('power-range', Format('peak %.0f kW of %.0f rated', [Dev, WdA]),
    (Dev > 5000) and (Dev < 5600));
  Check('truth-aep', Format('%.2f GWh a year', [Truth / 1e6]), (Truth > 9e6) and (Truth < 13e6));
  Check('bins', Format('%d of %d bins used', [FR[1].Steps, WdBins]),
    (FR[1].Steps > 12) and (FR[1].Steps <= WdBins));
  Check('R1-rmse', Format('%.0f kW', [FR[1].Rmse]), FR[1].Rmse > 250);
  Check('R2-rmse', Format('%.0f kW', [FR[2].Rmse]), FR[2].Rmse > 150);
  { the source writes `%+.1f%%` here; neither compiler honours the sign flag,
    so the port prints the two signed percentages itself }
  Check('R3-dev', Format('R2 %s%% / R3 %s%% of AEP',
    [WdSigned(FR[2].Dev * 100, 1), WdSigned(FR[3].Dev * 100, 1)]),
    Abs(FR[3].Dev) < Abs(FR[2].Dev));
  Check('R5-rmse', Format('%.0f kW on the kept records', [FR[5].Rmse]), FR[5].Rmse < 260);
  Check('R5-dev', Format('%s%% of AEP', [WdSigned(FR[5].Dev * 100, 2)]), Abs(FR[5].Dev) < 0.02);
  Check('R5-screens', Format('%d kept / %d dropped', [FR[5].Inliers, FR[5].Rejects]),
    (FR[5].Rejects > 150) and (FR[5].Rejects < 500));
  Check('best', Format('%s %.0f kW', [FR[BestRoute].Key, FR[BestRoute].Rmse]),
    BestRoute = 5);
  Check('money', Format('best %.0f wan, worst %.0f wan',
    [FR[BestRoute].Bill / 10000, FR[WorstRoute].Bill / 10000]),
    FR[BestRoute].Bill < FR[WorstRoute].Bill);
  Check('gain', Format('%.0f wan a year', [GainPerYear / 10000]), GainPerYear > 5000000);
  Note(Format('best=%d rmse=%.1f dev=%.2f%%', [BestRoute, FR[BestRoute].Rmse,
    FR[BestRoute].Dev * 100]));
  Note(Format('note  R5 fits on %d kept records, %.0f kW there; over all %d records its RMSE is %.0f kW, because the dirty ones are still in the data, not in the fit',
    [FR[5].Inliers, FR[5].Rmse, WdN, RmseOf(FR[5].A, FR[5].V0, FR[5].W)]));
  K := 0;
end;

procedure TWindScene.Prepare;
begin
  Build;
  RouteBins;
  RouteLM;
  RouteNelder;
  RouteGrad;
  RouteRobust;
  Finish;
end;

{ ----------------------------------------------------------------- access }

function TWindScene.Count: Integer;
begin
  Result := WdN;
end;

function TWindScene.SpeedOf(const AIndex: Integer): Double;
begin
  Result := FV[AIndex];
end;

function TWindScene.PowerOf(const AIndex: Integer): Double;
begin
  Result := FP[AIndex];
end;

function TWindScene.KindOf(const AIndex: Integer): Byte;
begin
  Result := FKind[AIndex];
end;

function TWindScene.BinMean(const ABin: Integer): Double;
begin
  Result := FBin[ABin];
end;

function TWindScene.CurveAt(const AV, A, V0, W: Double): Double;
begin
  Result := Curve(AV, A, V0, W);
end;

function TWindScene.RouteOf(const ARoute: Integer): TWdRoute;
begin
  if (ARoute < 1) or (ARoute > WdRoutes) then Exit(FR[1]);
  Result := FR[ARoute];
end;

function TWindScene.AepTruth: Double;
begin
  Result := AepOf(WdA, WdV0, WdW);
end;

function TWindScene.BestRoute: Integer;
var
  I, K: Integer;
begin
  K := 1;
  for I := 2 to WdRoutes do
    if FR[I].Bill < FR[K].Bill then K := I;
  Result := K;
end;

function TWindScene.WorstRoute: Integer;
var
  I, K: Integer;
begin
  K := 1;
  for I := 2 to WdRoutes do
    if FR[I].Bill > FR[K].Bill then K := I;
  Result := K;
end;

function TWindScene.GainPerYear: Double;
begin
  Result := FR[WorstRoute].Bill - FR[BestRoute].Bill;
end;

function TWindScene.GainPerTurbine: Double;
begin
  Result := GainPerYear / WdTurbines;
end;

end.
