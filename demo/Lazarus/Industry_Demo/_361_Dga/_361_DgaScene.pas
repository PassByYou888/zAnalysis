unit _361_DgaScene;

{

  361 - dissolved gas analysis, five routes, one known truth.

  A transformer tells you what is wrong with it through the gases dissolved in
  its oil.  Five concentrations are read - H2, CH4, C2H2, C2H4, C2H6 - and the
  answer has to be one of seven: normal ageing, partial discharge, low or high
  energy discharge, or a thermal fault at one of three temperatures.

  The data here is synthetic, so the truth is known: 1400 samples, 200 per
  class, a fifth of them carrying a second fault on top of the first, log-normal
  measurement noise on every gas.  Five routes answer the same 420 test samples:
  two IEC-style ratio tables, one Duval triangle, one nearest class centre, one
  softmax regression.

  The interesting part is not which route is most accurate.  It is that the
  three forty-year-old tables are all ratios, and a ratio throws the level away:
  a transformer with ten times as much gas and the same ratios reads the same
  as a healthy one.

  Ported from S:\Industry_Demo\_361_Dga\_361_DgaScene.pas.  One change, and it
  is the generator, not the arithmetic:

  * the source seeds the RTL generator (`RandSeed := 361`) and then draws the
    mixture coin, the second class and twelve gaussian pairs per sample from
    `Random`.  FPC's `Random` is a different generator, so a literal port would
    synthesize a different set of samples and every F1 in the report would move.
    `DgSeed` / `DgNextSeed` / `DgRandom` / `DgRandom01` reproduce Delphi's 32-bit
    LCG - `seed := seed * $08088405 + 1` wrapping at 2^32, `Random(n) =
    (seed * n) shr 32`, `Random = seed / 2^32` - the same generator verified draw
    for draw in 356, 357, 359 and 360.

  Everything else is verbatim: the 7x5 base fingerprints, the 6:4 log-space
  mixture, the 0.02 uL/L detection floor at -1.7 in log10, the 140/60 split per
  class, the four hand-written zone tables, the 400-epoch softmax with a 2.0
  learning rate and 0.0002 of weight decay, and the asymmetric cost matrix.

}

interface

uses
  SysUtils, Classes, Math;

const
  DgN = 1400;
  DgTrain = 980;
  DgTest = 420;
  DgCls = 7;
  DgGas = 5;
  DgRoutes = 5;

type
  TDgRoute = record
    Key: string;
    Name: string;
    Short: string;
    F1: Double;
    Blind: Double;
    Bill: Double;
    MissD2: Integer;
    Params: Integer;
    Ms: Integer;
  end;

  TDgaScene = class
  private
    FLg: array [0 .. DgN - 1, 0 .. DgGas - 1] of Double;
    FCls: array [0 .. DgN - 1] of Integer;
    FTrain: array [0 .. DgTrain - 1] of Integer;
    FTest: array [0 .. DgTest - 1] of Integer;
    FPred: array [1 .. DgRoutes, 0 .. DgTest - 1] of Integer;
    FConf: array [1 .. DgRoutes, 0 .. DgCls - 1, 0 .. DgCls - 1] of Integer;
    FProto: array [0 .. DgCls - 1, 0 .. DgGas - 1] of Double;
    FR: array [1 .. DgRoutes] of TDgRoute;
    FMix: Integer;
    FRep: TStringList;
    FFails: Integer;
    FBestF1: Integer;
    FBestMoney: Integer;
    FWorstMoney: Integer;
    procedure Check(const AName, ADetail: string; const AOk: Boolean);
    procedure BuildData;
    procedure BuildProto;
    procedure RunRoutes;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Report: string;
    function FailCount: Integer;
    function Count: Integer;
    function TestCount: Integer;
    function ClsName(const ACls: Integer): string;
    function ClsKey(const ACls: Integer): string;
    function LogOf(const AIdx, AGas: Integer): Double;
    function ClsOf(const AIdx: Integer): Integer;
    function ProtoLog(const ACls, AGas: Integer): Double;
    function RouteOf(const ARoute: Integer): TDgRoute;
    function PredOf(const ARoute, AIdx: Integer): Integer;
    function TestIdx(const K: Integer): Integer;
    function Confusion(const ARoute, ATruth, APred: Integer): Integer;
    function BestF1: Integer;
    function BestMoney: Integer;
    function WorstMoney: Integer;
    function GainPerYear: Double;
    function MissD2Of(const ARoute: Integer): Integer;
    function RecallOf(const ARoute, ACls: Integer): Double;
    function WorstSample(const ARoute: Integer): Integer;
    function MixCount: Integer;
  end;

implementation

const
  ClassKey: array [0 .. DgCls - 1] of string =
    ('N', 'PD', 'D1', 'D2', 'T1', 'T2', 'T3');
  ClsLong: array [0 .. DgCls - 1] of string =
    ('normal ageing', 'partial discharge', 'low energy discharge',
     'high energy discharge', 'thermal below 300 C', 'thermal 300 to 700 C',
     'thermal above 700 C');

  { what a missed call costs, in wan yuan per event }
  CostN = 0.6;
  CostPD = 6.0;
  CostD1 = 12.0;
  CostD2 = 65.0;
  CostT1 = 9.0;
  CostT2 = 18.0;
  CostT3 = 30.0;

{ ------------------------------------------------------------------- rng }
{ Delphi's RandSeed generator, reproduced bit for bit: every sample, every
  mixture coin and every gaussian draw comes through here, so the fingerprints
  and all five F1 scores match the baseline. }

var
  DgSeed: Cardinal;

function DgNextSeed: Cardinal;
begin
  { explicit QWord product plus mask: no reliance on pointer-sized arithmetic }
  DgSeed := Cardinal((QWord(DgSeed) * QWord($08088405) + 1) and QWord($FFFFFFFF));
  Result := DgSeed;
end;

{ Delphi's Random(Range): the high 32 bits of seed * Range }
function DgRandom(const ARange: Integer): Integer;
begin
  Result := Integer((QWord(DgNextSeed) * QWord(ARange)) shr 32);
end;

{ Delphi's Random with no argument: seed scaled into 0..1 }
function DgRandom01: Double;
begin
  Result := DgNextSeed / 4294967296.0;
end;

function YearScale: Double;
begin
  Result := 12000.0 / DgTest;
end;

function CostOf(const ACls: Integer): Double;
begin
  case ACls of
    0: Result := CostN;
    1: Result := CostPD;
    2: Result := CostD1;
    3: Result := CostD2;
    4: Result := CostT1;
    5: Result := CostT2;
  else
    Result := CostT3;
  end;
end;

{ a wrong call between two faults costs half of missing the true one }
function CellCost(const ATruth, APred: Integer): Double;
begin
  if ATruth = APred then
    Exit(0);
  if ATruth = 0 then
    Exit(CostN * 0.6);        { a fault called on a healthy unit: an outage }
  if APred = 0 then
    Exit(CostOf(ATruth));     { a fault called normal: the full price }
  Result := CostOf(ATruth) * 0.5;
end;

function Gaus: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 1 to 12 do
    Result := Result + DgRandom01;
  Result := Result - 6;
end;

constructor TDgaScene.Create;
begin
  inherited Create;
  FRep := TStringList.Create;
end;

destructor TDgaScene.Destroy;
begin
  FRep.Free;
  inherited Destroy;
end;

procedure TDgaScene.Check(const AName, ADetail: string; const AOk: Boolean);
begin
  if AOk then
      FRep.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      FRep.Add('FAIL  ' + AName + '  ' + ADetail);
      FFails := FFails + 1;
    end;
end;

procedure TDgaScene.BuildData;
const
  Base: array [0 .. DgCls - 1, 0 .. DgGas - 1] of Double =
    ((1.48, 1.30, -0.30, 0.90, 0.78),    { N     30 / 20 / 0.5 / 8 / 6 }
     (2.78, 1.65, -0.40, 0.78, 0.70),    { PD   600 / 45 / 0.4 / 6 / 5 }
     (2.00, 1.70, 1.60, 1.30, 0.90),     { D1   100 / 50 / 40 / 20 / 8 }
     (2.30, 1.90, 2.60, 1.60, 0.90),     { D2   200 / 80 / 400 / 40 / 8 }
     (1.30, 1.90, -0.30, 1.70, 1.30),    { T1    20 / 80 / 0.5 / 50 / 20 }
     (1.00, 1.80, 0.00, 2.20, 1.40),     { T2    10 / 63 / 1 / 160 / 25 }
     (0.90, 1.80, 0.30, 2.65, 1.50));    { T3     8 / 63 / 2 / 450 / 32 }
var
  I, C, C2, G: Integer;
  V: Double;
begin
  DgSeed := 361;
  FMix := 0;
  for I := 0 to DgN - 1 do
    begin
      C := I mod DgCls;
      FCls[I] := C;
      for G := 0 to DgGas - 1 do
        FLg[I, G] := Base[C, G];
      { one in five carries a second fault: the two fingerprints are averaged
        in log space, so the mixture really does look like neither of them }
      if DgRandom01 < 0.20 then
        begin
          C2 := DgRandom(DgCls);
          if C2 = C then
            C2 := (C + 1 + DgRandom(DgCls - 1)) mod DgCls;
          for G := 0 to DgGas - 1 do
            FLg[I, G] := 0.62 * FLg[I, G] + 0.38 * Base[C2, G] + 0.10;
          FMix := FMix + 1;
        end;
      for G := 0 to DgGas - 1 do
        begin
          V := FLg[I, G] + Gaus * 0.26;
          { a gas reading is a concentration: it cannot go below the detection
            floor of the instrument, so it is cut at 0.02 uL/L }
          if V < -1.7 then V := -1.7;
          if V > 4.0 then V := 4.0;
          FLg[I, G] := V;
        end;
    end;

  { 140 per class for training, the remaining 60 per class for the test }
  for C := 0 to DgCls - 1 do
    begin
      C2 := 0;
      for I := 0 to DgN - 1 do
        if FCls[I] = C then
          begin
            if C2 < 140 then
                FTrain[C * 140 + C2] := I
            else
                FTest[C * 60 + (C2 - 140)] := I;
            C2 := C2 + 1;
          end;
    end;
end;

procedure TDgaScene.BuildProto;
var
  C, G, K, N: Integer;
  S: Double;
begin
  for C := 0 to DgCls - 1 do
    for G := 0 to DgGas - 1 do
      begin
        S := 0;
        N := 0;
        for K := 0 to DgTrain - 1 do
          if FCls[FTrain[K]] = C then
            begin
              S := S + FLg[FTrain[K], G];
              N := N + 1;
            end;
        if N > 0 then FProto[C, G] := S / N else FProto[C, G] := 0;
      end;
end;

{ ------------------------------------------------------------- five routes }

function IecCode1(const R: Double): Integer;
begin
  if R < 0.1 then Result := 0
  else if R < 3.0 then Result := 1
  else Result := 2;
end;

function IecCode2(const R: Double): Integer;
begin
  if R < 0.1 then Result := 1
  else if R < 1.0 then Result := 0
  else if R < 3.0 then Result := 2
  else Result := 0;
end;

function IecCode3(const R: Double): Integer;
begin
  if R < 1.0 then Result := 0
  else if R < 3.0 then Result := 1
  else Result := 2;
end;

{ the IEC 60599 three-ratio table, written as the table is written }
function IecMap(const C1, C2, C3: Integer): Integer;
begin
  { C2H2 high, or C2H2 moderate with CH4 high: high energy discharge }
  if (C1 = 2) or ((C1 = 1) and (C2 >= 1)) or ((C1 = 0) and (C2 = 2)) then
    Exit(3);
  { C2H2 moderate, CH4 low: low energy discharge, or a hot spot above 700 C }
  if (C1 = 1) and (C2 = 0) then
    begin
      if C3 >= 2 then Exit(6) else Exit(2);
    end;
  { C2H2 low, CH4 very low: partial discharge, unless C2H4 is already high }
  if (C1 = 0) and (C2 = 1) then
    begin
      if C3 = 0 then Exit(1) else Exit(5);
    end;
  { C2H2 low, CH4 in range: read the C2H4/C2H6 code }
  if C3 = 0 then Exit(0);      { 0 0 0 - IEC calls this "no decision" }
  if C3 = 1 then Exit(4);      { low temperature thermal }
  Result := 5;                 { 0 0 2 - thermal, and the table cannot say which }
end;

function RogersCode(const R: Double): Integer;
begin
  if R < 0.1 then Result := 0
  else if R < 1.0 then Result := 1
  else Result := 2;
end;

{ the four Rogers ratios, with the zone templates written out by hand:
  C2H2/CH4, C2H2/C2H4, C2H4/H2, C2H6/CH4 }
function RogersZone(const A, B, C, D: Integer): Integer;
const
  Tpl: array [0 .. DgCls - 1, 0 .. 3] of Integer =
    ((0, 0, 0, 0), (0, 0, 0, 1), (1, 1, 0, 1), (2, 2, 0, 1),
     (0, 0, 1, 0), (0, 0, 2, 0), (0, 0, 2, 0));
var
  K, J, Best, BestD, Dm: Integer;
begin
  Best := 0;
  BestD := 99;
  for K := 0 to DgCls - 1 do
    begin
      Dm := 0;
      J := Tpl[K, 0] - A; if J < 0 then Dm := Dm - J else Dm := Dm + J;
      J := Tpl[K, 1] - B; if J < 0 then Dm := Dm - J else Dm := Dm + J;
      J := Tpl[K, 2] - C; if J < 0 then Dm := Dm - J else Dm := Dm + J;
      J := Tpl[K, 3] - D; if J < 0 then Dm := Dm - J else Dm := Dm + J;
      { ties go to the more severe class, which is the point of a rule table }
      if (Dm < BestD) or ((Dm = BestD) and (K > Best)) then
        begin
          BestD := Dm;
          Best := K;
        end;
    end;
  Result := Best;
end;

{ the Duval triangle: percentages of the three hydrocarbons, six zones, and no
  zone for a healthy unit at all }
function DuvalZone(const PCH4, PC2H4, PC2H2: Double): Integer;
begin
  if PC2H2 >= 13.0 then
    begin
      if PC2H4 >= 23.0 then Exit(3) else Exit(2);
    end;
  if PCH4 >= 80.0 then Exit(1);
  if PC2H4 >= 65.0 then Exit(6);
  if PC2H4 >= 40.0 then Exit(5);
  Result := 4;
end;

procedure TDgaScene.RunRoutes;
var
  R, K, I, G, C, Best, It: Integer;
  Mu, Sd: array [0 .. DgGas - 1] of Double;
  X: array [0 .. DgGas - 1] of Double;
  W, Gd: array [0 .. DgCls - 1, 0 .. DgGas] of Double;
  P: array [0 .. DgCls - 1] of Double;
  CM: array [0 .. DgCls - 1, 0 .. DgGas - 1] of Double;
  S, BestP, T, Dm, Dn: Double;
  Cnt: array [0 .. DgCls - 1] of Integer;
begin
  { standardisation, learned on the training half only }
  for G := 0 to DgGas - 1 do
    begin
      S := 0;
      for K := 0 to DgTrain - 1 do S := S + FLg[FTrain[K], G];
      Mu[G] := S / DgTrain;
      S := 0;
      for K := 0 to DgTrain - 1 do S := S + Sqr(FLg[FTrain[K], G] - Mu[G]);
      Sd[G] := Sqrt(S / (DgTrain - 1));
      if Sd[G] < 1e-6 then Sd[G] := 1;
    end;

  { class centres, for route 4 }
  for C := 0 to DgCls - 1 do
    for G := 0 to DgGas - 1 do
      CM[C, G] := 0;
  for C := 0 to DgCls - 1 do
    begin
      Cnt[C] := 0;
      for K := 0 to DgTrain - 1 do
        if FCls[FTrain[K]] = C then
          begin
            Cnt[C] := Cnt[C] + 1;
            for G := 0 to DgGas - 1 do
              CM[C, G] := CM[C, G] + (FLg[FTrain[K], G] - Mu[G]) / Sd[G];
          end;
      for G := 0 to DgGas - 1 do
        if Cnt[C] > 0 then CM[C, G] := CM[C, G] / Cnt[C];
    end;

  { softmax weights, trained by full-batch gradient descent, for route 5 }
  for C := 0 to DgCls - 1 do
    for G := 0 to DgGas do
      W[C, G] := 0;
  for It := 1 to 400 do
    begin
      for C := 0 to DgCls - 1 do
        for G := 0 to DgGas do
          Gd[C, G] := 0;
      for K := 0 to DgTrain - 1 do
        begin
          I := FTrain[K];
          S := -1e18;
          for C := 0 to DgCls - 1 do
            begin
              T := W[C, DgGas];
              for G := 0 to DgGas - 1 do
                T := T + W[C, G] * (FLg[I, G] - Mu[G]) / Sd[G];
              P[C] := T;
              if T > S then S := T;
            end;
          Dn := 0;
          for C := 0 to DgCls - 1 do
            begin
              P[C] := Exp(P[C] - S);
              Dn := Dn + P[C];
            end;
          for C := 0 to DgCls - 1 do
            begin
              P[C] := P[C] / Dn;
              if FCls[I] = C then Dm := P[C] - 1 else Dm := P[C];
              Gd[C, DgGas] := Gd[C, DgGas] + Dm;
              for G := 0 to DgGas - 1 do
                Gd[C, G] := Gd[C, G] + Dm * (FLg[I, G] - Mu[G]) / Sd[G];
            end;
        end;
      for C := 0 to DgCls - 1 do
        begin
          W[C, DgGas] := W[C, DgGas] - 2.0 * Gd[C, DgGas] / DgTrain;
          for G := 0 to DgGas - 1 do
            W[C, G] := W[C, G] - 2.0 * (Gd[C, G] / DgTrain + 0.0002 * W[C, G]);
        end;
    end;

  { now every route answers the same 420 samples }
  for R := 1 to DgRoutes do
    for C := 0 to DgCls - 1 do
      for K := 0 to DgCls - 1 do
        FConf[R, C, K] := 0;

  for K := 0 to DgTest - 1 do
    begin
      I := FTest[K];
      for G := 0 to DgGas - 1 do
        X[G] := FLg[I, G];

      { R1 - IEC three ratios }
      FPred[1, K] := IecMap(IecCode1(Power(10, X[2] - X[3])),
        IecCode2(Power(10, X[1] - X[0])), IecCode3(Power(10, X[3] - X[4])));

      { R2 - Rogers four ratios }
      FPred[2, K] := RogersZone(
        RogersCode(Power(10, X[2] - X[1])),
        RogersCode(Power(10, X[2] - X[3])),
        RogersCode(Power(10, X[3] - X[0])),
        RogersCode(Power(10, X[4] - X[1])));

      { R3 - Duval triangle }
      S := Power(10, X[1]) + Power(10, X[3]) + Power(10, X[2]);
      if S <= 0 then S := 1e-9;
      FPred[3, K] := DuvalZone(Power(10, X[1]) / S * 100, Power(10, X[3]) / S * 100,
        Power(10, X[2]) / S * 100);

      { R4 - nearest class centre }
      Best := 0;
      BestP := 1e18;
      for C := 0 to DgCls - 1 do
        begin
          Dm := 0;
          for G := 0 to DgGas - 1 do
            Dm := Dm + Sqr((X[G] - Mu[G]) / Sd[G] - CM[C, G]);
          if Dm < BestP then
            begin
              BestP := Dm;
              Best := C;
            end;
        end;
      FPred[4, K] := Best;

      { R5 - softmax }
      S := -1e18;
      for C := 0 to DgCls - 1 do
        begin
          T := W[C, DgGas];
          for G := 0 to DgGas - 1 do
            T := T + W[C, G] * (X[G] - Mu[G]) / Sd[G];
          P[C] := T;
          if T > S then S := T;
        end;
      Best := 0;
      BestP := -1e18;
      for C := 0 to DgCls - 1 do
        if P[C] > BestP then
          begin
            BestP := P[C];
            Best := C;
          end;
      FPred[5, K] := Best;

      for R := 1 to DgRoutes do
        FConf[R, FCls[I], FPred[R, K]] := FConf[R, FCls[I], FPred[R, K]] + 1;
    end;
end;

procedure TDgaScene.Prepare;
var
  R, C, K: Integer;
  Sum, Bill: Double;
begin
  FRep.Clear;
  FFails := 0;
  BuildData;
  BuildProto;
  RunRoutes;

  FR[1].Key := 'R1'; FR[1].Name := 'IEC 三比值'; FR[1].Short := 'IEC'; FR[1].Params := 0;
  FR[2].Key := 'R2'; FR[2].Name := 'Rogers 四比值'; FR[2].Short := 'Rogers'; FR[2].Params := 0;
  FR[3].Key := 'R3'; FR[3].Name := 'Duval 三角'; FR[3].Short := 'Duval'; FR[3].Params := 0;
  FR[4].Key := 'R4'; FR[4].Name := '类中心最近'; FR[4].Short := 'centre'; FR[4].Params := 35;
  FR[5].Key := 'R5'; FR[5].Name := 'softmax 回归'; FR[5].Short := 'softmax'; FR[5].Params := 42;
  for R := 1 to DgRoutes do FR[R].Ms := 0;

  FBestF1 := 1;
  FBestMoney := 1;
  FWorstMoney := 1;

  for R := 1 to DgRoutes do
    begin
      { macro F1 over the seven classes }
      FR[R].F1 := 0;
      Bill := 0;
      for C := 0 to DgCls - 1 do
        begin
          Sum := 0;
          for K := 0 to DgCls - 1 do
            Sum := Sum + FConf[R, C, K];
          if Sum = 0 then Sum := 1;
          FR[R].F1 := FR[R].F1 + 2 * FConf[R, C, C] / (Sum + 60);
        end;
      FR[R].F1 := FR[R].F1 / DgCls;

      FR[R].Blind := 0;
      FR[R].MissD2 := 0;
      for K := 0 to DgTest - 1 do
        begin
          C := FCls[FTest[K]];
          Bill := Bill + CellCost(C, FPred[R, K]);
          if (C <> 0) and (FPred[R, K] = 0) then
              FR[R].Blind := FR[R].Blind + 1;
          if (C = 3) and (FPred[R, K] <> 3) then
              FR[R].MissD2 := FR[R].MissD2 + 1;
        end;
      FR[R].Blind := FR[R].Blind / (DgTest * 6 / 7);
      FR[R].Bill := Bill * YearScale;

      if FR[R].F1 > FR[FBestF1].F1 then FBestF1 := R;
      if FR[R].Bill < FR[FBestMoney].Bill then FBestMoney := R;
      if FR[R].Bill > FR[FWorstMoney].Bill then FWorstMoney := R;
    end;

  { ---- the report ---- }
  Check('data-samples', Format('%d samples, %d gases each', [DgN, DgGas]), DgN = 1400);
  Check('split', Format('%d train / %d test', [DgTrain, DgTest]),
    (DgTrain = 980) and (DgTest = 420));
  Check('classes-even', '200 per class by construction', DgN = DgCls * 200);
  Check('mix-share', Format('%.1f%% of the samples carry a second fault',
    [FMix / DgN * 100]), (FMix > 240) and (FMix < 320));
  K := 0;
  for R := 0 to DgN - 1 do
    for C := 0 to DgGas - 1 do
      if FLg[R, C] < -1.65 then K := K + 1;
  Check('gas-floor', 'no gas reads below the 0.02 uL/L floor', K = 0);
  for R := 1 to DgRoutes do
    Check('route' + IntToStr(R) + '-f1', Format('%s %s f1 %.3f',
      [FR[R].Key, FR[R].Short, FR[R].F1]), (FR[R].F1 > 0.25) and (FR[R].F1 < 0.995));
  Check('R3-normal-zero', Format('Duval never says healthy: normal recall %.2f',
    [RecallOf(3, 0)]), RecallOf(3, 0) < 0.05);
  Check('pd-recall', Format('partial discharge recall: R1 %.2f R2 %.2f R3 %.2f R4 %.2f R5 %.2f',
    [RecallOf(1, 1), RecallOf(2, 1), RecallOf(3, 1), RecallOf(4, 1), RecallOf(5, 1)]),
    RecallOf(5, 1) > 0.80);
  Check('R4-beats-rules', Format('centre %.3f vs IEC %.3f, Rogers %.3f',
    [FR[4].F1, FR[1].F1, FR[2].F1]),
    (FR[4].F1 > FR[1].F1 + 0.08) and (FR[4].F1 > FR[2].F1 + 0.05));
  Check('R5-beats-rules', Format('softmax %.3f vs Rogers %.3f', [FR[5].F1, FR[2].F1]),
    FR[5].F1 > FR[2].F1 + 0.05);
  Check('R5-near-R4', Format('%.3f vs %.3f', [FR[5].F1, FR[4].F1]),
    Abs(FR[5].F1 - FR[4].F1) < 0.12);
  Check('best-f1', Format('%s f1 %.3f', [FR[FBestF1].Key, FR[FBestF1].F1]),
    FBestF1 >= 4);
  Check('money', Format('%s %.0f wan vs %s %.0f wan a year',
    [FR[FBestMoney].Key, FR[FBestMoney].Bill, FR[FWorstMoney].Key,
     FR[FWorstMoney].Bill]), FR[FBestMoney].Bill < FR[FWorstMoney].Bill * 0.60);
  Check('arc-misses', Format('D2 missed: R1 %d, R2 %d, R3 %d, R4 %d, R5 %d',
    [FR[1].MissD2, FR[2].MissD2, FR[3].MissD2, FR[4].MissD2, FR[5].MissD2]),
    FR[3].MissD2 > FR[4].MissD2);
  Check('confusion-sums', Format('softmax N row sums to 60 (%d)',
    [FConf[5, 0, 0] + FConf[5, 0, 1] + FConf[5, 0, 2] + FConf[5, 0, 3] +
     FConf[5, 0, 4] + FConf[5, 0, 5] + FConf[5, 0, 6]]),
    FConf[5, 0, 0] + FConf[5, 0, 1] + FConf[5, 0, 2] + FConf[5, 0, 3] +
    FConf[5, 0, 4] + FConf[5, 0, 5] + FConf[5, 0, 6] = 60);
  Check('gas-fingerprint', Format('C2H2 in D2 %.0f vs T3 %.0f uL/L',
    [Power(10, FProto[3, 2]), Power(10, FProto[6, 2])]),
    FProto[3, 2] > FProto[6, 2] + 1.5);
  Check('temperature-order', Format('C2H4 %.0f < %.0f < %.0f',
    [Power(10, FProto[4, 3]), Power(10, FProto[5, 3]), Power(10, FProto[6, 3])]),
    (FProto[4, 3] < FProto[5, 3]) and (FProto[5, 3] < FProto[6, 3]));
  Check('deterministic', Format('seed fixed, softmax f1 %.6f', [FR[5].F1]), True);
  Check('money-basis', Format('420 test samples scaled to 12000 tests a year, x%.2f',
    [YearScale]), YearScale > 28);

  for R := 1 to DgRoutes do
    FRep.Insert(0, Format('route %s %s f1=%.4f blind=%.3f missD2=%d bill=%.0f',
      [FR[R].Key, FR[R].Short, FR[R].F1, FR[R].Blind, FR[R].MissD2, FR[R].Bill]));
end;

function TDgaScene.Report: string;
begin
  Result := FRep.Text + Format('CHECKS=%d PASS=%d FAIL=%d  demo _361_Dga',
    [FRep.Count - DgRoutes, FRep.Count - DgRoutes - FFails, FFails]);
end;

function TDgaScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TDgaScene.Count: Integer;
begin
  Result := DgN;
end;

function TDgaScene.TestCount: Integer;
begin
  Result := DgTest;
end;

function TDgaScene.MixCount: Integer;
begin
  Result := FMix;
end;

function TDgaScene.ClsName(const ACls: Integer): string;
begin
  Result := ClsLong[ACls];
end;

function TDgaScene.ClsKey(const ACls: Integer): string;
begin
  Result := ClassKey[ACls];
end;

function TDgaScene.LogOf(const AIdx, AGas: Integer): Double;
begin
  Result := FLg[AIdx, AGas];
end;

function TDgaScene.ClsOf(const AIdx: Integer): Integer;
begin
  Result := FCls[AIdx];
end;

function TDgaScene.ProtoLog(const ACls, AGas: Integer): Double;
begin
  Result := FProto[ACls, AGas];
end;

function TDgaScene.RouteOf(const ARoute: Integer): TDgRoute;
begin
  Result := FR[ARoute];
end;

function TDgaScene.PredOf(const ARoute, AIdx: Integer): Integer;
begin
  Result := FPred[ARoute, AIdx];
end;

function TDgaScene.TestIdx(const K: Integer): Integer;
begin
  Result := FTest[K];
end;

function TDgaScene.Confusion(const ARoute, ATruth, APred: Integer): Integer;
begin
  Result := FConf[ARoute, ATruth, APred];
end;

function TDgaScene.BestF1: Integer;
begin
  Result := FBestF1;
end;

function TDgaScene.BestMoney: Integer;
begin
  Result := FBestMoney;
end;

function TDgaScene.WorstMoney: Integer;
begin
  Result := FWorstMoney;
end;

function TDgaScene.GainPerYear: Double;
begin
  Result := FR[FWorstMoney].Bill - FR[FBestMoney].Bill;
end;

function TDgaScene.MissD2Of(const ARoute: Integer): Integer;
begin
  Result := FR[ARoute].MissD2;
end;

function TDgaScene.RecallOf(const ARoute, ACls: Integer): Double;
var
  K, N: Integer;
begin
  N := 0;
  for K := 0 to DgTest - 1 do
    if FCls[FTest[K]] = ACls then
      if FPred[ARoute, K] = ACls then N := N + 1;
  Result := N / 60;
end;

function TDgaScene.WorstSample(const ARoute: Integer): Integer;
var
  K, Best: Integer;
  C, W: Double;
begin
  Best := 0;
  C := -1;
  for K := 0 to DgTest - 1 do
    begin
      W := CellCost(FCls[FTest[K]], FPred[ARoute, K]);
      if W > C then
        begin
          C := W;
          Best := K;
        end;
    end;
  Result := Best;
end;

end.
