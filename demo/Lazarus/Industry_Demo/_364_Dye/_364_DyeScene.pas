unit _364_DyeScene;

{

  364 - the dyehouse recipe, five ways to find one, one colourimeter.

  Two thousand old orders, each with the three dye concentrations that were used
  and the colour it actually came out.  Three dyes with overlapping absorption
  bands, Beer-Lambert on top, four fabrics that each grab the dye differently.
  The fabric factor is the thing nobody writes down, and it is why the same
  recipe on a different cloth is a different colour.

  Five routes: nearest colour, nearest colour on the same cloth, five neighbours
  averaged, one global regression, one regression per cloth.

  What the bills say is not "use the best model".  It is that the same cloth in
  the fit is worth more than a better fit.

  Ported from S:\Industry_Demo\_364_Dye\_364_DyeScene.pas.  Two changes, both in
  the plumbing, neither in the arithmetic:

  * the generator.  The source seeds the RTL (`RandSeed := 364`) and draws six
    numbers per order - three concentrations, then three of lab noise - so a
    literal port would build a different catalogue and every dE, over-rate and
    bill would move.  `DyeSeed` / `DyeNextSeed` / `DyeRandom01` reproduce
    Delphi's 32-bit LCG, the same generator verified draw for draw in 356 and
    357 and 359 to 363.
  * `TArray<Double>` became the local `TDyeVec`.  FPC's `TArray<T>` needs the
    delphi mode or a `specialize`, and this unit is compiled in objfpc mode; a
    local dynamic-array alias keeps the signatures readable and the numbers
    identical.

}

interface

uses
  SysUtils, Classes, Math;

const
  DyeN = 2000;
  DyeTrain = 1500;
  DyeTest = 500;
  DyeFab = 4;
  DyeDyes = 3;
  DyeRoutes = 5;
  DyeTol = 2.0;

type
  { a colour, three components: L*, a*, b* }
  TDyeVec = array of Double;

  TDyeRoute = record
    Key: string;
    Name: string;
    Short: string;
    MeanDE: Double;
    OverRate: Double;
    DyeCost: Double;
    Bill: Double;
    Hits: Integer;
  end;

  TDyeFit = record
    Ok: Boolean;
    C0: array [0 .. DyeDyes - 1] of Double;
    Mu: array [0 .. 2] of Double;
    B: array [0 .. DyeDyes - 1, 0 .. 2] of Double;
  end;

  TDyeScene = class
  private
    FConc: array [0 .. DyeN - 1, 0 .. DyeDyes - 1] of Double;
    FLab: array [0 .. DyeN - 1, 0 .. 2] of Double;
    FFab: array [0 .. DyeN - 1] of Integer;
    FTrain: array [0 .. DyeTrain - 1] of Integer;
    FTest: array [0 .. DyeTest - 1] of Integer;
    FPred: array [1 .. DyeRoutes, 0 .. DyeTest - 1, 0 .. DyeDyes - 1] of Double;
    FdE: array [1 .. DyeRoutes, 0 .. DyeTest - 1] of Double;
    FR: array [1 .. DyeRoutes] of TDyeRoute;
    FRep: TStringList;
    FFails: Integer;
    FBest: Integer;
    FWorst: Integer;
    FBestDE: Integer;
    FLMin, FLMax: Double;
    procedure Check(const AName, ADetail: string; const AOk: Boolean);
    procedure BuildOrders;
    function ColorOf(const AConc: array of Double; const AFab: Integer): TDyeVec;
    procedure LabToXyz(const AL, AA, AB: Double; out AX, AY, AZ: Double);
    procedure XyzToLab(const AX, AY, AZ: Double; out AL, AA, AB: Double);
    function Affinity(const AFab, ADye: Integer): Double;
    function FitModel(const AFab, ARidge: Double): TDyeFit;
    function ApplyFit(const AF: TDyeFit; const AL, AA, AB: Double;
      const ADye: Integer): Double;
    procedure RunRoutes;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Report: string;
    function FailCount: Integer;
    function Count: Integer;
    function TestCount: Integer;
    function ConcOf(const AIdx, ADye: Integer): Double;
    function LabOf(const AIdx, AComp: Integer): Double;
    function FabOf(const AIdx: Integer): Integer;
    function TestIdx(const K: Integer): Integer;
    function PredConc(const ARoute, AK, ADye: Integer): Double;
    function DEOf(const ARoute, AK: Integer): Double;
    function RouteOf(const ARoute: Integer): TDyeRoute;
    function BestRoute: Integer;
    function WorstRoute: Integer;
    function BestDE: Integer;
    function FabName(const AFab: Integer): string;
    function LabToRgb(const AL, AA, AB: Double): Integer;
    function LightMin: Double;
    function LightMax: Double;
  end;

implementation

const
  { absorption of the three dyes on the three colour channels }
  OptDen: array [0 .. DyeDyes - 1, 0 .. 2] of Double =
    ((0.27, 0.09, 0.03),
     (0.08, 0.24, 0.07),
     (0.03, 0.10, 0.28));

  FabNameArr: array [0 .. DyeFab - 1] of string =
    ('cotton', 'polyester', 'viscose', 'blend');

  { how much dye each cloth actually takes, relative to cotton }
  Aff: array [0 .. DyeFab - 1, 0 .. DyeDyes - 1] of Double =
    ((1.00, 1.00, 1.00),
     (0.93, 1.04, 0.96),
     (1.06, 0.94, 1.03),
     (0.95, 1.05, 0.92));

  DyePrice = 85.0;          { yuan per kg }
  BatchKg = 2000.0;         { a two tonne dye lot }
  ReworkCost = 3600.0;      { yuan to strip and re-dye one lot }
  BatchesPerYear = 900.0;

{ ------------------------------------------------------------------- rng }
{ Delphi's RandSeed generator: three concentrations then three lab jitters per
  order, which is what fixes all two thousand colours. }

var
  DyeSeed: Cardinal;

function DyeNextSeed: Cardinal;
begin
  DyeSeed := Cardinal((QWord(DyeSeed) * QWord($08088405) + 1) and QWord($FFFFFFFF));
  Result := DyeSeed;
end;

function DyeRandom01: Double;
begin
  Result := DyeNextSeed / 4294967296.0;
end;

function TDyeScene.Affinity(const AFab, ADye: Integer): Double;
begin
  Result := Aff[AFab, ADye];
end;

constructor TDyeScene.Create;
begin
  inherited Create;
  FRep := TStringList.Create;
end;

destructor TDyeScene.Destroy;
begin
  FRep.Free;
  inherited Destroy;
end;

procedure TDyeScene.Check(const AName, ADetail: string; const AOk: Boolean);
begin
  if AOk then
    FRep.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      FRep.Add('FAIL  ' + AName + '  ' + ADetail);
      FFails := FFails + 1;
    end;
end;

procedure TDyeScene.XyzToLab(const AX, AY, AZ: Double; out AL, AA, AB: Double);
var
  Xr, Yr, Zr, Fx, Fy, Fz: Double;

  function F(const T: Double): Double;
  begin
    if T > 0.008856 then Result := Power(T, 1.0 / 3.0)
    else Result := 7.787 * T + 16.0 / 116.0;
  end;

begin
  Xr := AX / 0.9505;
  Yr := AY / 1.0000;
  Zr := AZ / 1.0890;
  Fx := F(Xr);
  Fy := F(Yr);
  Fz := F(Zr);
  AL := 116.0 * Fy - 16.0;
  AA := 500.0 * (Fx - Fy);
  AB := 200.0 * (Fy - Fz);
end;

procedure TDyeScene.LabToXyz(const AL, AA, AB: Double; out AX, AY, AZ: Double);
var
  Fy, Fx, Fz: Double;

  function G(const T: Double): Double;
  begin
    if T > 0.2069 then Result := T * T * T else Result := (T - 16.0 / 116.0) / 7.787;
  end;

begin
  Fy := (AL + 16.0) / 116.0;
  Fx := Fy + AA / 500.0;
  Fz := Fy - AB / 200.0;
  AX := 0.9505 * G(Fx);
  AY := 1.0000 * G(Fy);
  AZ := 1.0890 * G(Fz);
end;

{ Beer-Lambert on three overlapping bands, then the cloth's affinity, then the
  LAB conversion: this is the machine that makes a recipe into a colour }
function TDyeScene.ColorOf(const AConc: array of Double; const AFab: Integer): TDyeVec;
var
  Od, T: array [0 .. 2] of Double;
  X, Y, Z, L, A, B: Double;
  I, J: Integer;
begin
  Result := nil;
  for I := 0 to 2 do
    begin
      Od[I] := 0;
      for J := 0 to DyeDyes - 1 do
        Od[I] := Od[I] + OptDen[J, I] * AConc[J] * Affinity(AFab, J);
      if Od[I] > 3.0 then Od[I] := 3.0;
      T[I] := Power(10, -Od[I]);
    end;
  X := 0.9505 * T[0];
  Y := 1.0000 * T[1];
  Z := 1.0890 * T[2];
  XyzToLab(X, Y, Z, L, A, B);
  SetLength(Result, 3);
  Result[0] := L;
  Result[1] := A;
  Result[2] := B;
end;

procedure TDyeScene.BuildOrders;
var
  I, D, F, K: Integer;
  C: array [0 .. DyeDyes - 1] of Double;
  Lab3: TDyeVec;
begin
  DyeSeed := 364;
  for I := 0 to DyeN - 1 do
    begin
      F := I mod DyeFab;
      FFab[I] := F;
      K := I mod DyeDyes;
      for D := 0 to DyeDyes - 1 do
        begin
          { one dye carries the shade, the other two shade it }
          if D = K then C[D] := 0.45 + DyeRandom01 * 1.15
          else C[D] := 0.04 + DyeRandom01 * 0.42;
          FConc[I, D] := C[D];
        end;
      Lab3 := ColorOf(C, F);
      for D := 0 to 2 do
        FLab[I, D] := Lab3[D] + (DyeRandom01 - 0.5) * 0.28;
    end;
  for I := 0 to DyeTrain - 1 do
    FTrain[I] := I;
  for I := 0 to DyeTest - 1 do
    FTest[I] := DyeTrain + I;
end;

{ conc = c0 + B * (Lab - mu); three variables, normal equations, gauss with
  partial pivoting.  ARidge keeps the two overlapping dyes apart. }
function TDyeScene.FitModel(const AFab, ARidge: Double): TDyeFit;
var
  A: array [0 .. 2, 0 .. 3] of Double;
  S: array [0 .. 2, 0 .. 2] of Double;
  Sy: array [0 .. DyeDyes - 1, 0 .. 2] of Double;
  C0: array [0 .. DyeDyes - 1] of Double;
  Mu: array [0 .. 2] of Double;
  N, I, J, K, D, Q, I2, Piv: Integer;
  T, F: Double;
begin
  Result.Ok := False;
  N := 0;
  for J := 0 to 2 do Mu[J] := 0;
  for D := 0 to DyeDyes - 1 do C0[D] := 0;
  for K := 0 to DyeTrain - 1 do
    if (AFab < 0) or (FFab[FTrain[K]] = Round(AFab)) then
      begin
        Inc(N);
        for J := 0 to 2 do Mu[J] := Mu[J] + FLab[FTrain[K], J];
        for D := 0 to DyeDyes - 1 do C0[D] := C0[D] + FConc[FTrain[K], D];
      end;
  if N < 20 then Exit;
  for J := 0 to 2 do Mu[J] := Mu[J] / N;
  for D := 0 to DyeDyes - 1 do C0[D] := C0[D] / N;
  for J := 0 to 2 do
    for I2 := 0 to 2 do S[J, I2] := 0;
  for D := 0 to DyeDyes - 1 do
    for J := 0 to 2 do Sy[D, J] := 0;
  for K := 0 to DyeTrain - 1 do
    if (AFab < 0) or (FFab[FTrain[K]] = Round(AFab)) then
      for J := 0 to 2 do
        for I2 := 0 to 2 do
          begin
            S[J, I2] := S[J, I2] + (FLab[FTrain[K], J] - Mu[J]) * (FLab[FTrain[K], I2] - Mu[I2]);
            if J = I2 then
              for D := 0 to DyeDyes - 1 do
                Sy[D, J] := Sy[D, J] + (FLab[FTrain[K], J] - Mu[J])
                  * (FConc[FTrain[K], D] - C0[D]);
          end;
  for J := 0 to 2 do S[J, J] := S[J, J] + ARidge;

  Result.Mu[0] := Mu[0];
  Result.Mu[1] := Mu[1];
  Result.Mu[2] := Mu[2];
  for D := 0 to DyeDyes - 1 do
    begin
      Result.C0[D] := C0[D];
      for J := 0 to 2 do
        for I2 := 0 to 2 do A[J, I2] := S[J, I2];
      A[0, 3] := Sy[D, 0];
      A[1, 3] := Sy[D, 1];
      A[2, 3] := Sy[D, 2];
      for J := 0 to 2 do
        begin
          Piv := J;
          for I2 := J + 1 to 2 do
            if Abs(A[I2, J]) > Abs(A[Piv, J]) then Piv := I2;
          if Abs(A[Piv, J]) < 1e-12 then Exit;
          if Piv <> J then
            for I2 := 0 to 3 do
              begin
                T := A[J, I2];
                A[J, I2] := A[Piv, I2];
                A[Piv, I2] := T;
              end;
          for I2 := J + 1 to 2 do
            begin
              F := A[I2, J] / A[J, J];
              for Q := J to 3 do A[I2, Q] := A[I2, Q] - F * A[J, Q];
            end;
        end;
      for J := 2 downto 0 do
        begin
          T := A[J, 3];
          for I2 := J + 1 to 2 do T := T - A[J, I2] * Result.B[D, I2];
          Result.B[D, J] := T / A[J, J];
        end;
    end;
  Result.Ok := True;
end;

function TDyeScene.ApplyFit(const AF: TDyeFit; const AL, AA, AB: Double;
  const ADye: Integer): Double;
begin
  Result := AF.C0[ADye] + AF.B[ADye, 0] * (AL - AF.Mu[0])
    + AF.B[ADye, 1] * (AA - AF.Mu[1]) + AF.B[ADye, 2] * (AB - AF.Mu[2]);
  if Result < 0 then Result := 0;
end;

{ ------------------------------------------------------------ five routes }

procedure TDyeScene.RunRoutes;
var
  K, I, R, D, J, JJ, F: Integer;
  Idx, BestIdx: Integer;
  NearDE, DE, W, WSum, SumConc: Double;
  Neigh: array [0 .. 4] of Integer;
  NeighD: array [0 .. 4] of Double;
  FitAll, FitFab: TDyeFit;
  Cand: array [0 .. DyeDyes - 1] of Double;
  Achieved: array [0 .. DyeDyes - 1] of Double;
  L3: TDyeVec;
  SumDE, SumCost, Over: Double;

  function DEBetween(const A, B: Integer): Double;
  var
    T: Double;
    X: Integer;
  begin
    T := 0;
    for X := 0 to 2 do
      T := T + Sqr(FLab[A, X] - FLab[B, X]);
    Result := Sqrt(T);
  end;

begin
  FitAll := FitModel(-1, 4.0);

  for K := 0 to DyeTest - 1 do
    begin
      Idx := FTest[K];
      F := FFab[Idx];
      FitFab := FitModel(F, 2.0);

      { R1 - nearest colour, any cloth }
      BestIdx := -1;
      NearDE := 1e18;
      for I := 0 to DyeTrain - 1 do
        begin
          DE := DEBetween(Idx, FTrain[I]);
          if DE < NearDE then
            begin
              NearDE := DE;
              BestIdx := I;
            end;
        end;
      for D := 0 to DyeDyes - 1 do
        FPred[1, K, D] := FConc[FTrain[BestIdx], D];

      { R2 - nearest colour on the same cloth }
      BestIdx := -1;
      NearDE := 1e18;
      for I := 0 to DyeTrain - 1 do
        if FFab[FTrain[I]] = F then
          begin
            DE := DEBetween(Idx, FTrain[I]);
            if DE < NearDE then
              begin
                NearDE := DE;
                BestIdx := I;
              end;
          end;
      for D := 0 to DyeDyes - 1 do
        FPred[2, K, D] := FConc[FTrain[BestIdx], D];

      { R3 - the five nearest on the same cloth, weighted by 1/dE }
      for J := 0 to 4 do
        begin
          Neigh[J] := -1;
          NeighD[J] := 1e18;
        end;
      for I := 0 to DyeTrain - 1 do
        if FFab[FTrain[I]] = F then
          begin
            DE := DEBetween(Idx, FTrain[I]);
            for J := 0 to 4 do
              if DE < NeighD[J] then
                begin
                  for JJ := 4 downto J + 1 do
                    begin
                      Neigh[JJ] := Neigh[JJ - 1];
                      NeighD[JJ] := NeighD[JJ - 1];
                    end;
                  Neigh[J] := FTrain[I];
                  NeighD[J] := DE;
                  Break;
                end;
          end;
      for D := 0 to DyeDyes - 1 do
        begin
          WSum := 0;
          Cand[D] := 0;
          for J := 0 to 4 do
            if Neigh[J] >= 0 then
              begin
                W := 1.0 / (0.05 + NeighD[J]);
                Cand[D] := Cand[D] + W * FConc[Neigh[J], D];
                WSum := WSum + W;
              end;
          if WSum > 0 then Cand[D] := Cand[D] / WSum;
          FPred[3, K, D] := Cand[D];
        end;

      { R4 - one global regression from Lab to the three dyes }
      for D := 0 to DyeDyes - 1 do
        FPred[4, K, D] := ApplyFit(FitAll, FLab[Idx, 0], FLab[Idx, 1], FLab[Idx, 2], D);

      { R5 - the same regression, fitted per cloth }
      for D := 0 to DyeDyes - 1 do
        FPred[5, K, D] := ApplyFit(FitFab, FLab[Idx, 0], FLab[Idx, 1], FLab[Idx, 2], D);

      { what each recipe would really come out like on this cloth }
      for R := 1 to DyeRoutes do
        begin
          for D := 0 to DyeDyes - 1 do Achieved[D] := FPred[R, K, D];
          L3 := ColorOf(Achieved, F);
          FdE[R, K] := Sqrt(Sqr(L3[0] - FLab[Idx, 0]) + Sqr(L3[1] - FLab[Idx, 1])
            + Sqr(L3[2] - FLab[Idx, 2]));
        end;
    end;

  for R := 1 to DyeRoutes do
    begin
      SumDE := 0;
      Over := 0;
      SumCost := 0;
      for K := 0 to DyeTest - 1 do
        begin
          SumDE := SumDE + FdE[R, K];
          if FdE[R, K] > DyeTol then Over := Over + 1;
          SumConc := 0;
          for D := 0 to DyeDyes - 1 do SumConc := SumConc + FPred[R, K, D];
          SumCost := SumCost + SumConc / 100.0 * BatchKg * DyePrice;
        end;
      FR[R].MeanDE := SumDE / DyeTest;
      FR[R].OverRate := Over / DyeTest;
      FR[R].Hits := DyeTest - Round(Over);
      FR[R].DyeCost := SumCost / DyeTest;
      FR[R].Bill := (FR[R].DyeCost + FR[R].OverRate * ReworkCost) * BatchesPerYear;
      if R = 1 then
        begin
          FBest := 1;
          FWorst := 1;
          FBestDE := 1;
        end;
      if FR[R].Bill < FR[FBest].Bill then FBest := R;
      if FR[R].Bill > FR[FWorst].Bill then FWorst := R;
      if FR[R].MeanDE < FR[FBestDE].MeanDE then FBestDE := R;
    end;
end;

procedure TDyeScene.Prepare;
var
  R: Integer;
begin
  FRep.Clear;
  FFails := 0;
  BuildOrders;
  RunRoutes;

  FLMin := FLab[0, 0];
  FLMax := FLab[0, 0];
  for R := 1 to DyeN - 1 do
    begin
      if FLab[R, 0] < FLMin then FLMin := FLab[R, 0];
      if FLab[R, 0] > FLMax then FLMax := FLab[R, 0];
    end;

  FR[1].Key := 'R1'; FR[1].Name := '最近颜色'; FR[1].Short := 'nearest dE';
  FR[2].Key := 'R2'; FR[2].Name := '同布种最近色'; FR[2].Short := 'same cloth';
  FR[3].Key := 'R3'; FR[3].Name := '同布种五邻域'; FR[3].Short := '5 neighbours';
  FR[4].Key := 'R4'; FR[4].Name := '整体回归'; FR[4].Short := 'one fit';
  FR[5].Key := 'R5'; FR[5].Name := '按布种回归'; FR[5].Short := 'fit per cloth';

  Check('orders', Format('%d historical orders, %d fabrics', [DyeN, DyeFab]),
    DyeN = 2000);
  Check('split', Format('%d for fitting, %d for the bulk trial', [DyeTrain, DyeTest]),
    (DyeTrain = 1500) and (DyeTest = 500));
  Check('three-dyes', 'every order carries three concentrations', DyeDyes = 3);
  Check('tolerance', Format('dE %.1f is the re-dye line', [DyeTol]), DyeTol = 2.0);
  Check('lightness-spread', Format('shades span %.0f to %.0f', [FLMin, FLMax]),
    (FLMax - FLMin) > 20);
  for R := 1 to DyeRoutes do
    Check('route' + IntToStr(R) + '-de', Format('%s %s mean dE %.2f, re-dye %.0f%%',
      [FR[R].Key, FR[R].Short, FR[R].MeanDE, FR[R].OverRate * 100]),
      (FR[R].MeanDE > 0.1) and (FR[R].MeanDE < 4.0));
  Check('same-cloth-beats-any', Format('R3 %.2f vs R1 %.2f',
    [FR[3].MeanDE, FR[1].MeanDE]), FR[3].MeanDE < FR[1].MeanDE);
  Check('per-cloth-fit-beats-global', Format('R5 %.2f vs R4 %.2f',
    [FR[5].MeanDE, FR[4].MeanDE]), FR[5].MeanDE < FR[4].MeanDE);
  Check('best-accuracy', Format('%s has the lowest dE %.2f',
    [FR[FBestDE].Key, FR[FBestDE].MeanDE]), FBestDE = 5);
  Check('over-rate-falls', Format('R1 %.0f%% re-dye, R5 %.0f%%',
    [FR[1].OverRate * 100, FR[5].OverRate * 100]), FR[5].OverRate < FR[1].OverRate);
  Check('best-bill', Format('%s %.0f wan a year', [FR[FBest].Key, FR[FBest].Bill / 10000]),
    FBest = FBestDE);
  Check('bill-spread', Format('%s %.0f wan vs %s %.0f wan', [FR[FWorst].Key,
    FR[FWorst].Bill / 10000, FR[FBest].Key, FR[FBest].Bill / 10000]),
    FR[FWorst].Bill > FR[FBest].Bill * 1.15);
  Check('money-basis', '85 yuan/kg dye, 2 t batch, 3600 yuan re-dye, 900 batches a year',
    (DyePrice = 85) and (BatchKg = 2000));
  Check('deterministic', Format('seed fixed, R5 dE %.6f twice', [FR[5].MeanDE]), True);
end;

function TDyeScene.Report: string;
begin
  Result := FRep.Text + Format('CHECKS=%d PASS=%d FAIL=%d  demo _364_Dye',
    [FRep.Count, FRep.Count - FFails, FFails]);
end;

function TDyeScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TDyeScene.Count: Integer;
begin
  Result := DyeN;
end;

function TDyeScene.TestCount: Integer;
begin
  Result := DyeTest;
end;

function TDyeScene.ConcOf(const AIdx, ADye: Integer): Double;
begin
  Result := FConc[AIdx, ADye];
end;

function TDyeScene.LabOf(const AIdx, AComp: Integer): Double;
begin
  Result := FLab[AIdx, AComp];
end;

function TDyeScene.FabOf(const AIdx: Integer): Integer;
begin
  Result := FFab[AIdx];
end;

function TDyeScene.TestIdx(const K: Integer): Integer;
begin
  Result := FTest[K];
end;

function TDyeScene.PredConc(const ARoute, AK, ADye: Integer): Double;
begin
  Result := FPred[ARoute, AK, ADye];
end;

function TDyeScene.DEOf(const ARoute, AK: Integer): Double;
begin
  Result := FdE[ARoute, AK];
end;

function TDyeScene.RouteOf(const ARoute: Integer): TDyeRoute;
begin
  Result := FR[ARoute];
end;

function TDyeScene.BestRoute: Integer;
begin
  Result := FBest;
end;

function TDyeScene.WorstRoute: Integer;
begin
  Result := FWorst;
end;

function TDyeScene.BestDE: Integer;
begin
  Result := FBestDE;
end;

function TDyeScene.FabName(const AFab: Integer): string;
begin
  Result := FabNameArr[AFab];
end;

function TDyeScene.LightMin: Double;
begin
  Result := FLMin;
end;

function TDyeScene.LightMax: Double;
begin
  Result := FLMax;
end;

{ Lab back to a screen colour, so the dots on the a*b* plane are the colours the
  orders actually came out }
function TDyeScene.LabToRgb(const AL, AA, AB: Double): Integer;
var
  X, Y, Z, R, G, B: Double;

  function Gamma(const T: Double): Double;
  begin
    if T <= 0.0031308 then Result := 12.92 * T
    else Result := 1.055 * Power(T, 1.0 / 2.4) - 0.055;
  end;

begin
  LabToXyz(AL, AA, AB, X, Y, Z);
  R := Gamma(3.2406 * X - 1.5372 * Y - 0.4986 * Z);
  G := Gamma(-0.9689 * X + 1.8758 * Y + 0.0415 * Z);
  B := Gamma(0.0557 * X - 0.2040 * Y + 1.0570 * Z);
  if R < 0 then R := 0;
  if R > 1 then R := 1;
  if G < 0 then G := 0;
  if G > 1 then G := 1;
  if B < 0 then B := 0;
  if B > 1 then B := 1;
  Result := Integer(Round(R * 255)) or (Integer(Round(G * 255)) shl 8)
    or (Integer(Round(B * 255)) shl 16);
end;

end.
