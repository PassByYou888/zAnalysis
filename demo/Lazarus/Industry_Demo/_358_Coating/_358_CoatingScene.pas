unit _358_CoatingScene;

{

  358 - coating weight across the web of a lithium electrode, five routes.

  The strip is made here, so the dry thickness of every window is known by
  construction: 52.90 / 52.60 / 52.30 / 53.05 / 52.60 / 52.90 um against a
  nominal of 52 um, and the uniformity spec is plus or minus 0.8 um.  Window
  four really is out of spec by a quarter of a micrometre - that is the one the
  gauge has to find.

  One lamp is brighter in the middle than at the two edges (2.5 percent), and
  that is the whole demo: at this opacity one percent of light is worth about
  one micrometre of coating, so a reader that ignores the lamp moves by two and
  a half micrometres between the middle and the edge - three times the spec.

  Route 1  one flat-field number for the whole width, lamp ignored
  Route 2  bare foil normalisation, one coupon and a straight line
  Route 3  bare foil normalisation, Beer-Lambert inversion
  Route 4  the same, but a median over the window instead of a mean
  Route 5  the same, with an extinction coefficient from another slurry

  Nothing from V:\Common is used here.  The RTL and the LCL only.

  Porting notes, FPC 3.2.2 / Lazarus 4.8:

  * The source seeds the RTL generator with `RandSeed := 358` and calls the
    no-argument `Random`, which returns 0..1.  FPC's `Random` is a different
    generator, so `CoRandom` reproduces Delphi's 32 bit LCG here: seed :=
    seed * $08088405 + 1, then result := seed / 2^32.  Verified draw for draw
    against dcc32 on this machine (0.23401826596818864, 0.052712856791913509,
    0.12968271528370678, 0.38440910773351789, 0.019389460561797023,
    0.31084763072431088 for seed 358, and the seed is back at 1335080408 after
    six draws, which is what the Delphi probe printed).
  * Real constants are typed Double: an untyped real constant is Single in
    FPC, and one percent of light is worth one micrometre here, so a 7 digit
    constant would be visible in the readings.

}

interface

uses
  SysUtils, Math, Classes;

const
  CoW = 1200;
  CoH = 320;
  CoWin = 6;
  CoWinW = CoW div CoWin;
  CoRoutes = 5;
  { typed on purpose: see the header }
  CoK: Double = 0.010;      { per um: extinction of the coating at this wavelength }
  CoNominal: Double = 52.0; { um of dry coating }
  CoTol: Double = 0.8;      { um: uniformity spec, plus or minus }
  CoRolls: Double = 240.0;  { rolls a year on this coater }
  CoStop: Double = 1400.0;  { yuan: one stop to adjust the die lip }
  CoClaim: Double = 6000.0; { yuan: one roll shipped out of spec }
  CoTruth: array [0 .. CoWin - 1] of Double =
    (52.90, 52.60, 52.30, 53.05, 52.60, 52.90);

type
  TCoRoute = record
    Key: string;
    Name: string;
    Mae: Double;
    Bias: Double;
    Out: Double;
    False_: Double;
    Ms: Integer;
    Bill: Double;
  end;

  TCoatingScene = class
  private
    FGrey: array of Byte;
    FBare: array of Byte;
    FTrue: array [0 .. CoWin - 1] of Double;
    FMeas: array [1 .. CoRoutes, 0 .. CoWin - 1] of Double;
    FR: array [1 .. CoRoutes] of TCoRoute;
    FLog: TStringList;
    FFails: Integer;
    FChecks: Integer;
    procedure Note(const S: string);
    procedure Check(const AKey, ADetail: string; const AOk: Boolean);
    procedure Synth;
    procedure RouteFlat;
    procedure RouteLinear;
    procedure RouteBeer;
    procedure RouteMedian;
    procedure RouteForeign;
    procedure Bills;
    function WindowMean(const ABuf: array of Byte; const AWin: Integer): Double;
  public
    W: Integer;
    H: Integer;
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function GreyAt(const X, Y: Integer): Byte;
    function BareAt(const X, Y: Integer): Byte;
    function IllumAt(const X: Integer): Double;
    function TrueOf(const AWin: Integer): Double;
    function MeasOf(const ARoute, AWin: Integer): Double;
    function WindowX0(const AWin: Integer): Integer;
    function RouteOf(const ARoute: Integer): TCoRoute;
    function LevelOf(const ARoute: Integer): Integer;
    function BestRoute: Integer;
    function WorstRoute: Integer;
    function GainPerYear: Double;
    function GainPerPart: Double;
    function Report: string;
    function FailCount: Integer;
  end;

{ a value with an explicit sign, for the places the source formats with "%+";
  see the implementation for why that flag cannot be used }
function SignedF(const AValue: Double; const ADigits: Integer = 2): string;

implementation

{ ---------------------------------------------------------------- formatting }

{ The source writes five values with the "+" flag, as in Format('%+.2f', [V]).
  Neither compiler honours that flag: dcc32 (37.0) drops the whole item, so the
  source's own baseline prints "偏差  um" with the number missing, and FPC drops
  the value but keeps the tail, printing ".2f".  Both are silent data loss, not a
  porting difference - see the note in Q:\Porting_KB\17_industry_port.md.  The
  port prints the sign explicitly so the number the sentence is about is there.
  Everything else in the demo still goes through plain %.Nf, so the two sides
  only differ where the source was already broken. }
function SignedF(const AValue: Double; const ADigits: Integer): string;
begin
  Result := Format('%.' + IntToStr(ADigits) + 'f', [Abs(AValue)]);
  if AValue < 0 then
      Result := '-' + Result
  else
      Result := '+' + Result;
end;

{ ------------------------------------------------------------- housekeeping }

var
  { Delphi's generator state, reproduced; see the unit header }
  CoRandSeed: Cardinal;

function CoRandom: Double;
begin
  CoRandSeed := CoRandSeed * Cardinal($08088405) + 1;
  { dividing by a power of two is exact, multiplying by 1/2^32 is not }
  Result := CoRandSeed / 4294967296.0;
end;

constructor TCoatingScene.Create;
begin
  inherited Create;
  W := CoW;
  H := CoH;
  FLog := TStringList.Create;
  FFails := 0;
  FChecks := 0;
end;

destructor TCoatingScene.Destroy;
begin
  FLog.Free;
  inherited Destroy;
end;

procedure TCoatingScene.Note(const S: string);
begin
  FLog.Add(S);
end;

procedure TCoatingScene.Check(const AKey, ADetail: string; const AOk: Boolean);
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

function TCoatingScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d  demo _358_Coating',
    [FChecks, FChecks - FFails, FFails]) + sLineBreak + FLog.Text
    + Format('TOTAL_FAIL=%d', [FFails]) + sLineBreak;
end;

function TCoatingScene.FailCount: Integer;
begin
  Result := FFails;
end;

{ ------------------------------------------------------------------- optics }

function TCoatingScene.IllumAt(const X: Integer): Double;
var
  U: Double;
begin
  { the lamp: one at the middle, 0.975 at both edges, parabolic in between }
  U := (X - (CoW - 1) / 2) / ((CoW - 1) / 2);
  Result := 0.975 + 0.025 * (1 - U * U);
end;

procedure TCoatingScene.Synth;
var
  X, Y, Win: Integer;
  L, T, V: Double;
begin
  CoRandSeed := 358;
  SetLength(FGrey, CoW * CoH);
  SetLength(FBare, CoW * CoH);
  for Win := 0 to CoWin - 1 do
    FTrue[Win] := CoTruth[Win];

  for Win := 0 to CoWin - 1 do
    Note(Format('window %d  truth %.2f um  (%s against nominal)', [Win + 1,
      FTrue[Win], SignedF(FTrue[Win] - CoNominal)]));

  for X := 0 to CoW - 1 do
    begin
      L := IllumAt(X);
      T := FTrue[X div CoWinW];
      for Y := 0 to CoH - 1 do
        begin
          { a slight vertical drift, so the strip is not a set of flat bands }
          V := L * (1 + 0.004 * (Y - H / 2) / H);
          FBare[Y * CoW + X] := Byte(EnsureRange(Round(255 * V + CoRandom * 2.4 - 1.2), 0, 255));
          FGrey[Y * CoW + X] :=
            Byte(EnsureRange(Round(255 * V * Exp(-CoK * T) + CoRandom * 2.4 - 1.2), 0, 255));
        end;
    end;
end;

function TCoatingScene.WindowMean(const ABuf: array of Byte; const AWin: Integer): Double;
var
  X, Y, X0, Sum, N: Integer;
begin
  X0 := AWin * CoWinW;
  Sum := 0;
  N := 0;
  for Y := 110 to 210 do
    for X := X0 + 20 to X0 + CoWinW - 21 do
      begin
        Sum := Sum + ABuf[Y * CoW + X];
        Inc(N);
      end;
  if N = 0 then Exit(0);
  Result := Sum / N;
end;

{ ------------------------------------------------------------------ routes }

procedure TCoatingScene.RouteFlat;
var
  Win, X: Integer;
  G, M: Double;
begin
  { one number for the whole width: the mean lamp level, measured once }
  G := 0;
  for X := 0 to CoW - 1 do
    G := G + IllumAt(X);
  G := G / CoW;

  for Win := 0 to CoWin - 1 do
    begin
      M := WindowMean(FGrey, Win);
      if M < 1 then FMeas[1, Win] := 0
      else FMeas[1, Win] := -Ln(M / (255 * G)) / CoK;
    end;
end;

procedure TCoatingScene.RouteLinear;
var
  Win, X, Y: Integer;
  R, A: Double;
begin
  { bare foil normalisation, then one coupon and a straight line to 52 um }
  A := CoNominal / (1 - Exp(-CoK * CoNominal));
  for Win := 0 to CoWin - 1 do
    begin
      R := 0;
      for Y := 110 to 210 do
        for X := Win * CoWinW + 20 to (Win + 1) * CoWinW - 21 do
          R := R + FGrey[Y * CoW + X] / Max(1, FBare[Y * CoW + X]);
      R := R / (101 * (CoWinW - 40));
      FMeas[2, Win] := A * (1 - R);
    end;
end;

procedure TCoatingScene.RouteBeer;
var
  Win, X, Y: Integer;
  R: Double;
begin
  for Win := 0 to CoWin - 1 do
    begin
      R := 0;
      for Y := 110 to 210 do
        for X := Win * CoWinW + 20 to (Win + 1) * CoWinW - 21 do
          R := R + FGrey[Y * CoW + X] / Max(1, FBare[Y * CoW + X]);
      R := R / (101 * (CoWinW - 40));
      if R > 0.001 then FMeas[3, Win] := -Ln(R) / CoK
      else FMeas[3, Win] := 0;
    end;
end;

procedure TCoatingScene.RouteMedian;
var
  Win, X, Y, I, J, N: Integer;
  Col: array of Double;
  Tmp: Double;
begin
  { The source allocates 101 doubles here and then fills 160 columns per window
    (X runs from Win*200+20 to (Win+1)*200-21, i.e. 160 samples).  That is a heap
    overrun of 59 doubles - 472 bytes - written past the end of the block.  Delphi
    does not range-check dynamic arrays so the demo survived it by luck, selling
    the extra slots out of the heap block's slack; FPC corrupts the heap and the
    window then hangs in its own message loop.  Sized for what the loop writes.
    The median is unchanged: the same 160 values, the same sort, the same
    Col[N div 2]. }
  SetLength(Col, CoWinW);
  for Win := 0 to CoWin - 1 do
    begin
      N := 0;
      for X := Win * CoWinW + 20 to (Win + 1) * CoWinW - 21 do
        begin
          Col[N] := 0;
          for Y := 110 to 210 do
            Col[N] := Col[N] + FGrey[Y * CoW + X] / Max(1, FBare[Y * CoW + X]);
          Col[N] := Col[N] / 101;
          Inc(N);
        end;
      { insertion sort: 160 columns, and the order of equals does not matter }
      for I := 1 to N - 1 do
        begin
          Tmp := Col[I];
          J := I - 1;
          while (J >= 0) and (Col[J] > Tmp) do
            begin
              Col[J + 1] := Col[J];
              Dec(J);
            end;
          Col[J + 1] := Tmp;
        end;
      if N > 0 then
        begin
          if Odd(N) then Tmp := Col[N div 2]
          else Tmp := (Col[N div 2 - 1] + Col[N div 2]) / 2;
          FMeas[4, Win] := -Ln(Max(0.001, Tmp)) / CoK;
        end;
    end;
  Col := nil;
end;

procedure TCoatingScene.RouteForeign;
var
  Win, X, Y: Integer;
  R: Double;
begin
  { the coefficient was measured on another slurry, eight percent low }
  for Win := 0 to CoWin - 1 do
    begin
      R := 0;
      for Y := 110 to 210 do
        for X := Win * CoWinW + 20 to (Win + 1) * CoWinW - 21 do
          R := R + FGrey[Y * CoW + X] / Max(1, FBare[Y * CoW + X]);
      R := R / (101 * (CoWinW - 40));
      if R > 0.001 then FMeas[5, Win] := -Ln(R) / (CoK * 0.92)
      else FMeas[5, Win] := 0;
    end;
end;

procedure TCoatingScene.Bills;
var
  I, K, FA, Miss: Integer;
  Err, B, OutN: Double;
begin
  FR[1].Key := 'R1'; FR[1].Name := '整幅一个平场';
  FR[2].Key := 'R2'; FR[2].Name := '单点直线标定';
  FR[3].Key := 'R3'; FR[3].Name := '裸箔 + Beer';
  FR[4].Key := 'R4'; FR[4].Name := '裸箔 + 中位';
  FR[5].Key := 'R5'; FR[5].Name := '借来的吸收系数';

  for I := 1 to CoRoutes do
    begin
      Err := 0; B := 0; OutN := 0; FA := 0; Miss := 0;
      for K := 0 to CoWin - 1 do
        begin
          Err := Err + Abs(FMeas[I, K] - FTrue[K]);
          B := B + (FMeas[I, K] - FTrue[K]);
          if Abs(FMeas[I, K] - CoNominal) > CoTol then
            begin
              OutN := OutN + 1;
              if Abs(FTrue[K] - CoNominal) <= CoTol then Inc(FA);
            end
          else if Abs(FTrue[K] - CoNominal) > CoTol then Inc(Miss);
        end;
      FR[I].Mae := Err / CoWin;
      FR[I].Bias := B / CoWin;
      FR[I].Out := OutN / CoWin;
      FR[I].False_ := FA / CoWin;
      { every flagged window costs a stop, a missed one costs a roll }
      FR[I].Bill := CoRolls * (OutN * CoStop + Miss * CoClaim);
    end;
end;

{ ------------------------------------------------------------------- access }

function TCoatingScene.GreyAt(const X, Y: Integer): Byte;
begin
  if (X < 0) or (Y < 0) or (X >= W) or (Y >= H) then Exit(255);
  Result := FGrey[Y * W + X];
end;

function TCoatingScene.BareAt(const X, Y: Integer): Byte;
begin
  if (X < 0) or (Y < 0) or (X >= W) or (Y >= H) then Exit(255);
  Result := FBare[Y * W + X];
end;

function TCoatingScene.TrueOf(const AWin: Integer): Double;
begin
  if (AWin < 0) or (AWin >= CoWin) then Exit(0);
  Result := FTrue[AWin];
end;

function TCoatingScene.MeasOf(const ARoute, AWin: Integer): Double;
begin
  if (ARoute < 1) or (ARoute > CoRoutes) or (AWin < 0) or (AWin >= CoWin) then Exit(0);
  Result := FMeas[ARoute, AWin];
end;

function TCoatingScene.WindowX0(const AWin: Integer): Integer;
begin
  Result := AWin * CoWinW;
end;

function TCoatingScene.RouteOf(const ARoute: Integer): TCoRoute;
begin
  if (ARoute < 1) or (ARoute > CoRoutes) then Exit(FR[1]);
  Result := FR[ARoute];
end;

function TCoatingScene.LevelOf(const ARoute: Integer): Integer;
begin
  if ARoute = 1 then Result := 255
  else Result := 0;
end;

function TCoatingScene.BestRoute: Integer;
var
  I, K: Integer;
begin
  K := 1;
  for I := 2 to CoRoutes do
    if FR[I].Bill < FR[K].Bill then K := I;
  Result := K;
end;

function TCoatingScene.WorstRoute: Integer;
var
  I, K: Integer;
begin
  K := 1;
  for I := 2 to CoRoutes do
    if FR[I].Bill > FR[K].Bill then K := I;
  Result := K;
end;

function TCoatingScene.GainPerYear: Double;
begin
  Result := FR[WorstRoute].Bill - FR[BestRoute].Bill;
end;

function TCoatingScene.GainPerPart: Double;
begin
  Result := GainPerYear / CoRolls;
end;

{ ---------------------------------------------------------------- the checks }

procedure TCoatingScene.Prepare;
var
  I, K, Bad: Integer;
  Edge, Mid, W1: Double;
begin
  Synth;
  Check('strip', Format('%dx%d', [W, H]), (W = 1200) and (H = 320));
  Check('windows', Format('%d x %d px', [CoWin, CoWinW]), (CoWin = 6) and (CoWinW = 200));
  Edge := IllumAt(0);
  Mid := IllumAt(CoW div 2);
  Check('lamp', Format('%.3f edge / %.3f middle', [Edge, Mid]),
    (Mid > Edge) and (Abs(Mid - 1.0) < 0.001));
  Check('one-percent', Format('%.2f um per percent of light', [Ln(1.01) / CoK]),
    (Ln(1.01) / CoK > 0.9) and (Ln(1.01) / CoK < 1.1));
  W1 := TrueOf(3) - CoNominal;
  Check('true-out', Format('window 4 is %s um, spec %.1f', [SignedF(W1), CoTol]),
    W1 > CoTol);

  RouteFlat;
  RouteLinear;
  RouteBeer;
  RouteMedian;
  RouteForeign;
  Bills;

  Bad := 0;
  for I := 1 to CoRoutes do
    for K := 0 to CoWin - 1 do
      if (FMeas[I, K] < 40) or (FMeas[I, K] > 70) then Inc(Bad);
  Check('plausible', Format('%d readings outside 40..70 um', [Bad]), Bad = 0);

  Check('R3-near', Format('%.3f um MAE', [FR[3].Mae]), FR[3].Mae < 0.10);
  Check('R4-ties', Format('R3 %.3f / R4 %.3f', [FR[3].Mae, FR[4].Mae]),
    Abs(FR[4].Mae - FR[3].Mae) < 0.05);
  Check('R1-edges', Format('W1 %.2f vs %.2f', [FMeas[1, 0], FTrue[0]]),
    FMeas[1, 0] - FTrue[0] > 0.8);
  Check('R1-hides', Format('W4 %.2f vs %.2f', [FMeas[1, 3], FTrue[3]]),
    (FTrue[3] - CoNominal > CoTol) and (Abs(FMeas[1, 3] - CoNominal) <= CoTol));
  Check('R2-mid', Format('%.3f um MAE', [FR[2].Mae]), (FR[2].Mae > 0.04) and (FR[2].Mae < 1.2));
  Check('R5-bias', Format('%s um bias', [SignedF(FR[5].Bias)]), FR[5].Bias > 2.0);
  Check('best', Format('%s %.3f um', [FR[BestRoute].Key, FR[BestRoute].Mae]),
    FR[BestRoute].Mae < 0.20);
  Check('money', Format('best %.0f wan, worst %.0f wan',
    [FR[BestRoute].Bill / 10000, FR[WorstRoute].Bill / 10000]),
    FR[BestRoute].Bill < FR[WorstRoute].Bill);
  Check('gain', Format('%.0f wan a year', [GainPerYear / 10000]), GainPerYear > 500000);
  Note(Format('CHECKS=%d PASS=%d FAIL=%d  demo _358_Coating',
    [FLog.Count - 3, FLog.Count - 3 - FFails, FFails]));
end;

end.
