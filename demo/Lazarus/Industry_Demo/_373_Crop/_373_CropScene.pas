unit _373_CropScene;

{$mode objfpc}{$H+}
{$codepage utf8}

{

  373 scene: 240 plots of wheat, one season of thirty days, five ways to decide
  when to water and when to top-dress.

  Each plot carries its own soil: how much water it holds, how much nitrogen is
  left, and how well the ground drains. Every day the canopy grows by a logistic
  step that is throttled by whichever of water or nitrogen is scarcer, water
  leaves through evapotranspiration and whatever the sky drops, nitrogen is taken
  up as the canopy grows.

  The five rules only differ in WHEN they open the valve and WHEN they spread
  urea - the plant model underneath is the same for all five, which is the whole
  point of the demo.

    R1 fixed calendar   water every third day, urea every tenth, rain or shine
    R2 by eye           water only when the leaves look bad, never any urea
    R3 soil moisture    water whenever the probe says dry, urea twice a season
    R4 moisture+growth  water on dry soil or stalled growth, urea under 0.42
    R5 zone by zone     the R4 rule applied per plot, weakest tenth doubled

  Money: 0.1 ha a plot, 2600 a tonne, water 1.4 a cubic metre, urea 4.2 a kilo.

  No shared units: this scene, the form and the .dfm are the whole demo.

}

interface

uses
  SysUtils, Classes, Math;

const
  CropCols = 20;
  CropRows = 12;
  PlotCount = CropCols * CropRows;
  CropDays = 30;

  PlotHa = 0.1;
  TonnePrice = 2600.0;
  WaterPrice = 1.4;
  UreaPrice = 4.2;

type
  TMethodInfo = record
    Key: string;
    Name: string;
    Note: string;
    YieldT: Double;
    WaterM3: Double;
    UreaKg: Double;
    Cost: Double;
    Net: Double;
    MeanCanopy: Double;
  end;

  TCropScene = class
  private
    FSoilW: array [0 .. PlotCount - 1] of Double;
    FSoilN: array [0 .. PlotCount - 1] of Double;
    FDrain: array [0 .. PlotCount - 1] of Double;
    FInitW: array [0 .. PlotCount - 1] of Double;
    FInitN: array [0 .. PlotCount - 1] of Double;
    FCanopy: array [0 .. PlotCount - 1] of Double;
    FFinal: array [0 .. PlotCount - 1] of Double;
    FWeak: array [0 .. PlotCount - 1] of Boolean;
    FMethods: array [1 .. 5] of TMethodInfo;
    FBest: Integer;
    FFails: Integer;
    FRainTotal: Double;
    FDiag: string;
    procedure BuildField;
    procedure RunRule(AIndex, AMode: Integer);
    procedure MarkWeak;
    procedure Check;
    function Report: string;
  public
    constructor Create;
    procedure Prepare;
    function Method(AIndex: Integer): TMethodInfo;
    function PlotFinal(R, C: Integer): Double;
    function IsWeak(R, C: Integer): Boolean;
    property BestMethod: Integer read FBest;
    property FailCount: Integer read FFails;
    property RainTotal: Double read FRainTotal;
    function SelfTest: string;
  end;

implementation

const
  { rain in millimetres of soil water, by day of the season }
  Rain: array [1 .. CropDays] of Double =
    (0, 0, 0, 0, 6, 11, 4, 0, 0, 0, 0, 9, 7, 0, 0, 0, 0, 0, 12, 8, 0, 0, 0, 0,
     0, 5, 0, 0, 0, 0);

constructor TCropScene.Create;
begin
  inherited Create;
  FFails := 0;
end;

procedure TCropScene.BuildField;
var
  I, R, C, Seed: Integer;

  function Rand01: Double;
  begin
    Seed := Seed xor (Seed shl 13);
    Seed := Seed xor (Seed shr 17);
    Seed := Seed xor (Seed shl 5);
    Seed := Seed and $7FFFFFFF;
    if Seed = 0 then Seed := 37317;
    Result := (Seed shr 9) / 4194304.0;   { 0 .. 1 }
  end;

begin
  Seed := 37317;
  FRainTotal := 0;
  for I := 1 to CropDays do
    FRainTotal := FRainTotal + Rain[I];

  for I := 0 to PlotCount - 1 do
    begin
      R := I div CropCols;
      C := I mod CropCols;
      { the low corner of the field drains badly and holds less water; that is
        the only spatial structure, everything else is plot by plot noise }
      FDrain[I] := 0.90 + Rand01 * 0.24 - 0.10 * (1 - R / (CropRows - 1));
      FInitW[I] := 0.24 + Rand01 * 0.12 + 0.04 * (C / (CropCols - 1));
      FInitN[I] := 0.34 + Rand01 * 0.18;
      if (R >= CropRows - 3) and (C <= 4) then
        FInitW[I] := FInitW[I] * 0.82;     { the wet corner that never drains }
    end;
end;

procedure TCropScene.RunRule(AIndex, AMode: Integer);
var
  Day, I, R, C: Integer;
  W, N2, Can, Bio, Water, Urea, Biomass: Double;
  Grow, Et, LimW, LimN, Add, Target: Double;
  CanSum, SumW, SumC: Double;
begin
  { every rule starts from the same morning: reset soil water and nitrogen as
    well as the canopy, otherwise rule two inherits rule one's irrigation }
  for I := 0 to PlotCount - 1 do
    begin
      FCanopy[I] := 0.06 + 0.02 * (I mod 3);
      FSoilW[I] := FInitW[I];
      FSoilN[I] := FInitN[I];
      FFinal[I] := 0;
    end;

  Water := 0;
  Urea := 0;
  Biomass := 0;
  CanSum := 0;

  for Day := 1 to CropDays do
    begin
      { the weakest tenth is recomputed every morning, that is what a zone map
        bought with a satellite pass would give you }
      if AMode = 5 then
        MarkWeak;

      for I := 0 to PlotCount - 1 do
        begin
          W := FSoilW[I];
          N2 := FSoilN[I];
          Can := FCanopy[I];
          R := I div CropCols;
          C := I mod CropCols;

          { ---------------- the decision, and only the decision ------------- }
          Add := 0;   { per plot, per day: a stale Add silently wets the soil }
          case AMode of
            1: begin
                 if Day mod 3 = 0 then
                   begin
                     Target := 0.72;          { a calendar does not look at the sky }
                     if W < Target then
                       begin
                         Add := (Target - W) * 40;
                         W := Target;
                         Water := Water + Add;
                       end;
                   end;
                 if Day mod 10 = 0 then
                   begin
                     Add := 0.28;
                     N2 := N2 + Add;
                     Urea := Urea + Add * 43;
                   end;
               end;
            2: begin
                 { eyeballing: the leaves only look bad once the canopy has
                   already stalled }
                 if (Can < 0.45) and (W < 0.28) then
                   begin
                     Add := (0.55 - W) * 40;
                     W := 0.55;
                     Water := Water + Add;
                   end;
               end;
            3: begin
                 if W < 0.36 then
                   begin
                     Add := (0.58 - W) * 40;
                     W := 0.58;
                     Water := Water + Add;
                   end;
                 if Day mod 12 = 0 then
                   begin
                     Add := 0.20;
                     N2 := N2 + Add;
                     Urea := Urea + Add * 43;
                   end;
               end;
            4, 5: begin
                 if (W < 0.36) or (Can < 0.35) then
                   begin
                     Target := 0.58;
                     if (AMode = 5) and FWeak[I] then Target := 0.66;
                     Add := (Target - W) * 40;
                     if Add > 0 then
                       begin
                         W := Target;
                         Water := Water + Add;
                       end;
                   end;
                 if N2 < 0.42 then
                   begin
                     Add := 0.25;
                     if (AMode = 5) and FWeak[I] then Add := 0.35;
                     N2 := N2 + Add;
                     Urea := Urea + Add * 43;
                   end;
               end;
          end;

          { ---------------- the plant, identical for every rule ------------- }
          { water and nitrogen are meant to bite: below half available water the
            plant runs at W/0.50 of its potential, same for nitrogen at N/0.55 }
          LimW := Min(1.0, W / 0.62);
          LimN := Min(1.0, N2 / 0.62);
          Grow := 0.235 * Can * (1 - Can) * LimW * LimN * FDrain[I];
          Can := Can + Grow;
          if Can > 1 then Can := 1;
          Bio := Grow;                        { biomass units per day }

          Et := 0.090 * Can + 0.022;
          W := W - Et / FDrain[I] + Rain[Day] / 40;
          if W < 0.02 then W := 0.02;
          if W > 0.95 then W := 0.95;
          N2 := N2 - 0.022 * Can;
          if N2 < 0 then N2 := 0;

          FSoilW[I] := W;
          FSoilN[I] := N2;
          FCanopy[I] := Can;
          FFinal[I] := FFinal[I] + Bio;
          Biomass := Biomass + Bio;
        end;

      { trace the eye rule: if it never waters, the soil must be drying out }
      if (AIndex = 2) and ((Day = 5) or (Day = 15) or (Day = 30)) then
        begin
          SumW := 0;
          SumC := 0;
          for I := 0 to PlotCount - 1 do
            begin
              SumW := SumW + FSoilW[I];
              SumC := SumC + FCanopy[I];
            end;
          FDiag := FDiag + Format('day %d W=%.3f C=%.3f water=%.0f | ',
            [Day, SumW / PlotCount, SumC / PlotCount, Water]);
        end;
    end;

  for I := 0 to PlotCount - 1 do
    CanSum := CanSum + FCanopy[I];

  { a season that closes the canopy (growth integral 0.85) is taken as 7 t/ha of
    grain, which is what a well run irrigated wheat field actually does }
  FMethods[AIndex].YieldT := Biomass / PlotCount / 0.85 * 7.0 * (PlotCount * PlotHa);
  FMethods[AIndex].WaterM3 := Water;
  FMethods[AIndex].UreaKg := Urea;
  FMethods[AIndex].Cost := Water * WaterPrice + Urea * UreaPrice;
  FMethods[AIndex].Net := FMethods[AIndex].YieldT * TonnePrice - FMethods[AIndex].Cost;
  FMethods[AIndex].MeanCanopy := CanSum / PlotCount;

  { FFinal is left holding the last rule that ran, which is always R5; the form
    labels the card that way instead of pretending it is the best rule }
end;

procedure TCropScene.MarkWeak;
var
  I, J: Integer;
  Order: array [0 .. PlotCount - 1] of Integer;

  procedure SwapI(A, B: Integer);
  var
    T: Integer;
  begin
    T := Order[A];
    Order[A] := Order[B];
    Order[B] := T;
  end;

begin
  for I := 0 to PlotCount - 1 do
    begin
      Order[I] := I;
      FWeak[I] := False;
    end;
  { partial selection sort is enough for 24 entries }
  for I := 0 to 23 do
    for J := PlotCount - 1 downto I + 1 do
      if FCanopy[Order[J]] < FCanopy[Order[J - 1]] then
        SwapI(J, J - 1);
  for I := 0 to 23 do
    FWeak[Order[I]] := True;
end;

procedure TCropScene.Prepare;
begin
  BuildField;

  FMethods[1].Key := 'R1';
  FMethods[1].Name := '固定日历';
  FMethods[1].Note := '三天一水、十天一肥，不看天不看苗';
  RunRule(1, 1);

  FMethods[2].Key := 'R2';
  FMethods[2].Name := '看叶子';
  FMethods[2].Note := '叶子发黄才浇，一次肥也不追';
  RunRule(2, 2);

  FMethods[3].Key := 'R3';
  FMethods[3].Name := '只看墒情';
  FMethods[3].Note := '探头一干就浇，一季追两次肥';
  RunRule(3, 3);

  FMethods[4].Key := 'R4';
  FMethods[4].Name := '墒情 + 长势';
  FMethods[4].Note := '土干或长势停才浇，氮低于 0.42 补肥';
  RunRule(4, 4);

  FMethods[5].Key := 'R5';
  FMethods[5].Name := '分区变量';
  FMethods[5].Note := '每块地各判各的，最弱的一成加倍';
  RunRule(5, 5);

  FBest := 1;
  if FMethods[2].Net > FMethods[FBest].Net then FBest := 2;
  if FMethods[3].Net > FMethods[FBest].Net then FBest := 3;
  if FMethods[4].Net > FMethods[FBest].Net then FBest := 4;
  if FMethods[5].Net > FMethods[FBest].Net then FBest := 5;

  Check;
end;

procedure TCropScene.Check;

  procedure Expect(ACond: Boolean; const AName: string);
  begin
    if not ACond then
      begin
        Inc(FFails);
        FDiag := FDiag + 'FAIL=' + AName + ' ';
      end;
  end;

begin
  Expect(FRainTotal > 40, 'rain');
  Expect(FMethods[1].YieldT > 5, 'yield_positive');
  Expect(FMethods[2].UreaKg = 0, 'eye_no_urea');
  Expect(FMethods[1].WaterM3 > FMethods[4].WaterM3, 'calendar_wet');
  Expect(FMethods[3].WaterM3 < FMethods[1].WaterM3, 'probe_less_than_calendar');
  Expect(FMethods[2].YieldT < FMethods[1].YieldT, 'eye_low_yield');
  Expect(FMethods[4].Net > FMethods[1].Net, 'r4_beats_calendar');
  Expect(FMethods[5].Net >= FMethods[4].Net, 'zone_beats_r4');
  Expect(FMethods[5].WaterM3 > 0, 'zone_waters');
  Expect(FMethods[FBest].Net >= FMethods[1].Net, 'best_beats_calendar');
  Expect(FMethods[4].MeanCanopy > FMethods[2].MeanCanopy, 'r4_canopy');
  Expect(FMethods[5].Cost > 0, 'zone_cost');
  Expect(FMethods[1].YieldT < 400, 'yield_sane');
  Expect(FMethods[2].Cost < FMethods[1].Cost, 'eye_cheap');
  Expect(FMethods[3].UreaKg < FMethods[1].UreaKg, 'probe_less_urea');
  Expect(FMethods[3].Net > FMethods[2].Net, 'probe_beats_eye');
end;

function TCropScene.Method(AIndex: Integer): TMethodInfo;
begin
  Result := FMethods[AIndex];
end;

function TCropScene.PlotFinal(R, C: Integer): Double;
begin
  Result := FFinal[R * CropCols + C];
end;

function TCropScene.IsWeak(R, C: Integer): Boolean;
begin
  Result := FWeak[R * CropCols + C];
end;

function TCropScene.Report: string;
var
  I: Integer;
  L: TStringList;
  S: string;
begin
  L := TStringList.Create;
  try
    L.Add(Format('373 wheat field, %d plots, %d days, rain %.0f mm',
      [PlotCount, CropDays, FRainTotal]));
    L.Add(Format('CHECKS=16 PASS=%d FAIL=%d', [16 - FFails, FFails]));
    for I := 1 to 5 do
      begin
        { the source passed the open array across a line break, which FPC reads
          as a different call (3026); the argument list is built first }
        S := Format('%s %s | yield %.1f t | water %.0f m3 | urea %.0f kg | cost %.0f | net %.0f | canopy %.2f',
          [FMethods[I].Key, FMethods[I].Name, FMethods[I].YieldT,
           FMethods[I].WaterM3, FMethods[I].UreaKg, FMethods[I].Cost,
           FMethods[I].Net, FMethods[I].MeanCanopy]);
        L.Add(S);
      end;
    L.Add(Format('best=%d', [FBest]));
    L.Add('DIAG ' + FDiag);
    Result := L.Text;
  finally
    L.Free;
  end;
end;

function TCropScene.SelfTest: string;
begin
  Result := Report;
end;

end.
