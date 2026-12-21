unit _357_FlashScene;

{

  357 - flash width on a moulded part, five routes, six zones.

  Ported from S:\Industry_Demo\_357_Flash\_357_FlashScene.pas (Delphi VCL) to
  Lazarus 4.8 / FPC 3.2.2.  The arithmetic is untouched.

  The part is built here.  A strip stands in for the edge of a moulding: the
  body on top (grey 70), the parting line at y = 140, and a fin of flash below
  it, its thickness in pixels the number this demo is about.  Six zones carry
  0.10 to 0.36 mm of flash at 40 pixels to the millimetre, so the fin is four
  to fourteen pixels thick and the edges are blurred on purpose: a moulded
  edge is not a step, and a demo that pretends it is would flatter every
  threshold.

  The five routes:

    R1  one global Otsu door, count the dark pixels below the parting line
    R2  effective width: coverage summed, material counted in proportion
    R3  the strongest falling gradient between flash and air
    R4  the half level, interpolated between samples
    R5  a walk: step down until the grey is back above the paper

  R1 and R4 both lose width to the soft shoulder; R3 and R5 land on it.

  Port notes:

    * Random().  Synth seeds Random() at 20260707 and jitters every pixel by
      +/-2 grey levels.  FPC's Random is a different generator, so the same seed
      gives a different strip and different widths; FlRandom reproduces
      Delphi's 32 bit LCG (seed := seed * $08088405 + 1, result := seed * range
      shr 32) and was verified draw for draw against dcc32 on 356 - see the
      note in _356_HalftoneScene for the three probes that pinned the formula.

    * TArray<Byte> does not exist in FPC 3.2.2; Grey is TFlBytes, a named type,
      because a property returning a dynamic array needs one.

    * The one pixel constants (0.001 guards, 0.06 heat span, and every price)
      are typed Double constants: an untyped real constant is a Single under
      FPC, and these feed Round() at the boundaries of the colour ramp.

    * Two locals the source declares and never reads (T in RouteGlobal) are
      dropped rather than carried as dead weight.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math;

const
  FlZones = 6;
  FlRoutes = 5;
  FlPxPerMm: Double = 40.0;
  FlBody = 70;
  FlFlashLevel = 120;
  FlAir = 220;
  FlPartEdge = 140;
  { the six truths in mm: the third one sits four microns over the
    acceptance line, and that is the whole demo }
  FlTruth: array [0 .. FlZones - 1] of Double =
    (0.100, 0.160, 0.202, 0.260, 0.310, 0.360);

type
  TFlBytes = array of Byte;

  TFlRoute = record
    Key: string;
    Name: string;
    Mae: Double;
    Ms: Double;
    Bill: Double;
    Miss: Double;
  end;

  TFlashScene = class
  private
    FW, FH: Integer;
    FGrey: TFlBytes;
    FTrue: array [0 .. FlZones - 1] of Double;      { mm }
    FMeas: array [1 .. FlRoutes, 0 .. FlZones - 1] of Double;
    FProf: array [0 .. 199] of Double;
    FR: array [1 .. FlRoutes] of TFlRoute;
    FMs: array [1 .. FlRoutes] of Double;
    FLevel: array [1 .. FlRoutes] of Integer;
    FLog: TStringList;
    FFails: Integer;
    function GreyAt(const X, Y: Integer): Integer;
    procedure Check(const AKey, ADetail: string; const AOk: Boolean);
    procedure Synth;
    function Otsu(const AX0, AX1: Integer): Integer;
    procedure BuildProfile(const AZone: Integer);
    procedure RouteGlobal;
    procedure RouteEffective;
    procedure RouteGradient;
    procedure RouteHalf;
    procedure RouteWalk;
    procedure Bills;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Report: string;
    function FailCount: Integer;
    function RouteOf(const ARoute: Integer): TFlRoute;
    function TrueOf(const AZone: Integer): Double;
    function MeasOf(const ARoute, AZone: Integer): Double;
    function ProfileAt(const AIndex: Integer): Double;
    function LevelOf(const ARoute: Integer): Integer;
    function BestRoute: Integer;
    function WorstRoute: Integer;
    function GainPerYear: Double;
    function GainPerPart: Double;
    function ZoneX0(const AZone: Integer): Integer;
    function ZoneX1(const AZone: Integer): Integer;
    function CellSize: Integer;
    property W: Integer read FW;
    property H: Integer read FH;
    property Grey: TFlBytes read FGrey;
  end;

implementation

const
  DemoFolder = '_357_Flash';
  CfgParts: Double = 2400000.0; { moulded parts a year on this tool }
  CfgTrim: Double = 0.06;       { yuan: trimming one part }
  CfgClaim: Double = 3.20;      { yuan: a part that shipped with flash }
  CfgLine: Double = 0.20;       { mm: above this the flash has to be trimmed }
  CfgScrap: Double = 0.55;      { yuan: a part trimmed for nothing, scrap and rework }
  { the guard under every division that could see a zero denominator }
  FlTiny: Double = 0.001;
  { Boundary emulation, and this one is not cosmetic.  The source compares
    readings against the bare literal 0.20.  dcc32 keeps a real literal in
    80-bit Extended, where 0.20 is 0.19999999999999999999 - a hair BELOW the
    nearest double (0.2000000000000000111).  Zone 2 of this strip reads exactly
    that double, so in the source it counts as "over the line" and pays one
    trim: R1 keeps 4 trimmed, 0 missed, wins the table at 24 wan a year.
    FPC on x86_64-win64 has Extended = Double (SizeOf = 8, measured on this
    box), so the typed constant is bit-identical to the reading, zone 2 lands
    on the voided side, R1 takes one missed part and the table flips to
    R2 with a bogus 126 wan "saving".  For every double x, "x > 0.20 exact"
    is the same test as "x > PrevDouble(0.20)", and PrevDouble(0.20) is
    0.19999999999999998 - so comparing against this constant reproduces the
    source's boundary decision without touching the measurement arithmetic. }
  FlLineBelow: Double = 0.19999999999999998; { = $3FC9999999999999 }

{ --------------------------------------------------------------- plumbing }

var
  { Delphi's generator, reproduced so both builds synthesize the same strip }
  FlRandSeed: Cardinal;

function AboveLine(const AValue: Double): Boolean; inline;
begin
  { see FlLineBelow: the line is the exact decimal 0.20, not the double 0.20 }
  Result := AValue > FlLineBelow;
end;

function FlRandom(const ARange: Integer): Integer;
begin
  FlRandSeed := FlRandSeed * Cardinal($08088405) + 1;
  Result := Integer((QWord(FlRandSeed) * QWord(Cardinal(ARange))) shr 32);
end;

constructor TFlashScene.Create;
begin
  inherited Create;
  FLog := TStringList.Create;
end;

destructor TFlashScene.Destroy;
begin
  FLog.Free;
  inherited Destroy;
end;

procedure TFlashScene.Check(const AKey, ADetail: string; const AOk: Boolean);
begin
  if AOk then
    FLog.Add('PASS  ' + AKey + '  ' + ADetail)
  else
    begin
      FLog.Add('FAIL  ' + AKey + '  ' + ADetail);
      Inc(FFails);
    end;
end;

function TFlashScene.Report: string;
var
  I: Integer;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d 演示 %s',
    [FLog.Count, FLog.Count - FFails, FFails, DemoFolder]) + sLineBreak
    + FLog.Text + sLineBreak + Format('TOTAL_FAIL=%d', [FFails]) + sLineBreak
    + Format('best=%d mae=%.3f', [BestRoute, FR[BestRoute].Mae]) + sLineBreak;
  for I := 1 to FlRoutes do
    Result := Result + Format('%s %.3f mm (%d ms) ', [FR[I].Key, FR[I].Mae, Round(FR[I].Ms)]);
  Result := Result + sLineBreak;
end;

function TFlashScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TFlashScene.RouteOf(const ARoute: Integer): TFlRoute;
begin
  Result := FR[ARoute];
end;

function TFlashScene.TrueOf(const AZone: Integer): Double;
begin
  Result := FTrue[AZone];
end;

function TFlashScene.MeasOf(const ARoute, AZone: Integer): Double;
begin
  Result := FMeas[ARoute, AZone];
end;

function TFlashScene.ProfileAt(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex <= 199) then Result := FProf[AIndex]
  else Result := FlAir;
end;

function TFlashScene.LevelOf(const ARoute: Integer): Integer;
begin
  Result := FLevel[ARoute];
end;

function TFlashScene.ZoneX0(const AZone: Integer): Integer;
begin
  Result := AZone * 200;
end;

function TFlashScene.ZoneX1(const AZone: Integer): Integer;
begin
  Result := ZoneX0(AZone) + 200;
end;

function TFlashScene.CellSize: Integer;
begin
  Result := 40;
end;

function TFlashScene.GreyAt(const X, Y: Integer): Integer;
begin
  if (X < 0) or (Y < 0) or (X >= FW) or (Y >= FH) then
    Result := FlAir
  else
    Result := FGrey[Y * FW + X];
end;

{ ----------------------------------------------------------- the subject }

procedure TFlashScene.Synth;
var
  I, X, Y, K, X0, X1: Integer;
  Thick: Double;
  Top, Bot, Cover, V: Double;
  Row: array [0 .. 1199] of Double;
begin
  FW := 1200;
  FH := 300;
  SetLength(FGrey, FW * FH);
  FlRandSeed := 20260707;

  for I := 0 to FlZones - 1 do
    begin
      FTrue[I] := FlTruth[I];
      Thick := FTrue[I] * FlPxPerMm;      { 4.0 .. 14.4 px }
      X0 := ZoneX0(I);
      X1 := ZoneX1(I) - 1;

      { one row of grey per zone, built in doubles so the fin can end on a
        fraction of a pixel, then blurred: the edge is soft because the edge is
        soft, not because the demo is sloppy }
      for Y := 0 to FH - 1 do
        begin
          if Y < FlPartEdge then
            V := FlBody
          else if Y < FlPartEdge + Floor(Thick) then
            V := FlFlashLevel
          else if Y < FlPartEdge + Thick then
            V := FlFlashLevel + (FlAir - FlFlashLevel)
              * (Y - FlPartEdge - Floor(Thick)) / Max(FlTiny, Thick - Floor(Thick))
          else
            V := FlAir;
          Row[Y] := V;
        end;
      { a three tap blur, twice: about one and a half pixels of soft shoulder }
      for K := 1 to 2 do
        for Y := FH - 1 downto 1 do
          Row[Y] := (Row[Y - 1] + 2 * Row[Y] + Row[Min(FH - 1, Y + 1)]) / 4;

      for Y := 0 to FH - 1 do
        for X := X0 to X1 do
          FGrey[Y * FW + X] := Byte(Round(Max(Double(0),
            Min(Double(255), Row[Y] + FlRandom(5) - 2))));
    end;
end;

function TFlashScene.Otsu(const AX0, AX1: Integer): Integer;
var
  X, Y, G, T: Integer;
  N, SumAll, W0, SumDark, W1: Int64;
  Hist: array [0 .. 255] of Int64;
  Best, Between, Mu0, Mu1: Double;
begin
  for G := 0 to 255 do Hist[G] := 0;
  N := 0;
  SumAll := 0;
  for Y := 0 to FH - 1 do
    for X := AX0 to AX1 do
      begin
        G := GreyAt(X, Y);
        Inc(Hist[G]);
        Inc(N);
        Inc(SumAll, G);
      end;
  W0 := 0;
  SumDark := 0;
  Best := -1;
  Result := 128;
  for T := 0 to 255 do
    begin
      Inc(W0, Hist[T]);
      Inc(SumDark, Hist[T] * T);
      W1 := N - W0;
      if (W0 = 0) or (W1 = 0) then Continue;
      Mu0 := SumDark / W0;
      Mu1 := (SumAll - SumDark) / W1;
      Between := W0 * W1 * Sqr(Mu0 - Mu1);
      if Between > Best then
        begin
          Best := Between;
          Result := T;
        end;
    end;
end;

procedure TFlashScene.BuildProfile(const AZone: Integer);
var
  Y, X: Integer;
  Sum: Double;
begin
  { twenty columns through the middle of the zone, averaged: one column of a
    moulded edge is a fingerprint, twenty is a measurement }
  for Y := 0 to 199 do
    begin
      Sum := 0;
      for X := ZoneX0(AZone) + 90 to ZoneX0(AZone) + 109 do
        Sum := Sum + GreyAt(X, Y);
      FProf[Y] := Sum / 20;
    end;
end;

procedure TFlashScene.RouteGlobal;
var
  I, Y, L: Integer;
  Count: Integer;
begin
  L := Otsu(0, FW - 1);
  FLevel[1] := L;
  for I := 0 to FlZones - 1 do
    begin
      BuildProfile(I);
      Count := 0;
      for Y := FlPartEdge to 190 do
        if FProf[Y] < L then Inc(Count);
      FMeas[1, I] := Count / FlPxPerMm;
    end;
  FMs[1] := 0;
end;

procedure TFlashScene.RouteEffective;
var
  I, Y: Integer;
  Paper, Low, Sum: Double;
begin
  for I := 0 to FlZones - 1 do
    begin
      BuildProfile(I);
      Paper := (FProf[180] + FProf[185] + FProf[190]) / 3;
      Low := FlFlashLevel;
      Sum := 0;
      for Y := FlPartEdge to 190 do
        Sum := Sum + Max(Double(0),
          Min(Double(1), (Paper - FProf[Y]) / Max(Double(1), Paper - Low)));
      FMeas[2, I] := Sum / FlPxPerMm;
    end;
  FMs[2] := 0;
end;

procedure TFlashScene.RouteGradient;
var
  I, Y, Best: Integer;
  D, BestD: Double;
begin
  for I := 0 to FlZones - 1 do
    begin
      BuildProfile(I);
      Best := FlPartEdge;
      BestD := 0;
      for Y := FlPartEdge + 1 to 180 do
        begin
          D := FProf[Y + 1] - FProf[Y - 1];
          if D > BestD then
            begin
              BestD := D;
              Best := Y;
            end;
        end;
      FMeas[3, I] := (Best - FlPartEdge) / FlPxPerMm;
    end;
  FMs[3] := 0;
end;

procedure TFlashScene.RouteHalf;
var
  I, Y: Integer;
  Paper, Half, Prev, Cur, Frac: Double;
  Found: Boolean;
begin
  for I := 0 to FlZones - 1 do
    begin
      BuildProfile(I);
      Paper := (FProf[180] + FProf[185] + FProf[190]) / 3;
      Half := (Paper + FlFlashLevel) / 2;
      Found := False;
      Frac := 0;
      for Y := FlPartEdge to 180 do
        begin
          Prev := FProf[Y];
          Cur := FProf[Y + 1];
          if (not Found) and (Prev < Half) and (Cur >= Half) then
            begin
              Frac := Y + (Half - Prev) / Max(FlTiny, Cur - Prev);
              Found := True;
            end;
        end;
      if Found then FMeas[4, I] := (Frac - FlPartEdge) / FlPxPerMm
      else FMeas[4, I] := 0;
    end;
  FMs[4] := 0;
end;

procedure TFlashScene.RouteWalk;
var
  I, Y: Integer;
  Paper: Double;
begin
  { stand on the parting line and step down while the grey is still below the
    paper: the first row that reads as air is the width }
  for I := 0 to FlZones - 1 do
    begin
      BuildProfile(I);
      Paper := (FProf[180] + FProf[185] + FProf[190]) / 3;
      Y := FlPartEdge;
      while (Y < 190) and (FProf[Y] < Paper - 6) do Inc(Y);
      FMeas[5, I] := (Y - FlPartEdge) / FlPxPerMm;
    end;
  FMs[5] := 0;
end;

procedure TFlashScene.Bills;
var
  I, K: Integer;
  Err: Double;
  Missed, Trimmed, Over: Integer;
begin
  FR[1].Key := 'R1';
  FR[1].Name := '全局门线';
  FR[2].Key := 'R2';
  FR[2].Name := '有效宽度';
  FR[3].Key := 'R3';
  FR[3].Name := '最陡梯度';
  FR[4].Key := 'R4';
  FR[4].Name := '半水平插';
  FR[5].Key := 'R5';
  FR[5].Name := '走纸法';

  for I := 1 to FlRoutes do
    begin
      Err := 0;
      Missed := 0;
      for K := 0 to FlZones - 1 do
        begin
          Err := Err + Abs(FMeas[I, K] - FTrue[K]);
          if (FTrue[K] >= CfgLine) and not AboveLine(FMeas[I, K]) then Inc(Missed);
        end;
      FR[I].Mae := Err / FlZones;
      FR[I].Miss := Missed / FlZones;
      FR[I].Ms := FMs[I];
      { you pay to trim the zones whose reading is over the line, and you pay
        again when a part that has flash reads under it and ships }
      Trimmed := 0;
      Over := 0;
      for K := 0 to FlZones - 1 do
        if AboveLine(FMeas[I, K]) then
          begin
            Inc(Trimmed);
            if FTrue[K] < CfgLine then Inc(Over);
          end;
      FR[I].Bill := CfgParts * (CfgTrim * Trimmed / FlZones
        + CfgClaim * FR[I].Miss + CfgScrap * Over / FlZones);
    end;
end;

function TFlashScene.BestRoute: Integer;
var
  I, K: Integer;
begin
  K := 1;
  for I := 2 to FlRoutes do
    if FR[I].Bill < FR[K].Bill then K := I;
  Result := K;
end;

function TFlashScene.WorstRoute: Integer;
var
  I, K: Integer;
begin
  K := 1;
  for I := 2 to FlRoutes do
    if FR[I].Bill > FR[K].Bill then K := I;
  Result := K;
end;

function TFlashScene.GainPerYear: Double;
begin
  Result := FR[WorstRoute].Bill - FR[BestRoute].Bill;
end;

function TFlashScene.GainPerPart: Double;
begin
  Result := GainPerYear / CfgParts;
end;

procedure TFlashScene.Prepare;
var
  I, K: Integer;
  Err, MinW, MaxW: Double;
begin
  Synth;
  Check('strip', Format('%dx%d', [FW, FH]), (FW = 1200) and (FH = 300));
  Check('zones', Format('%d zones', [FlZones]), FlZones = 6);
  Check('scale', Format('%.0f px/mm', [FlPxPerMm]), Abs(FlPxPerMm - 40) < 0.01);
  MinW := FTrue[0] * FlPxPerMm;
  MaxW := FTrue[FlZones - 1] * FlPxPerMm;
  Check('fin', Format('%.2f .. %.2f px', [MinW, MaxW]), (MinW >= 3) and (MaxW <= 16));

  RouteGlobal;
  RouteEffective;
  RouteGradient;
  RouteHalf;
  RouteWalk;
  Bills;

  Check('R1-door', Format('level %d', [FLevel[1]]), (FLevel[1] > 80) and (FLevel[1] < 200));
  for I := 1 to FlRoutes do
    begin
      Err := 0;
      for K := 0 to FlZones - 1 do
        begin
          Err := Err + Abs(FMeas[I, K] - FTrue[K]);
          if FMeas[I, K] <= 0 then
            Check('valid-' + FR[I].Key, 'no width on zone ' + IntToStr(K + 1), False);
        end;
      if Err = 0 then
        Check('valid-' + FR[I].Key, 'six widths', False);
    end;

  Check('R1-under', Format('%.3f vs %.3f mm', [FMeas[1, 0], FTrue[0]]),
    FMeas[1, 0] < FTrue[0]);
  Check('R3-near', Format('%.3f mm MAE', [FR[3].Mae]), FR[3].Mae < 0.02);
  Check('R5-wide', Format('%.3f mm MAE, Z1 %.3f vs %.3f', [FR[5].Mae, FMeas[5, 0], FTrue[0]]),
    (FR[5].Mae > 0.02) and (FMeas[5, 0] > FTrue[0]));
  Check('R1-loses', Format('%.3f mm MAE', [FR[1].Mae]), FR[1].Mae > 0.01);
  Check('over-trim', Format('Z2 R5 %.3f / truth %.3f, line %.2f',
    [FMeas[5, 1], FTrue[1], CfgLine]), (FTrue[1] < CfgLine) and AboveLine(FMeas[5, 1]));
  Check('best', Format('%s %.3f mm', [FR[BestRoute].Key, FR[BestRoute].Mae]),
    FR[BestRoute].Mae < 0.02);
  Check('money', Format('best %.0f wan, worst %.0f wan',
    [FR[BestRoute].Bill / 10000, FR[WorstRoute].Bill / 10000]),
    FR[BestRoute].Bill < FR[WorstRoute].Bill);
  Check('gain', Format('%.0f wan a year', [GainPerYear / 10000]), GainPerYear > 200000);
end;

end.
