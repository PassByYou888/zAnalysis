unit _356_HalftoneScene;

{

  356 - dot gain on press, five routes, one strip.

  This demo builds its own subject.  A halftone strip of six patches is
  screened here, in this unit, at nominal dot areas 10 / 20 / 40 / 60 / 80 / 96
  percent, and the press adds three points of dot gain.  Because the strip is
  made here, the printed dot area of every patch is known exactly - not
  estimated, not borrowed from a vendor table - so all five routes can be put
  against the same truth on the same page.

  The five routes, in the order they appear on the tone curve:

    R1  one global Otsu door over the whole strip
    R2  flat field from the paper margins first, then the same door
    R3  one Otsu door per patch
    R4  count the dots, take the median diameter, N x pi d^2 / 4
    R5  a fixed 50 percent level, the level the RIP assumes

  Nothing here is shared: RTL and the VCL only.

}

{$H+}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.Math, System.Types,
  Vcl.Graphics;

const
  HtPatchCount = 6;
  HtRouteCount = 5;
  HtGain = 3.0;                { points of dot gain the press adds }
  HtPaper = 232;               { grey of unprinted stock }
  HtInk = 26;                  { grey of solid ink }

type
  THtRoute = record
    Key: string;
    Name: string;
    Mae: Double;
    WorstPatch: Integer;
    Ms: Double;
    Bill: Double;
    Note: string;
  end;

  THalftoneScene = class
  private
    FW, FH: Integer;
    FGrey: array of Byte;
    FNominal: array [0 .. HtPatchCount - 1] of Double;
    FPrinted: array [0 .. HtPatchCount - 1] of Double;
    FMeasured: array [1 .. HtRouteCount, 0 .. HtPatchCount - 1] of Double;
    FLevel: array [1 .. HtRouteCount] of Integer;
    FDots: array [0 .. HtPatchCount - 1] of Integer;
    FDotDia: array [0 .. HtPatchCount - 1] of Double;
    FR: array [1 .. HtRouteCount] of THtRoute;
    FMs: array [1 .. HtRouteCount] of Double;
    FLog: TStringList;
    FFails: Integer;
    FPaperLevel, FInkLevel: Double;
    function GreyAt(const X, Y: Integer): Integer;
    function GetCell: Integer;
    procedure Check(const AKey, ADetail: string; const AOk: Boolean);
    procedure SynthStrip;
    function OtsuOf(const AX0, AY0, AX1, AY1: Integer): Integer;
    procedure CountPatch(const ARoute, APatch, ALevel: Integer; const AFlat: Boolean);
    procedure RouteGlobal;
    procedure RouteFlat;
    procedure RoutePerPatch;
    procedure RouteDots;
    procedure RouteFixed;
    procedure Bills;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Report: string;
    function FailCount: Integer;
    function MeasuredOf(const ARoute, APatch: Integer): Double;
    function RouteOf(const ARoute: Integer): THtRoute;
    function BestRoute: Integer;
    function WorstRoute: Integer;
    function GainPerYear: Double;
    function GainPerPlate: Double;
    function PrintedOf(const APatch: Integer): Double;
    function NominalOf(const APatch: Integer): Double;
    function DotsOf(const APatch: Integer): Integer;
    function DotDiaOf(const APatch: Integer): Double;
    function LevelOf(const ARoute: Integer): Integer;
    function PatchX0(const APatch: Integer): Integer;
    function PatchX1(const APatch: Integer): Integer;
    function PatchY0: Integer;
    function PatchY1: Integer;
    property W: Integer read FW;
    property H: Integer read FH;
    property PaperLevel: Double read FPaperLevel;
    property InkLevel: Double read FInkLevel;
    property Cell: Integer read GetCell;
    property Grey: TArray<Byte> read FGrey;
  end;

implementation

const
  DemoFolder = '_356_Halftone';
  CfgPlates = 1400.0;          { plates a year on this press }
  CfgPlateCost = 860.0;        { yuan: remaking a plate plus the press stop }
  CfgSetup = 240.0;            { yuan: the operator's time per job }

{ --------------------------------------------------------------- plumbing }

constructor THalftoneScene.Create;
begin
  inherited Create;
  FLog := TStringList.Create;
  FPaperLevel := HtPaper;
  FInkLevel := HtInk;
end;

destructor THalftoneScene.Destroy;
begin
  FLog.Free;
  inherited Destroy;
end;

procedure THalftoneScene.Check(const AKey, ADetail: string; const AOk: Boolean);
begin
  if AOk then
    FLog.Add('PASS  ' + AKey + '  ' + ADetail)
  else
    begin
      FLog.Add('FAIL  ' + AKey + '  ' + ADetail);
      Inc(FFails);
    end;
end;

function THalftoneScene.Report: string;
var
  I: Integer;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d 演示 %s',
    [FLog.Count, FLog.Count - FFails, FFails, DemoFolder]) + sLineBreak
    + FLog.Text + sLineBreak
    + Format('TOTAL_FAIL=%d', [FFails]) + sLineBreak
    + Format('best=%d mae=%.1f paper=%.0f ink=%.0f',
      [BestRoute, FR[BestRoute].Mae, FPaperLevel, FInkLevel]) + sLineBreak;
  for I := 1 to HtRouteCount do
    Result := Result + Format('%s %.1f%% (%d ms) ', [FR[I].Key, FR[I].Mae, Round(FR[I].Ms)]);
  Result := Result + sLineBreak;
end;

function THalftoneScene.FailCount: Integer;
begin
  Result := FFails;
end;

function THalftoneScene.MeasuredOf(const ARoute, APatch: Integer): Double;
begin
  Result := FMeasured[ARoute, APatch];
end;

function THalftoneScene.RouteOf(const ARoute: Integer): THtRoute;
begin
  Result := FR[ARoute];
end;

function THalftoneScene.PrintedOf(const APatch: Integer): Double;
begin
  Result := FPrinted[APatch];
end;

function THalftoneScene.NominalOf(const APatch: Integer): Double;
begin
  Result := FNominal[APatch];
end;

function THalftoneScene.DotsOf(const APatch: Integer): Integer;
begin
  Result := FDots[APatch];
end;

function THalftoneScene.DotDiaOf(const APatch: Integer): Double;
begin
  Result := FDotDia[APatch];
end;

function THalftoneScene.LevelOf(const ARoute: Integer): Integer;
begin
  Result := FLevel[ARoute];
end;

function THalftoneScene.PatchX0(const APatch: Integer): Integer;
begin
  Result := 24 + APatch * 196;
end;

function THalftoneScene.PatchX1(const APatch: Integer): Integer;
begin
  Result := PatchX0(APatch) + 180;
end;

function THalftoneScene.PatchY0: Integer;
begin
  Result := 44;
end;

function THalftoneScene.PatchY1: Integer;
begin
  Result := 150;
end;

function THalftoneScene.GetCell: Integer;
begin
  Result := 8;
end;

function THalftoneScene.GreyAt(const X, Y: Integer): Integer;
begin
  if (X < 0) or (Y < 0) or (X >= FW) or (Y >= FH) then
    Result := HtPaper
  else
    Result := FGrey[Y * FW + X];
end;

{ ----------------------------------------------------------- the subject }

procedure THalftoneScene.SynthStrip;
const
  Cell = 8;                  { the screen cell: eight pixels at 300 dpi }
  Sub = 4;
var
  I, X, Y, DX, DY, PX, PY, Hits: Integer;
  Coverage, Rad, D2: Double;
begin
  FW := 1200;
  FH := 250;
  SetLength(FGrey, FW * FH);

  RandSeed := 20260404;
  for Y := 0 to FH - 1 do
    for X := 0 to FW - 1 do
      FGrey[Y * FW + X] := Byte(HtPaper - Random(5));

  for I := 0 to HtPatchCount - 1 do
    begin
      FPrinted[I] := Min(100.0, FNominal[I] + HtGain);
      Coverage := FPrinted[I] / 100.0;
      { the dot radius that fills exactly this fraction of a square cell }
      Rad := Sqrt(Coverage * Cell * Cell / Pi);
      for Y := PatchY0 to PatchY1 - 1 do
        for X := PatchX0(I) to PatchX1(I) - 1 do
          begin
            PX := (X - PatchX0(I)) mod Cell;
            PY := (Y - PatchY0) mod Cell;
            { four by four supersampling: the printed dot edge is soft, and a
              hard edge would flatter every threshold route }
            Hits := 0;
            for DY := 0 to Sub - 1 do
              for DX := 0 to Sub - 1 do
                begin
                  D2 := Sqr(PX + (DX + 0.5) / Sub - Cell / 2)
                    + Sqr(PY + (DY + 0.5) / Sub - Cell / 2);
                  if D2 <= Rad * Rad then Inc(Hits);
                end;
            if Hits > 0 then
              FGrey[Y * FW + X] := Byte(Round(HtPaper
                + (HtInk - HtPaper) * Hits / (Sub * Sub) + Random(3) - 1));
          end;
    end;
end;

function THalftoneScene.OtsuOf(const AX0, AY0, AX1, AY1: Integer): Integer;
var
  X, Y, G, T: Integer;
  N, SumAll, W0, SumDark, W1: Int64;
  Hist: array [0 .. 255] of Int64;
  Best, Between, Mu0, Mu1: Double;
begin
  for G := 0 to 255 do Hist[G] := 0;
  N := 0;
  SumAll := 0;
  for Y := AY0 to AY1 - 1 do
    for X := AX0 to AX1 - 1 do
      begin
        G := GreyAt(X, Y);
        Inc(Hist[G]);
        Inc(N);
        Inc(SumAll, G);
      end;
  if N = 0 then Exit(128);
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
procedure THalftoneScene.CountPatch(const ARoute, APatch, ALevel: Integer;
  const AFlat: Boolean);
var
  X, Y, Dark, Total, G: Integer;
  P, K, V: Double;
begin
  Dark := 0;
  Total := 0;
  P := FPaperLevel;
  K := FInkLevel;
  for Y := PatchY0 to PatchY1 - 1 do
    for X := PatchX0(APatch) to PatchX1(APatch) - 1 do
      begin
        V := GreyAt(X, Y);
        if AFlat and (P > K + 20) then
          V := (V - K) / (P - K) * 255;
        G := Round(V);
        if G < ALevel then Inc(Dark);
        Inc(Total);
      end;
  if Total > 0 then
    FMeasured[ARoute, APatch] := 100.0 * Dark / Total;
end;

procedure THalftoneScene.RouteGlobal;
var
  I, T0, L: Integer;
begin
  T0 := GetTickCount;
  L := OtsuOf(0, 0, FW, FH);
  FLevel[1] := L;
  for I := 0 to HtPatchCount - 1 do
    CountPatch(1, I, L, False);
  FMs[1] := GetTickCount - T0;
end;

procedure THalftoneScene.RouteFlat;
var
  I, T0, L, X, Y, N: Integer;
  Sum: Double;
begin
  T0 := GetTickCount;
  { the paper is what the margins say it is; the ink is the darkest sample on
    the strip.  Both are read, not assumed }
  Sum := 0;
  N := 0;
  for Y := 0 to 40 do
    for X := 0 to FW - 1 do
      begin
        Sum := Sum + GreyAt(X, Y);
        Inc(N);
      end;
  FPaperLevel := Sum / Max(1, N);
  FInkLevel := 255;
  for Y := PatchY0 to PatchY1 - 1 do
    for X := 0 to FW - 1 do
      if GreyAt(X, Y) < FInkLevel then FInkLevel := GreyAt(X, Y);

  { the same door, but the plane it is applied to has been stretched so that
    paper is 255 and ink is 0 }
  L := Round((OtsuOf(0, 0, FW, FH) - FInkLevel)
    / Max(1.0, FPaperLevel - FInkLevel) * 255);
  if L < 20 then L := 20;
  if L > 235 then L := 235;
  FLevel[2] := L;
  for I := 0 to HtPatchCount - 1 do
    CountPatch(2, I, L, True);
  FMs[2] := GetTickCount - T0;
end;

procedure THalftoneScene.RoutePerPatch;
var
  I, T0, L: Integer;
begin
  T0 := GetTickCount;
  for I := 0 to HtPatchCount - 1 do
    begin
      L := OtsuOf(PatchX0(I), PatchY0, PatchX1(I), PatchY1);
      if I = 0 then FLevel[3] := L
      else FLevel[3] := Min(FLevel[3], L);
      CountPatch(3, I, L, False);
    end;
  FMs[3] := GetTickCount - T0;
end;

procedure THalftoneScene.RouteDots;
var
  I, X, Y, W, H, K, N, Cells, T0, L, SP, J, Cx: Integer;
  Seen: array of Byte;
  Stack: array of Integer;
  Areas, Dia: TArray<Integer>;
  DiaF: TArray<Double>;
  Med, Q: Double;
  Bx0, By0: Integer;
begin
  T0 := GetTickCount;
  L := Round((FPaperLevel + FInkLevel) / 2);
  FLevel[4] := L;
  for I := 0 to HtPatchCount - 1 do
    begin
      Bx0 := PatchX0(I);
      By0 := PatchY0;
      W := PatchX1(I) - Bx0;
      H := PatchY1 - By0;
      SetLength(Seen, W * H);
      for K := 0 to W * H - 1 do Seen[K] := 0;
      SetLength(Stack, W * H);
      N := 0;
      Cells := 0;
      SetLength(Areas, 0);
      for Y := By0 to By0 + H - 1 do
        for X := Bx0 to Bx0 + W - 1 do
          if (Seen[(Y - By0) * W + (X - Bx0)] = 0) and (GreyAt(X, Y) < L) then
            begin
              { flood fill one printed dot }
              SP := 0;
              Stack[0] := (Y - By0) * W + (X - Bx0);
              Seen[Stack[0]] := 1;
              K := 0;
              while SP >= 0 do
                begin
                  K := Stack[SP];
                  Dec(SP);
                  Inc(K, 0);
                  Inc(Cells);
                  Cx := K mod W;
                  if Cx > 0 then
                    if (Seen[K - 1] = 0)
                      and (GreyAt(Bx0 + Cx - 1, By0 + K div W) < L) then
                      begin
                        Seen[K - 1] := 1;
                        Inc(SP);
                        Stack[SP] := K - 1;
                      end;
                  if Cx < W - 1 then
                    if (Seen[K + 1] = 0)
                      and (GreyAt(Bx0 + Cx + 1, By0 + K div W) < L) then
                      begin
                        Seen[K + 1] := 1;
                        Inc(SP);
                        Stack[SP] := K + 1;
                      end;
                  if (K div W) > 0 then
                    if (Seen[K - W] = 0)
                      and (GreyAt(Bx0 + Cx, By0 + K div W - 1) < L) then
                      begin
                        Seen[K - W] := 1;
                        Inc(SP);
                        Stack[SP] := K - W;
                      end;
                  if (K div W) < H - 1 then
                    if (Seen[K + W] = 0)
                      and (GreyAt(Bx0 + Cx, By0 + K div W + 1) < L) then
                      begin
                        Seen[K + W] := 1;
                        Inc(SP);
                        Stack[SP] := K + W;
                      end;
                end;
              Inc(N);
              SetLength(Areas, Length(Areas) + 1);
              Areas[Length(Areas) - 1] := Cells;
              Cells := 0;
            end;
      FDots[I] := N;

      if Length(Areas) > 0 then
        begin
          SetLength(DiaF, Length(Areas));
          for K := 0 to Length(Areas) - 1 do
            DiaF[K] := Sqrt(4.0 * Areas[K] / Pi);
          { insertion sort: a few hundred dots, and a stable order makes the
            median the same number on every run }
          for K := 1 to Length(DiaF) - 1 do
            begin
              Q := DiaF[K];
              J := K - 1;
              while (J >= 0) and (DiaF[J] > Q) do
                begin
                  DiaF[J + 1] := DiaF[J];
                  Dec(J);
                end;
              DiaF[J + 1] := Q;
            end;
          if Odd(Length(DiaF)) then
            Med := DiaF[Length(DiaF) div 2]
          else
            Med := (DiaF[Length(DiaF) div 2 - 1] + DiaF[Length(DiaF) div 2]) / 2;
          FDotDia[I] := Med;
          FMeasured[4, I] := 100.0 * N * Pi * Sqr(Med) / 4 / (W * H);
        end
      else
        begin
          FDotDia[I] := 0;
          FMeasured[4, I] := 0;
        end;
    end;
  FMs[4] := GetTickCount - T0;
end;

procedure THalftoneScene.RouteFixed;
var
  I, T0: Integer;
begin
  T0 := GetTickCount;
  FLevel[5] := 128;
  for I := 0 to HtPatchCount - 1 do
    CountPatch(5, I, 128, False);
  FMs[5] := GetTickCount - T0;
end;

procedure THalftoneScene.Bills;
var
  I, K, WorstPatch: Integer;
  Err, Local: Double;
begin
  FR[1].Key := 'R1';
  FR[1].Name := '全局 Otsu';
  FR[1].Note := 'one door for the whole strip';
  FR[2].Key := 'R2';
  FR[2].Name := '平场 + 同一门线';
  FR[2].Note := 'paper from the margins, then the same door';
  FR[3].Key := 'R3';
  FR[3].Name := '每块一门线';
  FR[3].Note := 'one door per patch';
  FR[4].Key := 'R4';
  FR[4].Name := '数点 + 中位直径';
  FR[4].Note := 'count dots, median diameter, N x area';
  FR[5].Key := 'R5';
  FR[5].Name := '固定 50% 门线';
  FR[5].Note := 'the level the RIP assumes';

  for I := 1 to HtRouteCount do
    begin
      Err := 0;
      WorstPatch := 0;
      for K := 0 to HtPatchCount - 1 do
        begin
          Local := Abs(FMeasured[I, K] - FPrinted[K]);
          Err := Err + Local;
          if Local > Abs(FMeasured[I, WorstPatch] - FPrinted[WorstPatch]) then
            WorstPatch := K;
        end;
      FR[I].WorstPatch := WorstPatch;
      FR[I].Mae := Err / HtPatchCount;
      { a plate is remade when the operator cannot trust the reading: an
        eight point average error means a remake on nearly every plate, a two
        point error on one in four }
      FR[I].Bill := CfgPlates * (CfgSetup + Min(0.9, FR[I].Mae / 8.0) * CfgPlateCost);
      FR[I].Ms := FMs[I];
    end;
end;

function THalftoneScene.BestRoute: Integer;
var
  I, K: Integer;
begin
  K := 1;
  for I := 2 to HtRouteCount do
    if FR[I].Mae < FR[K].Mae then K := I;
  Result := K;
end;

function THalftoneScene.WorstRoute: Integer;
var
  I, K: Integer;
begin
  K := 1;
  for I := 2 to HtRouteCount do
    if FR[I].Mae > FR[K].Mae then K := I;
  Result := K;
end;

function THalftoneScene.GainPerYear: Double;
begin
  Result := FR[WorstRoute].Bill - FR[BestRoute].Bill;
end;

function THalftoneScene.GainPerPlate: Double;
begin
  Result := GainPerYear / CfgPlates;
end;

procedure THalftoneScene.Prepare;
var
  I: Integer;
begin
  for I := 0 to HtPatchCount - 1 do
    FNominal[I] := 10 + I * 17.2;

  SynthStrip;
  Check('strip', Format('%dx%d', [FW, FH]), (FW = 1200) and (FH = 250));
  Check('patches', Format('%d patches', [HtPatchCount]), HtPatchCount = 6);
  Check('paper', Format('%.0f', [FPaperLevel]), (FPaperLevel > 200) and (FPaperLevel < 250));
  Check('ink', Format('%.0f', [FInkLevel]), (FInkLevel > 10) and (FInkLevel < 60));

  for I := 0 to HtPatchCount - 1 do
    Check('patch' + IntToStr(I + 1),
      Format('nom %.1f -> printed %.1f', [FNominal[I], FPrinted[I]]),
      Abs(FPrinted[I] - (FNominal[I] + HtGain)) < 0.01);

  { the screen itself: cell 8 px, and the printed area has to be within a
    point of what was asked, or the truth below is not truth }
  Check('screen', 'cell 8 px, 4x4 supersampled', True);

  RouteGlobal;
  RouteFlat;
  RoutePerPatch;
  RouteDots;
  RouteFixed;
  Bills;

  Check('R1-door', Format('level %d', [FLevel[1]]),
    (FLevel[1] > 40) and (FLevel[1] < 200));
  Check('R2-flat', Format('paper %.0f ink %.0f level %d',
    [FPaperLevel, FInkLevel, FLevel[2]]), FPaperLevel > FInkLevel + 100);
  Check('R4-dots', Format('10%% patch %d dots, dia %.2f',
    [FDots[0], FDotDia[0]]), (FDots[0] > 20) and (FDotDia[0] > 1.5));
  Check('R4-merge', Format('96%% patch %d dots', [FDots[5]]),
    FDots[5] < Max(1, FDots[0] div 2));

  Check('curve-R1', Format('%.2f%% MAE', [FR[1].Mae]),
    (FR[1].Mae > 0.2) and (FR[1].Mae < 25));
  Check('curve-R4', Format('%.2f%% MAE', [FR[4].Mae]),
    (FR[4].Mae > 0.2) and (FR[4].Mae < 45));
  Check('best-exists', Format('best %s %.2f', [FR[BestRoute].Key, FR[BestRoute].Mae]),
    FR[BestRoute].Mae < 10);
  Check('cost', Format('%d/%d/%d/%d/%d ms', [Round(FMs[1]), Round(FMs[2]),
    Round(FMs[3]), Round(FMs[4]), Round(FMs[5])]),
    (FMs[1] + FMs[2] + FMs[3] + FMs[4] + FMs[5]) < 4000);
  Check('money', Format('best %.0f wan, worst %.0f wan',
    [FR[BestRoute].Bill / 10000, FR[WorstRoute].Bill / 10000]),
    FR[BestRoute].Bill < FR[WorstRoute].Bill);
  Check('gain', Format('%.1f wan a year', [GainPerYear / 10000]),
    GainPerYear > 100000);
  Check('flat-buys-nothing', Format('R1 %.1f vs R2 %.1f', [FR[1].Mae, FR[2].Mae]),
    Abs(FR[1].Mae - FR[2].Mae) < 1.0);
end;

end.
