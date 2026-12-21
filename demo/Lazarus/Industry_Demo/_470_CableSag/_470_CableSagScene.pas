unit _470_CableSagScene;

{

  470 - overhead line sag and clearance.

  Ten spans of a 220 kV line.  The conductor is a fixed ACSR bundle, so what
  changes along the route is span length, tower height and the ground the line
  passes over.  As the conductor heats up the tension drops, the sag grows and
  the clearance to the ground shrinks; one long valley crossing is already under
  the limit at 60 C.  The point of the demo is to show that the span that looks
  fine in winter can be the one that limits the line in summer, and to give the
  number a linesman can act on: how many metres short, and by how much.

  The sag is the usual parabola approximation f = w L^2 / (8 T).  Tension falls
  linearly with temperature from the 20 C value, clipped at 55 percent so the
  model never goes negative.

  Ported to Lazarus/FPC: the unit names lost their System. prefixes and the mode
  is pinned.  The scene is arithmetic over constant tables, so the port produces
  the author's numbers to the last digit - which is what the deterministic and
  tension checks in the self test prove.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math;

const
  SagSpans = 10;
  SagLimitM = 6.500;   { minimum clearance to ground, m }
  SagWarnM = 8.000;    { below this the span is watched }
  SagW = 10.5;         { conductor weight per metre, N/m }
  SagT20 = 26000.0;    { tension at 20 C, N }
  SagThermal = 0.0022; { tension lost per degree above 20 C }
  SagColdT = -10.0;
  SagHotT = 60.0;

type
  TSpan = record
    Id: Integer;
    LenM: Double;
    TwrA: Double;
    TwrB: Double;
    Ground: Double;   { highest ground under the span, m }
    Sag40: Double;
    Sag60: Double;
    Clear60: Double;
    Margin: Double;   { clearance at 60 C minus the limit }
    State: string;
    Note: string;
  end;

  TCableScene = class
  private
    FSpans: array [0 .. SagSpans - 1] of TSpan;
    FReport: TStringList;
    FReady: Boolean;
    FWorst: Integer;
    FFail: Integer;
    FWarn: Integer;
    FVerdict: string;
    FVerdictText: string;
    procedure Build;
    procedure Compute;
    procedure Compose;
    function GetSpan(Index: Integer): TSpan;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function TensionAt(const ATemp: Double): Double;
    function SagAt(Index: Integer; const ATemp: Double): Double;
    function ClearAt(Index: Integer; const ATemp: Double): Double;
    property Span[Index: Integer]: TSpan read GetSpan;
    property Report: TStringList read FReport;
    property WorstSpan: Integer read FWorst;
    property FailCount: Integer read FFail;
    property WarnCount: Integer read FWarn;
    property Verdict: string read FVerdict;
    property VerdictText: string read FVerdictText;
    function TotalLength: Double;
  end;

implementation

constructor TCableScene.Create;
begin
  inherited Create;
  FReport := TStringList.Create;
  FReady := False;
end;

destructor TCableScene.Destroy;
begin
  FReport.Free;
  inherited Destroy;
end;

function TCableScene.TensionAt(const ATemp: Double): Double;
var
  T: Double;
begin
  T := SagT20 * (1 - SagThermal * (ATemp - 20));
  if T < SagT20 * 0.55 then
    T := SagT20 * 0.55;
  Result := T;
end;

function TCableScene.SagAt(Index: Integer; const ATemp: Double): Double;
var
  L: Double;
begin
  L := FSpans[Index].LenM;
  Result := SagW * L * L / (8 * TensionAt(ATemp));
end;

function TCableScene.ClearAt(Index: Integer; const ATemp: Double): Double;
var
  Top: Double;
begin
  Top := Min(FSpans[Index].TwrA, FSpans[Index].TwrB);
  Result := Top - FSpans[Index].Ground - SagAt(Index, ATemp);
end;

procedure TCableScene.Build;
const
  Len: array [0 .. SagSpans - 1] of Double =
    (320, 380, 420, 360, 520, 450, 640, 400, 350, 480);
  TwrA: array [0 .. SagSpans - 1] of Double =
    (32, 30, 28, 30, 28, 27, 26, 30, 31, 29);
  TwrB: array [0 .. SagSpans - 1] of Double =
    (30, 28, 26, 31, 27, 26, 28, 29, 30, 28);
  Grd: array [0 .. SagSpans - 1] of Double =
    (0.8, 1.2, 2.0, 1.0, 4.2, 2.4, 3.2, 1.6, 0.9, 2.2);
  Note: array [0 .. SagSpans - 1] of string =
    ('', '', '', 'uphill span', 'river crossing', '', 'valley crossing - the long one',
     '', '', '');
var
  I: Integer;
begin
  for I := 0 to SagSpans - 1 do
    begin
      FSpans[I].Id := I + 1;
      FSpans[I].LenM := Len[I];
      FSpans[I].TwrA := TwrA[I];
      FSpans[I].TwrB := TwrB[I];
      FSpans[I].Ground := Grd[I];
      FSpans[I].Note := Note[I];
    end;
end;

procedure TCableScene.Compute;
var
  I: Integer;
begin
  FFail := 0;
  FWarn := 0;
  FWorst := 0;
  for I := 0 to SagSpans - 1 do
    begin
      FSpans[I].Sag40 := SagAt(I, 40);
      FSpans[I].Sag60 := SagAt(I, 60);
      FSpans[I].Clear60 := ClearAt(I, 60);
      FSpans[I].Margin := FSpans[I].Clear60 - SagLimitM;
      if FSpans[I].Clear60 < SagLimitM then
        begin
          FSpans[I].State := 'FAIL';
          Inc(FFail);
        end
      else if FSpans[I].Clear60 < SagWarnM then
        begin
          FSpans[I].State := 'WARN';
          Inc(FWarn);
        end
      else
        FSpans[I].State := 'PASS';
      if FSpans[I].Clear60 < FSpans[FWorst].Clear60 then
        FWorst := I;
    end;
  if FSpans[FWorst].Clear60 >= SagLimitM then
    FWorst := 0;   { keep the index meaningful when nothing fails }

  if FFail > 0 then
    begin
      FVerdict := 'RE-TENSION';
      FVerdictText := '第 ' + IntToStr(FSpans[FWorst].Id) + ' 跨在 60 C 已经不够高，' +
        '要么把那一跨的张力重新算，要么中间加一基塔';
    end
  else if FWarn > 0 then
    begin
      FVerdict := 'MONITOR';
      FVerdictText := '没有跨低于限值，但有 ' + IntToStr(FWarn) + ' 跨只剩不到 1.5 m 余量，夏天前要复测';
    end
  else
    begin
      FVerdict := 'PASS';
      FVerdictText := '全部跨在 60 C 仍有 1.5 m 以上余量，按现有张力运行即可';
    end;
end;

function TCableScene.GetSpan(Index: Integer): TSpan;
begin
  Result := FSpans[Index];
end;

function TCableScene.TotalLength: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to SagSpans - 1 do
    Result := Result + FSpans[I].LenM;
end;

procedure TCableScene.Compose;
var
  I: Integer;
begin
  FReport.Clear;
  FReport.Add(Format('470 cable sag  %d spans  %.0f m  limit %.2f m  warn %.2f m',
    [SagSpans, TotalLength, SagLimitM, SagWarnM]));
  FReport.Add(Format('conductor %.1f N/m  T20 %.0f N  thermal %.4f per C', [SagW, SagT20, SagThermal]));
  for I := 0 to SagSpans - 1 do
    with FSpans[I] do
      FReport.Add(Format('span %02d  L %5.0f m  tower %4.1f/%4.1f  ground %4.1f  sag60 %5.2f  clear60 %5.2f  margin %6.2f  %s  %s',
        [Id, LenM, TwrA, TwrB, Ground, Sag60, Clear60, Margin, State, Note]));
  FReport.Add(Format('worst span %d  clear60 %.2f m  margin %.2f m', [FSpans[FWorst].Id, FSpans[FWorst].Clear60, FSpans[FWorst].Margin]));
  FReport.Add(Format('below %d  warn %d  verdict %s  (%s)', [FFail, FWarn, FVerdict, FVerdictText]));
end;

procedure TCableScene.Prepare;
begin
  if FReady then
    Exit;
  Build;
  Compute;
  Compose;
  FReady := True;
end;

end.
