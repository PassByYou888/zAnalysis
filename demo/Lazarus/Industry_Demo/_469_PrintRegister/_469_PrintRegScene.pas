unit _469_PrintRegScene;

{

  469 - four colour offset register.

  One press run: 24 sheets, four plates (C M Y K).  K is the reference plate,
  so every C/M/Y mark is read against the K cross at the same sheet position.
  What the demo is about is the difference between "the average offset is
  small" and "the plate is stable": a plate can sit close to zero and still
  keep walking, and a plate can keep walking and still pass a single sheet.

  The numbers here are generated, not photographed: a fixed seed builds the
  sheet to sheet scatter, a slow creep on C, and one sheet where M is nudged
  by a plate bump.  Everything the window shows is measured from those samples
  by the same code that writes the report, so there is one source of truth.

  Units: millimetres, 1 px on the mark reader = 0.05 mm.  Tolerance +-0.100 mm
  on each axis, watch band at +-0.050 mm.

  Ported to Lazarus/FPC: the unit names lost their System. prefixes and the mode
  is pinned, nothing else.  The scene is pure arithmetic and one LCG, so the
  port's numbers are the author's numbers to the last digit - which is what the
  deterministic check in the self test proves.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math;

const
  RegColours = 4;
  RegSheets = 24;
  RegTolMm = 0.100;
  RegWarnMm = 0.050;
  RegCreepMm = 0.0009;     { C walks this much per sheet, plate creep }
  RegNoiseMm = 0.030;      { sheet to sheet scatter, one sigma, per axis }
  RegBumpSheet = 17;       { the sheet where M takes a plate bump }
  RegBumpMm = 0.115;

type
  TRegColour = record
    Code: string;
    Name: string;
    Dx: array of Double;
    Dy: array of Double;
    MeanX: Double;
    MeanY: Double;
    Mag: Double;
    Sd: Double;
    Cpk: Double;
    Over: Integer;
    TrendX: Double;        { least squares slope over sheet number, mm/sheet }
  end;

  TRegScene = class
  private
    FSeed: Cardinal;
    FColours: array [0 .. RegColours - 1] of TRegColour;
    FReady: Boolean;
    FOver: Integer;
    FOverRate: Double;
    FWorst: Integer;
    FWorstCpk: Double;
    FDriftAngle: Double;
    FDriftMag: Double;
    FSheetOver: array of Integer;
    FReport: TStringList;
    function NextUnit: Double;
    function NextGauss: Double;
    procedure Build;
    procedure Measure;
    procedure Compose;
    function GetColour(const AIndex: Integer): TRegColour;
    function GetSheetOver(const AIndex: Integer): Integer;
    function VerdictCode: string;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Report: string;
    function VerdictText: string;
    function Advise: string;
    property Colour[const AIndex: Integer]: TRegColour read GetColour;
    property SheetOver[const AIndex: Integer]: Integer read GetSheetOver;
    property Samples: Integer read FOver;
    property OverCount: Integer read FOver;
    property OverRate: Double read FOverRate;
    property WorstIndex: Integer read FWorst;
    property WorstCpk: Double read FWorstCpk;
    property DriftAngle: Double read FDriftAngle;
    property DriftMag: Double read FDriftMag;
    property Verdict: string read VerdictCode;
    property Ready: Boolean read FReady;
  end;

implementation

{ ------------------------------------------------------------------ numbers }

constructor TRegScene.Create;
begin
  inherited Create;
  FSeed := 366153038;   { the seed literal folded into a cardinal }
  FReport := TStringList.Create;
  FReady := False;
end;

destructor TRegScene.Destroy;
begin
  FReport.Free;
  inherited Destroy;
end;

function TRegScene.NextUnit: Double;
begin
  { LCG, fixed seed: the same run every launch, so a screenshot and a selftest
    can never disagree }
  FSeed := Cardinal(Int64(FSeed) * 1103515245 + 12345);
  Result := (FSeed and $7FFFFFFF) / 2147483647.0;
end;

function TRegScene.NextGauss: Double;
var
  U1, U2: Double;
begin
  { Box-Muller, one value per call; U1 is pushed away from zero }
  U1 := Max(1E-9, NextUnit);
  U2 := NextUnit;
  Result := Sqrt(-2 * Ln(U1)) * Cos(2 * Pi * U2);
end;

procedure TRegScene.Build;
const
  Code: array [0 .. RegColours - 1] of string = ('C', 'M', 'Y', 'K');
  Name: array [0 .. RegColours - 1] of string = ('青 C', '品红 M', '黄 Y', '黑 K');
  { the standing offset of each plate, mm; K is the reference and sits at 0 }
  BaseX: array [0 .. RegColours - 1] of Double = (0.020, 0.012, 0.026, 0.000);
  BaseY: array [0 .. RegColours - 1] of Double = (0.008, 0.014, 0.002, 0.000);
var
  I, S: Integer;
  Creep: Double;
  Bump: Double;
begin
  for I := 0 to RegColours - 1 do
    begin
      FColours[I].Code := Code[I];
      FColours[I].Name := Name[I];
      SetLength(FColours[I].Dx, RegSheets);
      SetLength(FColours[I].Dy, RegSheets);
      for S := 0 to RegSheets - 1 do
        begin
          Creep := 0;
          if I = 0 then
            Creep := RegCreepMm * S;
          Bump := 0;
          if (I = 1) and (S = RegBumpSheet) then
            Bump := RegBumpMm;
          FColours[I].Dx[S] := BaseX[I] + Creep + RegNoiseMm * NextGauss;
          FColours[I].Dy[S] := BaseY[I] + Bump + RegNoiseMm * NextGauss;
          if I = 3 then
            begin
              { the reference plate is not perfect either, but its own error is
                what the others are read against; keep it small and symmetric }
              FColours[I].Dx[S] := 0.004 * NextGauss;
              FColours[I].Dy[S] := 0.004 * NextGauss;
            end;
        end;
    end;
  SetLength(FSheetOver, RegSheets);
end;

procedure TRegScene.Measure;
var
  I, S, N: Integer;
  SumX, SumY, SumXX, SdX, SdY, Sxy, CpkX, CpkY, V: Double;
begin
  FOver := 0;
  for S := 0 to RegSheets - 1 do
    FSheetOver[S] := 0;

  for I := 0 to RegColours - 1 do
    with FColours[I] do
      begin
        SumX := 0;
        SumY := 0;
        Over := 0;
        N := Length(Dx);
        for S := 0 to N - 1 do
          begin
            SumX := SumX + Dx[S];
            SumY := SumY + Dy[S];
          end;
        MeanX := SumX / N;
        MeanY := SumY / N;
        Mag := Hypot(MeanX, MeanY);

        SdX := 0;
        SdY := 0;
        for S := 0 to N - 1 do
          begin
            SdX := SdX + Sqr(Dx[S] - MeanX);
            SdY := SdY + Sqr(Dy[S] - MeanY);
          end;
        if N > 1 then
          begin
            SdX := Sqrt(SdX / (N - 1));
            SdY := Sqrt(SdY / (N - 1));
          end;
        Sd := Sqrt((Sqr(SdX) + Sqr(SdY)) / 2);

        CpkX := (RegTolMm - Abs(MeanX)) / Max(1E-9, 3 * SdX);
        CpkY := (RegTolMm - Abs(MeanY)) / Max(1E-9, 3 * SdY);
        Cpk := Min(CpkX, CpkY);

        { least squares slope of x over sheet number: the creep, mm per sheet }
        SumXX := 0;
        Sxy := 0;
        V := (N - 1) / 2;
        for S := 0 to N - 1 do
          begin
            SumXX := SumXX + Sqr(S - V);
            Sxy := Sxy + (S - V) * (Dx[S] - MeanX);
          end;
        if SumXX > 0 then
          TrendX := Sxy / SumXX
        else
          TrendX := 0;

        if I < 3 then
          for S := 0 to N - 1 do
            begin
              if (Abs(Dx[S]) > RegTolMm) or (Abs(Dy[S]) > RegTolMm) then
                begin
                  Inc(Over);
                  Inc(FOver);
                  Inc(FSheetOver[S]);
                end;
            end;
      end;

  if FOver > 0 then
    FOverRate := FOver / (RegSheets * 3)
  else
    FOverRate := 0;

  FWorst := 0;
  FWorstCpk := FColours[0].Cpk;
  for I := 1 to 2 do
    if FColours[I].Cpk < FWorstCpk then
      begin
        FWorst := I;
        FWorstCpk := FColours[I].Cpk;
      end;

  { the drift is the mean of the three working plates: one arrow the pressman
    can act on, instead of three numbers }
  SumX := 0;
  SumY := 0;
  for I := 0 to 2 do
    begin
      SumX := SumX + FColours[I].MeanX;
      SumY := SumY + FColours[I].MeanY;
    end;
  SumX := SumX / 3;
  SumY := SumY / 3;
  FDriftMag := Hypot(SumX, SumY);
  FDriftAngle := ArcTan2(SumY, SumX) * 180 / Pi;
end;

procedure TRegScene.Compose;
var
  I: Integer;
begin
  FReport.Clear;
  FReport.Add(Format('469 print register  %d sheets x %d colours  tol +-%.3f mm  1 px = 0.05 mm',
    [RegSheets, RegColours, RegTolMm]));
  for I := 0 to RegColours - 1 do
    with FColours[I] do
      FReport.Add(Format('colour %s  mean %.3f %.3f  mag %.3f  sd %.3f  cpk %.2f  over %d/%d  slope %.4f',
        [Code, MeanX, MeanY, Mag, Sd, Cpk, Over, RegSheets, TrendX]));
  FReport.Add(Format('worst %s  cpk %.2f  over %d/%d',
    [FColours[FWorst].Code, FWorstCpk, FColours[FWorst].Over, RegSheets]));
  FReport.Add(Format('drift  angle %.1f deg  mag %.3f mm', [FDriftAngle, FDriftMag]));
  FReport.Add(Format('verdict %s  (%s)', [VerdictCode, VerdictText]));
end;

procedure TRegScene.Prepare;
begin
  if FReady then
    Exit;
  Build;
  Measure;
  Compose;
  FReady := True;
end;

function TRegScene.Report: string;
begin
  Result := FReport.Text;
end;

function TRegScene.VerdictCode: string;
begin
  if FWorstCpk >= 1.33 then
    Result := 'STABLE'
  else if FWorstCpk >= 1.00 then
    Result := 'WATCH'
  else
    Result := 'ADJUST';
end;

function TRegScene.VerdictText: string;
begin
  if FWorstCpk >= 1.33 then
    Result := '四块版都在公差里，且余量够，可以继续跑'
  else if FWorstCpk >= 1.00 then
    Result := '还能跑，但余量只剩一点，下一批要盯'
  else
    Result := '最差那块版的余量已经吃掉，再跑就是批量报废';
end;

function TRegScene.Advise: string;
begin
  Result := Format('%s 版：均值 %.3f / %.3f mm，超差 %d/%d 张；',
    [FColours[FWorst].Code, FColours[FWorst].MeanX, FColours[FWorst].MeanY,
     FColours[FWorst].Over, RegSheets]);
  if Abs(FColours[0].TrendX) > 0.0004 then
    Result := Result + Format('C 版在爬（%.4f mm/张），先查版夹和橡皮布；', [FColours[0].TrendX])
  else
    Result := Result + '没有明显爬版，先看供墨和水辊；';
  Result := Result + Format('整体漂移 %.1f°、%.3f mm，按这个方向回调一个基准。',
    [FDriftAngle, FDriftMag]);
end;

function TRegScene.GetColour(const AIndex: Integer): TRegColour;
begin
  Result := FColours[AIndex];
end;

function TRegScene.GetSheetOver(const AIndex: Integer): Integer;
begin
  if (AIndex >= 0) and (AIndex < Length(FSheetOver)) then
    Result := FSheetOver[AIndex]
  else
    Result := 0;
end;

end.
