{ 333 - the chart board, rebuilt small.

  The original is a window system: a board is a stack of bands, the chart band
  is a grid of windows, and every window holds any chart type.  Ninety-seven
  pages of that is a library demo; what the business actually asks for is
  three boards a shift leader reads - output, quality, cost - and the drawing
  arithmetic underneath them.

  So this version keeps the shape and drops the catalogue: three boards, four
  windows each, six chart kinds drawn by hand, and every number on screen
  checkable by adding it up.

  The arithmetic that matters here:
    OEE = availability * performance * quality, not an average of the three
    the pareto counts cumulative share, and the 80% line says where to stop
    a waterfall is a running sum, so its last bar must equal the total
    a gauge is one number against a target, and 93.7% is not 100% }

unit _333_ChartBoardScene;

interface

uses
  IndustryDemo.Files,
  System.SysUtils, System.Classes, System.Math;

const
  CbWeeks = 12;
  CbBoardCount = 3;
  CbTargetPerWeek = 1200.0;
  CbDowntimeKinds = 4;
  CbDefectKinds = 5;
  CbCostItems = 5;

type
  TBoardData = record
    Output: array [0 .. CbWeeks - 1] of Double;
    Target: Double;
    Avail, Perf, Qual: Double;
    Oee: Double;
    Downtime: array [0 .. CbDowntimeKinds - 1] of Double;
    DowntimeName: array [0 .. CbDowntimeKinds - 1] of string;
    Load: array [0 .. 2] of Double;
    LoadName: array [0 .. 2] of string;
    LineDefect: array [0 .. 2] of Double;
    Defects: array [0 .. CbDefectKinds - 1] of Double;
    DefectName: array [0 .. CbDefectKinds - 1] of string;
    Pareto: array [0 .. CbDefectKinds - 1] of Double;
    Cost: array [0 .. CbCostItems - 1] of Double;
    CostName: array [0 .. CbCostItems - 1] of string;
    CostTotal: Double;
    Achieve: Double;
    Yield: Double;
  end;

  TChartBoardScene = class
  private
    FD: TBoardData;
    FReport: TStringList;
    FFails: Integer;
    procedure Build;
    procedure AddCheck(const AName: string; const AOk: Boolean;
      const ADetail: string);
    procedure RunChecks;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    property Data: TBoardData read FD;
    function BoardName(const AIdx: Integer): string;
    function Report: string;
    function FailCount: Integer;
    function OutputSum: Double;
    function DowntimeSum: Double;
    function DefectSum: Double;
    function ParetoAt(const AIdx: Integer): Double;
    function CostCum(const AIdx: Integer): Double;
  end;

implementation

procedure TChartBoardScene.Build;
var
  I, J: Integer;
  Tmp: Double;
  Name: string;
begin
  FD.Target := CbTargetPerWeek;
  FD.Output[0] := 1020; FD.Output[1] := 1085; FD.Output[2] := 1140;
  FD.Output[3] := 990;  FD.Output[4] := 1120; FD.Output[5] := 1180;
  FD.Output[6] := 1210; FD.Output[7] := 1160; FD.Output[8] := 1090;
  FD.Output[9] := 1230; FD.Output[10] := 1188; FD.Output[11] := 1075;

  FD.Avail := 0.92;
  FD.Perf := 0.88;
  FD.Qual := 0.97;
  FD.Oee := FD.Avail * FD.Perf * FD.Qual;
  FD.Yield := 0.968;

  FD.DowntimeName[0] := '换型'; FD.Downtime[0] := 320;
  FD.DowntimeName[1] := '缺料'; FD.Downtime[1] := 210;
  FD.DowntimeName[2] := '故障'; FD.Downtime[2] := 150;
  FD.DowntimeName[3] := '待检'; FD.Downtime[3] := 90;

  FD.LoadName[0] := '一线'; FD.Load[0] := 42;
  FD.LoadName[1] := '二线'; FD.Load[1] := 35;
  FD.LoadName[2] := '三线'; FD.Load[2] := 23;
  FD.LineDefect[0] := 8.2; FD.LineDefect[1] := 12.4; FD.LineDefect[2] := 6.1;

  FD.DefectName[0] := '毛刺'; FD.Defects[0] := 46;
  FD.DefectName[1] := '尺寸'; FD.Defects[1] := 31;
  FD.DefectName[2] := '划伤'; FD.Defects[2] := 18;
  FD.DefectName[3] := '漏装'; FD.Defects[3] := 9;
  FD.DefectName[4] := '其他'; FD.Defects[4] := 6;

  { the pareto sorts before it sums: an unsorted pareto is just a bar chart }
  for I := 0 to CbDefectKinds - 2 do
    for J := I + 1 to CbDefectKinds - 1 do
      if FD.Defects[J] > FD.Defects[I] then
        begin
          Tmp := FD.Defects[I];
          FD.Defects[I] := FD.Defects[J];
          FD.Defects[J] := Tmp;
          Name := FD.DefectName[I];
          FD.DefectName[I] := FD.DefectName[J];
          FD.DefectName[J] := Name;
        end;
  Tmp := 0;
  for I := 0 to CbDefectKinds - 1 do
    begin
      Tmp := Tmp + FD.Defects[I];
      FD.Pareto[I] := Tmp;
    end;
  for I := 0 to CbDefectKinds - 1 do
    FD.Pareto[I] := FD.Pareto[I] / Tmp * 100;

  FD.CostName[0] := '材料'; FD.Cost[0] := 12.4;
  FD.CostName[1] := '人工'; FD.Cost[1] := 4.2;
  FD.CostName[2] := '能耗'; FD.Cost[2] := 2.1;
  FD.CostName[3] := '折旧'; FD.Cost[3] := 1.8;
  FD.CostName[4] := '其他'; FD.Cost[4] := 0.9;
  FD.CostTotal := 0;
  for I := 0 to CbCostItems - 1 do
    FD.CostTotal := FD.CostTotal + FD.Cost[I];

  Tmp := 0;
  for I := 0 to CbWeeks - 1 do
    Tmp := Tmp + FD.Output[I];
  FD.Achieve := Tmp / CbWeeks / FD.Target * 100;
end;

constructor TChartBoardScene.Create;
begin
  inherited Create;
  FReport := TStringList.Create;
  Build;
end;

destructor TChartBoardScene.Destroy;
begin
  FReport.Free;
  inherited Destroy;
end;

procedure TChartBoardScene.Prepare;
begin
  RunChecks;
end;

function TChartBoardScene.Report: string;
begin
  Result := FReport.Text;
end;

function TChartBoardScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TChartBoardScene.BoardName(const AIdx: Integer): string;
begin
  case AIdx of
    0: Result := '生产看板';
    1: Result := '质量看板';
    2: Result := '成本看板';
  else
    Result := '';
  end;
end;

function TChartBoardScene.OutputSum: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to CbWeeks - 1 do
    Result := Result + FD.Output[I];
end;

function TChartBoardScene.DowntimeSum: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to CbDowntimeKinds - 1 do
    Result := Result + FD.Downtime[I];
end;

function TChartBoardScene.DefectSum: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to CbDefectKinds - 1 do
    Result := Result + FD.Defects[I];
end;

function TChartBoardScene.ParetoAt(const AIdx: Integer): Double;
begin
  if (AIdx >= 0) and (AIdx < CbDefectKinds) then Result := FD.Pareto[AIdx]
  else Result := 0;
end;

function TChartBoardScene.CostCum(const AIdx: Integer): Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to AIdx do
    if (I >= 0) and (I < CbCostItems) then Result := Result + FD.Cost[I];
end;

procedure TChartBoardScene.AddCheck(const AName: string; const AOk: Boolean;
  const ADetail: string);
begin
  if AOk then
    FReport.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      Inc(FFails);
      FReport.Add('FAIL  ' + AName + '  ' + ADetail);
    end;
end;

procedure TChartBoardScene.RunChecks;
var
  I, Best: Integer;
  LoadSum, Gap: Double;
begin
  AddCheck('weeks', CbWeeks = 12, '12 周产出');
  AddCheck('boards', CbBoardCount = 3, '三块看板：生产 / 质量 / 成本');
  AddCheck('output-sum', Abs(OutputSum - 13488) < 1, FormatFloat('0', OutputSum)
    + ' 件（12 周合计）');

  Best := 0;
  for I := 1 to CbWeeks - 1 do
    if FD.Output[I] > FD.Output[Best] then Best := I;
  AddCheck('best-week', Best = 9, '最高第 ' + IntToStr(Best + 1) + ' 周 '
    + FormatFloat('0', FD.Output[Best]) + ' 件');

  { OEE is a product, not an average: the average of 92/88/97 is 92.3 and that
    number appears on no factory wall }
  AddCheck('oee-is-product', Abs(FD.Oee - FD.Avail * FD.Perf * FD.Qual) < 1e-9,
    FormatFloat('0.0', FD.Oee * 100) + '% = 92% × 88% × 97%');
  AddCheck('oee-not-average', Abs(FD.Oee * 100 - (FD.Avail + FD.Perf + FD.Qual)
    / 3 * 100) > 10, '平均会算出 92.3%，差 '
    + FormatFloat('0.0', (FD.Avail + FD.Perf + FD.Qual) / 3 * 100 - FD.Oee * 100)
    + ' 个点');

  AddCheck('downtime-sum', Abs(DowntimeSum - 770) < 0.01,
    FormatFloat('0', DowntimeSum) + ' 分钟');
  AddCheck('downtime-top', FD.DowntimeName[0] = '换型',
    '换型 320 分钟占 ' + FormatFloat('0', FD.Downtime[0] / DowntimeSum * 100)
    + '%');

  LoadSum := 0;
  for I := 0 to 2 do
    LoadSum := LoadSum + FD.Load[I];
  AddCheck('load-sum-100', Abs(LoadSum - 100) < 0.01,
    FormatFloat('0', LoadSum) + '% 三条线');

  AddCheck('defect-sum', Abs(DefectSum - 110) < 0.01,
    FormatFloat('0', DefectSum) + ' 件不良');
  AddCheck('pareto-sorted', FD.Defects[0] >= FD.Defects[1],
    '毛刺 46 > 尺寸 31');
  AddCheck('pareto-first', Abs(ParetoAt(0) - 41.8) < 0.1,
    '第一类累计 ' + FormatFloat('0.0', ParetoAt(0)) + '%');
  AddCheck('pareto-80', ParetoAt(2) >= 80,
    '前 3 类累计 ' + FormatFloat('0.0', ParetoAt(2)) + '%，过 80% 线就收手');

  AddCheck('line-defect', Abs(FD.LineDefect[1] - 12.4) < 0.01,
    '二线 12.4‰ 越了 10‰ 的线，一线 8.2、三线 6.1');

  AddCheck('cost-total', Abs(FD.CostTotal - 21.4) < 0.01,
    FormatFloat('0.00', FD.CostTotal) + ' 元/件');
  AddCheck('waterfall-closes', Abs(CostCum(CbCostItems - 1) - FD.CostTotal) < 1e-9,
    '瀑布最后一根 = 合计 ' + FormatFloat('0.00', CostCum(CbCostItems - 1)));

  Gap := Abs(FD.Achieve - 93.7);
  AddCheck('achieve', Gap < 0.1, FormatFloat('0.0', FD.Achieve)
    + '% 达成率');
  AddCheck('achieve-not-full', FD.Achieve < 100,
    '离 100% 差 ' + FormatFloat('0', 100 - FD.Achieve) + ' 个点，仪表不能画成满格');
  AddCheck('yield-range', (FD.Yield > 0.9) and (FD.Yield < 1),
    FormatFloat('0.0', FD.Yield * 100) + '% 一次合格率');

  FReport.Insert(0, 'CHECKS=' + IntToStr(FReport.Count) + ' PASS='
    + IntToStr(FReport.Count - FFails) + ' FAIL=' + IntToStr(FFails)
    + ' 演示 _333_Chart_Board');
end;

end.
