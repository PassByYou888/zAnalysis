{ 335 - where the shrinkage comes from, and which line to cut first.

  Ported from S:\Industry_Demo\_335_FreshWaste\_335_FreshScene.pas.

  A twelve store fresh-food chain loses 6.8 percent, which is 21.76 wan yuan a
  month.  That single number cannot be acted on.  Split it into five faults,
  attach a reachability factor to each, and two rankings appear that disagree:

    the biggest line item is ordering too much  7.40 wan, but only 50% reachable
    the one to fix first is the markdown that never happens  5.88 wan, 75%
    reachable, 4.41 wan back, one day to pay back

  Money decides the first ranking; money times reach decides the second, and
  only the second one is an action list.  After all five the chain lands on
  3.13 percent, just under the 3.20 a well run chain manages.

  Port notes:
    * console safe: no LCL unit, so a probe can drive the stats headless;
    * the two orders are a hand written exchange sort, not `TStringList.Sort`,
      which reaches the locale API and dies inside an LCL process;
    * `TFwItem` carries strings, so `Item()` returns a copy - the source relies
      on that copy too. }

unit _335_FreshScene;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes;

const
  FwKinds = 5;
  FwLossYuan = 21.76;
  FwRatePct = 6.8;
  FwGoodRatePct = 3.2;

type
  TFwItem = record
    Name: string;
    Amount: Double;
    Reach: Double;
    Recover: Double;
    PaybackDays: Integer;
    Why: string;
  end;

  TFreshScene = class
  private
    FItems: array [0 .. FwKinds - 1] of TFwItem;
    FOrderByAmount: array [0 .. FwKinds - 1] of Integer;
    FOrderByRecover: array [0 .. FwKinds - 1] of Integer;
    FRecoverSum, FLeftYuan, FLeftRate, FAnnualSave, FSales: Double;
    FReport: TStringList;
    FFails: Integer;
    procedure Build;
    procedure SortOrders;
    procedure AddCheck(const AName: string; const AOk: Boolean;
      const ADetail: string);
    procedure RunChecks;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Item(const AIdx: Integer): TFwItem;
    function ByAmount(const ARank: Integer): Integer;
    function ByRecover(const ARank: Integer): Integer;
    function RecoverSum: Double;
    function LeftYuan: Double;
    function LeftRate: Double;
    function AnnualSave: Double;
    function SalesYuan: Double;
    function FirstAction: Integer;
    function Report: string;
    function FailCount: Integer;
  end;

implementation

constructor TFreshScene.Create;
begin
  inherited Create;
  FReport := TStringList.Create;
  Build;
  { the first sort runs before any Recover is computed, so the recover order is
    still the identity here - Prepare sorts again once the money exists }
  SortOrders;
end;

destructor TFreshScene.Destroy;
begin
  FReport.Free;
  inherited Destroy;
end;

procedure TFreshScene.Build;
begin
  FItems[0].Name := '订货过多';
  FItems[0].Amount := 7.40;
  FItems[0].Reach := 0.50;
  FItems[0].PaybackDays := 21;
  FItems[0].Why := '靠改订货模型，两周才见效';

  FItems[1].Name := '该降未降';
  FItems[1].Amount := 5.88;
  FItems[1].Reach := 0.75;
  FItems[1].PaybackDays := 1;
  FItems[1].Why := '临期不改价，全靠报损；改价当天生效';

  FItems[2].Name := '收货把关';
  FItems[2].Amount := 3.10;
  FItems[2].Reach := 0.60;
  FItems[2].PaybackDays := 7;
  FItems[2].Why := '验收标准写在纸上，没写在收货口';

  FItems[3].Name := '陈列损伤';
  FItems[3].Amount := 2.90;
  FItems[3].Reach := 0.40;
  FItems[3].PaybackDays := 30;
  FItems[3].Why := '堆头压伤，靠陈列规范，慢';

  FItems[4].Name := '盘点误差';
  FItems[4].Amount := 2.48;
  FItems[4].Reach := 0.25;
  FItems[4].PaybackDays := 45;
  FItems[4].Why := '一半是账面问题，不是真损耗';
end;

procedure TFreshScene.SortOrders;
var
  I, J, T: Integer;
begin
  for I := 0 to FwKinds - 1 do
    begin
      FOrderByAmount[I] := I;
      FOrderByRecover[I] := I;
    end;
  { an exchange sort on two different keys at once: the pairs stay independent,
    which is what makes the crossing visible in the slope chart }
  for I := 0 to FwKinds - 2 do
    for J := I + 1 to FwKinds - 1 do
      begin
        if FItems[FOrderByAmount[J]].Amount > FItems[FOrderByAmount[I]].Amount then
          begin
            T := FOrderByAmount[I];
            FOrderByAmount[I] := FOrderByAmount[J];
            FOrderByAmount[J] := T;
          end;
        if FItems[FOrderByRecover[J]].Recover > FItems[FOrderByRecover[I]].Recover then
          begin
            T := FOrderByRecover[I];
            FOrderByRecover[I] := FOrderByRecover[J];
            FOrderByRecover[J] := T;
          end;
      end;
end;

procedure TFreshScene.Prepare;
var
  I: Integer;
begin
  FRecoverSum := 0;
  for I := 0 to FwKinds - 1 do
    begin
      FItems[I].Recover := FItems[I].Amount * FItems[I].Reach;
      FRecoverSum := FRecoverSum + FItems[I].Recover;
    end;
  FLeftYuan := FwLossYuan - FRecoverSum;
  { 6.8 percent of what? the loss divided by the rate gives the sales base,
    and that base is what makes 3.13 percent a comparable number }
  FSales := FwLossYuan / (FwRatePct / 100);
  FLeftRate := FLeftYuan / FSales * 100;
  FAnnualSave := FRecoverSum * 12;
  SortOrders;
  RunChecks;
end;

function TFreshScene.Item(const AIdx: Integer): TFwItem;
begin
  { the record carries managed strings, so the empty answer is spelled out
    field by field instead of trusting a default }
  if (AIdx >= 0) and (AIdx < FwKinds) then Result := FItems[AIdx]
  else
    begin
      Result.Name := '';
      Result.Amount := 0;
      Result.Reach := 0;
      Result.Recover := 0;
      Result.PaybackDays := 0;
      Result.Why := '';
    end;
end;

function TFreshScene.ByAmount(const ARank: Integer): Integer;
begin
  if (ARank >= 0) and (ARank < FwKinds) then Result := FOrderByAmount[ARank]
  else Result := -1;
end;

function TFreshScene.ByRecover(const ARank: Integer): Integer;
begin
  if (ARank >= 0) and (ARank < FwKinds) then Result := FOrderByRecover[ARank]
  else Result := -1;
end;

function TFreshScene.RecoverSum: Double;
begin
  Result := FRecoverSum;
end;

function TFreshScene.LeftYuan: Double;
begin
  Result := FLeftYuan;
end;

function TFreshScene.LeftRate: Double;
begin
  Result := FLeftRate;
end;

function TFreshScene.AnnualSave: Double;
begin
  Result := FAnnualSave;
end;

function TFreshScene.SalesYuan: Double;
begin
  Result := FSales;
end;

function TFreshScene.FirstAction: Integer;
begin
  Result := FOrderByRecover[0];
end;

procedure TFreshScene.AddCheck(const AName: string; const AOk: Boolean;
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

procedure TFreshScene.RunChecks;
var
  Sum: Double;
  I: Integer;
begin
  Sum := 0;
  for I := 0 to FwKinds - 1 do
    Sum := Sum + FItems[I].Amount;
  AddCheck('five-lines', FwKinds = 5, '五类损失');
  AddCheck('amount-sums', Abs(Sum - FwLossYuan) < 0.005,
    FormatFloat('0.00', Sum) + ' 万 = 21.76 万');
  AddCheck('global-rate', Abs(FwRatePct - 6.8) < 1e-9, '全链 6.8%');
  AddCheck('sales-base', Abs(FSales - 320) < 0.5,
    FormatFloat('0', FSales) + ' 万销售额，由 21.76 / 6.8% 反算');

  AddCheck('recover-formula',
    Abs(FItems[1].Recover - FItems[1].Amount * FItems[1].Reach) < 1e-9,
    '5.88 × 75% = ' + FormatFloat('0.00', FItems[1].Recover) + ' 万');
  AddCheck('recover-sum', Abs(FRecoverSum - 11.75) < 0.01,
    FormatFloat('0.00', FRecoverSum) + ' 万可回收');

  { the two rankings disagree, and that is the whole point }
  AddCheck('rank-flip', FOrderByAmount[0] <> FOrderByRecover[0],
    '金额第一是 ' + FItems[FOrderByAmount[0]].Name + '，回收第一是 '
    + FItems[FOrderByRecover[0]].Name);
  AddCheck('first-action-is-markdown', FItems[FOrderByRecover[0]].Name = '该降未降',
    '先做改价：' + FItems[FOrderByRecover[0]].Why);
  AddCheck('biggest-is-order', FItems[FOrderByAmount[0]].Name = '订货过多',
    '7.40 万最大，但只有 50% 够得着');

  AddCheck('left-rate', Abs(FLeftRate - 3.13) < 0.02,
    FormatFloat('0.00', FLeftRate) + '% 收尾');
  AddCheck('under-good-line', FLeftRate < FwGoodRatePct,
    '低于良性线 ' + FormatFloat('0.0', FwGoodRatePct) + '%');
  AddCheck('annual-save', Abs(FAnnualSave - 141.0) < 1.0,
    FormatFloat('0.0', FAnnualSave) + ' 万/年');

  AddCheck('payback-markdown', FItems[1].PaybackDays = 1,
    '改价一天回本，这是它排第一的第二条理由');

  FReport.Insert(0, 'CHECKS=' + IntToStr(FReport.Count) + ' PASS='
    + IntToStr(FReport.Count - FFails) + ' FAIL=' + IntToStr(FFails)
    + ' 演示 _335_FreshWaste');
end;

function TFreshScene.Report: string;
begin
  Result := FReport.Text;
end;

function TFreshScene.FailCount: Integer;
begin
  Result := FFails;
end;

end.
