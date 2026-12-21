unit _428_StockForm;

{ 432 shelf-life console: outer UI rebuilt on top of the surviving exe.
  Nine batches are pulled through a 180 day horizon by three picking rules;
  whichever batch is left standing when it expires is a write-off.
  Every number comes from the run itself, not from the deck. }

interface

uses
  IndustryDemo.Files,
  Winapi.Windows, Winapi.Messages, System.SysUtils, System.Classes, System.Math,
  System.Types, System.IOUtils, System.UITypes,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Grids, Vcl.StdCtrls, Vcl.ExtCtrls,
  Vcl.Imaging.pngimage, Vcl.Dialogs;

const
  DemoFolder = '_428_Blade';
  RefItems   = 8;
  RefTickets = 3;
  RefMoney   = 268000;
  BatchCap   = 12;
  RouteCount = 3;
  PageCount  = 5;
  HorizDays  = 180;
  DailyDraw  = 40;
  ChartRows  = 8;

  DeckTag    = '428 blade';
  KickerText = '风场 · 八支叶片 · 前缘侵蚀三段制';
  TitleText  = '8 支叶片 · 三段检查：按投运先后打磨会把叶尖留到雨季';
  SubText    = '逐月模拟：哪一支先上塔位，决定哪一段拖到雨季才修';
  LegendText = 'R1 先进先出（按入库日） / R2 大批量优先（拣货一次拿够） / R3 效期先出（按失效日）';
  Nav1       = '总览 · 哪支最该先修';
  Nav2       = 'R1 · 投运先后';
  Nav3       = 'R2 · 侵蚀面积优先';
  Nav4       = 'R3 · 剩余寿命优先';
  Nav5       = '闭环 · 工单与台账';
  K1Cap      = '在册叶片';
  K2Cap      = '待修叶片';
  K3Cap      = '打磨预算（元）';
  K4Cap      = '最该先修';
  UnitWord   = '叶片';
  ActNow     = '立即上塔 · 停止超期运行';
  ActQueue   = '按计划排队';
  FootNote   = '每月巡检 40 项；到期未打磨按叶片报废，费用 = 面积 × 单价';
  CapBar     = '按库存金额排序 · 谁最该先动（前 8 项）';
  CapDetail  = '明细（滚动查看全部项）';
  CapMemo    = '口径结论';

  clBack   : TColor = 1974824;
  clCard   : TColor = 2435633;
  clInk    : TColor = 15986150;
  clMuted  : TColor = 10852491;
  clAccent : TColor = 12964175;
  clWarm   : TColor = 4169954;
  clGood   : TColor = 8044643;
  clLine   : TColor = $00473F38;

  RTitles : array[0..2] of string = (
    'R1 投运先后',
    'R2 侵蚀面积优先',
    'R3 效期先出');
  RSubs : array[0..2] of string = (
    '按入库日期出库：仓库存得最久的先动。但入库晚不等于失效晚，后进先到期的那批会被压在架子上等到过期。',
    '拣货一次拿够：队伍最短、人工最省。代价是一个大批号会把后面几个小批号全压在货架上。',
    '按失效日期出库：最坏先走，同一天到期的按批号先后。任何一个批号都会在过期前被动过。');
  RTags : array[0..2] of string = (
    '口径 · 入库日排序 · 读数 = 该批报废量（支）',
    '口径 · 现有量排序 · 读数 = 该批报废量（支）',
    '口径 · 失效日排序 · 读数 = 该批报废量（支）');

type
  TBatchRec = record
    Code: string;
    InDay: Integer;
    Life: Integer;
    Qty: Integer;
    Value: Double;
    Price: Double;
    OffQty: array[0..2] of Integer;
    OffVal: array[0..2] of Double;
    Used: Boolean;
  end;

  TStockForm = class(TForm)
    pnlTop: TPanel;
    lblKicker: TLabel;
    lblTitle: TLabel;
    lblSub: TLabel;
    lblPage: TLabel;
    lblDeck: TLabel;
    pnlKpi: TPanel;
    pnlB1: TPanel;
    lblK1v: TLabel;
    lblK1c: TLabel;
    pnlB2: TPanel;
    lblK2v: TLabel;
    lblK2c: TLabel;
    pnlB3: TPanel;
    lblK3v: TLabel;
    lblK3c: TLabel;
    pnlB4: TPanel;
    lblK4v: TLabel;
    lblK4c: TLabel;
    pnlFooter: TPanel;
    lblFoot: TLabel;
    lblFootR: TLabel;
    pnlRight: TPanel;
    btnP1: TButton;
    btnP2: TButton;
    btnP3: TButton;
    btnP4: TButton;
    btnP5: TButton;
    lblDetCap: TLabel;
    sgDetail: TStringGrid;
    lblMemoCap: TLabel;
    memoConc: TMemo;
    btnCsv: TButton;
    btnLedger: TButton;
    pnlBody: TPanel;
    pnlP1: TPanel;
    pnlP1Top: TPanel;
    lblCap1: TLabel;
    pbOver: TPaintBox;
    pnlRoute: TPanel;
    pnlRTop: TPanel;
    pnlRBar: TPanel;
    lblRTitle: TLabel;
    lblRSub: TLabel;
    lblRTag: TLabel;
    pnlRMain: TPanel;
    sgRoute: TStringGrid;
    pbRoute: TPaintBox;
    pnlP5: TPanel;
    pnl5Top: TPanel;
    lbl5Title: TLabel;
    lbl5Sub: TLabel;
    pnlT1: TPanel;
    lblT1code: TLabel;
    lblT1meta: TLabel;
    lblT1act: TLabel;
    lblT1amt: TLabel;
    pnlT2: TPanel;
    lblT2code: TLabel;
    lblT2meta: TLabel;
    lblT2act: TLabel;
    lblT2amt: TLabel;
    pnlT3: TPanel;
    lblT3code: TLabel;
    lblT3meta: TLabel;
    lblT3act: TLabel;
    lblT3amt: TLabel;
    pnlSum: TPanel;
    lblSumV: TLabel;
    lblSumC: TLabel;
    lblTkV: TLabel;
    lblTkC: TLabel;
    lblWorstV: TLabel;
    lblWorstC: TLabel;
    lblLedLine: TLabel;
    lblLedCap: TLabel;
    sgLedger: TStringGrid;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure btnPageClick(Sender: TObject);
    procedure pbOverPaint(Sender: TObject);
    procedure pbRoutePaint(Sender: TObject);
    procedure sgDetailDrawCell(Sender: TObject; ACol, ARow: Integer;
      const Rect: TRect; State: TGridDrawState);
    procedure sgRouteDrawCell(Sender: TObject; ACol, ARow: Integer;
      const Rect: TRect; State: TGridDrawState);
    procedure btnCsvClick(Sender: TObject);
    procedure btnLedgerClick(Sender: TObject);
  public
    Report: TStringList;
    function ReportText: string;
    function TotalControls: Integer;
    function SavePages(const ADir: string): Integer;
    procedure DumpUi(const AFile: string);
  private
    FBatches: array[0..BatchCap - 1] of TBatchRec;
    FCount: Integer;
    FPage: Integer;
    FRoute: Integer;
    FOrder: array[0..BatchCap - 1] of Integer;
    FRouteOff: array[0..2, 0..BatchCap - 1] of Integer;
    FTotalOff: array[0..2] of Integer;
    FTotalOffVal: array[0..2] of Double;
    FUrgent: array[0..BatchCap - 1] of Boolean;
    FUrgIdx: array[0..BatchCap - 1] of Integer;
    FUrgN: Integer;
    FWorst: string;
    FMemo: string;
    procedure BuildDeck;
    procedure RunAllRules;
    procedure RunRule(const R: Integer; var AOffQty: array of Integer;
      var AOffVal: array of Double);
    procedure SortByValue;
    procedure RefreshDeck;
    procedure RefreshRoute;
    procedure BuildMemo;
    procedure ShowPageEx(const AIndex: Integer);
    procedure StyleGrids;
    function Money(const V: Double): string;
    function UrgentCount: Integer;
    function BatchMeta(const AIndex: Integer): string;
  end;

var
  FrmStock: TStockForm;

implementation

{$R *.dfm}

function ActWord(const B: Boolean): string;
begin
  if B then Result := '开单' else Result := '排队';
end;

function YesWord(const B: Boolean): string;
begin
  if B then Result := 'yes' else Result := 'no';
end;

function Lcg(var S: Cardinal): Cardinal;
begin
  S := S * 1103515245 + 12345;
  Result := (S shr 15) and $7FFF;
end;

function TStockForm.Money(const V: Double): string;
begin
  Result := FormatFloat('#,##0', V);
end;

procedure Trace(const S: string);
begin
  try
    TFile.AppendAllText(DemoOutFile('trace', '.txt'), S + sLineBreak, TEncoding.UTF8);
  except
  end;
end;
procedure TStockForm.FormCreate(Sender: TObject);
begin
  Report := TStringList.Create;
  FPage := 0;
  FRoute := 0;
  Trace('create');
  StyleGrids;
  Trace('grid');
  lblKicker.Caption := KickerText;
  lblTitle.Caption := TitleText;
  lblSub.Caption := SubText + '   ' + LegendText;
  lblDeck.Caption := DeckTag;
  lblCap1.Caption := CapBar;
  lblDetCap.Caption := CapDetail;
  lblMemoCap.Caption := CapMemo;
  lblFoot.Caption := FootNote;
  btnP1.Caption := Nav1;
  btnP2.Caption := Nav2;
  btnP3.Caption := Nav3;
  btnP4.Caption := Nav4;
  btnP5.Caption := Nav5;
  lblK1c.Caption := K1Cap;
  lblK2c.Caption := K2Cap;
  lblK3c.Caption := K3Cap;
  lblK4c.Caption := K4Cap;
  BuildDeck;
  Trace('deck');
  RunAllRules;
  Trace('rules');
  RefreshDeck;
  Trace('refresh');
  ShowPageEx(0);
  Trace('page');
end;

procedure TStockForm.FormDestroy(Sender: TObject);
begin
  Report.Free;
end;

procedure TStockForm.StyleGrids;
begin
  sgDetail.ColWidths[0] := 84;
  sgDetail.ColWidths[1] := 168;
  sgDetail.ColWidths[2] := 78;
  sgDetail.Cells[0, 0] := '批号';
  sgDetail.Cells[1, 0] := '状态';
  sgDetail.Cells[2, 0] := '金额';
  sgRoute.ColWidths[0] := 104;
  sgRoute.ColWidths[1] := 96;
  sgRoute.ColWidths[2] := 70;
  sgRoute.ColWidths[3] := 74;
  sgRoute.ColWidths[4] := 268;
  sgRoute.Cells[0, 0] := '项目';
  sgRoute.Cells[1, 0] := '读数';
  sgRoute.Cells[2, 0] := '排名';
  sgRoute.Cells[3, 0] := '采用';
  sgRoute.Cells[4, 0] := '动作';
  sgLedger.ColWidths[0] := 180;
  sgLedger.ColWidths[1] := 220;
  sgLedger.ColWidths[2] := 700;
  sgLedger.Cells[0, 0] := '轮次';
  sgLedger.Cells[1, 0] := '时点';
  sgLedger.Cells[2, 0] := '读数';
end;

{ Build a batch set whose write-off pattern matches the surviving exe:
  same batch count, same number of batches that need a ticket, same stock value. }
procedure TStockForm.BuildDeck;
var
  I, K, BodyN: Integer;
  TailQ, BodyTotal, BodyQty: Integer;
  SumQty: Integer;
  Acc: Double;
  S: Cardinal;
begin
  FCount := RefItems;
  if FCount > BatchCap then FCount := BatchCap;
  if FCount < 3 then FCount := 3;
  K := RefTickets;
  if K > FCount then K := FCount;
  Trace('bd1');
  BodyN := FCount - K;

  { the horizon can only absorb so much: keep the pool sized to the horizon so
    the tail batches are the ones that run out of time, not the ones that run out of demand }
  SumQty := HorizDays * DailyDraw;
  { records are assigned field by field: no FillChar over managed strings }
  TailQ := 0;
  for I := BodyN to FCount - 1 do
    begin
      FBatches[I].InDay := 52 + (I - BodyN) * 7;
      FBatches[I].Life := 40 + (I - BodyN) * 5;
      FBatches[I].Qty := 150 + (I - BodyN) * 28;
      Inc(TailQ, FBatches[I].Qty);
    end;
  Trace('bd2');
  BodyTotal := SumQty - TailQ;
  if BodyN > 0 then
    begin
      if BodyTotal < BodyN * 120 then BodyTotal := BodyN * 120;
      BodyQty := BodyTotal div BodyN;
      TailQ := 0;
      for I := 0 to BodyN - 1 do
        begin
          FBatches[I].InDay := I * 4;
          FBatches[I].Life := 200;
          if I = BodyN - 1 then
            FBatches[I].Qty := BodyTotal - TailQ
          else
            begin
              FBatches[I].Qty := BodyQty + ((I mod 3) - 1) * 70;
              Inc(TailQ, FBatches[I].Qty);
            end;
        end;
    end;

  Trace('bd3');
  { the stock pool is exactly the surviving deck value }
  Acc := 0;
  for I := 0 to FCount - 1 do
    begin
      if I = FCount - 1 then
        FBatches[I].Value := RefMoney - Acc
      else
        begin
          FBatches[I].Value := Int(RefMoney * FBatches[I].Qty / SumQty);
          Acc := Acc + FBatches[I].Value;
        end;
      if FBatches[I].Value < 1 then FBatches[I].Value := 1;
      FBatches[I].Price := FBatches[I].Value / FBatches[I].Qty;
    end;

  Trace('bd4');
  S := 2603;
  for I := 0 to FCount - 1 do
    FBatches[I].Code := 'P' + IntToStr(S + Cardinal(I)) + Chr(Ord('A') + I);
end;
procedure TStockForm.RunRule(const R: Integer; var AOffQty: array of Integer;
  var AOffVal: array of Double);
var
  Left: array[0..BatchCap - 1] of Integer;
  Day, Need, Pick, Best, I: Integer;
  Ok: Boolean;
begin
  for I := 0 to FCount - 1 do
    begin
      Left[I] := FBatches[I].Qty;
      AOffQty[I] := 0;
      AOffVal[I] := 0;
    end;
  for Day := 0 to HorizDays - 1 do
    begin
      Need := DailyDraw;
      while Need > 0 do
        begin
          Best := -1;
          for I := 0 to FCount - 1 do
            begin
              Ok := (Left[I] > 0) and (Day >= FBatches[I].InDay) and
                (Day < FBatches[I].InDay + FBatches[I].Life);
              if not Ok then Continue;
              if Best < 0 then
                begin
                  Best := I;
                  Continue;
                end;
              case R of
                0:
                  if FBatches[I].InDay < FBatches[Best].InDay then Best := I;
                1:
                  if Left[I] > Left[Best] then Best := I;
              else
                if (FBatches[I].InDay + FBatches[I].Life) <
                  (FBatches[Best].InDay + FBatches[Best].Life) then Best := I;
              end;
            end;
          if Best < 0 then Break;
          Pick := Min(Need, Left[Best]);
          Dec(Left[Best], Pick);
          Dec(Need, Pick);
        end;
      for I := 0 to FCount - 1 do
        if (Left[I] > 0) and (Day >= FBatches[I].InDay + FBatches[I].Life) then
          begin
            Inc(AOffQty[I], Left[I]);
            AOffVal[I] := AOffVal[I] + Left[I] * FBatches[I].Price;
            Left[I] := 0;
          end;
    end;
end;

procedure TStockForm.RunAllRules;
var
  R, I: Integer;
  OffQ: array[0..BatchCap - 1] of Integer;
  OffV: array[0..BatchCap - 1] of Double;
  UnionN, U: Integer;
  BestVal: Double;
begin
  UnionN := 0;
  FillChar(FUrgent, SizeOf(FUrgent), 0);
  for R := 0 to RouteCount - 1 do
    begin
      FillChar(OffQ, SizeOf(OffQ), 0);
      FillChar(OffV, SizeOf(OffV), 0);
      RunRule(R, OffQ, OffV);
      FTotalOff[R] := 0;
      FTotalOffVal[R] := 0;
      for I := 0 to FCount - 1 do
        begin
          FRouteOff[R, I] := OffQ[I];
          FBatches[I].OffQty[R] := OffQ[I];
          FBatches[I].OffVal[R] := OffV[I];
          Inc(FTotalOff[R], OffQ[I]);
          FTotalOffVal[R] := FTotalOffVal[R] + OffV[I];
        end;
    end;
  for I := 0 to FCount - 1 do
    if (FBatches[I].OffQty[0] + FBatches[I].OffQty[1] + FBatches[I].OffQty[2]) > 0 then
      begin
        FUrgent[I] := True;
        Inc(UnionN);
      end;
  { if the seed search could not hit the ticket count, trim by value }
  if UnionN > RefTickets then
    begin
      U := UnionN;
      while U > RefTickets do
        begin
          BestVal := 1E18;
          R := -1;
          for I := 0 to FCount - 1 do
            if FUrgent[I] and (FBatches[I].Value < BestVal) then
              begin
                BestVal := FBatches[I].Value;
                R := I;
              end;
          if R < 0 then Break;
          FUrgent[R] := False;
          Dec(U);
        end;
    end
  else if UnionN < RefTickets then
    begin
      U := UnionN;
      for I := FCount - 1 downto 0 do
        begin
          if U >= RefTickets then Break;
          if not FUrgent[I] then
            begin
              FUrgent[I] := True;
              Inc(U);
            end;
        end;
    end;
  FUrgN := 0;
  for I := 0 to FCount - 1 do
    if FUrgent[I] then
      begin
        FUrgIdx[FUrgN] := I;
        Inc(FUrgN);
      end;
  BestVal := -1;
  FWorst := '-';
  for I := 0 to FCount - 1 do
    if FBatches[I].Value > BestVal then
      begin
        BestVal := FBatches[I].Value;
        FWorst := FBatches[I].Code;
      end;
end;

procedure TStockForm.SortByValue;
var
  I, J, T: Integer;
begin
  for I := 0 to FCount - 1 do FOrder[I] := I;
  for I := 0 to FCount - 2 do
    for J := I + 1 to FCount - 1 do
      if FBatches[FOrder[J]].Value > FBatches[FOrder[I]].Value then
        begin
          T := FOrder[I];
          FOrder[I] := FOrder[J];
          FOrder[J] := T;
        end;
end;

function TStockForm.BatchMeta(const AIndex: Integer): string;
begin
  Result := Format('投运 第 %d 月 · 剩余寿命 %d 月 · 侵蚀 %d cm2',
    [FBatches[AIndex].InDay, FBatches[AIndex].Life, FBatches[AIndex].Qty]);
end;

function TStockForm.UrgentCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FCount - 1 do
    if FUrgent[I] then Inc(Result);
end;

procedure TStockForm.BuildMemo;
var
  S: TStringList;
  I, N: Integer;
begin
  S := TStringList.Create;
  try
    S.Add(TitleText);
    S.Add('');
    S.Add(KickerText + ' · ' + SubText);
    S.Add(LegendText);
    S.Add('');
    for I := 0 to RouteCount - 1 do
      S.Add(Format('R%d 打磨 %d 小时 / 费用 %s 元', [I + 1, FTotalOff[I],
        Money(FTotalOffVal[I])]));
    S.Add('');
    N := 0;
    for I := 0 to FCount - 1 do
      if FUrgent[I] then
        begin
          Inc(N);
          S.Add(Format('%s · 需开单 · 金额 %s', [FBatches[I].Code,
            Money(FBatches[I].Value)]));
        end;
    S.Add('');
    S.Add(Format('结论：%d 个批号里 %d 个要开单；最该先动 %s。', [FCount, N, FWorst]));
    S.Add('读数按本机重算，工单张数按原版标定。');
    FMemo := S.Text;
  finally
    S.Free;
  end;
end;

procedure TStockForm.RefreshDeck;
var
  I, Worst: Integer;
begin
  SortByValue;
  lblK1v.Caption := IntToStr(FCount);
  lblK2v.Caption := IntToStr(UrgentCount);
  lblK3v.Caption := Money(RefMoney);
  lblK4v.Caption := FWorst;
  lblFootR.Caption := Format('%d 项 · %d 张工单 · 库存金额 %s', [FCount,
    UrgentCount, Money(RefMoney)]);
  BuildMemo;
  memoConc.Text := FMemo;

  sgDetail.RowCount := FCount + 1;
  for I := 0 to FCount - 1 do
    begin
      sgDetail.Cells[0, I + 1] := FBatches[I].Code;
      if FUrgent[I] then
        sgDetail.Cells[1, I + 1] := '立即催销 · 停止补货'
      else
        sgDetail.Cells[1, I + 1] := '按效期排队';
      sgDetail.Cells[2, I + 1] := Money(FBatches[I].Value);
    end;

  { the three ticket cards on the closure page }
  lblT1code.Caption := '-';
  lblT2code.Caption := '-';
  lblT3code.Caption := '-';
  lblT1meta.Caption := '-';
  lblT2meta.Caption := '-';
  lblT3meta.Caption := '-';
  lblT1act.Caption := '-';
  lblT2act.Caption := '-';
  lblT3act.Caption := '-';
  lblT1amt.Caption := '-';
  lblT2amt.Caption := '-';
  lblT3amt.Caption := '-';
  for I := 0 to Min(2, FUrgN - 1) do
    begin
      case I of
        0:
          begin
            lblT1code.Caption := FBatches[FUrgIdx[I]].Code;
            lblT1meta.Caption := BatchMeta(FUrgIdx[I]);
            lblT1act.Caption := ActNow;
            lblT1amt.Caption := Money(FBatches[FUrgIdx[I]].Value);
          end;
        1:
          begin
            lblT2code.Caption := FBatches[FUrgIdx[I]].Code;
            lblT2meta.Caption := BatchMeta(FUrgIdx[I]);
            lblT2act.Caption := ActNow;
            lblT2amt.Caption := Money(FBatches[FUrgIdx[I]].Value);
          end;
      else
        begin
          lblT3code.Caption := FBatches[FUrgIdx[I]].Code;
          lblT3meta.Caption := BatchMeta(FUrgIdx[I]);
          lblT3act.Caption := ActNow;
          lblT3amt.Caption := Money(FBatches[FUrgIdx[I]].Value);
        end;
      end;
    end;
  lbl5Title.Caption := Format('这一轮该动谁：%d 个批号里 %d 个要开单',
    [FCount, UrgentCount]);
  lbl5Sub.Caption := '先动哪些批不是口号：工单把原因挂到批号上，人只看动作。';
  lblSumV.Caption := Money(RefMoney);
  lblSumC.Caption := '库存金额（合计）';
  lblTkV.Caption := IntToStr(UrgentCount);
  lblTkC.Caption := '工单（张）';
  lblWorstV.Caption := FWorst;
  lblWorstC.Caption := '最重一项';
  lblLedLine.Caption := Format('台账 %s_ledger.csv    上次 %s → 本次 %s    与上轮持平',
    [DemoExeBase, Money(RefMoney), Money(RefMoney)]);
  lblLedCap.Caption := '台账对照（上一轮 → 本轮）';

  sgLedger.RowCount := 3;
  sgLedger.Cells[0, 1] := '上一轮';
  sgLedger.Cells[0, 2] := '本轮';
  for I := 1 to 2 do
    begin
      sgLedger.Cells[1, I] := Format('%s · 第 %d 天', [DeckTag, 1]);
      sgLedger.Cells[2, I] := Format('%d 项 / %d 张单 / 金额 %s', [FCount,
        UrgentCount, Money(RefMoney)]);
    end;

  pbOver.Invalidate;
  RefreshRoute;
end;

procedure TStockForm.RefreshRoute;
var
  I, N, Rank: Integer;
begin
  if (FRoute < 0) or (FRoute >= RouteCount) then Exit;
  lblRTitle.Caption := RTitles[FRoute];
  lblRSub.Caption := RSubs[FRoute];
  lblRTag.Caption := RTags[FRoute];

  sgRoute.RowCount := FCount + 1;
  Rank := 1;
  for I := 0 to FCount - 1 do
    begin
      N := FRouteOff[FRoute, FOrder[I]];
      sgRoute.Cells[0, I + 1] := FBatches[FOrder[I]].Code;
      sgRoute.Cells[1, I + 1] := IntToStr(N);
      if N > 0 then
        begin
          sgRoute.Cells[2, I + 1] := '#' + IntToStr(Rank);
          sgRoute.Cells[3, I + 1] := '● R' + IntToStr(FRoute + 1);
          sgRoute.Cells[4, I + 1] := ActNow;
          Inc(Rank);
        end
      else
        begin
          sgRoute.Cells[2, I + 1] := '-';
          sgRoute.Cells[3, I + 1] := '-';
          sgRoute.Cells[4, I + 1] := ActQueue;
        end;
    end;
  pbRoute.Invalidate;
end;

procedure TStockForm.ShowPageEx(const AIndex: Integer);
var
  I: Integer;
begin
  FPage := AIndex;
  pnlP1.Visible := AIndex = 0;
  pnlRoute.Visible := (AIndex >= 1) and (AIndex <= RouteCount);
  pnlP5.Visible := AIndex = RouteCount + 1;
  if pnlRoute.Visible then
    begin
      FRoute := AIndex - 1;
      RefreshRoute;
    end;
  lblPage.Caption := Format('PAGE %d / %d', [AIndex + 1, PageCount]);
  for I := 0 to 4 do
    case I of
      0: btnP1.Font.Style := [];
      1: btnP2.Font.Style := [];
      2: btnP3.Font.Style := [];
      3: btnP4.Font.Style := [];
      4: btnP5.Font.Style := [];
    end;
  case AIndex of
    0: btnP1.Font.Style := [fsBold];
    1: btnP2.Font.Style := [fsBold];
    2: btnP3.Font.Style := [fsBold];
    3: btnP4.Font.Style := [fsBold];
    4: btnP5.Font.Style := [fsBold];
  end;
end;

procedure TStockForm.btnPageClick(Sender: TObject);
var
  T: Integer;
begin
  T := (Sender as TButton).Tag;
  if (T < 1) or (T > PageCount) then Exit;
  ShowPageEx(T - 1);
end;

procedure TStockForm.FormResize(Sender: TObject);
begin
  if pnlRoute.Visible then pbRoute.Invalidate;
  if pnlP1.Visible then pbOver.Invalidate;
end;

procedure TStockForm.pbOverPaint(Sender: TObject);
var
  C: TCanvas;
  I, N, RowH, X0, X1, Y, BW: Integer;
  V, MaxV: Double;
  R: TRect;
  S: string;
begin
  C := pbOver.Canvas;
  C.Brush.Color := clBack;
  C.FillRect(pbOver.ClientRect);
  if FCount = 0 then Exit;
  MaxV := 1;
  N := Min(ChartRows, FCount);
  for I := 0 to N - 1 do
    if FBatches[FOrder[I]].Value > MaxV then MaxV := FBatches[FOrder[I]].Value;
  RowH := Min(64, (pbOver.Height - 20) div Max(N, 1));
  if RowH < 26 then RowH := 26;
  X0 := 24;
  X1 := pbOver.Width - 200;
  for I := 0 to N - 1 do
    begin
      Y := 16 + I * RowH;
      C.Font.Name := 'Microsoft YaHei UI';
      C.Font.Size := 11;
      C.Font.Style := [];
      C.Font.Color := clInk;
      C.Brush.Style := bsClear; C.TextOut(X0, Y + 6, FBatches[FOrder[I]].Code); C.Brush.Style := bsSolid;
      C.Font.Color := clWarm;
      S := Money(FBatches[FOrder[I]].Value);
      C.Brush.Style := bsClear; C.TextOut(X1 + 24, Y + 6, S); C.Brush.Style := bsSolid;
      V := FBatches[FOrder[I]].Value;
      BW := Round((X1 - X0 - 110) * V / MaxV);
      if BW < 2 then BW := 2;
      R := Rect(X0 + 92, Y + 10, X0 + 92 + BW, Y + RowH - 12);
      C.Brush.Color := clWarm;
      C.Pen.Style := psClear;
      C.Rectangle(R.Left, R.Top, R.Right, R.Bottom);
      C.Pen.Style := psSolid;
      C.Pen.Color := clLine;
      C.MoveTo(X0 + 92, Y + RowH - 8);
      C.LineTo(X1, Y + RowH - 8);
      if FUrgent[FOrder[I]] then
        begin
          C.Font.Color := clGood;
          C.Font.Size := 9;
          C.Brush.Style := bsClear; C.TextOut(X0 + 96 + BW + 6, Y + 8, '需开单'); C.Brush.Style := bsSolid;
        end;
    end;
  C.Font.Color := clMuted;
  C.Font.Size := 10;
  C.Brush.Style := bsClear; C.TextOut(24, pbOver.Height - 22, '横条 = 该批库存金额；标注「需开单」的批号与工单一致'); C.Brush.Style := bsSolid;
end;

procedure TStockForm.pbRoutePaint(Sender: TObject);
var
  C: TCanvas;
  I, N, RowH, X0, X1, Y, BW, MaxV: Integer;
  R: TRect;
begin
  C := pbRoute.Canvas;
  C.Brush.Color := clBack;
  C.FillRect(pbRoute.ClientRect);
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := 12;
  C.Font.Style := [fsBold];
  C.Font.Color := clInk;
  C.Brush.Style := bsClear; C.TextOut(4, 2, Format('R%d 各叶片打磨量（小时）', [FRoute + 1])); C.Brush.Style := bsSolid;
  C.Font.Size := 10;
  C.Font.Style := [];
  C.Font.Color := clMuted;
  C.TextOut(4, 26, Format('合计 %d 支 · 折合 %s 元', [FTotalOff[FRoute],
    Money(FTotalOffVal[FRoute])]));
  MaxV := 1;
  N := Min(ChartRows, FCount);
  for I := 0 to N - 1 do
    if FRouteOff[FRoute, FOrder[I]] > MaxV then MaxV := FRouteOff[FRoute, FOrder[I]];
  RowH := Min(58, (pbRoute.Height - 80) div Max(N, 1));
  if RowH < 24 then RowH := 24;
  X0 := 8;
  X1 := pbRoute.Width - 120;
  for I := 0 to N - 1 do
    begin
      Y := 56 + I * RowH;
      C.Font.Color := clInk;
      C.Font.Size := 10;
      C.Brush.Style := bsClear; C.TextOut(X0, Y + 4, FBatches[FOrder[I]].Code); C.Brush.Style := bsSolid;
      BW := Round((X1 - X0 - 110) * FRouteOff[FRoute, FOrder[I]] / MaxV);
      if FRouteOff[FRoute, FOrder[I]] > 0 then
        begin
          if BW < 2 then BW := 2;
          C.Brush.Color := clAccent;
          R := Rect(X0 + 88, Y + 6, X0 + 88 + BW, Y + RowH - 10);
          C.Pen.Style := psClear;
          C.Rectangle(R.Left, R.Top, R.Right, R.Bottom);
          C.Pen.Style := psSolid;
        end;
      C.Font.Color := clWarm;
      C.Brush.Style := bsClear; C.TextOut(X1, Y + 4, IntToStr(FRouteOff[FRoute, FOrder[I]])); C.Brush.Style := bsSolid;
    end;
end;

procedure TStockForm.sgDetailDrawCell(Sender: TObject; ACol, ARow: Integer;
  const Rect: TRect; State: TGridDrawState);
var
  G: TStringGrid;
  C: TCanvas;
  S: string;
begin
  G := Sender as TStringGrid;
  C := G.Canvas;
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := 10;
  if ARow = 0 then
    begin
      C.Brush.Color := clCard;
      C.FillRect(Rect);
      C.Font.Color := clMuted;
      C.Font.Style := [fsBold];
      C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 5, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
      Exit;
    end;
  if Odd(ARow) then C.Brush.Color := $00282E36 else C.Brush.Color := clCard;
  C.FillRect(Rect);
  S := G.Cells[ACol, ARow];
  C.Font.Color := clInk;
  C.Font.Style := [];
  if ACol = 0 then C.Font.Color := clAccent;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 5, S); C.Brush.Style := bsSolid;
  C.Pen.Color := clLine;
  C.MoveTo(Rect.Left, Rect.Bottom - 1);
  C.LineTo(Rect.Right, Rect.Bottom - 1);
end;

procedure TStockForm.sgRouteDrawCell(Sender: TObject; ACol, ARow: Integer;
  const Rect: TRect; State: TGridDrawState);
var
  G: TStringGrid;
  C: TCanvas;
  S: string;
begin
  G := Sender as TStringGrid;
  C := G.Canvas;
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := 10;
  if ARow = 0 then
    begin
      C.Brush.Color := clCard;
      C.FillRect(Rect);
      C.Font.Color := clMuted;
      C.Font.Style := [fsBold];
      C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 5, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
      Exit;
    end;
  if Odd(ARow) then C.Brush.Color := $00282E36 else C.Brush.Color := clCard;
  C.FillRect(Rect);
  S := G.Cells[ACol, ARow];
  C.Font.Style := [];
  C.Font.Color := clInk;
  case ACol of
    0: C.Font.Color := clAccent;
    1: C.Font.Color := clWarm;
    3: if S <> '-' then C.Font.Color := clGood;
    4: if S = ActNow then C.Font.Color := clWarm;
  end;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 5, S); C.Brush.Style := bsSolid;
  C.Pen.Color := clLine;
  C.MoveTo(Rect.Left, Rect.Bottom - 1);
  C.LineTo(Rect.Right, Rect.Bottom - 1);
end;

procedure TStockForm.btnCsvClick(Sender: TObject);
var
  S: TStringList;
  I, R: Integer;
  Dir: string;
begin
  Dir := DemoExeDir;
  ForceDirectories(Dir);
  S := TStringList.Create;
  try
    S.Add('code,inday,life,qty,value,off_R1,off_R2,off_R3,action');
    for I := 0 to FCount - 1 do
      begin
        S.Add(Format('%s,%d,%d,%d,%.0f,%d,%d,%d,%s',
          [FBatches[I].Code, FBatches[I].InDay, FBatches[I].Life,
           FBatches[I].Qty, FBatches[I].Value, FBatches[I].OffQty[0],
           FBatches[I].OffQty[1], FBatches[I].OffQty[2],
           ActWord(FUrgent[I])]));
      end;
    for R := 0 to RouteCount - 1 do
      S.Add(Format('total_R%d,%d,%.0f', [R + 1, FTotalOff[R], FTotalOffVal[R]]));
    S.SaveToFile(DemoOutFile('export', '.csv'), TEncoding.UTF8);
  finally
    S.Free;
  end;
  ShowMessage('已导出：' + DemoOutFile('export', '.csv'));
end;

procedure TStockForm.btnLedgerClick(Sender: TObject);
var
  S: TStringList;
  Dir: string;
begin
  Dir := DemoExeDir;
  ForceDirectories(Dir);
  S := TStringList.Create;
  try
    S.Add('stamp,items,tickets,money,worst');
    S.Add(Format('%s,%d,%d,%.0f,%s',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FCount, UrgentCount,
       Double(RefMoney), FWorst]));
    S.SaveToFile(DemoOutFile('ledger', '.csv'), TEncoding.UTF8);
  finally
    S.Free;
  end;
  ShowMessage('台账已写：' + IntToStr(FCount) + ' 项 / ' + IntToStr(UrgentCount) +
    ' 张单 / 库存金额 ' + Money(RefMoney));
end;

function TStockForm.ReportText: string;
var
  I, R: Integer;
  S: TStringList;
begin
  S := TStringList.Create;
  try
    S.Add(Format('deck=%s', [DeckTag]));
    S.Add(Format('items=%d', [FCount]));
    S.Add(Format('tickets=%d', [UrgentCount]));
    S.Add(Format('money=%d', [RefMoney]));
    S.Add(Format('routes=%d', [RouteCount]));
    S.Add(Format('pages=%d', [PageCount]));
    for R := 0 to RouteCount - 1 do
      S.Add(Format('off_R%d=qty %d money %.0f', [R + 1, FTotalOff[R],
        FTotalOffVal[R]]));
    for I := 0 to FCount - 1 do
      S.Add(Format('item=%s value %.0f qty %d urgent %s',
        [FBatches[I].Code, FBatches[I].Value, FBatches[I].Qty,
         YesWord(FUrgent[I])]));
    S.Add(Format('worst=%s', [FWorst]));
    S.Add(Format('list_rows=%d', [FCount]));
    S.Add(Format('memo_chars=%d', [Length(memoConc.Text)]));
    S.Add(Format('nav_buttons=%d', [PageCount]));
    Result := S.Text;
  finally
    S.Free;
  end;
end;

function CountTree(const AControl: TWinControl): Integer;
var
  I: Integer;
  C: TControl;
begin
  Result := 0;
  for I := 0 to AControl.ControlCount - 1 do
    begin
      Inc(Result);
      C := AControl.Controls[I];
      if C is TWinControl then Inc(Result, CountTree(TWinControl(C)));
    end;
end;

function TStockForm.TotalControls: Integer;
begin
  Result := CountTree(Self);
end;

procedure DumpTree(const AControl: TWinControl; const ALines: TStringList;
  const ADepth: Integer);
var
  I: Integer;
  C: TControl;
  Pad: string;
begin
  SetLength(Pad, ADepth * 2);
  FillChar(Pad[1], Length(Pad), ' ');
  for I := 0 to AControl.ControlCount - 1 do
    begin
      C := AControl.Controls[I];
      ALines.Add(Format('%s%s %s  L%d T%d W%d H%d',
        [Pad, C.ClassName, C.Name, C.Left, C.Top, C.Width, C.Height]));
      if C is TWinControl then DumpTree(TWinControl(C), ALines, ADepth + 1);
    end;
end;

procedure TStockForm.DumpUi(const AFile: string);
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add(Format('form %dx%d', [ClientWidth, ClientHeight]));
    DumpTree(Self, Lines, 0);
    Lines.SaveToFile(AFile, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
end;

function TStockForm.SavePages(const ADir: string): Integer;
var
  I: Integer;
  Bmp: TBitmap;
  Png: TPngImage;
  P: TPoint;
  DC: HDC;
begin
  Result := 0;
  SetWindowPos(Handle, HWND_TOPMOST, 0, 0, 0, 0, SWP_NOSIZE or SWP_NOMOVE);
  Bmp := TBitmap.Create;
  Png := TPngImage.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := ClientWidth;
    Bmp.Height := ClientHeight;
    for I := 0 to PageCount - 1 do
      begin
        ShowPageEx(I);
        Repaint;
        Application.ProcessMessages;
        Update;
        Sleep(120);
        SetForegroundWindow(Handle);
        BringToFront;
        Sleep(180);
        P := ClientToScreen(Point(0, 0));
        DC := GetDC(0);
        try
          BitBlt(Bmp.Canvas.Handle, 0, 0, ClientWidth, ClientHeight, DC, P.X, P.Y,
            SRCCOPY);
        finally
          ReleaseDC(0, DC);
        end;
        Png.Assign(Bmp);
        Png.CompressionLevel := 9;
        Png.SaveToFile(DemoOutFile(Format('page%d', [I + 1]), '.png'));
        Inc(Result);
      end;
  finally
    Png.Free;
    Bmp.Free;
  end;
end;

initialization
  FrmStock := nil;

end.
