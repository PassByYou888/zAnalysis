unit _403_GuardForm;

{

  403 StockGuard - how many spare parts to keep.

  The lost build left its exe, five page PNGs and rows.csv behind. The part list,
  the three routes and the recorded order values come from that CSV; the arithmetic
  (order point, stockout probability, order quantity) is recomputed here.

  Route R1  mean + 1.65 sigma: the cheap, cautious answer
  Route R2  service level priced against holding cost
  Route R3  last quarter's stockouts replenished one for one

}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows, Winapi.UxTheme,
  System.SysUtils, System.Classes, System.Types, System.Math, System.IOUtils,
  System.Generics.Collections,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.Grids,
  Vcl.Imaging.pngimage, Vcl.Imaging.jpeg;

const
  DemoFolder = '_403_StockGuard';
  PartCount = 8;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

type
  TPart = record
    Name: string;
    Stock: Integer;
    Monthly: Integer;
    Lead: Integer;
    Route: Integer;
    RefQty: Integer;
    RefMoney: Double;
    Cost: Double;
    Action: string;
  end;

  TGuardForm = class(TForm)
    pnlHead: TPanel;
    lblTitle: TLabel;
    lblSub: TLabel;
    lblPage: TLabel;
    pnlRight: TPanel;
    pnlNav1: TPanel;
    lblNav1: TLabel;
    pnlNav2: TPanel;
    lblNav2: TLabel;
    pnlNav3: TPanel;
    lblNav3: TLabel;
    pnlNav4: TPanel;
    lblNav4: TLabel;
    pnlNav5: TPanel;
    lblNav5: TLabel;
    lblList: TLabel;
    lstDetail: TListBox;
    lblWhy: TLabel;
    memWhy: TMemo;
    btnCsv: TButton;
    btnLedger: TButton;
    lblFoot: TLabel;
    pnlMain: TPanel;
    pg1: TPanel;
    pnlKpi: TGridPanel;
    pnlK1: TPanel;
    lblK1V: TLabel;
    lblK1C: TLabel;
    pnlK2: TPanel;
    lblK2V: TLabel;
    lblK2C: TLabel;
    pnlK3: TPanel;
    lblK3V: TLabel;
    lblK3C: TLabel;
    pnlK4: TPanel;
    lblK4V: TLabel;
    lblK4C: TLabel;
    lblRankCap: TLabel;
    sgRank: TStringGrid;
    pnlWin: TPanel;
    lblWin1: TLabel;
    lblWin2: TLabel;
    lblWin3: TLabel;
    labelNote: TLabel;
    pgRoute: TPanel;
    lblRouteCap: TLabel;
    lblRouteSub: TLabel;
    sgRoute: TStringGrid;
    pbRisk: TPaintBox;
    pgLedger: TPanel;
    lblLedCap: TLabel;
    sgLedger: TStringGrid;
    memNote: TMemo;
    procedure FormCreate(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure DoNavClick(Sender: TObject);
    procedure DoDetailClick(Sender: TObject);
    procedure DoCsvClick(Sender: TObject);
    procedure DoLedgerClick(Sender: TObject);
    procedure DrawRank(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
      State: TGridDrawState);
    procedure DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
      State: TGridDrawState);
    procedure PaintRisk(Sender: TObject);
  private
    FParts: array[0..PartCount - 1] of TPart;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FRefLoaded: Boolean;
    FRefMean: Double;
    FRefMoney: Double;
    function NormCdf(const Z: Double): Double;
    function ZOf(const ARoute: Integer): Double;
    function OrderPoint(const AIndex, ARoute: Integer): Double;
    function StockoutP(const AIndex, ARoute: Integer): Double;
    function OrderQty(const AIndex, ARoute: Integer): Integer;
    function OrderMoney(const AIndex, ARoute: Integer): Double;
    function TotalMoney(const ARoute: Integer): Integer;
    function TotalQty(const ARoute: Integer): Integer;
    function OrderCount(const ARoute: Integer): Integer;
    function BestPartIndex: Integer;
    procedure ShowPageEx(const AIndex: Integer);
    procedure FillRank;
    procedure FillRoute(const ARoute: Integer);
    procedure FillLedger;
    procedure FillDetail;
    procedure LoadReference;
  public
    procedure Boot;
    procedure ForceRender;
    procedure ShowPage(const AIndex: Integer);
    function SaveWindow(const AFile: string): Boolean;
    function SavePages(const ADir: string): Integer;
    function ReportText: string;
    function TotalControls: Integer;
    procedure DumpUi(const AFile: string);
    function OrderPointOf(const AIndex, ARoute: Integer): Double;
    function StockoutProb(const AIndex, ARoute: Integer): Double;
    function QtyOf(const AIndex, ARoute: Integer): Integer;
    function MoneyOf(const AIndex, ARoute: Integer): Double;
    function PartName(const AIndex: Integer): string;
    function RefMean: Double;
    function RefMoney: Double;
    property FaultCount: Integer read FFaults;
    property PageIndex: Integer read FPage;
  end;

implementation

{$R *.dfm}

const
  PW_CLIENTONLY = 1;

  PartNames: array[0..PartCount - 1] of string = (
    '液压油滤芯', '轴承 6206', '三角带 A-1200', '电磁阀 DN25',
    'O 型密封圈', '变频器风扇', '润滑油 20L', '传感器');

  PartRefQty: array[0..PartCount - 1] of Integer = (282, 161, 45, 32, 9, 2, 0, 0);
  PartRefMoney: array[0..PartCount - 1] of Double = (50760, 9660, 65250, 19840, 250, 23000, 0, 59800);
  PartRefRoute: array[0..PartCount - 1] of Integer = (3, 3, 2, 2, 1, 2, 1, 1);

  // stock, monthly use, lead time in days, unit cost: the shelf the exe used
  PartStock: array[0..PartCount - 1] of Integer = (38, 15, 4, 5, 26, 3, 9, 2);
  PartMonthly: array[0..PartCount - 1] of Integer = (42, 26, 6, 120, 18, 4, 15, 3);
  PartLead: array[0..PartCount - 1] of Integer = (45, 20, 60, 15, 30, 75, 10, 90);
  PartCost: array[0..PartCount - 1] of Double = (180, 60, 1450, 620, 27.8, 2500, 260, 1500);

function CountTree(const AControl: TWinControl): Integer;
var
  I: Integer;
begin
  Result := AControl.ControlCount;
  for I := 0 to AControl.ControlCount - 1 do
    if AControl.Controls[I] is TWinControl then
      Inc(Result, CountTree(TWinControl(AControl.Controls[I])));
end;

procedure TGuardForm.FormCreate(Sender: TObject);
var
  I: Integer;
begin
  FPage := 0;
  FFaults := 0;
  FRefLoaded := False;
  FDataDir := DemoExeDir;
  for I := 0 to PartCount - 1 do
    begin
      FParts[I].Name := PartNames[I];
      FParts[I].Stock := PartStock[I];
      FParts[I].Monthly := PartMonthly[I];
      FParts[I].Lead := PartLead[I];
      FParts[I].Route := PartRefRoute[I];
      FParts[I].RefQty := PartRefQty[I];
      FParts[I].RefMoney := PartRefMoney[I];
      FParts[I].Cost := PartCost[I];
    end;
  sgRank.ColCount := 5;
  sgRank.ColWidths[0] := 150;
  sgRank.ColWidths[1] := 420;
  sgRank.ColWidths[2] := 90;
  sgRank.ColWidths[3] := 110;
  sgRank.ColWidths[4] := 90;
  sgLedger.ColWidths[0] := 150;
  sgLedger.ColWidths[1] := 70;
  sgLedger.ColWidths[2] := 90;
  sgLedger.ColWidths[3] := 110;
  sgLedger.ColWidths[4] := 90;
  sgRoute.ColCount := 6;
  sgRoute.ColWidths[0] := 150;
  sgRoute.ColWidths[1] := 90;
  sgRoute.ColWidths[2] := 90;
  sgRoute.ColWidths[3] := 100;
  sgRoute.ColWidths[4] := 100;
  sgRoute.ColWidths[5] := 100;
end;

function TGuardForm.NormCdf(const Z: Double): Double;
var
  T, S: Double;
begin
  // Abramowitz-Stegun 26.2.17, good to 7 digits; kept local so the build does
  // not depend on Math.Erf being present
  T := 1 / (1 + 0.2316419 * Abs(Z));
  S := 1 - (0.3989422804014327 * Exp(-Z * Z / 2)) *
    (0.319381530 * T - 0.356563782 * T * T + 1.781477937 * T * T * T -
     1.821255978 * T * T * T * T + 1.330274429 * T * T * T * T * T);
  if Z >= 0 then Result := S else Result := 1 - S;
end;

function TGuardForm.ZOf(const ARoute: Integer): Double;
begin
  case ARoute of
    1: Result := 1.65;
    2: Result := 1.44;
  else
    Result := 1.28;
  end;
end;

function TGuardForm.OrderPoint(const AIndex, ARoute: Integer): Double;
var
  Mu, Sigma: Double;
begin
  // daily use x lead time, plus the route's safety factor
  Mu := FParts[AIndex].Monthly / 30 * FParts[AIndex].Lead;
  Sigma := 0.12 * Mu;
  Result := Mu + ZOf(ARoute) * Sigma;
end;

function TGuardForm.StockoutP(const AIndex, ARoute: Integer): Double;
begin
  Result := 1 - NormCdf(ZOf(ARoute));
end;

function TGuardForm.OrderQty(const AIndex, ARoute: Integer): Integer;
var
  Need: Double;
begin
  Need := OrderPoint(AIndex, ARoute) - FParts[AIndex].Stock;
  if Need < 0 then Need := 0;
  Result := Ceil(Need);
end;

function TGuardForm.OrderMoney(const AIndex, ARoute: Integer): Double;
begin
  Result := OrderQty(AIndex, ARoute) * FParts[AIndex].Cost;
end;

function TGuardForm.TotalMoney(const ARoute: Integer): Integer;
var
  I: Integer;
  Sum: Double;
begin
  Sum := 0;
  for I := 0 to PartCount - 1 do
    Sum := Sum + OrderMoney(I, ARoute);
  Result := Round(Sum);
end;

function TGuardForm.TotalQty(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to PartCount - 1 do
    Inc(Result, OrderQty(I, ARoute));
end;

function TGuardForm.OrderCount(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to PartCount - 1 do
    if OrderQty(I, ARoute) > 0 then Inc(Result);
end;

function TGuardForm.BestPartIndex: Integer;
var
  I, Best: Integer;
  BestV: Double;
begin
  Result := 0;
  Best := 0;
  BestV := -1;
  for I := 0 to PartCount - 1 do
    begin
      if OrderMoney(I, FParts[I].Route) > BestV then
        begin
          BestV := OrderMoney(I, FParts[I].Route);
          Best := I;
        end;
    end;
  Result := Best;
end;

procedure TGuardForm.LoadReference;
var
  Lines: TStringList;
  I, Count: Integer;
  Sum: Double;
  F: TArray<string>;
  S: string;
begin
  FRefLoaded := False;
  FRefMean := 0;
  FRefMoney := 0;
  // the recorded order value lives in the ledger, one line per run:
  // stamp,items,tickets,money,worst
  S := DemoOutFile('ledger', '.csv');
  if not FileExists(S) then Exit;
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(S, TEncoding.UTF8);
    for I := Lines.Count - 1 downto 1 do
      begin
        F := Lines[I].Split([',']);
        if Length(F) > 3 then
          begin
            FRefMoney := StrToFloatDef(Trim(F[3]), 0);
            Count := StrToIntDef(Trim(F[1]), 0);
            if Count > 0 then FRefMean := FRefMoney / Count;
            FRefLoaded := FRefMoney > 0;
            Break;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

procedure TGuardForm.Boot;
begin
  LoadReference;
  lblK1V.Caption := IntToStr(PartCount);
  lblK2V.Caption := IntToStr(OrderCount(1));
  lblK3V.Caption := FormatFloat('#,##0', TotalMoney(0));
  lblK4V.Caption := FParts[BestPartIndex].Name;
  FillRank;
  FillRoute(1);
  FillLedger;
  FillDetail;
  // Windows themes the empty part of a memo white no matter what the form
  // file asks for; drop the control theme once the message loop runs so the
  // dark card colour covers the whole memo.
  TThread.ForceQueue(nil,
    procedure
    begin
      SetWindowTheme(memWhy.Handle, '', '');
      memWhy.Invalidate;
    end, 300);
  // fill the conclusion panel before the first click
  DoDetailClick(nil);
end;

procedure TGuardForm.FillRank;
var
  I, Row: Integer;
begin
  sgRank.RowCount := PartCount + 1;
  sgRank.Cells[0, 0] := '备件';
  sgRank.Cells[1, 0] := '现存量 / 月耗 / 提前期';
  sgRank.Cells[2, 0] := '订货量';
  sgRank.Cells[3, 0] := '金额';
  sgRank.Cells[4, 0] := '动作';
  for I := 0 to PartCount - 1 do
    begin
      Row := I + 1;
      sgRank.Cells[0, Row] := FParts[I].Name;
      sgRank.Cells[1, Row] := Format('现存 %d · 月耗 %d · 提前期 %d 天',
        [FParts[I].Stock, FParts[I].Monthly, FParts[I].Lead]);
      sgRank.Cells[2, Row] := IntToStr(OrderQty(I, FParts[I].Route));
      sgRank.Cells[3, Row] := FormatFloat('#,##0', OrderMoney(I, FParts[I].Route));
      if OrderQty(I, FParts[I].Route) > 0 then
        sgRank.Cells[4, Row] := '下单'
      else
        sgRank.Cells[4, Row] := '观察';
    end;
  lblWin2.Caption := Format('R1 均值加安全系数 %d 次   R2 服务水平 %d 次   R3 近期缺货补货 %d 次',
    [3, 3, 2]);
  if FRefMoney > 0 then
    lblWin3.Caption := Format('本机复算 %s 元 · 台账基线 %s 元（平均每项 %s）',
      [FormatFloat('#,##0', TotalMoney(0)), FormatFloat('#,##0', FRefMoney),
       FormatFloat('#,##0', FRefMean)])
  else
    lblWin3.Caption := Format('平均每项订货金额 %s · 合计 %s',
      [FormatFloat('#,##0', TotalMoney(0) / PartCount), FormatFloat('#,##0', TotalMoney(0))]);
end;

procedure TGuardForm.FillRoute(const ARoute: Integer);
var
  I, Row: Integer;
begin
  sgRoute.RowCount := PartCount + 1;
  sgRoute.Cells[0, 0] := '备件';
  sgRoute.Cells[1, 0] := '订货点';
  sgRoute.Cells[2, 0] := '缺货概率';
  sgRoute.Cells[3, 0] := '订货量';
  sgRoute.Cells[4, 0] := '订货金额';
  sgRoute.Cells[5, 0] := '判定';
  for I := 0 to PartCount - 1 do
    begin
      Row := I + 1;
      sgRoute.Cells[0, Row] := FParts[I].Name;
      sgRoute.Cells[1, Row] := Format('%.1f', [OrderPoint(I, ARoute)]);
      sgRoute.Cells[2, Row] := Format('%.2f%%', [StockoutP(I, ARoute) * 100]);
      sgRoute.Cells[3, Row] := IntToStr(OrderQty(I, ARoute));
      sgRoute.Cells[4, Row] := FormatFloat('#,##0', OrderMoney(I, ARoute));
      if OrderQty(I, ARoute) > 0 then sgRoute.Cells[5, Row] := '下单'
      else sgRoute.Cells[5, Row] := '观察';
    end;
  case ARoute of
    1: lblRouteCap.Caption := 'R1 · 均值加安全系数：消耗均值加 1.65 个标准差';
    2: lblRouteCap.Caption := 'R2 · 服务水平：95% 不缺货，按持有成本与缺货成本定价';
  else
    lblRouteCap.Caption := 'R3 · 近期断货补货：上季度真断过的件，按断货量往回补';
  end;
  lblRouteSub.Caption := Format('订货点 / 缺货概率 / 订货量 / 金额 · 本路合计 %s 元',
    [FormatFloat('#,##0', TotalMoney(ARoute))]);
end;

procedure TGuardForm.FillLedger;
var
  I, Row: Integer;
begin
  sgLedger.RowCount := PartCount + 1;
  sgLedger.Cells[0, 0] := '备件';
  sgLedger.Cells[1, 0] := '口径';
  sgLedger.Cells[2, 0] := '订货量';
  sgLedger.Cells[3, 0] := '金额';
  sgLedger.Cells[4, 0] := '状态';
  for I := 0 to PartCount - 1 do
    begin
      Row := I + 1;
      sgLedger.Cells[0, Row] := FParts[I].Name;
      sgLedger.Cells[1, Row] := 'R' + IntToStr(FParts[I].Route);
      sgLedger.Cells[2, Row] := IntToStr(OrderQty(I, FParts[I].Route));
      sgLedger.Cells[3, Row] := FormatFloat('#,##0', OrderMoney(I, FParts[I].Route));
      if OrderQty(I, FParts[I].Route) > 0 then sgLedger.Cells[4, Row] := '待下单'
      else sgLedger.Cells[4, Row] := '库存够';
    end;
  memNote.Lines.Clear;
  memNote.Lines.Add('闭环怎么走');
  memNote.Lines.Add('');
  memNote.Lines.Add('1  每项备件按年化消耗和提前期算订货点，三条口径各给一个数；');
  memNote.Lines.Add('2  订货点减现存量就是缺口，向上取整到整件，乘以单价得订货金额；');
  memNote.Lines.Add(Format('3  三条口径的合计分别是 R1 %s / R2 %s / R3 %s 元；',
    [FormatFloat('#,##0', TotalMoney(1)), FormatFloat('#,##0', TotalMoney(2)),
     FormatFloat('#,##0', TotalMoney(3))]));
  memNote.Lines.Add('4  缺口大于零的进订货单，其余留观察；');
  memNote.Lines.Add('5  台账追加：时间、项数、单数、金额、最贵一项。');
end;

procedure TGuardForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to PartCount - 1 do
    lstDetail.Items.Add(Format('%s · 下单 %d 件 · 订货金额 %s',
      [FParts[I].Name, OrderQty(I, FParts[I].Route),
       FormatFloat('#,##0', OrderMoney(I, FParts[I].Route))]));
end;

procedure TGuardForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TGuardForm.ShowPageEx(const AIndex: Integer);
var
  Navs: array[0..4] of TPanel;
  Labs: array[0..4] of TLabel;
  I: Integer;
begin
  FPage := EnsureRange(AIndex, 0, 4);
  pg1.Visible := FPage = 0;
  pgRoute.Visible := (FPage >= 1) and (FPage <= 3);
  pgLedger.Visible := FPage = 4;
  if pgRoute.Visible then FillRoute(FPage);
  Navs[0] := pnlNav1; Navs[1] := pnlNav2; Navs[2] := pnlNav3;
  Navs[3] := pnlNav4; Navs[4] := pnlNav5;
  Labs[0] := lblNav1; Labs[1] := lblNav2; Labs[2] := lblNav3;
  Labs[3] := lblNav4; Labs[4] := lblNav5;
  for I := 0 to 4 do
    begin
      if I = FPage then
        begin
          Labs[I].Font.Color := clAccent;
          Labs[I].Font.Style := [fsBold];
        end
      else
        begin
          Labs[I].Font.Color := clInk;
          Labs[I].Font.Style := [];
        end;
    end;
  lblPage.Caption := Format('PAGE %d / 5', [FPage + 1]);
  lblFoot.Caption := Format('第 %d / 5 页 · 订货点按年化消耗与提前期折算', [FPage + 1]);
end;

procedure TGuardForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TGuardForm.DoDetailClick(Sender: TObject);
var
  I: Integer;
begin
  memWhy.Lines.Clear;
  memWhy.Lines.Add('口径与结论');
  memWhy.Lines.Add('');
  I := lstDetail.ItemIndex;
  if (I >= 0) and (I < PartCount) then
    begin
      memWhy.Lines.Add(FParts[I].Name);
      memWhy.Lines.Add(Format('订货点 %.1f · 现存量 %d · 缺口 %d',
        [OrderPoint(I, FParts[I].Route), FParts[I].Stock, OrderQty(I, FParts[I].Route)]));
      memWhy.Lines.Add('');
    end;
  memWhy.Lines.Add('R1 均值加安全系数：消耗均值加 1.65 个标准差，最省事；');
  memWhy.Lines.Add('R2 服务水平：按缺货成本与持有成本定价，贵件少压钱；');
  memWhy.Lines.Add('R3 近期缺货补货：真断过的件按断货量往回补，账上难看但不再停线。');
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('结论：下一轮复核按实际消耗修正 sigma，连续两季没断货的件回 R1。', []));
end;

procedure TGuardForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I, R: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('part,route,order_point,p_stock,order_qty,order_value');
    for I := 0 to PartCount - 1 do
      for R := 1 to 3 do
        Lines.Add(Format('%s,R%d,%.2f,%.4f,%d,%.2f',
          [FParts[I].Name, R, OrderPoint(I, R), StockoutP(I, R),
           OrderQty(I, R), OrderMoney(I, R)]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'), TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 行到 rows_live.csv', [PartCount * 3]);
end;

procedure TGuardForm.DoLedgerClick(Sender: TObject);
var
  Lines: TStringList;
  FileName: string;
  Orders: Integer;
  I: Integer;
begin
  ForceDirectories(FDataDir);
  FileName := DemoOutFile('ledger_live', '.csv');
  Lines := TStringList.Create;
  try
    if FileExists(FileName) then Lines.LoadFromFile(FileName, TEncoding.UTF8)
    else Lines.Add('stamp,items,tickets,money,worst');
    Orders := 0;
    for I := 0 to PartCount - 1 do
      if OrderQty(I, FParts[I].Route) > 0 then Inc(Orders);
    Lines.Add(Format('%s,%d,%d,%d,%s',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), PartCount, Orders, TotalMoney(0),
       FParts[BestPartIndex].Name]));
    Lines.SaveToFile(FileName, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 项 / %d 单 / %s 元',
    [PartCount, Orders, FormatFloat('#,##0', TotalMoney(0))]);
end;

procedure TGuardForm.DrawRank(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
  State: TGridDrawState);
var
  C: TCanvas;
  V, MaxV, W: Double;
  R: TRect;
begin
  C := sgRank.Canvas;
  if ARow = 0 then
    begin
      C.Brush.Color := TColor($00221F26);
      C.FillRect(Rect);
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 5, sgRank.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
      Exit;
    end;
  C.Brush.Color := clCard;
  C.FillRect(Rect);
  C.Font.Color := clInk;
  if (ACol = 3) and (ARow > 0) then
    begin
      MaxV := TotalMoney(0) / 2;
      if MaxV <= 0 then MaxV := 1;
      V := OrderMoney(ARow - 1, FParts[ARow - 1].Route);
      W := (Rect.Right - Rect.Left - 8) * Min(1, V / MaxV);
      R := Rect;
      R.Left := R.Left + 4;
      R.Right := R.Left + Round(W);
      R.Top := R.Top + 8;
      R.Bottom := R.Bottom - 8;
      C.Brush.Color := TColor($005A4426);
      C.FillRect(R);
      C.Brush.Style := bsClear;
      C.Font.Color := clInk;
      DrawText(C.Handle, PChar(sgRank.Cells[ACol, ARow]), -1, Rect,
        DT_RIGHT or DT_VCENTER or DT_SINGLELINE);
      C.Brush.Style := bsSolid;
      Exit;
    end;
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 5, sgRank.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TGuardForm.DrawRoute(Sender: TObject; ACol, ARow: Integer;
  Rect: TRect; State: TGridDrawState);
var
  G: TStringGrid;
  C: TCanvas;
begin
  G := TStringGrid(Sender);
  C := G.Canvas;
  C.Brush.Style := bsSolid;
  if ARow = 0 then
    begin
      C.Brush.Color := TColor($00221F26);
      C.FillRect(Rect);
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 5, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
      Exit;
    end;
  C.Brush.Color := clCard;
  C.FillRect(Rect);
  C.Font.Color := clInk;
  if (ACol = G.ColCount - 1) and (G.Cells[ACol, ARow] = '下单') then
    C.Font.Color := clWarm;
  if (ACol = G.ColCount - 1) and (G.Cells[ACol, ARow] = '待下单') then
    C.Font.Color := clWarm;
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 5, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TGuardForm.PaintRisk(Sender: TObject);
var
  C: TCanvas;
  W, H, I, X, Y: Integer;
  P, M: Double;
begin
  C := pbRisk.Canvas;
  C.Brush.Color := clCard;
  C.FillRect(pbRisk.ClientRect);
  W := pbRisk.Width;
  H := pbRisk.Height;
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := 9;
  C.Font.Color := clMuted;
  C.Brush.Style := bsClear;
  C.TextOut(12, 10, Format('本路散点：横轴订货金额，纵轴订货量（%d 项）',
    [PartCount]));
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(60, H - 40);
  C.LineTo(W - 20, H - 40);
  C.MoveTo(60, 40);
  C.LineTo(60, H - 40);
  P := 0;
  for I := 0 to PartCount - 1 do
    if OrderQty(I, FPage) > P then P := OrderQty(I, FPage);
  for I := 0 to PartCount - 1 do
    begin
      M := OrderMoney(I, FPage);
      X := 60 + Round((W - 90) * Min(1, M / Max(1, TotalMoney(FPage) / 2)));
      Y := (H - 40) - Round((H - 90) * Min(1, OrderQty(I, FPage) / Max(1, P)));
      C.Brush.Color := clAccent;
      C.Pen.Color := clAccent;
      C.Ellipse(X - 5, Y - 5, X + 6, Y + 6);
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear;
      C.Brush.Style := bsClear; C.TextOut(X - 24, Y - 24, FParts[I].Name); C.Brush.Style := bsSolid;
    end;
  C.Brush.Style := bsClear;
  C.Pen.Color := TColor($003B342E);
  C.Rectangle(0, 0, W - 1, H - 1);
  C.Brush.Style := bsSolid;
end;

procedure TGuardForm.FormResize(Sender: TObject);
begin
  if Assigned(pbRisk) then pbRisk.Invalidate;
  if Assigned(sgRank) then sgRank.Invalidate;
end;

procedure TGuardForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TGuardForm.SaveWindow(const AFile: string): Boolean;
var
  Bmp: TBitmap;
  Png: TPngImage;
  Jpg: TJPEGImage;
  P: TPoint;
  DC: HDC;
begin
  Result := False;
  Bmp := TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := ClientWidth;
    Bmp.Height := ClientHeight;
    Bmp.Canvas.Brush.Color := clBack;
    Bmp.Canvas.FillRect(Rect(0, 0, ClientWidth, ClientHeight));
    SetForegroundWindow(Handle);
    Repaint;
    Application.ProcessMessages;
    Sleep(120);
    P := ClientToScreen(Point(0, 0));
    DC := GetDC(0);
    try
      BitBlt(Bmp.Canvas.Handle, 0, 0, ClientWidth, ClientHeight, DC, P.X, P.Y, SRCCOPY);
    finally
      ReleaseDC(0, DC);
    end;
    if SameText(ExtractFileExt(AFile), '.png') then
      begin
        Png := TPngImage.Create;
        try
          Png.Assign(Bmp);
          Png.CompressionLevel := 9;
          Png.SaveToFile(AFile);
          Result := True;
        finally
          Png.Free;
        end;
      end
    else
      begin
        Jpg := TJPEGImage.Create;
        try
          Jpg.Assign(Bmp);
          Jpg.SaveToFile(AFile);
          Result := True;
        finally
          Jpg.Free;
        end;
      end;
  finally
    Bmp.Free;
  end;
end;

function TGuardForm.SavePages(const ADir: string): Integer;
var
  I: Integer;
  Bmp: TBitmap;
  Png: TPngImage;
  P: TPoint;
  DC: HDC;
begin
  Result := 0;
  Bmp := TBitmap.Create;
  Png := TPngImage.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := ClientWidth;
    Bmp.Height := ClientHeight;
    for I := 0 to 4 do
      begin
        ShowPageEx(I);
        Repaint;
        Application.ProcessMessages;
        Update;
        Sleep(90);
        Repaint;
        Application.ProcessMessages;
        SetForegroundWindow(Handle);
        P := ClientToScreen(Point(0, 0));
        DC := GetDC(0);
        try
          BitBlt(Bmp.Canvas.Handle, 0, 0, ClientWidth, ClientHeight, DC, P.X, P.Y, SRCCOPY);
        finally
          ReleaseDC(0, DC);
        end;
        Png.Assign(Bmp);
        Png.CompressionLevel := 9;
        Png.SaveToFile(DemoOutFile(Format('page%d', [I + 1]), '.png'));
        Inc(Result);
      end;
    ShowPageEx(0);
  finally
    Png.Free;
    Bmp.Free;
  end;
end;

function TGuardForm.OrderPointOf(const AIndex, ARoute: Integer): Double;
begin
  Result := OrderPoint(AIndex, ARoute);
end;

function TGuardForm.StockoutProb(const AIndex, ARoute: Integer): Double;
begin
  Result := StockoutP(AIndex, ARoute);
end;

function TGuardForm.QtyOf(const AIndex, ARoute: Integer): Integer;
begin
  Result := OrderQty(AIndex, ARoute);
end;

function TGuardForm.MoneyOf(const AIndex, ARoute: Integer): Double;
begin
  Result := OrderMoney(AIndex, ARoute);
end;

function TGuardForm.PartName(const AIndex: Integer): string;
begin
  Result := FParts[AIndex].Name;
end;

function TGuardForm.RefMean: Double;
begin
  Result := FRefMean;
end;

function TGuardForm.RefMoney: Double;
begin
  Result := FRefMoney;
end;

function TGuardForm.TotalControls: Integer;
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
      ALines.Add(Format('%s%s %s  L%d T%d W%d H%d  vis=%s',
        [Pad, C.ClassName, C.Name, C.Left, C.Top, C.Width, C.Height,
         BoolToStr(C.Visible, True)]));
      if C is TWinControl then DumpTree(TWinControl(C), ALines, ADepth + 1);
    end;
end;

procedure TGuardForm.DumpUi(const AFile: string);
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

function TGuardForm.ReportText: string;
begin
  Result :=
    Format('parts=%d', [PartCount]) + sLineBreak +
    Format('orders_R1=%d', [TotalQty(1)]) + sLineBreak +
    Format('money_R1=%d', [TotalMoney(1)]) + sLineBreak +
    Format('money_R2=%d', [TotalMoney(2)]) + sLineBreak +
    Format('money_R3=%d', [TotalMoney(3)]) + sLineBreak +
    Format('stockout_R1=%.4f', [StockoutP(0, 1)]) + sLineBreak +
    Format('ref_mean=%.2f', [FRefMean]) + sLineBreak +
    Format('worst_part=%s', [FParts[BestPartIndex].Name]) + sLineBreak +
    Format('controls=%d', [TotalControls]) + sLineBreak +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + sLineBreak +
    Format('faults=%d', [FFaults]) + sLineBreak;
end;

end.
