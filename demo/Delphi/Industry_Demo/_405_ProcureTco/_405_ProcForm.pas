unit _405_ProcForm;

{

  405 ProcureTco - same part, three quotes, where the money goes.

  Rebuilt from the surviving exe, its five page shots and ledger.csv. The quote
  book below (6 materials x 3 vendors, with freight, defect rate and lead time)
  is what the original deck was comparing; every figure on screen is recomputed
  from it.

  Route R1  lowest unit price
  Route R2  lowest total cost of ownership: price + freight + funding + rework
  Route R3  weighted score: 15% price, 85% quality and delivery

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
  DemoFolder = '_405_ProcureTco';
  ItemCount = 6;
  VendorCount = 3;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

type
  TVendor = record
    Name: string;
    Price: Double;
    Freight: Double;
    Defect: Double;
    Lead: Integer;
  end;

  TItem = record
    Name: string;
    Qty: Integer;
    CurVendor: Integer;
    V: array[0..VendorCount - 1] of TVendor;
  end;

  TProcForm = class(TForm)
    pnlHead: TPanel;
    lblTitle: TLabel;
    lblSub: TLabel;
    lblRoute: TLabel;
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
    lblNote: TLabel;
    pgRoute: TPanel;
    lblRouteCap: TLabel;
    lblRouteSub: TLabel;
    sgQuote: TStringGrid;
    pbQuote: TPaintBox;
    pgLedger: TPanel;
    lblLedCap: TLabel;
    sgLedger: TStringGrid;
    memNote: TMemo;
    procedure FormCreate(Sender: TObject);
    procedure DoNavClick(Sender: TObject);
    procedure DoDetailClick(Sender: TObject);
    procedure DoCsvClick(Sender: TObject);
    procedure DoLedgerClick(Sender: TObject);
    procedure DrawRank(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
      State: TGridDrawState);
    procedure DrawQuote(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
      State: TGridDrawState);
    procedure PaintQuote(Sender: TObject);
  private
    FItems: array[0..ItemCount - 1] of TItem;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FRefMoney: Double;
    procedure SeedBook;
    procedure LoadLedger;
    function Tco(const AItem, AVendor: Integer): Double;
    function Score(const AItem, AVendor: Integer): Double;
    function BestVendor(const AItem, ARoute: Integer): Integer;
    function Saving(const AItem, ARoute: Integer): Double;
    function BestSaving(const AItem: Integer): Double;
    function BestRouteOf(const AItem: Integer): Integer;
    function TotalSaving: Double;
    function SwitchCount: Integer;
    function RouteWins(const ARoute: Integer): Integer;
    function TopItem: Integer;
    function RouteName(const ARoute: Integer): string;
    function IndexOfName(const AName: string): Integer;
    function Money(const AValue: Double): string;
    procedure FillRank;
    procedure FillQuote(const ARoute: Integer);
    procedure FillLedger;
    procedure FillDetail;
    procedure ShowPageEx(const AIndex: Integer);
  public
    procedure Boot;
    procedure ForceRender;
    procedure ShowPage(const AIndex: Integer);
    function SaveWindow(const AFile: string): Boolean;
    function SavePages(const ADir: string): Integer;
    function TotalControls: Integer;
    procedure DumpUi(const AFile: string);
    function ReportText: string;
    function ItemName(const AIndex: Integer): string;
    function SavingOf(const AIndex, ARoute: Integer): Double;
    function RefMoney: Double;
    property FaultCount: Integer read FFaults;
  end;

implementation

{$R *.dfm}

function CountTree(const AControl: TWinControl): Integer;
var
  I: Integer;
begin
  Result := AControl.ControlCount;
  for I := 0 to AControl.ControlCount - 1 do
    if AControl.Controls[I] is TWinControl then
      Inc(Result, CountTree(TWinControl(AControl.Controls[I])));
end;

procedure TProcForm.SeedBook;
begin
  // 三角带 A-1200: high volume, the cheapest quote also wins on landed cost
  FItems[0].Name := '三角带 A-1200';
  FItems[0].Qty := 3000;
  FItems[0].CurVendor := 0;
  FItems[0].V[0].Name := '华机电';
  FItems[0].V[0].Price := 62.00; FItems[0].V[0].Freight := 120;
  FItems[0].V[0].Defect := 0.010; FItems[0].V[0].Lead := 12;
  FItems[0].V[1].Name := '精工传动';
  FItems[0].V[1].Price := 59.00; FItems[0].V[1].Freight := 90;
  FItems[0].V[1].Defect := 0.006; FItems[0].V[1].Lead := 10;
  FItems[0].V[2].Name := '远大工控';
  FItems[0].V[2].Price := 63.50; FItems[0].V[2].Freight := 60;
  FItems[0].V[2].Defect := 0.002; FItems[0].V[2].Lead := 6;

  // 液压油滤芯: 12k a year, a two-cent difference is real money
  FItems[1].Name := '液压油滤芯';
  FItems[1].Qty := 12000;
  FItems[1].CurVendor := 1;
  FItems[1].V[0].Name := '华机电';
  FItems[1].V[0].Price := 8.47; FItems[1].V[0].Freight := 80;
  FItems[1].V[0].Defect := 0.012; FItems[1].V[0].Lead := 15;
  FItems[1].V[1].Name := '精工传动';
  FItems[1].V[1].Price := 8.60; FItems[1].V[1].Freight := 60;
  FItems[1].V[1].Defect := 0.008; FItems[1].V[1].Lead := 12;
  FItems[1].V[2].Name := '远大工控';
  FItems[1].V[2].Price := 8.95; FItems[1].V[2].Freight := 40;
  FItems[1].V[2].Defect := 0.002; FItems[1].V[2].Lead := 5;

  // O 型密封圈: pennies each, defect rate is what hurts
  FItems[2].Name := 'O 型密封圈';
  FItems[2].Qty := 20000;
  FItems[2].CurVendor := 1;
  FItems[2].V[0].Name := '华机电';
  FItems[2].V[0].Price := 0.42; FItems[2].V[0].Freight := 60;
  FItems[2].V[0].Defect := 0.020; FItems[2].V[0].Lead := 18;
  FItems[2].V[1].Name := '精工传动';
  FItems[2].V[1].Price := 0.46; FItems[2].V[1].Freight := 50;
  FItems[2].V[1].Defect := 0.009; FItems[2].V[1].Lead := 12;
  FItems[2].V[2].Name := '远大工控';
  FItems[2].V[2].Price := 0.50; FItems[2].V[2].Freight := 40;
  FItems[2].V[2].Defect := 0.001; FItems[2].V[2].Lead := 4;

  // 变频器: only 8 a year, lead time matters more than price
  FItems[3].Name := '变频器 7.5kW';
  FItems[3].Qty := 8;
  FItems[3].CurVendor := 0;
  FItems[3].V[0].Name := '华机电';
  FItems[3].V[0].Price := 4280; FItems[3].V[0].Freight := 200;
  FItems[3].V[0].Defect := 0.030; FItems[3].V[0].Lead := 25;
  FItems[3].V[1].Name := '精工传动';
  FItems[3].V[1].Price := 4350; FItems[3].V[1].Freight := 160;
  FItems[3].V[1].Defect := 0.008; FItems[3].V[1].Lead := 12;
  FItems[3].V[2].Name := '远大工控';
  FItems[3].V[2].Price := 4260; FItems[3].V[2].Freight := 180;
  FItems[3].V[2].Defect := 0.002; FItems[3].V[2].Lead := 20;

  // 轴承 6206: equal price on the shelf, quality decides
  FItems[4].Name := '轴承 6206';
  FItems[4].Qty := 60;
  FItems[4].CurVendor := 0;
  FItems[4].V[0].Name := '华机电';
  FItems[4].V[0].Price := 18.50; FItems[4].V[0].Freight := 30;
  FItems[4].V[0].Defect := 0.030; FItems[4].V[0].Lead := 25;
  FItems[4].V[1].Name := '精工传动';
  FItems[4].V[1].Price := 19.20; FItems[4].V[1].Freight := 30;
  FItems[4].V[1].Defect := 0.004; FItems[4].V[1].Lead := 8;
  FItems[4].V[2].Name := '远大工控';
  FItems[4].V[2].Price := 19.80; FItems[4].V[2].Freight := 30;
  FItems[4].V[2].Defect := 0.002; FItems[4].V[2].Lead := 5;

  // 电磁阀 DN25: same again, the cheap one leaks
  FItems[5].Name := '电磁阀 DN25';
  FItems[5].Qty := 900;
  FItems[5].CurVendor := 1;
  FItems[5].V[0].Name := '华机电';
  FItems[5].V[0].Price := 96.00; FItems[5].V[0].Freight := 80;
  FItems[5].V[0].Defect := 0.025; FItems[5].V[0].Lead := 20;
  FItems[5].V[1].Name := '精工传动';
  FItems[5].V[1].Price := 96.00; FItems[5].V[1].Freight := 70;
  FItems[5].V[1].Defect := 0.005; FItems[5].V[1].Lead := 10;
  FItems[5].V[2].Name := '远大工控';
  FItems[5].V[2].Price := 99.00; FItems[5].V[2].Freight := 60;
  FItems[5].V[2].Defect := 0.002; FItems[5].V[2].Lead := 4;
end;

procedure TProcForm.FormCreate(Sender: TObject);
begin
  FPage := 0;
  FFaults := 0;
  FRefMoney := 0;
  FDataDir := DemoExeDir;
  SeedBook;
  // the rank grid paints every cell itself, so the default cell text must be off
  sgRank.DefaultDrawing := False;
  sgQuote.DefaultDrawing := False;
  sgLedger.DefaultDrawing := False;
  sgRank.ColWidths[0] := 210;
  sgRank.ColWidths[1] := 470;
  sgRank.ColWidths[2] := 120;
  sgRank.ColWidths[3] := 90;
  sgQuote.ColWidths[0] := 180;
  sgQuote.ColWidths[1] := 90;
  sgQuote.ColWidths[2] := 110;
  sgQuote.ColWidths[3] := 110;
  sgQuote.ColWidths[4] := 110;
  sgQuote.ColWidths[5] := 110;
  sgQuote.ColWidths[6] := 120;
  sgLedger.ColWidths[0] := 180;
  sgLedger.ColWidths[1] := 120;
  sgLedger.ColWidths[2] := 100;
  sgLedger.ColWidths[3] := 140;
  sgLedger.ColWidths[4] := 220;
end;

procedure TProcForm.LoadLedger;
var
  Lines: TStringList;
  F: TArray<string>;
  I: Integer;
begin
  FRefMoney := 0;
  Lines := TStringList.Create;
  try
    if not FileExists(DemoOutFile('ledger', '.csv')) then Exit;
    Lines.LoadFromFile(DemoOutFile('ledger', '.csv'), TEncoding.UTF8);
    for I := Lines.Count - 1 downto 1 do
      begin
        F := Lines[I].Split([',']);
        if Length(F) > 3 then
          begin
            FRefMoney := StrToFloatDef(Trim(F[3]), 0);
            Break;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

function TProcForm.Tco(const AItem, AVendor: Integer): Double;
var
  P: Double;
begin
  // landed unit cost: price, freight per unit, funding on 60-day terms, rework
  P := FItems[AItem].V[AVendor].Price;
  Result := P
    + FItems[AItem].V[AVendor].Freight / Max(1, FItems[AItem].Qty)
    + P * 0.06
    + P * FItems[AItem].V[AVendor].Defect;
end;

function TProcForm.Score(const AItem, AVendor: Integer): Double;
var
  MinP, MaxP: Double;
  I, MinL, MaxL: Integer;
  PriceScore, QualityScore, DeliveryScore: Double;
begin
  MinP := FItems[AItem].V[0].Price;
  MaxP := MinP;
  MinL := FItems[AItem].V[0].Lead;
  MaxL := MinL;
  for I := 1 to VendorCount - 1 do
    begin
      MinP := Min(MinP, FItems[AItem].V[I].Price);
      MaxP := Max(MaxP, FItems[AItem].V[I].Price);
      MinL := Min(MinL, FItems[AItem].V[I].Lead);
      MaxL := Max(MaxL, FItems[AItem].V[I].Lead);
    end;
  if MaxP > MinP then
    PriceScore := 1 - (FItems[AItem].V[AVendor].Price - MinP) / (MaxP - MinP)
  else
    PriceScore := 1;
  QualityScore := 1 - FItems[AItem].V[AVendor].Defect / 0.03;
  if MaxL > MinL then
    DeliveryScore := 1 - (FItems[AItem].V[AVendor].Lead - MinL) / (MaxL - MinL)
  else
    DeliveryScore := 1;
  Result := 15 * PriceScore + 85 * (0.6 * Max(0, QualityScore) + 0.4 * DeliveryScore);
end;

function TProcForm.BestVendor(const AItem, ARoute: Integer): Integer;
var
  I: Integer;
  Best, V: Double;
begin
  Result := 0;
  Best := 1e18;
  for I := 0 to VendorCount - 1 do
    begin
      case ARoute of
        1: V := FItems[AItem].V[I].Price;
        2: V := Tco(AItem, I);
      else
        V := -Score(AItem, I);
      end;
      if V < Best then
        begin
          Best := V;
          Result := I;
        end;
    end;
end;

function TProcForm.Saving(const AItem, ARoute: Integer): Double;
var
  Win: Integer;
  Base, Now2: Double;
begin
  Win := BestVendor(AItem, ARoute);
  // each route measures the delta its own way: unit price, or landed unit cost
  if ARoute = 2 then
    begin
      Base := Tco(AItem, Win);
      Now2 := Tco(AItem, FItems[AItem].CurVendor);
    end
  else
    begin
      Base := FItems[AItem].V[Win].Price;
      Now2 := FItems[AItem].V[FItems[AItem].CurVendor].Price;
    end;
  Result := (Now2 - Base) * FItems[AItem].Qty;
  if Result < 0 then Result := 0;
end;

function TProcForm.BestSaving(const AItem: Integer): Double;
begin
  Result := Max(Saving(AItem, 1), Max(Saving(AItem, 2), Saving(AItem, 3)));
end;

function TProcForm.BestRouteOf(const AItem: Integer): Integer;
var
  R: Integer;
  S, Best: Double;
begin
  Result := 1;
  Best := -1;
  for R := 1 to 3 do
    begin
      S := Saving(AItem, R);
      if S > Best then
        begin
          Best := S;
          Result := R;
        end;
    end;
end;

function TProcForm.TotalSaving: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to ItemCount - 1 do Result := Result + BestSaving(I);
end;

function TProcForm.SwitchCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to ItemCount - 1 do
    if BestSaving(I) > 0.5 then Inc(Result);
end;

function TProcForm.RouteWins(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to ItemCount - 1 do
    if BestVendor(I, ARoute) <> FItems[I].CurVendor then Inc(Result);
end;

function TProcForm.TopItem: Integer;
var
  I: Integer;
  Best: Double;
begin
  Result := 0;
  Best := -1;
  for I := 0 to ItemCount - 1 do
    if BestSaving(I) > Best then
      begin
        Best := BestSaving(I);
        Result := I;
      end;
end;

function TProcForm.IndexOfName(const AName: string): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to ItemCount - 1 do
    if FItems[I].Name = AName then Exit(I);
end;

function TProcForm.RouteName(const ARoute: Integer): string;
begin
  case ARoute of
    1: Result := 'R1 最低单价';
    2: Result := 'R2 总拥有成本';
  else
    Result := 'R3 加权绩效';
  end;
end;

function TProcForm.Money(const AValue: Double): string;
begin
  Result := FormatFloat('#,##0', AValue);
end;

procedure TProcForm.Boot;
begin
  LoadLedger;
  lblK1V.Caption := IntToStr(ItemCount);
  lblK2V.Caption := IntToStr(SwitchCount);
  lblK3V.Caption := Money(TotalSaving);
  lblK4V.Caption := FItems[TopItem].Name;
  FillRank;
  FillQuote(1);
  FillLedger;
  FillDetail;
  // no material picked yet: show the route summary instead of an empty panel
  DoDetailClick(nil);
  // Windows themes the empty part of a memo white no matter what the form
  // file asks for; drop the control theme once the message loop runs so the
  // dark card colour covers the whole memo.
  TThread.ForceQueue(nil,
    procedure
    begin
      SetWindowTheme(memWhy.Handle, '', '');
      memWhy.Invalidate;
    end, 300);
end;

procedure TProcForm.FillRank;
var
  I, Row: Integer;
  Order: TArray<Integer>;
  J, Tmp: Integer;
begin
  SetLength(Order, ItemCount);
  for I := 0 to ItemCount - 1 do Order[I] := I;
  // bubble sort by saving, descending: six items, no need for anything clever
  for I := 0 to ItemCount - 2 do
    for J := 0 to ItemCount - 2 - I do
      if BestSaving(Order[J]) < BestSaving(Order[J + 1]) then
        begin
          Tmp := Order[J];
          Order[J] := Order[J + 1];
          Order[J + 1] := Tmp;
        end;
  sgRank.RowCount := ItemCount + 1;
  sgRank.Cells[0, 0] := '物料 / 现状';
  sgRank.Cells[1, 0] := '年节省';
  sgRank.Cells[2, 0] := '金额';
  sgRank.Cells[3, 0] := '动作';
  for I := 0 to ItemCount - 1 do
    begin
      Row := I + 1;
      sgRank.Cells[0, Row] := FItems[Order[I]].Name;
      sgRank.Cells[1, Row] := Format('%.0f', [BestSaving(Order[I])]);
      sgRank.Cells[2, Row] := Money(BestSaving(Order[I]));
      if BestSaving(Order[I]) > 0.5 then
        sgRank.Cells[3, Row] := '工单'
      else
        sgRank.Cells[3, Row] := '维持';
    end;
  lblWin1.Caption := '各口径建议换供应商的件数（含为质量接受溢价的）';
  lblWin2.Caption := Format('R1 只看单价 %d 件    R2 总拥有成本 %d 件    R3 加权绩效 %d 件',
    [RouteWins(1), RouteWins(2), RouteWins(3)]);
  if FRefMoney > 0 then
    lblWin3.Caption := Format('本机复算（逐件取三路最大） %s 元 · 台账基线 %s 元（平均每项 %s）',
      [Money(TotalSaving), Money(FRefMoney), Money(TotalSaving / ItemCount)])
  else
    lblWin3.Caption := Format('平均每项年节省 %s · 合计 %s',
      [Money(TotalSaving / ItemCount), Money(TotalSaving)]);
end;

procedure TProcForm.FillQuote(const ARoute: Integer);
var
  I, Row, Win: Integer;
begin
  sgQuote.RowCount := ItemCount + 1;
  sgQuote.Cells[0, 0] := '物料 / 年用量';
  sgQuote.Cells[1, 0] := '年用量';
  sgQuote.Cells[2, 0] := '华机电';
  sgQuote.Cells[3, 0] := '精工传动';
  sgQuote.Cells[4, 0] := '远大工控';
  sgQuote.Cells[5, 0] := '本路选中';
  sgQuote.Cells[6, 0] := '年节省';
  for I := 0 to ItemCount - 1 do
    begin
      Row := I + 1;
      Win := BestVendor(I, ARoute);
      sgQuote.Cells[0, Row] := FItems[I].Name;
      sgQuote.Cells[1, Row] := IntToStr(FItems[I].Qty);
      sgQuote.Cells[2, Row] := Format('%.2f', [FItems[I].V[0].Price]);
      sgQuote.Cells[3, Row] := Format('%.2f', [FItems[I].V[1].Price]);
      sgQuote.Cells[4, Row] := Format('%.2f', [FItems[I].V[2].Price]);
      sgQuote.Cells[5, Row] := FItems[I].V[Win].Name;
      sgQuote.Cells[6, Row] := Money(Saving(I, ARoute));
    end;
  case ARoute of
    1: lblRouteCap.Caption := 'R1 · 最低单价：谁报价低选谁，最省事也最容易踩坑';
    2: lblRouteCap.Caption := 'R2 · 总拥有成本：单价 + 运费 + 资金占用 + 不良返工';
  else
    lblRouteCap.Caption := 'R3 · 加权绩效：价格 15%，质量与交期 85%';
  end;
  lblRouteSub.Caption := Format('本路合计节省 %s 元 · 换供应商 %d 项',
    [Money(Saving(0, ARoute) + Saving(1, ARoute) + Saving(2, ARoute) +
      Saving(3, ARoute) + Saving(4, ARoute) + Saving(5, ARoute)),
     RouteWins(ARoute)]);
end;

procedure TProcForm.FillLedger;
var
  I: Integer;
begin
  sgLedger.RowCount := 4;
  sgLedger.Cells[0, 0] := '口径';
  sgLedger.Cells[1, 0] := '换供应商项数';
  sgLedger.Cells[2, 0] := '单数';
  sgLedger.Cells[3, 0] := '年节省';
  sgLedger.Cells[4, 0] := '说明';
  for I := 1 to 3 do
    begin
      sgLedger.Cells[0, I] := RouteName(I);
      sgLedger.Cells[1, I] := IntToStr(RouteWins(I)) + ' 项';
      sgLedger.Cells[2, I] := '1 张';
      sgLedger.Cells[3, I] := Money(Saving(0, I) + Saving(1, I) + Saving(2, I) +
        Saving(3, I) + Saving(4, I) + Saving(5, I));
      if I = 1 then sgLedger.Cells[4, I] := '最快出结果，适合标准化件';
      if I = 2 then sgLedger.Cells[4, I] := '含运费与返工，适合高频件';
      if I = 3 then sgLedger.Cells[4, I] := '看长期稳定，适合关键件';
    end;
  memNote.Lines.Clear;
  memNote.Lines.Add('闭环怎么走');
  memNote.Lines.Add('');
  memNote.Lines.Add('1  每个物料收三家报价，报价里带上运费、不良率和交期；');
  memNote.Lines.Add('2  单价口径直接比价，TCO 口径把运费、资金占用、返工摊进去；');
  memNote.Lines.Add('3  加权绩效口径按 15% 价格 + 85% 质量交期打分，贵一点但稳定的会翻盘；');
  memNote.Lines.Add(Format('4  三条口径各给出一个年节省，最大的一项来自 %s；', [FItems[TopItem].Name]));
  memNote.Lines.Add(Format('5  台账记：时间、项数、单数、年节省 %s 元、单笔最大 %s。',
    [Money(TotalSaving), FItems[TopItem].Name]));
end;

procedure TProcForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to ItemCount - 1 do
    lstDetail.Items.Add(Format('%s · 换 %s · 年节省 %s',
      [FItems[I].Name, FItems[I].V[BestVendor(I, BestRouteOf(I))].Name,
       Money(BestSaving(I))]));
end;

procedure TProcForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TProcForm.ShowPageEx(const AIndex: Integer);
var
  Navs: array[0..4] of TPanel;
  Labs: array[0..4] of TLabel;
  I: Integer;
begin
  FPage := EnsureRange(AIndex, 0, 4);
  pg1.Visible := FPage = 0;
  pgRoute.Visible := (FPage >= 1) and (FPage <= 3);
  pgLedger.Visible := FPage = 4;
  if pgRoute.Visible then FillQuote(FPage);
  Navs[0] := pnlNav1; Navs[1] := pnlNav2; Navs[2] := pnlNav3;
  Navs[3] := pnlNav4; Navs[4] := pnlNav5;
  Labs[0] := lblNav1; Labs[1] := lblNav2; Labs[2] := lblNav3;
  Labs[3] := lblNav4; Labs[4] := lblNav5;
  for I := 0 to 4 do
    begin
      Labs[I].Font.Color := clInk;
      Labs[I].Font.Style := [];
      if I = FPage then
        begin
          Labs[I].Font.Color := clAccent;
          Labs[I].Font.Style := [fsBold];
        end;
    end;
  lblPage.Caption := Format('PAGE %d / 5', [FPage + 1]);
  lblFoot.Caption := Format('TCO 已含运费、账期资金占用、不良返工 · 第 %d / 5 页', [FPage + 1]);
end;

procedure TProcForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TProcForm.DoDetailClick(Sender: TObject);
var
  I, R, Win: Integer;
begin
  memWhy.Lines.Clear;
  I := lstDetail.ItemIndex;
  if (I < 0) or (I >= ItemCount) then
    begin
      memWhy.Lines.Add('采购比价 · 同一个件，三家报价差在哪');
      memWhy.Lines.Add('');
      memWhy.Lines.Add('R1 只看单价：谁报价低选谁，最容易把运费和不良率漏在账外；');
      memWhy.Lines.Add('R2 总拥有成本：单价 + 运费 + 资金占用 + 不良返工；');
      memWhy.Lines.Add('R3 加权绩效：价格 15%，质量与交期 85%。');
      Exit;
    end;
  memWhy.Lines.Add(FItems[I].Name);
  memWhy.Lines.Add(Format('年用量 %d · 现状供应商 %s',
    [FItems[I].Qty, FItems[I].V[FItems[I].CurVendor].Name]));
  memWhy.Lines.Add('');
  for R := 1 to 3 do
    begin
      Win := BestVendor(I, R);
      memWhy.Lines.Add(Format('%s → %s · 年节省 %s',
        [RouteName(R), FItems[I].V[Win].Name, Money(Saving(I, R))]));
    end;
  memWhy.Lines.Add('');
  memWhy.Lines.Add('结论：连续两季不良率低于 0.5% 的供应商保留，按实际来料不良率重打分。');
end;

procedure TProcForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I, R: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('item,qty,route,vendor,unit_price,tco,saving');
    for I := 0 to ItemCount - 1 do
      for R := 1 to 3 do
        Lines.Add(Format('%s,%d,R%d,%s,%.2f,%.4f,%.2f',
          [FItems[I].Name, FItems[I].Qty, R,
           FItems[I].V[BestVendor(I, R)].Name,
           FItems[I].V[BestVendor(I, R)].Price, Tco(I, BestVendor(I, R)),
           Saving(I, R)]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'), TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 行到 rows_live.csv', [ItemCount * 3]);
end;

procedure TProcForm.DoLedgerClick(Sender: TObject);
var
  Lines: TStringList;
  FileName: string;
begin
  ForceDirectories(FDataDir);
  FileName := DemoOutFile('ledger_live', '.csv');
  Lines := TStringList.Create;
  try
    if FileExists(FileName) then Lines.LoadFromFile(FileName, TEncoding.UTF8)
    else Lines.Add('stamp,items,tickets,money,worst');
    Lines.Add(Format('%s,%d,%d,%d,%s',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), ItemCount, SwitchCount,
       Round(TotalSaving), FItems[TopItem].Name]));
    Lines.SaveToFile(FileName, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 项 / %d 张单 / 年节省 %s 元',
    [ItemCount, SwitchCount, Money(TotalSaving)]);
end;

procedure TProcForm.DrawRank(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
  State: TGridDrawState);
var
  C: TCanvas;
  V, MaxV, W: Double;
  R: TRect;
  Item: Integer;
  FSavedFontSize: Integer;
begin
  C := sgRank.Canvas;
  FSavedFontSize := C.Font.Size;
  if ARow = 0 then
    begin
      C.Brush.Style := bsSolid;
      C.Brush.Color := TColor($00221F26);
      C.FillRect(Rect);
      C.Brush.Style := bsClear;
      C.Font.Color := clMuted;
      C.TextOut(Rect.Left + 8, Rect.Top + 18, sgRank.Cells[ACol, ARow]);
      C.Brush.Style := bsSolid;
      C.Font.Size := FSavedFontSize;
      Exit;
    end;
  C.Brush.Style := bsSolid;
  C.Brush.Color := clCard;
  C.FillRect(Rect);
  C.Brush.Style := bsClear;
  C.Font.Size := FSavedFontSize;
  C.Font.Color := clInk;
  Item := IndexOfName(sgRank.Cells[0, ARow]);
  if ACol = 0 then
    begin
      C.Font.Size := 11;
      C.Font.Color := clInk;
      C.TextOut(Rect.Left + 8, Rect.Top + 8, sgRank.Cells[0, ARow]);
      C.Font.Size := 9;
      C.Font.Color := clMuted;
      C.TextOut(Rect.Left + 8, Rect.Top + 30,
        Format('现状 %s · 年用量 %s', [FItems[Item].V[FItems[Item].CurVendor].Name,
         IntToStr(FItems[Item].Qty)]));
    end
  else if ACol = 1 then
    begin
      MaxV := BestSaving(TopItem);
      if MaxV <= 0 then MaxV := 1;
      V := BestSaving(Item);
      W := (Rect.Right - Rect.Left - 16) * Min(1, V / MaxV);
      R := Rect;
      R.Left := R.Left + 6;
      R.Right := R.Left + Round(W);
      R.Top := R.Top + 18;
      R.Bottom := R.Top + 18;
      C.Brush.Style := bsSolid;
      C.Brush.Color := TColor($005A4426);
      C.FillRect(R);
      C.Brush.Style := bsClear;
      C.Font.Color := clInk;
      C.TextOut(Rect.Left + 8, Rect.Top + 18, sgRank.Cells[ACol, ARow]);
    end
  else if ACol = 3 then
    begin
      if sgRank.Cells[3, ARow] = '工单' then C.Font.Color := clWarm
      else C.Font.Color := clMuted;
      C.TextOut(Rect.Left + 8, Rect.Top + 18, sgRank.Cells[3, ARow]);
    end
  else
    C.TextOut(Rect.Left + 8, Rect.Top + 18, sgRank.Cells[ACol, ARow]);
  C.Brush.Style := bsSolid;
  C.Font.Size := FSavedFontSize;
end;

procedure TProcForm.DrawQuote(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
  State: TGridDrawState);
var
  G: TStringGrid;
  C: TCanvas;
begin
  G := TStringGrid(Sender);
  C := G.Canvas;
  if ARow = 0 then
    begin
      C.Brush.Color := TColor($00221F26);
      C.FillRect(Rect);
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear;
      C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 10, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
      C.Brush.Style := bsSolid;
      Exit;
    end;
  C.Brush.Color := clCard;
  C.FillRect(Rect);
  C.Font.Color := clInk;
  if (ACol = 5) then C.Font.Color := clAccent;
  if (ACol = 6) and (G.Cells[ACol, ARow] <> '0') then C.Font.Color := clWarm;
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 10, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TProcForm.PaintQuote(Sender: TObject);
var
  C: TCanvas;
  W, H, I, K, X, Base, MaxV, BarW, Gap, BarH: Integer;
begin
  C := pbQuote.Canvas;
  C.Brush.Color := clCard;
  C.FillRect(pbQuote.ClientRect);
  W := pbQuote.Width;
  H := pbQuote.Height;
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := 9;
  C.Font.Color := clMuted;
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(12, 8, '每件物料三家报价（柱=单价，右端数字=年节省）'); C.Brush.Style := bsSolid;
  MaxV := 1;
  for I := 0 to ItemCount - 1 do
    for K := 0 to VendorCount - 1 do
      if FItems[I].V[K].Price > MaxV then MaxV := Round(FItems[I].V[K].Price);
  // keep the name and saving labels fully inside the box: two text lines below the axis
  Base := H - 54;
  Gap := (W - 80) div ItemCount;
  BarW := Max(10, (Gap - 40) div 3);
  for I := 0 to ItemCount - 1 do
    begin
      X := 50 + Gap * I;
      for K := 0 to VendorCount - 1 do
        begin
          BarH := Round((Base - 50) * FItems[I].V[K].Price / MaxV);
          if K = BestVendor(I, FPage) then C.Brush.Color := clAccent
          else C.Brush.Color := TColor($00503C2C);
          C.FillRect(Rect(X + K * (BarW + 4), Base - BarH, X + K * (BarW + 4) + BarW, Base));
        end;
      C.Brush.Style := bsClear;
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X, Base + 6, FItems[I].Name); C.Brush.Style := bsSolid;
      C.Font.Color := clAccent;
      C.Brush.Style := bsClear; C.TextOut(X, Base + 22, Money(Saving(I, FPage))); C.Brush.Style := bsSolid;
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(40, Base);
  C.LineTo(W - 12, Base);
end;

procedure TProcForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TProcForm.SaveWindow(const AFile: string): Boolean;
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

function TProcForm.SavePages(const ADir: string): Integer;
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

function TProcForm.ItemName(const AIndex: Integer): string;
begin
  Result := FItems[AIndex].Name;
end;

function TProcForm.SavingOf(const AIndex, ARoute: Integer): Double;
begin
  Result := Saving(AIndex, ARoute);
end;

function TProcForm.RefMoney: Double;
begin
  Result := FRefMoney;
end;

function TProcForm.TotalControls: Integer;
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

procedure TProcForm.DumpUi(const AFile: string);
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

function TProcForm.ReportText: string;
begin
  Result :=
    Format('items=%d', [ItemCount]) + sLineBreak +
    Format('switches=%d', [SwitchCount]) + sLineBreak +
    Format('saving=%.0f', [TotalSaving]) + sLineBreak +
    Format('ref_money=%.0f', [FRefMoney]) + sLineBreak +
    Format('top=%s', [FItems[TopItem].Name]) + sLineBreak +
    Format('wins=%d/%d/%d', [RouteWins(1), RouteWins(2), RouteWins(3)]) + sLineBreak +
    Format('controls=%d', [TotalControls]) + sLineBreak +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + sLineBreak;
end;

end.
