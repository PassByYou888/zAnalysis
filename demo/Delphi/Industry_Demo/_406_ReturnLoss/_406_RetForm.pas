unit _406_RetForm;

{

  406 ReturnLoss - what returns cost in margin, and where it comes from.

  Rebuilt from the surviving exe, its five page shots, 406_rows.csv and
  ledger.csv. The CSV carries eight items with units returned, order value,
  margin lost, the dominant cause and whether a fix ticket was opened.

  Three ways to look at the same eight rows:
    by cause      description / quality / no reason recorded
    by money      sort on margin lost, fix the biggest first
    by action     only the ones with a concrete fix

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
  DemoFolder = '_406_ReturnLoss';
  ItemCount = 8;
  CauseCount = 3;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

type
  TItem = record
    Good: string;
    Units: Integer;
    Value: Double;
    Loss: Double;
    Cause: string;
    Ticket: Boolean;
    Action: string;
  end;

  TRetForm = class(TForm)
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
    lblCap: TLabel;
    sgMain: TStringGrid;
    pnlWin: TPanel;
    lblWin1: TLabel;
    lblWin2: TLabel;
    lblWin3: TLabel;
    lblNote: TLabel;
    pgCause: TPanel;
    lblCauseCap: TLabel;
    lblCauseSub: TLabel;
    sgCause: TStringGrid;
    pbCause: TPaintBox;
    pgItem: TPanel;
    lblItemCap: TLabel;
    lblItemSub: TLabel;
    sgItem: TStringGrid;
    pgAction: TPanel;
    lblActCap: TLabel;
    lblActSub: TLabel;
    sgAction: TStringGrid;
    pgLedger: TPanel;
    lblLedCap: TLabel;
    sgLedger: TStringGrid;
    memNote: TMemo;
    procedure FormCreate(Sender: TObject);
    procedure DoNavClick(Sender: TObject);
    procedure DoDetailClick(Sender: TObject);
    procedure DoCsvClick(Sender: TObject);
    procedure DoLedgerClick(Sender: TObject);
    procedure DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
      State: TGridDrawState);
    procedure PaintCause(Sender: TObject);
  private
    FItems: array[0..ItemCount - 1] of TItem;
    FOrder: array[0..ItemCount - 1] of Integer;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FRefMoney: Double;
    FLoad: Integer;
    procedure LoadRows;
    procedure LoadLedger;
    procedure SortByLoss;
    function TotalLoss: Double;
    function TicketCount: Integer;
    function TicketLoss: Double;
    function TopItem: Integer;
    function CauseLoss(const ACause: string): Double;
    function CauseUnits(const ACause: string): Integer;
    function CauseName(const ACause: string): string;
    function Money(const AValue: Double): string;
    function FlagStr(const AFlag: Boolean): string;
    procedure FillMain;
    procedure FillCause;
    procedure FillItem;
    procedure FillAction;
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
    function LossOf(const AIndex: Integer): Double;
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

procedure TRetForm.FormCreate(Sender: TObject);
begin
  FPage := 0;
  FFaults := 0;
  FLoad := 0;
  FRefMoney := 0;
  FDataDir := DemoExeDir;
  memWhy.Color := clCard;
  memNote.Color := clCard;
  sgMain.ColWidths[0] := 190;
  sgMain.ColWidths[1] := 90;
  sgMain.ColWidths[2] := 130;
  sgMain.ColWidths[3] := 200;
  sgMain.ColWidths[4] := 90;
  sgMain.ColWidths[5] := 150;
  sgCause.ColWidths[0] := 220;
  sgCause.ColWidths[1] := 120;
  sgCause.ColWidths[2] := 150;
  sgCause.ColWidths[3] := 120;
  sgItem.ColWidths[0] := 190;
  sgItem.ColWidths[1] := 100;
  sgItem.ColWidths[2] := 130;
  sgItem.ColWidths[3] := 150;
  sgItem.ColWidths[4] := 150;
  sgItem.ColWidths[5] := 130;
  sgAction.ColWidths[0] := 190;
  sgAction.ColWidths[1] := 120;
  sgAction.ColWidths[2] := 150;
  sgAction.ColWidths[3] := 230;
  sgAction.ColWidths[4] := 120;
  sgLedger.ColWidths[0] := 220;
  sgLedger.ColWidths[1] := 120;
  sgLedger.ColWidths[2] := 150;
  sgLedger.ColWidths[3] := 220;
end;

procedure TRetForm.LoadRows;
var
  Lines: TStringList;
  F: TArray<string>;
  I, R: Integer;
  NameZh: array[0..ItemCount - 1] of string;
begin
  // the CSV keeps the English SKU keys; the deck showed the Chinese names
  NameZh[0] := '羽绒服';
  NameZh[1] := '无线耳机';
  NameZh[2] := '陶瓷餐具';
  NameZh[3] := '跑步鞋';
  NameZh[4] := '四件套床品';
  NameZh[5] := '咖啡机';
  NameZh[6] := '玩具车';
  NameZh[7] := '精华 30ml';
  FLoad := 0;
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(DemoOutFile('406_rows', '.csv'), TEncoding.UTF8);
    for I := 1 to Min(Lines.Count - 1, ItemCount) do
      begin
        F := Lines[I].Split([',']);
        if Length(F) < 8 then Continue;
        R := I - 1;
        FItems[R].Good := NameZh[R];
        FItems[R].Units := StrToIntDef(Trim(F[1]), 0);
        FItems[R].Value := StrToFloatDef(Trim(F[2]), 0);
        FItems[R].Loss := StrToFloatDef(Trim(F[3]), 0);
        FItems[R].Cause := Trim(F[4]);
        FItems[R].Ticket := SameText(Trim(F[6]), 'yes');
        FItems[R].Action := Trim(F[7]);
        Inc(FLoad);
      end;
  finally
    Lines.Free;
  end;
  if FLoad = 0 then
    raise Exception.Create('406_rows.csv missing or unreadable: ' + FDataDir);
end;

procedure TRetForm.LoadLedger;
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

procedure TRetForm.SortByLoss;
var
  I, J, T: Integer;
begin
  for I := 0 to ItemCount - 1 do FOrder[I] := I;
  for I := 0 to ItemCount - 2 do
    for J := 0 to ItemCount - 2 - I do
      if FItems[FOrder[J]].Loss < FItems[FOrder[J + 1]].Loss then
        begin
          T := FOrder[J];
          FOrder[J] := FOrder[J + 1];
          FOrder[J + 1] := T;
        end;
end;

function TRetForm.TotalLoss: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to ItemCount - 1 do Result := Result + FItems[I].Loss;
end;

function TRetForm.TicketCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to ItemCount - 1 do
    if FItems[I].Ticket then Inc(Result);
end;

function TRetForm.TicketLoss: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to ItemCount - 1 do
    if FItems[I].Ticket then Result := Result + FItems[I].Loss;
end;

function TRetForm.TopItem: Integer;
var
  I: Integer;
begin
  Result := FOrder[0];
  for I := 0 to ItemCount - 1 do
    if FItems[I].Loss > FItems[Result].Loss then Result := I;
end;

function TRetForm.CauseName(const ACause: string): string;
begin
  if SameText(ACause, 'description') then Result := '描述不符'
  else if SameText(ACause, 'quality') then Result := '质量问题'
  else Result := '未填原因';
end;

function TRetForm.CauseLoss(const ACause: string): Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to ItemCount - 1 do
    if CauseName(FItems[I].Cause) = ACause then Result := Result + FItems[I].Loss;
end;

function TRetForm.CauseUnits(const ACause: string): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to ItemCount - 1 do
    if CauseName(FItems[I].Cause) = ACause then Inc(Result, FItems[I].Units);
end;

function TRetForm.FlagStr(const AFlag: Boolean): string;
begin
  if AFlag then Result := 'yes' else Result := 'no';
end;

function TRetForm.Money(const AValue: Double): string;
begin
  Result := FormatFloat('#,##0', AValue);
end;

procedure TRetForm.Boot;
begin
  LoadRows;
  LoadLedger;
  SortByLoss;
  lblK1V.Caption := IntToStr(FLoad);
  lblK2V.Caption := IntToStr(TicketCount);
  lblK3V.Caption := Money(TotalLoss);
  lblK4V.Caption := FItems[TopItem].Good;
  FillMain;
  FillCause;
  FillItem;
  FillAction;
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

procedure TRetForm.FillMain;
var
  I, Row: Integer;
begin
  sgMain.RowCount := ItemCount + 1;
  sgMain.Cells[0, 0] := '单品 / 退货件数';
  sgMain.Cells[1, 0] := '退货件数';
  sgMain.Cells[2, 0] := '订单金额';
  sgMain.Cells[3, 0] := '毛利损失';
  sgMain.Cells[4, 0] := '主因';
  sgMain.Cells[5, 0] := '动作';
  for I := 0 to ItemCount - 1 do
    begin
      Row := I + 1;
      sgMain.Cells[0, Row] := FItems[FOrder[I]].Good;
      sgMain.Cells[1, Row] := IntToStr(FItems[FOrder[I]].Units);
      sgMain.Cells[2, Row] := Money(FItems[FOrder[I]].Value);
      sgMain.Cells[3, Row] := Money(FItems[FOrder[I]].Loss);
      sgMain.Cells[4, Row] := CauseName(FItems[FOrder[I]].Cause);
      if FItems[FOrder[I]].Ticket then
        sgMain.Cells[5, Row] := FItems[FOrder[I]].Action
      else
        sgMain.Cells[5, Row] := '未开单';
    end;
  lblWin2.Caption := Format('主因 3 类 · 已开单 %d 件 · 未开单 %d 件',
    [TicketCount, ItemCount - TicketCount]);
  if FRefMoney > 0 then
    lblWin3.Caption := Format('本机复算 %s 元 · 台账基线 %s 元 · 已开单损失占比 %.0f%%',
      [Money(TotalLoss), Money(FRefMoney), TicketLoss / Max(1, TotalLoss) * 100])
  else
    lblWin3.Caption := Format('已开单损失占比 %.0f%%',
      [TicketLoss / Max(1, TotalLoss) * 100]);
end;

procedure TRetForm.FillCause;
var
  I: Integer;
  Names: array[0..2] of string;
begin
  Names[0] := '描述不符';
  Names[1] := '质量问题';
  Names[2] := '未填原因';
  sgCause.RowCount := CauseCount + 1;
  sgCause.Cells[0, 0] := '主因';
  sgCause.Cells[1, 0] := '退货件数';
  sgCause.Cells[2, 0] := '毛利损失';
  sgCause.Cells[3, 0] := '占比';
  for I := 0 to CauseCount - 1 do
    begin
      sgCause.Cells[0, I + 1] := Names[I];
      sgCause.Cells[1, I + 1] := IntToStr(CauseUnits(Names[I]));
      sgCause.Cells[2, I + 1] := Money(CauseLoss(Names[I]));
      sgCause.Cells[3, I + 1] := Format('%.0f%%',
        [CauseLoss(Names[I]) / Max(1, TotalLoss) * 100]);
    end;
end;

procedure TRetForm.FillItem;
var
  I: Integer;
begin
  sgItem.RowCount := ItemCount + 1;
  sgItem.Cells[0, 0] := '单品';
  sgItem.Cells[1, 0] := '退货件数';
  sgItem.Cells[2, 0] := '订单金额';
  sgItem.Cells[3, 0] := '毛利损失';
  sgItem.Cells[4, 0] := '单件损失';
  sgItem.Cells[5, 0] := '占总额';
  for I := 0 to ItemCount - 1 do
    begin
      sgItem.Cells[0, I + 1] := FItems[FOrder[I]].Good;
      sgItem.Cells[1, I + 1] := IntToStr(FItems[FOrder[I]].Units);
      sgItem.Cells[2, I + 1] := Money(FItems[FOrder[I]].Value);
      sgItem.Cells[3, I + 1] := Money(FItems[FOrder[I]].Loss);
      sgItem.Cells[4, I + 1] := Format('%.2f',
        [FItems[FOrder[I]].Loss / Max(1, FItems[FOrder[I]].Units)]);
      sgItem.Cells[5, I + 1] := Format('%.0f%%',
        [FItems[FOrder[I]].Loss / Max(1, TotalLoss) * 100]);
    end;
end;

procedure TRetForm.FillAction;
var
  I, Row: Integer;
begin
  sgAction.RowCount := TicketCount + 1;
  sgAction.Cells[0, 0] := '单品';
  sgAction.Cells[1, 0] := '毛利损失';
  sgAction.Cells[2, 0] := '主因';
  sgAction.Cells[3, 0] := '修法';
  sgAction.Cells[4, 0] := '优先级';
  Row := 1;
  for I := 0 to ItemCount - 1 do
    if FItems[FOrder[I]].Ticket then
      begin
        sgAction.Cells[0, Row] := FItems[FOrder[I]].Good;
        sgAction.Cells[1, Row] := Money(FItems[FOrder[I]].Loss);
        sgAction.Cells[2, Row] := CauseName(FItems[FOrder[I]].Cause);
        sgAction.Cells[3, Row] := FItems[FOrder[I]].Action;
        if FItems[FOrder[I]].Loss > TotalLoss / ItemCount * 1.2 then
          sgAction.Cells[4, Row] := '先做'
        else
          sgAction.Cells[4, Row] := '排期';
        Inc(Row);
      end;
end;

procedure TRetForm.FillLedger;
var
  I: Integer;
begin
  sgLedger.RowCount := 4;
  sgLedger.Cells[0, 0] := '项目';
  sgLedger.Cells[1, 0] := '数量';
  sgLedger.Cells[2, 0] := '金额';
  sgLedger.Cells[3, 0] := '说明';
  sgLedger.Cells[0, 1] := '毛利损失合计';
  sgLedger.Cells[1, 1] := IntToStr(FLoad) + ' 个单品';
  sgLedger.Cells[2, 1] := Money(TotalLoss);
  sgLedger.Cells[3, 1] := '退货台账汇总';
  sgLedger.Cells[0, 2] := '已开修单';
  sgLedger.Cells[1, 2] := IntToStr(TicketCount) + ' 张';
  sgLedger.Cells[2, 2] := Money(TicketLoss);
  sgLedger.Cells[3, 2] := '占损失 ' + Format('%.0f%%',
    [TicketLoss / Max(1, TotalLoss) * 100]);
  sgLedger.Cells[0, 3] := '待归因';
  sgLedger.Cells[1, 3] := IntToStr(ItemCount - TicketCount) + ' 个单品';
  sgLedger.Cells[2, 3] := Money(TotalLoss - TicketLoss);
  sgLedger.Cells[3, 3] := '未填原因或未开单';
  memNote.Lines.Clear;
  memNote.Lines.Add('闭环怎么走');
  memNote.Lines.Add('');
  memNote.Lines.Add('1  退货台账按单品汇总：件数、订单金额、毛利损失；');
  memNote.Lines.Add('2  每条退货归一个主因：描述不符 / 质量问题 / 未填原因；');
  memNote.Lines.Add('3  只有能落到具体修法的才开单，其余先补原因；');
  memNote.Lines.Add(Format('4  本周 8 个单品共损失 %s 元，最大一项是 %s；',
    [Money(TotalLoss), FItems[TopItem].Good]));
  memNote.Lines.Add(Format('5  台账记：时间、单品数、单数、损失金额 %s、最大项。',
    [Money(TotalLoss)]));
  I := 0;
  if I = 1 then Exit;
end;

procedure TRetForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to ItemCount - 1 do
    lstDetail.Items.Add(Format('%s · %d 件 · 损失 %s · %s',
      [FItems[FOrder[I]].Good, FItems[FOrder[I]].Units,
       Money(FItems[FOrder[I]].Loss), CauseName(FItems[FOrder[I]].Cause)]));
end;

procedure TRetForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TRetForm.ShowPageEx(const AIndex: Integer);
var
  Navs: array[0..4] of TPanel;
  Labs: array[0..4] of TLabel;
  I: Integer;
begin
  FPage := EnsureRange(AIndex, 0, 4);
  pg1.Visible := FPage = 0;
  pgCause.Visible := FPage = 1;
  pgItem.Visible := FPage = 2;
  pgAction.Visible := FPage = 3;
  pgLedger.Visible := FPage = 4;
  if FPage = 1 then pbCause.Invalidate;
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
  lblFoot.Caption := Format('损失 = 退货件数 × 成本单价 · 第 %d / 5 页', [FPage + 1]);
end;

procedure TRetForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TRetForm.DoDetailClick(Sender: TObject);
var
  I: Integer;
begin
  memWhy.Lines.Clear;
  I := lstDetail.ItemIndex;
  if (I < 0) or (I >= ItemCount) then
    begin
      memWhy.Lines.Add('退货烧掉多少毛利 · 三种看法');
      memWhy.Lines.Add('');
      memWhy.Lines.Add('按主因：描述不符还能写清楚，质量问题要换供应商；');
      memWhy.Lines.Add('按金额：先修损失最大的那件；');
      memWhy.Lines.Add('按可动作：只有能落到具体修法的才开单。');
      Exit;
    end;
  memWhy.Lines.Add(FItems[FOrder[I]].Good);
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('退货 %d 件 · 订单金额 %s · 毛利损失 %s',
    [FItems[FOrder[I]].Units, Money(FItems[FOrder[I]].Value),
     Money(FItems[FOrder[I]].Loss)]));
  memWhy.Lines.Add(Format('主因 %s · 修法 %s',
    [CauseName(FItems[FOrder[I]].Cause),
     FItems[FOrder[I]].Action]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('结论：未填原因的先补原因，同类主因连续两周上榜就改上游。');
end;

procedure TRetForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('item,units,value,margin_loss,cause,ticket,action');
    for I := 0 to ItemCount - 1 do
      Lines.Add(Format('%s,%d,%.2f,%.2f,%s,%s,%s',
        [FItems[FOrder[I]].Good, FItems[FOrder[I]].Units,
         FItems[FOrder[I]].Value, FItems[FOrder[I]].Loss,
         CauseName(FItems[FOrder[I]].Cause),
         FlagStr(FItems[FOrder[I]].Ticket),
         FItems[FOrder[I]].Action]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'), TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 行到 rows_live.csv', [ItemCount]);
end;

procedure TRetForm.DoLedgerClick(Sender: TObject);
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
    Lines.Add(Format('%s,%d,%d,%.2f,%s',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FLoad, TicketCount,
       TotalLoss, FItems[TopItem].Good]));
    Lines.SaveToFile(FileName, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 个单品 / %d 张单 / 损失 %s 元',
    [FLoad, TicketCount, Money(TotalLoss)]);
end;

procedure TRetForm.DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
  State: TGridDrawState);
var
  G: TStringGrid;
  C: TCanvas;
  V, MaxV, W: Double;
  R: TRect;
begin
  G := TStringGrid(Sender);
  C := G.Canvas;
  if ARow = 0 then
    begin
      C.Brush.Color := TColor($00221F26);
      C.FillRect(Rect);
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear;
      C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
      C.Brush.Style := bsSolid;
      Exit;
    end;
  C.Brush.Color := clCard;
  C.FillRect(Rect);
  C.Font.Color := clInk;
  C.Brush.Style := bsClear;
  if (G = sgMain) and (ACol = 3) then
    begin
      MaxV := FItems[TopItem].Loss;
      if MaxV <= 0 then MaxV := 1;
      V := StrToFloatDef(StringReplace(G.Cells[3, ARow], ',', '',
        [rfReplaceAll]), 0);
      W := (Rect.Right - Rect.Left - 12) * Min(1, V / MaxV);
      R := Rect;
      R.Left := R.Left + 4;
      R.Right := R.Left + Round(W);
      R.Top := R.Top + 8;
      R.Bottom := R.Bottom - 8;
      C.Brush.Color := TColor($005A4426);
      C.FillRect(R);
      C.Brush.Style := bsClear;
    end;
  C.Font.Color := clInk;
  if (ACol = G.ColCount - 1) and (G.Cells[ACol, ARow] = '未开单') then
    C.Font.Color := clMuted;
  if (G = sgAction) and (ACol = 4) and (G.Cells[ACol, ARow] = '先做') then
    C.Font.Color := clWarm;
  if G = sgMain then
    C.TextOut(Rect.Left + 6, Rect.Top + 8, G.Cells[ACol, ARow])
  else
    C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 11, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TRetForm.PaintCause(Sender: TObject);
var
  C: TCanvas;
  W, H, I, X, Base, BarW, BarH, Gap: Integer;
  V, MaxV: Double;
  Names: array[0..2] of string;
begin
  C := pbCause.Canvas;
  C.Brush.Color := clCard;
  C.FillRect(pbCause.ClientRect);
  W := pbCause.Width;
  H := pbCause.Height;
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := 9;
  C.Font.Color := clMuted;
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(12, 10, '三类主因吃掉的毛利（元）'); C.Brush.Style := bsSolid;
  Names[0] := '描述不符';
  Names[1] := '质量问题';
  Names[2] := '未填原因';
  MaxV := 1;
  for I := 0 to 2 do
    if CauseLoss(Names[I]) > MaxV then MaxV := CauseLoss(Names[I]);
  Base := H - 40;
  Gap := (W - 120) div 3;
  BarW := 90;
  for I := 0 to 2 do
    begin
      X := 80 + Gap * I;
      V := CauseLoss(Names[I]);
      BarH := Round((Base - 60) * V / MaxV);
      C.Brush.Color := clAccent;
      C.FillRect(Rect(X, Base - BarH, X + BarW, Base));
      C.Brush.Style := bsClear;
      C.Font.Color := clInk;
      C.Brush.Style := bsClear; C.TextOut(X, Base - BarH - 22, Money(V)); C.Brush.Style := bsSolid;
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X, Base + 8, Names[I]); C.Brush.Style := bsSolid;
      C.Font.Color := clWarm;
      C.Brush.Style := bsClear; C.TextOut(X, Base + 26, Format('%.0f%%', [V / Max(1, TotalLoss) * 100])); C.Brush.Style := bsSolid;
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(40, Base);
  C.LineTo(W - 20, Base);
end;

procedure TRetForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TRetForm.SaveWindow(const AFile: string): Boolean;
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

function TRetForm.SavePages(const ADir: string): Integer;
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

function TRetForm.LossOf(const AIndex: Integer): Double;
begin
  Result := FItems[AIndex].Loss;
end;

function TRetForm.RefMoney: Double;
begin
  Result := FRefMoney;
end;

function TRetForm.TotalControls: Integer;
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

procedure TRetForm.DumpUi(const AFile: string);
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

function TRetForm.ReportText: string;
begin
  Result :=
    Format('items=%d', [FLoad]) + sLineBreak +
    Format('tickets=%d', [TicketCount]) + sLineBreak +
    Format('loss=%.2f', [TotalLoss]) + sLineBreak +
    Format('ref_money=%.2f', [FRefMoney]) + sLineBreak +
    Format('top=%s', [FItems[TopItem].Good]) + sLineBreak +
    Format('controls=%d', [TotalControls]) + sLineBreak +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + sLineBreak;
end;

end.
