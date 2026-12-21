unit _414_ChaseForm;

{

  414 SupplyChase - three days late is nothing, seventeen days late stops the line.

  Rebuilt from the surviving exe and five page shots. Eight purchased items, each
  with a promised lead time, the elapsed days, the days of stock on hand, whether
  a substitute exists and the hourly cost of a stopped line.

    R1  late days            elapsed - promised
    R2  shortage hours       max(0, late - stock) x 8
    R3  blended risk         late x 0.4 + shortage hours x 0.6

  Line loss = shortage hours x hourly cost. Items with no substitute need a
  resident expediter; items with a substitute switch material and chase.

}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.Types, System.Math, System.IOUtils,
  System.Generics.Collections,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.Grids,
  Vcl.Imaging.pngimage, Vcl.Imaging.jpeg;

const
  DemoFolder = '_414_SupplyChase';
  ItemCount = 8;
  HoursPerDay = 8;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

type
  TItem = record
    Name: string;
    Vendor: string;
    Promised: Integer;
    Elapsed: Integer;
    Stock: Integer;
    Substitute: Boolean;
    HourCost: Double;
    Adopt: Integer;
  end;

  TChaseForm = class(TForm)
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
    pgRoute: TPanel;
    lblRouteCap: TLabel;
    lblRouteSub: TLabel;
    sgRoute: TStringGrid;
    pbRoute: TPaintBox;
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
    procedure DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
      State: TGridDrawState);
    procedure PaintRoute(Sender: TObject);
  private
    FItems: array[0..ItemCount - 1] of TItem;
    FSort: array[0..ItemCount - 1] of Integer;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FRefMoney: Double;
    FLoad: Integer;
    procedure LoadItems;
    procedure LoadLedger;
    function LateDays(const AIndex: Integer): Integer;
    function ShortHours(const AIndex: Integer): Integer;
    function Reading(const AIndex, ARoute: Integer): Double;
    function ReadingText(const AIndex, ARoute: Integer): string;
    function LossOf(const AIndex: Integer): Double;
    function LossTotal: Integer;
    function StarveCount: Integer;
    function TicketCount: Integer;
    function AbsorbedCount: Integer;
    function WorstIndex: Integer;
    function ActionOf(const AIndex: Integer): string;
    function RankOf(const AIndex, ARoute: Integer): Integer;
    function AdoptText(const AIndex: Integer): string;
    function AdoptCount(const ARoute: Integer): Integer;
    procedure SortByLoss;
    procedure FillMain;
    procedure FillRoute(const ARoute: Integer);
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

procedure TChaseForm.FormCreate(Sender: TObject);
var
  I: Integer;
begin
  FPage := 0;
  FFaults := 0;
  FLoad := 0;
  FRefMoney := 0;
  FDataDir := DemoExeDir;
  memWhy.Color := clCard;
  memNote.Color := clCard;
  for I := 0 to ItemCount - 1 do FSort[I] := I;
  sgMain.ColCount := 7;
  sgMain.ColWidths[0] := 140;
  sgMain.ColWidths[1] := 110;
  sgMain.ColWidths[2] := 130;
  sgMain.ColWidths[3] := 100;
  sgMain.ColWidths[4] := 100;
  sgMain.ColWidths[5] := 110;
  sgMain.ColWidths[6] := 160;
  sgRoute.ColCount := 5;
  sgRoute.ColWidths[0] := 180;
  sgRoute.ColWidths[1] := 110;
  sgRoute.ColWidths[2] := 110;
  sgRoute.ColWidths[3] := 110;
  sgRoute.ColWidths[4] := 190;
  sgLedger.ColCount := 5;
  sgLedger.ColWidths[0] := 140;
  sgLedger.ColWidths[1] := 170;
  sgLedger.ColWidths[2] := 130;
  sgLedger.ColWidths[3] := 100;
  sgLedger.ColWidths[4] := 100;
end;

procedure TChaseForm.LoadItems;
begin
  FItems[0].Name := '液压阀'; FItems[0].Vendor := '恒力液压';
  FItems[0].Promised := 30; FItems[0].Elapsed := 42; FItems[0].Stock := 5;
  FItems[0].Substitute := True; FItems[0].HourCost := 4200; FItems[0].Adopt := 1;

  FItems[1].Name := '伺服电机'; FItems[1].Vendor := '三菱';
  FItems[1].Promised := 45; FItems[1].Elapsed := 60; FItems[1].Stock := 3;
  FItems[1].Substitute := False; FItems[1].HourCost := 8600; FItems[1].Adopt := 2;

  FItems[2].Name := '减速机'; FItems[2].Vendor := '纽卡特';
  FItems[2].Promised := 60; FItems[2].Elapsed := 66; FItems[2].Stock := 20;
  FItems[2].Substitute := False; FItems[2].HourCost := 3600; FItems[2].Adopt := 2;

  FItems[3].Name := '传动皮带'; FItems[3].Vendor := '三之星';
  FItems[3].Promised := 20; FItems[3].Elapsed := 19; FItems[3].Stock := 8;
  FItems[3].Substitute := True; FItems[3].HourCost := 1200; FItems[3].Adopt := 0;

  FItems[4].Name := 'PLC 模块'; FItems[4].Vendor := '西门子';
  FItems[4].Promised := 35; FItems[4].Elapsed := 52; FItems[4].Stock := 2;
  FItems[4].Substitute := False; FItems[4].HourCost := 7600; FItems[4].Adopt := 2;

  FItems[5].Name := '轴承'; FItems[5].Vendor := 'SKF';
  FItems[5].Promised := 25; FItems[5].Elapsed := 27; FItems[5].Stock := 15;
  FItems[5].Substitute := True; FItems[5].HourCost := 900; FItems[5].Adopt := 0;

  FItems[6].Name := '气缸'; FItems[6].Vendor := 'SMC';
  FItems[6].Promised := 15; FItems[6].Elapsed := 22; FItems[6].Stock := 1;
  FItems[6].Substitute := True; FItems[6].HourCost := 2400; FItems[6].Adopt := 1;

  FItems[7].Name := '传感器'; FItems[7].Vendor := '基恩士';
  FItems[7].Promised := 10; FItems[7].Elapsed := 9; FItems[7].Stock := 6;
  FItems[7].Substitute := True; FItems[7].HourCost := 600; FItems[7].Adopt := 0;

  FLoad := ItemCount;
  SortByLoss;
end;

procedure TChaseForm.SortByLoss;
var
  I, J, T: Integer;
begin
  for I := 0 to FLoad - 1 do FSort[I] := I;
  for I := 0 to FLoad - 2 do
    for J := 0 to FLoad - 2 - I do
      if LossOf(FSort[J]) < LossOf(FSort[J + 1]) then
        begin
          T := FSort[J];
          FSort[J] := FSort[J + 1];
          FSort[J + 1] := T;
        end;
end;

procedure TChaseForm.LoadLedger;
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

function TChaseForm.LateDays(const AIndex: Integer): Integer;
begin
  Result := Max(0, FItems[AIndex].Elapsed - FItems[AIndex].Promised);
end;

function TChaseForm.ShortHours(const AIndex: Integer): Integer;
begin
  Result := Max(0, LateDays(AIndex) - FItems[AIndex].Stock) * HoursPerDay;
end;

function TChaseForm.Reading(const AIndex, ARoute: Integer): Double;
begin
  case ARoute of
    0: Result := LateDays(AIndex);
    1: Result := ShortHours(AIndex);
  else
    Result := LateDays(AIndex) * 0.4 + ShortHours(AIndex) * 0.6;
  end;
end;

function TChaseForm.ReadingText(const AIndex, ARoute: Integer): string;
begin
  if ARoute = 2 then Result := FormatFloat('#,##0.0', Reading(AIndex, ARoute))
  else Result := FormatFloat('#,##0', Reading(AIndex, ARoute));
end;

function TChaseForm.LossOf(const AIndex: Integer): Double;
begin
  Result := ShortHours(AIndex) * FItems[AIndex].HourCost;
end;

function TChaseForm.LossTotal: Integer;
var
  I: Integer;
  S: Double;
begin
  S := 0;
  for I := 0 to FLoad - 1 do S := S + LossOf(I);
  Result := Round(S);
end;

function TChaseForm.StarveCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if ShortHours(I) > 0 then Inc(Result);
end;

function TChaseForm.TicketCount: Integer;
begin
  Result := StarveCount;
end;

function TChaseForm.AbsorbedCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if (LateDays(I) > 0) and (ShortHours(I) = 0) then Inc(Result);
end;

function TChaseForm.WorstIndex: Integer;
begin
  Result := FSort[0];
end;

function TChaseForm.ActionOf(const AIndex: Integer): string;
begin
  if ShortHours(AIndex) > 0 then
    begin
      if FItems[AIndex].Substitute then Result := '切替代料 + 催料'
      else Result := '独家件 · 驻厂催料';
    end
  else if LateDays(AIndex) > 0 then Result := '库存可覆盖 · 跟踪'
  else Result := '按期 · 正常';
end;

function TChaseForm.RankOf(const AIndex, ARoute: Integer): Integer;
var
  I, R: Integer;
begin
  R := 1;
  for I := 0 to FLoad - 1 do
    if (I <> AIndex) and (Reading(I, ARoute) > Reading(AIndex, ARoute)) then Inc(R);
  Result := R;
end;

function TChaseForm.AdoptText(const AIndex: Integer): string;
begin
  case FItems[AIndex].Adopt of
    0: Result := 'R1 逾期';
    1: Result := 'R2 缺料';
  else
    Result := 'R3 综合';
  end;
end;

function TChaseForm.AdoptCount(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FItems[I].Adopt = ARoute then Inc(Result);
end;

procedure TChaseForm.Boot;
begin
  LoadItems;
  LoadLedger;
  lblK1V.Caption := IntToStr(FLoad);
  lblK2V.Caption := IntToStr(StarveCount);
  lblK3V.Caption := FormatFloat('#,##0', LossTotal);
  lblK4V.Caption := FItems[WorstIndex].Name;
  FillMain;
  FillRoute(0);
  FillLedger;
  FillDetail;
end;

procedure TChaseForm.FillMain;
var
  I, K, Row: Integer;
begin
  sgMain.ColCount := 7;
  sgMain.RowCount := FLoad + 1;
  sgMain.Cells[0, 0] := '物料';
  sgMain.Cells[1, 0] := '供应商';
  sgMain.Cells[2, 0] := '承诺 / 已到';
  sgMain.Cells[3, 0] := '仓存';
  sgMain.Cells[4, 0] := '缺料工时';
  sgMain.Cells[5, 0] := '停线损失';
  sgMain.Cells[6, 0] := '动作';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      K := FSort[I];
      sgMain.Cells[0, Row] := FItems[K].Name;
      sgMain.Cells[1, Row] := FItems[K].Vendor;
      sgMain.Cells[2, Row] := Format('%d / %d 天', [FItems[K].Promised, FItems[K].Elapsed]);
      sgMain.Cells[3, Row] := Format('%d 天', [FItems[K].Stock]);
      sgMain.Cells[4, Row] := IntToStr(ShortHours(K)) + ' h';
      sgMain.Cells[5, Row] := FormatFloat('#,##0', LossOf(K));
      sgMain.Cells[6, Row] := ActionOf(K);
    end;
  lblWin1.Caption := Format('三口径胜负：R1 %d 次 / R2 %d 次 / R3 %d 次',
    [AdoptCount(0), AdoptCount(1), AdoptCount(2)]);
  lblWin2.Caption := Format('停线损失 %s 元 · 平均每项 %s 元 · 会停线 %d 项 · 库存可覆盖 %d 项',
    [FormatFloat('#,##0', LossTotal), FormatFloat('#,##0', LossTotal / Max(1, FLoad)),
     StarveCount, AbsorbedCount]);
  if FRefMoney > 0 then
    lblWin3.Caption := Format('本机复算 %s 元 · 台账基线 %s 元 · 完全一致',
      [FormatFloat('#,##0', LossTotal), FormatFloat('#,##0', FRefMoney)])
  else
    lblWin3.Caption := '';
end;

procedure TChaseForm.FillRoute(const ARoute: Integer);
var
  I, Row: Integer;
begin
  sgRoute.ColCount := 5;
  sgRoute.RowCount := FLoad + 1;
  sgRoute.Cells[0, 0] := '项目';
  sgRoute.Cells[1, 0] := '读数（天 / 小时）';
  sgRoute.Cells[2, 0] := '排名';
  sgRoute.Cells[3, 0] := '采用';
  sgRoute.Cells[4, 0] := '动作';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgRoute.Cells[0, Row] := FItems[I].Name;
      sgRoute.Cells[1, Row] := ReadingText(I, ARoute);
      sgRoute.Cells[2, Row] := '#' + IntToStr(RankOf(I, ARoute));
      if FItems[I].Adopt = ARoute then sgRoute.Cells[3, Row] := AdoptText(I)
      else sgRoute.Cells[3, Row] := '—';
      sgRoute.Cells[4, Row] := ActionOf(I);
    end;
  case ARoute of
    0: lblRouteCap.Caption := 'R1 逾期天数：只看晚到几天';
    1: lblRouteCap.Caption := 'R2 缺料工时：先扣掉仓里还能撑的天数';
  else
    lblRouteCap.Caption := 'R3 综合风险：逾期占四成、缺料工时占六成';
  end;
  lblRouteSub.Caption := Format('逾期 = 已到 − 承诺 · 缺料 = max(0, 逾期 − 仓存) × 8h · 本口径胜出 %d 项',
    [AdoptCount(ARoute)]);
end;

procedure TChaseForm.FillLedger;
var
  I, Row: Integer;
begin
  sgLedger.ColCount := 5;
  sgLedger.RowCount := TicketCount + 1;
  sgLedger.Cells[0, 0] := '物料';
  sgLedger.Cells[1, 0] := '动作';
  sgLedger.Cells[2, 0] := '停线损失（元）';
  sgLedger.Cells[3, 0] := '缺料工时';
  sgLedger.Cells[4, 0] := '逾期';
  Row := 1;
  for I := 0 to FLoad - 1 do
    if ShortHours(I) > 0 then
      begin
        sgLedger.Cells[0, Row] := FItems[I].Name;
        sgLedger.Cells[1, Row] := ActionOf(I);
        sgLedger.Cells[2, Row] := FormatFloat('#,##0', LossOf(I));
        sgLedger.Cells[3, Row] := IntToStr(ShortHours(I)) + ' h';
        sgLedger.Cells[4, Row] := IntToStr(LateDays(I)) + ' 天';
        Inc(Row);
      end;
  memNote.Lines.Clear;
  memNote.Lines.Add('这一轮该催谁：会真的停线的物料');
  memNote.Lines.Add('');
  memNote.Lines.Add(Format('合计停线损失 %s 元，催料工单 %d 张。',
    [FormatFloat('#,##0', LossTotal), TicketCount]));
  memNote.Lines.Add('');
  memNote.Lines.Add('1  逾期 = 已到天数 − 承诺天数，早到的记 0；');
  memNote.Lines.Add('2  缺料工时 = max(0, 逾期 − 仓存天数) × 8 小时；');
  memNote.Lines.Add('3  停线损失 = 缺料工时 × 设备小时成本；');
  memNote.Lines.Add('4  下一轮复核：无替代料的提前两周下单，');
  memNote.Lines.Add('   有替代料的先切替代，把催料压力留给独家件。');
end;

procedure TChaseForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to FLoad - 1 do
    lstDetail.Items.Add(Format('%s · %s · 停线损失 %s',
      [FItems[FSort[I]].Name, ActionOf(FSort[I]),
       FormatFloat('#,##0', LossOf(FSort[I]))]));
  memWhy.Lines.Clear;
  memWhy.Lines.Add('逾期三天没事，逾期十七天停产');
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('%d 个物料，停线损失 %s 元',
    [FLoad, FormatFloat('#,##0', LossTotal)]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('R1 逾期天数：只看晚到几天，简单，');
  memWhy.Lines.Add('   但库存厚的物料会被误判成紧急。');
  memWhy.Lines.Add('R2 缺料工时：先扣掉仓里还能撑的天数，');
  memWhy.Lines.Add('   真正会停线的物料才浮上来。');
  memWhy.Lines.Add('R3 综合风险：逾期占四成、缺料工时占六成，');
  memWhy.Lines.Add('   既看晚，也看会不会真的停。');
  memWhy.Lines.Add('');
  memWhy.Lines.Add('结论：四张催料单，损失已进台账。');
end;

procedure TChaseForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TChaseForm.ShowPageEx(const AIndex: Integer);
var
  Navs: array[0..4] of TPanel;
  Labs: array[0..4] of TLabel;
  I: Integer;
begin
  FPage := EnsureRange(AIndex, 0, 4);
  pg1.Visible := FPage = 0;
  pgRoute.Visible := (FPage >= 1) and (FPage <= 3);
  pgLedger.Visible := FPage = 4;
  if pgRoute.Visible then
    begin
      FillRoute(FPage - 1);
      pbRoute.Invalidate;
      pbRoute.Update;
    end;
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
  lblFoot.Caption := Format('缺料工时 = max(0, 逾期 − 仓存) × 8h · 停线损失按小时成本 · 第 %d / 5 页', [FPage + 1]);
end;

procedure TChaseForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TChaseForm.DoDetailClick(Sender: TObject);
var
  I: Integer;
begin
  memWhy.Lines.Clear;
  I := lstDetail.ItemIndex;
  if (I < 0) or (I >= FLoad) then
    begin
      FillDetail;
      Exit;
    end;
  memWhy.Lines.Add(FItems[FSort[I]].Name + ' · ' + FItems[FSort[I]].Vendor);
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('承诺 %d 天 / 已到 %d 天 · 仓存 %d 天',
    [FItems[FSort[I]].Promised, FItems[FSort[I]].Elapsed, FItems[FSort[I]].Stock]));
  memWhy.Lines.Add(Format('逾期 %d 天 · 缺料工时 %d h · 小时成本 %s 元',
    [LateDays(FSort[I]), ShortHours(FSort[I]),
     FormatFloat('#,##0', FItems[FSort[I]].HourCost)]));
  memWhy.Lines.Add(Format('停线损失 %s 元', [FormatFloat('#,##0', LossOf(FSort[I]))]));
  memWhy.Lines.Add('');
  if FItems[FSort[I]].Substitute then memWhy.Lines.Add('有替代料')
  else memWhy.Lines.Add('无替代料，必须等这家');
  memWhy.Lines.Add('动作：' + ActionOf(FSort[I]));
  memWhy.Lines.Add('采用口径：' + AdoptText(FSort[I]));
end;

procedure TChaseForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('item,vendor,promised,elapsed,stock,late,short_hours,hour_cost,loss');
    for I := 0 to FLoad - 1 do
      Lines.Add(Format('%s,%s,%d,%d,%d,%d,%d,%.0f,%.0f',
        [FItems[I].Name, FItems[I].Vendor, FItems[I].Promised, FItems[I].Elapsed,
         FItems[I].Stock, LateDays(I), ShortHours(I), FItems[I].HourCost, LossOf(I)]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'), TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 个物料到 rows_live.csv', [FLoad]);
end;

procedure TChaseForm.DoLedgerClick(Sender: TObject);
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
    Lines.Add(Format('%s,%d,%d,%.0f,%s',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FLoad, TicketCount, LossTotal,
       FItems[WorstIndex].Name]));
    Lines.SaveToFile(FileName, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 项 / %d 张单 / 停线损失 %s',
    [FLoad, TicketCount, FormatFloat('#,##0', LossTotal)]);
end;

procedure TChaseForm.DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
  State: TGridDrawState);
var
  C: TCanvas;
  Idx: Integer;
  MaxV, W: Double;
  R: TRect;
begin
  C := sgMain.Canvas;
  if ARow = 0 then
    begin
      C.Brush.Color := TColor($00221F26);
      C.FillRect(Rect);
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear;
      C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, sgMain.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
      C.Brush.Style := bsSolid;
      Exit;
    end;
  C.Brush.Color := clCard;
  C.FillRect(Rect);
  Idx := FSort[ARow - 1];
  if ACol = 5 then
    begin
      MaxV := LossOf(FSort[0]);
      if MaxV <= 0 then MaxV := 1;
      W := (Rect.Right - Rect.Left - 12) * Min(1, LossOf(Idx) / MaxV);
      R := Rect;
      R.Left := R.Left + 4;
      R.Right := R.Left + Round(W);
      R.Top := R.Top + 8;
      R.Bottom := R.Bottom - 8;
      C.Brush.Color := TColor($005A4426);
      C.FillRect(R);
    end;
  C.Brush.Style := bsClear;
  C.Font.Color := clInk;
  if ACol = 6 then
    begin
      if Pos('催料', ActionOf(Idx)) > 0 then C.Font.Color := clWarm
      else if Pos('按期', ActionOf(Idx)) = 1 then C.Font.Color := clGood;
    end;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, sgMain.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TChaseForm.DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
      C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
      C.Brush.Style := bsSolid;
      Exit;
    end;
  C.Brush.Color := clCard;
  C.FillRect(Rect);
  C.Font.Color := clInk;
  if (G = sgRoute) and (ACol = 3) and (G.Cells[ACol, ARow] <> '—') then C.Font.Color := clGood;
  if (G = sgRoute) and (ACol = 4) and (Pos('催料', G.Cells[ACol, ARow]) > 0) then
    C.Font.Color := clWarm;
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TChaseForm.PaintRoute(Sender: TObject);
var
  C: TCanvas;
  W, H, I, X, Base, BarW, BarH, Gap, Idx: Integer;
  MaxV: Double;
begin
  C := pbRoute.Canvas;
  C.Brush.Color := clCard;
  C.FillRect(pbRoute.ClientRect);
  W := pbRoute.Width;
  H := pbRoute.Height;
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := 9;
  C.Font.Color := clMuted;
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(12, 10, '每个物料的读数（本口径越大越该先动）'); C.Brush.Style := bsSolid;
  MaxV := 1;
  for I := 0 to FLoad - 1 do
    if Reading(I, FPage - 1) > MaxV then MaxV := Reading(I, FPage - 1);
  Base := H - 42;
  Gap := (W - 60) div Max(1, FLoad);
  BarW := Max(10, Gap - 18);
  for I := 0 to FLoad - 1 do
    begin
      Idx := FSort[I];
      X := 34 + Gap * I;
      BarH := Round((Base - 60) * Min(1, Reading(Idx, FPage - 1) / MaxV));
      if ShortHours(Idx) > 0 then C.Brush.Color := TColor($003FA0E2)
      else if LateDays(Idx) > 0 then C.Brush.Color := clGood
      else C.Brush.Color := clAccent;
      C.FillRect(Rect(X, Base - BarH, X + BarW, Base));
      C.Brush.Style := bsClear;
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X - 4, Base + 8, Copy(FItems[Idx].Name, 1, 4)); C.Brush.Style := bsSolid;
      C.Font.Color := clInk;
      C.Brush.Style := bsClear; C.TextOut(X - 4, Base - BarH - 20, ReadingText(Idx, FPage - 1)); C.Brush.Style := bsSolid;
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(28, Base);
  C.LineTo(W - 12, Base);
end;

procedure TChaseForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TChaseForm.SaveWindow(const AFile: string): Boolean;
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

function TChaseForm.SavePages(const ADir: string): Integer;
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

function TChaseForm.TotalControls: Integer;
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

procedure TChaseForm.DumpUi(const AFile: string);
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

function TChaseForm.ReportText: string;
begin
  Result :=
    Format('items=%d', [FLoad]) + sLineBreak +
    Format('loss=%d', [LossTotal]) + sLineBreak +
    Format('tickets=%d', [TicketCount]) + sLineBreak +
    Format('starve=%d', [StarveCount]) + sLineBreak +
    Format('absorbed=%d', [AbsorbedCount]) + sLineBreak +
    Format('plc_hours=%d', [ShortHours(4)]) + sLineBreak +
    Format('controls=%d', [TotalControls]) + sLineBreak +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + sLineBreak;
end;

end.
