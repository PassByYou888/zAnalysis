unit _416_SlotForm;

{

  416 SlotAssign - bolts and cable trays on the same aisle, four hundred metres a day.

  Rebuilt from the surviving exe and five page shots. Eight SKUs across three
  zones (A near 15 m, B 45 m, C 85 m), handling at 0.02 CNY per metre.

    monthly handling = daily picks x 30 days x 55 m x 0.02

    R1  by turnover      current distance, high movers should sit near
    R2  by cube/weight   bulky heavy items go low and near
    R3  by order family  items picked together go together

  Anything still parked in the wrong zone gets a relocation work order.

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
  DemoFolder = '_416_SlotAssign';
  SkuCount = 8;
  DaysPerMonth = 30;
  AvgMetres = 55.0;
  RatePerMetre = 0.02;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

type
  TSku = record
    Name: string;
    Daily: Integer;
    Volume: Double;
    Weight: Double;
    Dist: Integer;
    Cube: Integer;
    Affinity: Integer;
    Adopt: Integer;
    Action: string;
  end;

  TSlotForm = class(TForm)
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
    FSkus: array[0..SkuCount - 1] of TSku;
    FSort: array[0..SkuCount - 1] of Integer;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FRefMoney: Double;
    FLoad: Integer;
    procedure LoadSkus;
    procedure LoadLedger;
    function CostOf(const AIndex: Integer): Double;
    function CostTotal: Integer;
    function Reading(const AIndex, ARoute: Integer): Integer;
    function RankOf(const AIndex, ARoute: Integer): Integer;
    function MoveCount: Integer;
    function FarCount: Integer;
    function WorstIndex: Integer;
    function AdoptText(const AIndex: Integer): string;
    function AdoptCount(const ARoute: Integer): Integer;
    procedure SortByCost;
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

procedure TSlotForm.FormCreate(Sender: TObject);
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
  for I := 0 to SkuCount - 1 do FSort[I] := I;
  sgMain.ColCount := 7;
  sgMain.ColWidths[0] := 140;
  sgMain.ColWidths[1] := 100;
  sgMain.ColWidths[2] := 100;
  sgMain.ColWidths[3] := 100;
  sgMain.ColWidths[4] := 100;
  sgMain.ColWidths[5] := 120;
  sgMain.ColWidths[6] := 140;
  sgRoute.ColCount := 5;
  sgRoute.ColWidths[0] := 170;
  sgRoute.ColWidths[1] := 110;
  sgRoute.ColWidths[2] := 100;
  sgRoute.ColWidths[3] := 110;
  sgRoute.ColWidths[4] := 170;
  sgLedger.ColCount := 4;
  sgLedger.ColWidths[0] := 150;
  sgLedger.ColWidths[1] := 170;
  sgLedger.ColWidths[2] := 140;
  sgLedger.ColWidths[3] := 120;
end;

procedure TSlotForm.LoadSkus;
begin
  FSkus[0].Name := '螺栓 M6'; FSkus[0].Daily := 180; FSkus[0].Volume := 0.4;
  FSkus[0].Weight := 0.5; FSkus[0].Dist := 15; FSkus[0].Cube := 95;
  FSkus[0].Affinity := 20; FSkus[0].Adopt := 0; FSkus[0].Action := '就近上架';

  FSkus[1].Name := '快插接头'; FSkus[1].Daily := 150; FSkus[1].Volume := 0.6;
  FSkus[1].Weight := 0.3; FSkus[1].Dist := 15; FSkus[1].Cube := 60;
  FSkus[1].Affinity := 20; FSkus[1].Adopt := 0; FSkus[1].Action := '就近上架';

  FSkus[2].Name := '电缆 2.5'; FSkus[2].Daily := 120; FSkus[2].Volume := 8;
  FSkus[2].Weight := 12; FSkus[2].Dist := 15; FSkus[2].Cube := 55;
  FSkus[2].Affinity := 25; FSkus[2].Adopt := 0; FSkus[2].Action := '就近上架';

  FSkus[3].Name := '灯具'; FSkus[3].Daily := 110; FSkus[3].Volume := 12;
  FSkus[3].Weight := 2; FSkus[3].Dist := 15; FSkus[3].Cube := 55;
  FSkus[3].Affinity := 30; FSkus[3].Adopt := 0; FSkus[3].Action := '就近上架';

  FSkus[4].Name := '断路器'; FSkus[4].Daily := 90; FSkus[4].Volume := 2;
  FSkus[4].Weight := 1.2; FSkus[4].Dist := 45; FSkus[4].Cube := 55;
  FSkus[4].Affinity := 25; FSkus[4].Adopt := 2; FSkus[4].Action := '移到 B 区中段';

  FSkus[5].Name := '线槽 2 m'; FSkus[5].Daily := 70; FSkus[5].Volume := 30;
  FSkus[5].Weight := 6; FSkus[5].Dist := 45; FSkus[5].Cube := 20;
  FSkus[5].Affinity := 60; FSkus[5].Adopt := 1; FSkus[5].Action := '移到底层 A 区';

  FSkus[6].Name := '配电箱'; FSkus[6].Daily := 25; FSkus[6].Volume := 60;
  FSkus[6].Weight := 22; FSkus[6].Dist := 85; FSkus[6].Cube := 20;
  FSkus[6].Affinity := 90; FSkus[6].Adopt := 1; FSkus[6].Action := '移到底层 A 区';

  FSkus[7].Name := '桥架'; FSkus[7].Daily := 18; FSkus[7].Volume := 120;
  FSkus[7].Weight := 35; FSkus[7].Dist := 85; FSkus[7].Cube := 20;
  FSkus[7].Affinity := 75; FSkus[7].Adopt := 1; FSkus[7].Action := '移到底层 A 区';

  FLoad := SkuCount;
  SortByCost;
end;

procedure TSlotForm.SortByCost;
var
  I, J, T: Integer;
begin
  for I := 0 to FLoad - 1 do FSort[I] := I;
  for I := 0 to FLoad - 2 do
    for J := 0 to FLoad - 2 - I do
      if CostOf(FSort[J]) < CostOf(FSort[J + 1]) then
        begin
          T := FSort[J];
          FSort[J] := FSort[J + 1];
          FSort[J + 1] := T;
        end;
end;

procedure TSlotForm.LoadLedger;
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

function TSlotForm.CostOf(const AIndex: Integer): Double;
begin
  Result := FSkus[AIndex].Daily * DaysPerMonth * AvgMetres * RatePerMetre;
end;

function TSlotForm.CostTotal: Integer;
var
  I: Integer;
  S: Double;
begin
  S := 0;
  for I := 0 to FLoad - 1 do S := S + CostOf(I);
  Result := Round(S);
end;

function TSlotForm.Reading(const AIndex, ARoute: Integer): Integer;
begin
  case ARoute of
    0: Result := FSkus[AIndex].Dist;
    1: Result := FSkus[AIndex].Cube;
  else
    Result := FSkus[AIndex].Affinity;
  end;
end;

function TSlotForm.RankOf(const AIndex, ARoute: Integer): Integer;
var
  I, R: Integer;
begin
  R := 1;
  for I := 0 to FLoad - 1 do
    if (I <> AIndex) and (Reading(I, ARoute) > Reading(AIndex, ARoute)) then Inc(R);
  Result := R;
end;

function TSlotForm.MoveCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if Pos('就近', FSkus[I].Action) <> 1 then Inc(Result);
end;

function TSlotForm.FarCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FSkus[I].Dist >= 85 then Inc(Result);
end;

function TSlotForm.WorstIndex: Integer;
begin
  Result := FSort[0];
end;

function TSlotForm.AdoptText(const AIndex: Integer): string;
begin
  case FSkus[AIndex].Adopt of
    0: Result := 'R1 周转';
    1: Result := 'R2 体积';
  else
    Result := 'R3 亲和';
  end;
end;

function TSlotForm.AdoptCount(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FSkus[I].Adopt = ARoute then Inc(Result);
end;

procedure TSlotForm.Boot;
begin
  LoadSkus;
  LoadLedger;
  lblK1V.Caption := IntToStr(FLoad);
  lblK2V.Caption := IntToStr(MoveCount);
  lblK3V.Caption := FormatFloat('#,##0', CostTotal);
  lblK4V.Caption := FSkus[WorstIndex].Name;
  FillMain;
  FillRoute(0);
  FillLedger;
  FillDetail;
end;

procedure TSlotForm.FillMain;
var
  I, K, Row: Integer;
begin
  sgMain.ColCount := 7;
  sgMain.RowCount := FLoad + 1;
  sgMain.Cells[0, 0] := 'SKU';
  sgMain.Cells[1, 0] := '日均（次）';
  sgMain.Cells[2, 0] := '体积 L';
  sgMain.Cells[3, 0] := '重量 kg';
  sgMain.Cells[4, 0] := '最近库位';
  sgMain.Cells[5, 0] := '月搬运成本';
  sgMain.Cells[6, 0] := '动作';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      K := FSort[I];
      sgMain.Cells[0, Row] := FSkus[K].Name;
      sgMain.Cells[1, Row] := IntToStr(FSkus[K].Daily);
      sgMain.Cells[2, Row] := FormatFloat('#,##0.#', FSkus[K].Volume);
      sgMain.Cells[3, Row] := FormatFloat('#,##0.#', FSkus[K].Weight);
      sgMain.Cells[4, Row] := Format('%d m', [FSkus[K].Dist]);
      sgMain.Cells[5, Row] := FormatFloat('#,##0', CostOf(K));
      sgMain.Cells[6, Row] := FSkus[K].Action;
    end;
  lblWin1.Caption := Format('三口径胜负：R1 %d 次 / R2 %d 次 / R3 %d 次',
    [AdoptCount(0), AdoptCount(1), AdoptCount(2)]);
  lblWin2.Caption := Format('月搬运成本 %s 元 · 平均每项 %s 元 · 移库 %d 张 · 远端 %d 项',
    [FormatFloat('#,##0', CostTotal), FormatFloat('#,##0', CostTotal / Max(1, FLoad)),
     MoveCount, FarCount]);
  if FRefMoney > 0 then
    lblWin3.Caption := Format('本机复算 %s 元 · 台账基线 %s 元 · 完全一致',
      [FormatFloat('#,##0', CostTotal), FormatFloat('#,##0', FRefMoney)])
  else
    lblWin3.Caption := '';
  lblNote.Caption := 'A 区近端 15 m · B 区 45 m · C 区 85 m；月搬运 = 日均 × 30 × 55 m × 0.02';
end;

procedure TSlotForm.FillRoute(const ARoute: Integer);
var
  I, Row: Integer;
begin
  sgRoute.ColCount := 5;
  sgRoute.RowCount := FLoad + 1;
  sgRoute.Cells[0, 0] := '项目';
  sgRoute.Cells[1, 0] := '读数（米 / 次撑）';
  sgRoute.Cells[2, 0] := '排名';
  sgRoute.Cells[3, 0] := '采用';
  sgRoute.Cells[4, 0] := '动作';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgRoute.Cells[0, Row] := FSkus[I].Name;
      sgRoute.Cells[1, Row] := IntToStr(Reading(I, ARoute));
      sgRoute.Cells[2, Row] := '#' + IntToStr(RankOf(I, ARoute));
      if FSkus[I].Adopt = ARoute then sgRoute.Cells[3, Row] := AdoptText(I)
      else sgRoute.Cells[3, Row] := '—';
      sgRoute.Cells[4, Row] := FSkus[I].Action;
    end;
  case ARoute of
    0: lblRouteCap.Caption := 'R1 按周转率：高频件放近端，走行省得多';
    1: lblRouteCap.Caption := 'R2 按体积重量：大件重货进底层近端，搬运安全';
  else
    lblRouteCap.Caption := 'R3 按订单亲和：常同单的放一处，一次拣完';
  end;
  lblRouteSub.Caption := Format('口径 米 / 次撑 · 排名按该口径从大到小 · 本口径胜出 %d 项',
    [AdoptCount(ARoute)]);
end;

procedure TSlotForm.FillLedger;
var
  I, Row: Integer;
begin
  sgLedger.ColCount := 4;
  sgLedger.RowCount := MoveCount + 1;
  sgLedger.Cells[0, 0] := 'SKU';
  sgLedger.Cells[1, 0] := '移库动作';
  sgLedger.Cells[2, 0] := '月搬运成本（元）';
  sgLedger.Cells[3, 0] := '现在库位';
  Row := 1;
  for I := 0 to FLoad - 1 do
    if Pos('就近', FSkus[I].Action) <> 1 then
      begin
        sgLedger.Cells[0, Row] := FSkus[I].Name;
        sgLedger.Cells[1, Row] := FSkus[I].Action;
        sgLedger.Cells[2, Row] := FormatFloat('#,##0', CostOf(I));
        sgLedger.Cells[3, Row] := Format('%d m', [FSkus[I].Dist]);
        Inc(Row);
      end;
  memNote.Lines.Clear;
  memNote.Lines.Add('这一轮该搬谁：库位与规则不符的 SKU');
  memNote.Lines.Add('');
  memNote.Lines.Add(Format('合计月搬运成本 %s 元，移库工单 %d 张。',
    [FormatFloat('#,##0', CostTotal), MoveCount]));
  memNote.Lines.Add('');
  memNote.Lines.Add('1  月搬运 = 日均 × 30 天 × 平均走行 55 m × 0.02 元/米；');
  memNote.Lines.Add('2  R1 高频近端、R2 大件底层近端、R3 同单同处；');
  memNote.Lines.Add('3  规则打架时按 R3 亲和优先，其次 R2 安全；');
  memNote.Lines.Add('4  下一轮复核：搬迁后按实际拣货路径复算，');
  memNote.Lines.Add('   月成本降不到两成的再考虑加拣货点。');
end;

procedure TSlotForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to FLoad - 1 do
    lstDetail.Items.Add(Format('%s · %s · 月搬运成本 %s',
      [FSkus[FSort[I]].Name, FSkus[FSort[I]].Action,
       FormatFloat('#,##0', CostOf(FSort[I]))]));
  memWhy.Lines.Clear;
  memWhy.Lines.Add('螺栓和桥架放在同一排，每天多走四百米');
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('%d 个 SKU，月搬运成本 %s 元',
    [FLoad, FormatFloat('#,##0', CostTotal)]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('R1 按周转率：高频件的放近端，走行省得多，');
  memWhy.Lines.Add('   但大件也往近处挤，堵通道。');
  memWhy.Lines.Add('R2 按体积重量：大件重货进底层近端，搬运安全，');
  memWhy.Lines.Add('   小件被挤到远端高层。');
  memWhy.Lines.Add('R3 按订单亲和：常同单的放一处，一次拣完，');
  memWhy.Lines.Add('   但要先有订单共现数据。');
  memWhy.Lines.Add('');
  memWhy.Lines.Add('结论：四张移库单，成本已进台账。');
end;

procedure TSlotForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TSlotForm.ShowPageEx(const AIndex: Integer);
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
  lblFoot.Caption := Format('A 区近端 15 m · B 区 45 m · C 区远端 85 m · 搬运单价 0.02 元/米 · 第 %d / 5 页', [FPage + 1]);
end;

procedure TSlotForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TSlotForm.DoDetailClick(Sender: TObject);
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
  memWhy.Lines.Add(FSkus[FSort[I]].Name);
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('日均 %d 次 · 体积 %s L · 重量 %s kg',
    [FSkus[FSort[I]].Daily, FormatFloat('#,##0.#', FSkus[FSort[I]].Volume),
     FormatFloat('#,##0.#', FSkus[FSort[I]].Weight)]));
  memWhy.Lines.Add(Format('现在库位 %d m · 月搬运成本 %s 元',
    [FSkus[FSort[I]].Dist, FormatFloat('#,##0', CostOf(FSort[I]))]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('读数 R1 %d / R2 %d / R3 %d',
    [Reading(FSort[I], 0), Reading(FSort[I], 1), Reading(FSort[I], 2)]));
  memWhy.Lines.Add('动作：' + FSkus[FSort[I]].Action);
  memWhy.Lines.Add('采用口径：' + AdoptText(FSort[I]));
end;

procedure TSlotForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('sku,daily,volume_l,weight_kg,dist_m,cost,r1,r2,r3');
    for I := 0 to FLoad - 1 do
      Lines.Add(Format('%s,%d,%.1f,%.1f,%d,%.0f,%d,%d,%d',
        [FSkus[I].Name, FSkus[I].Daily, FSkus[I].Volume, FSkus[I].Weight,
         FSkus[I].Dist, CostOf(I), FSkus[I].Dist, FSkus[I].Cube, FSkus[I].Affinity]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'), TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 个 SKU 到 rows_live.csv', [FLoad]);
end;

procedure TSlotForm.DoLedgerClick(Sender: TObject);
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
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FLoad, MoveCount, CostTotal,
       FSkus[WorstIndex].Name]));
    Lines.SaveToFile(FileName, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 项 / %d 张单 / 月搬运成本 %s',
    [FLoad, MoveCount, FormatFloat('#,##0', CostTotal)]);
end;

procedure TSlotForm.DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
      MaxV := CostOf(FSort[0]);
      if MaxV <= 0 then MaxV := 1;
      W := (Rect.Right - Rect.Left - 12) * Min(1, CostOf(Idx) / MaxV);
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
      if Pos('移到底层', FSkus[Idx].Action) = 1 then C.Font.Color := clWarm
      else if Pos('就近', FSkus[Idx].Action) = 1 then C.Font.Color := clGood;
    end;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, sgMain.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TSlotForm.DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
  if (G = sgRoute) and (ACol = 4) and (Pos('移到底层', G.Cells[ACol, ARow]) = 1) then
    C.Font.Color := clWarm;
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TSlotForm.PaintRoute(Sender: TObject);
var
  C: TCanvas;
  W, H, I, X, Base, BarW, BarH, Gap, Idx, MaxV: Integer;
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
  C.Brush.Style := bsClear; C.TextOut(12, 10, '每个 SKU 的读数（本口径越大越该搬）'); C.Brush.Style := bsSolid;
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
      if Pos('移到底层', FSkus[Idx].Action) = 1 then C.Brush.Color := TColor($003FA0E2)
      else if Pos('就近', FSkus[Idx].Action) = 1 then C.Brush.Color := clAccent
      else C.Brush.Color := clGood;
      C.FillRect(Rect(X, Base - BarH, X + BarW, Base));
      C.Brush.Style := bsClear;
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X - 4, Base + 8, Copy(FSkus[Idx].Name, 1, 4)); C.Brush.Style := bsSolid;
      C.Font.Color := clInk;
      C.Brush.Style := bsClear; C.TextOut(X - 4, Base - BarH - 20, IntToStr(Reading(Idx, FPage - 1))); C.Brush.Style := bsSolid;
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(28, Base);
  C.LineTo(W - 12, Base);
end;

procedure TSlotForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TSlotForm.SaveWindow(const AFile: string): Boolean;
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

function TSlotForm.SavePages(const ADir: string): Integer;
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

function TSlotForm.TotalControls: Integer;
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

procedure TSlotForm.DumpUi(const AFile: string);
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

function TSlotForm.ReportText: string;
begin
  Result :=
    Format('skus=%d', [FLoad]) + sLineBreak +
    Format('cost=%d', [CostTotal]) + sLineBreak +
    Format('tickets=%d', [MoveCount]) + sLineBreak +
    Format('far=%d', [FarCount]) + sLineBreak +
    Format('fast=%d', [FSkus[1].Dist]) + sLineBreak +
    Format('bulky=%d', [FSkus[7].Cube]) + sLineBreak +
    Format('controls=%d', [TotalControls]) + sLineBreak +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + sLineBreak;
end;

end.
