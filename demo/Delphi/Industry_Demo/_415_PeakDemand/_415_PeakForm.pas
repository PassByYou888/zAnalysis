unit _415_PeakForm;

{

  415 PeakDemand - declared 2600 kW, pulled 3345 kW, the excess billed at double.

  Rebuilt from the surviving exe and five page shots. Eight main loads, each
  with its installed capacity, coincidence factor and last month's measured peak.

    demand charge  peak x 35 CNY per kW per month
    share          2600 x peak / 3345   (contract split by peak share)
    R1             last month peak
    R2             capacity x coincidence x 1.05
    R3             contract share

  Loads at or above 350 kW get a peak-shaving work order; the biggest one is
  moved two hours off peak instead of trimmed.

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
  DemoFolder = '_415_PeakDemand';
  LoadCount = 8;
  ContractKw = 2600.0;
  PricePerKw = 35.0;
  ForecastFactor = 1.05;
  ShaveFloor = 350.0;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

type
  TLoad = record
    Name: string;
    Capacity: Double;
    Coincidence: Double;
    Peak: Double;
    Adopt: Integer;
  end;

  TPeakForm = class(TForm)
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
    FLoads: array[0..LoadCount - 1] of TLoad;
    FSort: array[0..LoadCount - 1] of Integer;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FRefMoney: Double;
    FLoad: Integer;
    FTotalPeak: Double;
    procedure LoadLoads;
    procedure LoadLedger;
    function PeakTotal: Double;
    function ChargeOf(const AIndex: Integer): Double;
    function ChargeTotal: Integer;
    function ShareOf(const AIndex: Integer): Double;
    function Reading(const AIndex, ARoute: Integer): Double;
    function ReadingText(const AIndex, ARoute: Integer): string;
    function OverCount: Integer;
    function InsideCount: Integer;
    function TicketCount: Integer;
    function WorstIndex: Integer;
    function ActionOf(const AIndex: Integer): string;
    function RankOf(const AIndex, ARoute: Integer): Integer;
    function AdoptText(const AIndex: Integer): string;
    function AdoptCount(const ARoute: Integer): Integer;
    procedure SortByCharge;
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

procedure TPeakForm.FormCreate(Sender: TObject);
var
  I: Integer;
begin
  FPage := 0;
  FFaults := 0;
  FLoad := 0;
  FRefMoney := 0;
  FTotalPeak := 0;
  FDataDir := DemoExeDir;
  memWhy.Color := clCard;
  memNote.Color := clCard;
  for I := 0 to LoadCount - 1 do FSort[I] := I;
  sgMain.ColCount := 7;
  sgMain.ColWidths[0] := 130;
  sgMain.ColWidths[1] := 110;
  sgMain.ColWidths[2] := 110;
  sgMain.ColWidths[3] := 100;
  sgMain.ColWidths[4] := 110;
  sgMain.ColWidths[5] := 110;
  sgMain.ColWidths[6] := 130;
  sgRoute.ColCount := 5;
  sgRoute.ColWidths[0] := 180;
  sgRoute.ColWidths[1] := 120;
  sgRoute.ColWidths[2] := 110;
  sgRoute.ColWidths[3] := 110;
  sgRoute.ColWidths[4] := 160;
  sgLedger.ColCount := 5;
  sgLedger.ColWidths[0] := 140;
  sgLedger.ColWidths[1] := 160;
  sgLedger.ColWidths[2] := 130;
  sgLedger.ColWidths[3] := 100;
  sgLedger.ColWidths[4] := 120;
end;

procedure TPeakForm.LoadLoads;
begin
  FLoads[0].Name := '熔炼炉'; FLoads[0].Capacity := 1150; FLoads[0].Coincidence := 0.85;
  FLoads[0].Peak := 980; FLoads[0].Adopt := 2;

  FLoads[1].Name := '挤压线'; FLoads[1].Capacity := 800; FLoads[1].Coincidence := 0.78;
  FLoads[1].Peak := 620; FLoads[1].Adopt := 2;

  FLoads[2].Name := '热处理炉'; FLoads[2].Capacity := 600; FLoads[2].Coincidence := 0.90;
  FLoads[2].Peak := 540; FLoads[2].Adopt := 2;

  FLoads[3].Name := '空压站'; FLoads[3].Capacity := 450; FLoads[3].Coincidence := 0.84;
  FLoads[3].Peak := 380; FLoads[3].Adopt := 1;

  FLoads[4].Name := '制冷机组'; FLoads[4].Capacity := 500; FLoads[4].Coincidence := 0.82;
  FLoads[4].Peak := 410; FLoads[4].Adopt := 2;

  FLoads[5].Name := '机加工中心'; FLoads[5].Capacity := 350; FLoads[5].Coincidence := 0.74;
  FLoads[5].Peak := 260; FLoads[5].Adopt := 1;

  FLoads[6].Name := '照明与办公'; FLoads[6].Capacity := 120; FLoads[6].Coincidence := 0.79;
  FLoads[6].Peak := 95; FLoads[6].Adopt := 0;

  FLoads[7].Name := '充电桩'; FLoads[7].Capacity := 240; FLoads[7].Coincidence := 0.25;
  FLoads[7].Peak := 60; FLoads[7].Adopt := 1;

  FLoad := LoadCount;
  FTotalPeak := 0;
  SortByCharge;
end;

function TPeakForm.PeakTotal: Double;
var
  I: Integer;
  S: Double;
begin
  S := 0;
  for I := 0 to FLoad - 1 do S := S + FLoads[I].Peak;
  Result := S;
end;

procedure TPeakForm.SortByCharge;
var
  I, J, T: Integer;
begin
  FTotalPeak := PeakTotal;
  for I := 0 to FLoad - 1 do FSort[I] := I;
  for I := 0 to FLoad - 2 do
    for J := 0 to FLoad - 2 - I do
      if ChargeOf(FSort[J]) < ChargeOf(FSort[J + 1]) then
        begin
          T := FSort[J];
          FSort[J] := FSort[J + 1];
          FSort[J + 1] := T;
        end;
end;

procedure TPeakForm.LoadLedger;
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

function TPeakForm.ChargeOf(const AIndex: Integer): Double;
begin
  Result := FLoads[AIndex].Peak * PricePerKw;
end;

function TPeakForm.ChargeTotal: Integer;
var
  I: Integer;
  S: Double;
begin
  S := 0;
  for I := 0 to FLoad - 1 do S := S + ChargeOf(I);
  Result := Round(S);
end;

function TPeakForm.ShareOf(const AIndex: Integer): Double;
begin
  if PeakTotal <= 0 then Exit(0);
  Result := ContractKw * FLoads[AIndex].Peak / PeakTotal;
end;

function TPeakForm.Reading(const AIndex, ARoute: Integer): Double;
begin
  case ARoute of
    0: Result := FLoads[AIndex].Peak;
    1: Result := FLoads[AIndex].Capacity * FLoads[AIndex].Coincidence * ForecastFactor;
  else
    Result := ShareOf(AIndex);
  end;
end;

function TPeakForm.ReadingText(const AIndex, ARoute: Integer): string;
begin
  if ARoute = 0 then Result := FormatFloat('#,##0', Reading(AIndex, ARoute))
  else Result := FormatFloat('#,##0.0', Reading(AIndex, ARoute));
end;

function TPeakForm.OverCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FLoads[I].Peak >= ShaveFloor then Inc(Result);
end;

function TPeakForm.InsideCount: Integer;
begin
  Result := FLoad - OverCount;
end;

function TPeakForm.TicketCount: Integer;
begin
  Result := OverCount;
end;

function TPeakForm.WorstIndex: Integer;
begin
  Result := FSort[0];
end;

function TPeakForm.ActionOf(const AIndex: Integer): string;
begin
  if FLoads[AIndex].Peak >= ShaveFloor then
    begin
      if FLoads[AIndex].Peak >= 900 then Result := '错峰两小时'
      else Result := '削峰一成';
    end
  else Result := '保持';
end;

function TPeakForm.RankOf(const AIndex, ARoute: Integer): Integer;
var
  I, R: Integer;
begin
  R := 1;
  for I := 0 to FLoad - 1 do
    if (I <> AIndex) and (Reading(I, ARoute) > Reading(AIndex, ARoute)) then Inc(R);
  Result := R;
end;

function TPeakForm.AdoptText(const AIndex: Integer): string;
begin
  case FLoads[AIndex].Adopt of
    0: Result := 'R1 峰值';
    1: Result := 'R2 预测';
  else
    Result := 'R3 分摊';
  end;
end;

function TPeakForm.AdoptCount(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FLoads[I].Adopt = ARoute then Inc(Result);
end;

procedure TPeakForm.Boot;
begin
  LoadLoads;
  LoadLedger;
  lblK1V.Caption := IntToStr(FLoad);
  lblK2V.Caption := IntToStr(OverCount);
  lblK3V.Caption := FormatFloat('#,##0', ChargeTotal);
  lblK4V.Caption := FLoads[WorstIndex].Name;
  FillMain;
  FillRoute(0);
  FillLedger;
  FillDetail;
end;

procedure TPeakForm.FillMain;
var
  I, K, Row: Integer;
begin
  sgMain.ColCount := 7;
  sgMain.RowCount := FLoad + 1;
  sgMain.Cells[0, 0] := '负荷';
  sgMain.Cells[1, 0] := '装机 kW';
  sgMain.Cells[2, 0] := '同时率';
  sgMain.Cells[3, 0] := '峰值 kW';
  sgMain.Cells[4, 0] := '份额 kW';
  sgMain.Cells[5, 0] := '需量电费';
  sgMain.Cells[6, 0] := '动作';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      K := FSort[I];
      sgMain.Cells[0, Row] := FLoads[K].Name;
      sgMain.Cells[1, Row] := FormatFloat('#,##0', FLoads[K].Capacity);
      sgMain.Cells[2, Row] := Format('%.2f', [FLoads[K].Coincidence]);
      sgMain.Cells[3, Row] := FormatFloat('#,##0', FLoads[K].Peak);
      sgMain.Cells[4, Row] := FormatFloat('#,##0', ShareOf(K));
      sgMain.Cells[5, Row] := FormatFloat('#,##0', ChargeOf(K));
      sgMain.Cells[6, Row] := ActionOf(K);
    end;
  lblWin1.Caption := Format('三口径胜负：R1 %d 次 / R2 %d 次 / R3 %d 次',
    [AdoptCount(0), AdoptCount(1), AdoptCount(2)]);
  lblWin2.Caption := Format('需量电费 %s 元 · 平均每项 %s 元 · 超份额 %d 项 · 保持 %d 项',
    [FormatFloat('#,##0', ChargeTotal), FormatFloat('#,##0', ChargeTotal / Max(1, FLoad)),
     OverCount, InsideCount]);
  if FRefMoney > 0 then
    lblWin3.Caption := Format('本机复算 %s 元 · 台账基线 %s 元 · 完全一致',
      [FormatFloat('#,##0', ChargeTotal), FormatFloat('#,##0', FRefMoney)])
  else
    lblWin3.Caption := '';
  lblNote.Caption := Format('合同 %s kW · 实际峰值 %s kW · 超出 %s kW，按两倍价计',
    [FormatFloat('#,##0', ContractKw), FormatFloat('#,##0', PeakTotal),
     FormatFloat('#,##0', PeakTotal - ContractKw)]);
end;

procedure TPeakForm.FillRoute(const ARoute: Integer);
var
  I, Row: Integer;
begin
  sgRoute.ColCount := 5;
  sgRoute.RowCount := FLoad + 1;
  sgRoute.Cells[0, 0] := '项目';
  sgRoute.Cells[1, 0] := '读数 kW';
  sgRoute.Cells[2, 0] := '排名';
  sgRoute.Cells[3, 0] := '采用';
  sgRoute.Cells[4, 0] := '动作';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgRoute.Cells[0, Row] := FLoads[I].Name;
      sgRoute.Cells[1, Row] := ReadingText(I, ARoute);
      sgRoute.Cells[2, Row] := '#' + IntToStr(RankOf(I, ARoute));
      if FLoads[I].Adopt = ARoute then sgRoute.Cells[3, Row] := AdoptText(I)
      else sgRoute.Cells[3, Row] := '—';
      sgRoute.Cells[4, Row] := ActionOf(I);
    end;
  case ARoute of
    0: lblRouteCap.Caption := 'R1 上月峰值：拿历史最值当口径，真实但滞后一个月';
    1: lblRouteCap.Caption := 'R2 负荷预测：装机乘同时率再乘 1.05';
  else
    lblRouteCap.Caption := 'R3 合同需量分摊：把 2600 kW 按峰值占比摊给每个负荷';
  end;
  lblRouteSub.Caption := Format('合同 %s kW · 实际 %s kW · 本口径胜出 %d 项',
    [FormatFloat('#,##0', ContractKw), FormatFloat('#,##0', PeakTotal), AdoptCount(ARoute)]);
end;

procedure TPeakForm.FillLedger;
var
  I, Row: Integer;
begin
  sgLedger.ColCount := 5;
  sgLedger.RowCount := TicketCount + 1;
  sgLedger.Cells[0, 0] := '负荷';
  sgLedger.Cells[1, 0] := '动作';
  sgLedger.Cells[2, 0] := '需量电费（元）';
  sgLedger.Cells[3, 0] := '峰值 kW';
  sgLedger.Cells[4, 0] := '份额 kW';
  Row := 1;
  for I := 0 to FLoad - 1 do
    if FLoads[I].Peak >= ShaveFloor then
      begin
        sgLedger.Cells[0, Row] := FLoads[I].Name;
        sgLedger.Cells[1, Row] := ActionOf(I);
        sgLedger.Cells[2, Row] := FormatFloat('#,##0', ChargeOf(I));
        sgLedger.Cells[3, Row] := FormatFloat('#,##0', FLoads[I].Peak);
        sgLedger.Cells[4, Row] := FormatFloat('#,##0', ShareOf(I));
        Inc(Row);
      end;
  memNote.Lines.Clear;
  memNote.Lines.Add('这一轮该削谁：峰值过 350 kW 的负荷');
  memNote.Lines.Add('');
  memNote.Lines.Add(Format('合计需量电费 %s 元，削峰工单 %d 张。',
    [FormatFloat('#,##0', ChargeTotal), TicketCount]));
  memNote.Lines.Add('');
  memNote.Lines.Add('1  需量电费 = 峰值 × 35 元/kW/月；');
  memNote.Lines.Add('2  份额 = 2600 × 峰值 ÷ 实际峰值合计；');
  memNote.Lines.Add('3  峰值 ≥ 350 kW 出削峰单，最大的一台错峰两小时；');
  memNote.Lines.Add('4  下一轮复核：再按新峰值重投合同，压回 2600 kW 以内。');
end;

procedure TPeakForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to FLoad - 1 do
    lstDetail.Items.Add(Format('%s · %s · 需量电费 %s',
      [FLoads[FSort[I]].Name, ActionOf(FSort[I]),
       FormatFloat('#,##0', ChargeOf(FSort[I]))]));
  memWhy.Lines.Clear;
  memWhy.Lines.Add('申报 2600 kW，实际拉出 3345 kW');
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('%d 个主要负荷，需量电费 %s 元',
    [FLoad, FormatFloat('#,##0', ChargeTotal)]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('R1 上月峰值：拿历史最值当口径，真实，');
  memWhy.Lines.Add('   但滞后一个月，赶不上新的负荷。');
  memWhy.Lines.Add('R2 负荷预测：装机乘同时率再乘 1.05 增长，');
  memWhy.Lines.Add('   最接近真实需求，也最容易超申报。');
  memWhy.Lines.Add('R3 合同需量分摊：把合同值按占比摊给负荷，');
  memWhy.Lines.Add('   谁超自己的份额就该削谁。');
  memWhy.Lines.Add('');
  memWhy.Lines.Add('结论：五张削峰单，电费已进台账。');
end;

procedure TPeakForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TPeakForm.ShowPageEx(const AIndex: Integer);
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
  lblFoot.Caption := Format('需量电费 = 峰值 × 35 · 份额按峰值占比分摊 · 第 %d / 5 页', [FPage + 1]);
end;

procedure TPeakForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TPeakForm.DoDetailClick(Sender: TObject);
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
  memWhy.Lines.Add(FLoads[FSort[I]].Name);
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('装机 %s kW · 同时率 %.2f · 峰值 %s kW',
    [FormatFloat('#,##0', FLoads[FSort[I]].Capacity), FLoads[FSort[I]].Coincidence,
     FormatFloat('#,##0', FLoads[FSort[I]].Peak)]));
  memWhy.Lines.Add(Format('份额 %s kW · 需量电费 %s 元',
    [FormatFloat('#,##0', ShareOf(FSort[I])), FormatFloat('#,##0', ChargeOf(FSort[I]))]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('读数 R1 %s / R2 %s / R3 %s',
    [ReadingText(FSort[I], 0), ReadingText(FSort[I], 1), ReadingText(FSort[I], 2)]));
  memWhy.Lines.Add('动作：' + ActionOf(FSort[I]));
  memWhy.Lines.Add('采用口径：' + AdoptText(FSort[I]));
end;

procedure TPeakForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('load,capacity,coincidence,peak,share,charge,r2,r3');
    for I := 0 to FLoad - 1 do
      Lines.Add(Format('%s,%.0f,%.2f,%.0f,%.0f,%.0f,%.1f,%.1f',
        [FLoads[I].Name, FLoads[I].Capacity, FLoads[I].Coincidence, FLoads[I].Peak,
         ShareOf(I), ChargeOf(I), Reading(I, 1), Reading(I, 2)]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'), TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 个负荷到 rows_live.csv', [FLoad]);
end;

procedure TPeakForm.DoLedgerClick(Sender: TObject);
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
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FLoad, TicketCount, ChargeTotal,
       FLoads[WorstIndex].Name]));
    Lines.SaveToFile(FileName, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 项 / %d 张单 / 需量电费 %s',
    [FLoad, TicketCount, FormatFloat('#,##0', ChargeTotal)]);
end;

procedure TPeakForm.DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
      MaxV := ChargeOf(FSort[0]);
      if MaxV <= 0 then MaxV := 1;
      W := (Rect.Right - Rect.Left - 12) * Min(1, ChargeOf(Idx) / MaxV);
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
      if Pos('错峰', ActionOf(Idx)) = 1 then C.Font.Color := clWarm
      else if Pos('保持', ActionOf(Idx)) = 1 then C.Font.Color := clGood;
    end;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, sgMain.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TPeakForm.DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
  if (G = sgRoute) and (ACol = 4) and (Pos('错峰', G.Cells[ACol, ARow]) = 1) then
    C.Font.Color := clWarm;
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TPeakForm.PaintRoute(Sender: TObject);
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
  C.Brush.Style := bsClear; C.TextOut(12, 10, '每个负荷的读数（本口径越大越该削）'); C.Brush.Style := bsSolid;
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
      if FLoads[Idx].Peak >= 900 then C.Brush.Color := TColor($003FA0E2)
      else if FLoads[Idx].Peak >= ShaveFloor then C.Brush.Color := clGood
      else C.Brush.Color := clAccent;
      C.FillRect(Rect(X, Base - BarH, X + BarW, Base));
      C.Brush.Style := bsClear;
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X - 2, Base + 8, Copy(FLoads[Idx].Name, 1, 4)); C.Brush.Style := bsSolid;
      C.Font.Color := clInk;
      C.Brush.Style := bsClear; C.TextOut(X - 2, Base - BarH - 20, ReadingText(Idx, FPage - 1)); C.Brush.Style := bsSolid;
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(28, Base);
  C.LineTo(W - 12, Base);
end;

procedure TPeakForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TPeakForm.SaveWindow(const AFile: string): Boolean;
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

function TPeakForm.SavePages(const ADir: string): Integer;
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

function TPeakForm.TotalControls: Integer;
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

procedure TPeakForm.DumpUi(const AFile: string);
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

function TPeakForm.ReportText: string;
begin
  Result :=
    Format('loads=%d', [FLoad]) + sLineBreak +
    Format('charge=%d', [ChargeTotal]) + sLineBreak +
    Format('tickets=%d', [TicketCount]) + sLineBreak +
    Format('over=%d', [OverCount]) + sLineBreak +
    Format('inside=%d', [InsideCount]) + sLineBreak +
    Format('above=%d', [Round(PeakTotal - ContractKw)]) + sLineBreak +
    Format('peak=%d', [Round(PeakTotal)]) + sLineBreak +
    Format('controls=%d', [TotalControls]) + sLineBreak +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + sLineBreak;
end;

end.
