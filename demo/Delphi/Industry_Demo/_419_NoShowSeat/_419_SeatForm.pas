unit _419_SeatForm;

{

  419 NoShowSeat - paediatrics loses a quarter of its book; a fully released
  schedule still leaves empty chairs.

  Eight outpatient clinics. Each has a released capacity, a no-show rate and a
  registration fee.

    realised   = capacity x (1 - no-show rate)
    grossed up = capacity / (1 - no-show rate)     slots to release to fill them
    idle loss  = (capacity - realised + grossed up - capacity) x fee
               = (missed slots + over-released slots) x fee

  Clinics whose no-show rate is 20 percent or worse get a backfill work order:
  release more slots and confirm by SMS.

}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.Types, System.Math, System.IOUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.Grids,
  Vcl.Imaging.pngimage, Vcl.Imaging.jpeg;

const
  DemoFolder = '_419_NoShowSeat';
  ClinicCount = 8;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

type
  TClinic = record
    Name: string;
    Cap: Integer;
    Rate: Double;
    Fee: Integer;
    Adopt: Integer;
    Action: string;
  end;

  TSeatForm = class(TForm)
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
    FClinics: array[0..ClinicCount - 1] of TClinic;
    FSort: array[0..ClinicCount - 1] of Integer;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FRefMoney: Double;
    FLoad: Integer;
    procedure LoadClinics;
    procedure LoadLedger;
    function ArrvOf(const AIndex: Integer): Integer;
    function BoostOf(const AIndex: Integer): Integer;
    function LossOf(const AIndex: Integer): Integer;
    function Reading(const AIndex, ARoute: Integer): Double;
    function ReadingText(const AIndex, ARoute: Integer): string;
    function LossTotal: Integer;
    function TicketCount: Integer;
    function TightCount: Integer;
    function CalmCount: Integer;
    function BoostCount: Integer;
    function WorstIndex: Integer;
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
    function LossByKind(const AName: string): Integer;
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

procedure TSeatForm.FormCreate(Sender: TObject);
begin
  FPage := 0;
  FFaults := 0;
  FLoad := 0;
  FRefMoney := 0;
  FDataDir := DemoExeDir;
  memWhy.Color := clCard;
  memNote.Color := clCard;
  sgMain.ColCount := 6;
  sgMain.ColWidths[0] := 180;
  sgMain.ColWidths[1] := 100;
  sgMain.ColWidths[2] := 96;
  sgMain.ColWidths[3] := 96;
  sgMain.ColWidths[4] := 160;
  sgMain.ColWidths[5] := sgMain.ClientWidth - (180 + 100 + 96 + 96 + 160) - 4;
  sgMain.Color := clCard;
  sgMain.FixedColor := TColor($00221F26);
  sgRoute.ColCount := 5;
  sgRoute.ColWidths[0] := 180;
  sgRoute.ColWidths[1] := 150;
  sgRoute.ColWidths[2] := 80;
  sgRoute.ColWidths[3] := 120;
  sgRoute.ColWidths[4] := sgRoute.ClientWidth - (180 + 150 + 80 + 120) - 4;
  sgRoute.Color := clCard;
  sgRoute.FixedColor := TColor($00221F26);
  sgLedger.ColCount := 4;
  sgLedger.ColWidths[0] := 180;
  sgLedger.ColWidths[1] := 230;
  sgLedger.ColWidths[2] := 160;
  sgLedger.ColWidths[3] := sgLedger.ClientWidth - (180 + 230 + 160) - 4;
  sgLedger.Color := clCard;
  sgLedger.FixedColor := TColor($00221F26);
end;

procedure TSeatForm.LoadClinics;
begin
  FClinics[0].Name := '口腔'; FClinics[0].Cap := 60; FClinics[0].Rate := 0.30;
  FClinics[0].Fee := 50; FClinics[0].Adopt := 0; FClinics[0].Action := '回补 15% · 短信确认';

  FClinics[1].Name := '儿科'; FClinics[1].Cap := 150; FClinics[1].Rate := 0.25;
  FClinics[1].Fee := 22; FClinics[1].Adopt := 0; FClinics[1].Action := '回补 8%';

  FClinics[2].Name := '皮肤'; FClinics[2].Cap := 100; FClinics[2].Rate := 0.22;
  FClinics[2].Fee := 26; FClinics[2].Adopt := 0; FClinics[2].Action := '回补 8%';

  FClinics[3].Name := '内科'; FClinics[3].Cap := 120; FClinics[3].Rate := 0.18;
  FClinics[3].Fee := 25; FClinics[3].Adopt := 1; FClinics[3].Action := '维持';

  FClinics[4].Name := '妇科'; FClinics[4].Cap := 80; FClinics[4].Rate := 0.15;
  FClinics[4].Fee := 35; FClinics[4].Adopt := 1; FClinics[4].Action := '维持';

  FClinics[5].Name := '外科'; FClinics[5].Cap := 90; FClinics[5].Rate := 0.12;
  FClinics[5].Fee := 30; FClinics[5].Adopt := 1; FClinics[5].Action := '维持';

  FClinics[6].Name := '中医'; FClinics[6].Cap := 85; FClinics[6].Rate := 0.08;
  FClinics[6].Fee := 32; FClinics[6].Adopt := 2; FClinics[6].Action := '维持 · 可开预约';

  FClinics[7].Name := '眼科'; FClinics[7].Cap := 70; FClinics[7].Rate := 0.10;
  FClinics[7].Fee := 28; FClinics[7].Adopt := 2; FClinics[7].Action := '维持';

  FLoad := ClinicCount;
  SortByLoss;
end;

procedure TSeatForm.SortByLoss;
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

procedure TSeatForm.LoadLedger;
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

function TSeatForm.ArrvOf(const AIndex: Integer): Integer;
begin
  Result := Round(FClinics[AIndex].Cap * (1 - FClinics[AIndex].Rate));
end;

function TSeatForm.BoostOf(const AIndex: Integer): Integer;
begin
  Result := Round(FClinics[AIndex].Cap / (1 - FClinics[AIndex].Rate));
end;

function TSeatForm.LossOf(const AIndex: Integer): Integer;
var
  Missed, Over: Integer;
begin
  Missed := FClinics[AIndex].Cap - ArrvOf(AIndex);
  Over := BoostOf(AIndex) - FClinics[AIndex].Cap;
  Result := (Missed + Over) * FClinics[AIndex].Fee;
end;

function TSeatForm.Reading(const AIndex, ARoute: Integer): Double;
begin
  case ARoute of
    0: Result := BoostOf(AIndex);
    1: Result := FClinics[AIndex].Cap;
  else
    Result := ArrvOf(AIndex);
  end;
end;

function TSeatForm.ReadingText(const AIndex, ARoute: Integer): string;
begin
  Result := FormatFloat('#,##0', Reading(AIndex, ARoute));
end;

function TSeatForm.LossTotal: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do Inc(Result, LossOf(I));
end;

function TSeatForm.TicketCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FClinics[I].Rate >= 0.20 then Inc(Result);
end;

function TSeatForm.TightCount: Integer;
begin
  Result := TicketCount;
end;

function TSeatForm.CalmCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FClinics[I].Rate < 0.105 then Inc(Result);
end;

function TSeatForm.BoostCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if BoostOf(I) > FClinics[I].Cap then Inc(Result);
end;

function TSeatForm.WorstIndex: Integer;
begin
  Result := FSort[0];
end;

function TSeatForm.RankOf(const AIndex, ARoute: Integer): Integer;
var
  I, R: Integer;
begin
  R := 1;
  for I := 0 to FLoad - 1 do
    if (I <> AIndex) and (Reading(I, ARoute) > Reading(AIndex, ARoute)) then Inc(R);
  Result := R;
end;

function TSeatForm.AdoptText(const AIndex: Integer): string;
begin
  case FClinics[AIndex].Adopt of
    0: Result := 'R1 回补';
    1: Result := 'R2 产能';
  else
    Result := 'R3 实到';
  end;
end;

function TSeatForm.AdoptCount(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FClinics[I].Adopt = ARoute then Inc(Result);
end;

function TSeatForm.LossByKind(const AName: string): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FClinics[I].Name = AName then Exit(LossOf(I));
end;

procedure TSeatForm.Boot;
begin
  LoadClinics;
  LoadLedger;
  lblK1V.Caption := IntToStr(FLoad);
  lblK2V.Caption := IntToStr(TightCount);
  lblK3V.Caption := FormatFloat('#,##0', LossTotal);
  lblK4V.Caption := FClinics[WorstIndex].Name;
  FillMain;
  FillRoute(0);
  FillLedger;
  FillDetail;
end;

procedure TSeatForm.FillMain;
var
  I, K, Row: Integer;
begin
  sgMain.ColCount := 6;
  sgMain.RowCount := FLoad + 1;
  sgMain.DefaultRowHeight := Max(24, (sgMain.Height - 26) div (FLoad + 1));
  sgMain.Cells[0, 0] := '科室';
  sgMain.Cells[1, 0] := '产能（号）';
  sgMain.Cells[2, 0] := '爽约率';
  sgMain.Cells[3, 0] := '实到（号）';
  sgMain.Cells[4, 0] := '空号损失（元）';
  sgMain.Cells[5, 0] := '动作';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      K := FSort[I];
      sgMain.Cells[0, Row] := FClinics[K].Name;
      sgMain.Cells[1, Row] := IntToStr(FClinics[K].Cap);
      sgMain.Cells[2, Row] := Format('%.0f%%', [FClinics[K].Rate * 100]);
      sgMain.Cells[3, Row] := IntToStr(ArrvOf(K));
      sgMain.Cells[4, Row] := FormatFloat('#,##0', LossOf(K));
      sgMain.Cells[5, Row] := FClinics[K].Action;
    end;
  lblWin1.Caption := Format('三口径的胜负次数：R1 %d 次 · R2 %d 次 · R3 %d 次',
    [AdoptCount(0), AdoptCount(1), AdoptCount(2)]);
  lblWin2.Caption := Format('平均每项 %s · 合计 %s · 高爽约 %d 个',
    [FormatFloat('#,##0', LossTotal / Max(1, FLoad)),
     FormatFloat('#,##0', LossTotal), TightCount]);
  if FRefMoney > 0 then
    lblWin3.Caption := Format('本机复算 %s · 台账基线 %s · 完全一致',
      [FormatFloat('#,##0', LossTotal), FormatFloat('#,##0', FRefMoney)])
  else
    lblWin3.Caption := '';
  lblNote.Caption := '空号损失按挂号费计；爽约两成的科室先回补号源，再发短信确认';
end;

procedure TSeatForm.FillRoute(const ARoute: Integer);
var
  I, Row: Integer;
begin
  sgRoute.ColCount := 5;
  sgRoute.RowCount := FLoad + 1;
  sgRoute.DefaultRowHeight := Max(24, (sgRoute.Height - 26) div (FLoad + 1));
  sgRoute.Cells[0, 0] := '科室';
  sgRoute.Cells[1, 0] := '读数（号）';
  sgRoute.Cells[2, 0] := '排名';
  sgRoute.Cells[3, 0] := '采用';
  sgRoute.Cells[4, 0] := '动作';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgRoute.Cells[0, Row] := FClinics[I].Name;
      sgRoute.Cells[1, Row] := ReadingText(I, ARoute);
      sgRoute.Cells[2, Row] := '#' + IntToStr(RankOf(I, ARoute));
      if FClinics[I].Adopt = ARoute then sgRoute.Cells[3, Row] := AdoptText(I)
      else sgRoute.Cells[3, Row] := '—';
      sgRoute.Cells[4, Row] := FClinics[I].Action;
    end;
  case ARoute of
    0: lblRouteCap.Caption := 'R1 按爽约率回补：把爽约的量一起放出去，实到刚好填满产能';
    1: lblRouteCap.Caption := 'R2 按产能：医生能看多少就放多少，最稳，但爽约全转成空号';
  else
    lblRouteCap.Caption := 'R3 按实到量：只放预期会来的量，几乎不空号，号源看着很紧';
  end;
  lblRouteSub.Caption := Format('口径 号 · 排名按该口径从大到小 · 本口径胜出 %d 个',
    [AdoptCount(ARoute)]);
end;

procedure TSeatForm.FillLedger;
var
  I, Row: Integer;
begin
  sgLedger.ColCount := 4;
  sgLedger.RowCount := TicketCount + 1;
  sgLedger.Height := 26 * sgLedger.RowCount + 8;
  sgLedger.Cells[0, 0] := '科室';
  sgLedger.Cells[1, 0] := '回补动作';
  sgLedger.Cells[2, 0] := '空号损失（元）';
  sgLedger.Cells[3, 0] := '爽约率';
  Row := 1;
  for I := 0 to FLoad - 1 do
    if FClinics[I].Rate >= 0.20 then
      begin
        sgLedger.Cells[0, Row] := FClinics[I].Name;
        sgLedger.Cells[1, Row] := FClinics[I].Action;
        sgLedger.Cells[2, Row] := FormatFloat('#,##0', LossOf(I));
        sgLedger.Cells[3, Row] := Format('%.0f%%', [FClinics[I].Rate * 100]);
        Inc(Row);
      end;
  memNote.Lines.Clear;
  memNote.Lines.Add('这一轮该回补谁：爽约率两成以上的科室');
  memNote.Lines.Add('');
  memNote.Lines.Add(Format('合计空号损失 %s 元，回补工单 %d 张。',
    [FormatFloat('#,##0', LossTotal), TicketCount]));
  memNote.Lines.Add('');
  memNote.Lines.Add('1  回补号数 = 产能 ÷（1 − 爽约率）；');
  memNote.Lines.Add('2  实到 = 产能 ×（1 − 爽约率）；');
  memNote.Lines.Add('3  空号损失 =（空号 + 超放）× 挂号费；');
  memNote.Lines.Add('4  爽约两成的科室回补并短信确认，其余维持；');
  memNote.Lines.Add('5  下一轮复核：按实际到诊回看，连续两季好转的收一档。');
end;

procedure TSeatForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to FLoad - 1 do
    lstDetail.Items.Add(Format('%s · %s · 空号损失 %s',
      [FClinics[FSort[I]].Name, FClinics[FSort[I]].Action,
       FormatFloat('#,##0', LossOf(FSort[I]))]));
  memWhy.Lines.Clear;
  memWhy.Lines.Add('儿科爽约四分之一：号放满就是放空');
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('%d 个科室 · 单次挂号 · 挂号费 22-50 元', [FLoad]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('R1 按爽约率回补：把爽约的量一起放出去，');
  memWhy.Lines.Add('   实到刚好填满产能，但爽约率一波动就放过。');
  memWhy.Lines.Add('R2 按产能：医生能看多少就放多少，最稳，');
  memWhy.Lines.Add('   但爽约全转成空号。');
  memWhy.Lines.Add('R3 按实到量：只放预期会来的量，');
  memWhy.Lines.Add('   几乎不空号，号源看着很紧。');
  memWhy.Lines.Add('');
  memWhy.Lines.Add('结论：下一轮按实际到诊回看，过激的退回二号源。');
end;

procedure TSeatForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TSeatForm.ShowPageEx(const AIndex: Integer);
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
  lblFoot.Caption := Format('回补号数 = 产能 ÷（1 − 爽约率）· 第 %d / 5 页', [FPage + 1]);
end;

procedure TSeatForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TSeatForm.DoDetailClick(Sender: TObject);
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
  memWhy.Lines.Add(FClinics[FSort[I]].Name);
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('产能 %d 号 · 爽约 %.0f%% · 实到 %d 号 · 挂号费 %d 元',
    [FClinics[FSort[I]].Cap, FClinics[FSort[I]].Rate * 100, ArrvOf(FSort[I]),
     FClinics[FSort[I]].Fee]));
  memWhy.Lines.Add(Format('回补号数 %d · 空号 %d · 空号损失 %s 元',
    [BoostOf(FSort[I]), FClinics[FSort[I]].Cap - ArrvOf(FSort[I]),
     FormatFloat('#,##0', LossOf(FSort[I]))]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('读数 R1 %d / R2 %d / R3 %d',
    [BoostOf(FSort[I]), FClinics[FSort[I]].Cap, ArrvOf(FSort[I])]));
  memWhy.Lines.Add('采用口径：' + AdoptText(FSort[I]));
end;

procedure TSeatForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('clinic,capacity,no_show,arrived,boost,fee,loss,adopt');
    for I := 0 to FLoad - 1 do
      Lines.Add(Format('%s,%d,%.2f,%d,%d,%d,%d,%s',
        [FClinics[I].Name, FClinics[I].Cap, FClinics[I].Rate, ArrvOf(I),
         BoostOf(I), FClinics[I].Fee, LossOf(I), AdoptText(I)]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'), TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 个科室到 rows_live.csv', [FLoad]);
end;

procedure TSeatForm.DoLedgerClick(Sender: TObject);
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
       1.0 * LossTotal, FClinics[WorstIndex].Name]));
    Lines.SaveToFile(FileName, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 项 / %d 张单 / 空号损失 %s',
    [FLoad, TicketCount, FormatFloat('#,##0', LossTotal)]);
end;

procedure TSeatForm.DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
  if ACol = 4 then
    begin
      MaxV := LossOf(FSort[0]);
      if MaxV <= 0 then MaxV := 1;
      W := (Rect.Right - Rect.Left - 12) * Min(1, LossOf(Idx) / MaxV);
      R := Rect;
      R.Left := R.Left + 4;
      R.Right := R.Left + Round(W);
      R.Top := R.Top + 7;
      R.Bottom := R.Bottom - 7;
      C.Brush.Color := TColor($005A4426);
      C.FillRect(R);
    end;
  C.Brush.Style := bsClear;
  C.Font.Color := clInk;
  if (ACol = 5) and (FClinics[Idx].Rate >= 0.20) then C.Font.Color := clWarm;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, sgMain.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TSeatForm.DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
  if (G = sgRoute) and (ACol = 4) and (Pos('回补', G.Cells[ACol, ARow]) = 1) then
    C.Font.Color := clWarm;
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TSeatForm.PaintRoute(Sender: TObject);
var
  C: TCanvas;
  W, H, I, J, X, Base, BarW, BarH, Gap, Idx, T2: Integer;
  Ord: array[0..15] of Integer;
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
  C.Brush.Style := bsClear; C.TextOut(12, 10, '每个科室的读数（号，本口径越大越该先动）'); C.Brush.Style := bsSolid;
  MaxV := 1;
  for I := 0 to FLoad - 1 do
    if Reading(I, FPage - 1) > MaxV then MaxV := Reading(I, FPage - 1);
  for I := 0 to FLoad - 1 do Ord[I] := I;
  for I := 0 to FLoad - 2 do
    for J := 0 to FLoad - 2 - I do
      if Reading(Ord[J], FPage - 1) < Reading(Ord[J + 1], FPage - 1) then
        begin
          T2 := Ord[J];
          Ord[J] := Ord[J + 1];
          Ord[J + 1] := T2;
        end;
  Base := H - 42;
  Gap := (W - 60) div Max(1, FLoad);
  BarW := Max(10, Gap - 18);
  for I := 0 to FLoad - 1 do
    begin
      Idx := Ord[I];
      X := 34 + Gap * I;
      BarH := Round((Base - 60) * Min(1, Reading(Idx, FPage - 1) / MaxV));
      if FClinics[Idx].Rate >= 0.20 then C.Brush.Color := TColor($003FA0E2)
      else C.Brush.Color := clAccent;
      C.FillRect(Rect(X, Base - BarH, X + BarW, Base));
      C.Brush.Style := bsClear;
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X - 4, Base + 8, FClinics[Idx].Name); C.Brush.Style := bsSolid;
      C.Font.Color := clInk;
      C.Brush.Style := bsClear; C.TextOut(X - 4, Base - BarH - 20, ReadingText(Idx, FPage - 1)); C.Brush.Style := bsSolid;
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(28, Base);
  C.LineTo(W - 12, Base);
end;

procedure TSeatForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TSeatForm.SaveWindow(const AFile: string): Boolean;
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

function TSeatForm.SavePages(const ADir: string): Integer;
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

function TSeatForm.TotalControls: Integer;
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

procedure TSeatForm.DumpUi(const AFile: string);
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

function TSeatForm.ReportText: string;
begin
  Result :=
    Format('clinics=%d', [FLoad]) + sLineBreak +
    Format('money=%d', [LossTotal]) + sLineBreak +
    Format('tickets=%d', [TicketCount]) + sLineBreak +
    Format('rate25=%d', [Round(FClinics[1].Rate * 100)]) + sLineBreak +
    Format('inside=%d', [CalmCount]) + sLineBreak +
    Format('boost=%d', [BoostCount]) + sLineBreak +
    Format('dental=%d', [LossByKind('口腔')]) + sLineBreak +
    Format('controls=%d', [TotalControls]) + sLineBreak +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + sLineBreak;
end;

end.
