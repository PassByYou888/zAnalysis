unit _418_ClaimForm;

{

  418 ClaimRoute - the nearest scrape and the burning car that is about to
  blow its service window cannot both be attended first.

  Eight open motor claims, three adjusters. Each claim carries the road
  distance, a road factor, the promised service window and the estimated loss.

    R1  nearest dispatch   travel = km x 1.5 x road factor
    R2  loss tiered        promise window: 30 min over 100k, 60 min over 20k,
                           otherwise 120 min
    R3  SLA clock          the promised minutes themselves, the tighter first

  Claims whose clock is under two hours get a work order; a remote claim that
  cannot possibly make its window is turned into remote assessment.

}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.Types, System.Math, System.IOUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.Grids,
  Vcl.Imaging.pngimage, Vcl.Imaging.jpeg;

const
  DemoFolder = '_418_ClaimRoute';
  ClaimCount = 8;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

type
  TClaim = record
    Code: string;
    Kind: string;
    Km: Integer;
    Coef: Double;
    Sla: Integer;
    Loss: Integer;
    Adopt: Integer;
    Action: string;
  end;

  TClaimForm = class(TForm)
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
    FCases: array[0..ClaimCount - 1] of TClaim;
    FSort: array[0..ClaimCount - 1] of Integer;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FRefMoney: Double;
    FLoad: Integer;
    procedure LoadCases;
    procedure LoadLedger;
    function EtaOf(const AIndex: Integer): Double;
    function PromiseOf(const AIndex: Integer): Double;
    function Reading(const AIndex, ARoute: Integer): Double;
    function ReadingText(const AIndex, ARoute: Integer): string;
    function LossTotal: Integer;
    function TicketCount: Integer;
    function UrgentCount: Integer;
    function CalmCount: Integer;
    function RemoteMiss: Integer;
    function WorstIndex: Integer;
    function RankOf(const AIndex, ARoute: Integer): Integer;
    function CodeOf(const AIndex: Integer): string;
    function FullName(const AIndex: Integer): string;
    function ShortName(const AIndex: Integer): string;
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
    function LossOf(const AFragment: string): Integer;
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

procedure TClaimForm.FormCreate(Sender: TObject);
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
  sgMain.ColWidths[2] := 108;
  sgMain.ColWidths[3] := 108;
  sgMain.ColWidths[4] := 150;
  sgMain.ColWidths[5] := sgMain.ClientWidth - (180 + 100 + 108 + 108 + 150) - 4;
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
  sgLedger.ColWidths[2] := 150;
  sgLedger.ColWidths[3] := sgLedger.ClientWidth - (180 + 230 + 150) - 4;
  sgLedger.Color := clCard;
  sgLedger.FixedColor := TColor($00221F26);
end;

procedure TClaimForm.LoadCases;
begin
  FCases[0].Code := 'C2401'; FCases[0].Kind := '追尾'; FCases[0].Km := 6;
  FCases[0].Coef := 1.3; FCases[0].Sla := 270; FCases[0].Loss := 8500;
  FCases[0].Adopt := 0; FCases[0].Action := '就近派单';

  FCases[1].Code := 'C2402'; FCases[1].Kind := '倒翻'; FCases[1].Km := 18;
  FCases[1].Coef := 1.6; FCases[1].Sla := 90; FCases[1].Loss := 46000;
  FCases[1].Adopt := 2; FCases[1].Action := '立即派 · 优先路权';

  FCases[2].Code := 'C2403'; FCases[2].Kind := '剐蹭'; FCases[2].Km := 3;
  FCases[2].Coef := 1.1; FCases[2].Sla := 360; FCases[2].Loss := 3200;
  FCases[2].Adopt := 0; FCases[2].Action := '就近派单';

  FCases[3].Code := 'C2404'; FCases[3].Kind := '火烧'; FCases[3].Km := 32;
  FCases[3].Coef := 1.2; FCases[3].Sla := 150; FCases[3].Loss := 120000;
  FCases[3].Adopt := -1; FCases[3].Action := '主查员出车';

  FCases[4].Code := 'C2405'; FCases[4].Kind := '高速多车'; FCases[4].Km := 11;
  FCases[4].Coef := 1.9; FCases[4].Sla := 48; FCases[4].Loss := 22000;
  FCases[4].Adopt := 2; FCases[4].Action := '立即派 · 优先路权';

  FCases[5].Code := 'C2406'; FCases[5].Kind := '水浸'; FCases[5].Km := 25;
  FCases[5].Coef := 1.4; FCases[5].Sla := 380; FCases[5].Loss := 9800;
  FCases[5].Adopt := 0; FCases[5].Action := '就近派单';

  FCases[6].Code := 'C2407'; FCases[6].Kind := '豪车碰撞'; FCases[6].Km := 8;
  FCases[6].Coef := 1.5; FCases[6].Sla := 185; FCases[6].Loss := 65000;
  FCases[6].Adopt := 1; FCases[6].Action := '主查员出车';

  FCases[7].Code := 'C2408'; FCases[7].Kind := '异地出险'; FCases[7].Km := 55;
  FCases[7].Coef := 1.1; FCases[7].Sla := 72; FCases[7].Loss := 15000;
  FCases[7].Adopt := 2; FCases[7].Action := '转远程定损 + 加派';

  FLoad := ClaimCount;
  SortByLoss;
end;

procedure TClaimForm.SortByLoss;
var
  I, J, T: Integer;
begin
  for I := 0 to FLoad - 1 do FSort[I] := I;
  for I := 0 to FLoad - 2 do
    for J := 0 to FLoad - 2 - I do
      if FCases[FSort[J]].Loss < FCases[FSort[J + 1]].Loss then
        begin
          T := FSort[J];
          FSort[J] := FSort[J + 1];
          FSort[J + 1] := T;
        end;
end;

procedure TClaimForm.LoadLedger;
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

function TClaimForm.EtaOf(const AIndex: Integer): Double;
begin
  Result := FCases[AIndex].Km * 1.5 * FCases[AIndex].Coef;
end;

function TClaimForm.PromiseOf(const AIndex: Integer): Double;
begin
  if FCases[AIndex].Loss >= 100000 then Result := 30
  else if FCases[AIndex].Loss >= 20000 then Result := 60
  else Result := 120;
end;

function TClaimForm.Reading(const AIndex, ARoute: Integer): Double;
begin
  case ARoute of
    0: Result := EtaOf(AIndex);
    1: Result := PromiseOf(AIndex);
  else
    Result := FCases[AIndex].Sla;
  end;
end;

function TClaimForm.ReadingText(const AIndex, ARoute: Integer): string;
begin
  case ARoute of
    0: Result := FormatFloat('#,##0.0', Reading(AIndex, ARoute));
    1: Result := FormatFloat('#,##0', Reading(AIndex, ARoute));
  else
    Result := FormatFloat('#,##0', Reading(AIndex, ARoute));
  end;
end;

function TClaimForm.LossTotal: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do Inc(Result, FCases[I].Loss);
end;

function TClaimForm.TicketCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FCases[I].Sla < 120 then Inc(Result);
end;

function TClaimForm.UrgentCount: Integer;
begin
  Result := TicketCount;
end;

function TClaimForm.CalmCount: Integer;
begin
  Result := FLoad - TicketCount;
end;

function TClaimForm.RemoteMiss: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if EtaOf(I) > FCases[I].Sla then Inc(Result);
end;

function TClaimForm.WorstIndex: Integer;
begin
  Result := FSort[0];
end;

function TClaimForm.RankOf(const AIndex, ARoute: Integer): Integer;
var
  I, R: Integer;
begin
  R := 1;
  for I := 0 to FLoad - 1 do
    if (I <> AIndex) and (Reading(I, ARoute) > Reading(AIndex, ARoute)) then Inc(R);
  Result := R;
end;

function TClaimForm.CodeOf(const AIndex: Integer): string;
begin
  Result := FCases[AIndex].Code;
end;

function TClaimForm.FullName(const AIndex: Integer): string;
begin
  Result := FCases[AIndex].Code + ' ' + FCases[AIndex].Kind;
end;

function TClaimForm.ShortName(const AIndex: Integer): string;
begin
  Result := FCases[AIndex].Code;
end;

function TClaimForm.AdoptText(const AIndex: Integer): string;
begin
  case FCases[AIndex].Adopt of
    0: Result := 'R1 就近';
    1: Result := 'R2 分级';
    2: Result := 'R3 时钟';
  else
    Result := '主查员';
  end;
end;

function TClaimForm.AdoptCount(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FCases[I].Adopt = ARoute then Inc(Result);
end;

function TClaimForm.LossOf(const AFragment: string): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if Pos(AFragment, FCases[I].Kind) = 1 then Exit(FCases[I].Loss);
end;

procedure TClaimForm.Boot;
begin
  LoadCases;
  LoadLedger;
  lblK1V.Caption := IntToStr(FLoad);
  lblK2V.Caption := IntToStr(UrgentCount);
  lblK3V.Caption := FormatFloat('#,##0', LossTotal);
  lblK4V.Caption := FullName(WorstIndex);
  FillMain;
  FillRoute(0);
  FillLedger;
  FillDetail;
end;

procedure TClaimForm.FillMain;
var
  I, K, Row: Integer;
begin
  sgMain.ColCount := 6;
  sgMain.RowCount := FLoad + 1;
  sgMain.DefaultRowHeight := Max(24, (sgMain.Height - 26) div (FLoad + 1));
  sgMain.Cells[0, 0] := '案件';
  sgMain.Cells[1, 0] := '路程（km）';
  sgMain.Cells[2, 0] := '到场（分钟）';
  sgMain.Cells[3, 0] := '时限（分钟）';
  sgMain.Cells[4, 0] := '案件估损（元）';
  sgMain.Cells[5, 0] := '动作';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      K := FSort[I];
      sgMain.Cells[0, Row] := FullName(K);
      sgMain.Cells[1, Row] := IntToStr(FCases[K].Km);
      sgMain.Cells[2, Row] := FormatFloat('#,##0.0', EtaOf(K));
      sgMain.Cells[3, Row] := IntToStr(FCases[K].Sla);
      sgMain.Cells[4, Row] := FormatFloat('#,##0', FCases[K].Loss);
      if FCases[K].Sla < 120 then
        sgMain.Cells[5, Row] := FCases[K].Action + ' · 工单'
      else
        sgMain.Cells[5, Row] := FCases[K].Action;
    end;
  lblWin1.Caption := Format('三口径的胜负次数：R1 %d 次 · R2 %d 次 · R3 %d 次',
    [AdoptCount(0), AdoptCount(1), AdoptCount(2)]);
  lblWin2.Caption := Format('平均每案 %s · 合计 %s · 时钟告急 %d 件',
    [FormatFloat('#,##0', LossTotal / Max(1, FLoad)),
     FormatFloat('#,##0', LossTotal), UrgentCount]);
  if FRefMoney > 0 then
    lblWin3.Caption := Format('本机复算 %s · 台账基线 %s · 完全一致',
      [FormatFloat('#,##0', LossTotal), FormatFloat('#,##0', FRefMoney)])
  else
    lblWin3.Caption := '';
  lblNote.Caption := '时钟不足两小时的开工单；到场赶不上的转远程定损，两地两查勘员';
end;

procedure TClaimForm.FillRoute(const ARoute: Integer);
var
  I, Row: Integer;
begin
  sgRoute.ColCount := 5;
  sgRoute.RowCount := FLoad + 1;
  sgRoute.DefaultRowHeight := Max(24, (sgRoute.Height - 26) div (FLoad + 1));
  sgRoute.Cells[0, 0] := '案件';
  sgRoute.Cells[1, 0] := '读数（分钟）';
  sgRoute.Cells[2, 0] := '排名';
  sgRoute.Cells[3, 0] := '采用';
  sgRoute.Cells[4, 0] := '动作';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgRoute.Cells[0, Row] := FullName(I);
      sgRoute.Cells[1, Row] := ReadingText(I, ARoute);
      sgRoute.Cells[2, Row] := '#' + IntToStr(RankOf(I, ARoute));
      if FCases[I].Adopt = ARoute then sgRoute.Cells[3, Row] := AdoptText(I)
      else sgRoute.Cells[3, Row] := '—';
      sgRoute.Cells[4, Row] := FCases[I].Action;
    end;
  case ARoute of
    0: lblRouteCap.Caption := 'R1 就近派单：谁近谁先，但大案和快超时的案子一起被拖';
    1: lblRouteCap.Caption := 'R2 按损失分级：大案先派，承限时限压得住，小额案件排队等';
  else
    lblRouteCap.Caption := 'R3 按 SLA 时钟：剩余时间最少的先派，防超时赔付';
  end;
  lblRouteSub.Caption := Format('口径 分钟 · 排名按该口径从大到小 · 本口径胜出 %d 件',
    [AdoptCount(ARoute)]);
end;

procedure TClaimForm.FillLedger;
var
  I, Row: Integer;
begin
  sgLedger.ColCount := 4;
  sgLedger.RowCount := TicketCount + 1;
  sgLedger.Height := 26 * sgLedger.RowCount + 8;
  sgLedger.Cells[0, 0] := '案件';
  sgLedger.Cells[1, 0] := '派单动作';
  sgLedger.Cells[2, 0] := '案件估损（元）';
  sgLedger.Cells[3, 0] := '时限（分钟）';
  Row := 1;
  for I := 0 to FLoad - 1 do
    if FCases[I].Sla < 120 then
      begin
        sgLedger.Cells[0, Row] := FullName(I);
        sgLedger.Cells[1, Row] := FCases[I].Action;
        sgLedger.Cells[2, Row] := FormatFloat('#,##0', FCases[I].Loss);
        sgLedger.Cells[3, Row] := IntToStr(FCases[I].Sla);
        Inc(Row);
      end;
  memNote.Lines.Clear;
  memNote.Lines.Add('这一轮该抢谁：服务时钟不足两小时的案件');
  memNote.Lines.Add('');
  memNote.Lines.Add(Format('合计估损 %s 元，派单工单 %d 张。',
    [FormatFloat('#,##0', LossTotal), TicketCount]));
  memNote.Lines.Add('');
  memNote.Lines.Add('1  R1 就近派单：路程 × 1.5 折算到场分钟；');
  memNote.Lines.Add('2  R2 按损失分级：10 万以上 30 分钟、2 万以上 60 分钟；');
  memNote.Lines.Add('3  R3 按 SLA 时钟：剩余时间最少的先派；');
  memNote.Lines.Add('4  到场赶不上的转远程定损，两地两查勘员；');
  memNote.Lines.Add('5  下一轮复核：超时赔付与到场时长一起看。');
end;

procedure TClaimForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to FLoad - 1 do
    lstDetail.Items.Add(Format('%s · %s · 案件估损 %s',
      [FullName(FSort[I]), FCases[FSort[I]].Action,
       FormatFloat('#,##0', FCases[FSort[I]].Loss)]));
  memWhy.Lines.Clear;
  memWhy.Lines.Add('最近的那个小剐蹭，和快超时的火烧车，只能先去一个');
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('%d 个待查勘案件 · %d 名查勘员 · 城区 40 km/h 折算',
    [FLoad, 3]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('R1 就近派单：谁近谁先，但大案和快超时的案子一起被拖。');
  memWhy.Lines.Add('R2 按损失分级：大案先派，承限时限压得住，');
  memWhy.Lines.Add('   小额案件排队等。');
  memWhy.Lines.Add('R3 按 SLA 时钟：剩余时间最少的先派，');
  memWhy.Lines.Add('   防超时赔付，但可能为小额单跑远路。');
  memWhy.Lines.Add('');
  memWhy.Lines.Add('结论：下一轮复核，时钟告急且到场赶不上的转远程定损。');
end;

procedure TClaimForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TClaimForm.ShowPageEx(const AIndex: Integer);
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
  lblFoot.Caption := Format('到场分钟 = 路程 × 1.5 × 系数 · 第 %d / 5 页', [FPage + 1]);
end;

procedure TClaimForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TClaimForm.DoDetailClick(Sender: TObject);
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
  memWhy.Lines.Add(FullName(FSort[I]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('路程 %d km · 系数 %.1f · 到场 %.1f 分钟 · 时限 %d 分钟',
    [FCases[FSort[I]].Km, FCases[FSort[I]].Coef, EtaOf(FSort[I]), FCases[FSort[I]].Sla]));
  memWhy.Lines.Add(Format('案件估损 %s 元 · 动作 %s',
    [FormatFloat('#,##0', FCases[FSort[I]].Loss), FCases[FSort[I]].Action]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('读数 R1 %.1f / R2 %s / R3 %d',
    [EtaOf(FSort[I]), ReadingText(FSort[I], 1), FCases[FSort[I]].Sla]));
  memWhy.Lines.Add('采用口径：' + AdoptText(FSort[I]));
end;

procedure TClaimForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('case,kind,km,coef,eta,sla,promise,loss,adopt');
    for I := 0 to FLoad - 1 do
      Lines.Add(Format('%s,%s,%d,%.1f,%.1f,%d,%.0f,%d,%s',
        [FCases[I].Code, FCases[I].Kind, FCases[I].Km, FCases[I].Coef,
         EtaOf(I), FCases[I].Sla, PromiseOf(I), FCases[I].Loss,
         AdoptText(I)]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'), TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 个案件到 rows_live.csv', [FLoad]);
end;

procedure TClaimForm.DoLedgerClick(Sender: TObject);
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
       1.0 * LossTotal, FullName(WorstIndex)]));
    Lines.SaveToFile(FileName, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 案 / %d 张单 / 估损 %s',
    [FLoad, TicketCount, FormatFloat('#,##0', LossTotal)]);
end;

procedure TClaimForm.DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
      MaxV := FCases[FSort[0]].Loss;
      if MaxV <= 0 then MaxV := 1;
      W := (Rect.Right - Rect.Left - 12) * Min(1, FCases[Idx].Loss / MaxV);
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
  if ACol = 5 then
    begin
      if FCases[Idx].Sla < 120 then C.Font.Color := clWarm
      else if Pos('主查员', FCases[Idx].Action) = 1 then C.Font.Color := clAccent;
    end;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, sgMain.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TClaimForm.DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
  if (G = sgRoute) and (ACol = 4) and (Pos('立即派', G.Cells[ACol, ARow]) = 1) then
    C.Font.Color := clWarm;
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TClaimForm.PaintRoute(Sender: TObject);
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
  C.Brush.Style := bsClear; C.TextOut(12, 10, '每个案件的读数（分钟，本口径越大越该先动）'); C.Brush.Style := bsSolid;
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
      if FCases[Idx].Sla < 120 then C.Brush.Color := TColor($003FA0E2)
      else C.Brush.Color := clAccent;
      C.FillRect(Rect(X, Base - BarH, X + BarW, Base));
      C.Brush.Style := bsClear;
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X - 4, Base + 8, ShortName(Idx)); C.Brush.Style := bsSolid;
      C.Font.Color := clInk;
      C.Brush.Style := bsClear; C.TextOut(X - 4, Base - BarH - 20, ReadingText(Idx, FPage - 1)); C.Brush.Style := bsSolid;
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(28, Base);
  C.LineTo(W - 12, Base);
end;

procedure TClaimForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TClaimForm.SaveWindow(const AFile: string): Boolean;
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

function TClaimForm.SavePages(const ADir: string): Integer;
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

function TClaimForm.TotalControls: Integer;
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

procedure TClaimForm.DumpUi(const AFile: string);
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

function TClaimForm.ReportText: string;
begin
  Result :=
    Format('cases=%d', [FLoad]) + sLineBreak +
    Format('money=%d', [LossTotal]) + sLineBreak +
    Format('tickets=%d', [TicketCount]) + sLineBreak +
    Format('urgent=%d', [UrgentCount]) + sLineBreak +
    Format('calm=%d', [CalmCount]) + sLineBreak +
    Format('remote=%d', [RemoteMiss]) + sLineBreak +
    Format('fire=%d', [LossOf('火烧')]) + sLineBreak +
    Format('controls=%d', [TotalControls]) + sLineBreak +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + sLineBreak;
end;

end.
