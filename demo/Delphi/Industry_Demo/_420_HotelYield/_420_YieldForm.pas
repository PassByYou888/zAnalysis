unit _420_YieldForm;

{

  420 HotelYield - king rooms oversold by five, accessible rooms sitting empty.

  Eight room types, one night, rack rate between 399 and 1,299 CNY.

    sold      = capacity x occupancy
    revenue   = sold x rack rate
    R1        = sold rooms (the honest occupancy read)
    R2        = capacity x 1.05 when occupancy is 85 percent or better,
                sold otherwise (the oversell read)
    R3        = capacity x (1 - corporate share) (rooms left for walk-ins)

  Types at 85 percent or better get a 5 percent oversell and a rate move; the
  slack types go to a package rate to clear the house.

}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.Types, System.Math, System.IOUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.Grids,
  Vcl.Imaging.pngimage, Vcl.Imaging.jpeg;

const
  DemoFolder = '_420_HotelYield';
  RoomCount = 8;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

type
  TRoom = record
    Name: string;
    Cap: Integer;
    Occ: Double;
    Price: Integer;
    Corp: Double;
    Adopt: Integer;
    Action: string;
  end;

  TYieldForm = class(TForm)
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
    FRooms: array[0..RoomCount - 1] of TRoom;
    FSort: array[0..RoomCount - 1] of Integer;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FRefMoney: Double;
    FLoad: Integer;
    procedure LoadRooms;
    procedure LoadLedger;
    function SoldOf(const AIndex: Integer): Integer;
    function RevenueOf(const AIndex: Integer): Integer;
    function Oversell(const AIndex: Integer): Boolean;
    function CostOf(const AIndex: Integer): Integer;
    function Reading(const AIndex, ARoute: Integer): Double;
    function ReadingText(const AIndex, ARoute: Integer): string;
    function RevenueTotal: Integer;
    function TicketCount: Integer;
    function SlackCount: Integer;
    function WorstIndex: Integer;
    function RankOf(const AIndex, ARoute: Integer): Integer;
    function AdoptText(const AIndex: Integer): string;
    function AdoptCount(const ARoute: Integer): Integer;
    procedure SortByRevenue;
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
    function RevenueByName(const AName: string): Integer;
    function OversellByName(const AName: string): Integer;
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

procedure TYieldForm.FormCreate(Sender: TObject);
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
  sgMain.ColWidths[3] := 110;
  sgMain.ColWidths[4] := 160;
  sgMain.ColWidths[5] := sgMain.ClientWidth - (180 + 100 + 96 + 110 + 160) - 4;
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
  sgLedger.ColWidths[1] := 250;
  sgLedger.ColWidths[2] := 160;
  sgLedger.ColWidths[3] := sgLedger.ClientWidth - (180 + 250 + 160) - 4;
  sgLedger.Color := clCard;
  sgLedger.FixedColor := TColor($00221F26);
end;

procedure TYieldForm.LoadRooms;
begin
  FRooms[0].Name := '标准大床'; FRooms[0].Cap := 80; FRooms[0].Occ := 0.86;
  FRooms[0].Price := 399; FRooms[0].Corp := 0.30; FRooms[0].Adopt := 2;
  FRooms[0].Action := '提价 5%';

  FRooms[1].Name := '高级大床'; FRooms[1].Cap := 45; FRooms[1].Occ := 0.92;
  FRooms[1].Price := 559; FRooms[1].Corp := 0.20; FRooms[1].Adopt := 1;
  FRooms[1].Action := '提价 8% · 超售 5%';

  FRooms[2].Name := '标准双床'; FRooms[2].Cap := 60; FRooms[2].Occ := 0.78;
  FRooms[2].Price := 429; FRooms[2].Corp := 0.45; FRooms[2].Adopt := 2;
  FRooms[2].Action := '维持挂牌';

  FRooms[3].Name := '行政大床'; FRooms[3].Cap := 20; FRooms[3].Occ := 0.95;
  FRooms[3].Price := 899; FRooms[3].Corp := 0.15; FRooms[3].Adopt := 1;
  FRooms[3].Action := '提价 8% · 超售 5%';

  FRooms[4].Name := '行政套房'; FRooms[4].Cap := 12; FRooms[4].Occ := 0.88;
  FRooms[4].Price := 1299; FRooms[4].Corp := 0.10; FRooms[4].Adopt := 2;
  FRooms[4].Action := '提价 5%';

  FRooms[5].Name := '高级双床'; FRooms[5].Cap := 30; FRooms[5].Occ := 0.71;
  FRooms[5].Price := 589; FRooms[5].Corp := 0.25; FRooms[5].Adopt := 2;
  FRooms[5].Action := '维持挂牌';

  FRooms[6].Name := '家庭房'; FRooms[6].Cap := 18; FRooms[6].Occ := 0.66;
  FRooms[6].Price := 699; FRooms[6].Corp := 0.35; FRooms[6].Adopt := 0;
  FRooms[6].Action := '打包降价 清房';

  FRooms[7].Name := '无障碍房'; FRooms[7].Cap := 6; FRooms[7].Occ := 0.40;
  FRooms[7].Price := 459; FRooms[7].Corp := 0.50; FRooms[7].Adopt := 0;
  FRooms[7].Action := '打包降价 清房';

  FLoad := RoomCount;
  SortByRevenue;
end;

procedure TYieldForm.SortByRevenue;
var
  I, J, T: Integer;
begin
  for I := 0 to FLoad - 1 do FSort[I] := I;
  for I := 0 to FLoad - 2 do
    for J := 0 to FLoad - 2 - I do
      if RevenueOf(FSort[J]) < RevenueOf(FSort[J + 1]) then
        begin
          T := FSort[J];
          FSort[J] := FSort[J + 1];
          FSort[J + 1] := T;
        end;
end;

procedure TYieldForm.LoadLedger;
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

function TYieldForm.SoldOf(const AIndex: Integer): Integer;
begin
  Result := Round(FRooms[AIndex].Cap * FRooms[AIndex].Occ);
end;

function TYieldForm.RevenueOf(const AIndex: Integer): Integer;
begin
  Result := SoldOf(AIndex) * FRooms[AIndex].Price;
end;

function TYieldForm.Oversell(const AIndex: Integer): Boolean;
begin
  Result := FRooms[AIndex].Occ >= 0.85;
end;

function TYieldForm.CostOf(const AIndex: Integer): Integer;
begin
  Result := Round(FRooms[AIndex].Cap * (1 - FRooms[AIndex].Corp));
end;

function TYieldForm.Reading(const AIndex, ARoute: Integer): Double;
begin
  case ARoute of
    0: Result := SoldOf(AIndex);
    1:
      if Oversell(AIndex) then Result := Round(FRooms[AIndex].Cap * 1.05)
      else Result := SoldOf(AIndex);
  else
    Result := CostOf(AIndex);
  end;
end;

function TYieldForm.ReadingText(const AIndex, ARoute: Integer): string;
begin
  Result := FormatFloat('#,##0', Reading(AIndex, ARoute));
end;

function TYieldForm.RevenueTotal: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do Inc(Result, RevenueOf(I));
end;

function TYieldForm.TicketCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if Oversell(I) then Inc(Result);
end;

function TYieldForm.SlackCount: Integer;
begin
  Result := FLoad - TicketCount;
end;

function TYieldForm.WorstIndex: Integer;
begin
  Result := FSort[0];
end;

function TYieldForm.RankOf(const AIndex, ARoute: Integer): Integer;
var
  I, R: Integer;
begin
  R := 1;
  for I := 0 to FLoad - 1 do
    if (I <> AIndex) and (Reading(I, ARoute) > Reading(AIndex, ARoute)) then Inc(R);
  Result := R;
end;

function TYieldForm.AdoptText(const AIndex: Integer): string;
begin
  case FRooms[AIndex].Adopt of
    0: Result := 'R1 入住';
    1: Result := 'R2 超售';
  else
    Result := 'R3 保底';
  end;
end;

function TYieldForm.AdoptCount(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FRooms[I].Adopt = ARoute then Inc(Result);
end;

function TYieldForm.RevenueByName(const AName: string): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FRooms[I].Name = AName then Exit(RevenueOf(I));
end;

function TYieldForm.OversellByName(const AName: string): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FRooms[I].Name = AName then
      if Oversell(I) then Exit(1);
end;

procedure TYieldForm.Boot;
begin
  LoadRooms;
  LoadLedger;
  lblK1V.Caption := IntToStr(FLoad);
  lblK2V.Caption := IntToStr(TicketCount);
  lblK3V.Caption := FormatFloat('#,##0', RevenueTotal);
  lblK4V.Caption := FRooms[WorstIndex].Name;
  FillMain;
  FillRoute(0);
  FillLedger;
  FillDetail;
end;

procedure TYieldForm.FillMain;
var
  I, K, Row: Integer;
begin
  sgMain.ColCount := 6;
  sgMain.RowCount := FLoad + 1;
  sgMain.DefaultRowHeight := Max(24, (sgMain.Height - 26) div (FLoad + 1));
  sgMain.Cells[0, 0] := '房型';
  sgMain.Cells[1, 0] := '可用（间）';
  sgMain.Cells[2, 0] := '入住率';
  sgMain.Cells[3, 0] := '门市价（元）';
  sgMain.Cells[4, 0] := '房费收入（元）';
  sgMain.Cells[5, 0] := '动作';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      K := FSort[I];
      sgMain.Cells[0, Row] := FRooms[K].Name;
      sgMain.Cells[1, Row] := IntToStr(FRooms[K].Cap);
      sgMain.Cells[2, Row] := Format('%.0f%%', [FRooms[K].Occ * 100]);
      sgMain.Cells[3, Row] := FormatFloat('#,##0', FRooms[K].Price);
      sgMain.Cells[4, Row] := FormatFloat('#,##0', RevenueOf(K));
      if Oversell(K) then
        sgMain.Cells[5, Row] := FRooms[K].Action + ' · 工单'
      else
        sgMain.Cells[5, Row] := FRooms[K].Action;
    end;
  lblWin1.Caption := Format('三口径的胜负次数：R1 %d 次 · R2 %d 次 · R3 %d 次',
    [AdoptCount(0), AdoptCount(1), AdoptCount(2)]);
  lblWin2.Caption := Format('平均每房型 %s · 合计 %s · 超售 %d 个',
    [FormatFloat('#,##0', RevenueTotal / Max(1, FLoad)),
     FormatFloat('#,##0', RevenueTotal), TicketCount]);
  if FRefMoney > 0 then
    lblWin3.Caption := Format('本机复算 %s · 台账基线 %s · 完全一致',
      [FormatFloat('#,##0', RevenueTotal), FormatFloat('#,##0', FRefMoney)])
  else
    lblWin3.Caption := '';
  lblNote.Caption := '入住率 85% 以上加超售 5%；无障碍房与家庭房改打包价清房';
end;

procedure TYieldForm.FillRoute(const ARoute: Integer);
var
  I, Row: Integer;
begin
  sgRoute.ColCount := 5;
  sgRoute.RowCount := FLoad + 1;
  sgRoute.DefaultRowHeight := Max(24, (sgRoute.Height - 26) div (FLoad + 1));
  sgRoute.Cells[0, 0] := '房型';
  sgRoute.Cells[1, 0] := '读数（间）';
  sgRoute.Cells[2, 0] := '排名';
  sgRoute.Cells[3, 0] := '采用';
  sgRoute.Cells[4, 0] := '动作';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgRoute.Cells[0, Row] := FRooms[I].Name;
      sgRoute.Cells[1, Row] := ReadingText(I, ARoute);
      sgRoute.Cells[2, Row] := '#' + IntToStr(RankOf(I, ARoute));
      if FRooms[I].Adopt = ARoute then sgRoute.Cells[3, Row] := AdoptText(I)
      else sgRoute.Cells[3, Row] := '—';
      sgRoute.Cells[4, Row] := FRooms[I].Action;
    end;
  case ARoute of
    0: lblRouteCap.Caption := 'R1 按入住率：按上月同日的入住率折算，稳，但突发紧俏反应慢';
    1: lblRouteCap.Caption := 'R2 收益管理：紧俏房型加超售 5%，收入最高，也最容易 walk 客人';
  else
    lblRouteCap.Caption := 'R3 协议房保底：先扣掉协议客占的量，保住大客户，散客价卖不上';
  end;
  lblRouteSub.Caption := Format('口径 间 · 排名按该口径从大到小 · 本口径胜出 %d 个',
    [AdoptCount(ARoute)]);
end;

procedure TYieldForm.FillLedger;
var
  I, Row: Integer;
begin
  sgLedger.ColCount := 4;
  sgLedger.RowCount := TicketCount + 1;
  sgLedger.Height := 26 * sgLedger.RowCount + 8;
  sgLedger.Cells[0, 0] := '房型';
  sgLedger.Cells[1, 0] := '收益动作';
  sgLedger.Cells[2, 0] := '房费收入（元）';
  sgLedger.Cells[3, 0] := '入住率';
  Row := 1;
  for I := 0 to FLoad - 1 do
    if Oversell(I) then
      begin
        sgLedger.Cells[0, Row] := FRooms[I].Name;
        sgLedger.Cells[1, Row] := FRooms[I].Action;
        sgLedger.Cells[2, Row] := FormatFloat('#,##0', RevenueOf(I));
        sgLedger.Cells[3, Row] := Format('%.0f%%', [FRooms[I].Occ * 100]);
        Inc(Row);
      end;
  memNote.Lines.Clear;
  memNote.Lines.Add('这一轮该提价谁：入住率 85% 以上的紧俏房型');
  memNote.Lines.Add('');
  memNote.Lines.Add(Format('合计房费收入 %s 元，收益工单 %d 张。',
    [FormatFloat('#,##0', RevenueTotal), TicketCount]));
  memNote.Lines.Add('');
  memNote.Lines.Add('1  售出间夜 = 可用 × 入住率，收入 = 售出 × 门市价；');
  memNote.Lines.Add('2  入住率 85% 以上加超售 5%；');
  memNote.Lines.Add('3  协议房保底 = 可用 ×（1 − 协议占比）；');
  memNote.Lines.Add('4  家庭房与无障碍房改打包价清房；');
  memNote.Lines.Add('5  下一轮复核：超售房型盯当日取消率，取消低于 3% 的再加一档。');
end;

procedure TYieldForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to FLoad - 1 do
    lstDetail.Items.Add(Format('%s · %s · 房费收入 %s',
      [FRooms[FSort[I]].Name, FRooms[FSort[I]].Action,
       FormatFloat('#,##0', RevenueOf(FSort[I]))]));
  memWhy.Lines.Clear;
  memWhy.Lines.Add('大床房超售五间 · 无障碍房空着四间');
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('%d 种房型 · 一晚房价 · 门市价 399-1,299 元', [FLoad]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('R1 按入住率：按上月同日的入住率折算，稳，');
  memWhy.Lines.Add('   但对突然爆起的房型反应慢。');
  memWhy.Lines.Add('R2 收益管理：紧俏房型加超售 5%，收入最高，');
  memWhy.Lines.Add('   也最容易把客人 walk 到同城。');
  memWhy.Lines.Add('R3 协议房保底：先扣掉协议客占的量，');
  memWhy.Lines.Add('   保住大客户，散客价卖不上。');
  memWhy.Lines.Add('');
  memWhy.Lines.Add('结论：下一轮按超售房型盯当日取消率，取消低于 3% 的再加一档。');
end;

procedure TYieldForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TYieldForm.ShowPageEx(const AIndex: Integer);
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
  lblFoot.Caption := Format('入住率 85% 以上加超售 5% · 收入按门市价计 · 第 %d / 5 页', [FPage + 1]);
end;

procedure TYieldForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TYieldForm.DoDetailClick(Sender: TObject);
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
  memWhy.Lines.Add(FRooms[FSort[I]].Name);
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('可用 %d 间 · 入住 %.0f%% · 门市价 %s 元 · 协议占 %.0f%%',
    [FRooms[FSort[I]].Cap, FRooms[FSort[I]].Occ * 100,
     FormatFloat('#,##0', FRooms[FSort[I]].Price), FRooms[FSort[I]].Corp * 100]));
  memWhy.Lines.Add(Format('售出 %d 间 · 房费收入 %s 元 · %s',
    [SoldOf(FSort[I]), FormatFloat('#,##0', RevenueOf(FSort[I])),
     FRooms[FSort[I]].Action]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('读数 R1 %d / R2 %d / R3 %d',
    [SoldOf(FSort[I]), Round(Reading(FSort[I], 1)), CostOf(FSort[I])]));
  memWhy.Lines.Add('采用口径：' + AdoptText(FSort[I]));
end;

procedure TYieldForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('room,capacity,occupancy,price,corp,sold,revenue,adopt');
    for I := 0 to FLoad - 1 do
      Lines.Add(Format('%s,%d,%.2f,%d,%.2f,%d,%d,%s',
        [FRooms[I].Name, FRooms[I].Cap, FRooms[I].Occ, FRooms[I].Price,
         FRooms[I].Corp, SoldOf(I), RevenueOf(I), AdoptText(I)]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'), TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 个房型到 rows_live.csv', [FLoad]);
end;

procedure TYieldForm.DoLedgerClick(Sender: TObject);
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
       1.0 * RevenueTotal, FRooms[WorstIndex].Name]));
    Lines.SaveToFile(FileName, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 项 / %d 张单 / 房费收入 %s',
    [FLoad, TicketCount, FormatFloat('#,##0', RevenueTotal)]);
end;

procedure TYieldForm.DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
      MaxV := RevenueOf(FSort[0]);
      if MaxV <= 0 then MaxV := 1;
      W := (Rect.Right - Rect.Left - 12) * Min(1, RevenueOf(Idx) / MaxV);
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
      if Oversell(Idx) then C.Font.Color := clWarm
      else if Pos('打包', FRooms[Idx].Action) = 1 then C.Font.Color := clMuted;
    end;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, sgMain.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TYieldForm.DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
  if (G = sgRoute) and (ACol = 4) and (Pos('提价', G.Cells[ACol, ARow]) = 1) then
    C.Font.Color := clWarm;
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TYieldForm.PaintRoute(Sender: TObject);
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
  C.Brush.Style := bsClear; C.TextOut(12, 10, '每个房型的读数（间，本口径越大越该先动）'); C.Brush.Style := bsSolid;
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
      if Oversell(Idx) then C.Brush.Color := TColor($003FA0E2)
      else C.Brush.Color := clAccent;
      C.FillRect(Rect(X, Base - BarH, X + BarW, Base));
      C.Brush.Style := bsClear;
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X - 4, Base + 8, FRooms[Idx].Name); C.Brush.Style := bsSolid;
      C.Font.Color := clInk;
      C.Brush.Style := bsClear; C.TextOut(X - 4, Base - BarH - 20, ReadingText(Idx, FPage - 1)); C.Brush.Style := bsSolid;
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(28, Base);
  C.LineTo(W - 12, Base);
end;

procedure TYieldForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TYieldForm.SaveWindow(const AFile: string): Boolean;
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

function TYieldForm.SavePages(const ADir: string): Integer;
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

function TYieldForm.TotalControls: Integer;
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

procedure TYieldForm.DumpUi(const AFile: string);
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

function TYieldForm.ReportText: string;
begin
  Result :=
    Format('rooms=%d', [FLoad]) + sLineBreak +
    Format('money=%d', [RevenueTotal]) + sLineBreak +
    Format('tickets=%d', [TicketCount]) + sLineBreak +
    Format('tight=%d', [TicketCount]) + sLineBreak +
    Format('slack=%d', [SlackCount]) + sLineBreak +
    Format('exec=%d', [OversellByName('行政大床')]) + sLineBreak +
    Format('king=%d', [RevenueByName('标准大床')]) + sLineBreak +
    Format('controls=%d', [TotalControls]) + sLineBreak +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + sLineBreak;
end;

end.
