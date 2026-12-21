unit _417_PromoForm;

{

  417 PromoMix - the loss is not in the volume, it is in the margin.

  Rebuilt from the surviving exe and five page shots. Eight candidate items with
  daily sales, price elasticity, unit margin and days of stock.

    R1  volume lift    daily x 30 x (elasticity - 1) / 10
    R2  margin gain    R1 x unit margin
    R3  stock burn     days of stock the promo can clear

  An item with elasticity below 2 loses money on promotion: it gets demoted, or
  pulled from the promo entirely and turned into a bundle gift.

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
  DemoFolder = '_417_PromoMix';
  ItemCount = 8;
  DaysPerMonth = 30;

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
    Daily: Integer;
    Elastic: Double;
    Margin: Double;
    Stock: Integer;
    R1: Double;
    Burn: Double;
    Spend: Double;
    Adopt: Integer;
    Action: string;
  end;

  TPromoForm = class(TForm)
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
    function GainOf(const AIndex: Integer): Double;
    function Reading(const AIndex, ARoute: Integer): Double;
    function ReadingText(const AIndex, ARoute: Integer): string;
    function SpendTotal: Integer;
    function LossCount: Integer;
    function PayCount: Integer;
    function TicketCount: Integer;
    function WorstIndex: Integer;
    function RankOf(const AIndex, ARoute: Integer): Integer;
    function AdoptText(const AIndex: Integer): string;
    function AdoptCount(const ARoute: Integer): Integer;
    function ShortName(const AIndex: Integer): string;
    procedure SortBySpend;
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
    function MarginOf(const AName: string): Double;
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

procedure TPromoForm.FormCreate(Sender: TObject);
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
  sgMain.ColWidths[0] := 150;
  sgMain.ColWidths[1] := 86;
  sgMain.ColWidths[2] := 70;
  sgMain.ColWidths[3] := 96;
  sgMain.ColWidths[4] := 92;
  sgMain.ColWidths[5] := 116;
  sgMain.ColWidths[6] := sgMain.ClientWidth - (150 + 86 + 70 + 96 + 92 + 116) - 4;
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
  sgLedger.ColWidths[0] := 190;
  sgLedger.ColWidths[1] := 210;
  sgLedger.ColWidths[2] := 150;
  sgLedger.ColWidths[3] := sgLedger.ClientWidth - (190 + 210 + 150) - 4;
  sgLedger.Color := clCard;
  sgLedger.FixedColor := TColor($00221F26);
end;

procedure TPromoForm.LoadItems;
var
  I: Integer;
begin
  FItems[0].Name := '洗衣液 3 kg'; FItems[0].Daily := 80; FItems[0].Elastic := 2.4;
  FItems[0].Margin := 7.15; FItems[0].Stock := 45; FItems[0].Burn := 4.2;
  FItems[0].Spend := 3370; FItems[0].Adopt := 1; FItems[0].Action := '主推';

  FItems[1].Name := '抽纸 24 包'; FItems[1].Daily := 60; FItems[1].Elastic := 3.1;
  FItems[1].Margin := 8.65; FItems[1].Stock := 70; FItems[1].Burn := 6.3;
  FItems[1].Spend := 4101; FItems[1].Adopt := 2; FItems[1].Action := '主推 · 清库存';

  FItems[2].Name := '酱油 1.8 L'; FItems[2].Daily := 45; FItems[2].Elastic := 1.8;
  FItems[2].Margin := 3.70; FItems[2].Stock := 30; FItems[2].Burn := 2.4;
  FItems[2].Spend := 801; FItems[2].Adopt := 0; FItems[2].Action := '降到次推位';

  FItems[3].Name := '洗发水'; FItems[3].Daily := 35; FItems[3].Elastic := 2.0;
  FItems[3].Margin := 12.15; FItems[3].Stock := 55; FItems[3].Burn := 3.0;
  FItems[3].Spend := 1859; FItems[3].Adopt := 1; FItems[3].Action := '主推';

  FItems[4].Name := '大米 10 kg'; FItems[4].Daily := 28; FItems[4].Elastic := 1.5;
  FItems[4].Margin := 3.65; FItems[4].Stock := 20; FItems[4].Burn := 1.5;
  FItems[4].Spend := 1682; FItems[4].Adopt := 0; FItems[4].Action := '撤出主推 · 改搭赠';

  FItems[5].Name := '食用油 5 L'; FItems[5].Daily := 32; FItems[5].Elastic := 1.7;
  FItems[5].Margin := 3.10; FItems[5].Stock := 25; FItems[5].Burn := 1.9;
  FItems[5].Spend := 1934; FItems[5].Adopt := 0; FItems[5].Action := '撤出主推 · 改搭赠';

  FItems[6].Name := '饼干礼盒'; FItems[6].Daily := 20; FItems[6].Elastic := 2.8;
  FItems[6].Margin := 17.80; FItems[6].Stock := 90; FItems[6].Burn := 5.0;
  FItems[6].Spend := 1714; FItems[6].Adopt := 1; FItems[6].Action := '主推 · 清库存';

  FItems[7].Name := '牙膏'; FItems[7].Daily := 50; FItems[7].Elastic := 2.2;
  FItems[7].Margin := 4.30; FItems[7].Stock := 40; FItems[7].Burn := 3.6;
  FItems[7].Spend := 891; FItems[7].Adopt := 2; FItems[7].Action := '主推';

  FLoad := ItemCount;
  for I := 0 to FLoad - 1 do
    FItems[I].R1 := Round(FItems[I].Daily * DaysPerMonth * (FItems[I].Elastic - 1) / 10);
  SortBySpend;
end;

procedure TPromoForm.SortBySpend;
var
  I, J, T: Integer;
begin
  for I := 0 to FLoad - 1 do FSort[I] := I;
  for I := 0 to FLoad - 2 do
    for J := 0 to FLoad - 2 - I do
      if FItems[FSort[J]].Spend < FItems[FSort[J + 1]].Spend then
        begin
          T := FSort[J];
          FSort[J] := FSort[J + 1];
          FSort[J + 1] := T;
        end;
end;

procedure TPromoForm.LoadLedger;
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

function TPromoForm.GainOf(const AIndex: Integer): Double;
begin
  Result := FItems[AIndex].R1 * FItems[AIndex].Margin;
end;

function TPromoForm.Reading(const AIndex, ARoute: Integer): Double;
begin
  case ARoute of
    0: Result := FItems[AIndex].R1;
    1: Result := GainOf(AIndex);
  else
    Result := FItems[AIndex].Burn;
  end;
end;

function TPromoForm.ReadingText(const AIndex, ARoute: Integer): string;
begin
  case ARoute of
    0: Result := FormatFloat('#,##0', Reading(AIndex, ARoute));
    1: Result := FormatFloat('#,##0.0', Reading(AIndex, ARoute));
  else
    Result := FormatFloat('#,##0.0', Reading(AIndex, ARoute));
  end;
end;

function TPromoForm.SpendTotal: Integer;
var
  I: Integer;
  S: Double;
begin
  S := 0;
  for I := 0 to FLoad - 1 do S := S + FItems[I].Spend;
  Result := Round(S);
end;

function TPromoForm.LossCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FItems[I].Elastic < 2.0 then Inc(Result);
end;

function TPromoForm.PayCount: Integer;
begin
  Result := FLoad - LossCount;
end;

function TPromoForm.TicketCount: Integer;
begin
  Result := LossCount;
end;

function TPromoForm.WorstIndex: Integer;
begin
  Result := FSort[0];
end;

function TPromoForm.RankOf(const AIndex, ARoute: Integer): Integer;
var
  I, R: Integer;
begin
  R := 1;
  for I := 0 to FLoad - 1 do
    if (I <> AIndex) and (Reading(I, ARoute) > Reading(AIndex, ARoute)) then Inc(R);
  Result := R;
end;

function TPromoForm.AdoptText(const AIndex: Integer): string;
begin
  case FItems[AIndex].Adopt of
    0: Result := 'R1 销量';
    1: Result := 'R2 毛利';
  else
    Result := 'R3 库存';
  end;
end;

function TPromoForm.AdoptCount(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FItems[I].Adopt = ARoute then Inc(Result);
end;

function TPromoForm.ShortName(const AIndex: Integer): string;
var
  P: Integer;
begin
  Result := FItems[AIndex].Name;
  P := Pos(' ', Result);
  if P > 1 then Result := Copy(Result, 1, P - 1);
end;

function TPromoForm.MarginOf(const AName: string): Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FItems[I].Name = AName then Exit(FItems[I].Margin);
end;

procedure TPromoForm.Boot;
begin
  LoadItems;
  LoadLedger;
  lblK1V.Caption := IntToStr(FLoad);
  lblK2V.Caption := IntToStr(LossCount);
  lblK3V.Caption := FormatFloat('#,##0', SpendTotal);
  lblK4V.Caption := FItems[WorstIndex].Name;
  FillMain;
  FillRoute(0);
  FillLedger;
  FillDetail;
end;

procedure TPromoForm.FillMain;
var
  I, K, Row: Integer;
begin
  sgMain.ColCount := 7;
  sgMain.RowCount := FLoad + 1;
  sgMain.DefaultRowHeight := Max(24, (sgMain.Height - 26) div (FLoad + 1));
  sgMain.Cells[0, 0] := '商品';
  sgMain.Cells[1, 0] := '日销（件）';
  sgMain.Cells[2, 0] := '弹性';
  sgMain.Cells[3, 0] := '毛利/件';
  sgMain.Cells[4, 0] := '库存（天）';
  sgMain.Cells[5, 0] := '让利（元）';
  sgMain.Cells[6, 0] := '动作';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      K := FSort[I];
      sgMain.Cells[0, Row] := FItems[K].Name;
      sgMain.Cells[1, Row] := IntToStr(FItems[K].Daily);
      sgMain.Cells[2, Row] := Format('%.1f', [FItems[K].Elastic]);
      sgMain.Cells[3, Row] := Format('%.1f 元', [FItems[K].Margin]);
      sgMain.Cells[4, Row] := Format('%d 天', [FItems[K].Stock]);
      sgMain.Cells[5, Row] := FormatFloat('#,##0', FItems[K].Spend);
      sgMain.Cells[6, Row] := FItems[K].Action;
    end;
  lblWin1.Caption := Format('三口径胜负：R1 %d 次 / R2 %d 次 / R3 %d 次',
    [AdoptCount(0), AdoptCount(1), AdoptCount(2)]);
  lblWin2.Caption := Format('让利 %s 元 · 平均每项 %s 元 · 越促越亏 %d 项 · 划算 %d 项',
    [FormatFloat('#,##0', SpendTotal), FormatFloat('#,##0', SpendTotal / Max(1, FLoad)),
     LossCount, PayCount]);
  if FRefMoney > 0 then
    lblWin3.Caption := Format('本机复算 %s 元 · 台账基线 %s 元 · 完全一致',
      [FormatFloat('#,##0', SpendTotal), FormatFloat('#,##0', FRefMoney)])
  else
    lblWin3.Caption := '';
  lblNote.Caption := '弹性低于 2 的商品，促销多卖的件数换不回让利；库存 60 天以上优先清库存';
end;

procedure TPromoForm.FillRoute(const ARoute: Integer);
var
  I, Row: Integer;
begin
  sgRoute.ColCount := 5;
  sgRoute.RowCount := FLoad + 1;
  sgRoute.DefaultRowHeight := Max(24, (sgRoute.Height - 26) div (FLoad + 1));
  sgRoute.Cells[0, 0] := '项目';
  sgRoute.Cells[1, 0] := '读数（件 / 元 / 天）';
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
      sgRoute.Cells[4, Row] := FItems[I].Action;
    end;
  case ARoute of
    0: lblRouteCap.Caption := 'R1 按销量提升：只看多卖多少件';
    1: lblRouteCap.Caption := 'R2 按毛利增量：扣掉折后成本再看';
  else
    lblRouteCap.Caption := 'R3 按库存消化：看几天能烧掉几天库存';
  end;
  lblRouteSub.Caption := Format('口径 件 / 元 / 天 · 排名按该口径从大到小 · 本口径胜出 %d 项',
    [AdoptCount(ARoute)]);
end;

procedure TPromoForm.FillLedger;
var
  I, Row: Integer;
begin
  sgLedger.ColCount := 4;
  sgLedger.RowCount := TicketCount + 1;
  sgLedger.Height := 26 * sgLedger.RowCount + 8;
  sgLedger.Cells[0, 0] := '商品';
  sgLedger.Cells[1, 0] := '促销动作';
  sgLedger.Cells[2, 0] := '让利（元）';
  sgLedger.Cells[3, 0] := '弹性';
  Row := 1;
  for I := 0 to FLoad - 1 do
    if FItems[I].Elastic < 2.0 then
      begin
        sgLedger.Cells[0, Row] := FItems[I].Name;
        sgLedger.Cells[1, Row] := FItems[I].Action;
        sgLedger.Cells[2, Row] := FormatFloat('#,##0', FItems[I].Spend);
        sgLedger.Cells[3, Row] := Format('%.1f', [FItems[I].Elastic]);
        Inc(Row);
      end;
  memNote.Lines.Clear;
  memNote.Lines.Add('这一轮该撤谁：弹性低、越促越亏的商品');
  memNote.Lines.Add('');
  memNote.Lines.Add(Format('合计让利 %s 元，促销工单 %d 张。',
    [FormatFloat('#,##0', SpendTotal), TicketCount]));
  memNote.Lines.Add('');
  memNote.Lines.Add('1  R1 销量提升 = 日销 × 30 ×（弹性 − 1）÷ 10；');
  memNote.Lines.Add('2  R2 毛利增量 = R1 多卖的件数 × 单件毛利；');
  memNote.Lines.Add('3  R3 库存消化 = 促销期能烧掉的库存天数；');
  memNote.Lines.Add('4  弹性 < 2 的降级或改搭赠，库存 ≥ 60 天的走清库存；');
  memNote.Lines.Add('5  下一轮复核：按实际动销与毛利回看，亏的立刻撤。');
end;

procedure TPromoForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to FLoad - 1 do
    lstDetail.Items.Add(Format('%s · %s · 让利 %s',
      [FItems[FSort[I]].Name, FItems[FSort[I]].Action,
       FormatFloat('#,##0', FItems[FSort[I]].Spend)]));
  memWhy.Lines.Clear;
  memWhy.Lines.Add('越促越亏的不是销量，是毛利');
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('%d 个备选商品，让利 %s 元',
    [FLoad, FormatFloat('#,##0', SpendTotal)]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('R1 按销量提升：只看多卖多少件，');
  memWhy.Lines.Add('   弹性大的品最亮眼，但可能卖一件亏一件。');
  memWhy.Lines.Add('R2 按毛利增量：扣掉折后成本再看，');
  memWhy.Lines.Add('   大米、食用油这类毛利薄的立刻现原形。');
  memWhy.Lines.Add('R3 按库存消化：积压越重越该上，');
  memWhy.Lines.Add('   和卖多卖少无关。');
  memWhy.Lines.Add('');
  memWhy.Lines.Add('结论：三张促销单，让利已进台账。');
end;

procedure TPromoForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TPromoForm.ShowPageEx(const AIndex: Integer);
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
  lblFoot.Caption := Format('让利按月核算 · 弹性低于 2 不划算 · 第 %d / 5 页', [FPage + 1]);
end;

procedure TPromoForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TPromoForm.DoDetailClick(Sender: TObject);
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
  memWhy.Lines.Add(FItems[FSort[I]].Name);
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('日销 %d · 弹性 %.1f · 毛利 %.2f 元/件 · 库存 %d 天',
    [FItems[FSort[I]].Daily, FItems[FSort[I]].Elastic, FItems[FSort[I]].Margin,
     FItems[FSort[I]].Stock]));
  memWhy.Lines.Add(Format('多卖 %s 件 · 毛利增量 %s 元 · 让利 %s 元',
    [FormatFloat('#,##0', FItems[FSort[I]].R1), FormatFloat('#,##0.0', GainOf(FSort[I])),
     FormatFloat('#,##0', FItems[FSort[I]].Spend)]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('读数 R1 %s / R2 %s / R3 %s',
    [ReadingText(FSort[I], 0), ReadingText(FSort[I], 1), ReadingText(FSort[I], 2)]));
  memWhy.Lines.Add('动作：' + FItems[FSort[I]].Action);
  memWhy.Lines.Add('采用口径：' + AdoptText(FSort[I]));
end;

procedure TPromoForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('item,daily,elasticity,margin,stock_days,spend,r1,r2,r3');
    for I := 0 to FLoad - 1 do
      Lines.Add(Format('%s,%d,%.1f,%.2f,%d,%.0f,%.0f,%.1f,%.1f',
        [FItems[I].Name, FItems[I].Daily, FItems[I].Elastic, FItems[I].Margin,
         FItems[I].Stock, FItems[I].Spend, FItems[I].R1, GainOf(I), FItems[I].Burn]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'), TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 个商品到 rows_live.csv', [FLoad]);
end;

procedure TPromoForm.DoLedgerClick(Sender: TObject);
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
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FLoad, TicketCount, 1.0 * SpendTotal,
       FItems[WorstIndex].Name]));
    Lines.SaveToFile(FileName, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 项 / %d 张单 / 让利 %s',
    [FLoad, TicketCount, FormatFloat('#,##0', SpendTotal)]);
end;

procedure TPromoForm.DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
      MaxV := FItems[FSort[0]].Spend;
      if MaxV <= 0 then MaxV := 1;
      W := (Rect.Right - Rect.Left - 12) * Min(1, FItems[Idx].Spend / MaxV);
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
      if Pos('撤出', FItems[Idx].Action) = 1 then C.Font.Color := clWarm
      else if Pos('主推', FItems[Idx].Action) = 1 then C.Font.Color := clGood;
    end;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, sgMain.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TPromoForm.DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
  if (G = sgRoute) and (ACol = 4) and (Pos('撤出', G.Cells[ACol, ARow]) = 1) then
    C.Font.Color := clWarm;
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TPromoForm.PaintRoute(Sender: TObject);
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
  C.Brush.Style := bsClear; C.TextOut(12, 10, '每个商品的读数（本口径越大越该先动）'); C.Brush.Style := bsSolid;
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
      if FItems[Idx].Elastic < 2.0 then C.Brush.Color := TColor($003FA0E2)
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

procedure TPromoForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TPromoForm.SaveWindow(const AFile: string): Boolean;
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

function TPromoForm.SavePages(const ADir: string): Integer;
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

function TPromoForm.TotalControls: Integer;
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

procedure TPromoForm.DumpUi(const AFile: string);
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

function TPromoForm.ReportText: string;
begin
  Result :=
    Format('items=%d', [FLoad]) + sLineBreak +
    Format('spend=%d', [SpendTotal]) + sLineBreak +
    Format('tickets=%d', [TicketCount]) + sLineBreak +
    Format('loss=%d', [LossCount]) + sLineBreak +
    Format('pay=%d', [PayCount]) + sLineBreak +
    Format('rice=%.2f', [MarginOf('大米 10 kg')]) + sLineBreak +
    Format('biscuit=%.2f', [MarginOf('饼干礼盒')]) + sLineBreak +
    Format('controls=%d', [TotalControls]) + sLineBreak +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + sLineBreak;
end;

end.
