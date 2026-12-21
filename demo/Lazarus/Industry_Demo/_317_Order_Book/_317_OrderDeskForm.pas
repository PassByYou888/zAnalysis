unit _317_OrderDeskForm;

{

  Window for demo 317 - the order book (LCL).

  Ported from S:\Industry_Demo\_317_Order_Book\_317_OrderDeskForm.pas.

  A manifest, not a dashboard: cream paper, ruled columns, and a red stamp on
  the rows that shipped late.  Fourteen rows are the whole demo; the right side
  is what those fourteen rows add up to and what happens if the whole book is
  promised at one date instead.

      header
      KPI strip (orders / units / on time / contribution)
      +--------------------------------+--------------------------+
      | 订单本: 14 rows, stamped       | 按承诺分档 7/5/3          |
      | dimmed when filtered out       | 统一改到某一天（曲线）     |
      +--------------------------------+--------------------------+

  Port notes:
    * both paint boxes are alClient inside their cards, and the original keeps
      two pixel side margins plus a title-high top margin.  LCL expresses those
      with BorderSpacing and honours all four sides, so PaintBook carries
      Left 2 / Top 36 / Right 2 / Bottom 2 and PaintSide Left 2 / Top 34 /
      Right 2 / Bottom 2.  Leaving Right/Bottom out made the preview 868x642
      instead of the Delphi 866x640, which the pixel diff refuses;
    * the two combos get their ItemIndex in FormShow behind FSilent: setting a
      TComboBox item in FormCreate raises EOSError 6 on LCL (defect #19), and
      the guard also keeps the OnChange handlers from running before the scene
      has a state worth redrawing;
    * the export goes through DemoWriteCsv so the file is UTF-8 with a BOM, the
      same bytes the Delphi TStrings.SaveToFile(..., TEncoding.UTF8) wrote;
    * OnClose is declared in the .lfm rather than in code: closing the window
      leaves <exe>_screen.png behind, and the click sweep can reach Close twice,
      so FClosed keeps the second pass from overwriting the first frame.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _317_OrderDeskScene;

type
  TOrderDeskForm = class(TForm)
    PanelTop: TPanel;
    LblTitle: TLabel;
    LblSub: TLabel;
    BtnClose: TButton;
    PanelKpi: TPanel;
    Cell1: TPanel;
    Cap1: TLabel;
    Val1: TLabel;
    Det1: TLabel;
    Cell2: TPanel;
    Cap2: TLabel;
    Val2: TLabel;
    Det2: TLabel;
    Cell3: TPanel;
    Cap3: TLabel;
    Val3: TLabel;
    Det3: TLabel;
    Cell4: TPanel;
    Cap4: TLabel;
    Val4: TLabel;
    Det4: TLabel;
    PanelBody: TPanel;
    CardBook: TPanel;
    LblBookTitle: TLabel;
    LblBookTag: TLabel;
    PaintBook: TPaintBox;
    CardSide: TPanel;
    LblSideTitle: TLabel;
    PaintSide: TPaintBox;
    PanelBottom: TPanel;
    LblFilterCap: TLabel;
    ComboFilter: TComboBox;
    LblAimCap: TLabel;
    ComboAim: TComboBox;
    BtnExport: TButton;
    BtnAbout: TButton;
    LblStatus: TLabel;
    TimerResize: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintBookPaint(Sender: TObject);
    procedure PaintSidePaint(Sender: TObject);
    procedure ComboFilterChange(Sender: TObject);
    procedure ComboAimChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TOrderDeskScene;
    FOutDir: string;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    FFilter: Double;
    FAim: Double;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawBook(const C: TCanvas; const W, H: Integer);
    procedure DrawSide(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer;
      const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  OrderForm317: TOrderDeskForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_317_Order_Book';

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CPaper, CBand, CRule, CInk, CMuted, CRed, CGreen, CAmber: TColor;

procedure Say(const C: TCanvas; const X, Y: Integer; const S: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean = False);
begin
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := ASize;
  C.Font.Color := AColor;
  if ABold then C.Font.Style := [fsBold] else C.Font.Style := [];
  C.Brush.Style := bsClear;
  C.TextOut(X, Y, S);
  C.Brush.Style := bsSolid;
end;

procedure SayNum(const C: TCanvas; const XRight, Y: Integer; const S: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean = False);
begin
  C.Font.Name := 'Consolas';
  C.Font.Size := ASize;
  C.Font.Color := AColor;
  if ABold then C.Font.Style := [fsBold] else C.Font.Style := [];
  C.Brush.Style := bsClear;
  C.TextOut(XRight - C.TextWidth(S), Y, S);
  C.Brush.Style := bsSolid;
end;

procedure Box(const C: TCanvas; const X1, Y1, X2, Y2: Integer;
  const AColor: TColor);
begin
  C.Brush.Color := AColor;
  C.Brush.Style := bsSolid;
  C.FillRect(Rect(X1, Y1, X2, Y2));
end;

procedure Seg(const C: TCanvas; const X1, Y1, X2, Y2: Integer;
  const AColor: TColor; const AWidth: Integer = 1);
begin
  C.Pen.Color := AColor;
  C.Pen.Width := AWidth;
  C.MoveTo(X1, Y1);
  C.LineTo(X2, Y2);
  C.Pen.Width := 1;
end;

function Pick(const ATest: Boolean; const AYes, ANo: TColor): TColor;
begin
  if ATest then Result := AYes else Result := ANo;
end;

function PickS(const ATest: Boolean; const AYes, ANo: string): string;
begin
  if ATest then Result := AYes else Result := ANo;
end;

function Wan(const AValue: Double): string;
begin
  Result := FormatFloat('#,##0.0', AValue / 10000);
end;

function Num(const AValue: Double): string;
begin
  Result := FormatFloat('#,##0', AValue);
end;

procedure TOrderDeskForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('317 order book');
  FOutDir := DemoExeDir;

  CPaper := C_(247, 243, 233);
  CBand := C_(239, 232, 214);
  CRule := C_(216, 208, 188);
  CInk := C_(43, 42, 38);
  CMuted := C_(139, 133, 120);
  CRed := C_(176, 58, 46);
  CGreen := C_(62, 107, 79);
  CAmber := C_(176, 122, 40);

  FScene := TOrderDeskScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  FFilter := 0;
  FAim := 8;

  Color := CPaper;
  PanelTop.Color := CPaper;
  PanelKpi.Color := CPaper;
  PanelBody.Color := CPaper;
  PanelBottom.Color := CPaper;
  Cell1.Color := CPaper;
  Cell2.Color := CPaper;
  Cell3.Color := CPaper;
  Cell4.Color := CPaper;
  CardBook.Color := CPaper;
  CardSide.Color := CPaper;

  Caption := '317 订单本 — 十四行单子各自结成了什么';
  LblTitle.Caption := '订 单 本';
  LblSub.Caption := '317 · 销售 · 迟到不是服务问题，是账面上一笔一笔的罚款';
  BtnClose.Caption := '关闭';

  LblBookTitle.Caption := '本 期 十 四 行';
  LblBookTag.Caption := '红章是迟到的行；淡掉的行不在当前这一档里';
  LblSideTitle.Caption := '这十四行结成了什么';

  LblFilterCap.Caption := '看哪一档';
  LblAimCap.Caption := '全本改到';
  BtnExport.Caption := '导出订单表';
  BtnAbout.Caption := '关于';

  ComboFilter.Items.Clear;
  ComboFilter.Items.Add('全部十四行');
  ComboFilter.Items.Add('七天承诺');
  ComboFilter.Items.Add('五天承诺');
  ComboFilter.Items.Add('三天承诺');

  ComboAim.Items.Clear;
  ComboAim.Items.Add('5 天');
  ComboAim.Items.Add('6 天');
  ComboAim.Items.Add('7 天');
  ComboAim.Items.Add('8 天');
  ComboAim.Items.Add('9 天');
  ComboAim.Items.Add('12 天');
end;

procedure TOrderDeskForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TOrderDeskForm.FormShow(Sender: TObject);
begin
  { The combos start where the Delphi window started them, but the index is set
    here and not in FormCreate (defect #19). }
  FSilent := True;
  ComboFilter.ItemIndex := 0;
  ComboAim.ItemIndex := 3;
  FSilent := False;

  Layout;
  UpdateKpi;
  if FFatal <> '' then
    UpdateStatus('准备失败：' + FFatal)
  else
    UpdateStatus('十四行原样摊开');
end;

procedure TOrderDeskForm.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves.  The click sweep can
    reach Close twice, so only the first pass captures. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TOrderDeskForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TOrderDeskForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintBook.Invalidate;
  PaintSide.Invalidate;
  if FReady then UpdateStatus('窗口尺寸变了，列宽重排');
  FReady := True;
end;

procedure TOrderDeskForm.Layout;
var
  W, W4: Integer;
begin
  W := PanelKpi.ClientWidth - 24;
  if W < 320 then W := 320;
  W4 := W div 4;
  Cell1.Width := W4;
  Cell2.Width := W4;
  Cell3.Width := W4;
  Cell4.Width := W4;

  { The book keeps most of the width, but never squeezes the side card below
    three hundred pixels. }
  W := PanelBody.ClientWidth;
  CardBook.Width := W * 64 div 100;
  if CardBook.Width < 600 then CardBook.Width := 600;
  if CardBook.Width > W - 300 then CardBook.Width := W - 300;
end;

procedure TOrderDeskForm.UpdateKpi;
var
  T: TOrderTotals;
begin
  T := FScene.Totals;
  Cap1.Caption := '本期单子';
  Val1.Caption := IntToStr(T.Orders) + ' 单';
  Det1.Caption := Format('%s 件，均价 %s 元', [Num(T.Units),
    FormatFloat('0.0', T.Margin / T.Units + 85)]);

  Cap2.Caption := '按时交付';
  Val2.Caption := IntToStr(T.OnTime) + ' / ' + IntToStr(T.Orders);
  Det2.Caption := Format('按时率 %s，迟到共 %s 件·天', [
    FormatFloat('0%', T.OnTimeRate),
    Num((T.Penalty / 8))]);

  Cap3.Caption := '罚款';
  Val3.Caption := Wan(T.Penalty) + ' 万';
  Det3.Caption := Format('按 8 元/件·天收，占毛利 %s', [
    FormatFloat('0.0%', T.Penalty / T.Margin)]);

  Cap4.Caption := '贡献';
  Val4.Caption := Wan(T.Contribution) + ' 万';
  Det4.Caption := Format('毛利 %s 万 减 运费 %s 万 减 罚款 %s 万', [
    Wan(T.Margin), Wan(T.Freight), Wan(T.Penalty)]);
end;

procedure TOrderDeskForm.UpdateStatus(const ANote: string);
var
  P: TOrderPost;
begin
  P := FScene.Post(FAim);
  LblStatus.Caption := Format('全本改到 %s 天：贡献 %s 万（原样 %s 万）／ 罚款 %s 万 ／ '
    + '单量系数 %.3f ／ 峰顶 %.2f 天 %s 万 ／ %s',
    [FormatFloat('0', FAim), Wan(P.Contribution),
     Wan(FScene.Totals.Contribution), Wan(P.Penalty), P.Factor,
     FScene.Best.Days, Wan(FScene.Best.Contribution), ANote]);
end;

{ --------------------------------------------------------------- the book }

procedure TOrderDeskForm.DrawBook(const C: TCanvas; const W, H: Integer);
const
  Cols: array[0..9] of Double = (0.000, 0.050, 0.170, 0.260, 0.320, 0.380,
    0.440, 0.540, 0.640, 0.740);
var
  I, Y, RowH, TextY, X0, XStamp: Integer;
  L, Heavy: TOrderLine;
  Dim: Boolean;
  HeavyLine: Integer;
  HeavyOrder: string;
  HeavyLate, HeavyContribution, HeavyPenalty: Double;
  ColX: array[0..9] of Integer;
begin
  Box(C, 0, 0, W, H, CPaper);

  for I := 0 to 9 do
    ColX[I] := 12 + Round((W - 70) * Cols[I]);
  XStamp := W - 58;

  { header }
  SayNum(C, ColX[1] - 4, 6, '#', 8, CMuted);
  Say(C, ColX[2], 6, '客户', 8, CMuted);
  SayNum(C, ColX[4] - 6, 6, '件数', 8, CMuted);
  SayNum(C, ColX[5] - 6, 6, '承诺', 8, CMuted);
  SayNum(C, ColX[6] - 6, 6, '实际', 8, CMuted);
  SayNum(C, ColX[7] - 6, 6, '毛利万', 8, CMuted);
  SayNum(C, ColX[8] - 6, 6, '运费万', 8, CMuted);
  SayNum(C, ColX[9] - 6, 6, '罚款万', 8, CMuted);
  SayNum(C, W - 72, 6, '贡献万', 8, CMuted);
  Seg(C, 10, 24, W - 12, 24, CInk);

  RowH := (H - 52) div 14;
  if RowH > 40 then RowH := 40;
  Y := 28;

  for I := 0 to FScene.Count - 1 do
    begin
      L := FScene.LineOf(I);
      Dim := (FFilter > 0) and (Abs(L.Order.Promise - FFilter) > 0.01);

      if not Dim then
        begin
          if Odd(I) then Box(C, 10, Y, W - 12, Y + RowH - 1, CBand);
        end;

      TextY := Y + RowH div 2 - 9;

      SayNum(C, ColX[1] - 4, TextY, IntToStr(L.Order.Id), 9,
        Pick(Dim, CRule, CMuted));
      Say(C, ColX[2], TextY - 1, L.Order.Customer, 9,
        Pick(Dim, CRule, CInk), not Dim);
      SayNum(C, ColX[4] - 6, TextY, Num(L.Order.Units), 9,
        Pick(Dim, CRule, CInk));
      SayNum(C, ColX[5] - 6, TextY, FormatFloat('0', L.Order.Promise), 9,
        Pick(Dim, CRule, CInk));
      SayNum(C, ColX[6] - 6, TextY, FormatFloat('0', L.Order.Actual), 9,
        Pick(Dim, CRule, Pick(L.OnTime, CInk, CRed)));
      SayNum(C, ColX[7] - 6, TextY, FormatFloat('0.0', L.Margin / 10000), 9,
        Pick(Dim, CRule, CInk));
      SayNum(C, ColX[8] - 6, TextY, FormatFloat('0.0', L.Freight / 10000), 9,
        Pick(Dim, CRule, CMuted));
      SayNum(C, ColX[9] - 6, TextY, FormatFloat('0.0', L.Penalty / 10000), 9,
        Pick(Dim, CRule, Pick(L.Penalty > 0, CRed, CMuted)));
      SayNum(C, W - 72, TextY, FormatFloat('0.0', L.Contribution / 10000), 9,
        Pick(Dim, CRule, CInk), not Dim);

      { the stamp: a red ring with the lateness inside }
      if L.Penalty > 0 then
        begin
          C.Brush.Style := bsClear;
          C.Pen.Color := Pick(Dim, CRule, CRed);
          C.Pen.Width := 2;
          C.Ellipse(XStamp, TextY - 5, XStamp + 30, TextY + 21);
          C.Pen.Width := 1;
          Say(C, XStamp + 7, TextY - 1, FormatFloat('0', L.LateDays), 9,
            Pick(Dim, CRule, CRed), True);
        end
      else if not Dim then
        Say(C, XStamp + 4, TextY - 1, '按时', 8, CGreen);

      Seg(C, 10, Y + RowH - 1, W - 12, Y + RowH - 1, CRule);
      Y := Y + RowH;
    end;

  { the summary line under the book }
  HeavyLine := 0;
  HeavyOrder := '';
  HeavyLate := 0;
  HeavyContribution := 0;
  HeavyPenalty := 0;
  for I := 0 to FScene.Count - 1 do
    begin
      L := FScene.LineOf(I);
      if L.Penalty > HeavyPenalty then
        begin
          HeavyPenalty := L.Penalty;
          HeavyLine := L.Order.Id;
          HeavyOrder := L.Order.Customer;
          HeavyLate := L.LateDays;
          HeavyContribution := L.Contribution;
        end;
    end;

  Y := 28 + RowH * 14 + 8;
  if Y + 46 < H then
    begin
      Seg(C, 10, Y, W - 12, Y, CInk);
      Say(C, 12, Y + 6, Format('合计 %d 单 · %s 件 · 毛利 %s 万 · 运费 %s 万 · '
        + '罚款 %s 万 · 贡献 %s 万',
        [FScene.Totals.Orders, Num(FScene.Totals.Units),
         Wan(FScene.Totals.Margin), Wan(FScene.Totals.Freight),
         Wan(FScene.Totals.Penalty), Wan(FScene.Totals.Contribution)]), 9, CInk, True);
      Say(C, 12, Y + 24, Format('按时 %d 单；罚款最重的一行是第 %d 行（%s），'
        + '迟到 %s 天把这一单的贡献压到 %s 万。',
        [FScene.Totals.OnTime, HeavyLine, HeavyOrder, FormatFloat('0',
         HeavyLate), Wan(HeavyContribution)]), 8, CMuted);
    end;
end;

{ --------------------------------------------------------------- the side }

procedure TOrderDeskForm.DrawSide(const C: TCanvas; const W, H: Integer);
var
  I, Y, BlockH, BarX, BarW, BarTop, X, Yy, PY, PH, PX, PW: Integer;
  B: array[0..2] of TOrderTotals;
  Days: array[0..2] of Integer;
  MaxC, Lo, Hi, V, D: Double;
  P: TOrderPost;

  { The two axis maps read the outer PX/PY/PW/PH, so the curve and the markers
    can never disagree about where a day or a yuan lands. }
  function YOf(const AValue: Double): Integer;
  begin
    Result := PY + PH - Round(PH * (AValue - Lo) / (Hi - Lo));
  end;

  function XOf(const ADays: Double): Integer;
  begin
    Result := PX + Round(PW * (ADays - 3) / 11);
  end;

begin
  Box(C, 0, 0, W, H, CPaper);
  Days[0] := 7;
  Days[1] := 5;
  Days[2] := 3;
  MaxC := 1;
  for I := 0 to 2 do
    begin
      B[I] := FScene.Bucket(Days[I]);
      if B[I].Contribution > MaxC then MaxC := B[I].Contribution;
    end;

  { three stamped blocks, one per promise }
  Y := 6;
  BlockH := 74;
  for I := 0 to 2 do
    begin
      Say(C, 12, Y, Format('%d 天承诺', [Days[I]]), 11, CInk, True);
      SayNum(C, W - 14, Y + 1, Format('%d 单', [B[I].Orders]), 9, CMuted);
      Say(C, 12, Y + 22, Format('按时 %d/%d · 罚款 %s 万 · 运费 %s 万',
        [B[I].OnTime, B[I].Orders, Wan(B[I].Penalty), Wan(B[I].Freight)]),
        8, CMuted);

      BarX := 12;
      BarW := W - 96;
      BarTop := Y + 44;
      Box(C, BarX, BarTop, BarX + BarW, BarTop + 12, CBand);
      Box(C, BarX, BarTop,
        BarX + Round(BarW * B[I].Contribution / MaxC), BarTop + 12,
        Pick(B[I].Contribution >= 0, CGreen, CRed));
      SayNum(C, W - 14, Y + 38, Wan(B[I].Contribution), 11, CInk, True);

      Seg(C, 10, Y + BlockH - 6, W - 10, Y + BlockH - 6, CRule);
      Y := Y + BlockH;
    end;

  { the re-promise curve }
  Say(C, 12, Y + 2, '全本统一改到哪一天', 11, CInk, True);
  Say(C, 12, Y + 22, '单量随承诺长短按弹性 0.35 缩放，罚款按 8 元/件·天算',
    8, CMuted);

  PX := 54;
  PY := Y + 44;
  PW := W - 54 - 18;
  PH := H - PY - 74;
  if PH < 90 then PH := 90;

  Lo := 0;
  Hi := 0;
  D := 3;
  while D <= 14 do
    begin
      V := FScene.Post(D).Contribution;
      if V < Lo then Lo := V;
      if V > Hi then Hi := V;
      D := D + 0.25;
    end;
  Lo := Lo - Abs(Lo) * 0.18 - 1;
  Hi := Hi * 1.10;

  for I := 0 to 3 do
    begin
      Yy := PY + PH * I div 3;
      Seg(C, PX, Yy, PX + PW, Yy, CRule);
      SayNum(C, PX - 6, Yy - 7, FormatFloat('#,##0', (Hi - (Hi - Lo) * I / 3)
        / 10000), 8, CMuted);
    end;

  C.Pen.Color := CInk;
  C.Pen.Width := 2;
  D := 3;
  while D <= 14.001 do
    begin
      X := XOf(D);
      Yy := YOf(FScene.Post(D).Contribution);
      if D = 3 then C.MoveTo(X, Yy) else C.LineTo(X, Yy);
      D := D + 0.25;
    end;
  C.Pen.Width := 1;

  { the book as it stands, and what sales wants }
  Seg(C, XOf(3), PY, XOf(3), PY + PH, CRed);
  Say(C, XOf(3) - 16, PY + 2, '三天', 8, CRed);
  X := XOf(FAim);
  Seg(C, X, PY, X, PY + PH, CAmber);
  Say(C, X + 3, PY + PH - 16, FormatFloat('0', FAim) + ' 天', 8, CAmber);

  P := FScene.Best;
  X := XOf(P.Days);
  Yy := YOf(P.Contribution);
  C.Brush.Color := CGreen;
  C.Pen.Color := CGreen;
  C.Ellipse(X - 4, Yy - 4, X + 4, Yy + 4);
  Say(C, X + 8, Yy - 18, FormatFloat('0.00', P.Days) + ' 天', 9, CGreen, True);

  for I := 3 to 14 do
    if Odd(I) then
      SayNum(C, XOf(I) + 2, PY + PH + 4, IntToStr(I), 8, CMuted);
  SayNum(C, PX + PW - 16, PY + PH + 16, '天', 8, CMuted);

  { the reading under the curve }
  if PY + PH + 40 < H then
    begin
      Seg(C, 10, PY + PH + 34, W - 10, PY + PH + 34, CRule);
      Say(C, 12, PY + PH + 40, Format('原样 %s 万；全本改到 %s 天 %s 万；'
        + '峰顶 %s 天 %s 万。',
        [Wan(FScene.Totals.Contribution), FormatFloat('0', FAim),
         Wan(FScene.Post(FAim).Contribution), FormatFloat('0.00', P.Days),
         Wan(P.Contribution)]), 8, CInk);
      Say(C, 12, PY + PH + 56, '罚款会掉到零，但单量也会掉；两条曲线交叉的地方就是峰顶。',
        8, CMuted);
    end;
end;

procedure TOrderDeskForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CPaper);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TOrderDeskForm.PaintBookPaint(Sender: TObject);
begin
  try
    DrawBook(PaintBook.Canvas, PaintBook.ClientWidth, PaintBook.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintBook.Canvas, PaintBook.ClientWidth,
        PaintBook.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TOrderDeskForm.PaintSidePaint(Sender: TObject);
begin
  try
    DrawSide(PaintSide.Canvas, PaintSide.ClientWidth, PaintSide.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintSide.Canvas, PaintSide.ClientWidth,
        PaintSide.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ---------------------------------------------------------------- actions }

procedure TOrderDeskForm.ComboFilterChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
    Exit;
  case ComboFilter.ItemIndex of
    1: FFilter := 7;
    2: FFilter := 5;
    3: FFilter := 3;
  else
    FFilter := 0;
  end;
  PaintBook.Invalidate;
  UpdateStatus('筛选 ' + ComboFilter.Text);
end;

procedure TOrderDeskForm.ComboAimChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
    Exit;
  case ComboAim.ItemIndex of
    0: FAim := 5;
    1: FAim := 6;
    2: FAim := 7;
    3: FAim := 8;
    4: FAim := 9;
  else
    FAim := 12;
  end;
  PaintSide.Invalidate;
  UpdateStatus('全本改到 ' + ComboAim.Text);
end;

procedure TOrderDeskForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
  L: TOrderLine;
  FileName: string;
begin
  FileName := DemoOutFile('order_book', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('id,customer,units,price,promise,actual,late_days,on_time,'
      + 'margin,freight,penalty,contribution,contribution_at_aim');
    for I := 0 to FScene.Count - 1 do
      begin
        L := FScene.LineOf(I);
        Lines.Add(Format('%d,%s,%.0f,%.0f,%.0f,%.0f,%.0f,%d,%.0f,%.0f,%.0f,%.0f,%.0f',
          [L.Order.Id, L.Order.Customer, L.Order.Units, L.Order.Price,
           L.Order.Promise, L.Order.Actual, L.LateDays, Ord(L.OnTime),
           L.Margin, L.Freight, L.Penalty, L.Contribution,
           FScene.Reprice(I, FAim).Contribution]));
      end;
    Lines.Add(Format('# aim=%.0f best_days=%.2f best_contribution=%.0f',
      [FAim, FScene.Best.Days, FScene.Best.Contribution]));
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TOrderDeskForm.BtnAboutClick(Sender: TObject);
var
  B7, B3: TOrderTotals;
begin
  B7 := FScene.Bucket(7);
  B3 := FScene.Bucket(3);
  ShowMessage('演示 317 ／ 销售·订单本' + sLineBreak + sLineBreak
    + Format('十四行、%s 件、毛利 %s 元；罚款 %s 元，其中三天档 %s 元、七天档 %s 元。',
      [Num(FScene.Totals.Units), Num(FScene.Totals.Margin),
       Num(FScene.Totals.Penalty), Num(B3.Penalty), Num(B7.Penalty)])
    + sLineBreak + sLineBreak
    + Format('三天档五单只按时两单，罚款 %s 元；七天档四单也按时两单，'
      + '罚款只有 %s 元。承诺越短，罚款越重，运费还更贵——两笔一起收。',
      [Num(B3.Penalty), Num(B7.Penalty)]) + sLineBreak + sLineBreak
    + Format('全本改到一天：单量按 0.35 的弹性缩放，峰顶在 %.2f 天，'
      + '贡献 %s 元（原样 %s 元）。', [FScene.Best.Days,
      Num(FScene.Best.Contribution), Num(FScene.Totals.Contribution)])
    + sLineBreak + sLineBreak
    + '自检逐条验过：每行毛利/运费/罚款/贡献四个恒等式、'
    + '三档相加等于全本、按时单数与罚款笔数、'
    + '七天改期后罚款正好 73,600、峰顶两侧各半天都更低。');
end;

procedure TOrderDeskForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TOrderDeskForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the book at box size, so it can be compared with the Delphi
    _preview.png pixel for pixel (866x640 at the default window). }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(420, PaintBook.ClientWidth);
    Bmp.Height := Math.Max(260, PaintBook.ClientHeight);
    DrawBook(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TOrderDeskForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TOrderDeskForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TOrderDeskForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TOrderDeskForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintBook.Invalidate;
  PaintSide.Invalidate;
  PaintBook.Update;
  PaintSide.Update;
end;

end.
