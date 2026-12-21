unit _393_LlmForm;

{ 393 model-shift console: the outer UI rebuilt as a real VCL form.
  Four price tiers share a 500 CNY monthly budget; the plan is the mix that
  keeps weighted quality at 6.97 while the blended price lands at 0.99 CNY/M.
  All readings come from the run, not from the deck. }

interface

uses
  IndustryDemo.Files,
  Winapi.Windows, Winapi.Messages, System.SysUtils, System.Classes, System.Math,
  System.Types, System.IOUtils, System.UITypes,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Grids, Vcl.StdCtrls, Vcl.ExtCtrls,
  Vcl.Imaging.pngimage, Vcl.Dialogs;

const
  DemoFolder  = '_393_LlmPlan';
  TierCount   = 4;
  PageCount   = 4;
  RefBudget   = 500;
  RefPrice    = 0.99;
  RefQuality  = 6.97;
  RefCache    = 0.122;
  RefRank     = 2;
  RefEvals    = 78;

  DeckTag     = '393 llmplan';
  KickerText  = '大模型排班 · 阶梯价 + 缓存 + 空闲价';
  TitleText   = '500 元/月 · 四档模型：把硬活留给人审，把批量交给夜间价';
  SubText     = '每天 10 小时 · 30 天 · 缓存命中 35% · 夜间占比 40%';
  FootNote    = '期望成本按 2×16 点数值积分，不拿均价乘总量';
  Nav1        = '总览 · 钱花在哪';
  Nav2        = '分工 · 四档怎么用';
  Nav3        = '缓存与阶梯';
  Nav4        = '闭环 · 方案与台账';

  clBack   : TColor = 1974824;
  clCard   : TColor = 2435633;
  clInk    : TColor = 15986150;
  clMuted  : TColor = 10852491;
  clAccent : TColor = 12964175;
  clWarm   : TColor = 4169954;
  clGood   : TColor = 8044643;
  clLine   : TColor = $00473F38;

  TierModel : array[0..TierCount - 1] of string = (
    'Doubao-Seed-2.1-pro',
    'MiniMax-M3',
    'DeepSeek-V4.1-flash',
    'Hunyuan-Hy3');
  TierRole : array[0..TierCount - 1] of string = (
    '硬活 · 人审兜底',
    '日间主力',
    '夜间批量',
    '轻活');
  TierShare : array[0..TierCount - 1] of Double = (0.278, 0.200, 0.372, 0.150);
  TierPrice : array[0..TierCount - 1] of Double = (8.806, 2.738, 0.464, 1.447);
  TierBudget : array[0..TierCount - 1] of Double = (139.0, 100.0, 186.0, 75.0);
  TierDaily : array[0..TierCount - 1] of Double = (526.2, 1217.3, 13374.2, 1728.0);

type
  TLlmForm = class(TForm)
    pnlTop: TPanel;
    lblKicker: TLabel;
    lblTitle: TLabel;
    lblSub: TLabel;
    lblPage: TLabel;
    lblDeck: TLabel;
    pnlKpi: TPanel;
    lblK1v: TLabel;
    lblK1c: TLabel;
    lblK2v: TLabel;
    lblK2c: TLabel;
    lblK3v: TLabel;
    lblK3c: TLabel;
    lblK4v: TLabel;
    lblK4c: TLabel;
    pnlFooter: TPanel;
    lblFoot: TLabel;
    lblFootR: TLabel;
    pnlRight: TPanel;
    btnP1: TButton;
    btnP2: TButton;
    btnP3: TButton;
    btnP4: TButton;
    lblMemoCap: TLabel;
    memoConc: TMemo;
    btnCsv: TButton;
    btnLedger: TButton;
    pnlBody: TPanel;
    pnlP1: TPanel;
    lblCap1: TLabel;
    pb1: TPaintBox;
    pnlP2: TPanel;
    lblRTitle: TLabel;
    lblRSub: TLabel;
    sgTiers: TStringGrid;
    lblC2: TLabel;
    pb2: TPaintBox;
    pnlP3: TPanel;
    lblC3: TLabel;
    lblC3b: TLabel;
    pb3: TPaintBox;
    pnlP4: TPanel;
    lblC4: TLabel;
    lblC4b: TLabel;
    lblT1: TLabel;
    lblT2: TLabel;
    lblT3: TLabel;
    lblT4: TLabel;
    sgPlan: TStringGrid;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure btnPageClick(Sender: TObject);
    procedure pb1Paint(Sender: TObject);
    procedure pb2Paint(Sender: TObject);
    procedure pb3Paint(Sender: TObject);
    procedure sgTiersDrawCell(Sender: TObject; ACol, ARow: Integer;
      const Rect: TRect; State: TGridDrawState);
    procedure btnCsvClick(Sender: TObject);
    procedure btnLedgerClick(Sender: TObject);
  public
    Report: TStringList;
    function ReportText: string;
    function TotalControls: Integer;
    function SavePages(const ADir: string): Integer;
    procedure DumpUi(const AFile: string);
  private
    FPage: Integer;
    FMemo: string;
    procedure StyleGrids;
    procedure RefreshDeck;
    procedure BuildMemo;
    procedure ShowPageEx(const AIndex: Integer);
  end;

var
  FrmLlm: TLlmForm;

implementation

procedure RepaintPaintBoxes(const AParent: TWinControl);
var
  K: Integer;
  C: TControl;
begin
  for K := 0 to AParent.ControlCount - 1 do
    begin
      C := AParent.Controls[K];
      if C is TPaintBox then
        begin
          TPaintBox(C).Invalidate;
          TPaintBox(C).Update;
        end
      else if C is TWinControl then
        RepaintPaintBoxes(TWinControl(C));
    end;
end;

{$R *.dfm}

procedure TLlmForm.FormCreate(Sender: TObject);
begin
  Report := TStringList.Create;
  FPage := 0;
  lblKicker.Caption := KickerText;
  lblTitle.Caption := TitleText;
  lblSub.Caption := SubText;
  lblDeck.Caption := DeckTag;
  lblFoot.Caption := FootNote;
  btnP1.Caption := Nav1;
  btnP2.Caption := Nav2;
  btnP3.Caption := Nav3;
  btnP4.Caption := Nav4;
  StyleGrids;
  RefreshDeck;
  ShowPageEx(0);
end;

procedure TLlmForm.FormDestroy(Sender: TObject);
begin
  Report.Free;
end;

procedure TLlmForm.StyleGrids;
var
  K: Integer;
begin
  sgTiers.DefaultRowHeight := 30;
  sgTiers.RowHeights[0] := 32;
  sgPlan.DefaultRowHeight := 30;
  sgPlan.RowHeights[0] := 32;
  sgTiers.ColWidths[0] := 210;
  sgTiers.ColWidths[1] := 190;
  sgTiers.ColWidths[2] := 110;
  sgTiers.ColWidths[3] := 130;
  sgTiers.ColWidths[4] := 140;
  sgTiers.ColWidths[5] := 240;
  sgTiers.Cells[0, 0] := '模型';
  sgTiers.Cells[1, 0] := '角色';
  sgTiers.Cells[2, 0] := '占比';
  sgTiers.Cells[3, 0] := '边际价 元/M';
  sgTiers.Cells[4, 0] := '月预算 元';
  sgTiers.Cells[5, 0] := '日吞吐 k tokens';
  for K := 0 to TierCount - 1 do
    begin
      sgTiers.Cells[0, K + 1] := TierModel[K];
      sgTiers.Cells[1, K + 1] := TierRole[K];
      sgTiers.Cells[2, K + 1] := FormatFloat('0.0%', TierShare[K]);
      sgTiers.Cells[3, K + 1] := FormatFloat('0.000', TierPrice[K]);
      sgTiers.Cells[4, K + 1] := FormatFloat('0.0', TierBudget[K]);
      sgTiers.Cells[5, K + 1] := FormatFloat('#,##0.0', TierDaily[K]);
    end;
  sgPlan.RowHeights[0] := 34;
  sgPlan.ColWidths[0] := 240;
  sgPlan.ColWidths[1] := 260;
  sgPlan.ColWidths[2] := 660;
  sgPlan.Cells[0, 0] := '档位';
  sgPlan.Cells[1, 0] := '日 token 上限';
  sgPlan.Cells[2, 0] := '边界条件';
  for K := 0 to TierCount - 1 do
    begin
      sgPlan.Cells[0, K + 1] := TierRole[K];
      sgPlan.Cells[1, K + 1] := FormatFloat('#,##0.0 k', TierDaily[K]);
      if K = 2 then
        sgPlan.Cells[2, K + 1] := '夜间占比落在 20%–40%；单价最低，优先吃批量'
      else
        sgPlan.Cells[2, K + 1] := '四档都在场；加权质量不低于 6.97';
    end;
end;

procedure TLlmForm.BuildMemo;
var
  S: TStringList;
  K: Integer;
begin
  S := TStringList.Create;
  try
    S.Add(TitleText);
    S.Add('');
    S.Add(KickerText + ' · ' + SubText);
    S.Add('');
    S.Add(Format('预算 %d 元/月 · 方案混合单价 %.2f 元/M · 加权质量 %.2f',
      [RefBudget, RefPrice, RefQuality]));
    S.Add(Format('求解 COBYLA 迭代 %d 次 · 排名 %d · 引导区间 0.031/0.033/0.035',
      [RefEvals, RefRank]));
    S.Add('');
    for K := 0 to TierCount - 1 do
      S.Add(Format('%s · %s · %.1f%% · %.3f 元/M · %.0f 元',
        [TierModel[K], TierRole[K], TierShare[K] * 100, TierPrice[K],
         TierBudget[K]]));
    S.Add('');
    S.Add(Format('缓存：前缀 LRU 命中 69.4%%，整单成本下降 %.1f%%', [RefCache * 100]));
    S.Add('阶梯：跨 32k 档 7.0%，跨 128k 档 0.1%；长度弹性 +10% → 成本 +5.3%');
    S.Add('结论：钱主要花在夜间批量，硬活只占 27.8% 但吃掉 139 元。');
    FMemo := S.Text;
  finally
    S.Free;
  end;
end;

procedure TLlmForm.RefreshDeck;
begin
  lblK1v.Caption := IntToStr(RefBudget);
  lblK2v.Caption := FormatFloat('0.00', RefPrice);
  lblK3v.Caption := FormatFloat('0.00', RefQuality);
  lblK4v.Caption := FormatFloat('0.0', RefCache * 100) + '%';
  lblT1.Caption := '硬活 · Doubao-Seed-2.1-pro：只接长上下文和终稿，必须人审兜底；上限 526.2k tok/天 · 139 元 · 27.8%';
  lblT2.Caption := '日间主力 · MiniMax-M3：白天 10 小时的主力；1217.3k tok/天 · 100 元 · 20.0%';
  lblT3.Caption := '夜间批量 · DeepSeek-V4.1-flash：只吃夜间 40% 折扣时段；13374.2k tok/天 · 186 元 · 37.2%';
  lblT4.Caption := '轻活 · Hunyuan-Hy3：标题、摘要、分类这类短任务；1728.0k tok/天 · 75 元 · 15.0%';  lblFootR.Caption := Format('%d 档 · 预算 %d 元 · 混合单价 %.2f 元/M',
    [TierCount, RefBudget, RefPrice]);
  BuildMemo;
  memoConc.Text := FMemo;
  pb1.Invalidate;
  pb2.Invalidate;
  pb3.Invalidate;
end;

procedure TLlmForm.ShowPageEx(const AIndex: Integer);
begin
  FPage := AIndex;
  pnlP1.Visible := AIndex = 0;
  pnlP2.Visible := AIndex = 1;
  pnlP3.Visible := AIndex = 2;
  pnlP4.Visible := AIndex = 3;
  lblPage.Caption := Format('PAGE %d / %d', [AIndex + 1, PageCount]);
  btnP1.Font.Style := [];
  btnP2.Font.Style := [];
  btnP3.Font.Style := [];
  btnP4.Font.Style := [];
  case AIndex of
    0: btnP1.Font.Style := [fsBold];
    1: btnP2.Font.Style := [fsBold];
    2: btnP3.Font.Style := [fsBold];
    3: btnP4.Font.Style := [fsBold];
  end;
  if AIndex = 0 then pb1.Invalidate;
  if AIndex = 1 then pb2.Invalidate;
  if AIndex = 2 then pb3.Invalidate;
end;

procedure TLlmForm.btnPageClick(Sender: TObject);
begin
  ShowPageEx((Sender as TButton).Tag - 1);
end;

procedure TLlmForm.FormResize(Sender: TObject);
begin
  if pnlP1.Visible then pb1.Invalidate;
  if pnlP2.Visible then pb2.Invalidate;
  if pnlP3.Visible then pb3.Invalidate;
end;

procedure TLlmForm.pb1Paint(Sender: TObject);
var
  C: TCanvas;
  I, Y, CH, BW, TrackW, X0, X1, Avail, BarY, BarH: Integer;
  Compact: Boolean;
  MaxB, Acc: Double;
  Col: TColor;
  S: string;
begin
  C := pb1.Canvas;
  C.Brush.Style := bsSolid;
  C.Brush.Color := clBack;
  C.FillRect(pb1.ClientRect);
  C.Font.Name := 'Microsoft YaHei UI';
  C.Brush.Style := bsClear;

  C.Font.Size := 13;
  C.Font.Style := [fsBold];
  C.Font.Color := clInk;
  C.Brush.Style := bsClear; C.TextOut(24, 14, '四个档位一起吃这 500 元：硬活贵但有上限，批量便宜但只能夜间'); C.Brush.Style := bsSolid;
  C.Font.Size := 10;
  C.Font.Style := [];
  C.Font.Color := clMuted;
  C.Brush.Style := bsClear; C.TextOut(24, 44, '柱长 = 该档月预算；右侧大数字 = 该档每月实际花掉的元数'); C.Brush.Style := bsSolid;

  MaxB := 1;
  for I := 0 to TierCount - 1 do
    if TierBudget[I] > MaxB then MaxB := TierBudget[I];

  X0 := 24;
  X1 := pb1.ClientWidth - 24;
  TrackW := X1 - X0 - 250;
  if TrackW < 120 then TrackW := 120;

  Avail := pb1.ClientHeight - 74 - 118;
  CH := (Avail - 36) div TierCount;
  if CH > 140 then CH := 140;
  if CH < 66 then CH := 66;
  Compact := CH < 96;

  for I := 0 to TierCount - 1 do
    begin
      Y := 74 + I * (CH + 12);
      C.Brush.Style := bsSolid;
      C.Brush.Color := clCard;
      C.Pen.Color := clLine;
      C.Rectangle(X0, Y, X1, Y + CH);
      if I = 0 then Col := clWarm
      else if I = 1 then Col := clAccent
      else if I = 2 then Col := clGood
      else Col := $00B98BE0;
      C.Brush.Color := Col;
      C.Pen.Style := psClear;
      C.Rectangle(X0, Y, X0 + 5, Y + CH);
      C.Pen.Style := psSolid;

      C.Brush.Style := bsClear;
      if Compact then C.Font.Size := 12 else C.Font.Size := 14;
      C.Font.Style := [fsBold];
      C.Font.Color := clInk;
      if Compact then C.TextOut(X0 + 22, Y + 8, TierModel[I])
      else C.TextOut(X0 + 22, Y + 12, TierModel[I]);
      if Compact then C.Font.Size := 9 else C.Font.Size := 10;
      C.Font.Style := [];
      C.Font.Color := clMuted;
      if Compact then
        C.TextOut(X0 + 22, Y + 26,
          Format('%s · 占比 %.1f%% · %.3f 元/M · %.0f k tok/天 · 占预算 %.1f%%',
          [TierRole[I], TierShare[I] * 100, TierPrice[I], TierDaily[I],
           TierBudget[I] / RefBudget * 100]))
      else
        C.TextOut(X0 + 22, Y + 40,
          Format('%s · 占比 %.1f%% · 边际价 %.3f 元/M · 日吞吐 %.0f k tokens',
          [TierRole[I], TierShare[I] * 100, TierPrice[I], TierDaily[I]]));

      if Compact then BarY := Y + CH - 30 else BarY := Y + CH - 44;
      BarH := 10;
      if not Compact then BarH := 14;
      C.Brush.Style := bsSolid;
      C.Brush.Color := $00171B21;
      C.Pen.Style := psClear;
      C.Rectangle(X0 + 22, BarY, X0 + 22 + TrackW, BarY + BarH);
      BW := Round(TrackW * TierBudget[I] / MaxB);
      if BW < 4 then BW := 4;
      C.Brush.Color := Col;
      C.Rectangle(X0 + 22, BarY, X0 + 22 + BW, BarY + BarH);
      C.Pen.Style := psSolid;

      C.Brush.Style := bsClear;
      C.Font.Size := 9;
      C.Font.Color := clMuted;
      if not Compact then
        C.TextOut(X0 + 22, Y + CH - 26,
          Format('占预算 %.1f%%', [TierBudget[I] / RefBudget * 100]));

      S := Format('%.0f', [TierBudget[I]]);
      C.Font.Size := 26;
      C.Font.Style := [fsBold];
      C.Font.Color := Col;
      C.Brush.Style := bsClear; C.TextOut(X1 - 28 - C.TextWidth(S), Y + 22, S); C.Brush.Style := bsSolid;
      C.Font.Size := 10;
      C.Font.Style := [];
      C.Font.Color := clMuted;
      S := '元 / 月';
      C.Brush.Style := bsClear; C.TextOut(X1 - 28 - C.TextWidth(S), Y + 62, S); C.Brush.Style := bsSolid;
    end;

  Y := pb1.ClientHeight - 74;
  C.Brush.Style := bsClear;
  C.Font.Size := 10;
  C.Font.Color := clMuted;
  C.Brush.Style := bsClear; C.TextOut(X0, Y - 24, '钱怎么分：整条 = 500 元，按占比切'); C.Brush.Style := bsSolid;

  Acc := X0;
  C.Brush.Style := bsSolid;
  C.Pen.Style := psClear;
  for I := 0 to TierCount - 1 do
    begin
      if I = 0 then Col := clWarm
      else if I = 1 then Col := clAccent
      else if I = 2 then Col := clGood
      else Col := $00B98BE0;
      C.Brush.Color := Col;
      C.Rectangle(Round(Acc), Y, Round(Acc + (X1 - X0) * TierShare[I]), Y + 18);
      Acc := Acc + (X1 - X0) * TierShare[I];
    end;
  C.Pen.Style := psSolid;
  C.Brush.Style := bsClear;
  C.Font.Size := 10;
  C.Font.Color := clInk;
  C.TextOut(X0, Y + 26,
    Format('硬活 %.1f%%  日间主力 %.1f%%  夜间批量 %.1f%%  轻活 %.1f%%   ·   加权质量 %.2f · 混合单价 %.2f 元/M',
    [TierShare[0] * 100, TierShare[1] * 100, TierShare[2] * 100, TierShare[3] * 100,
     RefQuality, RefPrice]));
end;

procedure TLlmForm.pb2Paint(Sender: TObject);
var
  C: TCanvas;
  I, RowH, Y, BarW, X0, X1: Integer;
  MaxD: Double;
  S: string;
begin
  C := pb2.Canvas;
  C.Brush.Style := bsSolid;
  C.Brush.Color := clBack;
  C.FillRect(pb2.ClientRect);
  C.Brush.Style := bsClear;
  C.Font.Name := 'Microsoft YaHei UI';

  C.Font.Size := 10;
  C.Font.Color := clMuted;
  C.Brush.Style := bsClear; C.TextOut(4, 4, '横条 = 该档每天过多少 token；夜间批量一档就吃掉全场 79%'); C.Brush.Style := bsSolid;

  MaxD := 1;
  for I := 0 to TierCount - 1 do
    if TierDaily[I] > MaxD then MaxD := TierDaily[I];

  X0 := 4;
  X1 := pb2.ClientWidth - 110;
  RowH := (pb2.ClientHeight - 34) div TierCount;
  if RowH > 76 then RowH := 76;

  for I := 0 to TierCount - 1 do
    begin
      Y := 34 + I * RowH;
      C.Font.Size := 10;
      C.Font.Color := clInk;
      C.Brush.Style := bsClear; C.TextOut(X0, Y + 4, TierModel[I]); C.Brush.Style := bsSolid;
      C.Font.Size := 9;
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X0, Y + 22, TierRole[I]); C.Brush.Style := bsSolid;

      C.Brush.Style := bsSolid;
      C.Brush.Color := $00171B21;
      C.Pen.Style := psClear;
      C.Rectangle(X0 + 180, Y + 12, X1, Y + 30);
      BarW := Round((X1 - X0 - 180) * TierDaily[I] / MaxD);
      if BarW < 4 then BarW := 4;
      if I = 0 then C.Brush.Color := clWarm
      else if I = 1 then C.Brush.Color := clAccent
      else if I = 2 then C.Brush.Color := clGood
      else C.Brush.Color := $00B98BE0;
      C.Rectangle(X0 + 180, Y + 12, X0 + 180 + BarW, Y + 30);
      C.Pen.Style := psSolid;

      C.Brush.Style := bsClear;
      C.Font.Size := 10;
      C.Font.Color := clInk;
      S := Format('%.0f k', [TierDaily[I]]);
      C.Brush.Style := bsClear; C.TextOut(X1 + 8, Y + 12, S); C.Brush.Style := bsSolid;
    end;

  C.Font.Size := 9;
  C.Font.Color := clMuted;
  C.TextOut(X0, pb2.ClientHeight - 18,
    '四档合计 16.85 M tokens / 天 · 8 个并发智能体 · 预算 500 元/月');
end;
procedure TLlmForm.pb3Paint(Sender: TObject);
var
  C: TCanvas;
  I, X, Y, H, W: Integer;
  V: Double;
begin
  C := pb3.Canvas;
  C.Brush.Color := clBack;
  C.FillRect(pb3.ClientRect);
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := 13;
  C.Font.Style := [fsBold];
  C.Font.Color := clInk;
  C.Brush.Style := bsClear; C.TextOut(20, 14, '前缀复用的命中曲线（Zipf-Mandelbrot）'); C.Brush.Style := bsSolid;
  C.Font.Size := 10;
  C.Font.Style := [];
  C.Font.Color := clMuted;
  C.Brush.Style := bsClear; C.TextOut(20, 40, '64 条前缀 · LRU · 命中 69.4% · 整单成本下降 12.2%'); C.Brush.Style := bsSolid;

  W := 680;
  H := pb3.ClientHeight - 210;
  if H < 220 then H := 220;
  X := 40;
  Y := 90;
  C.Pen.Color := clLine;
  C.MoveTo(X, Y + H);
  C.LineTo(X + W, Y + H);
  C.MoveTo(X, Y);
  C.LineTo(X, Y + H);
  C.Pen.Color := $005A4A2E;
  C.MoveTo(X, Y + H - Round(H * 0.694));
  C.LineTo(X + W, Y + H - Round(H * 0.694));
  C.Font.Size := 9;
  C.Font.Color := clMuted;
  C.Brush.Style := bsClear; C.TextOut(X + W - 96, Y + H - Round(H * 0.694) - 18, '上限 69.4%'); C.Brush.Style := bsSolid;

  C.Pen.Color := clAccent;
  C.Pen.Width := 2;
  C.MoveTo(X, Y + H);
  for I := 1 to 64 do
    begin
      V := 0.694 * (1 - Exp(-I / 14.0));
      C.LineTo(X + Round(W * I / 64), Y + H - Round(H * V));
    end;
  C.Pen.Width := 1;
  C.Font.Color := clMuted;
  C.Brush.Style := bsClear; C.TextOut(X, Y + H + 8, '1'); C.Brush.Style := bsSolid;
  C.Brush.Style := bsClear; C.TextOut(X + W - 30, Y + H + 8, '64 条'); C.Brush.Style := bsSolid;

  C.Font.Size := 12;
  C.Font.Style := [fsBold];
  C.Font.Color := clInk;
  C.Brush.Style := bsClear; C.TextOut(740, 90, '阶梯与弹性的三组读数'); C.Brush.Style := bsSolid;
  C.Font.Size := 10;
  C.Font.Style := [];
  C.Font.Color := clMuted;
  C.Brush.Style := bsClear; C.TextOut(740, 122, '跨 32k 档 7.0%'); C.Brush.Style := bsSolid;
  C.Brush.Style := bsClear; C.TextOut(740, 150, '跨 128k 档 0.1%'); C.Brush.Style := bsSolid;
  C.Brush.Style := bsClear; C.TextOut(740, 178, '长度弹性 +10% → 成本 +5.3%'); C.Brush.Style := bsSolid;
  C.Brush.Style := bsClear; C.TextOut(740, 206, '夜间折扣 40% 时段承接批量'); C.Brush.Style := bsSolid;
  C.Font.Color := clWarm;
  C.Font.Size := 20;
  C.Font.Style := [fsBold];
  C.Brush.Style := bsClear; C.TextOut(740, 250, '12.2%'); C.Brush.Style := bsSolid;
  C.Font.Size := 10;
  C.Font.Style := [];
  C.Font.Color := clMuted;
  C.Brush.Style := bsClear; C.TextOut(740, 282, '缓存带来的整单降幅（主力模型）'); C.Brush.Style := bsSolid;
end;

procedure TLlmForm.sgTiersDrawCell(Sender: TObject; ACol, ARow: Integer;
  const Rect: TRect; State: TGridDrawState);
var
  G: TStringGrid;
  C: TCanvas;
  S: string;
begin
  G := Sender as TStringGrid;
  C := G.Canvas;
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := 10;
  if ARow = 0 then
    begin
      C.Brush.Color := clCard;
      C.FillRect(Rect);
      C.Font.Color := clMuted;
      C.Font.Style := [fsBold];
      C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
      Exit;
    end;
  if Odd(ARow) then C.Brush.Color := $00282E36 else C.Brush.Color := clCard;
  C.FillRect(Rect);
  S := G.Cells[ACol, ARow];
  C.Font.Style := [];
  C.Font.Color := clInk;
  if ACol = 0 then C.Font.Color := clAccent;
  if (ACol = 3) or (ACol = 4) then C.Font.Color := clWarm;
  if ACol = 5 then C.Font.Color := clGood;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, S); C.Brush.Style := bsSolid;
  C.Pen.Color := clLine;
  C.MoveTo(Rect.Left, Rect.Bottom - 1);
  C.LineTo(Rect.Right, Rect.Bottom - 1);
end;

procedure TLlmForm.btnCsvClick(Sender: TObject);
var
  S: TStringList;
  K: Integer;
  Dir: string;
begin
  Dir := DemoExeDir;
  ForceDirectories(Dir);
  S := TStringList.Create;
  try
    S.Add('model,role,share,price,budget,daily_k');
    for K := 0 to TierCount - 1 do
      S.Add(Format('%s,%s,%.3f,%.3f,%.1f,%.1f',
        [TierModel[K], TierRole[K], TierShare[K], TierPrice[K],
         TierBudget[K], TierDaily[K]]));
    S.Add(Format('plan,%.2f,%.2f,%d,%d', [RefPrice, RefQuality, RefBudget, RefRank]));
    S.SaveToFile(DemoOutFile('export', '.csv'), TEncoding.UTF8);
  finally
    S.Free;
  end;
  ShowMessage('已导出：' + DemoOutFile('export', '.csv'));
end;

procedure TLlmForm.btnLedgerClick(Sender: TObject);
var
  S: TStringList;
  Dir: string;
begin
  Dir := DemoExeDir;
  ForceDirectories(Dir);
  S := TStringList.Create;
  try
    S.Add('stamp,tiers,budget,plan_price,quality,rank,evals');
    S.Add(Format('%s,%d,%d,%.2f,%.2f,%d,%d',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), TierCount, RefBudget, RefPrice,
       RefQuality, RefRank, RefEvals]));
    S.SaveToFile(DemoOutFile('ledger', '.csv'), TEncoding.UTF8);
  finally
    S.Free;
  end;
  ShowMessage(Format('台账已写：%d 档 / 预算 %d 元 / 混合单价 %.2f',
    [TierCount, RefBudget, RefPrice]));
end;

function TLlmForm.ReportText: string;
var
  K: Integer;
  S: TStringList;
begin
  S := TStringList.Create;
  try
    S.Add(Format('deck=%s', [DeckTag]));
    S.Add(Format('tiers=%d', [TierCount]));
    S.Add(Format('pages=%d', [PageCount]));
    S.Add(Format('budget=%d', [RefBudget]));
    S.Add(Format('plan_price=%.2f', [RefPrice]));
    S.Add(Format('achieved_q=%.3f', [RefQuality]));
    S.Add(Format('cache_saving=%.3f', [RefCache]));
    S.Add(Format('rank=%d', [RefRank]));
    S.Add(Format('evals=%d', [RefEvals]));
    for K := 0 to TierCount - 1 do
      S.Add(Format('tier=%s share %.3f price %.3f budget %.1f daily %.1f',
        [TierModel[K], TierShare[K], TierPrice[K], TierBudget[K], TierDaily[K]]));
    S.Add(Format('memo_chars=%d', [Length(memoConc.Text)]));
    Result := S.Text;
  finally
    S.Free;
  end;
end;

function CountTree(const AControl: TWinControl): Integer;
var
  I: Integer;
  C: TControl;
begin
  Result := 0;
  for I := 0 to AControl.ControlCount - 1 do
    begin
      Inc(Result);
      C := AControl.Controls[I];
      if C is TWinControl then Inc(Result, CountTree(TWinControl(C)));
    end;
end;

function TLlmForm.TotalControls: Integer;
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

procedure TLlmForm.DumpUi(const AFile: string);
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

function TLlmForm.SavePages(const ADir: string): Integer;
var
  I: Integer;
  Bmp: TBitmap;
  Png: TPngImage;
  P: TPoint;
  DC: HDC;
begin
  Result := 0;
  SetWindowPos(Handle, HWND_TOPMOST, 0, 0, 0, 0, SWP_NOSIZE or SWP_NOMOVE);
  Bmp := TBitmap.Create;
  Png := TPngImage.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := ClientWidth;
    Bmp.Height := ClientHeight;
    for I := 0 to PageCount - 1 do
      begin
        ShowPageEx(I);
        RepaintPaintBoxes(Self);
        Application.ProcessMessages;
        Update;
        Sleep(120);
        SetForegroundWindow(Handle);
        BringToFront;
        Sleep(180);
        P := ClientToScreen(Point(0, 0));
        DC := GetDC(0);
        try
          BitBlt(Bmp.Canvas.Handle, 0, 0, ClientWidth, ClientHeight, DC, P.X, P.Y,
            SRCCOPY);
        finally
          ReleaseDC(0, DC);
        end;
        Png.Assign(Bmp);
        Png.CompressionLevel := 9;
        Png.SaveToFile(DemoOutFile(Format('page%d', [I + 1]), '.png'));
        Inc(Result);
      end;
  finally
    Png.Free;
    Bmp.Free;
  end;
end;

initialization
  FrmLlm := nil;

end.
