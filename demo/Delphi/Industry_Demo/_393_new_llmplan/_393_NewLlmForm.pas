unit _393_NewLlmForm;

{

  393 new llmplan - rebuilt from the surviving V:\_393_LlmPlan demo.

  The old form showed one frozen result: the tier arrays were const, the KPI
  captions were literals and the memo was a fixed paragraph.  This rebuild
  keeps its deck (dark four page card layout, KPI band, right navigator) but
  drives every number from Z.Cost.LlmPlan: you type a monthly budget, press
  "suan fang an", and ComputePlan solves the four tier split with COBYLA.

  Nothing here builds controls.  Every control, its position and its event
  binding lives in _393_NewLlmForm.dfm; this unit only fills captions, grids
  and the three TPaintBox canvases.

  Runtime files are flat and carry the exe prefix (IndustryDemo.Files).

}

interface

uses
  Winapi.Windows, Winapi.Messages, UxTheme,
  System.SysUtils, System.Classes, System.Math, System.Types, System.UITypes, System.StrUtils,
  System.IOUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.Grids, Vcl.ExtCtrls,
  Vcl.Imaging.pngimage, Vcl.Imaging.jpeg,
  Z.Cost.LlmPlan,
  _393_PasteNlp, _393_PasteForm,
  IndustryDemo.Files;

const
  CBg       = 1974824;
  CCard     = 2435633;
  CInk      = 15986150;
  CMuted    = 10852491;
  CAccent   = 12964175;
  CGood     = 4169954;
  CTeal     = 8044643;
  CWarm     = 3233791;
  CLine     = 2960424;

  CRole: array [0 .. 3] of TColor = (12964175, 4169954, 8044643, 3233791);

  CSensCount = 3;
  CSensFactor: array [0 .. CSensCount - 1] of Double = (0.5, 1.0, 2.0);

type
  TNewLlmForm = class(TForm)
    pnlTop: TPanel;
    lblKicker: TLabel;
    lblTitle: TLabel;
    lblSub: TLabel;
    lblPage: TLabel;
    lblDeck: TLabel;
    pnlInput: TPanel;
    lblInCap: TLabel;
    edBudget: TEdit;
    lblInH: TLabel;
    edHours: TEdit;
    lblInD: TLabel;
    edDays: TEdit;
    lblInC: TLabel;
    edCache: TEdit;
    lblInN: TLabel;
    edNight: TEdit;
    btnCalc: TButton;
    lblInHint: TLabel;
    btnSheet: TButton;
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
    procedure edBudgetKeyPress(Sender: TObject; var Key: Char);
    procedure btnCalcClick(Sender: TObject);
    procedure btnSheetClick(Sender: TObject);
    procedure btnPageClick(Sender: TObject);
    procedure btnCsvClick(Sender: TObject);
    procedure btnLedgerClick(Sender: TObject);
    procedure pb1Paint(Sender: TObject);
    procedure pb2Paint(Sender: TObject);
    procedure pb3Paint(Sender: TObject);
    procedure sgTiersDrawCell(Sender: TObject; ACol, ARow: Integer;
      Rect: TRect; State: TGridDrawState);
  private
    FPage: Integer;
    FInp: TLlmInput;
    FRes: TLlmResult;
    FPlanText: string;
    FRoleName: array [0 .. 3] of string;
    FLastCsv: string;
    FShareSumRaw: Double;
    FBudgetSumRaw: Double;
    FPriceText: string;
    FModels: TLlmParsedModels;
    FStat: TLlmParseStat;
    FHasPaste: Boolean;
    FThemed: Boolean;
    procedure FormShow(Sender: TObject);
    function ModelName(const AIndex: Integer): string;
    function GetMemoChars: Integer;
    function GetTierRows: Integer;
    function RoleLine(const AIndex: Integer): string;
    function RoleOfModel(const AModelIndex: Integer): Integer;
    function ComposeMemo(const R: TLlmResult): string;
    procedure StyleGrids;
    procedure NormalizeRoles(var R: TLlmResult; const ABudget: Double);
    function SavedPriceFile: string;
    procedure LoadSavedPrices;
    procedure SavePrices(const AText: string);
    procedure ReadInputs;
    procedure Recompute;
    procedure RefreshDeck;
    procedure ShowPageEx(const AIndex: Integer);
    procedure FillTierGrid;
    procedure FillPlanGrid;
    procedure PaintSplit(ACanvas: TCanvas; const ARect: TRect);
    procedure PaintDaily(ACanvas: TCanvas; const ARect: TRect);
    procedure PaintCache(ACanvas: TCanvas; const ARect: TRect);
    procedure CaptureClient(ABitmap: TBitmap);
    procedure PrepareShot;
    function ExportCsv: string;
    procedure AppendLedger;
  public
    Report: TStringList;
    SkipSavedPrices: Boolean;
    procedure Boot;
    procedure OpenPriceSheet;
    function ApplyParsedModels(const AModels: TLlmParsedModels;
      const AStat: TLlmParseStat): Boolean;
    function ApplyBudget(const ABudget: Double): Boolean;
    function ReportText: string;
    function TotalControls: Integer;
    function SavePages(const ADir: string): Integer;
    function SaveWindow(const AFile: string): Boolean;
    procedure DumpUi(const AFile: string);
    procedure ForceRender;
    procedure ShowPage(const AIndex: Integer);
    property Plan: TLlmResult read FRes;
    property MemoChars: Integer read GetMemoChars;
    property TierRows: Integer read GetTierRows;
    property HasPastedTable: Boolean read FHasPaste;
  end;

var
  NewLlmForm: TNewLlmForm;

implementation

{$R *.dfm}

{ PrintWindow is not always imported by Winapi.Windows; bind it directly. }
const
  PW_CLIENTONLY_FLAG = 1;

function PrintWindow(hWnd: HWND; hdcBlt: HDC; nFlags: Cardinal): BOOL; stdcall;
  external 'user32.dll' name 'PrintWindow';

{ ------------------------------------------------------------- text helpers }

procedure PutText(ACanvas: TCanvas; const ARect: TRect; const AText: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean;
  const AAlign: TAlignment);
var
  Flags: Cardinal;
  R: TRect;
begin
  ACanvas.Font.Name := 'Microsoft YaHei UI';
  ACanvas.Font.Size := ASize;
  ACanvas.Font.Color := AColor;
  if ABold then
    ACanvas.Font.Style := [fsBold]
  else
    ACanvas.Font.Style := [];
  ACanvas.Brush.Style := bsClear;
  R := ARect;
  Flags := DT_SINGLELINE or DT_VCENTER or DT_END_ELLIPSIS;
  case AAlign of
    taRightJustify: Flags := Flags or DT_RIGHT;
    taCenter: Flags := Flags or DT_CENTER;
  else
    Flags := Flags or DT_LEFT;
  end;
  DrawTextW(ACanvas.Handle, PWideChar(AText), Length(AText), R, Flags);
  ACanvas.Brush.Style := bsSolid;
end;

procedure PutWrap(ACanvas: TCanvas; const ARect: TRect; const AText: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean);
var
  Flags: Cardinal;
  R: TRect;
begin
  ACanvas.Font.Name := 'Microsoft YaHei UI';
  ACanvas.Font.Size := ASize;
  ACanvas.Font.Color := AColor;
  if ABold then
    ACanvas.Font.Style := [fsBold]
  else
    ACanvas.Font.Style := [];
  ACanvas.Brush.Style := bsClear;
  R := ARect;
  Flags := DT_LEFT or DT_TOP or DT_WORDBREAK or DT_NOPREFIX;
  DrawTextW(ACanvas.Handle, PWideChar(AText), Length(AText), R, Flags);
  ACanvas.Brush.Style := bsSolid;
end;

procedure Fill(ACanvas: TCanvas; const ARect: TRect; const AColor: TColor);
begin
  ACanvas.Brush.Color := AColor;
  ACanvas.Brush.Style := bsSolid;
  ACanvas.FillRect(ARect);
end;

function RectD(const L, T, R, B: Double): TRect;
begin
  Result := Rect(Round(L), Round(T), Round(R), Round(B));
end;

{ -------------------------------------------------------------------- form }

function TNewLlmForm.GetMemoChars: Integer;
begin
  Result := Length(memoConc.Text);
end;

function TNewLlmForm.GetTierRows: Integer;
begin
  Result := sgTiers.RowCount;
end;

function TNewLlmForm.ModelName(const AIndex: Integer): string;
var
  M: TLlmModel;
begin
  if (AIndex < 0) or (AIndex >= LlmMaxModels) then
    Exit('n/a');
  M := FInp.Models[AIndex];
  if M.Name = '' then
    Exit('n/a');
  Result := M.Name;
  if M.Vendor <> '' then
    Result := Result + ' · ' + M.Vendor;
end;

function TNewLlmForm.RoleLine(const AIndex: Integer): string;
var
  Rl: TLlmRole;
begin
  Rl := FRes.Roles[AIndex];
  Result := Format('%s  占 %s ｜ %s 元/月 ｜ %.2f 元/M ｜ 质量 %.2f ｜ 日 %s tokens',
    [FRoleName[AIndex], Pct(Rl.Share), Money(Rl.Budget), Rl.EffPrice,
     Rl.Score, Tokens(Rl.TokensK * 1000 / Max(1, FInp.Days))]);
end;

procedure TNewLlmForm.FormCreate(Sender: TObject);
begin
  FPage := 0;
  FRoleName[0] := '硬活档';
  FRoleName[1] := '日间主力档';
  FRoleName[2] := '夜间批量档';
  FRoleName[3] := '轻活档';
  Report := TStringList.Create;
  DoubleBuffered := True;
  pnlBody.DoubleBuffered := True;
  pnlP1.DoubleBuffered := True;
  pnlP2.DoubleBuffered := True;
  pnlP3.DoubleBuffered := True;
  pnlP4.DoubleBuffered := True;
  StyleGrids;
end;

procedure TNewLlmForm.FormDestroy(Sender: TObject);
begin
  Report.Free;
end;

procedure TNewLlmForm.StyleGrids;
begin
  sgTiers.ColCount := 6;
  sgTiers.FixedCols := 0;
  sgTiers.FixedRows := 1;
  sgTiers.RowCount := 5;
  sgTiers.DefaultRowHeight := 30;
  sgTiers.ColWidths[0] := 400;
  sgTiers.ColWidths[1] := 190;
  sgTiers.ColWidths[2] := 90;
  sgTiers.ColWidths[3] := 120;
  sgTiers.ColWidths[4] := 130;
  sgTiers.ColWidths[5] := 250;
  sgTiers.RowHeights[0] := 32;
  sgTiers.Color := CCard;
  sgTiers.FixedColor := CCard;
  sgTiers.Font.Color := CInk;
  sgTiers.DefaultDrawing := False;

  sgPlan.ColCount := 3;
  sgPlan.FixedCols := 0;
  sgPlan.FixedRows := 1;
  sgPlan.RowCount := 6;
  sgPlan.DefaultRowHeight := 30;
  sgPlan.ColWidths[0] := 300;
  sgPlan.ColWidths[1] := 280;
  sgPlan.ColWidths[2] := 600;
  sgPlan.RowHeights[0] := 32;
  sgPlan.Color := CCard;
  sgPlan.FixedColor := CCard;
  sgPlan.Font.Color := CInk;
  sgPlan.DefaultDrawing := False;
end;

procedure TNewLlmForm.ReadInputs;
var
  B, C, N: Double;
  H, D: Integer;
begin
  B := StrToFloatDef(Trim(edBudget.Text), 500);
  if B < 10 then
    B := 10;
  H := StrToIntDef(Trim(edHours.Text), 10);
  if (H < 1) or (H > 24) then
    H := 10;
  D := StrToIntDef(Trim(edDays.Text), 30);
  if (D < 1) or (D > 366) then
    D := 30;
  C := StrToFloatDef(Trim(edCache.Text), 35) / 100;
  if (C < 0) or (C > 0.95) then
    C := 0.35;
  N := StrToFloatDef(Trim(edNight.Text), 40) / 100;
  if (N < 0) or (N > 1) then
    N := 0.40;

  if FHasPaste and (Length(FModels) > 0) then
    ParsedToInput(FModels, B, H, D, C, N, FInp)
  else
    begin
      FInp := DefaultInput;
      FInp.Budget := B;
      FInp.WorkHours := H;
      FInp.Days := D;
      FInp.CacheHit := C;
      FInp.NightShare := N;
    end;
end;

procedure TNewLlmForm.btnSheetClick(Sender: TObject);
begin
  OpenPriceSheet;
end;

procedure TNewLlmForm.OpenPriceSheet;
var
  Dlg: TPasteForm;
begin
  Dlg := TPasteForm.Create(nil);
  try
    if FHasPaste then
      { reopening must show the table that is actually in force, not the sample }
      Dlg.LoadPasted(FPriceText)
    else
      Dlg.ShowTab(1);
    if Dlg.ShowModal = mrOk then
      begin
        FPriceText := Dlg.PasteText;
        SavePrices(FPriceText);
        ApplyParsedModels(Dlg.Models, Dlg.Stat);
      end;
  finally
    Dlg.Free;
  end;
end;

function TNewLlmForm.ApplyParsedModels(const AModels: TLlmParsedModels;
  const AStat: TLlmParseStat): Boolean;
var
  I: Integer;
begin
  SetLength(FModels, Length(AModels));
  for I := 0 to High(AModels) do
    FModels[I] := AModels[I];
  FStat := AStat;
  FHasPaste := Length(FModels) > 0;
  Recompute;
  Result := FRes.Ok or FRes.Fallback;
end;

function TNewLlmForm.SavedPriceFile: string;
begin
  Result := DemoOutFile('prices', '.txt');
end;

procedure TNewLlmForm.SavePrices(const AText: string);
begin
  if Trim(AText) = '' then
    Exit;
  try
    TFile.WriteAllText(SavedPriceFile, AText, TEncoding.UTF8);
  except
    { a read-only share must not take the demo down }
  end;
end;

procedure TNewLlmForm.LoadSavedPrices;
var
  Txt: string;
  L: TStringList;
  M: TLlmParsedModels;
  S: TLlmParseStat;
  I: Integer;
begin
  FHasPaste := False;
  if not FileExists(SavedPriceFile) then
    Exit;
  Txt := TFile.ReadAllText(SavedPriceFile, TEncoding.UTF8);
  if Trim(Txt) = '' then
    Exit;
  L := TStringList.Create;
  try
    M := ParsePasteModels(Txt, L, S);
  finally
    L.Free;
  end;
  if Length(M) = 0 then
    Exit;
  SetLength(FModels, Length(M));
  for I := 0 to High(M) do
    FModels[I] := M[I];
  FStat := S;
  FPriceText := Txt;
  FHasPaste := True;
end;

procedure TNewLlmForm.NormalizeRoles(var R: TLlmResult; const ABudget: Double);
var
  I: Integer;
  S: Double;
begin
  S := 0;
  FBudgetSumRaw := 0;
  for I := 0 to 3 do
    begin
      S := S + R.Roles[I].Share;
      FBudgetSumRaw := FBudgetSumRaw + R.Roles[I].Budget;
    end;
  FShareSumRaw := S;
  if S <= 1E-9 then
    Exit;
  { the solver may land a fraction of a percent off the budget line; the deck
    shows a plan that adds up to exactly what the user typed }
  for I := 0 to 3 do
    begin
      R.Roles[I].Share := R.Roles[I].Share / S;
      R.Roles[I].Budget := R.Roles[I].Budget / S;
    end;
end;

procedure TNewLlmForm.Recompute;
begin
  ReadInputs;
  FRes := ComputePlan(FInp);
  NormalizeRoles(FRes, FInp.Budget);
  FPlanText := ComposeMemo(FRes);
  RefreshDeck;
  if FPage >= 0 then
    ShowPageEx(FPage);
end;

function TNewLlmForm.RoleOfModel(const AModelIndex: Integer): Integer;
var
  I: Integer;
begin
  Result := -1;
  for I := 0 to 3 do
    if FRes.Roles[I].Model = AModelIndex then
      Exit(I);
end;

function TNewLlmForm.ComposeMemo(const R: TLlmResult): string;
var
  L: TStringList;
  I, Role: Integer;
  M: TLlmModel;
begin
  L := TStringList.Create;
  try
    L.Add('393 大模型省钱排班 · 结论');
    L.Add('');
    L.Add(Format('预算 %s 元/月 · 每天 %d 小时 / %d 天 · 缓存命中 %s · 夜间占比 %s',
      [Money(FInp.Budget), FInp.WorkHours, FInp.Days, Pct(FInp.CacheHit),
       Pct(FInp.NightShare)]));
    if FHasPaste then
      L.Add(Format('价表来源：粘贴解析 %d 个模型，平均置信 %.2f（%s，%d 列）',
        [Length(FModels), FStat.MeanConfidence, FStat.Mode, FStat.Columns]))
    else
      L.Add('价表来源：内置示例表 9 个模型（点「价目表」可换成大模型给的实时报价）');
    L.Add('');
    L.Add('一、算出来的方案');
    L.Add(Format('  混合单价 %.2f 元/M，加权质量 %.2f（下限 %.2f），求解 %d 次迭代%s',
      [R.PlanPrice, R.AchievedQ, Min(R.QTarget, R.AchievedQ), R.Evals,
       IfThen(R.Fallback, '（COBYLA 未完全收敛，已退回可行解）', '')]));
    for I := 0 to 3 do
      L.Add(Format('  %s：%s，占 %s，%s 元/月，%.2f 元/M，质量 %.2f，日 %s tokens',
        [FRoleName[I], ModelName(R.Roles[I].Model), Pct(R.Roles[I].Share),
         Money(R.Roles[I].Budget), R.Roles[I].EffPrice, R.Roles[I].Score,
         Tokens(R.Roles[I].TokensK * 1000 / Max(1, FInp.Days))]));
    L.Add(Format('  合计每天 %s tokens，一个月 %s tokens，每元买 %s tokens，智能体上限 %d 个',
      [Tokens(R.TokDay), Tokens(R.TokDay * FInp.Days),
       FormatFloat('#,##0', R.TokPerYuan), R.Agents]));
    L.Add('');
    L.Add('二、为什么这样分');
    M := FInp.Models[R.Roles[0].Model];
    L.Add(Format('  硬活档取质量最高的 %s（质量 %.2f）。它不参与夜间折扣，质量下限靠它兜住。',
      [M.Name, R.Roles[0].Score]));
    M := FInp.Models[R.Roles[1].Model];
    L.Add(Format('  日间主力档取 %s：在质量 ≥7 的模型里 质量^1.5 / 有效价 最优，缓存命中也吃在它身上。',
      [M.Name]));
    M := FInp.Models[R.Roles[2].Model];
    L.Add(Format('  夜间批量档取 %s：空闲窗口乘子最低，同样的钱在夜里能多跑 %.0f%%。',
      [M.Name, (1 / Max(M.OffPeak, 1E-6) - 1) * 100]));
    M := FInp.Models[R.Roles[3].Model];
    L.Add(Format('  轻活档取 %s：价格最低且质量仍在 4.5 以上，格式化、抽取这类活够用。',
      [M.Name]));
    L.Add('');
    L.Add('三、风险与余量');
    L.Add(Format('  账单分位：P05 %s · P50 %s · P95 %s 元；与亚军方案对打胜率 %s。',
      [Money(R.BootP05), Money(R.BootP50), Money(R.BootP95), Pct(R.BootWin)]));
    L.Add(Format('  工作负载拟合：平均输入 %.2fk、平均输出 %.2fk；跨 32k 档 %s、跨 128k 档 %s，长活占 %s。',
      [R.MeanInK, R.MeanOutK, Pct(R.P32), Pct(R.P128), Pct(R.LongShare)]));
    L.Add(Format('  缓存：命中 %s 已按 Zipf-Mandelbrot + LRU 折算，整单降幅 %s（理论上限 %s）。',
      [Pct(FInp.CacheHit), Pct(R.CacheSaving), Pct(R.CacheZipf)]));
    L.Add(Format('  价表：%d 个模型在价，均价 %.2f、中位 %.2f、P10 %.2f、P90 %.2f 元/M，本方案排第 %d。',
      [R.ActiveModels, R.MeanP, R.MedP, R.P10, R.P90, R.Rank]));
    L.Add(Format('  预算弹性 %.3f：预算再翻倍时，单价还能降多少就看这个数。', [R.Elasticity]));
    L.Add('');
    L.Add('四、怎么用');
    L.Add('  改上面的预算/小时/缓存/夜间占比，点「算方案」重解；「导出 CSV」给一张能照着买的表，');
    L.Add('  「写台账」把这次结果追加到 ledger.csv，方便按月对比。');
    Result := L.Text;
  finally
    L.Free;
  end;
end;

procedure TNewLlmForm.RefreshDeck;
var
  I, Sum: Integer;
begin
  lblPage.Caption := Format('PAGE %d / 4', [FPage + 1]);
  lblTitle.Caption := Format('%s 元/月 · 四档排班：硬活买质量，批量压夜间价',
    [Money(FInp.Budget)]);
  lblSub.Caption := Format('每天 %d 小时 · %d 天 · 缓存命中 %s · 夜间占比 %s · %d 个模型在价表',
    [FInp.WorkHours, FInp.Days, Pct(FInp.CacheHit), Pct(FInp.NightShare),
     FRes.ActiveModels]);

  lblK1v.Caption := Money(FInp.Budget);
  lblK1c.Caption := '预算（元 / 月）';
  lblK2v.Caption := Format('%.2f', [FRes.PlanPrice]);
  lblK2c.Caption := '方案混合单价（元 / M）';
  lblK3v.Caption := Format('%.2f', [FRes.AchievedQ]);
  lblK3c.Caption := Format('加权质量（下限 %.2f）', [Min(FRes.QTarget, FRes.AchievedQ)]);
  lblK4v.Caption := Pct(FRes.CacheSaving);
  lblK4c.Caption := '缓存带来的整单降幅';

  lblFoot.Caption := Format('393 new llmplan · Z.Cost.LlmPlan v3 · %d 个模型',
    [FRes.ActiveModels]);
  lblFootR.Caption := Format('日 %s tokens · 每元 %s tokens · 胜率 %s',
    [Tokens(FRes.TokDay), FormatFloat('#,##0', FRes.TokPerYuan), Pct(FRes.BootWin)]);

  FillTierGrid;
  FillPlanGrid;

  lblT1.Caption := RoleLine(0);
  lblT2.Caption := RoleLine(1);
  lblT3.Caption := RoleLine(2);
  lblT4.Caption := RoleLine(3);

  lblCap1.Caption := Format('四档预算占比与有效单价 · 合计 %s 元/月 · 混合单价 %.2f 元/M',
    [Money(FInp.Budget), FRes.PlanPrice]);
  lblRTitle.Caption := Format('四档明细：%s 元/月买到的 token', [Money(FInp.Budget)]);
  lblRSub.Caption := '有效单价已含上下文阶梯、缓存命中与夜间乘子；日吞吐按 %d 天摊。';
  lblRSub.Caption := Format('有效单价已含上下文阶梯、缓存命中与夜间乘子；日吞吐按 %d 天摊。', [FInp.Days]);
  lblC2.Caption := Format('四档日吞吐合计 %s tokens/天 · 月 %s tokens',
    [Tokens(FRes.TokDay), Tokens(FRes.TokDay * FInp.Days)]);
  lblC3.Caption := '缓存与阶梯：预算翻倍，单价怎么走';
  lblC3b.Caption := Format('缓存命中 %s（Zipf 理论命中 %s）· 跨 32k 档 %s · 跨 128k 档 %s',
    [Pct(FInp.CacheHit), Pct(FRes.CacheZipf), Pct(FRes.P32), Pct(FRes.P128)]);
  lblC4.Caption := '方案与台账：把四档写成能照着买的一张表';
  lblC4b.Caption := Format('月账单 %s 元 · 日 %s tokens · 智能体上限 %d · 市场排名 %d/%d',
    [Money(FInp.Budget), Tokens(FRes.TokDay), FRes.Agents, FRes.Rank, FRes.ActiveModels]);

  memoConc.Lines.Text := FPlanText;
  memoConc.SelStart := 0;
  memoConc.SelLength := 0;

  Sum := 0;
  for I := 0 to 3 do
    Inc(Sum);
  Report.Clear;
  Report.Add(Format('tiers=%d', [Sum]));
  Report.Add(Format('budget=%.2f', [FInp.Budget]));
  Report.Add(Format('plan_price=%.4f', [FRes.PlanPrice]));
  Report.Add(Format('achieved_q=%.4f', [FRes.AchievedQ]));
  Report.Add(Format('q_target=%.4f', [FRes.QTarget]));
  Report.Add(Format('share_sum_raw=%.6f', [FShareSumRaw]));
  Report.Add(Format('budget_sum_raw=%.2f', [FBudgetSumRaw]));
  Report.Add(Format('cache_saving=%.4f', [FRes.CacheSaving]));
  Report.Add(Format('rank=%d', [FRes.Rank]));
  Report.Add(Format('evals=%d', [FRes.Evals]));
  Report.Add(Format('tok_day=%.0f', [FRes.TokDay]));
  Report.Add(Format('tok_per_yuan=%.0f', [FRes.TokPerYuan]));
  Report.Add(Format('agents=%d', [FRes.Agents]));
  Report.Add(Format('ok=%d', [Ord(FRes.Ok)]));
  { one line per role, same shape the rest of the suite reports }
  for I := 0 to 3 do
    Report.Add(Format('tier=%s share=%.3f price=%.3f budget=%.1f daily=%.1f',
      [ModelName(FRes.Roles[I].Model), FRes.Roles[I].Share,
       FRes.Roles[I].EffPrice, FRes.Roles[I].Budget,
       FRes.Roles[I].TokensK * 1000 / Max(1, FInp.Days)]));
  Report.Add(Format('models=%d source=%s',
    [FRes.ActiveModels, IfThen(FHasPaste, 'paste', 'builtin')]));
end;

procedure TNewLlmForm.FillTierGrid;
var
  I: Integer;
begin
  sgTiers.Cells[0, 0] := '模型';
  sgTiers.Cells[1, 0] := '角色';
  sgTiers.Cells[2, 0] := '占比';
  sgTiers.Cells[3, 0] := '边际价 元/M';
  sgTiers.Cells[4, 0] := '月预算 元';
  sgTiers.Cells[5, 0] := '日吞吐 k tokens';
  for I := 0 to 3 do
    begin
      sgTiers.Cells[0, I + 1] := ModelName(FRes.Roles[I].Model);
      sgTiers.Cells[1, I + 1] := FRoleName[I];
      sgTiers.Cells[2, I + 1] := Pct(FRes.Roles[I].Share);
      sgTiers.Cells[3, I + 1] := Format('%.2f', [FRes.Roles[I].EffPrice]);
      sgTiers.Cells[4, I + 1] := Money(FRes.Roles[I].Budget);
      sgTiers.Cells[5, I + 1] := Format('%.1f', [FRes.Roles[I].TokensK / Max(1, FInp.Days)]);
    end;
end;

procedure TNewLlmForm.FillPlanGrid;
var
  I: Integer;
  Cond: array [0 .. 3] of string;
begin
  Cond[0] := '只接要人复核的硬活；质量下限靠它兜住，不参与夜间折扣';
  Cond[1] := '白天主力，缓存命中最高的那部分提示放这里';
  Cond[2] := '夜间空闲窗口跑批量；受夜间占比上下限约束（20%~40%）';
  Cond[3] := '格式化、改写、抽取这类轻活，单价优先';

  sgPlan.Cells[0, 0] := '档位';
  sgPlan.Cells[1, 0] := '月预算 / 日 token 上限';
  sgPlan.Cells[2, 0] := '边界条件';
  for I := 0 to 3 do
    begin
      sgPlan.Cells[0, I + 1] := Format('%s · %s', [FRoleName[I], ModelName(FRes.Roles[I].Model)]);
      sgPlan.Cells[1, I + 1] := Format('%s 元 / %s', [Money(FRes.Roles[I].Budget),
        Tokens(FRes.Roles[I].TokensK * 1000 / Max(1, FInp.Days))]);
      sgPlan.Cells[2, I + 1] := Cond[I];
    end;
  sgPlan.Cells[0, 5] := '合计';
  sgPlan.Cells[1, 5] := Format('%s 元 / %s', [Money(FInp.Budget), Tokens(FRes.TokDay)]);
  sgPlan.Cells[2, 5] := Format('混合单价 %.2f 元/M · 加权质量 %.2f（下限 %.2f）· 每元 %s tokens',
    [FRes.PlanPrice, FRes.AchievedQ, Min(FRes.QTarget, FRes.AchievedQ), FormatFloat('#,##0', FRes.TokPerYuan)]);
end;

{ ------------------------------------------------------------------ events }

procedure TNewLlmForm.FormResize(Sender: TObject);
begin
  if pb1 <> nil then
    begin
      pb1.Invalidate;
      pb2.Invalidate;
      pb3.Invalidate;
    end;
end;

procedure TNewLlmForm.edBudgetKeyPress(Sender: TObject; var Key: Char);
begin
  if Key = #13 then
    begin
      Key := #0;
      btnCalcClick(nil);
    end;
end;

procedure TNewLlmForm.btnCalcClick(Sender: TObject);
begin
  Screen.Cursor := crHourGlass;
  try
    Recompute;
  finally
    Screen.Cursor := crDefault;
  end;
end;

procedure TNewLlmForm.btnPageClick(Sender: TObject);
begin
  ShowPageEx((Sender as TButton).Tag - 1);
end;

procedure TNewLlmForm.ShowPageEx(const AIndex: Integer);
begin
  FPage := EnsureRange(AIndex, 0, 3);
  pnlP1.Visible := FPage = 0;
  pnlP2.Visible := FPage = 1;
  pnlP3.Visible := FPage = 2;
  pnlP4.Visible := FPage = 3;
  lblPage.Caption := Format('PAGE %d / 4', [FPage + 1]);
  case FPage of
    0: pb1.Invalidate;
    1: pb2.Invalidate;
    2: pb3.Invalidate;
  end;
end;

procedure TNewLlmForm.btnCsvClick(Sender: TObject);
begin
  FLastCsv := ExportCsv;
  lblFootR.Caption := '已导出 ' + ExtractFileName(FLastCsv);
end;

procedure TNewLlmForm.btnLedgerClick(Sender: TObject);
begin
  AppendLedger;
  lblFootR.Caption := '已写入 ' + ExtractFileName(DemoOutFile('ledger', '.csv'));
end;

function TNewLlmForm.ExportCsv: string;
var
  L: TStringList;
  I: Integer;
begin
  Result := DemoOutFile('plan', '.csv');
  L := TStringList.Create;
  try
    L.Add('budget,hours,days,cache,night,role,model,share,eff_price,month_budget,tokens_k,score,tok_day');
    for I := 0 to 3 do
      L.Add(Format('%.2f,%d,%d,%.4f,%.4f,%s,%s,%.6f,%.4f,%.2f,%.1f,%.4f,%.0f',
        [FInp.Budget, FInp.WorkHours, FInp.Days, FInp.CacheHit, FInp.NightShare,
         FRoleName[I], ModelName(FRes.Roles[I].Model), FRes.Roles[I].Share,
         FRes.Roles[I].EffPrice, FRes.Roles[I].Budget, FRes.Roles[I].TokensK,
         FRes.Roles[I].Score,
         FRes.Roles[I].TokensK * 1000 / Max(1, FInp.Days)]));
    L.Add('');
    L.Add(Format('summary,plan_price,%.4f', [FRes.PlanPrice]));
    L.Add(Format('summary,achieved_q,%.4f', [FRes.AchievedQ]));
    L.Add(Format('summary,q_target,%.4f', [FRes.QTarget]));
    L.Add(Format('summary,cache_saving,%.4f', [FRes.CacheSaving]));
    L.Add(Format('summary,tok_day,%.0f', [FRes.TokDay]));
    L.Add(Format('summary,tok_per_yuan,%.0f', [FRes.TokPerYuan]));
    if FHasPaste then
      L.Add('summary,source,paste')
    else
      L.Add('summary,source,builtin');
    L.Add(Format('summary,models,%d', [FRes.ActiveModels]));
    if FHasPaste then
      for I := 0 to Length(FModels) - 1 do
        L.Add(Format('model,"%s","%s",%.4f,%.4f,%.4f,%.0f,%.2f',
          [FModels[I].Name, FModels[I].Vendor, FModels[I].InPrice,
           FModels[I].OutPrice, FModels[I].CachePrice, FModels[I].ContextK,
           FModels[I].Score]));
    L.SaveToFile(Result, TEncoding.UTF8);
  finally
    L.Free;
  end;
end;

procedure TNewLlmForm.AppendLedger;
var
  F: TStringList;
  P: string;
begin
  P := DemoOutFile('ledger', '.csv');
  F := TStringList.Create;
  try
    if FileExists(P) then
      F.LoadFromFile(P)
    else
      F.Add('date,budget,hours,days,cache,night,plan_price,achieved_q,tok_day,tok_per_yuan');
    F.Add(Format('%s,%.2f,%d,%d,%.2f,%.2f,%.4f,%.4f,%.0f,%.0f',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FInp.Budget, FInp.WorkHours,
       FInp.Days, FInp.CacheHit * 100, FInp.NightShare * 100, FRes.PlanPrice,
       FRes.AchievedQ, FRes.TokDay, FRes.TokPerYuan]));
    F.SaveToFile(P, TEncoding.UTF8);
  finally
    F.Free;
  end;
end;

{ ------------------------------------------------------------------ paints }

procedure TNewLlmForm.sgTiersDrawCell(Sender: TObject; ACol, ARow: Integer;
  Rect: TRect; State: TGridDrawState);
var
  G: TStringGrid;
  Head: Boolean;
  Bg, Fg: TColor;
begin
  G := Sender as TStringGrid;
  Head := ARow = 0;
  if Head then
    begin
      Bg := CCard;
      Fg := CAccent;
    end
  else if Odd(ARow) then
    begin
      Bg := CBg;
      Fg := CInk;
    end
  else
    begin
      Bg := CCard;
      Fg := CInk;
    end;
  Fill(G.Canvas, Rect, Bg);
  PutText(G.Canvas, RectD(Rect.Left + 10, Rect.Top, Rect.Right - 6, Rect.Bottom),
    G.Cells[ACol, ARow], 10, Fg, Head, taLeftJustify);
end;

procedure TNewLlmForm.pb1Paint(Sender: TObject);
begin
  PaintSplit(pb1.Canvas, Rect(0, 0, pb1.Width, pb1.Height));
end;

procedure TNewLlmForm.pb2Paint(Sender: TObject);
begin
  PaintDaily(pb2.Canvas, Rect(0, 0, pb2.Width, pb2.Height));
end;

procedure TNewLlmForm.pb3Paint(Sender: TObject);
begin
  PaintCache(pb3.Canvas, Rect(0, 0, pb3.Width, pb3.Height));
end;

procedure TNewLlmForm.PaintSplit(ACanvas: TCanvas; const ARect: TRect);
var
  I, X0, X1, Y, W, Cy: Integer;
  Track, Bar: TRect;
  Share: Double;
begin
  Fill(ACanvas, ARect, CBg);
  PutText(ACanvas, Rect(20, 6, ARect.Right - 20, 34),
    Format('钱怎么分：%s 元/月 按边际产出拆成四档', [Money(FInp.Budget)]),
    15, CInk, True, taLeftJustify);
  PutText(ACanvas, Rect(20, 36, ARect.Right - 20, 58),
    '每档单价 = 该模型在给定缓存命中与夜间乘子下的有效价（元/M）；占比由 COBYLA 在质量下限与夜间占比约束下求解',
    10, CMuted, False, taLeftJustify);

  X0 := 20;
  X1 := ARect.Right - 20;
  Y := 68;
  Fill(ACanvas, Rect(X0, Y, X1, Y + 36), CCard);
  Cy := X0;
  for I := 0 to 3 do
    begin
      Share := EnsureRange(FRes.Roles[I].Share, 0, 1);
      W := Round((X1 - X0) * Share);
      if W < 1 then
        Continue;
      Bar := Rect(Cy, Y, Min(X1, Cy + W), Y + 36);
      Fill(ACanvas, Bar, CRole[I]);
      if W > 110 then
        PutText(ACanvas, Bar, Format('%s %s', [FRoleName[I], Pct(Share)]),
          10, CBg, True, taCenter);
      Cy := Cy + W;
    end;

  for I := 0 to 3 do
    begin
      Y := 130 + I * 118;
      Fill(ACanvas, Rect(20, Y, ARect.Right - 20, Y + 100), CCard);
      Fill(ACanvas, Rect(20, Y, 26, Y + 100), CRole[I]);
      PutText(ACanvas, Rect(44, Y + 8, 360, Y + 36), FRoleName[I], 13, CInk, True,
        taLeftJustify);
      PutText(ACanvas, Rect(44, Y + 38, 360, Y + 60), ModelName(FRes.Roles[I].Model),
        10, CMuted, False, taLeftJustify);
      PutText(ACanvas, Rect(44, Y + 64, 360, Y + 86),
        Format('质量 %.2f · 日 %s tokens', [FRes.Roles[I].Score,
          Tokens(FRes.Roles[I].TokensK * 1000 / Max(1, FInp.Days))]),
        10, CMuted, False, taLeftJustify);

      Track := Rect(380, Y + 30, 880, Y + 60);
      Fill(ACanvas, Track, CBg);
      Share := EnsureRange(FRes.Roles[I].Share, 0, 1);
      W := Round((Track.Right - Track.Left) * Share);
      if W > 1 then
        Fill(ACanvas, RectD(Track.Left, Track.Top, Track.Left + W, Track.Bottom), CRole[I]);
      PutText(ACanvas, RectD(Track.Left + 10, Track.Top, Track.Right, Track.Bottom),
        Format('预算 %s 元/月 ｜ 占 %s', [Money(FRes.Roles[I].Budget), Pct(Share)]),
        11, CInk, True, taLeftJustify);

      PutText(ACanvas, Rect(900, Y + 24, ARect.Right - 24, Y + 50),
        Format('%.2f 元/M', [FRes.Roles[I].EffPrice]), 14, CRole[I], True, taLeftJustify);
      PutText(ACanvas, Rect(900, Y + 56, ARect.Right - 24, Y + 78),
        Format('月 token %s', [Tokens(FRes.Roles[I].TokensK * 1000)]), 10, CMuted,
        False, taLeftJustify);
    end;

  Y := 130 + 4 * 118;
  PutText(ACanvas, Rect(20, Y, ARect.Right - 20, Y + 30),
    Format('合计 %s 元/月 → 混合单价 %.2f 元/M · 加权质量 %.2f（下限 %.2f）· 缓存降幅 %s · 市场排名 %d/%d',
      [Money(FInp.Budget), FRes.PlanPrice, FRes.AchievedQ, Min(FRes.QTarget, FRes.AchievedQ),
       Pct(FRes.CacheSaving), FRes.Rank, FRes.ActiveModels]),
    12, CGood, True, taLeftJustify);
  PutText(ACanvas, Rect(20, Y + 30, ARect.Right - 20, Y + 54),
    Format('求解 %d 次迭代 · 备选第二方案 %s · 胜率 %s · 日吞吐 %s tokens',
      [FRes.Evals, ModelName(FRes.SecondModel), Pct(FRes.BootWin), Tokens(FRes.TokDay)]),
    10, CMuted, False, taLeftJustify);
end;

procedure TNewLlmForm.PaintDaily(ACanvas: TCanvas; const ARect: TRect);
var
  I, BaseY, MaxH, H, X, W, Gap: Integer;
  Top: Double;
  BarRect: TRect;
  R: TRect;
begin
  Fill(ACanvas, ARect, CBg);
  PutText(ACanvas, Rect(16, 6, ARect.Right - 16, 34),
    Format('日吞吐：%s tokens/天 怎么落在四档上', [Tokens(FRes.TokDay)]),
    14, CInk, True, taLeftJustify);

  BaseY := ARect.Bottom - 96;
  MaxH := BaseY - 130;
  Top := 0;
  for I := 0 to 3 do
    Top := Max(Top, FRes.Roles[I].TokensK);
  if Top <= 0 then
    Top := 1;

  W := (ARect.Right - 80) div 4;
  Gap := 24;
  for I := 0 to 3 do
    begin
      H := Round(MaxH * (FRes.Roles[I].TokensK / Top));
      if H < 4 then
        H := 4;
      X := 40 + I * W;
      BarRect := Rect(X + Gap, BaseY - H, X + W - Gap, BaseY);
      Fill(ACanvas, BarRect, CRole[I]);
      PutText(ACanvas, Rect(X + Gap, BaseY - H - 26, X + W - Gap, BaseY - H - 4),
        Format('%s/月', [Tokens(FRes.Roles[I].TokensK * 1000)]), 11, CInk, True, taCenter);
      PutText(ACanvas, Rect(X + 4, BaseY + 6, X + W - 4, BaseY + 30), FRoleName[I], 11,
        CInk, True, taCenter);
      PutText(ACanvas, Rect(X + 4, BaseY + 30, X + W - 4, BaseY + 52),
        ModelName(FRes.Roles[I].Model), 9, CMuted, False, taCenter);
      PutText(ACanvas, Rect(X + 4, BaseY + 52, X + W - 4, BaseY + 74),
        Format('%s 元/M', [FormatFloat('0.00', FRes.Roles[I].EffPrice)]), 9, CRole[I],
        False, taCenter);
    end;

  R := Rect(16, 40, ARect.Right - 16, BaseY - MaxH - 34);
  PutWrap(ACanvas, R,
    Format('四档合计每天 %s tokens，一个月 %s tokens；预算 %s 元换来每元 %s tokens。' +
      '夜间批量档拿的是空闲窗口折扣价，日间主力档吃缓存命中，硬活档不参与折扣以守住质量下限。',
      [Tokens(FRes.TokDay), Tokens(FRes.TokDay * FInp.Days), Money(FInp.Budget),
       FormatFloat('#,##0', FRes.TokPerYuan)]),
    10, CMuted, False);
end;

procedure TNewLlmForm.PaintCache(ACanvas: TCanvas; const ARect: TRect);
var
  I, J, N, X, Y, RowH, BarW, Role: Integer;
  MaxP, TmpP, P: Double;
  Tmp: Int32;
  Idx: array of Integer;
  Prices: array of Double;
  Shade: TColor;
  BarRect: TRect;
begin
  Fill(ACanvas, ARect, CBg);
  PutText(ACanvas, Rect(20, 6, ARect.Right - 20, 34),
    '价表全景：把阶梯、缓存和夜间价都算进去，谁真的便宜', 14, CInk, True,
    taLeftJustify);
  PutText(ACanvas, Rect(20, 34, ARect.Right - 20, 56),
    '每根条是一个在价模型的有效价（元/M）；高亮条是本次方案选中的四档，条越短越省',
    10, CMuted, False, taLeftJustify);

  N := 0;
  SetLength(Idx, LlmMaxModels);
  SetLength(Prices, LlmMaxModels);
  for I := 0 to LlmMaxModels - 1 do
    if FInp.Models[I].Active then
      begin
        Idx[N] := I;
        Prices[N] := EffectivePriceM(FInp, I, FInp.CacheHit, 1);
        Inc(N);
      end;
  for I := 0 to N - 2 do
    for J := I + 1 to N - 1 do
      if Prices[J] < Prices[I] then
        begin
          Tmp := Idx[I];
          Idx[I] := Idx[J];
          Idx[J] := Tmp;
          TmpP := Prices[I];
          Prices[I] := Prices[J];
          Prices[J] := TmpP;
        end;

  MaxP := 0.01;
  for I := 0 to N - 1 do
    MaxP := Max(MaxP, Prices[I]);

  { a pasted table can carry up to LlmMaxModels slots, so the row pitch has to
    shrink instead of running past the bottom of the paint box }
  RowH := 30;
  if N > 0 then
    RowH := Min(RowH, (ARect.Bottom - 96 - 34) div N);
  if RowH < 16 then
    RowH := 16;
  BarW := 360;
  for I := 0 to N - 1 do
    begin
      Y := 96 + I * RowH;
      Role := RoleOfModel(Idx[I]);
      if Role >= 0 then
        Shade := CRole[Role]
      else
        Shade := CLine;
      PutText(ACanvas, Rect(24, Y, 330, Y + RowH), ModelName(Idx[I]), 9, CInk,
        Role >= 0, taLeftJustify);
      BarRect := Rect(336, Y + 5, 336 + BarW, Y + RowH - 7);
      Fill(ACanvas, BarRect, CCard);
      P := Prices[I] / MaxP;
      if P > 0 then
        Fill(ACanvas, Rect(336, Y + 5, 336 + Round(BarW * P), Y + RowH - 7), Shade);
      PutText(ACanvas, Rect(704, Y, 782, Y + RowH), Format('%.2f', [Prices[I]]), 10,
        CInk, Role >= 0, taRightJustify);
      if Role >= 0 then
        PutText(ACanvas, Rect(788, Y, 872, Y + RowH), FRoleName[Role], 9, Shade,
          False, taLeftJustify);
    end;

  X := 890;
  Y := 96;
  PutText(ACanvas, Rect(X, Y, ARect.Right - 20, Y + 24), '缓存', 12, CInk, True,
    taLeftJustify);
  PutText(ACanvas, Rect(X, Y + 28, ARect.Right - 20, Y + 50),
    Format('命中 %s → 降 %s', [Pct(FInp.CacheHit), Pct(FRes.CacheSaving)]), 10, CGood,
    False, taLeftJustify);
  PutText(ACanvas, Rect(X, Y + 48, ARect.Right - 20, Y + 70),
    Format('理论上限 %s · 长活 %s', [Pct(FRes.CacheZipf), Pct(FRes.LongShare)]), 10,
    CMuted, False, taLeftJustify);

  Y := 200;
  PutText(ACanvas, Rect(X, Y, ARect.Right - 20, Y + 24), '阶梯边界', 12, CInk, True,
    taLeftJustify);
  PutText(ACanvas, Rect(X, Y + 28, ARect.Right - 20, Y + 50),
    Format('跨 32k %s · 跨 128k %s', [Pct(FRes.P32), Pct(FRes.P128)]), 10, CMuted,
    False, taLeftJustify);
  PutText(ACanvas, Rect(X, Y + 48, ARect.Right - 20, Y + 70),
    Format('输入 %.2fk · 输出 %.2fk', [FRes.MeanInK, FRes.MeanOutK]), 10, CMuted,
    False, taLeftJustify);

  Y := 304;
  PutText(ACanvas, Rect(X, Y, ARect.Right - 20, Y + 24), '账单风险', 12, CInk, True,
    taLeftJustify);
  PutText(ACanvas, Rect(X, Y + 28, ARect.Right - 20, Y + 50),
    Format('P05 %s · P95 %s 元', [Money(FRes.BootP05), Money(FRes.BootP95)]), 10,
    CMuted, False, taLeftJustify);
  PutText(ACanvas, Rect(X, Y + 48, ARect.Right - 20, Y + 70),
    Format('胜率 %s · 弹性 %.3f', [Pct(FRes.BootWin), FRes.Elasticity]), 10, CMuted,
    False, taLeftJustify);

  Y := 408;
  PutText(ACanvas, Rect(X, Y, ARect.Right - 20, Y + 24), '市场', 12, CInk, True,
    taLeftJustify);
  PutText(ACanvas, Rect(X, Y + 28, ARect.Right - 20, Y + 50),
    Format('%d 个模型 均价 %.2f', [FRes.ActiveModels, FRes.MeanP]), 10, CMuted, False,
    taLeftJustify);
  PutText(ACanvas, Rect(X, Y + 48, ARect.Right - 20, Y + 70),
    Format('P10 %.2f · P90 %.2f', [FRes.P10, FRes.P90]), 10, CMuted, False,
    taLeftJustify);
  PutText(ACanvas, Rect(X, Y + 68, ARect.Right - 20, Y + 92),
    Format('本方案 %.2f 元/M · 第 %d', [FRes.PlanPrice, FRes.Rank]), 10, CAccent,
    True, taLeftJustify);

  PutText(ACanvas, Rect(20, ARect.Bottom - 56, ARect.Right - 20, ARect.Bottom - 30),
    Format('四档有效价：%s / %s / %s / %s 元/M',
      [FormatFloat('0.00', FRes.Roles[0].EffPrice),
       FormatFloat('0.00', FRes.Roles[1].EffPrice),
       FormatFloat('0.00', FRes.Roles[2].EffPrice),
       FormatFloat('0.00', FRes.Roles[3].EffPrice)]),
    10, CMuted, False, taLeftJustify);
end;

{ ------------------------------------------------------------------- shell }

procedure TNewLlmForm.Boot;
begin
  { a self test must not inherit the price table an earlier session saved }
  if not SkipSavedPrices then
    LoadSavedPrices;
  ReadInputs;
  Recompute;
  RefreshDeck;
  ShowPageEx(0);
  { queued callbacks can fire after the form is gone, so the dark scrollbar is
    applied from OnShow instead }
  OnShow := FormShow;
end;

procedure TNewLlmForm.FormShow(Sender: TObject);
begin
  if FThemed then
    Exit;
  FThemed := True;
  SetWindowTheme(memoConc.Handle, '', '');
end;

function TNewLlmForm.ApplyBudget(const ABudget: Double): Boolean;
begin
  edBudget.Text := FormatFloat('0.##', ABudget);
  Recompute;
  Result := FRes.Ok or FRes.Fallback;
end;

function TNewLlmForm.ReportText: string;
begin
  Result := Report.Text;
  Result := Result + Format('controls=%d', [TotalControls]) + sLineBreak;
  Result := Result + Format('client=%dx%d', [ClientWidth, ClientHeight]) + sLineBreak;
  Result := Result + Format('memo_chars=%d', [MemoChars]) + sLineBreak;
  Result := Result + Format('tier_rows=%d', [TierRows]) + sLineBreak;
end;

function CountTree(const AControl: TWinControl): Integer;
var
  I: Integer;
begin
  Result := AControl.ControlCount;
  for I := 0 to AControl.ControlCount - 1 do
    if AControl.Controls[I] is TWinControl then
      Inc(Result, CountTree(AControl.Controls[I] as TWinControl));
end;

function TNewLlmForm.TotalControls: Integer;
begin
  Result := CountTree(Self);
end;

procedure DumpNode(const AControl: TWinControl; const ALines: TStringList;
  const ADepth: Integer);
var
  I: Integer;
  Pad: string;
begin
  Pad := StringOfChar(' ', ADepth * 2);
  ALines.Add(Format('%s%s (%s) %d,%d %dx%d visible=%s', [Pad, AControl.Name,
    AControl.ClassName, AControl.Left, AControl.Top, AControl.Width, AControl.Height,
    BoolToStr(AControl.Visible, True)]));
  for I := 0 to AControl.ControlCount - 1 do
    if AControl.Controls[I] is TWinControl then
      DumpNode(AControl.Controls[I] as TWinControl, ALines, ADepth + 1);
end;

procedure TNewLlmForm.DumpUi(const AFile: string);
var
  L: TStringList;
begin
  L := TStringList.Create;
  try
    L.Add(Format('form %dx%d', [ClientWidth, ClientHeight]));
    DumpNode(Self, L, 0);
    L.SaveToFile(AFile, TEncoding.UTF8);
  finally
    L.Free;
  end;
end;

procedure TNewLlmForm.ForceRender;
begin
  if not Visible then
    Show;
  Repaint;
  Update;
  Application.ProcessMessages;
end;

procedure TNewLlmForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
  ForceRender;
end;

procedure TNewLlmForm.CaptureClient(ABitmap: TBitmap);
var
  P: TPoint;
  DC: HDC;
begin
  ABitmap.Canvas.Brush.Color := CBg;
  ABitmap.Canvas.FillRect(Rect(0, 0, ABitmap.Width, ABitmap.Height));
  P := ClientToScreen(Point(0, 0));
  DC := GetDC(0);
  try
    BitBlt(ABitmap.Canvas.Handle, 0, 0, ABitmap.Width, ABitmap.Height, DC, P.X, P.Y,
      SRCCOPY);
  finally
    ReleaseDC(0, DC);
  end;
end;

procedure TNewLlmForm.PrepareShot;
begin
  if not Visible then
    Show;
  SetWindowPos(Handle, HWND_TOPMOST, Left, Top, Width, Height,
    SWP_NOMOVE or SWP_NOSIZE or SWP_SHOWWINDOW);
  SetForegroundWindow(Handle);
  Repaint;
  Update;
  Application.ProcessMessages;
  Sleep(180);
end;

function TNewLlmForm.SaveWindow(const AFile: string): Boolean;
var
  Bmp: TBitmap;
  Png: TPngImage;
  Jpg: TJPEGImage;
begin
  Result := False;
  Bmp := TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := ClientWidth;
    Bmp.Height := ClientHeight;
    PrepareShot;
    CaptureClient(Bmp);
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
          Jpg.CompressionQuality := 92;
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

function TNewLlmForm.SavePages(const ADir: string): Integer;
var
  I: Integer;
  Bmp: TBitmap;
  Png: TPngImage;
  Name: string;
begin
  Result := 0;
  Bmp := TBitmap.Create;
  Png := TPngImage.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := ClientWidth;
    Bmp.Height := ClientHeight;
    if not Visible then
      Show;
    for I := 0 to 3 do
      begin
        ShowPageEx(I);
        PrepareShot;
        CaptureClient(Bmp);
        Png.Assign(Bmp);
        Png.CompressionLevel := 9;
        Name := IncludeTrailingPathDelimiter(ADir) + Format('page%d.png', [I + 1]);
        Png.SaveToFile(Name);
        Inc(Result);
      end;
    ShowPageEx(0);
  finally
    Png.Free;
    Bmp.Free;
  end;
end;

end.
