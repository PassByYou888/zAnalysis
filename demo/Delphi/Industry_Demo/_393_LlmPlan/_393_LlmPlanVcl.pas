unit _393_LlmPlanVcl;

{

  393 v5 - VCL, scene aware.

  v4 pasted a price table and answered "what is cheap".  v5 answers "what
  should I use, for my kind of work, at what hour":

    page 1  prompt     the exact sentence the user copies into any chat model
    page 2  paste      the answer comes back here, NLP parses it, grid is
                       editable, knobs sit under it
    page 3  scene      six use scenarios; picking one rewrites the eight
                       domain weights and the awake hours, both editable
    page 4  plan       the solver report plus six headline numbers
    page 5  algo       every algorithm actually used, its formula, and how
                       much money the plan saves against two baselines
    pages 6-10 charts  one picture per page: tier ladder, budget split,
                       value rank, capability radar, bootstrap spread

  Charts are Z.DrawEngine.Chart drawn into a software raster and blitted into
  a TImage; no FMX, no third party UI units.

}

{$H+}
{$R *.dfm}

interface

uses
  Winapi.Windows, Winapi.Messages,
  System.SysUtils, System.Classes, System.Math, System.StrUtils, System.Types,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.ExtCtrls,
  Vcl.ComCtrls, Vcl.Grids, Vcl.Imaging.pngimage, Vcl.Themes, Vcl.Clipbrd,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart.Line,
  Z.DrawEngine.Chart.Bar, Z.DrawEngine.Chart.Histogram,
  Z.DrawEngine.Chart.Hierarchy,
  Z.DrawEngine.VCL,
  _393_LlmPlanCanvas,
  Z.Cost.LlmPlan, _393_LlmPasteNlp, _393_LlmPlanScene;

type
  TLlmPlanVclForm = class(TForm)
  private
    FTabs: TPageControl;
    FShPrompt, FShPaste, FShScene, FShPlan, FShAlgo: TTabSheet;
    FShChart: array [0 .. 4] of TTabSheet;
    FMemoPrompt, FMemoPaste, FMemoLog, FMemoReport, FMemoAlgo: TMemo;
    FGrid, FGridW: TStringGrid;
    FListScene: TListBox;
    FLblScene, FLblWindow: TLabel;
    FImg: array [0 .. 4] of TImage;
    FLblChart: array [0 .. 4] of TLabel;
    FStatus: TStatusBar;
    FSum: array [0 .. 5] of TLabel;
    FCap: array [0 .. 5] of TLabel;
    FEdBudget, FEdHours, FEdCache, FEdNight, FEdK2, FEdK3: TEdit;
    FBtnParse, FBtnPlan, FBtnSample, FBtnShot, FBtnCopy: TPanel;
    FTimer: TTimer;
    FParsed: TLlmParsedModels;
    FStat: TLlmParseStat;
    FInp: TLlmInput;
    FRes: TLlmResult;
    FSav: TLlmSavings;
    FRawScore: array [0 .. LlmMaxModels - 1] of Double;
    FWeights: TLlmDomainArray;
    FScene: TUseScene;
    FReport, FAlgo: string;
    FHasPlan: Boolean;
    FUiBuilt: Boolean;
    FParsedCount: Integer;
    FMeasure: TBitmap;
    function MeasureCanvas: TBitmap;
    function WrapNeeded(const AFont: TFont; const S: string;
      const AW: Integer): Integer;
    function LineWidth(const AFont: TFont; const S: string): Integer;
    procedure FitTitleSize(const Chart: TChart; const W: Integer);
    procedure BuildUi;
    procedure BuildPromptPage;
    procedure BuildPastePage;
    procedure BuildScenePage;
    procedure BuildPlanPage;
    procedure BuildAlgoPage;
    procedure BuildChartPages;
    function MakeCard(const Parent: TWinControl; const AX, AY, AW, AH: Integer;
      const ACaption: string): TPanel;
    function MakeButton(const Parent: TWinControl; const AX, AY, AW: Integer;
      const ACaption: string; const AColor: TColor; const AHandler: TNotifyEvent): TPanel;
    function MakeEdit(const Parent: TWinControl; const AX, AY, AW: Integer;
      const ALabel: string; const ADefault: string): TEdit;
    function MakeLabel(const Parent: TWinControl; const AX, AY, AW, AH: Integer;
      const ACaption: string; const ASize: Integer; const AColor: TColor;
      const ABold: Boolean): TLabel;
    procedure LayoutCharts;
    procedure DoCopyPrompt(Sender: TObject);
    procedure DoGoPrompt(Sender: TObject);
    procedure DoSample(Sender: TObject);
    procedure DoParse(Sender: TObject);
    procedure DoPlan(Sender: TObject);
    procedure DoShots(Sender: TObject);
    procedure DoScenePick(Sender: TObject);
    procedure DoTabChange(Sender: TObject);
    procedure DoResize(Sender: TObject);
    procedure DoTimer(Sender: TObject);
    procedure FillGrid;
    procedure FillWeights;
    procedure ReadGridIntoInput;
    procedure ReadWeights;
    procedure ApplyScene(const S: TUseScene);
    procedure RenderChart(const Kind, W, H: Integer; const Img: TImage);
    procedure RenderCharts;
  procedure RefreshChartCaptions;
    procedure MakeChartBase(const Chart: TChart);
    procedure BuildTierChart(const Chart: TChart);
    procedure BuildAllocChart(const Chart: TChart);
    procedure BuildValueChart(const Chart: TChart);
    procedure BuildRadarChart(const Chart: TChart);
    procedure BuildBootChart(const Chart: TChart);
    function Param(const AValue: Double; const ADefault: Double): Double;
    procedure SetStatus(const S: string);
    function CaptureForm: TBitmap;
  public
    constructor Create(AOwner: TComponent); override;
    constructor CreateNew(AOwner: TComponent; Dummy: Integer = 0); override;
    procedure RunSelfTest;
    procedure SaveWindowShot(const FileName: string);
    procedure ShowPage(const Index: Integer);
    procedure AutoPlan;
    procedure DumpUiTree(const FileName: string);
  end;

var
  LlmPlanVclForm: TLlmPlanVclForm;

implementation

const
  ClrPageBg = $00F1F4F8;
  ClrCard = $00FFFFFF;
  ClrInk = $00221A14;
  ClrSub = $00806A5C;
  ClrAccent = $00D98A2B;
  ClrGreen = $0077B33C;
  ClrAmber = $004CB4F3;
  ClrRed = $006B6BFF;
  ClrChartBg = $00281C12;
  ClrMuted = $008C7F72;
  ClrGridHead = $00F1E8E0;
  ClrPanelDark = $003A4A66;

function HexColor(const S: string): TColor;
var
  V: Integer;
begin
  V := StrToInt('$' + Copy(S, 2, 6));
  Result := TColor(RGB((V shr 16) and $FF, (V shr 8) and $FF, V and $FF));
end;

{ chart legends need short handles: vendor families repeat a long model name }
{ the scenario timelines are one long " · "-separated line; a 12 pt report
  column cannot hold that, so break it on the separators instead of letting the
  memo clip the tail }
function SplitTimeline(const S: string; const MaxUnits: Integer): string;
var
  Rest, Piece: string;
  P, Cur: Integer;
  function Units(const T: string): Integer;
  var
    I: Integer;
  begin
    Result := 0;
    for I := 1 to Length(T) do
      if Ord(T[I]) > 127 then
        Inc(Result, 2)
      else
        Inc(Result);
  end;
begin
  Result := '';
  Rest := S;
  Cur := 0;
  while Rest <> '' do
    begin
      P := Pos(' · ', Rest);
      if P = 0 then
      begin
        Piece := Rest;
        Rest := '';
      end
      else
      begin
        Piece := Copy(Rest, 1, P - 1);
        Rest := Copy(Rest, P + 3, MaxInt);
      end;
      if (Cur > 0) and (Cur + Units(Piece) + 3 > MaxUnits) then
        begin
          Result := Result + #13#10 + '    ';
          Cur := 4;
        end
      else if Cur > 0 then
        begin
          Result := Result + ' · ';
          Inc(Cur, 3);
        end;
      Result := Result + Piece;
      Inc(Cur, Units(Piece));
    end;
end;

function ShortName(const S: string): string;
var
  L: string;
begin
  Result := S;
  L := LowerCase(S);
  if Pos('gpt', L) > 0 then Exit('GPT-5.2');
  if Pos('claude', L) > 0 then Exit('Claude-4.5');
  if Pos('gemini', L) > 0 then Exit('Gemini-3');
  if Pos('grok', L) > 0 then Exit('Grok-4');
  if Pos('doubao', L) > 0 then
    begin
      if Pos('turbo', L) > 0 then Exit('Doubao-turbo');
      Exit('Doubao-pro');
    end;
  if Pos('deepseek', L) > 0 then
    begin
      if Pos('flash', L) > 0 then Exit('DS-flash');
      Exit('DS-V4');
    end;
  if Pos('qwen', L) > 0 then Exit('Qwen-Max');
  if Pos('kimi', L) > 0 then Exit('Kimi-K3');
  if Pos('glm', L) > 0 then Exit('GLM-5.3');
  if Pos('minimax', L) > 0 then Exit('MM-M3');
  if Pos('mistral', L) > 0 then Exit('Mistral');
  if Pos('llama', L) > 0 then Exit('Llama-4');
  if Pos('hunyuan', L) > 0 then Exit('Hy3');
  if Length(Result) > 12 then
    Result := Copy(Result, 1, 11) + '…';
end;

{ ------------------------------------------------------------------ ui build }

{ TLabel re-derives its own bounds whenever AutoSize / WordWrap / Font change:
  a heading requested as 780 x 42 silently became 208 x 19, which is why every
  title was wrapped at a third of its width and sliced through the middle of
  the glyphs.  So: properties first, SetBounds last, then grow the height to
  whatever the wrapped text actually needs. }

function TLlmPlanVclForm.MeasureCanvas: TBitmap;
begin
  if FMeasure = nil then
    begin
      FMeasure := TBitmap.Create;
      FMeasure.SetSize(8, 8);
    end;
  Result := FMeasure;
end;

function TLlmPlanVclForm.WrapNeeded(const AFont: TFont; const S: string;
  const AW: Integer): Integer;
var
  R: TRect;
begin
  Result := 0;
  if (S = '') or (AW <= 0) then
    Exit;
  MeasureCanvas.Canvas.Font.Assign(AFont);
  R := Rect(0, 0, AW, 20000);
  DrawTextW(MeasureCanvas.Canvas.Handle, PWideChar(S), -1, R,
    DT_CALCRECT or DT_WORDBREAK or DT_NOPREFIX);
  Result := R.Bottom - R.Top + 3;
end;

function TLlmPlanVclForm.LineWidth(const AFont: TFont; const S: string): Integer;
begin
  MeasureCanvas.Canvas.Font.Assign(AFont);
  Result := MeasureCanvas.Canvas.TextWidth(S);
end;

function TLlmPlanVclForm.MakeCard(const Parent: TWinControl;
  const AX, AY, AW, AH: Integer; const ACaption: string): TPanel;
begin
  Result := TPanel.Create(Self);
  Result.Parent := Parent;
  Result.SetBounds(AX, AY, AW, AH);
  Result.BevelOuter := bvNone;
  Result.Color := ClrCard;
  Result.ParentBackground := False;
  Result.Caption := ACaption;
  Result.Font.Name := 'Microsoft YaHei UI';
  Result.Font.Size := 11;
  Result.Font.Color := ClrInk;
end;

function TLlmPlanVclForm.MakeButton(const Parent: TWinControl;
  const AX, AY, AW: Integer; const ACaption: string; const AColor: TColor;
  const AHandler: TNotifyEvent): TPanel;
begin
  { a plain panel with its own caption: a transparent TLabel inside a solid
    panel renders as an empty coloured block on some machines }
  Result := TPanel.Create(Self);
  Result.Parent := Parent;
  Result.SetBounds(AX, AY, AW, 42);
  Result.BevelOuter := bvNone;
  Result.Color := AColor;
  Result.ParentBackground := False;
  Result.Cursor := crHandPoint;
  Result.Caption := ACaption;
  Result.Font.Name := 'Microsoft YaHei UI';
  Result.Font.Size := 12;
  Result.Font.Style := [fsBold];
  Result.Font.Color := clWhite;
  Result.OnClick := AHandler;
end;

function TLlmPlanVclForm.MakeEdit(const Parent: TWinControl;
  const AX, AY, AW: Integer; const ALabel, ADefault: string): TEdit;
var
  L: TLabel;
begin
  L := TLabel.Create(Self);
  L.Parent := Parent;
  L.AutoSize := False;
  L.WordWrap := False;
  L.Caption := ALabel;
  L.Font.Name := 'Microsoft YaHei UI';
  L.Font.Size := 11;
  L.Font.Color := ClrSub;
  L.Layout := tlCenter;
  L.SetBounds(AX, AY, 96, 28);

  Result := TEdit.Create(Self);
  Result.Parent := Parent;
  Result.SetBounds(AX + 100, AY, AW, 28);
  Result.Text := ADefault;
  Result.Font.Name := 'Microsoft YaHei UI';
  Result.Font.Size := 12;
  Result.Color := $00F7F9FC;
end;

function TLlmPlanVclForm.MakeLabel(const Parent: TWinControl;
  const AX, AY, AW, AH: Integer; const ACaption: string; const ASize: Integer;
  const AColor: TColor; const ABold: Boolean): TLabel;
var
  Need: Integer;
begin
  Result := TLabel.Create(Self);
  Result.Parent := Parent;
  Result.AutoSize := False;
  Result.WordWrap := True;
  Result.Layout := tlTop;
  Result.Caption := ACaption;
  Result.Font.Name := 'Microsoft YaHei UI';
  Result.Font.Size := ASize;
  Result.Font.Color := AColor;
  if ABold then
    Result.Font.Style := [fsBold];
  Result.SetBounds(AX, AY, AW, AH);
  Need := WrapNeeded(Result.Font, ACaption, AW);
  if Need > Result.Height then
    Result.Height := Need;
end;

procedure TLlmPlanVclForm.BuildUi;
var
  Head: TPanel;
  I: Integer;
begin
  Caption := '393 · 大模型 API 省钱计划器（VCL · 场景版）';
  Color := ClrPageBg;
  Font.Name := 'Microsoft YaHei UI';
  Font.Size := 11;
  Scaled := False;
  Position := poScreenCenter;
  ClientWidth := 1560;
  ClientHeight := 940;
  Constraints.MinWidth := 1180;
  Constraints.MinHeight := 760;

  Head := TPanel.Create(Self);
  Head.Parent := Self;
  Head.Align := alTop;
  Head.Height := 96;
  Head.BevelOuter := bvNone;
  Head.Color := ClrChartBg;
  Head.ParentBackground := False;

  MakeLabel(Head, 28, 4, 830, 42, '393 · 大模型 API 省钱计划器', 24, $00F8F0E9, True);
  MakeLabel(Head, 31, 54, 850, 26,
    '选场景 → 复制提示词问大模型 → 粘贴回来 → NLP 解析 → 场景加权求解 → 作息计划与省钱账',
    12, $00BCA693, False);

  FBtnSample := MakeButton(Head, 900, 26, 130, '载入示例', ClrPanelDark, DoSample);
  FBtnParse := MakeButton(Head, 1044, 26, 148, '① 解析粘贴', ClrAccent, DoParse);
  FBtnPlan := MakeButton(Head, 1204, 26, 148, '② 生成计划', ClrGreen, DoPlan);
  FBtnShot := MakeButton(Head, 1364, 26, 148, '③ 导出图片', HexColor('#6B4C9A'), DoShots);

  FTabs := TPageControl.Create(Self);
  FTabs.Parent := Self;
  FTabs.Align := alClient;
  FTabs.Font.Name := 'Microsoft YaHei UI';
  FTabs.Font.Size := 12;
  FTabs.OnChange := DoTabChange;

  FShPrompt := TTabSheet.Create(FTabs);
  FShPrompt.PageControl := FTabs;
  FShPrompt.Caption := '① 提示词';

  FShPaste := TTabSheet.Create(FTabs);
  FShPaste.PageControl := FTabs;
  FShPaste.Caption := '② 粘贴解析';

  FShScene := TTabSheet.Create(FTabs);
  FShScene.PageControl := FTabs;
  FShScene.Caption := '③ 场景偏好';

  FShPlan := TTabSheet.Create(FTabs);
  FShPlan.PageControl := FTabs;
  FShPlan.Caption := '④ 计划报告';

  FShAlgo := TTabSheet.Create(FTabs);
  FShAlgo.PageControl := FTabs;
  FShAlgo.Caption := '⑤ 算法省钱';

  BuildPromptPage;
  BuildPastePage;
  BuildScenePage;
  BuildPlanPage;
  BuildAlgoPage;
  BuildChartPages;

  FStatus := TStatusBar.Create(Self);
  FStatus.Parent := Self;
  FStatus.SimplePanel := True;
  FStatus.Font.Name := 'Microsoft YaHei UI';
  FStatus.Font.Size := 11;
  FStatus.Height := 26;
  FStatus.SimpleText := '就绪 · 先看“① 提示词”把那段话发给大模型，或直接点“载入示例”';

  FTimer := TTimer.Create(Self);
  FTimer.Interval := 220;
  FTimer.Enabled := False;
  FTimer.OnTimer := DoTimer;

  OnResize := DoResize;

  FScene := usCodingSolo;
  ApplyScene(FScene);
  FListScene.ItemIndex := Ord(FScene);
  LayoutCharts;

  for I := 0 to 4 do
    FLblChart[I].Caption := '';
end;

procedure TLlmPlanVclForm.BuildPromptPage;
var
  Pnl: TPanel;
begin
  Pnl := TPanel.Create(Self);
  Pnl.Parent := FShPrompt;
  Pnl.Align := alClient;
  Pnl.BevelOuter := bvNone;
  Pnl.Color := ClrCard;
  Pnl.ParentBackground := False;

  MakeLabel(Pnl, 24, 16, 1300, 32,
    '第一步：把下面这段话发给任意大模型（ChatGPT / 豆包 / Kimi 都行）', 15, ClrInk, True);
  MakeLabel(Pnl, 24, 56, 1340, 44,
    '它会按固定列给你一张价目表。你把整张表 + 最后那句话一起复制，粘到“② 粘贴解析”里。' +
    '列的写法越接近提示词，解析越准；不接近也能识别，Tab、空格、每行一句话都吃。',
    11, ClrSub, False);

  FMemoPrompt := TMemo.Create(Self);
  FMemoPrompt.Parent := Pnl;
  FMemoPrompt.SetBounds(24, 112, 1320, 410);
  FMemoPrompt.ScrollBars := ssVertical;
  FMemoPrompt.ReadOnly := True;
  FMemoPrompt.WordWrap := True;
  FMemoPrompt.Font.Name := 'Consolas';
  FMemoPrompt.Font.Size := 12;
  FMemoPrompt.Color := $00FBFCFE;
  FMemoPrompt.Lines.Text := PromptTemplate;

  FBtnCopy := MakeButton(Pnl, 24, 540, 200, '复制这段提示词', ClrAccent, DoCopyPrompt);
  MakeButton(Pnl, 240, 540, 200, '看一个示例清单', ClrPanelDark, DoSample);
  MakeButton(Pnl, 456, 540, 200, '直接解析示例', ClrGreen, DoParse);

  MakeLabel(Pnl, 24, 600, 1320, 60,
    '小提示：如果大模型给的是美元价，让它按 7.2 折算；如果只给“输入/输出”两列也没关系，' +
    '缓存价和夜间折扣会按厂商先验补，之后可以在“② 粘贴解析”的表格里手改。',
    11, ClrMuted, False);
end;

procedure TLlmPlanVclForm.BuildPastePage;
var
  PnlLeft, PnlRight, PnlBtns: TPanel;
begin
  PnlLeft := TPanel.Create(Self);
  PnlLeft.Parent := FShPaste;
  PnlLeft.Align := alLeft;
  PnlLeft.Width := 720;
  PnlLeft.BevelOuter := bvNone;
  PnlLeft.Color := ClrCard;
  PnlLeft.ParentBackground := False;

  MakeLabel(PnlLeft, 18, 12, 684, 36,
    '把大模型给的「排名 + 收费」整段粘进来（Markdown 表、Tab 分隔、每行一句都行）',
    11, ClrSub, False);

  FMemoPaste := TMemo.Create(Self);
  FMemoPaste.Parent := PnlLeft;
  FMemoPaste.SetBounds(18, 54, 684, 440);
  FMemoPaste.ScrollBars := ssVertical;
  FMemoPaste.WordWrap := True;
  FMemoPaste.Font.Size := 12;
  FMemoPaste.Color := $00FBFCFE;
  FMemoPaste.WordWrap := False;

  PnlBtns := TPanel.Create(Self);
  PnlBtns.Parent := PnlLeft;
  PnlBtns.SetBounds(18, 504, 684, 44);
  PnlBtns.BevelOuter := bvNone;
  PnlBtns.Color := ClrCard;

  MakeButton(PnlBtns, 0, 0, 158, '载入示例清单', ClrPanelDark, DoSample);
  MakeButton(PnlBtns, 168, 0, 178, '解析这段清单', ClrAccent, DoParse);
  MakeButton(PnlBtns, 356, 0, 178, '生成最优计划', ClrGreen, DoPlan);
  MakeButton(PnlBtns, 544, 0, 132, '看提示词', ClrPanelDark, DoGoPrompt);

  MakeLabel(PnlLeft, 18, 560, 660, 24, '计价口径（场景会带一套默认值，可再手改）', 11, ClrSub, True);

  FEdBudget := MakeEdit(PnlLeft, 18, 592, 110, '月预算 ¥', '500');
  FEdHours := MakeEdit(PnlLeft, 232, 592, 90, '工时/天', '15');
  FEdCache := MakeEdit(PnlLeft, 440, 592, 90, '缓存命中%', '44');
  FEdNight := MakeEdit(PnlLeft, 18, 634, 110, '夜间占比%', '42');
  FEdK2 := MakeEdit(PnlLeft, 232, 634, 90, '二档倍率', '2.0');
  FEdK3 := MakeEdit(PnlLeft, 440, 634, 90, '三档倍率', '4.0');

  PnlRight := TPanel.Create(Self);
  PnlRight.Parent := FShPaste;
  PnlRight.Align := alClient;
  PnlRight.BevelOuter := bvNone;
  PnlRight.Color := ClrPageBg;

  MakeLabel(PnlRight, 10, 12, 800, 24,
    '解析结果（可直接改单价 / 缓存价 / 评分，再点“生成最优计划”）', 11, ClrSub, True);

  FGrid := TStringGrid.Create(Self);
  FGrid.Parent := PnlRight;
  FGrid.SetBounds(10, 40, 806, 296);
  FGrid.ColCount := 11;
  FGrid.RowCount := 2;
  FGrid.FixedRows := 1;
  FGrid.FixedCols := 0;
  FGrid.DefaultRowHeight := 30;
  FGrid.Font.Name := 'Microsoft YaHei UI';
  FGrid.Font.Size := 11;
  FGrid.Options := FGrid.Options + [goRowSelect, goColSizing, goEditing] - [goRangeSelect];
  FGrid.ColWidths[0] := 180;
  FGrid.ColWidths[1] := 74;
  FGrid.ColWidths[2] := 58;
  FGrid.ColWidths[3] := 58;
  FGrid.ColWidths[4] := 58;
  FGrid.ColWidths[5] := 58;
  FGrid.ColWidths[6] := 58;
  FGrid.ColWidths[7] := 52;
  FGrid.ColWidths[8] := 56;
  FGrid.ColWidths[9] := 66;
  FGrid.ColWidths[10] := 56;
  FGrid.Cells[0, 0] := '模型';
  FGrid.Cells[1, 0] := '厂商';
  FGrid.Cells[2, 0] := '入1档';
  FGrid.Cells[3, 0] := '入2档';
  FGrid.Cells[4, 0] := '入3档';
  FGrid.Cells[5, 0] := '出价';
  FGrid.Cells[6, 0] := '缓存';
  FGrid.Cells[7, 0] := '夜间';
  FGrid.Cells[8, 0] := '粒度';
  FGrid.Cells[9, 0] := '上下文K';
  FGrid.Cells[10, 0] := '能力分';
  FGrid.FixedColor := ClrGridHead;

  MakeLabel(PnlRight, 10, 346, 800, 24,
    '解析流水线日志（规范化 → 表格推断 → 列角色 → 价格/单位/币种 → 实体 → 置信度）',
    11, ClrSub, True);

  FMemoLog := TMemo.Create(Self);
  FMemoLog.Parent := PnlRight;
  FMemoLog.SetBounds(10, 376, 806, 372);
  FMemoLog.ScrollBars := ssVertical;
  FMemoLog.ReadOnly := True;
  FMemoLog.Font.Name := 'Consolas';
  FMemoLog.Font.Size := 11;
  FMemoLog.Color := $00FBFCFE;
  FMemoLog.WordWrap := False;
end;

procedure TLlmPlanVclForm.BuildScenePage;
var
  PnlLeft: TPanel;
  I: Integer;
begin
  PnlLeft := TPanel.Create(Self);
  PnlLeft.Parent := FShScene;
  PnlLeft.Align := alLeft;
  PnlLeft.Width := 700;
  PnlLeft.BevelOuter := bvNone;
  PnlLeft.Color := ClrCard;
  PnlLeft.ParentBackground := False;

  MakeLabel(PnlLeft, 20, 16, 650, 30, '你是谁、在用什么？选一个场景，权重和作息会自动改',
    15, ClrInk, True);
  MakeLabel(PnlLeft, 20, 54, 650, 44,
    '场景决定 8 个能力域的权重，以及“你几点还醒着”——后者决定夜间折扣能不能吃到。',
    11, ClrSub, False);

  FListScene := TListBox.Create(Self);
  FListScene.Parent := PnlLeft;
  FListScene.SetBounds(20, 108, 650, 190);
  FListScene.Font.Name := 'Microsoft YaHei UI';
  FListScene.Font.Size := 13;
  FListScene.ItemHeight := 30;
  for I := 0 to SceneCount - 1 do
    FListScene.Items.Add('  ' + SceneNames[I]);
  FListScene.ItemIndex := Ord(FScene);
  FListScene.OnClick := DoScenePick;

  FLblScene := MakeLabel(PnlLeft, 20, 312, 650, 100, '', 11, ClrSub, False);
  FLblWindow := MakeLabel(PnlLeft, 20, 416, 650, 96, '', 11, ClrInk, False);

  MakeButton(PnlLeft, 20, 520, 220, '应用场景并生成计划', ClrGreen, DoPlan);
  MakeButton(PnlLeft, 254, 520, 170, '回到补数据', ClrPanelDark, DoSample);

  MakeLabel(PnlLeft, 20, 580, 650, 110,
    '说明：场景只给默认值，不锁死。权重表可以直接改成你自己的想法（比如“我编程但要写很多文档”），' +
    '改完点“生成计划”，优化器会按你的权重重新配四档角色的预算。',
    11, ClrMuted, False);

  MakeLabel(FShScene, 724, 16, 760, 30, '能力偏好权重（0-1，越大越在意这个域）', 14, ClrInk, True);
  MakeLabel(FShScene, 724, 54, 800, 44,
    '这 8 个数字就是右边雷达图上“你的需求多边形”的形状；模型多边形是它的能力轮廓。',
    11, ClrSub, False);

  FGridW := TStringGrid.Create(Self);
  FGridW.Parent := FShScene;
  FGridW.SetBounds(724, 108, 800, 300);
  FGridW.ColCount := 3;
  FGridW.RowCount := LlmDomainCount + 1;
  FGridW.FixedRows := 1;
  FGridW.FixedCols := 0;
  FGridW.DefaultRowHeight := 31;
  FGridW.Font.Name := 'Microsoft YaHei UI';
  FGridW.Font.Size := 11;
  FGridW.Options := FGridW.Options + [goRowSelect, goColSizing, goEditing] - [goRangeSelect];
  FGridW.ColWidths[0] := 200;
  FGridW.ColWidths[1] := 100;
  FGridW.ColWidths[2] := 400;
  FGridW.Cells[0, 0] := '能力域';
  FGridW.Cells[1, 0] := '权重';
  FGridW.Cells[2, 0] := '这个场景里意味着什么';
  FGridW.FixedColor := ClrGridHead;
  for I := 0 to LlmDomainCount - 1 do
    FGridW.Cells[2, I + 1] := '';
  FGridW.Cells[2, 4] := '读得多写得少，长上下文与缓存最值钱';
  FGridW.Cells[2, 5] := '图、表、截图理解';
  FGridW.Cells[2, 6] := '分镜、脚本文案、批量渲染调度';
  FGridW.Cells[2, 8] := '长链路推理、代码证明、数学';
end;

procedure TLlmPlanVclForm.BuildPlanPage;
var
  PnlSummary: TPanel;
  HeadLine: TPanel;
  I: Integer;
begin
  PnlSummary := TPanel.Create(Self);
  PnlSummary.Parent := FShPlan;
  PnlSummary.Align := alRight;
  PnlSummary.Width := 430;
  PnlSummary.BevelOuter := bvNone;
  PnlSummary.Color := ClrCard;
  PnlSummary.ParentBackground := False;

  MakeLabel(PnlSummary, 20, 14, 380, 28, '关键指标', 15, ClrInk, True);

  HeadLine := TPanel.Create(Self);
  HeadLine.Parent := PnlSummary;
  HeadLine.SetBounds(20, 50, 386, 1);
  HeadLine.BevelOuter := bvNone;
  HeadLine.Color := $00E4E9F0;

  for I := 0 to 5 do
    begin
      FCap[I] := MakeLabel(PnlSummary, 20, 62 + I * 100, 386, 22, '', 11, ClrMuted, True);
      FSum[I] := MakeLabel(PnlSummary, 20, 86 + I * 100, 392, 68, '', 14, ClrInk, False);
    end;

  FMemoReport := TMemo.Create(Self);
  FMemoReport.Parent := FShPlan;
  FMemoReport.Align := alClient;
  FMemoReport.ScrollBars := ssVertical;
  FMemoReport.ReadOnly := True;
  FMemoReport.Font.Name := 'Consolas';
  FMemoReport.Font.Size := 12;
  FMemoReport.Color := $00FFFFFF;
  FMemoReport.WordWrap := True;
  FMemoReport.BorderStyle := bsNone;
end;

procedure TLlmPlanVclForm.BuildAlgoPage;
begin
  FMemoAlgo := TMemo.Create(Self);
  FMemoAlgo.Parent := FShAlgo;
  FMemoAlgo.Align := alClient;
  FMemoAlgo.ScrollBars := ssBoth;
  FMemoAlgo.ReadOnly := True;
  FMemoAlgo.Font.Name := 'Consolas';
  FMemoAlgo.Font.Size := 12;
  FMemoAlgo.Color := $00FFFFFF;
  FMemoAlgo.WordWrap := False;
  FMemoAlgo.BorderStyle := bsNone;
  FMemoAlgo.Lines.Text :=
    '点“① 解析粘贴”再点“② 生成计划”，这里会列出本次实际用到的算法、公式，以及省了多少钱。';
end;

procedure TLlmPlanVclForm.BuildChartPages;
const
  Titles: array [0 .. 4] of string = (
    '⑥ 阶梯价',
    '⑦ 预算分',
    '⑧ 性价比',
    '⑨ 能力图',
    '⑩ 成本分布');
var
  I: Integer;
begin
  for I := 0 to 4 do
    begin
      FShChart[I] := TTabSheet.Create(FTabs);
      FShChart[I].PageControl := FTabs;
      FShChart[I].Caption := Titles[I];

      FImg[I] := TImage.Create(Self);
      FImg[I].Parent := FShChart[I];
      FImg[I].Stretch := False;
      FImg[I].Proportional := False;
      FImg[I].SetBounds(12, 8, 1500, 660);

      FLblChart[I] := MakeLabel(FShChart[I], 14, 676, 1500, 52, '', 11, ClrMuted, False);
    end;
end;

constructor TLlmPlanVclForm.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  if not FUiBuilt then
    begin
      FUiBuilt := True;
      BuildUi;
    end;
end;

constructor TLlmPlanVclForm.CreateNew(AOwner: TComponent; Dummy: Integer);
begin
  inherited CreateNew(AOwner, Dummy);
  if not FUiBuilt then
    begin
      FUiBuilt := True;
      BuildUi;
    end;
end;

procedure TLlmPlanVclForm.SetStatus(const S: string);
begin
  FStatus.SimpleText := S;
  FStatus.Update;
end;

{ -------------------------------------------------------------------- layout }

procedure TLlmPlanVclForm.LayoutCharts;
var
  I, W, H: Integer;
begin
  for I := 0 to 4 do
    begin
      if FShChart[I] = nil then
        Continue;
      W := Max(80, FShChart[I].ClientWidth - 24);
      H := Max(80, FShChart[I].ClientHeight - 84);
      FImg[I].SetBounds(12, 8, W, H);
      FLblChart[I].SetBounds(14, H + 14, W, 56);
    end;
end;

{ ------------------------------------------------------------------- actions }

procedure TLlmPlanVclForm.DoCopyPrompt(Sender: TObject);
begin
  Clipboard.AsText := PromptTemplate;
  SetStatus('提示词已复制到剪贴板 · 去问大模型，再把它的表格粘回第 ② 页');
end;

procedure TLlmPlanVclForm.DoGoPrompt(Sender: TObject);
begin
  FTabs.ActivePage := FShPrompt;
end;

procedure TLlmPlanVclForm.DoSample(Sender: TObject);
begin
  FMemoPaste.Text := GlobalSampleText;
  SetStatus('已载入全球示例（14 款，含 OpenAI / Anthropic / Google / xAI / Mistral / Meta 与国内四家）');
  FTabs.ActivePage := FShPaste;
end;

procedure TLlmPlanVclForm.DoParse(Sender: TObject);
var
  Log: TStringList;
  N: Integer;
begin
  if Trim(FMemoPaste.Text) = '' then
    begin
      SetStatus('粘贴框是空的：先点“载入示例”，或把大模型给的报价列表粘进来');
      Exit;
    end;
  Log := TStringList.Create;
  try
    FParsed := ParsePasteModels(FMemoPaste.Text, Log, FStat);
    N := Length(FParsed);
    FParsedCount := N;
    FillGrid;
    FMemoLog.Lines.BeginUpdate;
    try
      FMemoLog.Lines.Clear;
      FMemoLog.Lines.AddStrings(Log);
    finally
      FMemoLog.Lines.EndUpdate;
    end;
    if N = 0 then
      SetStatus('没解析出模型：确认每行至少有一个名字和两个价格，或换一段更整齐的清单')
    else
      SetStatus(Format('解析完成：%d 款模型 · %s 分隔 · 表头%s · 平均置信 %.2f',
        [N, FStat.Mode, IfThen(FStat.HeaderFound, '有', '无'), FStat.MeanConfidence]));
    FHasPlan := False;
    FTabs.ActivePage := FShPaste;
  finally
    Log.Free;
  end;
end;

procedure TLlmPlanVclForm.FillGrid;
var
  I, Row: Integer;
  K2, K3: Double;
begin
  K2 := Param(StrToFloatDef(Trim(FEdK2.Text), 2.0), 2.0);
  K3 := Param(StrToFloatDef(Trim(FEdK3.Text), 4.0), 4.0);
  FGrid.RowCount := Length(FParsed) + 2;
  for I := 0 to Length(FParsed) - 1 do
    begin
      Row := I + 1;
      FGrid.Cells[0, Row] := FParsed[I].Name;
      FGrid.Cells[1, Row] := FParsed[I].Vendor;
      FGrid.Cells[2, Row] := FormatFloat('0.###', FParsed[I].InPrice);
      FGrid.Cells[3, Row] := FormatFloat('0.###', FParsed[I].InPrice * K2);
      FGrid.Cells[4, Row] := FormatFloat('0.###', FParsed[I].InPrice * K2 * K3);
      FGrid.Cells[5, Row] := FormatFloat('0.###', FParsed[I].OutPrice);
      FGrid.Cells[6, Row] := FormatFloat('0.###', FParsed[I].CachePrice);
      FGrid.Cells[7, Row] := FormatFloat('0.##', FParsed[I].OffPeak);
      if FParsed[I].TierMode = 1 then
        FGrid.Cells[8, Row] := '整单'
      else
        FGrid.Cells[8, Row] := '分段';
      FGrid.Cells[9, Row] := FormatFloat('0', FParsed[I].ContextK);
      FGrid.Cells[10, Row] := FormatFloat('0.0', FParsed[I].Score);
    end;
  FGrid.RowCount := Max(2, Length(FParsed) + 1);
end;

procedure TLlmPlanVclForm.FillWeights;
var
  I: Integer;
begin
  ReadWeights;
  for I := 0 to LlmDomainCount - 1 do
    begin
      FGridW.Cells[0, I + 1] := LlmDomainNames[I];
      FGridW.Cells[1, I + 1] := FormatFloat('0.00', FWeights[I]);
    end;
end;

procedure TLlmPlanVclForm.ReadWeights;
var
  I: Integer;
  V: Double;
begin
  for I := 0 to LlmDomainCount - 1 do
    begin
      if FGridW.Cells[1, I + 1] = '' then
        FWeights[I] := 0.1
      else
        begin
          if TryStrToFloat(Trim(FGridW.Cells[1, I + 1]), V) then
            FWeights[I] := EnsureRange(V, 0, 1)
          else
            FWeights[I] := 0.1;
        end;
    end;
end;

procedure TLlmPlanVclForm.DoScenePick(Sender: TObject);
begin
  if FListScene.ItemIndex < 0 then
    Exit;
  ApplyScene(TUseScene(FListScene.ItemIndex));
  FTabs.ActivePage := FShScene;
end;

procedure TLlmPlanVclForm.ApplyScene(const S: TUseScene);
var
  I: Integer;
  W, Sum: Double;
begin
  FScene := S;
  FWeights := SceneWeights(S);

  { the grid shows normalised shares so the radar shape is comparable }
  Sum := 0;
  for I := 0 to LlmDomainCount - 1 do
    Sum := Sum + FWeights[I];
  if Sum <= 0 then
    Sum := 1;
  for I := 0 to LlmDomainCount - 1 do
    begin
      W := Round(FWeights[I] / Sum * 100) / 100;
      FGridW.Cells[0, I + 1] := LlmDomainNames[I];
      FGridW.Cells[1, I + 1] := FormatFloat('0.00', W);
      FWeights[I] := W;
    end;

  if FEdHours <> nil then
    FEdHours.Text := IntToStr(SceneHours(S));
  if FEdNight <> nil then
    FEdNight.Text := IntToStr(Round(SceneNightShare(S) * 100));
  if FEdCache <> nil then
    FEdCache.Text := IntToStr(Round(SceneCacheHit(S) * 100));

  FLblScene.Caption := '【为什么这样排】' + sLineBreak + SceneNote(S);
  FLblWindow.Caption := '【时间窗】' + sLineBreak + SplitTimeline(SceneSchedule(S), 58);
  SetStatus('场景已切换：' + SceneNames[Ord(S)] +
    Format(' · 工时 %d h/天 · 夜间 %d%% · 缓存 %d%%',
      [SceneHours(S), Round(SceneNightShare(S) * 100), Round(SceneCacheHit(S) * 100)]));
end;

function TLlmPlanVclForm.Param(const AValue, ADefault: Double): Double;
begin
  if IsNan(AValue) or IsInfinite(AValue) or (AValue <= 0) then
    Result := ADefault
  else
    Result := AValue;
end;

procedure TLlmPlanVclForm.ReadGridIntoInput;
var
  I, N, Row: Integer;
  M: TLlmModel;
  K2, K3, CacheShare, Night: Double;
  S: string;

  function Num(const C, R: Integer; const ADefault: Double): Double;
  var
    T: string;
    V: Double;
  begin
    Result := ADefault;
    if R > FGrid.RowCount - 1 then
      Exit;
    T := StringReplace(Trim(FGrid.Cells[C, R]), ',', '', [rfReplaceAll]);
    if T = '' then
      Exit;
    if TryStrToFloat(T, V) and (V >= 0) then
      Result := V;
  end;

begin
  K2 := Param(StrToFloatDef(Trim(FEdK2.Text), 2.0), 2.0);
  K3 := Param(StrToFloatDef(Trim(FEdK3.Text), 4.0), 4.0);
  CacheShare := EnsureRange(StrToFloatDef(Trim(FEdCache.Text), 40) / 100, 0, 0.95);
  Night := EnsureRange(StrToFloatDef(Trim(FEdNight.Text), 40) / 100, 0, 1);

  FInp := DefaultInput;
  FInp.Budget := Param(StrToFloatDef(Trim(FEdBudget.Text), 500), 500);
  FInp.WorkHours := Max(1, Round(Param(StrToFloatDef(Trim(FEdHours.Text), 10), 10)));
  FInp.Days := 30;
  FInp.CacheHit := CacheShare;
  FInp.NightShare := Night;

  for I := 0 to LlmMaxModels - 1 do
    begin
      FInp.Models[I].Active := False;
      FInp.Models[I].Name := '';
      FInp.Scores[I] := 0;
      FRawScore[I] := 0;
    end;

  N := 0;
  for I := 0 to FGrid.RowCount - 2 do
    begin
      if N >= LlmMaxModels then
        Break;
      Row := I + 1;
      S := Trim(FGrid.Cells[0, Row]);
      if (S = '') or (Num(2, Row, 0) <= 0) then
        Continue;
      M := FInp.Models[N];
      M.Name := S;
      M.Vendor := Trim(FGrid.Cells[1, Row]);
      M.Strategy := IfThen(Num(6, Row, 0) > 0, '阶梯 + 缓存', '按量阶梯');
      if Pos('整单', Trim(FGrid.Cells[8, Row])) > 0 then
        M.TierMode := 1
      else
        M.TierMode := 0;
      M.InTier[0].BoundK := 32;
      M.InTier[0].Price := Num(2, Row, 4);
      M.InTier[1].BoundK := 128;
      M.InTier[1].Price := Num(3, Row, M.InTier[0].Price * K2);
      M.InTier[2].BoundK := 0;
      M.InTier[2].Price := Num(4, Row, M.InTier[1].Price * K3);
      M.OutTier[0].BoundK := 8;
      M.OutTier[0].Price := Num(5, Row, Num(2, Row, 4) * 3);
      M.OutTier[1].BoundK := 0;
      M.OutTier[1].Price := M.OutTier[0].Price;
      M.CachePrice := Num(6, Row, 0);
      M.OffPeak := EnsureRange(Num(7, Row, 1), 0.05, 1);
      M.FreeM := 0;
      M.DefaultScore := EnsureRange(Num(10, Row, 7.4), 4, 10);
      M.Active := True;
      FInp.Models[N] := M;
      FInp.Scores[N] := M.DefaultScore;
      FRawScore[N] := M.DefaultScore;
      Inc(N);
    end;

  FParsedCount := Min(N, LlmMaxModels);
end;

procedure TLlmPlanVclForm.DoPlan(Sender: TObject);
var
  Head, AlgoText: string;
  I, N: Integer;
  Q: Double;
begin
  { the button that generates the plan is the one people press first, so parse
    the paste box lazily instead of telling them to press another button }
  if (FParsedCount <= 0) and (Trim(FMemoPaste.Text) <> '') then
    DoParse(nil);
  if FParsedCount <= 0 then
    begin
      SetStatus('还没有模型：先解析一段清单');
      Exit;
    end;
  ReadGridIntoInput;
  if FParsedCount <= 0 then
    begin
      SetStatus('表格里没有有效模型（输入价必须 > 0）');
      Exit;
    end;
  ReadWeights;

  { scene weighting: every model's score becomes its quality in *this* user's
    domain mix, so the solver optimises the work the user actually does }
  N := FParsedCount;
  for I := 0 to N - 1 do
    begin
      Q := WeightedQuality(
        ModelDomains(FInp.Models[I].Name, FInp.Models[I].Vendor, FRawScore[I]),
        FWeights);
      FInp.Models[I].DefaultScore := EnsureRange(Q, 4, 10);
      FInp.Scores[I] := FInp.Models[I].DefaultScore;
    end;

  { the solver wants exactly LlmRoles slots; repeat the cheapest good model }
  if (N > 0) and (N < LlmRoles) then
    begin
      for I := N to LlmRoles - 1 do
        begin
          FInp.Models[I] := FInp.Models[I mod N];
          FInp.Scores[I] := FInp.Scores[I mod N] * 0.98;
          FInp.Models[I].Name := FInp.Models[I].Name + ' (复用)';
          FInp.Models[I].Active := True;
        end;
    end;

  FRes := ComputePlan(FInp);
  FHasPlan := FRes.Ok;

  Head := Format(
    '【0】数据来源与场景'#13#10 +
    '  · 粘贴行数 %d → 候选 %d → 接受 %d → 模型 %d 款（%.2f 平均置信）'#13#10 +
    '  · 表格模式 %s / %d 列 / 表头%s；单位 %s；货币 %s'#13#10 +
    '  · 场景：%s（工时 %d h/天 · 夜间份额 %.0f%% · 缓存命中 %.0f%%）'#13#10 +
    '  · 计价：入价阶梯按倍率 %.2f / %.2f 合成三档；缓存价按表内数值；夜间折扣按厂商空闲档'#13#10#13#10,
    [FStat.TotalLines, FStat.CandidateLines, FStat.AcceptedLines, N,
     FStat.MeanConfidence, FStat.Mode, FStat.Columns,
     IfThen(FStat.HeaderFound, '有', '无'), FStat.UnitText, FStat.CurrencyText,
     SceneNames[Ord(FScene)], FInp.WorkHours, FInp.NightShare * 100, FInp.CacheHit * 100,
     Param(StrToFloatDef(Trim(FEdK2.Text), 2), 2), Param(StrToFloatDef(Trim(FEdK3.Text), 4), 4)]);

  FReport := BuildPlan(FInp);
  { the engine prints a generic 24h table; the scenario knows better what this
    particular human should do, so the scene block goes first and the generic
    one stays as a fallback reference }
  FReport := Head +
    '【场景作息建议】'#13#10 +
    '  ' + SplitTimeline(SceneSchedule(FScene), 96) + #13#10 +
    '  为什么这样排：' + SceneNote(FScene) + #13#10#13#10 +
    FReport;
  FMemoReport.Text := FReport;

  FAlgo := BuildSavings(FInp, FRes, FWeights, FSav);
  AlgoText :=
    '════════  本次实际用到的算法（按数据流顺序）════════'#13#10 +
    ' 1. 文本规范化：全角→半角、去 markdown 强调符、统一换行、剥掉行内装饰'#13#10 +
    ' 2. 表结构推断：对  |  / Tab / 2+空格 / 逗号  四种分隔符打分'#13#10 +
    '      score = 0.55·列数众数覆盖率 + 0.30·列类型纯度 + 0.15·min(1, 列数/5)'#13#10 +
    '      阈值 0.45，且要求至少两列是数字列，否则退回逐行 inline 抽取'#13#10 +
    ' 3. 表头识别 + 列角色映射：关键词表 + 词面命中打分 → 名称/输入/输出/缓存/上下文/排名/评分'#13#10 +
    ' 4. 价格与单位归一：数字扫描 + 12 字符内量纲后缀'#13#10 +
    '      /1K→×1000   /1M→×1   /千→×1000   /万→×100   per token→×1e6   $/USD→×7.20'#13#10 +
    ' 5. 厂商识别：14 族关键词 + Jaro-Winkler 相似度（阈值 0.84），同句多厂商按出现位置消歧'#13#10 +
    ' 6. 质量先验：名称档位（pro/max 8.8、thinking/r1 8.4、turbo/plus 7.6、flash/mini 6.2）'#13#10 +
    '      + 0.55·ln(输入价/4) 限幅 ±1.2，无评分列时向中位收缩 0.85'#13#10 +
    ' 7. 置信度：logistic  σ(z) = 1/(1+e^-z)，z 由价格完整度、列映射命中、表结构一致度线性组合'#13#10 +
    ' 8. 工作负载拟合：提示长度 双成分对数正态混合 + EM 最大似然（60 轮 / 256 样本），输出长度单对数正态'#13#10 +
    ' 9. 期望成本：对拟合密度做 2×16 点数值积分，阶梯边界按真实穿越概率计价（不用均价×总量）'#13#10 +
    '10. 缓存模型：Zipf-Mandelbrot(s=1.2, q=0.8) 流行度 + 容量 64 的 LRU 栈 → 命中率'#13#10 +
    '11. 预算分配：NLopt / COBYLA 解  max Σ x_i/p_i  s.t. Σ q_i·x_i ≥ Q*,  x_夜间 ∈ [lo,hi]'#13#10 +
    '12. 场景加权：Q_i = Σ_d w_d · cap_{i,d} / Σ_d w_d   （w 来自场景，可手改；cap 是 8 域能力轮廓）'#13#10 +
    '13. 不确定性：300 次 bootstrap 重采样，给 P5/P50/P95 与"选中方案 vs 次优"的配对胜率'#13#10 +
    #13#10 +
    '════════  关键公式  ════════'#13#10 +
    ' 单请求成本  C = [ Σ_段 (t_i · p_i)·(1-h) + h·c + o·q ] × m_off'#13#10 +
    '                    t_i 段落 tokens，p_i 该段单价，h 缓存命中率，c 缓存价，o 输出 tokens，q 输出价，m_off 空闲折扣'#13#10 +
    ' 月成本      B = N_req · E[C],     N_req = 月 tokens / E[单请求 tokens]'#13#10 +
    ' 优化        min Σ x_i·p_i   ⇔   max Σ x_i / p_i ,  Σ x_i = 1'#13#10 +
    ' 质量约束    Σ x_i·Q_i ≥ Q*   （Q* = 0.92 · max_i Q_i）'#13#10 +
    ' 省钱率      save = 1 − B_plan / B_baseline'#13#10 +
    #13#10 + FAlgo + #13#10 +
    '════════  口径与边界（别把它当官方评测）════════'#13#10 +
    '  · 价格是粘贴那一刻的挂牌快照，阶梯边界/粒度/缓存价可在表格里逐行改；'#13#10 +
    '  · 能力分来自你粘的那张表 + 名称/价格先验，雷达图是"能力轮廓估计"，不是 benchmark；'#13#10 +
    '  · 场景权重是经验值（可改），它只决定"我更在意什么"，不预测你的真实分布；'#13#10 +
    '  · 夜间折扣按请求完成时间计费，跨点长任务要留余量。'#13#10;
  FMemoAlgo.Text := AlgoText;

  FCap[0].Caption := '计划单价';
  FSum[0].Caption := Format('%s 元 / 百万 tokens'#13#10'在 %d 款里排第 %d 便宜',
    [Money(FRes.PlanPrice), FRes.ActiveModels, FRes.Rank]);

  FCap[1].Caption := '场景与作息';
  FSum[1].Caption := Format('%s'#13#10'%d h/天 · 夜间 %.0f%% · 缓存 %.0f%%',
    [SceneNames[Ord(FScene)], FInp.WorkHours, FInp.NightShare * 100, FInp.CacheHit * 100]);

  FCap[2].Caption := '月账单与省下的钱';
  FSum[2].Caption := Format('本方案 %s 元/月'#13#10'比全用旗舰省 %.0f%%（%s 元/月）',
    [Money(FSav.PlanCost), FSav.SaveVsFlagship * 100,
     Money(FSav.FlagshipCost - FSav.PlanCost)]);

  FCap[3].Caption := '质量约束（场景加权）';
  FSum[3].Caption := Format('目标 %.2f · 达到 %.2f'#13#10'COBYLA 评估 %d 次',
    [FRes.QTarget, FRes.AchievedQ, FRes.Evals]);

  FCap[4].Caption := '缓存与阶梯';
  FSum[4].Caption := Format('Zipf 命中 %.0f%%，省 %.1f%%'#13#10'长请求占比 %.0f%%（超 128k 走高档）',
    [FRes.CacheZipf * 100, FRes.CacheSaving * 100, FRes.LongShare * 100]);

  FCap[5].Caption := '稳健性';
  FSum[5].Caption := Format('重采样 300 次，胜率 %.0f%%'#13#10'成本变异 CV %.2f',
    [FRes.BootWin * 100, FRes.CV]);

  FTabs.ActivePage := FShPlan;
  RenderCharts;
  RefreshChartCaptions;
  SetStatus(Format('计划已生成：%s 元/M · %s · 省 %.0f%% · 评估 %d 次',
    [Money(FRes.PlanPrice), SceneNames[Ord(FScene)], FSav.SaveVsFlagship * 100, FRes.Evals]));
end;

{ each chart page carries its own Chinese reading below the bitmap: the chart
  engine can only rasterise latin glyphs, so the interpretation lives here }
procedure TLlmPlanVclForm.RefreshChartCaptions;
var
  I, K: Integer;
  DomList, TopList: string;
begin
  if not FHasPlan then
    Exit;

  FLblChart[0].Caption := Format(
    '读法：横轴是单条提示的长度（4k→160k），纵轴是"元 / 百万 tokens"的实际单价。' +
    '曲线向上折的那一段就是阶梯跳档点 —— 方案把长提示压到夜间价与缓存档，所以同样长度比白天便宜。' +
    '本方案混合单价 %s 元/M（图中最低那条即夜间批量模型）。', [Money(FRes.PlanPrice)]);

  DomList := '';
  for I := 0 to LlmDomainCount - 1 do
    if FWeights[I] >= 0.12 then
      DomList := DomList + IfThen(DomList = '', '', '、') + LlmDomainNames[I];
  if DomList = '' then
    DomList := LlmDomainNames[0];

  FLblChart[1].Caption := Format(
    '读法：四根柱子是四档角色分到的月预算（元）。硬活给最强的模型，夜间批量给最便宜的模型，' +
    '份额由 COBYLA 在质量约束下求出来。场景「%s」的重点域：%s。',
    [SceneNames[Ord(FScene)], DomList]);

  TopList := '';
  for K := 0 to Min(2, LlmRoles - 1) do
    if FRes.Roles[K].Model >= 0 then
      TopList := TopList + IfThen(TopList = '', '', '、') +
        ShortName(FInp.Models[FRes.Roles[K].Model].Name);
  FLblChart[2].Caption := Format(
    '读法：指数 = 场景加权评分^1.5 ÷ 期望单价，100 分是最划算的那款。' +
    '指数越高说明"同样的钱买到更多你真正需要的能力"。方案实际启用：%s。', [TopList]);

  FLblChart[3].Caption :=
    '读法：黄色是"你要的"（场景权重归一化到 0-10，尖角就是你最在意的域），' +
    '另外三条是模型的能力轮廓。为了看清差别，模型的能力分按 (分-4)/6×10 放大到整圈 —— ' +
    '越靠外代表这一域越强。八轴依次是：通用问答 / 文案办公 / 代码工程 / 长文研究 / 图像多模态 / 视频影视 / 陪伴角色 / 数学推理。';

  FLblChart[4].Caption := Format(
    '读法：300 次 bootstrap 重采样的单次请求成本直方图，两条竖线是 P5 与 P95。' +
    '区间越窄说明方案越不挑输入长度：本次 P5/P50/P95 = %s / %s / %s 元。',
    [FormatFloat('0.000', FRes.BootP05), FormatFloat('0.000', FRes.BootP50),
     FormatFloat('0.000', FRes.BootP95)]);
end;

procedure TLlmPlanVclForm.DoTabChange(Sender: TObject);
var
  I: Integer;
begin
  for I := 0 to 4 do
    if FTabs.ActivePage = FShChart[I] then
      begin
        LayoutCharts;
        RenderCharts;
        Exit;
      end;
end;

procedure TLlmPlanVclForm.DoResize(Sender: TObject);
var
  I: Integer;
begin
  for I := 0 to 4 do
    if FTabs.ActivePage = FShChart[I] then
      begin
        FTimer.Enabled := True;
        Exit;
      end;
end;

procedure TLlmPlanVclForm.DoTimer(Sender: TObject);
begin
  FTimer.Enabled := False;
  LayoutCharts;
  RenderCharts;
end;

{ ------------------------------------------------------------------- charts }

procedure TLlmPlanVclForm.MakeChartBase(const Chart: TChart);
begin
  Chart.ApplyTheme('midnight');
  Chart.ShowTitle := True;
  Chart.ShowSubTitle := False;
  Chart.Padding := 10;
  Chart.RangePadding := 0.05;
  Chart.ShowAxes := True;
  Chart.Legend.Position := clpInsideTopRight;
  Chart.XAxis.TickCount := 6;
  Chart.YAxis.TickCount := 4;
  Chart.Theme.TitleFontSize := 16.0;
  Chart.Theme.SubtitleFontSize := 12.0;
  Chart.Theme.TickFontSize := 12.0;
  Chart.Theme.AxisTitleFontSize := 12.0;
  Chart.Theme.LegendFontSize := 12.0;
  Chart.Theme.FontSize := 12.0;
  Chart.Theme.ChartBackground := ChartColorHex('#121C28');
  Chart.Theme.PlotBackground := ChartColorHex('#121C28');
  Chart.Theme.FrameColor := ChartColorHex('#25344A');
  Chart.Theme.AxisColor := ChartColorHex('#3A4A66');
  Chart.Theme.GridColor := ChartColorHex('#1C2740');
  Chart.Theme.ZeroLineColor := ChartColorHex('#1C2740');
  Chart.Theme.TextColor := ChartColorHex('#E9F0F8');
  Chart.Theme.TitleColor := ChartColorHex('#E9F0F8');
  Chart.Theme.SubtitleColor := ChartColorHex('#93A6BC');
  Chart.Theme.AxisTitleColor := ChartColorHex('#93A6BC');
  Chart.Theme.TickLabelColor := ChartColorHex('#A7B6CE');
  Chart.Theme.LegendBackground := ChartColorHex('#16222F');
  Chart.Theme.LegendFrame := ChartColorHex('#25344A');
end;

procedure TLlmPlanVclForm.BuildTierChart(const Chart: TChart);
const
  Buckets: array [0 .. 6] of Double = (4, 8, 16, 32, 64, 128, 160);
var
  I, K, Idx, Picked: Integer;
  Colors: array [0 .. 2] of string;
  Models: array [0 .. 2] of Integer;
  InK, YVal: Double;
  Cache: Double;
begin
  Colors[0] := '#48B8FF';
  Colors[1] := '#3BD99A';
  Colors[2] := '#F3B44C';
  for K := 0 to 2 do
    Models[K] := -1;
  Picked := 0;
  for I := 0 to LlmRoles - 1 do
    if (Picked <= 2) and (FRes.Roles[I].Model >= 0) then
      begin
        Idx := FRes.Roles[I].Model;
        if (Models[0] <> Idx) and (Models[1] <> Idx) and (Models[2] <> Idx) then
          begin
            Models[Picked] := Idx;
            Inc(Picked);
          end;
      end;
  if Picked = 0 then
    Exit;

  Chart.Title := '阶梯价 · 元每百万 tokens';
  Chart.Data.AddColumn('len');
  for I := 0 to 6 do
    Chart.Data.AddColumn('m' + IntToStr(I));
  for I := 0 to 6 do
    begin
      Chart.Data.AddRow;
      Chart.Data.SetText('len', I, FormatFloat('0', Buckets[I]) + 'k');
      for K := 0 to 2 do
        begin
          Idx := Models[K];
          if Idx < 0 then
            begin
              Chart.Data.SetNumber('m' + IntToStr(K), I, 0);
              Continue;
            end;
          InK := Buckets[I];
          Cache := FInp.CacheHit;
          YVal := RequestCost(FInp.Models[Idx], InK, FRes.MeanOutK, Cache, 1) /
            Max((InK + FRes.MeanOutK) * 1000, 1) * 1000000;
          if Idx = FRes.Roles[2].Model then
            YVal := RequestCost(FInp.Models[Idx], InK, FRes.MeanOutK, Cache,
              FInp.Models[Idx].OffPeak) / Max((InK + FRes.MeanOutK) * 1000, 1) * 1000000;
          Chart.Data.SetNumber('m' + IntToStr(K), I, YVal);
        end;
    end;
  for K := 0 to 2 do
    if Models[K] >= 0 then
      Chart.AddSeries('line', 'len', 'm' + IntToStr(K),
        Format('name=%s;color=%s;linewidth=1.6;marker=circle;markersize=2.2',
          [ShortName(FInp.Models[Models[K]].Name), Colors[K]]));
end;

procedure TLlmPlanVclForm.BuildAllocChart(const Chart: TChart);
const
  RoleName: array [0 .. LlmRoles - 1] of string = ('硬活', '日间主力', '夜间批量', '轻活');
var
  I: Integer;
begin
  Chart.Title := '四档角色的月预算（元）';
  Chart.Data.AddColumn('role');
  Chart.Data.AddColumn('budget');
  for I := 0 to LlmRoles - 1 do
    begin
      Chart.Data.AddRow;
      Chart.Data.SetText('role', I,
        Format('%s %.0f%%', [RoleName[I], FRes.Roles[I].Share * 100]));
      Chart.Data.SetNumber('budget', I, FRes.Roles[I].Budget);
    end;
  Chart.AddSeries('bar', 'role', 'budget',
    'name=月预算 元;color=#48B8FF;barwidth=0.46;barborder=true');
end;

procedure TLlmPlanVclForm.BuildValueChart(const Chart: TChart);
var
  I, N: Integer;
  V, Best: Double;
  Vals: array of Double;
begin
  Chart.Title := '性价比排行 · 100 = 最划算';
  Chart.Data.AddColumn('model');
  Chart.Data.AddColumn('value');
  N := Min(FParsedCount, LlmMaxModels);
  SetLength(Vals, Max(N, 1));
  Best := 0;
  for I := 0 to N - 1 do
    begin
      V := Power(Max(FInp.Scores[I], 4), 1.5) /
        Max(EffectivePriceM(FInp, I, FInp.CacheHit, 1), 1E-6);
      Vals[I] := V;
      if V > Best then
        Best := V;
    end;
  if Best <= 0 then
    Best := 1;
  for I := 0 to N - 1 do
    begin
      Chart.Data.AddRow;
      Chart.Data.SetText('model', I, ShortName(FInp.Models[I].Name));
      Chart.Data.SetNumber('value', I, Vals[I] / Best * 100);
    end;
  Chart.AddSeries('bar', 'model', 'value',
    'name=性价比指数;color=#3BD99A;barwidth=0.55;barborder=true');
  if N > 6 then
    Chart.Theme.TickFontSize := 8.0;
end;

procedure TLlmPlanVclForm.BuildRadarChart(const Chart: TChart);
var
  I, K, Picked, Idx: Integer;
  Models: array [0 .. 2] of Integer;
  Colors: array [0 .. 3] of string;
  Prof: TLlmDomainArray;
  MaxW, W, V, BestQ: Double;
  ColName: string;
  Used: Boolean;
  D: Integer;
begin
  Colors[0] := '#FFD166';
  Colors[1] := '#48B8FF';
  Colors[2] := '#3BD99A';
  Colors[3] := '#F368A0';

  { the three highest scene-weighted models share the frame with the user's
    own demand polygon }
  for K := 0 to 2 do
    Models[K] := -1;
  Picked := 0;
  while Picked <= 2 do
    begin
      Idx := -1;
      BestQ := -1;
      for I := 0 to LlmMaxModels - 1 do
        if FInp.Models[I].Active then
          begin
            Used := False;
            for D := 0 to 2 do
              if Models[D] = I then
                Used := True;
            if Used then
              Continue;
            V := ModelWeightedQuality(FInp.Models[I], FWeights);
            if V > BestQ then
              begin
                BestQ := V;
                Idx := I;
              end;
          end;
      if Idx < 0 then
        Break;
      Models[Picked] := Idx;
      Inc(Picked);
    end;

  Chart.Title := '能力多边形 · 你的需求 vs 模型';
  Chart.Data.AddColumn('dim');
  Chart.Data.AddColumn('u');

  MaxW := 0;
  for I := 0 to LlmDomainCount - 1 do
    if FWeights[I] > MaxW then
      MaxW := FWeights[I];
  if MaxW <= 0 then
    MaxW := 1;

  for K := 0 to 2 do
    if Models[K] >= 0 then
      Chart.Data.AddColumn('m' + IntToStr(K));

  for I := 0 to LlmDomainCount - 1 do
    begin
      Chart.Data.AddRow;
      Chart.Data.SetText('dim', I, LlmDomainNames[I]);
      { keep the polygon just inside the outer ring: at full radius the marker
        lands on top of the axis label (代码工程 was unreadable) }
      W := FWeights[I] / MaxW * 9.3;
      Chart.Data.SetNumber('u', I, W);
      for K := 0 to 2 do
        begin
          if Models[K] < 0 then
            Continue;
          Prof := ModelDomains(FInp.Models[Models[K]].Name,
            FInp.Models[Models[K]].Vendor, FRawScore[Models[K]]);
          { model profiles live in a narrow 4..10 band, so they would all sit on
            top of each other on a 0..10 ring; stretch that band over the full
            radius, the caption says so }
          V := EnsureRange((Prof[I] - 4) / 6 * 10, 0, 9.3);
          Chart.Data.SetNumber('m' + IntToStr(K), I, V);
        end;
    end;

  Chart.AddSeries('radar', 'dim', 'u',
    'name=你的需求;color=#FFD166;linewidth=2.4;fillalpha=0.10;rings=4;max=10;markersize=3');
  for K := 0 to 2 do
    if Models[K] >= 0 then
      begin
        ColName := 'm' + IntToStr(K);
        Chart.AddSeries('radar', 'dim', ColName,
          Format('name=%s;color=%s;linewidth=1.6;fillalpha=0.06;rings=4;max=10;markersize=2.4',
            [ShortName(FInp.Models[Models[K]].Name), Colors[K + 1]]));
      end;
  Chart.Theme.TickFontSize := 11.0;
  Chart.Theme.LegendFontSize := 11.0;
end;

procedure TLlmPlanVclForm.BuildBootChart(const Chart: TChart);
var
  I: Integer;
begin
  Chart.Title := '单次成本分布（300 次重采样）';
  Chart.Data.AddColumn('sample');
  Chart.Data.AddColumn('cost');
  for I := 0 to High(FRes.Bootstrap) do
    begin
      Chart.Data.AddRow;
      Chart.Data.SetNumber('sample', I, I);
      Chart.Data.SetNumber('cost', I, FRes.Bootstrap[I]);
    end;
  Chart.AddSeries('histogram', 'sample', 'cost',
    'name=重采样次数;bins=auto;barwidth=0.92;barborder=true;color=#B79CFF');
  Chart.AddReferenceLine(FRes.BootP05, cadVertical, 'P5', ChartColorHex('#F3B44C'));
  Chart.AddReferenceLine(FRes.BootP95, cadVertical, 'P95', ChartColorHex('#FF6B6B'));
end;

{ rough advance width for the chart engine's bitmap font: CJK is square, latin
  roughly 0.6 em.  Good enough to shrink a title that would otherwise run off
  the canvas or get squeezed into overlapping glyphs }
function EstimateTextWidth(const S: string; const Size: Double): Double;
var
  I: Integer;
  C: Char;
begin
  Result := 0;
  for I := 1 to Length(S) do
    begin
      C := S[I];
      if Ord(C) > 127 then
        Result := Result + Size * 1.02
      else if C = ' ' then
        Result := Result + Size * 0.34
      else
        Result := Result + Size * 0.60;
    end;
end;

procedure TLlmPlanVclForm.FitTitleSize(const Chart: TChart; const W: Integer);
var
  Sz: Double;
begin
  if Chart.Title = '' then
    Exit;
  Sz := Chart.Theme.TitleFontSize;
  while (Sz > 10) and (EstimateTextWidth(Chart.Title, Sz) > W * 0.88) do
    Sz := Sz - 1;
  Chart.Theme.TitleFontSize := Sz;
end;

procedure TLlmPlanVclForm.RenderChart(const Kind, W, H: Integer; const Img: TImage);var
  C: TLearnCanvas;
  Bmp: TBitmap;
  Chart: TChart;
  Frame: TRectV2;
  Ok: Boolean;
begin
  if (W < 40) or (H < 40) then
    Exit;
  C := TLearnCanvas.Create;
  Bmp := TBitmap.Create;
  Chart := TChart.Create;
  try
    { the engine draws text with its own raster font: with a font file
      (MemoryRasterFont.zFont) next to the exe it renders CJK too, so no GDI
      fallback is needed and the chart labels can stay in Chinese }
    C.NativeText := False;
    C.SetSize(W, H, $FF121C28);
    Frame := MakeRectV2(2, 2, W - 2, H - 2);
    MakeChartBase(Chart);
    case Kind of
      1: BuildTierChart(Chart);
      2: BuildAllocChart(Chart);
      3: BuildValueChart(Chart);
      4: BuildRadarChart(Chart);
    else
      BuildBootChart(Chart);
    end;
    FitTitleSize(Chart, W);
    Ok := Chart.Render(C.Engine, Frame, ccmScreen);
    C.Flush;
    MemoryBitmapToBitmap(C.Raster, Bmp);
    Img.Picture.Assign(Bmp);
    if not Ok then
      SetStatus('图表渲染告警：' + Chart.LastError);
  finally
    Chart.Free;
    Bmp.Free;
    C.Free;
  end;
end;

procedure TLlmPlanVclForm.RenderCharts;
var
  I: Integer;
begin
  if not FHasPlan then
    Exit;
  for I := 0 to 4 do
    RenderChart(I + 1, Max(80, FImg[I].Width), Max(80, FImg[I].Height), FImg[I]);
end;

function PrintWindow(hWnd: HWND; hdcBlt: HDC; nFlags: UINT): BOOL; stdcall;
  external 'user32.dll' name 'PrintWindow';

{ -------------------------------------------------------------------- shots }
function TLlmPlanVclForm.CaptureForm: TBitmap;
var
  DC: HDC;
begin
  Result := TBitmap.Create;
  Result.Width := ClientWidth;
  Result.Height := ClientHeight;
  { PrintWindow asks the form to render itself, so controls that never got a
    WM_PAINT (a --selftest run has no message loop yet) still show up in the
    exported png; plain BitBlt from the window DC leaves them blank }
  if not PrintWindow(Handle, Result.Canvas.Handle, 2) then
    begin
      DC := GetDC(Handle);
      try
        BitBlt(Result.Canvas.Handle, 0, 0, ClientWidth, ClientHeight, DC, 0, 0, SRCCOPY);
      finally
        ReleaseDC(Handle, DC);
      end;
    end;
end;

procedure TLlmPlanVclForm.DoShots(Sender: TObject);
var
  Dir: string;
  I: Integer;
  Png: TPngImage;
  Shot: TBitmap;
begin
  { charts and the report go beside the executable, no per-demo folder }
  Dir := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0)));
  if FHasPlan then
    begin
      RenderCharts;
      for I := 0 to 4 do
        if Assigned(FImg[I].Picture.Bitmap) then
          begin
            Png := TPngImage.Create;
            Shot := TBitmap.Create;
            try
              Shot.Assign(FImg[I].Picture.Bitmap);
              Png.Assign(Shot);
              Png.SaveToFile(Dir + ChangeFileExt(ExtractFileName(ParamStr(0)), '') + '_chart' + IntToStr(I + 1) + '.png');
            finally
              Png.Free;
              Shot.Free;
            end;
          end;
    end;
  if FReport <> '' then
    with TStringList.Create do
      try
        Text := FReport;
        SaveToFile(Dir + '\plan.txt', TEncoding.UTF8);
      finally
        Free;
      end;
  if FAlgo <> '' then
    with TStringList.Create do
      try
        Text := FMemoAlgo.Text;
        SaveToFile(Dir + '\algo.txt', TEncoding.UTF8);
      finally
        Free;
      end;
  if FMemoLog.Lines.Count > 0 then
    FMemoLog.Lines.SaveToFile(Dir + '\parse.txt', TEncoding.UTF8);
  with TStringList.Create do
    try
      Text := PromptTemplate;
      SaveToFile(Dir + '\prompt.txt', TEncoding.UTF8);
    finally
      Free;
    end;
  Repaint;
  Application.ProcessMessages;
  Sleep(150);
  Application.ProcessMessages;
  Shot := CaptureForm;
  try
    with TPngImage.Create do
      try
        Assign(Shot);
        SaveToFile(Dir + '\window.png');
      finally
        Free;
      end;
  finally
    Shot.Free;
  end;
  SetStatus('已导出：' + Dir +
    '（chart1-5.png / plan.txt / algo.txt / parse.txt / prompt.txt / window.png）');
end;

{ ---------------------------------------------------------------- selftest }

procedure TLlmPlanVclForm.SaveWindowShot(const FileName: string);
var
  Shot: TBitmap;
  Png: TPngImage;
begin
  Shot := CaptureForm;
  try
    Png := TPngImage.Create;
    try
      Png.Assign(Shot);
      Png.SaveToFile(FileName);
    finally
      Png.Free;
    end;
  finally
    Shot.Free;
  end;
end;

procedure TLlmPlanVclForm.RunSelfTest;
var
  Log, Checks: TStringList;
  Dir: string;
  I: Integer;
begin
  { charts and the report go beside the executable, no per-demo folder }
  Dir := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0)));
  Checks := TStringList.Create;
  Log := TStringList.Create;
  try
    FMemoPaste.Text := GlobalSampleText;
    ApplyScene(usCodingSolo);
    DoParse(nil);
    Checks.Add('parse_mode=' + FStat.Mode);
    Checks.Add('parse_header=' + BoolToStr(FStat.HeaderFound, True));
    Checks.Add('parse_models=' + IntToStr(FParsedCount));
    Checks.Add('parse_conf=' + FormatFloat('0.000', FStat.MeanConfidence));
    DoPlan(nil);
    Checks.Add('scene=' + SceneNames[Ord(FScene)]);
    Checks.Add('weights=' + FormatFloat('0.00', FWeights[2]) + '/' +
      FormatFloat('0.00', FWeights[6]));
    Checks.Add('plan_price=' + FormatFloat('0.00', FRes.PlanPrice));
    Checks.Add('rank=' + IntToStr(FRes.Rank));
    Checks.Add('evals=' + IntToStr(FRes.Evals));
    Checks.Add('achieved=' + FormatFloat('0.000', FRes.AchievedQ));
    Checks.Add('boot=' + FormatFloat('0.000', FRes.BootP05) + '/' +
      FormatFloat('0.000', FRes.BootP50) + '/' + FormatFloat('0.000', FRes.BootP95));
    Checks.Add('mean_in=' + FormatFloat('0.00', FRes.MeanInK));
    Checks.Add('mean_out=' + FormatFloat('0.00', FRes.MeanOutK));
    Checks.Add('tok_day=' + FormatFloat('0', FRes.TokDay));
    Checks.Add('rc_mean=' + Format('%.4f', [RequestCost(FInp.Models[FSav.FlagshipIdx], FRes.MeanInK, FRes.MeanOutK, 0, 1.0)]));
    Checks.Add('flag_price=' + FormatFloat('0.00', EffectivePriceM(FInp, FSav.FlagshipIdx, 0, 1.0)));
    Checks.Add('demand_k=' + FormatFloat('0', FSav.DemandK));
    Checks.Add('demand_cost=' + FormatFloat('0.00', FSav.DemandCost));
    Checks.Add('demand_save=' + FormatFloat('0.0', FSav.DemandSave * 100));
    Checks.Add('flag_cost=' + FormatFloat('0.00', FSav.FlagshipCost));
    Checks.Add('cost_month=' + FormatFloat('0.00', FSav.PlanCost));
    Checks.Add('save_pct=' + FormatFloat('0.0', FSav.SaveVsFlagship * 100));
    Checks.Add('radar=' + IntToStr(FImg[3].Picture.Width) + 'x' + IntToStr(FImg[3].Picture.Height));
    Checks.Add('result=' + IfThen(FRes.Ok and FSav.Ok, 'PASS', 'FAIL'));

    { every scenario must solve on the same paste: record plan price, achieved
      quality and the hours the scene assumes, then return to the main scene }
    for I := 0 to SceneCount - 1 do
      begin
        ApplyScene(TUseScene(I));
        DoPlan(nil);
        Checks.Add(Format('scene%d=%s|price=%s|q=%s|h=%d|save=%s',
          [I, SceneNames[I], FormatFloat('0.00', FRes.PlanPrice),
           FormatFloat('0.00', FRes.AchievedQ), FInp.WorkHours,
           FormatFloat('0.0', FSav.SaveVsFlagship * 100)]));
      end;
    ApplyScene(usCodingSolo);
    DoPlan(nil);

    LayoutCharts;
    RenderCharts;
    { write the five chart pages and the prompt so a headless run produces the
      same artifacts as the export button }
    DoShots(nil);
    Log.AddStrings(FMemoLog.Lines);
    Log.SaveToFile(Dir + '\parse.txt', TEncoding.UTF8);
    FMemoReport.Lines.SaveToFile(Dir + '\plan.txt', TEncoding.UTF8);
    FMemoAlgo.Lines.SaveToFile(Dir + '\algo.txt', TEncoding.UTF8);
    Checks.SaveToFile(Dir + '\selftest.txt', TEncoding.UTF8);
  finally
    Log.Free;
    Checks.Free;
  end;
end;

procedure TLlmPlanVclForm.ShowPage(const Index: Integer);
begin
  if FTabs = nil then
    Exit;
  if (Index >= 0) and (Index < FTabs.PageCount) then
    FTabs.ActivePageIndex := Index;
end;

procedure TLlmPlanVclForm.AutoPlan;
begin
  DoSample(nil);
  DoPlan(nil);
end;

{ walks every control and reports the ones whose box is smaller than the text it
  has to hold: the numeric half of the visual check, so a clipped label shows up
  even when nobody is looking at the screen }
procedure TLlmPlanVclForm.DumpUiTree(const FileName: string);
var
  T: TStringList;
  I, WNeed: Integer;

  function FontOf(const C: TControl): TFont;
  begin
    Result := nil;
    if C is TLabel then
      Result := TLabel(C).Font
    else if C is TPanel then
      Result := TPanel(C).Font;
  end;

  procedure Walk(const C: TControl; const Depth: Integer);
  var
    K, Need, Sz: Integer;
    Pad, Flag, Cap: string;
  begin
    Pad := StringOfChar(' ', Depth * 2);
    Cap := '';
    Flag := '';
    Sz := 0;
    if FontOf(C) <> nil then
      Sz := FontOf(C).Size;
    if C is TLabel then
      begin
        Cap := TLabel(C).Caption;
        Need := WrapNeeded(TLabel(C).Font, Cap, C.Width);
        if (Cap <> '') and (Need > C.Height + 1) then
          Flag := Flag + ' CLIP-H(' + IntToStr(Need) + ')';
      end
    else if C is TPanel then
      begin
        Cap := TPanel(C).Caption;
        if (Cap <> '') and (LineWidth(TPanel(C).Font, Cap) > C.Width - 6) then
          Flag := Flag + ' CLIP-W';
      end
    else if C is TTabSheet then
      Cap := TTabSheet(C).Caption
    else if C is TCustomMemo then
      begin
        if TCustomMemo(C).Lines.Count > 0 then
          begin
            Cap := Format('memo n=%d %s', [TCustomMemo(C).Lines.Count,
              Copy(TCustomMemo(C).Lines[0], 1, 36)]);
          end;



      end
    else if C is TCustomEdit then
      Cap := TCustomEdit(C).Text;

    T.Add(Format('%s%-14s %5d,%-4d %5dx%-5d f%-3d%s | %s',
      [Pad, C.ClassName, C.Left, C.Top, C.Width, C.Height, Sz, Flag, Cap]));

    if C is TWinControl then
      for K := 0 to TWinControl(C).ControlCount - 1 do
        Walk(TWinControl(C).Controls[K], Depth + 1);
  end;

  procedure CheckBoxes(W: TWinControl);
  var
    A, B: TControl;
    K, J: Integer;
    R: TRect;
  begin
    for K := 0 to W.ControlCount - 1 do
      begin
        A := W.Controls[K];
        if not A.Visible then
          Continue;
        if (A.Left < 0) or (A.Top < 0) or
           (A.Left + A.Width > W.ClientWidth + 1) or
           (A.Top + A.Height > W.ClientHeight + 1) then
          T.Add(Format('# OUTSIDE %s.%s %d,%d %dx%d in client %dx%d',
            [W.ClassName, A.ClassName, A.Left, A.Top, A.Width, A.Height,
             W.ClientWidth, W.ClientHeight]));
        if A is TWinControl then
          CheckBoxes(TWinControl(A));
      end;
    for K := 0 to W.ControlCount - 2 do
      for J := K + 1 to W.ControlCount - 1 do
        begin
          A := W.Controls[K];
          B := W.Controls[J];
          if not (A.Visible and B.Visible) then
            Continue;
          R := A.BoundsRect;
          if IntersectRect(R, R, B.BoundsRect) then
            T.Add(Format('# OVERLAP %s with %s at %d,%d',
              [A.ClassName, B.ClassName, A.Left, A.Top]));
        end;
  end;

begin
  T := TStringList.Create;
  try
    T.Add('# ui audit · flag = the box cannot hold the text');
    Walk(Self, 0);
    CheckBoxes(Self);
    if FTabs <> nil then
      begin
        WNeed := 0;
        for I := 0 to FTabs.PageCount - 1 do
          WNeed := WNeed + LineWidth(FTabs.Font, FTabs.Pages[I].Caption) + 40;
        T.Add(Format('# tab strip needs about %d px for %d tabs, control is %d px',
          [WNeed, FTabs.PageCount, FTabs.Width]));
      end;
    T.SaveToFile(FileName, TEncoding.UTF8);
  finally
    T.Free;
  end;
end;
end.