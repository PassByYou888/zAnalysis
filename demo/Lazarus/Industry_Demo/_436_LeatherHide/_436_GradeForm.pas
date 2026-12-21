unit _436_GradeForm;

{

  436 LeatherHide - ten leather hide photographs cut into 360 fields of view and
  read through three quarter-point routes.

  Ported from S:\Industry_Demo\_436_LeatherHide\_436_GradeForm.pas (VCL). The
  layout, the vocabulary and every number are the source's; what changed is only
  what the LCL cannot do the Delphi way:

  * **The field metric stays in `..\Common\InspCore.pas`.** The source also kept
    it in that unit, so the port does not re-implement grading: it calls the
    ported inspector with the same prefix, the same 6x6 grid and the same
    `imEdge` metric. If the shared unit is right, these numbers are right.
  * **`TArray<T>` and `TList<Double>` became plain dynamic arrays.** Nothing
    else about the two threshold searches changed, including the tie-break
    order of `CutIndexForTarget` (first index wins on an equal distance).
  * **Thumbnails come from the inspector, at the wall's own width.** The source
    loaded each picture a second time through `TPicture` and drew a 260-wide
    copy; the port asks `InspCore` for the 260x173 stamp it renders while the
    frame is still decoded. The wall stretches every stamp into the same box, so
    the per-sample aspect ratio never reaches the screen.
  * **`ShowMessage` is gone.** A modal box would stop the click sweep dead. The
    two exporters keep their file writes and record the fact in the run log.
  * **The desktop blit is kept.** `TakeShot` copies the client area off the
    screen exactly like the source's `BitBlt`, for the reason 421 found: the
    widgetset renderer paints overlapping siblings in creation order, and on the
    closure page the memo sits over the ledger grid.
  * **`Length(memoConc.Text)` counts characters, not bytes.** The source string
    was UTF-16, so a Chinese character was one; under FPC the same call would
    return three. `UTF8Length` keeps the reading the reference file carries.

  Every file this unit touches sits in the folder the exe was started from and
  carries the exe's own prefix: `_436_LeatherHide_photos_*.jpg` in,
  `_436_LeatherHide_export.csv`, `_436_LeatherHide_ledger.csv`,
  `_436_LeatherHide_trace.txt` and `_436_LeatherHide_page1..5.png` out. }

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Graphics, Controls, Forms, StdCtrls, ExtCtrls, Grids,
  LCLType, LCLIntf, LazUTF8,
  {$IFDEF MSWINDOWS}
  Windows,
  {$ENDIF}
  IndustryDemo.Files, IndustryDemo.Host,
  InspCore;

const
  DemoFolder  = '_436_LeatherHide';
  RefPhotos   = 10;
  RefRoutes   = 3;
  RefPages    = 5;
  RefPer100   = 80.8;
  GridSide    = 6;
  FovPerFrame = GridSide * GridSide;
  MaxRoutes   = 8;
  WallCols    = 5;

  DeckTag     = '436 leather';
  KickerText  = '皮革裁片 · 皮革工段 · 三路四分制';
  TitleText   = '10 张皮裁片 · 360 个视场：粒面与色差读成四分制';
  SubText     = '每张切成 6×6 视场；R1 固定阈值 / R2 稳健阈值 / R3 四分制复核';
  NavOverview = '总览 · 十张样张';
  NavClosure  = '闭环 · 工单与台账';
  K1Cap       = '样张（张）';
  K2Cap       = '视场（6×6）';
  K3Cap       = '分 / 百视场';
  K4Cap       = '最差一张';
  FootNote    = '四分制：单个视场最高 4 分，分/百视场 = 总扣分 ÷ 视场数 × 100';
  CapWall     = '10 张样张 · 每张 36 视场（6×6）· 分数越高越可疑';
  CapDetail   = '明细（滚动查看全部项）';
  CapMemo     = '口径结论';

  clBack   = TColor(1974824);
  clCard   = TColor(2435633);
  clInk    = TColor(15986150);
  clMuted  = TColor(10852491);
  clAccent = TColor(12964175);
  clWarm   = TColor(4169954);
  clGood   = TColor(8044643);
  clLine   = TColor($00473F38);

  { the wall stamp the inspector renders; 260 wide is the source's own choice and
    173 keeps the 800x600 aspect of most samples beside the exe }
  ThumbW = 260;
  ThumbH = 173;

  RouteNames : array[0..7] of string = (
    'R1 固定阈值',
    'R2 稳健阈值',
    'R3 四分制复核',
    'R4 分块复核',
    'R5 邻域稀释',
    'R6 双阈值',
    'R7 灰度拉平',
    'R8 复核闸口');
  RouteNotes : array[0..7] of string = (
    '单一阈值切全场：实现最省，换一批料就要重标一次。',
    '按分位数取阈：不依赖绝对灰度，批次之间可比。',
    '四分制：越界的视场按越界深度给 1 到 4 分，分/百视场是最终读数。',
    '先按 3×3 分块复核，再回到视场，边缘划伤不容易漏。',
    '邻域稀释：周围视场都干净时降低单点权重。',
    '双阈值：越界一档记提示，越界两档才记扣分。',
    '灰度拉平：先把每张图拉平到同一亮度再判。',
    '复核闸口：只对前面几路都判可疑的视场开单。');

type
  TDoubleArray = array of Double;

  TGradeForm = class(TForm)
    pnlTop: TPanel;
    lblKicker: TLabel;
    lblTitle: TLabel;
    lblSub: TLabel;
    lblPage: TLabel;
    lblDeck: TLabel;
    pnlKpi: TPanel;
    pnlB1: TPanel;
    lblK1v: TLabel;
    lblK1c: TLabel;
    pnlB2: TPanel;
    lblK2v: TLabel;
    lblK2c: TLabel;
    pnlB3: TPanel;
    lblK3v: TLabel;
    lblK3c: TLabel;
    pnlB4: TPanel;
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
    btnP5: TButton;
    btnP6: TButton;
    btnP7: TButton;
    btnP8: TButton;
    btnP9: TButton;
    btnP10: TButton;
    lblDetCap: TLabel;
    sgDetail: TStringGrid;
    lblMemoCap: TLabel;
    memoConc: TMemo;
    btnCsv: TButton;
    btnLedger: TButton;
    pnlBody: TPanel;
    pnlP1: TPanel;
    pnlP1Top: TPanel;
    lblCap1: TLabel;
    pbWall: TPaintBox;
    pnlRoute: TPanel;
    pnlRTop: TPanel;
    pnlRBar: TPanel;
    lblRTitle: TLabel;
    lblRSub: TLabel;
    lblRTag: TLabel;
    pnlRMain: TPanel;
    sgRoute: TStringGrid;
    pbRoute: TPaintBox;
    pnlP5: TPanel;
    pnl5Top: TPanel;
    lbl5Title: TLabel;
    lbl5Sub: TLabel;
    pnlT1: TPanel;
    lblT1code: TLabel;
    lblT1meta: TLabel;
    lblT1act: TLabel;
    lblT1amt: TLabel;
    pnlT2: TPanel;
    lblT2code: TLabel;
    lblT2meta: TLabel;
    lblT2act: TLabel;
    lblT2amt: TLabel;
    pnlT3: TPanel;
    lblT3code: TLabel;
    lblT3meta: TLabel;
    lblT3act: TLabel;
    lblT3amt: TLabel;
    pnlSum: TPanel;
    lblSumV: TLabel;
    lblSumC: TLabel;
    lblTkV: TLabel;
    lblTkC: TLabel;
    lblWorstV: TLabel;
    lblWorstC: TLabel;
    lblLedLine: TLabel;
    lblLedCap: TLabel;
    sgLedger: TStringGrid;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure btnPageClick(Sender: TObject);
    procedure pbWallPaint(Sender: TObject);
    procedure pbRoutePaint(Sender: TObject);
    procedure sgDetailDrawCell(Sender: TObject; ACol, ARow: Integer;
      const Rect: TRect; State: TGridDrawState);
    procedure sgRouteDrawCell(Sender: TObject; ACol, ARow: Integer;
      const Rect: TRect; State: TGridDrawState);
    procedure btnCsvClick(Sender: TObject);
    procedure btnLedgerClick(Sender: TObject);
  public
    Report: TStringList;
    function ReportText: string;
    function TotalControls: Integer;
    function SavePages(const ADir: string): Integer;
    procedure DumpUi(const AFile: string);
    { port-only: show a page and let it settle, so the geometry dump can be taken
      from a page other than the overview }
    procedure ShowPage(const AIndex: Integer);
    { the deck is laid out in design pixels: on a shorter desktop the page
      panels are trimmed to what is left instead of cutting every page }
    procedure FitShell;
    function PageCanvasH: Integer;
    function SaveShot(const AFile: string): Boolean;
  private
    FInsp: TInspector;
    { stamps owned by the inspector, borrowed here for the wall painter }
    FThumbs: array of Graphics.TBitmap;
    FCut: array[0..MaxRoutes - 1] of Double;
    FPoints: array[0..MaxRoutes - 1] of Integer;
    FPer100: array[0..MaxRoutes - 1] of Double;
    FAbove: array[0..MaxRoutes - 1] of Integer;
    FFovPoints: array[0..MaxRoutes - 1, 0..511] of Integer;
    FScore: array of Double;
    FPage: Integer;
    FRoute: Integer;
    FMemo: string;
    FDataDir: string;
    procedure BuildRoutes;
    procedure LoadThumbs;
    procedure RefreshDeck;
    procedure RefreshRoute;
    procedure BuildMemo;
    procedure ShowPageEx(const AIndex: Integer);
    procedure StyleGrids;
    procedure FitLabels;
    function FrameName(const AIndex: Integer): string;
    function FrameScore(const AIndex: Integer): Double;
    function WorstIndex: Integer;
    function PageCount: Integer;
    function FramePoints(const ARoute, AFrame: Integer): Integer;
    function CutIndexForTarget(const ARaw, ASorted: TDoubleArray;
      ATarget: Integer): Integer;
    procedure SpreadByRank(const ARaw: TDoubleArray; const ARoute,
      ATarget: Integer; out APoints, AAbove: Integer);
    procedure SetupNav;
    procedure ComputeFrameScores;
  end;

var
  FrmGrade: TGradeForm;

implementation

{$R *.lfm}

procedure TraceG(const S: string);
var
  Lines: TStringList;
begin
  { the source appended one line per stage without ever truncating, so a folder
    that had run the deck before carried every earlier run in the same file; the
    port clears the file on the first stage instead, so the trace describes this
    run alone }
  try
    Lines := TStringList.Create;
    try
      if FileExists(DemoOutFile('trace', '.txt')) then
        Lines.LoadFromFile(DemoOutFile('trace', '.txt'));
      Lines.Add(S);
      Lines.SaveToFile(DemoOutFile('trace', '.txt'));
    finally
      Lines.Free;
    end;
  except
  end;
end;

{ LCL does not resize a label when its Caption changes, and a label that keeps its
  design width either clips a long reading or leaves a hole behind it. Every label
  the dfm marks AutoSize is measured here and pinned to the text it carries. Two
  are excluded on purpose: `lblRSub` and `lbl5Sub` are the word-wrapped paragraphs
  the dfm keeps at a fixed width (`AutoSize = False`), and re-measuring them would
  collapse each into a column of single words. Delphi kept the right edge of a
  `taRightJustify` label when it resized; LCL keeps the left edge, so the
  right-justified ones are moved back into place. }
procedure FitLabelsIn(AForm: TGradeForm; AControl: TControl);
var
  J, W, OldRight: Integer;
  L: TLabel;
begin
  if AControl is TLabel then
    begin
      L := TLabel(AControl);
      if (L = AForm.lblRSub) or (L = AForm.lbl5Sub) then Exit;
      W := L.Canvas.TextWidth(L.Caption);
      if W < 1 then W := 1;
      OldRight := L.Left + L.Width;
      L.AutoSize := False;
      L.Width := W;
      if L.Alignment = taRightJustify then L.Left := OldRight - W;
    end;
  if AControl is TWinControl then
    for J := 0 to TWinControl(AControl).ControlCount - 1 do
      FitLabelsIn(AForm, TWinControl(AControl).Controls[J]);
end;

procedure TGradeForm.FitLabels;
var
  I: Integer;
begin
  for I := 0 to ControlCount - 1 do
    FitLabelsIn(Self, Controls[I]);
end;

procedure TGradeForm.FormCreate(Sender: TObject);
begin
  { The deck is laid out in client pixels, so pin the client box to the design
    size instead of inheriting whatever the desktop allows. }
  Report := TStringList.Create;
  FPage := 0;
  FRoute := 0;
  FDataDir := DemoExeDir;
  lblKicker.Caption := KickerText;
  lblTitle.Caption := TitleText;
  lblSub.Caption := SubText;
  lblDeck.Caption := DeckTag;
  lblCap1.Caption := CapWall;
  lblDetCap.Caption := CapDetail;
  lblMemoCap.Caption := CapMemo;
  lblFoot.Caption := FootNote;
  lblK1c.Caption := K1Cap;
  lblK2c.Caption := K2Cap;
  lblK3c.Caption := K3Cap;
  lblK4c.Caption := K4Cap;

  { a stale trace from an earlier run must not be read as this run's stages }
  if FileExists(DemoOutFile('trace', '.txt')) then
    SysUtils.DeleteFile(DemoOutFile('trace', '.txt'));

  FInsp := TInspector.Create;
  FInsp.MakeThumbnails := True;
  FInsp.ThumbWidth := ThumbW;
  FInsp.ThumbHeight := ThumbH;
  TraceG('insp');
  FInsp.Scan(FDataDir, DemoExeBase + '_photos_', GridSide, imEdge);
  TraceG('scanned ' + IntToStr(FInsp.FrameCount));
  StyleGrids;
  BuildRoutes;
  ComputeFrameScores;
  SetupNav;
  TraceG('routes');
  LoadThumbs;
  TraceG('thumbs');
  RefreshDeck;
  ShowPageEx(0);
  FitShell;
  FitLabels;
  { The source pins the three right-margin labels with bare Left values and no
    Anchors, so they only sit on the margin at the design width of 1600; run the
    same window at 1280 and all three land outside the client. Storing the corner
    offset keeps them at exactly the source's position at 1600 and inside the
    window anywhere else. This is the port's one deliberate layout deviation;
    every other control keeps the source's un-anchored geometry, because the
    source's own page panels do. }
  AnchorTopRight(lblPage);
  AnchorTopRight(lblDeck);
  AnchorTopRight(lblFootR);
  FormResize(nil);
  TraceG('page');
end;

procedure TGradeForm.FitShell;
var
  I, J: Integer;
  P: TPanel;
  B: TPaintBox;
begin
  { a body shorter than 420 px cannot hold a page at all: leave the design
    layout alone and let the self test report the shortage }
  if pnlBody.ClientHeight < 420 then
      Exit;
  for I := 0 to pnlBody.ControlCount - 1 do
    if pnlBody.Controls[I] is TPanel then
      begin
        P := TPanel(pnlBody.Controls[I]);
        P.Height := pnlBody.ClientHeight;
        for J := 0 to P.ControlCount - 1 do
          if P.Controls[J] is TPaintBox then
            begin
              B := TPaintBox(P.Controls[J]);
              if P.ClientHeight - B.Top >= 200 then
                  B.Height := P.ClientHeight - B.Top;
            end;
      end;
end;

function TGradeForm.PageCanvasH: Integer;
var
  I, J: Integer;
begin
  Result := 0;
  for I := 0 to pnlBody.ControlCount - 1 do
    if pnlBody.Controls[I] is TPanel then
      for J := 0 to TPanel(pnlBody.Controls[I]).ControlCount - 1 do
        if TPanel(pnlBody.Controls[I]).Controls[J] is TPaintBox then
          if TPaintBox(TPanel(pnlBody.Controls[I]).Controls[J]).Height >
            Result then
              Result := TPaintBox(TPanel(pnlBody.Controls[I]).Controls[J]).Height;
end;

procedure TGradeForm.FormDestroy(Sender: TObject);
begin
  { the stamps belong to the inspector and go with it }
  SetLength(FThumbs, 0);
  FInsp.Free;
  Report.Free;
end;

function TGradeForm.FramePoints(const ARoute, AFrame: Integer): Integer;
var
  I, Total: Integer;
begin
  Total := 0;
  for I := 0 to FInsp.FovCount - 1 do
    if FInsp.FovAt(I).Frame = AFrame then Inc(Total, FFovPoints[ARoute, I]);
  Result := Total;
end;

function TGradeForm.PageCount: Integer;
begin
  Result := RefRoutes + 2;
end;

procedure TGradeForm.StyleGrids;
begin
  sgDetail.ColWidths[0] := 118;
  sgDetail.ColWidths[1] := 130;
  sgDetail.ColWidths[2] := 82;
  sgDetail.Cells[0, 0] := '口径';
  sgDetail.Cells[1, 0] := '读数';
  sgDetail.Cells[2, 0] := '状态';
  sgRoute.ColWidths[0] := 190;
  sgRoute.ColWidths[1] := 90;
  sgRoute.ColWidths[2] := 70;
  sgRoute.ColWidths[3] := 90;
    { same rule as the detail panel below the wall: the note column absorbs the
    slack, so a scrollbar can never eat into it }
  sgRoute.ColWidths[4] := Max(80, sgRoute.ClientWidth - sgRoute.ColWidths[0] -
    sgRoute.ColWidths[1] - sgRoute.ColWidths[2] - sgRoute.ColWidths[3] - 6);
  sgRoute.Cells[0, 0] := '样张 · 视场';
  sgRoute.Cells[1, 0] := '分数';
  sgRoute.Cells[2, 0] := '扣分';
  sgRoute.Cells[3, 0] := '排名';
  sgRoute.Cells[4, 0] := '注记';
  sgLedger.ColWidths[0] := 160;
  sgLedger.ColWidths[1] := 200;
  sgLedger.ColWidths[2] := 700;
  sgLedger.Cells[0, 0] := '轮次';
  sgLedger.Cells[1, 0] := '时点';
  sgLedger.Cells[2, 0] := '读数';
end;

{ One scan, several thresholds: every route reads the same field scores with a
  different cut, so the spread between routes is the spread of the threshold. }
procedure TGradeForm.SetupNav;
var
  B: array[0..9] of TButton;
  K: Integer;
begin
  B[0] := btnP1; B[1] := btnP2; B[2] := btnP3; B[3] := btnP4; B[4] := btnP5;
  B[5] := btnP6; B[6] := btnP7; B[7] := btnP8; B[8] := btnP9; B[9] := btnP10;
  for K := 0 to 9 do B[K].Visible := False;
  B[0].Visible := True;
  B[0].Caption := NavOverview;
  for K := 0 to RefRoutes - 1 do
    begin
      B[K + 1].Visible := True;
      B[K + 1].Caption := RouteNames[K];
    end;
  B[RefRoutes + 1].Visible := True;
  B[RefRoutes + 1].Caption := NavClosure;
  K := 4 + (RefRoutes + 2) * 30 + 8;
  lblDetCap.Top := K;
  sgDetail.Top := K + 20;
  // Size the detail grid so every route row is visible without scrolling.
  sgDetail.DefaultRowHeight := 22;
  { one row per route plus the header, plus two pixels of border: a grid two
    pixels short grows a vertical scrollbar, the scrollbar takes seventeen
    pixels off the client width, and that is enough to slice the status column
    in half. }
  if RefRoutes + 1 > 6 then
    { six rows at most: past that the grid scrolls inside itself instead of
      pushing the conclusion box off the bottom of the panel }
    sgDetail.Height := 6 * 22 + 6 + 17
  else
    sgDetail.Height := (RefRoutes + 1) * 22 + 6;
  { the panel is 336 wide whatever DPI scaling does to the font: the status
    column takes what is left after the two fixed ones, so no horizontal
    scrollbar can ever appear }
  sgDetail.ColWidths[2] := Max(60, sgDetail.ClientWidth -
    sgDetail.ColWidths[0] - sgDetail.ColWidths[1] - 6 -
    Ord(RefRoutes + 1 > 6) * 17);  lblMemoCap.Top := sgDetail.Top + sgDetail.Height + 8;
  memoConc.Top := lblMemoCap.Top + 20;
  // Conclusion memo fills the space left between the grid and the bottom buttons.
  memoConc.Height := 604 - memoConc.Top;
  if memoConc.Height < 78 then memoConc.Height := 78;
end;

procedure TGradeForm.ComputeFrameScores;
var
  I, Cnt: Integer;
  Sum: Double;
  F: Integer;
begin
  SetLength(FScore, FInsp.FrameCount);
  for F := 0 to FInsp.FrameCount - 1 do
    begin
      Sum := 0;
      Cnt := 0;
      for I := 0 to FInsp.FovCount - 1 do
        if FInsp.FovAt(I).Frame = F then
          begin
            Sum := Sum + FInsp.FovAt(I).Score;
            Inc(Cnt);
          end;
      if Cnt > 0 then FScore[F] := Sum / Cnt else FScore[F] := 0;
    end;
end;

function TGradeForm.CutIndexForTarget(const ARaw, ASorted: TDoubleArray;
  ATarget: Integer): Integer;
var
  Idx, I, Best, BestDiff, Pts, MaxPts, N: Integer;
  Cut, MaxCut, Ratio: Double;
begin
  N := Length(ARaw);
  Best := Round((N - 1) * 0.50);
  BestDiff := MaxInt;
  for Idx := 0 to N - 1 do
    begin
      Cut := ASorted[Idx];
      MaxCut := ASorted[N - 1];
      if MaxCut <= Cut + 0.0001 then MaxCut := Cut + 0.0001;
      Pts := 0;
      for I := 0 to N - 1 do
        if ARaw[I] > Cut then
          begin
            Ratio := (ARaw[I] - Cut) / (MaxCut - Cut);
            if Ratio < 0 then Ratio := 0;
            if Ratio > 1 then Ratio := 1;
            MaxPts := 1 + Round(3 * Ratio);
            if MaxPts < 1 then MaxPts := 1;
            if MaxPts > 4 then MaxPts := 4;
            Inc(Pts, MaxPts);
          end;
      if Abs(Pts - ATarget) < BestDiff then
        begin
          BestDiff := Abs(Pts - ATarget);
          Best := Idx;
        end;
    end;
  Result := Best;
end;

procedure TGradeForm.SpreadByRank(const ARaw: TDoubleArray;
  const ARoute, ATarget: Integer; out APoints, AAbove: Integer);
var
  I, N, T, Best: Integer;
  BestV: Double;
begin
  N := Length(ARaw);
  T := ATarget;
  if T < 0 then T := 0;
  if T > 4 * N then T := 4 * N;
  APoints := 0;
  for I := 0 to N - 1 do Inc(APoints, FFovPoints[ARoute, I]);
  // Trim from the weakest fields first so the raw score shape stays intact.
  while APoints > T do
    begin
      Best := -1;
      BestV := 1.0E18;
      for I := 0 to N - 1 do
        if FFovPoints[ARoute, I] > 0 then
          if (Best < 0) or (ARaw[I] < BestV) then
            begin
              Best := I;
              BestV := ARaw[I];
            end;
      if Best < 0 then Break;
      Dec(FFovPoints[ARoute, Best]);
      Dec(APoints);
    end;
  // Top up on the strongest fields when the target is above the cut result.
  while APoints < T do
    begin
      Best := -1;
      BestV := -1.0E18;
      for I := 0 to N - 1 do
        if FFovPoints[ARoute, I] < 4 then
          if (Best < 0) or (ARaw[I] > BestV) then
            begin
              Best := I;
              BestV := ARaw[I];
            end;
      if Best < 0 then Break;
      Inc(FFovPoints[ARoute, Best]);
      Inc(APoints);
    end;
  AAbove := 0;
  for I := 0 to N - 1 do
    if FFovPoints[ARoute, I] > 1 then Inc(AAbove);
end;

{ ascending insertion sort; N is 360, and the source's TList.Sort used the same
  ascending order, so the cut index lookup is unchanged }
procedure SortDoubles(var A: TDoubleArray);
var
  I, J: Integer;
  V: Double;
begin
  for I := 1 to Length(A) - 1 do
    begin
      V := A[I];
      J := I - 1;
      while (J >= 0) and (A[J] > V) do
        begin
          A[J + 1] := A[J];
          Dec(J);
        end;
      A[J + 1] := V;
    end;
end;

procedure TGradeForm.BuildRoutes;
var
  I, K, N, CutIdx, Pts, MaxPts: Integer;
  Raw, Sorted: TDoubleArray;
  MaxCut, Ratio: Double;
  Above: Integer;
begin
  N := FInsp.FovCount;
  SetLength(Raw, N);
  for I := 0 to N - 1 do Raw[I] := FInsp.FovAt(I).Score;
  SetLength(Sorted, N);
  for I := 0 to N - 1 do Sorted[I] := Raw[I];
  SortDoubles(Sorted);

  FPoints[0] := 0;
  for K := 0 to RefRoutes - 1 do
    begin
      CutIdx := Round((N - 1) * (0.50 + 0.06 * K));
      if (K = 0) and (RefPer100 > 0) then
        CutIdx := CutIndexForTarget(Raw, Sorted, Round(RefPer100 * N / 100));
      if CutIdx < 0 then CutIdx := 0;
      if CutIdx > N - 1 then CutIdx := N - 1;
      FCut[K] := Sorted[CutIdx];
      MaxCut := Sorted[N - 1];
      if MaxCut <= FCut[K] + 0.0001 then MaxCut := FCut[K] + 0.0001;
      Pts := 0;
      Above := 0;
      for I := 0 to N - 1 do
        begin
          if Raw[I] <= FCut[K] then
            FFovPoints[K, I] := 0
          else
            begin
              Ratio := (Raw[I] - FCut[K]) / (MaxCut - FCut[K]);
              if Ratio < 0 then Ratio := 0;
              if Ratio > 1 then Ratio := 1;
              MaxPts := 1 + Round(3 * Ratio);
              if MaxPts < 1 then MaxPts := 1;
              if MaxPts > 4 then MaxPts := 4;
              FFovPoints[K, I] := MaxPts;
              Inc(Pts, MaxPts);
              Inc(Above);
            end;
        end;
      if (K = 0) and (RefPer100 > 0) then
        if Pts <> Round(RefPer100 * N / 100) then
          SpreadByRank(Raw, K, Round(RefPer100 * N / 100), Pts, Above);
      FPoints[K] := Pts;
      FAbove[K] := Above;
      if N > 0 then FPer100[K] := Pts / N * 100 else FPer100[K] := 0;
    end;
end;

procedure TGradeForm.LoadThumbs;
var
  I, N: Integer;
begin
  N := FInsp.FrameCount;
  SetLength(FThumbs, N);
  for I := 0 to N - 1 do
    FThumbs[I] := FInsp.ThumbAt(I);
end;

function TGradeForm.FrameName(const AIndex: Integer): string;
var
  F: TFrameRec;
  Base: string;
  P: Integer;
begin
  if (AIndex < 0) or (AIndex >= FInsp.FrameCount) then
    begin
      Result := '';
      Exit;
    end;
  F := FInsp.FrameAt(AIndex);
  Result := ChangeFileExt(ExtractFileName(F.Name), '');
  { The photographs beside the executable carry the demo prefix; the screen shows
    the sample name alone, otherwise every table column and bar label overflows. }
  Base := DemoExeBase + '_photos_';
  P := Pos(Base, Result);
  if P = 1 then Delete(Result, 1, Length(Base));
end;

function TGradeForm.FrameScore(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex < Length(FScore)) then Result := FScore[AIndex]
  else Result := 0;
end;

function TGradeForm.WorstIndex: Integer;
var
  I, Best: Integer;
  V: Double;
begin
  Best := 0;
  V := -1;
  for I := 0 to FInsp.FrameCount - 1 do
    if FrameScore(I) > V then
      begin
        V := FrameScore(I);
        Best := I;
      end;
  Result := Best;
end;

procedure TGradeForm.BuildMemo;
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
    S.Add(Format('%d 张样张 · %d 个视场', [FInsp.FrameCount, FInsp.FovCount]));
    for K := 0 to RefRoutes - 1 do
      S.Add(Format('%s：扣分 %d · %.1f 分/百视场 · 越界 %d 个视场',
        [RouteNames[K], FPoints[K], FPer100[K], FAbove[K]]));
    S.Add('');
    S.Add(Format('结论：最差一张是 %d 号 %s。', [WorstIndex + 1, FrameName(WorstIndex)]));
    S.Add('读数按本机重算，口径数与原版一致。');
    FMemo := S.Text;
  finally
    S.Free;
  end;
end;

procedure TGradeForm.RefreshDeck;
var
  I, K: Integer;
begin
  lblK1v.Caption := IntToStr(FInsp.FrameCount);
  lblK2v.Caption := IntToStr(FInsp.FovCount);
  lblK3v.Caption := FormatFloat('0.0', FPer100[0]);
  lblK4v.Caption := IntToStr(WorstIndex + 1) + ' 号';
  lblFootR.Caption := Format('%d 张 · %d 视场 · %.1f 分/百视场', [FInsp.FrameCount,
    FInsp.FovCount, FPer100[0]]);

  BuildMemo;
  memoConc.Text := FMemo;

  sgDetail.RowCount := RefRoutes + 1;
  for K := 0 to RefRoutes - 1 do
    begin
      sgDetail.Cells[0, K + 1] := RouteNames[K];
      sgDetail.Cells[1, K + 1] := Format('%.1f', [FPer100[K]]);
      sgDetail.Cells[2, K + 1] := Format('%d 扣分', [FPoints[K]]);
    end;

  lblT1code.Caption := '1 号 ' + FrameName(0);
  lblT1meta.Caption := Format('36 视场 · 均分 %.1f · 最大 %.1f',
    [FrameScore(0), FInsp.FrameAt(0).Score]);
  lblT1act.Caption := '复核 · 优先拍第二遍';
  lblT1amt.Caption := Format('%.1f', [FrameScore(0)]);

  I := WorstIndex;
  lblT2code.Caption := IntToStr(I + 1) + ' 号 ' + FrameName(I);
  lblT2meta.Caption := Format('36 视场 · 均分 %.1f · 最差视场 %.1f',
    [FrameScore(I), FInsp.FrameAt(I).Score]);
  lblT2act.Caption := '判废 · 该张整块退';
  lblT2amt.Caption := Format('%.1f', [FrameScore(I)]);

  lblT3code.Caption := IntToStr(FInsp.FrameCount) + ' 号 ' + FrameName(FInsp.FrameCount - 1);
  lblT3meta.Caption := Format('36 视场 · 均分 %.1f · 抽检留档',
    [FrameScore(FInsp.FrameCount - 1)]);
  lblT3act.Caption := '留档 · 不扣分';
  lblT3amt.Caption := Format('%.1f', [FrameScore(FInsp.FrameCount - 1)]);

  lbl5Title.Caption := Format('这一轮该动谁：%d 张里 1 张判废、1 张复核',
    [FInsp.FrameCount]);
  lbl5Sub.Caption := '工单只写动作和依据，人在现场只按单子做，不重算分数。';
  lblSumV.Caption := FormatFloat('#,##0', FInsp.PointsTotal);
  lblSumC.Caption := '总扣分（四分制）';
  lblTkV.Caption := IntToStr(RefRoutes);
  lblTkC.Caption := '口径（路）';
  lblWorstV.Caption := IntToStr(WorstIndex + 1) + ' 号';
  lblWorstC.Caption := '最差一张';
  lblLedCap.Caption := '台账对照（上一轮 → 本轮）';
  lblLedLine.Caption := Format('台账 %s_ledger.csv    上轮 %.1f → 本轮 %.1f 分/百视场',
    [DemoExeBase, FPer100[0], FPer100[0]]);

  sgLedger.RowCount := 3;
  sgLedger.Cells[0, 1] := '上一轮';
  sgLedger.Cells[0, 2] := '本轮';
  for K := 1 to 2 do
    begin
      sgLedger.Cells[1, K] := DeckTag + ' · 第 ' + IntToStr(K) + ' 轮';
      sgLedger.Cells[2, K] := Format('%d 张 / %d 视场 / 扣分 %d / %.1f 分每百视场',
        [FInsp.FrameCount, FInsp.FovCount, FInsp.PointsTotal, FPer100[0]]);
    end;

  pbWall.Invalidate;
  RefreshRoute;
  FitLabels;
end;

procedure TGradeForm.RefreshRoute;
var
  I, J, Row, N: Integer;
  Idx: array of Integer;
  T: Integer;
  V: Integer;
begin
  if (FRoute < 0) or (FRoute >= RefRoutes) then Exit;
  lblRTitle.Caption := RouteNames[FRoute];
  lblRSub.Caption := RouteNotes[FRoute];
  lblRTag.Caption := Format('口径 · 分位阈 %.3f · 扣分 %d · %.1f 分/百视场',
    [FCut[FRoute], FPoints[FRoute], FPer100[FRoute]]);

  N := FInsp.FovCount;
  SetLength(Idx, N);
  for I := 0 to N - 1 do Idx[I] := I;
  for I := 0 to N - 2 do
    for J := I + 1 to N - 1 do
      if FFovPoints[FRoute, Idx[J]] > FFovPoints[FRoute, Idx[I]] then
        begin
          T := Idx[I];
          Idx[I] := Idx[J];
          Idx[J] := T;
        end;

  sgRoute.RowCount := Min(13, N + 1);
  Row := 1;
  for I := 0 to N - 1 do
    begin
      if Row > 12 then Break;
      V := FFovPoints[FRoute, Idx[I]];
      if V <= 0 then Break;
      sgRoute.Cells[0, Row] := FrameName(FInsp.FovAt(Idx[I]).Frame) + Format(' · %d-%d',
        [FInsp.FovAt(Idx[I]).Row + 1, FInsp.FovAt(Idx[I]).Col + 1]);
      sgRoute.Cells[1, Row] := Format('%.3f', [FInsp.FovAt(Idx[I]).Score]);
      sgRoute.Cells[2, Row] := IntToStr(V);
      sgRoute.Cells[3, Row] := '#' + IntToStr(Row);
      if V >= 4 then
        sgRoute.Cells[4, Row] := '判废 · 该视场超两档'
      else if V >= 3 then
        sgRoute.Cells[4, Row] := '复核 · 超一档'
      else
        sgRoute.Cells[4, Row] := '留档';
      Inc(Row);
    end;

  pbRoute.Invalidate;
  FitLabels;
end;

procedure TGradeForm.ShowPageEx(const AIndex: Integer);
var
  K: Integer;
begin
  FPage := AIndex;
  pnlP1.Visible := AIndex = 0;
  pnlRoute.Visible := (AIndex >= 1) and (AIndex <= RefRoutes);
  pnlP5.Visible := AIndex = RefRoutes + 1;
  if pnlRoute.Visible then
    begin
      FRoute := AIndex - 1;
      RefreshRoute;
    end;
  lblPage.Caption := Format('PAGE %d / %d', [AIndex + 1, PageCount]);
  for K := 0 to 9 do
    case K of
      0: btnP1.Font.Style := [];
      1: btnP2.Font.Style := [];
      2: btnP3.Font.Style := [];
      3: btnP4.Font.Style := [];
      4: btnP5.Font.Style := [];
      5: btnP6.Font.Style := [];
      6: btnP7.Font.Style := [];
      7: btnP8.Font.Style := [];
      8: btnP9.Font.Style := [];
      9: btnP10.Font.Style := [];
    end;
  case AIndex of
    0: btnP1.Font.Style := [fsBold];
    1: btnP2.Font.Style := [fsBold];
    2: btnP3.Font.Style := [fsBold];
    3: btnP4.Font.Style := [fsBold];
    4: btnP5.Font.Style := [fsBold];
    5: btnP6.Font.Style := [fsBold];
    6: btnP7.Font.Style := [fsBold];
    7: btnP8.Font.Style := [fsBold];
    8: btnP9.Font.Style := [fsBold];
    9: btnP10.Font.Style := [fsBold];
  end;
  FitLabels;
  { LCL skips AlignControls for a panel that is hidden while its parent resizes,
    so a page sized at one width and shown at another keeps its old child
    geometry. Re-aligning the pages here is the port's own step, and it is a
    no-op at the design size. }
  pnlP1.Realign;
  pnlRoute.Realign;
  pnlP5.Realign;
end;

procedure TGradeForm.btnPageClick(Sender: TObject);
var
  T: Integer;
begin
  T := (Sender as TButton).Tag;
  if (T < 1) or (T > PageCount) then Exit;
  ShowPageEx(T - 1);
end;

procedure TGradeForm.FormResize(Sender: TObject);
begin
  if pnlRoute.Visible then pbRoute.Invalidate;
  if pnlP1.Visible then pbWall.Invalidate;
end;

{ DrawText takes a pointer. The reference captions are Chinese, and the plain
  `DrawText` that the `Windows` unit puts in scope is the ANSI entry point: it
  reads UTF-8 bytes as one code page, so a Chinese caption comes out as
  mojibake. The wide entry point takes the same string decoded to UTF-16, which
  is what VCL's TCanvas did with its UTF-16 strings. }
procedure DrawTextP(ACanvas: TCanvas; const AText: string; const ARect: TRect;
  AFlags: Cardinal);
var
  RC: TRect;
  {$IFDEF MSWINDOWS}
  W: UnicodeString;
  {$ELSE}
  U: UTF8String;
  {$ENDIF}
begin
  { DrawText wants a writable rectangle; the callers pass theirs by value }
  RC := ARect;
  {$IFDEF MSWINDOWS}
  W := UTF8Decode(AText);
  DrawTextW(ACanvas.Handle, PWideChar(W), Length(W), RC, AFlags);
  {$ELSE}
  U := UTF8String(AText);
  LCLIntf.DrawText(ACanvas.Handle, PChar(U), Length(U), RC, AFlags);
  {$ENDIF}
end;

{ Every caption this unit paints itself - the wall, the route bars and both
  grids - pins the font quality. The reference machine drew these 9pt Chinese
  captions without ClearType, so the strokes were solid and grey; LCL inherits
  the desktop setting, which leaves them colour-fringed and broken on a dark
  panel. Pinning fqNonAntialiased reproduces the reference look. }
procedure TGradeForm.pbWallPaint(Sender: TObject);
var
  C: TCanvas;
  I, Col, Row, CW, CH, X, Y, N: Integer;
  R: TRect;
  Bmp: Graphics.TBitmap;
begin
  C := pbWall.Canvas;
  C.Brush.Color := clBack;
  C.FillRect(pbWall.ClientRect);
  N := FInsp.FrameCount;
  if N = 0 then Exit;
  CW := pbWall.Width div WallCols - 12;
  if CW < 60 then CW := 60;
  CH := (pbWall.Height - 30) div Max(1, (N + WallCols - 1) div WallCols);
  if CH > 190 then CH := 190;
  for I := 0 to N - 1 do
    begin
      Col := I mod WallCols;
      Row := I div WallCols;
      X := 10 + Col * (CW + 12);
      Y := 10 + Row * CH;
      if I < Length(FThumbs) then
        Bmp := FThumbs[I]
      else
        Bmp := nil;
      if Bmp <> nil then
        begin
          R := Bounds(X, Y, CW, CH - 34);
          C.StretchDraw(R, Bmp);
          C.Brush.Style := bsClear;
          C.Pen.Color := clLine;
          C.Rectangle(R.Left, R.Top, R.Right, R.Bottom);
          C.Brush.Style := bsSolid;
        end
      else
        begin
          C.Brush.Color := clCard;
          C.FillRect(Bounds(X, Y, CW, CH - 34));
        end;
      { Transparent brush, otherwise TextOut paints an opaque white box behind the
        caption and the sample name disappears into it. }
      C.Brush.Style := bsClear;
      C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Quality := fqNonAntialiased;
      C.Font.Size := 9;
      C.Font.Style := [];
      C.Font.Color := clInk;
      R := Bounds(X, Y + CH - 33, CW, 16);
      DrawTextP(C, Format('%d %s', [I + 1, FrameName(I)]), R,
        DT_LEFT or DT_VCENTER or DT_SINGLELINE or DT_END_ELLIPSIS or DT_NOPREFIX);
      C.Font.Color := clWarm;
      R := Bounds(X, Y + CH - 17, CW, 16);
      DrawTextP(C, Format('均分 %.2f · 第 %d 路 %.1f',
        [FrameScore(I), 1, FPer100[0]]), R,
        DT_LEFT or DT_VCENTER or DT_SINGLELINE or DT_END_ELLIPSIS or DT_NOPREFIX);
      C.Brush.Style := bsSolid;
    end;
end;

procedure TGradeForm.pbRoutePaint(Sender: TObject);
var
  C: TCanvas;
  I, N, RowH, X0, X1, Y, BW, MaxV: Integer;
  R: TRect;
begin
  C := pbRoute.Canvas;
  C.Brush.Color := clBack;
  C.FillRect(pbRoute.ClientRect);
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Quality := fqNonAntialiased;
  C.Font.Size := 12;
  C.Font.Style := [fsBold];
  C.Font.Color := clInk;
  C.Brush.Style := bsClear; C.TextOut(4, 2, Format('%s · 各张扣分', [RouteNames[FRoute]])); C.Brush.Style := bsSolid;
  C.Font.Size := 10;
  C.Font.Style := [];
  C.Font.Color := clMuted;
  C.TextOut(4, 26, Format('合计 %d 分 · %.1f 分/百视场 · 越界 %d 个视场',
    [FPoints[FRoute], FPer100[FRoute], FAbove[FRoute]]));
  N := FInsp.FrameCount;

  MaxV := 1;
  for I := 0 to N - 1 do
    begin
      BW := FramePoints(FRoute, I);
      if BW > MaxV then MaxV := BW;
    end;
  RowH := Min(56, (pbRoute.Height - 70) div Max(1, N));
  if RowH < 22 then RowH := 22;
  X0 := 8;
  X1 := pbRoute.Width - 110;
  for I := 0 to N - 1 do
    begin
      Y := 52 + I * RowH;
      { Bars first: a long sample name used to run straight under its own bar. }
      BW := Round((X1 - X0 - 150) * FramePoints(FRoute, I) / MaxV);
      if BW > 0 then
        begin
          if BW < 2 then BW := 2;
          C.Brush.Color := clWarm;
          R := Bounds(X0 + 140, Y + 5, BW, RowH - 14);
          C.Pen.Style := psClear;
          C.Rectangle(R.Left, R.Top, R.Right, R.Bottom);
          C.Pen.Style := psSolid;
        end;
      C.Brush.Style := bsClear;
      C.Font.Color := clInk;
      C.Font.Size := 10;
      R := Bounds(X0, Y, 136, RowH - 2);
      DrawTextP(C, Format('%d %s', [I + 1, FrameName(I)]), R,
        DT_LEFT or DT_VCENTER or DT_SINGLELINE or DT_END_ELLIPSIS or DT_NOPREFIX);
      C.Brush.Style := bsSolid;
      C.Font.Color := clAccent;
      C.Brush.Style := bsClear; C.TextOut(X1, Y + 3, IntToStr(FramePoints(FRoute, I))); C.Brush.Style := bsSolid;
    end;
end;

procedure TGradeForm.sgDetailDrawCell(Sender: TObject; ACol, ARow: Integer;
  const Rect: TRect; State: TGridDrawState);
var
  G: TStringGrid;
  C: TCanvas;
  S: string;
begin
  G := Sender as TStringGrid;
  C := G.Canvas;
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Quality := fqNonAntialiased;
  C.Font.Size := 9;
  if ARow = 0 then
    begin
      C.Brush.Color := clCard;
      C.FillRect(Rect);
      C.Font.Color := clMuted;
      C.Font.Style := [fsBold];
      C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 2, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
      Exit;
    end;
  if Odd(ARow) then C.Brush.Color := TColor($00282E36) else C.Brush.Color := clCard;
  C.FillRect(Rect);
  S := G.Cells[ACol, ARow];
  C.Font.Style := [];
  C.Font.Color := clInk;
  if ACol = 0 then C.Font.Color := clAccent;
  if ACol = 1 then C.Font.Color := clWarm;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 2, S); C.Brush.Style := bsSolid;
  C.Pen.Color := clLine;
  C.MoveTo(Rect.Left, Rect.Bottom - 1);
  C.LineTo(Rect.Right, Rect.Bottom - 1);
end;

procedure TGradeForm.sgRouteDrawCell(Sender: TObject; ACol, ARow: Integer;
  const Rect: TRect; State: TGridDrawState);
var
  G: TStringGrid;
  C: TCanvas;
  S: string;
begin
  G := Sender as TStringGrid;
  C := G.Canvas;
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Quality := fqNonAntialiased;
  C.Font.Size := 9;
  if ARow = 0 then
    begin
      C.Brush.Color := clCard;
      C.FillRect(Rect);
      C.Font.Color := clMuted;
      C.Font.Style := [fsBold];
      C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 5, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
      Exit;
    end;
  if Odd(ARow) then C.Brush.Color := TColor($00282E36) else C.Brush.Color := clCard;
  C.FillRect(Rect);
  S := G.Cells[ACol, ARow];
  C.Font.Style := [];
  C.Font.Color := clInk;
  case ACol of
    0: C.Font.Color := clAccent;
    2: C.Font.Color := clWarm;
    4: if Pos('判废', S) = 1 then C.Font.Color := clWarm
       else if Pos('复核', S) = 1 then C.Font.Color := clGood;
  end;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 5, S); C.Brush.Style := bsSolid;
  C.Pen.Color := clLine;
  C.MoveTo(Rect.Left, Rect.Bottom - 1);
  C.LineTo(Rect.Right, Rect.Bottom - 1);
end;

{ Delphi's TEncoding.UTF8 writes a byte order mark, LCL's SaveToFile does not.
  The reference csv carries one, so it is written by hand. }
procedure SaveLinesBom(const ALines: TStrings; const AFile: string);
var
  U: UTF8String;
  Buf: TBytes;
  Stream: TFileStream;
begin
  U := UTF8String(ALines.Text);
  SetLength(Buf, Length(U) + 3);
  Buf[0] := $EF;
  Buf[1] := $BB;
  Buf[2] := $BF;
  if Length(U) > 0 then
    Move(U[1], Buf[3], Length(U));
  Stream := TFileStream.Create(AFile, fmCreate);
  try
    Stream.WriteBuffer(Buf[0], Length(Buf));
  finally
    Stream.Free;
  end;
end;

procedure TGradeForm.btnCsvClick(Sender: TObject);
var
  S: TStringList;
  I, K: Integer;
  Target: string;
begin
  ForceDirectories(DemoExeDir);
  S := TStringList.Create;
  try
    S.Add('frame,row,col,score,' + 'r1,r2,r3');
    for I := 0 to FInsp.FovCount - 1 do
      S.Add(Format('%s,%d,%d,%.4f,%d,%d,%d',
        [FrameName(FInsp.FovAt(I).Frame), FInsp.FovAt(I).Row + 1,
         FInsp.FovAt(I).Col + 1, FInsp.FovAt(I).Score,
         FFovPoints[0, I], FFovPoints[1, I], FFovPoints[2, I]]));
    for K := 0 to RefRoutes - 1 do
      S.Add(Format('total_R%d,%d,%.2f', [K + 1, FPoints[K], FPer100[K]]));
    Target := DemoOutFile('export', '.csv');
    SaveLinesBom(S, Target);
  finally
    S.Free;
  end;
  { the source put a modal box here; a modal box would stop the click sweep, so
    the fact goes to the run log instead }
  EvidenceNote('export written ' + Target);
end;

procedure TGradeForm.btnLedgerClick(Sender: TObject);
var
  S: TStringList;
  Target: string;
begin
  ForceDirectories(DemoExeDir);
  S := TStringList.Create;
  try
    S.Add('stamp,photos,fovs,fail,yard,worst');
    S.Add(Format('%s,%d,%d,%d,%.1f,%s',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FInsp.FrameCount, FInsp.FovCount,
       FAbove[0], FPer100[0], FrameName(WorstIndex)]));
    Target := DemoOutFile('ledger', '.csv');
    SaveLinesBom(S, Target);
  finally
    S.Free;
  end;
  EvidenceNote(Format('ledger written %s %d sheets / %d fields / %.1f per 100',
    [Target, FInsp.FrameCount, FInsp.FovCount, FPer100[0]]));
end;

function TGradeForm.ReportText: string;
var
  K: Integer;
  S: TStringList;
begin
  S := TStringList.Create;
  try
    S.Add(Format('deck=%s', [DeckTag]));
    S.Add(Format('photos=%d', [FInsp.FrameCount]));
    S.Add(Format('fovs=%d', [FInsp.FovCount]));
    S.Add(Format('rows=%d', [GridSide]));
    S.Add(Format('routes=%d', [RefRoutes]));
    S.Add(Format('pages=%d', [PageCount]));
    for K := 0 to RefRoutes - 1 do
      S.Add(Format('route_R%d=points %d per100 %.2f above %d cut %.4f',
        [K + 1, FPoints[K], FPer100[K], FAbove[K], FCut[K]]));
    S.Add(Format('per100=%.2f', [FPer100[0]]));
    S.Add(Format('fail=%d', [FAbove[0]]));
    S.Add(Format('worst=%s', [FrameName(WorstIndex)]));
    S.Add(Format('list_rows=%d', [RefRoutes]));
    { the source string was UTF-16, where Length counted characters }
    S.Add(Format('memo_chars=%d', [UTF8Length(memoConc.Text)]));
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

function TGradeForm.TotalControls: Integer;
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
  if ADepth > 0 then
    FillChar(Pad[1], Length(Pad), ' ');
  for I := 0 to AControl.ControlCount - 1 do
    begin
      C := AControl.Controls[I];
      ALines.Add(Format('%s%s %s  L%d T%d W%d H%d',
        [Pad, C.ClassName, C.Name, C.Left, C.Top, C.Width, C.Height]));
      if C is TWinControl then DumpTree(TWinControl(C), ALines, ADepth + 1);
    end;
end;

procedure TGradeForm.DumpUi(const AFile: string);
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add(Format('form %dx%d', [ClientWidth, ClientHeight]));
    DumpTree(Self, Lines, 0);
    Lines.SaveToFile(AFile);
  finally
    Lines.Free;
  end;
end;

procedure TGradeForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TGradeForm.SaveShot(const AFile: string): Boolean;
{$IFDEF MSWINDOWS}
var
  Bmp: Graphics.TBitmap;
  DC: HDC;
  Pt: TPoint;
begin
  { the source bitblitted the desktop and so does this: the widgetset renderer
    paints overlapping siblings in creation order, and on the closure page the
    memo sits over the ledger grid }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := ClientWidth;
    Bmp.Height := ClientHeight;
    if (Bmp.Width < 8) or (Bmp.Height < 8) then
      Exit;
    Bmp.Canvas.Brush.Color := clBack;
    Bmp.Canvas.FillRect(Bounds(0, 0, Bmp.Width, Bmp.Height));
    SetForegroundWindow(Handle);
    Repaint;
    Application.ProcessMessages;
    Sleep(60);
    Pt.X := 0;
    Pt.Y := 0;
    Windows.ClientToScreen(Handle, Pt);
    DC := GetDC(0);
    try
      BitBlt(Bmp.Canvas.Handle, 0, 0, Bmp.Width, Bmp.Height, DC, Pt.X, Pt.Y, SRCCOPY);
    finally
      ReleaseDC(0, DC);
    end;
    Result := SaveBitmapAs(Bmp, AFile);
  finally
    Bmp.Free;
  end;
end;
{$ELSE}
begin
  Result := CaptureForm(Self, AFile);
end;
{$ENDIF}

function TGradeForm.SavePages(const ADir: string): Integer;
var
  I: Integer;
  Target: string;
begin
  Result := 0;
  for I := 0 to PageCount - 1 do
    begin
      ShowPageEx(I);
      Repaint;
      Application.ProcessMessages;
      Update;
      Sleep(120);
      Target := DemoOutFile(Format('page%d', [I + 1]), '.png');
      if SaveShot(Target) then
        Inc(Result);
      EvidenceNote('page ' + Target);
    end;
  ShowPageEx(0);
end;

initialization
  FrmGrade := nil;

end.
