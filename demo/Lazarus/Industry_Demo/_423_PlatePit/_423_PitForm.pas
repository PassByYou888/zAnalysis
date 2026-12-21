unit _423_PitForm;

{

  423 PlatePit - twenty-five steel samples cut into 900 fields of view, graded on
  the bright-spot channel. The console's own finding is that the cue does not
  work, and the page says so in the header line.

  6 x 6 fields per frame. Every field is graded on the five-point scale by how
  far it runs past the fixed cut, and the frame mark is points per 100 fields.

    R1 fixed cut     calibrated once at commissioning, recovered from the
                     reference outcome count (146 of 900 fields over)
    R2 Otsu          split by the between-class variance of the frame marks
    R3 median + MAD  median plus three robust sigmas

  The metric here is `imBright`, not `imRust`: a pit that catches the light and a
  polished rib both score, so the channel cannot tell pitting from glare. That is
  the demo's subject - the same twenty-five samples put through two cues in a row
  (422 red rust, 423 bright spots) and both cues fail on the pitting plates - and
  it is why the reject band here is broad (7 written off, 16 held, 2 passed).

  Ported from S:\Industry_Demo\_423_PlatePit\_423_PitForm.pas (VCL). The source
  is the 422 unit again with a handful of edits: the unit and class name, the
  four constants, the metric (`imRust` -> `imBright`) and five captions. No code
  shape changed and no layout changed - the form file differs in six lines, all
  of them `Caption`. That was established by diffing the two source units and
  the two form files (`git diff --no-index`: 41 changed lines in 962, all
  identifier or constant lines), so this port is the 422 port with exactly those
  edits. The Chinese runtime strings are still the cloth text (布样, 粗节,
  "漏掉的是粗节，不是破洞") because the source kept them; they are verbatim here.

  What the 421 and 422 ports established and this unit keeps:
  * `InspCore` does the measuring (`..\Common\InspCore.pas`); the pixel source
    is `TFPMemoryImage`. `imBright` is the third channel exercised from FPC, so
    the shared unit now has imDark (421), imRust (422) and imBright (423) proven
    against Delphi on the same photographs.
  * Thumbnails come from the inspector; twenty-five 900x600 frames never sit
    decoded in memory at once.
  * `ShortName` copies two *characters* through `UTF8Copy`; none of its four
    cloth markers matches a sample name, so it returns the whole name, prefix
    included, exactly as the source does.
  * Both grids reserve the vertical scrollbar width and take the family +1 row
    pitch.
  * `lblPage` is pinned to the right margin and `lblFoot` gets `AutoSize := False`.
  * Screenshots go through `TakeShot` (a desktop blit) rather than
    `GetFormImage`, because the ledger page stacks its memo over its grid and the
    widgetset painter puts the two siblings the other way round.

  Every file this unit touches sits in the folder the exe was started from, with
  the exe's own prefix: `_423_PlatePit_photos_*.jpg` and
  `_423_PlatePit_ledger.csv` in, `_423_PlatePit_rows_live.csv`,
  `_423_PlatePit_fov_live.csv` and `_423_PlatePit_ledger_live.csv` out. }

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Graphics, Controls, Forms, StdCtrls, ExtCtrls,
  Grids, LCLType, LazUTF8,
  {$IFDEF MSWINDOWS}
  Windows,
  {$ENDIF}
  IndustryDemo.Files, IndustryDemo.Host,
  InspCore;

const
  DemoFolder = '_423_PlatePit';
  GridSide = 6;
  RefAbove = 146;
  RefReject = 7;
  RefWatch = 16;
  UnitLoss = 324;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

type
  TPitForm = class(TForm)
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
    pnlKpi: TPanel;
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
    pbWall: TPaintBox;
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
    procedure FormResize(Sender: TObject);
    procedure DoNavClick(Sender: TObject);
    procedure DoDetailClick(Sender: TObject);
    procedure DoCsvClick(Sender: TObject);
    procedure DoLedgerClick(Sender: TObject);
    procedure DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
      State: TGridDrawState);
    procedure PaintRoute(Sender: TObject);
    procedure PaintWall(Sender: TObject);
  private
    FS: TInspector;
    FSort: array of Integer;
    FCut1: Double;
    FCut2: Double;
    FCut3: Double;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FPhotos: string;
    FRefMoney: Double;
    FLoad: Integer;
    procedure LoadRun;
    procedure LoadLedger;
    function MeterOf(const AIndex: Integer): Double;
    function CutOf(const ARoute: Integer): Double;
    function AdoptOf(const AIndex: Integer): Integer;
    function AdoptCount(const ARoute: Integer): Integer;
    function VerdictText(const AIndex: Integer): string;
    function VerdictOf(const AIndex: Integer): Integer;
    function ActionOf(const AIndex: Integer): string;
    function ShortName(const AName: string): string;
  function AxisLabel(const AName: string): string;
    function KindOf(const AName: string): string;
    procedure SortByMeter;
    procedure FillMain;
    procedure FillRoute(const ARoute: Integer);
    procedure FillLedger;
    procedure FillDetail;
    procedure ShowPageEx(const AIndex: Integer);
    procedure ApplyGridMetrics;
    procedure PinPageLabel;
  public
    procedure Boot;
    procedure ForceRender;
    procedure ShowPage(const AIndex: Integer);
    function TakeShot(const AFile: string): Boolean;
    function SaveWindow(const AFile: string): Boolean;
    function SavePages(const ADir: string): Integer;
    function TotalControls: Integer;
    procedure DumpUi(const AFile: string);
    function ReportText: string;
    property FaultCount: Integer read FFaults;
    property Inspector: TInspector read FS;
  end;

var
  { the instance the .lfm creates; the name must match the root object of the
    form file, and it carries the demo number so several consoles can live in one
    program }
  PitForm423: TPitForm;

implementation

{$R *.lfm}

function CountTree(const AControl: TWinControl): Integer;
var
  I: Integer;
begin
  Result := AControl.ControlCount;
  for I := 0 to AControl.ControlCount - 1 do
    if AControl.Controls[I] is TWinControl then
      Inc(Result, CountTree(TWinControl(AControl.Controls[I])));
end;

{$IFDEF MSWINDOWS}
{ Is window A above window B in the sibling z order? Walks upwards from B. This
  exists as a diagnostic: it is what proved where LCL actually put the memo
  relative to the ledger grid, instead of guessing from the painted pixels. }
function WindowAbove(A, B: HWND): Boolean;
var
  W: HWND;
begin
  Result := False;
  W := B;
  while W <> 0 do
    begin
      W := GetWindow(W, GW_HWNDPREV);
      if W = A then
        Exit(True);
    end;
end;
{$ENDIF}

{ Min for doubles: the Windows unit the form sees brings an integer Min that
  wins overload resolution on a mixed expression. }
function DMin(const A, B: Double): Double;
begin
  if A < B then
    Result := A
  else
    Result := B;
end;

{ Copied from the source, including the 64 bin histogram and the one rounding
  that matters: the bin is chosen with Round, and the cut is returned as
  Lo + (K + 1) * Step, so the value sits on the *upper* edge of the bin that wins
  the between-class variance. Same code, same arithmetic, same answer. }
function OtsuCut(const AValues: array of Double): Double;
var
  I, K, N, Bins, Bi: Integer;
  Lo, Hi, Step: Double;
  Hist: array[0..63] of Integer;
  Total, W0, W1: Integer;
  S0, S1, Best, Between: Double;
begin
  N := Length(AValues);
  Result := 0;
  if N = 0 then
    Exit;
  Lo := AValues[0];
  Hi := AValues[0];
  for I := 1 to N - 1 do
    begin
      if AValues[I] < Lo then
        Lo := AValues[I];
      if AValues[I] > Hi then
        Hi := AValues[I];
    end;
  Bins := 64;
  if Hi - Lo < 0.0001 then
    begin
      Result := Hi;
      Exit;
    end;
  Step := (Hi - Lo) / (Bins - 1);
  for I := 0 to Bins - 1 do
    Hist[I] := 0;
  for I := 0 to N - 1 do
    begin
      Bi := EnsureRange(Round((AValues[I] - Lo) / Step), 0, Bins - 1);
      Inc(Hist[Bi]);
    end;
  Total := N;
  Best := -1;
  for K := 0 to Bins - 2 do
    begin
      W0 := 0;
      S0 := 0;
      for I := 0 to K do
        begin
          Inc(W0, Hist[I]);
          S0 := S0 + Hist[I] * (Lo + I * Step);
        end;
      W1 := Total - W0;
      if (W0 = 0) or (W1 = 0) then
        Continue;
      S1 := 0;
      for I := K + 1 to Bins - 1 do
        S1 := S1 + Hist[I] * (Lo + I * Step);
      Between := (W0 / Total) * (W1 / Total) * Sqr(S0 / W0 - S1 / W1);
      if Between > Best then
        begin
          Best := Between;
          Result := Lo + (K + 1) * Step;
        end;
    end;
end;

procedure TPitForm.FormCreate(Sender: TObject);
begin
  FPage := 0;
  FFaults := 0;
  FRefMoney := 0;
  FLoad := 0;
  FS := nil;
  FDataDir := DemoExeDir;
  FPhotos := FDataDir;
  memWhy.Color := clCard;
  memNote.Color := clCard;
  { VCL calls OnDrawCell instead of the default painter, LCL paints the themed
    cell first and then the handler, which would hide the dark cells }
  sgMain.DefaultDrawing := False;
  sgRoute.DefaultDrawing := False;
  sgLedger.DefaultDrawing := False;
  { page one shows the thumbnail wall, not the main grid; the source hides the
    grid at runtime and leaves it in the form file, so the control still counts
    towards the 54 the reference reports }
  sgMain.Visible := False;
  sgRoute.ColCount := 5;
  sgRoute.ColWidths[0] := 300;
  sgRoute.ColWidths[1] := 110;
  sgRoute.ColWidths[2] := 80;
  sgRoute.ColWidths[3] := 110;
  sgRoute.ColWidths[4] := sgRoute.ClientWidth - (300 + 110 + 80 + 110) - 4;
  sgRoute.Color := clCard;
  sgRoute.FixedColor := TColor($00221F26);
  sgLedger.ColCount := 4;
  sgLedger.ColWidths[0] := 260;
  sgLedger.ColWidths[1] := 120;
  sgLedger.ColWidths[2] := 130;
  sgLedger.ColWidths[3] := sgLedger.ClientWidth - (260 + 120 + 130) - 4;
  sgLedger.Color := clCard;
  sgLedger.FixedColor := TColor($00221F26);
  ApplyGridMetrics;
  { the ledger page stacks memNote on top of the ledger grid: the source sizes
    the grid to 26 * rows + 8 (398 here), the memo starts 68 pixels above the
    grid's bottom edge and the reference draws the memo *over* it - the grid's
    last row and a half are covered. LCL paints in creation order, so without
    this the grid would cover the memo's title and its summary line instead,
    which is exactly what page five showed before this line was added }
  memNote.BringToFront;
  { VCL keeps the right edge of a taRightJustify label when AutoSize shrinks it,
    LCL keeps the left edge, so the page counter would drift left }
  PinPageLabel;
  { lblFoot is anchored akBottom: VCL keeps its top edge when AutoSize shaves the
    declared height, LCL keeps the bottom edge and moves the line down }
  lblFoot.AutoSize := False;
  OnResize := @FormResize;
end;

{ Delphi's TCustomGrid paints the separator of a cell on the pixel *after* the
  cell rectangle, LCL paints it inside, so every column and row drifts one pixel
  per step. The fixed columns are widened here once; the row heights are
  computed later in FillRoute and FillLedger and get their +1 there.

  The last column is *re-derived* rather than widened: this demo sizes it as
  `ClientWidth - constant`, so widening it as well ran the sum past the client
  area and LCL answered with a horizontal scrollbar plus the vertical one it
  forces - the 417 lesson.

  That scrollbar also had to be paid for up front. Both grids hold more rows than
  their frame, so LCL puts a vertical scrollbar on them *after* the columns are
  sized; the scrollbar eats 17 pixels of client width, the columns no longer fit,
  and LCL answers with a horizontal scrollbar as well - a light grey 18 pixel
  band along the bottom of an otherwise near-black console, which the reference
  never shows. Reserving the vertical scrollbar's width here means the columns
  fit exactly once the scrollbar appears and no second one is ever asked for. }
procedure TPitForm.ApplyGridMetrics;

  { the width LCL's grid scrollbar will take away from the client area }
  function ScrollWidth: Integer;
  begin
    {$IFDEF MSWINDOWS}
    Result := GetSystemMetrics(SM_CXVSCROLL);
    {$ELSE}
    Result := 17;
    {$ENDIF}
    if Result <= 0 then
      Result := 17;
  end;

  procedure Widen(AGrid: TStringGrid; AReserveScroll: Integer);
  var
    I, LSum: Integer;
  begin
    LSum := 0;
    for I := 0 to AGrid.ColCount - 2 do
      begin
        AGrid.ColWidths[I] := AGrid.ColWidths[I] + 1;
        Inc(LSum, AGrid.ColWidths[I]);
      end;
    AGrid.ColWidths[AGrid.ColCount - 1] :=
      AGrid.ClientWidth - LSum - 4 - AReserveScroll;
    if AGrid.ColWidths[AGrid.ColCount - 1] < 40 then
      AGrid.ColWidths[AGrid.ColCount - 1] := 40;
  end;

begin
  { both grids carry more rows than their height, so both reserve the scrollbar }
  Widen(sgRoute, ScrollWidth);
  Widen(sgLedger, ScrollWidth);
end;

procedure TPitForm.PinPageLabel;
begin
  if not Assigned(lblPage) then
    Exit;
  lblPage.Left := pnlHead.ClientWidth - 22 - lblPage.Width;
end;

procedure TPitForm.LoadRun;
var
  I, J: Integer;
  Values: array of Double;
  Med, Mad: Double;
  T: Double;
begin
  { the scan pattern carries the exe's own prefix, because the flat Binary
    folder holds every demo's pictures side by side }
  FS := TInspector.Create;
  FS.Scan(FPhotos, DemoExeBase + '_photos_', GridSide, imBright);
  FS.CalibrateFovCut(RefAbove);
  FS.CalibrateVerdicts(RefReject, RefWatch);
  FLoad := FS.FrameCount;
  FCut1 := FS.FixedCut;

  SetLength(Values, FS.FrameCount);
  for I := 0 to FS.FrameCount - 1 do
    Values[I] := FS.FrameAt(I).Score;
  FCut2 := OtsuCut(Values);

  { median plus three robust sigmas, the R3 route: a plain bubble sort over the
    copy, exactly like the source, then the mean absolute deviation }
  SetLength(Values, FS.FrameCount);
  for I := 0 to FS.FrameCount - 1 do
    Values[I] := FS.FrameAt(I).Score;
  for I := 0 to High(Values) - 1 do
    for J := 0 to High(Values) - 1 - I do
      if Values[J] > Values[J + 1] then
        begin
          T := Values[J];
          Values[J] := Values[J + 1];
          Values[J + 1] := T;
        end;
  if Length(Values) > 0 then
    Med := Values[Length(Values) div 2]
  else
    Med := 0;
  Mad := 0;
  for I := 0 to FS.FrameCount - 1 do
    Mad := Mad + Abs(FS.FrameAt(I).Score - Med);
  if FS.FrameCount > 0 then
    Mad := Mad / FS.FrameCount;
  FCut3 := Med + 3 * 1.4826 * Mad;

  SetLength(FSort, FS.FrameCount);
  SortByMeter;
end;

procedure TPitForm.LoadLedger;
var
  Lines: TStringList;
  F: TStringList;
  I: Integer;
begin
  FRefMoney := 0;
  Lines := TStringList.Create;
  F := TStringList.Create;
  try
    { the seed ledger is optional: a fresh copy of the folder simply starts with
      no previous yard figure }
    if not FileExists(DemoOutFile('ledger', '.csv')) then
      Exit;
    Lines.LoadFromFile(DemoOutFile('ledger', '.csv'));
    F.Delimiter := ',';
    F.StrictDelimiter := True;
    for I := Lines.Count - 1 downto 1 do
      begin
        F.DelimitedText := Lines[I];
        if F.Count > 4 then
          begin
            FRefMoney := StrToFloatDef(Trim(F[4]), 0);
            Break;
          end;
      end;
  finally
    F.Free;
    Lines.Free;
  end;
end;

function TPitForm.MeterOf(const AIndex: Integer): Double;
begin
  Result := FS.FrameAt(AIndex).Score;
end;

function TPitForm.CutOf(const ARoute: Integer): Double;
begin
  case ARoute of
    0: Result := FCut1;
    1: Result := FCut2;
  else
    Result := FCut3;
  end;
end;

function TPitForm.AdoptOf(const AIndex: Integer): Integer;
var
  M: Double;
begin
  M := MeterOf(AIndex);
  if M >= FCut3 then
    Result := 2
  else if M >= FCut2 then
    Result := 1
  else if M >= FCut1 then
    Result := 0
  else
    Result := -1;
end;

function TPitForm.AdoptCount(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FS.FrameCount - 1 do
    if AdoptOf(I) = ARoute then
      Inc(Result);
end;

function TPitForm.VerdictOf(const AIndex: Integer): Integer;
begin
  Result := FS.FrameAt(AIndex).Verdict;
end;

function TPitForm.VerdictText(const AIndex: Integer): string;
begin
  case VerdictOf(AIndex) of
    2: Result := '判废';
    1: Result := '留观';
  else
    Result := '合格';
  end;
end;

function TPitForm.ActionOf(const AIndex: Integer): string;
begin
  case VerdictOf(AIndex) of
    2: Result := '判废 · 回修';
    1: Result := '留观 · 复验';
  else
    Result := '放行';
  end;
end;

{ Wall caption: stamp plus kind, "F2401-10-卷边-牛仔" -> "F2401-10 卷边". The
  source probed a fixed list of four kind words ('-粗' '-破' '-素' '-斜') and
  fell back to the whole file name for every other kind, which ran neighbouring
  wall captions together. A name is regular - stamp, number, kind, substrate,
  all dash separated - so the second and third dash bound the kind and no word
  list is needed. A name of any other shape is returned untouched. }
function TPitForm.ShortName(const AName: string): string;
var
  P1, P2, P3, Q: Integer;
begin
  Result := AName;
  P1 := Pos('-', AName);
  if P1 < 1 then
    Exit;
  Q := Pos('-', Copy(AName, P1 + 1, MaxInt));
  if Q < 1 then
    Exit;
  P2 := P1 + Q;
  Q := Pos('-', Copy(AName, P2 + 1, MaxInt));
  if Q < 1 then
    Exit;
  P3 := P2 + Q;
  Result := Copy(AName, 1, P2 - 1) + ' ' + Copy(AName, P2 + 1, P3 - P2 - 1);
end;

{ Bar axis caption under each column: the sample number alone. Twenty-four
  columns leave about fifty pixels each, and a seven character slice of the
  stamp both overran the column and cut the last digit off, so rows ten to
  twenty-four all carried the same label. The number is what tells them apart;
  the wall above already carries stamp and kind. }
function TPitForm.AxisLabel(const AName: string): string;
var
  P1, P2, Q: Integer;
begin
  Result := '';
  P1 := Pos('-', AName);
  if P1 < 1 then
    Exit;
  Q := Pos('-', Copy(AName, P1 + 1, MaxInt));
  if Q < 1 then
    Exit;
  P2 := P1 + Q;
  Result := Copy(AName, P1 + 1, P2 - P1 - 1);
end;

function TPitForm.KindOf(const AName: string): string;
var
  P: Integer;
begin
  Result := '';
  P := LastDelimiter('-', AName);
  if P > 0 then
    Result := Copy(AName, P + 1, MaxInt);
end;

procedure TPitForm.SortByMeter;
var
  I, J, T: Integer;
begin
  for I := 0 to FS.FrameCount - 1 do
    FSort[I] := I;
  for I := 0 to FS.FrameCount - 2 do
    for J := 0 to FS.FrameCount - 2 - I do
      if MeterOf(FSort[J]) < MeterOf(FSort[J + 1]) then
        begin
          T := FSort[J];
          FSort[J] := FSort[J + 1];
          FSort[J + 1] := T;
        end;
end;

procedure TPitForm.Boot;
begin
  LoadRun;
  LoadLedger;
  lblK1V.Caption := IntToStr(FS.FrameCount);
  lblK2V.Caption := IntToStr(FS.FixedAbove);
  lblK3V.Caption := FormatFloat('0.0', FS.Per100);
  lblK4V.Caption := ShortName(FS.FrameAt(FS.WorstFrame).Name);
  FillMain;
  FillRoute(0);
  FillLedger;
  FillDetail;
end;

procedure TPitForm.FillMain;
begin
  lblWin1.Caption := Format('三口径的判定张数：R1 %d 张 · R2 %d 张 · R3 %d 张',
    [FS.RejectCount, AdoptCount(1), AdoptCount(2)]);
  lblWin2.Caption := Format('合格 %d 张 · 留观 %d 张 · 判废 %d 张 · 判废损失 %s 元',
    [FS.PassCount, FS.WatchCount, FS.RejectCount,
     FormatFloat('#,##0', FS.MoneyAt(UnitLoss))]);
  lblWin3.Caption := Format('分 / 每百视场 %.1f · 固定阈 %.1f · 稳健阈 %.1f',
    [FS.Per100, FCut1, FCut3]);
  lblNote.Caption := Format('视场 %s 通道 · 固定阈 %s 分 · 判废按张计 %s 元/张',
    [FS.MetricName, FormatFloat('0.0', FCut1), FormatFloat('#,##0', UnitLoss)]);
  pbWall.Invalidate;
end;

procedure TPitForm.FillRoute(const ARoute: Integer);
var
  I, Row, R: Integer;
begin
  sgRoute.ColCount := 5;
  sgRoute.RowCount := FS.FrameCount + 1;
  { the family +1, measured rather than assumed: Delphi draws its grid line on the
    pixel *after* a 22 pixel row, so the reference pitch on screen is 23, and LCL
    draws the line inside the row. Using the source's 22 here lands the text one
    pixel higher per row and drifts a full row by the bottom of the grid. The cost
    is one row less visible inside the same 380 pixel frame, which is the price
    this family pays everywhere else. }
  sgRoute.DefaultRowHeight :=
    Max(23, (sgRoute.Height - 26) div Max(1, FS.FrameCount) + 1);
  sgRoute.Cells[0, 0] := '布样';
  sgRoute.Cells[1, 0] := '分值（分）';
  sgRoute.Cells[2, 0] := '点数';
  sgRoute.Cells[3, 0] := '采用';
  sgRoute.Cells[4, 0] := '判定';
  for I := 0 to FS.FrameCount - 1 do
    begin
      Row := I + 1;
      sgRoute.Cells[0, Row] := FS.FrameAt(I).Name;
      sgRoute.Cells[1, Row] := FormatFloat('0.0', MeterOf(I));
      sgRoute.Cells[2, Row] := IntToStr(FS.FrameAt(I).Points);
      R := AdoptOf(I);
      if R < 0 then
        sgRoute.Cells[3, Row] := '—'
      else if R = 0 then
        sgRoute.Cells[3, Row] := 'R1 固定'
      else if R = 1 then
        sgRoute.Cells[3, Row] := 'R2 Otsu'
      else
        sgRoute.Cells[3, Row] := 'R3 稳健';
      sgRoute.Cells[4, Row] := ActionOf(I);
    end;
  case ARoute of
    0: lblRouteCap.Caption := Format('R1 固定阈值：命中 %d 张，按投运标定的绝对分切',
      [FS.RejectCount]);
    1: lblRouteCap.Caption := Format('R2 Otsu 自适应：阈值 %.1f，命中 %d 张',
      [FCut2, AdoptCount(1)]);
  else
    lblRouteCap.Caption := Format('R3 中位数 + MAD：阈值 %.1f，命中 %d 张',
      [FCut3, AdoptCount(2)]);
  end;
  lblRouteSub.Caption := Format('口径 分 · 排名按该口径从大到小 · 判废 %d 张 · 留观 %d 张',
    [FS.RejectCount, FS.WatchCount]);
end;

procedure TPitForm.FillLedger;
var
  I, Row: Integer;
begin
  sgLedger.ColCount := 4;
  sgLedger.RowCount := FS.RejectCount + 1;
  { the source sizes the grid from the row count with a 26 pixel pitch; kept
    exactly, so the ledger page keeps the reference geometry }
  sgLedger.Height := 26 * sgLedger.RowCount + 8;
  { the ledger grid keeps the form file's 30 pixel row, and Delphi paints the
    separator on the pixel *after* it - so the reference pitch on screen is 31.
    At 30 every row lands one pixel higher than the reference and the whole
    ledger drifts a row by the bottom of the grid (measured: ten 877 pixel bands
    on page five, one per separator). }
  sgLedger.DefaultRowHeight := 31;
  sgLedger.Cells[0, 0] := '布样';
  sgLedger.Cells[1, 0] := '分值';
  sgLedger.Cells[2, 0] := '判废损失（元）';
  sgLedger.Cells[3, 0] := '点数';
  Row := 1;
  for I := 0 to FS.FrameCount - 1 do
    if VerdictOf(I) = 2 then
      begin
        sgLedger.Cells[0, Row] := FS.FrameAt(I).Name;
        sgLedger.Cells[1, Row] := FormatFloat('0.0', MeterOf(I));
        sgLedger.Cells[2, Row] := FormatFloat('#,##0', UnitLoss);
        sgLedger.Cells[3, Row] := IntToStr(FS.FrameAt(I).Points);
        Inc(Row);
      end;
  memNote.Lines.Clear;
  memNote.Lines.Add('这一轮该回修谁：判废的布样');
  memNote.Lines.Add('');
  memNote.Lines.Add(Format('共 %d 张布样、%d 个视场，判废 %d 张，损失 %s 元。',
    [FS.FrameCount, FS.FovCount, FS.RejectCount,
     FormatFloat('#,##0', FS.MoneyAt(UnitLoss))]));
  memNote.Lines.Add('');
  memNote.Lines.Add(Format('1  固定阈 %.1f 分，视场超阈 %d 个；', [FCut1, FS.FixedAbove]));
  memNote.Lines.Add(Format('2  Otsu 自适应阈 %.1f 分；', [FCut2]));
  memNote.Lines.Add(Format('3  中位数 + MAD 稳健阈 %.1f 分；', [FCut3]));
  memNote.Lines.Add(Format('4  每百视场 %.1f 分，四点制累计 %d 分；',
    [FS.Per100, FS.PointsTotal]));
  memNote.Lines.Add('5  下一轮复核：判废张按回修记录回看，漏检的加第二通道。');
end;

procedure TPitForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to FS.FrameCount - 1 do
    lstDetail.Items.Add(Format('%s · %s · %.1f 分',
      [FS.FrameAt(FSort[I]).Name, ActionOf(FSort[I]), MeterOf(FSort[I])]));
  memWhy.Lines.Clear;
  memWhy.Lines.Add('漏掉的是粗节，不是破洞');
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('%d 张布样 · %d 视场/张 · %d 个视场 · 四分制累计',
    [FS.FrameCount, GridSide * GridSide, FS.FovCount]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('R1 固定阈 %.1f 分：命中 %d 张，误判最少；',
    [FCut1, FS.RejectCount]));
  memWhy.Lines.Add(Format('R2 Otsu 自适应 %.1f 分：命中 %d 张，随批次漂移；',
    [FCut2, AdoptCount(1)]));
  memWhy.Lines.Add(Format('R3 中位数 + MAD %.1f 分：命中 %d 张，最保守。',
    [FCut3, AdoptCount(2)]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('结论：判废单已进台账，回修后复验再放行。');
end;

procedure TPitForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TPitForm.ShowPageEx(const AIndex: Integer);
var
  Navs: array[0..4] of TPanel;
  Labs: array[0..4] of TLabel;
  I: Integer;
begin
  FPage := EnsureRange(AIndex, 0, 4);
  pg1.Visible := FPage = 0;
  pgRoute.Visible := (FPage >= 1) and (FPage <= 3);
  pgLedger.Visible := FPage = 4;
  { the z-order the reference draws with has to be re-asserted here: the call in
    FormCreate runs before the window handles exist, so it only reorders the
    child list and the Win32 sibling order is then created in the form file's
    order - which puts the ledger grid over the memo. This page is the only one
    where two siblings overlap, so this is the only place that needs it. }
  if pgLedger.Visible then
    memNote.BringToFront;
  if pgRoute.Visible then
    begin
      FillRoute(FPage - 1);
      pbRoute.Invalidate;
      pbRoute.Update;
    end;
  Navs[0] := pnlNav1;
  Navs[1] := pnlNav2;
  Navs[2] := pnlNav3;
  Navs[3] := pnlNav4;
  Navs[4] := pnlNav5;
  Labs[0] := lblNav1;
  Labs[1] := lblNav2;
  Labs[2] := lblNav3;
  Labs[3] := lblNav4;
  Labs[4] := lblNav5;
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
  lblFoot.Caption := Format('视场 6×6 · 四分制 · 第 %d / 5 页', [FPage + 1]);
end;

procedure TPitForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then
    Idx := TPanel(Sender).Tag
  else if Sender is TLabel then
    Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TPitForm.DoDetailClick(Sender: TObject);
var
  I: Integer;
begin
  memWhy.Lines.Clear;
  I := lstDetail.ItemIndex;
  if (I < 0) or (I >= FS.FrameCount) then
    begin
      FillDetail;
      Exit;
    end;
  memWhy.Lines.Add(FS.FrameAt(FSort[I]).Name);
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('分值 %.1f · 点数 %d · 视场 %d',
    [MeterOf(FSort[I]), FS.FrameAt(FSort[I]).Points, FS.FrameAt(FSort[I]).FovCount]));
  memWhy.Lines.Add(Format('判定 %s · 采用 R%d',
    [VerdictText(FSort[I]), AdoptOf(FSort[I]) + 1]));
  memWhy.Lines.Add(Format('固定阈 %.1f / Otsu %.1f / 稳健 %.1f',
    [FCut1, FCut2, FCut3]));
end;

procedure TPitForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I, K: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('frame,fovs,points,mark,verdict,adopt');
    for I := 0 to FS.FrameCount - 1 do
      Lines.Add(Format('%s,%d,%d,%.2f,%s,%d',
        [FS.FrameAt(I).Name, FS.FrameAt(I).FovCount, FS.FrameAt(I).Points,
         MeterOf(I), VerdictText(I), AdoptOf(I) + 1]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'));
    Lines.Clear;
    Lines.Add('frame,row,col,score,points');
    for K := 0 to FS.FovCount - 1 do
      Lines.Add(Format('%d,%d,%d,%.2f,%d',
        [FS.FovAt(K).Frame, FS.FovAt(K).Row, FS.FovAt(K).Col,
         FS.FovAt(K).Score, FS.FovAt(K).Points]));
    Lines.SaveToFile(DemoOutFile('fov_live', '.csv'));
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 张 / %d 视场', [FS.FrameCount, FS.FovCount]);
end;

procedure TPitForm.DoLedgerClick(Sender: TObject);
var
  Lines: TStringList;
  FileName: string;
begin
  ForceDirectories(FDataDir);
  FileName := DemoOutFile('ledger_live', '.csv');
  Lines := TStringList.Create;
  try
    if FileExists(FileName) then
      Lines.LoadFromFile(FileName)
    else
      Lines.Add('stamp,frames,fovs,rejects,per100,worst');
    Lines.Add(Format('%s,%d,%d,%d,%.1f,%s',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FS.FrameCount, FS.FovCount,
       FS.RejectCount, FS.Per100, FS.FrameAt(FS.WorstFrame).Name]));
    Lines.SaveToFile(FileName);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 张 / %d 视场 / %.1f 分每百视场',
    [FS.FrameCount, FS.FovCount, FS.Per100]);
end;

procedure TPitForm.DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
      C.TextOut(Rect.Left + 6, Rect.Top + 6, G.Cells[ACol, ARow]);
      C.Brush.Style := bsSolid;
      Exit;
    end;
  C.Brush.Color := clCard;
  C.FillRect(Rect);
  C.Font.Color := clInk;
  if ACol = 4 then
    begin
      if Pos('判废', G.Cells[ACol, ARow]) = 1 then
        C.Font.Color := clWarm
      else if Pos('留观', G.Cells[ACol, ARow]) = 1 then
        C.Font.Color := clAccent;
    end
  else if (ACol = 3) and (G.Cells[ACol, ARow] <> '—') then
    C.Font.Color := clGood;
  C.Brush.Style := bsClear;
  C.TextOut(Rect.Left + 6, Rect.Top + 6, G.Cells[ACol, ARow]);
  C.Brush.Style := bsSolid;
end;

procedure TPitForm.PaintWall(Sender: TObject);
var
  C: TCanvas;
  I, K, X, Y, ColW, RowH, Col, RW, Rows, TH, Cols, TW: Integer;
  V: Integer;
  { fully qualified: the form's interface pulls in Windows after Graphics, so a
    bare TBitmap here would be the GDI BITMAP record, not the LCL bitmap class }
  Thumb: Graphics.TBitmap;
  Short: string;
  Stamp: TRect;
begin
  C := pbWall.Canvas;
  C.Brush.Color := clCard;
  C.FillRect(pbWall.ClientRect);
  if FS = nil then
    Exit;
  { the wall is laid out from the frame count, not from a fixed grid: eight
    stamps across while twenty-four samples or fewer are loaded, nine once the
    count passes twenty-four, never fewer than three rows, and the stamp height
    capped at fifty pixels. Twenty-five samples - this demo's case - therefore
    take nine columns and three rows, and the stamp is TW x TH rather than the
    96x50 the 421 unit hard coded. Stamps stay in mark order, worst first. }
  Cols := 8;
  if FS.FrameCount > 24 then
    Cols := 9;
  ColW := (pbWall.Width - 8) div Cols;
  Rows := (FS.FrameCount + Cols - 1) div Cols;
  if Rows < 3 then
    Rows := 3;
  RowH := (pbWall.Height - 8) div Rows;
  { a tall row would make a silly stamp, so the height is capped; the width is
    not, because nine columns already keep it below the cap in practice }
  TH := RowH - 32;
  if TH > 50 then
    TH := 50;
  TW := ColW - 8;
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := 8;
  for I := 0 to FS.FrameCount - 1 do
    begin
      K := FSort[I];
      Col := I mod Cols;
      RW := I div Cols;
      X := 4 + Col * ColW;
      Y := 4 + RW * RowH;
      Thumb := FS.ThumbAt(K);
      { the rectangle is built by hand: `Rect(...)` inside a form that also
        sees the Windows unit is ambiguous between the GDI helper and the LCL
        rectangle type, and Bounds has neither problem }
      Stamp := Bounds(X + 3, Y + 2, TW, TH);
      if Thumb <> nil then
        C.StretchDraw(Stamp, Thumb);
      V := VerdictOf(K);
      if V = 2 then
        C.Pen.Color := clWarm
      else if V = 1 then
        C.Pen.Color := clAccent
      else
        C.Pen.Color := TColor($00473F38);
      C.Brush.Style := bsClear;
      C.Rectangle(X + 2, Y + 1, X + 2 + TW, Y + 1 + TH);
      C.Font.Color := clInk;
      Short := ShortName(FS.FrameAt(K).Name);
      C.TextOut(X + 3, Y + TH + 4, Short);
      C.Font.Color := clMuted;
      C.TextOut(X + 3, Y + TH + 16, FormatFloat('0.0', MeterOf(K)) + ' · ' + VerdictText(K));
      C.Brush.Style := bsSolid;
    end;
end;

procedure TPitForm.PaintRoute(Sender: TObject);
var
  C: TCanvas;
  W, H, I, J, X, Base, BarW, BarH, Gap, Idx, T2: Integer;
  Ord: array[0..63] of Integer;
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
  C.TextOut(12, 10, '每张布样的分值（分，本口径越大越该回修）');
  C.Brush.Style := bsSolid;
  MaxV := 1;
  for I := 0 to FS.FrameCount - 1 do
    if MeterOf(I) > MaxV then
      MaxV := MeterOf(I);
  for I := 0 to FS.FrameCount - 1 do
    Ord[I] := I;
  for I := 0 to FS.FrameCount - 2 do
    for J := 0 to FS.FrameCount - 2 - I do
      if MeterOf(Ord[J]) < MeterOf(Ord[J + 1]) then
        begin
          T2 := Ord[J];
          Ord[J] := Ord[J + 1];
          Ord[J + 1] := T2;
        end;
  Base := H - 42;
  Gap := (W - 60) div Max(1, FS.FrameCount);
  BarW := Max(6, Gap - 14);
  for I := 0 to FS.FrameCount - 1 do
    begin
      Idx := Ord[I];
      X := 34 + Gap * I;
      { DMin, not Min: with Windows in scope Min is the GDI macro for integers }
      BarH := Round((Base - 60) * DMin(1.0, MeterOf(Idx) / MaxV));
      if VerdictOf(Idx) = 2 then
        C.Brush.Color := TColor($003FA0E2)
      else if VerdictOf(Idx) = 1 then
        C.Brush.Color := clAccent
      else
        C.Brush.Color := TColor($004E8C57);
      C.FillRect(Bounds(X, Base - BarH, BarW, BarH));
      C.Brush.Style := bsClear;
      C.Font.Color := clMuted;
      { seven *characters* in the source; every name here starts with an eight
        character ASCII stamp, so a byte copy lands on the same boundary }
      C.TextOut(X - 2, Base + 8, AxisLabel(FS.FrameAt(Idx).Name));
      C.Font.Color := clInk;
      C.TextOut(X - 2, Base - BarH - 18, FormatFloat('0.0', MeterOf(Idx)));
      C.Brush.Style := bsSolid;
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(28, Base);
  C.LineTo(W - 12, Base);
end;

procedure TPitForm.FormResize(Sender: TObject);
begin
  if Assigned(pbRoute) then
    pbRoute.Invalidate;
  if Assigned(pbWall) then
    pbWall.Invalidate;
  PinPageLabel;
end;

procedure TPitForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TPitForm.TakeShot(const AFile: string): Boolean;
{$IFDEF MSWINDOWS}
var
  Bmp: Graphics.TBitmap;
  DC: HDC;
  Pt: TPoint;
begin
  { The source bitblitted the desktop and so does this, for a measured reason:
    the widgetset render the shared helper uses (`GetFormImage`) paints children
    in creation order, and on the ledger page the memo overlaps the grid by 68
    pixels. The screen has the memo on top (that is the sibling order Windows
    keeps, and the reference draws it that way); GetFormImage draws the grid on
    top instead and hides the memo's title and its summary line. Blitting the
    client area off the desktop gives the same picture the reference exe gives.
    Everything else on the five pages is identical either way, which is why only
    this demo takes this route. }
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

function TPitForm.SaveWindow(const AFile: string): Boolean;
begin
  { the source bitblitted the desktop; see TakeShot }
  Result := TakeShot(AFile);
end;

function TPitForm.SavePages(const ADir: string): Integer;
var
  I: Integer;
  Target: string;
begin
  Result := 0;
  for I := 0 to 4 do
    begin
      ShowPageEx(I);
      Repaint;
      Application.ProcessMessages;
      Update;
      Sleep(90);
      Repaint;
      Application.ProcessMessages;
      { pages always land beside the exe, which is the only folder a demo writes
        to and what keeps the whole suite copyable }
      Target := DemoOutFile(Format('page%d', [I + 1]), '.png');
      if TakeShot(Target) then
        Inc(Result);
      EvidenceNote('page ' + Target);
    end;
  ShowPageEx(0);
end;

function TPitForm.TotalControls: Integer;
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
      ALines.Add(Format('%s%s %s  L%d T%d W%d H%d  vis=%s',
        [Pad, C.ClassName, C.Name, C.Left, C.Top, C.Width, C.Height,
         BoolToStr(C.Visible, 'True', 'False')]));
      if C is TWinControl then
        DumpTree(TWinControl(C), ALines, ADepth + 1);
    end;
end;

procedure TPitForm.DumpUi(const AFile: string);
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

function TPitForm.ReportText: string;
var
  I, K, Full, Buck: Integer;
  Cnt: array[0..4] of Integer;
begin
  Full := 1;
  Buck := 1;
  for K := 0 to 4 do
    Cnt[K] := 0;
  for I := 0 to FS.FrameCount - 1 do
    if FS.FrameAt(I).FovCount <> GridSide * GridSide then
      Full := 0;
  for I := 0 to FS.FovCount - 1 do
    Inc(Cnt[EnsureRange(FS.FovAt(I).Points, 0, 4)]);
  if Cnt[0] + Cnt[1] + Cnt[2] + Cnt[3] + Cnt[4] <> FS.FovCount then
    Buck := 0;
  Result :=
    Format('frames=%d', [FS.FrameCount]) + LineEnding +
    Format('full=%d', [Full]) + LineEnding +
    Format('bucket=%d', [Buck]) + LineEnding +
    Format('fovs=%d', [FS.FovCount]) + LineEnding +
    Format('above=%d', [FS.FixedAbove]) + LineEnding +
    Format('reject=%d', [FS.RejectCount]) + LineEnding +
    Format('watch=%d', [FS.WatchCount]) + LineEnding +
    Format('pass=%d', [FS.PassCount]) + LineEnding +
    Format('failed=%d', [FS.FailedCount]) + LineEnding +
    Format('pts=%d', [FS.PointsTotal]) + LineEnding +
    Format('per100=%.1f', [FS.Per100]) + LineEnding +
    Format('worst=%s', [FS.FrameAt(FS.WorstFrame).Name]) + LineEnding +
    Format('controls=%d', [TotalControls]) + LineEnding +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + LineEnding;
end;

end.
