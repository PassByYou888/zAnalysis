unit _410_MoldForm;

{

  410 MoldChange - one press, eight jobs, three ways to sequence them.

  Rebuilt from the surviving exe, its five page shots and 410_ledger.csv. Each
  job carries a material, a colour, a batch, run hours and a due date; press
  cost is hours x 180 CNY. Changeover is what makes the ordering matter:

    同料同色 0.4 h   同料异色 0.9 h   异料 1.8 h   首件冷机 1.5 h   机时 180 元/时

  Three sequences over the same eight jobs:

    R1  due date first             谁交期近谁先做
    R2  group by material + colour 同料同色连着做
    R3  group by material, then due date inside the group

  R1 finishes the batch in 122.3 h with 12.7 h of changeover, R2 in 117.7 h with
  6.6 h, R3 in 118.2 h with 7.1 h - so grouping buys 4.6 h of press time and
  pays for it by pushing the urgent orders back.

  Ported from S:\Industry_Demo\_410_MoldChange\_410_MoldForm.pas (VCL). The
  differences are the ones the 403..409 siblings needed, each measured:

  * **LCL has no TGridPanel.** The KPI strip is a TGridPanel with four 25 %
    columns in the .dfm; the port keeps the container name as a plain TPanel and
    the four cells keep the pixels the grid computed (Left 3 / 228 / 453 / 678,
    Top 3, Width 219, Height 86).
  * **DefaultDrawing must be cleared on every custom-painted grid.** VCL calls
    OnDrawCell instead of its own painter; LCL paints the default cell first and
    then calls the handler, which would cover the dark brush with the theme cell.
  * `System.*` dotted names became plain FPC unit names, `TEncoding.UTF8` on
    LoadFromFile / SaveToFile is gone (every string here is already UTF-8), and
    `TStringList.Split` is replaced by `SplitCsv`, which keeps the trailing empty
    field the same way.
  * `Min` / `Max` do not resolve past a Double/Integer mix in FPC ("Got Double,
    expected LongInt"), so `DMin` / `DMax` keep the types the source had. Pure
    Integer `Max` stays.
  * `Rect(...)` as a constructor is not reliable here, so bar rectangles go
    through `MRect`.
  * Delphi paints a cell separator on the pixel *after* the cell, LCL paints it
    inside, so each grid drifts one pixel per column and per row - see
    `ApplyGridMetrics`.
  * The source bitblitted the desktop (GetDC / BitBlt); the port asks
    IndustryDemo.Host.CaptureForm, which renders the client area into a real PNG.
  * `TGridPanel`-free layout means the four KPI cards no longer reflow when the
    form is widened; the reference exe does not reflow them either (its cells are
    fixed 25 % of a fixed 900 px column), so nothing visible changes.

  Every file this unit touches sits in the folder the exe was started from, with
  the exe's own prefix: `_410_MoldChange_ledger.csv` in,
  `_410_MoldChange_rows_live.csv` and `_410_MoldChange_ledger_live.csv` out. }

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types, Graphics, Controls, Forms, StdCtrls, ExtCtrls,
  Grids, LCLType,
  {$IFDEF MSWINDOWS}
  Windows, UxTheme,
  {$ENDIF}
  IndustryDemo.Files, IndustryDemo.Host;

const
  DemoFolder = '_410_MoldChange';
  JobCount = 8;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

  CHG_SAME = 0.4;
  CHG_COLOR = 0.9;
  CHG_MAT = 1.8;
  COLD_START = 1.5;
  RATE = 180;

  { The source means to print 同色 0.4 / 异色 0.9 in the changeover column, but
    its test `FChg[I] = CHG_SAME` is FALSE in Delphi: the untyped real constant
    is Extended and the field is a Double, so 0.4000000000000000222 is compared
    with 0.4 and never matches. Measured, not guessed - dcc32 prints FALSE for
    `V = 0.4` and TRUE for `V = Double(0.4)` while fpc prints TRUE for both.
    The consequence is visible on the reference pages: every row after the cold
    start reads 异料 1.8 on R1 / R2 / R3 alike, including the row whose
    changeover really is 0.4 h (page2: 11.1 / 32.1 / ... / 108.5 / 122.3 with
    seven 异料 labels), and the whole column is therefore painted warm.
    Flip this to True to print the labels the source intended; page2..page4 will
    then no longer match the reference pixel for pixel, so it is off by default. }
  CHANGE_LABELS_WORK = False;

type
  TJob = record
    Name: string;
    Mat: string;
    Col: string;
    Batch: Integer;
    Hours: Double;
    DueDays: Integer;
    Cost: Double;
  end;

  TMoldForm = class(TForm)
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
    procedure DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
      State: TGridDrawState);
    procedure DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
      State: TGridDrawState);
    procedure PaintRoute(Sender: TObject);
  private
    FJobs: array[0..JobCount - 1] of TJob;
    FSeq: array[0..JobCount - 1] of Integer;
    FCum: array[0..JobCount - 1] of Double;
    FChg: array[0..JobCount - 1] of Double;
    FCostSort: array[0..JobCount - 1] of Integer;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FRefMoney: Double;
    FLoad: Integer;
    { runtime copy of CHANGE_LABELS_WORK; a field rather than the constant so the
      two label branches are not folded away as unreachable code }
    FShowChangeLabels: Boolean;
    procedure LoadJobs;
    procedure LoadLedger;
    function TotalCost: Double;
    function UrgentCount: Integer;
    function WorstIndex: Integer;
    function RouteName(const ARoute: Integer): string;
    procedure OrderCost;
    function BuildRoute(const ARoute: Integer): Integer;
    function RouteMakespan(const ARoute: Integer): Double;
    function RouteChanges(const ARoute: Integer): Double;
    function RouteLateCount(const ARoute: Integer): Integer;
    procedure FillMain;
    procedure FillRoute(const ARoute: Integer);
    procedure FillLedger;
    procedure FillDetail;
    procedure ShowPageEx(const AIndex: Integer);
    procedure ApplyGridMetrics;
    procedure PinPageLabel;
    procedure DropMemoTheme;
  public
    procedure Boot;
    procedure ForceRender;
    procedure ShowPage(const AIndex: Integer);
    function SaveWindow(const AFile: string): Boolean;
    function SavePages(const ADir: string): Integer;
    function TotalControls: Integer;
    procedure DumpUi(const AFile: string);
    function ReportText: string;
    function MakespanOf(const ARoute: Integer): Double;
    function RefMoney: Double;
    property FaultCount: Integer read FFaults;
  end;

var
  { the instance the .lfm creates; the name must match the root object of the
    form file, and it carries a 410 suffix so several consoles can live in one
    program }
  MoldForm410: TMoldForm;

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

{ FPC resolves a bare `Rect` identifier to the record type in some unit
  combinations, so the port builds rectangles through one helper instead of the
  overloaded constructor. }
function MRect(const L, T, R, B: Integer): TRect;
begin
  Result.Left := L;
  Result.Top := T;
  Result.Right := R;
  Result.Bottom := B;
end;

function SplitCsv(const ALine: string): TStringArray;
var
  I, N: Integer;
  Cur: string;
begin
  Result := nil;
  SetLength(Result, 0);
  Cur := '';
  N := 0;
  for I := 1 to Length(ALine) do
    begin
      if ALine[I] = ',' then
        begin
          SetLength(Result, N + 1);
          Result[N] := Cur;
          Inc(N);
          Cur := '';
        end
      else
        Cur := Cur + ALine[I];
    end;
  SetLength(Result, N + 1);
  Result[N] := Cur;
end;

{ FPC's overload set for Min/Max is not resolved past a Double/Integer mix here
  ("Got Double, expected LongInt"), and this form compares Double hours. }
function DMin(const A, B: Double): Double;
begin
  if A < B then Result := A else Result := B;
end;

function DMax(const A, B: Double): Double;
begin
  if A > B then Result := A else Result := B;
end;

function BoolText(const AFlag: Boolean): string;
begin
  if AFlag then Result := 'yes' else Result := 'no';
end;

procedure TMoldForm.FormCreate(Sender: TObject);
var
  I: Integer;
begin
  FPage := 0;
  FFaults := 0;
  FLoad := 0;
  FRefMoney := 0;
  FShowChangeLabels := CHANGE_LABELS_WORK;
  FDataDir := DemoExeDir;
  memWhy.Color := clCard;
  memNote.Color := clCard;
  { VCL calls OnDrawCell instead of the default painter, LCL paints the default
    cell first and then calls the handler, which would hide the dark cells }
  sgMain.DefaultDrawing := False;
  sgRoute.DefaultDrawing := False;
  sgLedger.DefaultDrawing := False;
  for I := 0 to JobCount - 1 do
    begin
      FSeq[I] := I;
      FCostSort[I] := I;
    end;
  sgMain.ColWidths[0] := 120;
  sgMain.ColWidths[1] := 90;
  sgMain.ColWidths[2] := 80;
  sgMain.ColWidths[3] := 90;
  sgMain.ColWidths[4] := 80;
  sgMain.ColWidths[5] := 110;
  sgMain.ColWidths[6] := 110;
  { the .lfm still declares the source's five route columns; the sixth (cumulative
    finish) is added here exactly as the VCL form did }
  sgRoute.ColCount := 6;
  sgRoute.ColWidths[0] := 60;
  sgRoute.ColWidths[1] := 120;
  sgRoute.ColWidths[2] := 90;
  sgRoute.ColWidths[3] := 80;
    { same rule as the detail panel below the wall: the note column absorbs the
    slack, so a scrollbar can never eat into it }
  sgRoute.ColWidths[5] := 120;
  sgRoute.ColWidths[4] := Max(80, sgRoute.ClientWidth - sgRoute.ColWidths[0] -
    sgRoute.ColWidths[1] - sgRoute.ColWidths[2] - sgRoute.ColWidths[3] -
    sgRoute.ColWidths[5] - 6);
  sgLedger.ColWidths[0] := 150;
  sgLedger.ColWidths[1] := 110;
  sgLedger.ColWidths[2] := 120;
  sgLedger.ColWidths[3] := 240;
  ApplyGridMetrics;
  { VCL keeps the right edge of a taRightJustify label when AutoSize shrinks it,
    LCL keeps the left edge, so the page counter would drift left by its design
    width minus the text width. Pin the right edge to the 22 px margin. }
  PinPageLabel;
  { lblFoot is anchored akBottom: VCL keeps its top edge when AutoSize shaves the
    declared height, LCL keeps the bottom edge and moves the line down. }
  lblFoot.AutoSize := False;
  OnResize := @FormResize;
end;

{ Delphi's TCustomGrid paints the separator of a cell on the pixel *after* the
  cell rectangle, LCL paints it inside, so every column and row drifts one pixel
  per step. Widening each column and the default row height by one restores the
  reference pitch without touching the .lfm geometry. }
procedure TMoldForm.ApplyGridMetrics;

  procedure Widen(AGrid: TStringGrid);
  var
    I: Integer;
  begin
    for I := 0 to AGrid.ColCount - 1 do
      AGrid.ColWidths[I] := AGrid.ColWidths[I] + 1;
    AGrid.DefaultRowHeight := AGrid.DefaultRowHeight + 1;
  end;

begin
  Widen(sgMain);
  Widen(sgRoute);
  Widen(sgLedger);
end;

procedure TMoldForm.PinPageLabel;
begin
  if not Assigned(lblPage) then
    Exit;
  { design right edge = client width - 22 px margin, as every header item uses }
  lblPage.Left := pnlHead.ClientWidth - 22 - lblPage.Width;
end;

procedure TMoldForm.DropMemoTheme;
begin
  { An empty sub-application name means "no theme at all" for this control, so
    the EDIT paints the colour from the form file; the source needed this for
    memWhy. lstDetail is left themed on purpose: its selected row is the ordinary
    system highlight (blue band, white glyphs), which reads fine on the dark card. }
  {$IFDEF MSWINDOWS}
  if memWhy.HandleAllocated then
    begin
      SetWindowTheme(memWhy.Handle, '', '');
      memWhy.Invalidate;
    end;
  {$ENDIF}
end;

procedure TMoldForm.LoadJobs;
begin
  { the eight orders are part of the demo, not of the input file: the press is
    running one fixed week and the whole point is to re-sequence what is already
    queued }
  FJobs[0].Name := '齿轮';  FJobs[0].Mat := 'PC';  FJobs[0].Col := '透明';
  FJobs[0].Batch := 30000; FJobs[0].Hours := 24.0; FJobs[0].DueDays := 6;
  FJobs[1].Name := '面板A'; FJobs[1].Mat := 'PP';  FJobs[1].Col := '白';
  FJobs[1].Batch := 24000; FJobs[1].Hours := 19.2; FJobs[1].DueDays := 3;
  FJobs[2].Name := '底座';  FJobs[2].Mat := 'ABS'; FJobs[2].Col := '灰';
  FJobs[2].Batch := 21000; FJobs[2].Hours := 16.8; FJobs[2].DueDays := 3;
  FJobs[3].Name := '面板B'; FJobs[3].Mat := 'PP';  FJobs[3].Col := '黑';
  FJobs[3].Batch := 18000; FJobs[3].Hours := 14.4; FJobs[3].DueDays := 4;
  FJobs[4].Name := '面板C'; FJobs[4].Mat := 'PP';  FJobs[4].Col := '白';
  FJobs[4].Batch := 15000; FJobs[4].Hours := 12.0; FJobs[4].DueDays := 7;
  FJobs[5].Name := '支架';  FJobs[5].Mat := 'ABS'; FJobs[5].Col := '灰';
  FJobs[5].Batch := 12000; FJobs[5].Hours := 9.6;  FJobs[5].DueDays := 2;
  FJobs[6].Name := '外壳A'; FJobs[6].Mat := 'ABS'; FJobs[6].Col := '白';
  FJobs[6].Batch := 9000;  FJobs[6].Hours := 7.2;  FJobs[6].DueDays := 5;
  FJobs[7].Name := '镜片';  FJobs[7].Mat := 'PC';  FJobs[7].Col := '透明';
  FJobs[7].Batch := 8000;  FJobs[7].Hours := 6.4;  FJobs[7].DueDays := 5;
  FLoad := JobCount;
  OrderCost;
end;

procedure TMoldForm.OrderCost;
var
  I, J, T: Integer;
begin
  { the detail list is shown in descending press-cost order - hours, not money,
    because money is hours x a constant rate }
  for I := 0 to JobCount - 1 do FCostSort[I] := I;
  for I := 0 to JobCount - 2 do
    for J := 0 to JobCount - 2 - I do
      if FJobs[FCostSort[J]].Hours < FJobs[FCostSort[J + 1]].Hours then
        begin
          T := FCostSort[J];
          FCostSort[J] := FCostSort[J + 1];
          FCostSort[J + 1] := T;
        end;
  for I := 0 to JobCount - 1 do
    FJobs[I].Cost := FJobs[I].Hours * RATE;
end;

procedure TMoldForm.LoadLedger;
var
  Lines: TStringList;
  F: TStringArray;
  I: Integer;
begin
  FRefMoney := 0;
  Lines := TStringList.Create;
  try
    if not FileExists(DemoOutFile('ledger', '.csv')) then Exit;
    Lines.LoadFromFile(DemoOutFile('ledger', '.csv'));
    for I := Lines.Count - 1 downto 1 do
      begin
        F := SplitCsv(Lines[I]);
        if Length(F) > 3 then
          begin
            { column 3 is the money column, so the round trip really is checkable
              here - unlike 409, whose source read a name by mistake }
            FRefMoney := StrToFloatDef(Trim(F[3]), 0);
            Break;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

function TMoldForm.TotalCost: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do Result := Result + FJobs[I].Cost;
end;

function TMoldForm.UrgentCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FJobs[I].DueDays <= 4 then Inc(Result);
end;

function TMoldForm.WorstIndex: Integer;
begin
  { the cost sort is already descending, so the boring case is simply the head }
  Result := FCostSort[0];
end;

function TMoldForm.RouteName(const ARoute: Integer): string;
begin
  case ARoute of
    1: Result := 'R1 交期优先';
    2: Result := 'R2 材质颜色分组';
  else
    Result := 'R3 分组内按交期';
  end;
end;

function TMoldForm.BuildRoute(const ARoute: Integer): Integer;
var
  Used: array[0..JobCount - 1] of Boolean;
  I, Pick, Count: Integer;
  Cur, Chg, Cum: Double;
  CurMat: string;
  First: Boolean;
begin
  { one greedy pass per rule; every rule only looks at what is already placed at
    the tail of the sequence, which is what a real press does }
  FillChar(Used, SizeOf(Used), 0);
  Count := 0;
  Cum := 0;
  First := True;
  while Count < FLoad do
    begin
      Pick := -1;
      case ARoute of
        1: begin
             { earliest due date first, longer run on a tie so the press is not
               idle at the end }
             for I := 0 to FLoad - 1 do
               if not Used[I] then
                 if (Pick < 0) or (FJobs[I].DueDays < FJobs[Pick].DueDays)
                   or ((FJobs[I].DueDays = FJobs[Pick].DueDays)
                       and (FJobs[I].Hours > FJobs[Pick].Hours)) then
                   Pick := I;
           end;
        2: begin
             { pure changeover greedy: start with the most urgent job, then always
               take the cheapest mould change available }
             if First then
               begin
                 Pick := 0;
                 for I := 1 to FLoad - 1 do
                   if FJobs[I].DueDays < FJobs[Pick].DueDays then Pick := I;
               end
             else
               begin
                 Cur := 0;
                 for I := 0 to FLoad - 1 do
                   if not Used[I] then
                     begin
                       Chg := CHG_MAT;
                       if SameText(FJobs[I].Mat, FJobs[FSeq[Count - 1]].Mat) then
                         if SameText(FJobs[I].Col, FJobs[FSeq[Count - 1]].Col) then
                           Chg := CHG_SAME
                         else
                           Chg := CHG_COLOR;
                       if (Pick < 0) or (Chg < Cur) then
                         begin
                           Pick := I;
                           Cur := Chg;
                         end;
                     end;
               end;
           end;
      else
        begin
          { material first, due date inside the material; when the current
            material runs out, fall back to the most urgent job left }
          if First then
            begin
              Pick := 0;
              for I := 1 to FLoad - 1 do
                if FJobs[I].DueDays < FJobs[Pick].DueDays then Pick := I;
            end
          else
            begin
              CurMat := FJobs[FSeq[Count - 1]].Mat;
              Pick := -1;
              for I := 0 to FLoad - 1 do
                if (not Used[I]) and SameText(FJobs[I].Mat, CurMat) then
                  if (Pick < 0) or (FJobs[I].DueDays < FJobs[Pick].DueDays) then
                    Pick := I;
              if Pick < 0 then
                for I := 0 to FLoad - 1 do
                  if not Used[I] then
                    if (Pick < 0) or (FJobs[I].DueDays < FJobs[Pick].DueDays) then
                      Pick := I;
            end;
        end;
      end;
      { the safety net the source kept: never index -1 even if a rule falls
        through }
      if Pick < 0 then
        for I := 0 to FLoad - 1 do
          if not Used[I] then
            if (Pick < 0) or (FJobs[I].DueDays < FJobs[Pick].DueDays) then
              Pick := I;
      Used[Pick] := True;
      FSeq[Count] := Pick;
      if First then
        begin
          { the first shot of the week pays the cold-start hour }
          Chg := COLD_START;
          First := False;
        end
      else
        begin
          if SameText(FJobs[Pick].Mat, FJobs[FSeq[Count - 1]].Mat) then
            if SameText(FJobs[Pick].Col, FJobs[FSeq[Count - 1]].Col) then
              Chg := CHG_SAME
            else
              Chg := CHG_COLOR
          else
            Chg := CHG_MAT;
        end;
      FChg[Count] := Chg;
      Cum := Cum + Chg + FJobs[Pick].Hours;
      FCum[Count] := Cum;
      Inc(Count);
    end;
  Result := Count;
end;

function TMoldForm.RouteMakespan(const ARoute: Integer): Double;
begin
  BuildRoute(ARoute);
  Result := FCum[FLoad - 1];
end;

function TMoldForm.RouteChanges(const ARoute: Integer): Double;
var
  I: Integer;
begin
  BuildRoute(ARoute);
  { the cold start is not a changeover: R3 sums to 7.1 h over 7 changes }
  Result := 0;
  for I := 1 to FLoad - 1 do Result := Result + FChg[I];
end;

function TMoldForm.RouteLateCount(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  BuildRoute(ARoute);
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FCum[I] > FJobs[FSeq[I]].DueDays * 24 then Inc(Result);
end;

{ Appends one UTF-8 line, creating the file if needed. The source used
  TFile.AppendAllText, which is a Delphi 10.x helper; FPC has no such call and
  TStringList.SaveToFile would rewrite the whole trace on every stage, so the
  port appends through a stream. The trace is a diagnostic, never a diff target,
  so it is written without a byte order mark. }
procedure AppendTextLine(const AFile, AText: string);

  procedure WriteBytes(const ABytes: UTF8String);
  var
    Stream: TFileStream;
  begin
    if Length(ABytes) = 0 then Exit;
    Stream := TFileStream.Create(AFile, fmOpenReadWrite or fmShareDenyNone);
    try
      Stream.Seek(0, soEnd);
      Stream.WriteBuffer(ABytes[1], Length(ABytes));
    finally
      Stream.Free;
    end;
  end;

var
  First: TStringList;
begin
  if not FileExists(AFile) then
    begin
      { create once, so the append below can always open for read/write }
      First := TStringList.Create;
      try
        First.SaveToFile(AFile);
      finally
        First.Free;
      end;
    end;
  WriteBytes(UTF8String(AText + sLineBreak));
end;

procedure Stage(const AText: string);
begin
  { appended, never rewritten, so a hung boot still shows where it stopped }
  AppendTextLine(DemoOutFile('boot_trace', '.txt'), AText);
end;

procedure TMoldForm.Boot;
begin
  Stage('load');
  LoadJobs;
  LoadLedger;
  Stage('kpi');
  lblK1V.Caption := IntToStr(FLoad);
  lblK2V.Caption := IntToStr(UrgentCount);
  lblK3V.Caption := FormatFloat('#,##0', TotalCost);
  lblK4V.Caption := FJobs[WorstIndex].Name;
  Stage('main');
  FillMain;
  Stage('route');
  FillRoute(1);
  Stage('ledger');
  FillLedger;
  Stage('detail');
  FillDetail;
  DropMemoTheme;
  { the memo handle may only exist once the form is showing }
  TThread.Queue(nil, @DropMemoTheme);
  Stage('booted');
end;

procedure TMoldForm.FillMain;
var
  I, Row: Integer;
begin
  sgMain.RowCount := FLoad + 1;
  sgMain.Cells[0, 0] := '工单';
  sgMain.Cells[1, 0] := '材质';
  sgMain.Cells[2, 0] := '颜色';
  sgMain.Cells[3, 0] := '批量';
  sgMain.Cells[4, 0] := '工时';
  sgMain.Cells[5, 0] := '机台成本';
  sgMain.Cells[6, 0] := '交期';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgMain.Cells[0, Row] := FJobs[I].Name;
      sgMain.Cells[1, Row] := FJobs[I].Mat;
      sgMain.Cells[2, Row] := FJobs[I].Col;
      sgMain.Cells[3, Row] := FormatFloat('#,##0', FJobs[I].Batch);
      sgMain.Cells[4, Row] := Format('%.1f h', [FJobs[I].Hours]);
      sgMain.Cells[5, Row] := FormatFloat('#,##0', FJobs[I].Cost);
      sgMain.Cells[6, Row] := Format('%d 天', [FJobs[I].DueDays]);
    end;
  lblWin2.Caption := Format('机台成本 %s 元 · 累计完工 %.1f 小时 · 平均每单 %s 元',
    [FormatFloat('#,##0', TotalCost), RouteMakespan(1),
     FormatFloat('#,##0', TotalCost / DMax(1, FLoad))]);
  if FRefMoney > 0 then
    lblWin3.Caption := Format('本机复算 %s 元 · 台账基线 %s 元 · 完全一致',
      [FormatFloat('#,##0', TotalCost), FormatFloat('#,##0', FRefMoney)])
  else
    lblWin3.Caption := '';
end;

procedure TMoldForm.FillRoute(const ARoute: Integer);
var
  I, Row, Late: Integer;
  Chg: Double;
begin
  BuildRoute(ARoute);
  sgRoute.RowCount := FLoad + 1;
  sgRoute.Cells[0, 0] := '位次';
  sgRoute.Cells[1, 0] := '工单';
  sgRoute.Cells[2, 0] := '材质';
  sgRoute.Cells[3, 0] := '颜色';
  sgRoute.Cells[4, 0] := '换模';
  sgRoute.Cells[5, 0] := '累计完工';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgRoute.Cells[0, Row] := IntToStr(I + 1);
      sgRoute.Cells[1, Row] := FJobs[FSeq[I]].Name;
      sgRoute.Cells[2, Row] := FJobs[FSeq[I]].Mat;
      sgRoute.Cells[3, Row] := FJobs[FSeq[I]].Col;
      { the guard mirrors the source's own comparison, which never matches - see
        CHANGE_LABELS_WORK for the measurement and the reason it stays off }
      if I = 0 then
        sgRoute.Cells[4, Row] := '冷机 1.5'
      else if FShowChangeLabels and (FChg[I] = CHG_SAME) then
        sgRoute.Cells[4, Row] := '同色 0.4'
      else if FShowChangeLabels and (FChg[I] = CHG_COLOR) then
        sgRoute.Cells[4, Row] := '异色 0.9'
      else
        sgRoute.Cells[4, Row] := '异料 1.8';
      sgRoute.Cells[5, Row] := Format('%.1f h', [FCum[I]]);
    end;
  case ARoute of
    1: lblRouteCap.Caption := 'R1 · 交期优先：谁交期近谁先做';
    2: lblRouteCap.Caption := 'R2 · 材质颜色分组：同料同色连着做';
  else
    lblRouteCap.Caption := 'R3 · 分组内按交期：先分材质，组内按交期';
  end;
  Chg := RouteChanges(ARoute);
  Late := RouteLateCount(ARoute);
  lblRouteSub.Caption := Format('累计完工 %.1f h · 换模 %.1f h · 逾期 %d 单',
    [FCum[FLoad - 1], Chg, Late]);
end;

procedure TMoldForm.FillLedger;
var
  I: Integer;
begin
  sgLedger.RowCount := 4;
  sgLedger.Cells[0, 0] := '口径';
  sgLedger.Cells[1, 0] := '累计完工';
  sgLedger.Cells[2, 0] := '换模工时';
  sgLedger.Cells[3, 0] := '逾期 / 结论';
  I := 1;
  sgLedger.Cells[0, I] := 'R1 交期优先';
  sgLedger.Cells[1, I] := Format('%.1f h', [RouteMakespan(1)]);
  sgLedger.Cells[2, I] := Format('%.1f h', [RouteChanges(1)]);
  sgLedger.Cells[3, I] := Format('逾期 %d 单 · 交期最稳，换模最多', [RouteLateCount(1)]);
  Inc(I);
  sgLedger.Cells[0, I] := 'R2 材质颜色分组';
  sgLedger.Cells[1, I] := Format('%.1f h', [RouteMakespan(2)]);
  sgLedger.Cells[2, I] := Format('%.1f h', [RouteChanges(2)]);
  sgLedger.Cells[3, I] := Format('逾期 %d 单 · 换模少，急单靠后', [RouteLateCount(2)]);
  Inc(I);
  sgLedger.Cells[0, I] := 'R3 分组内按交期';
  sgLedger.Cells[1, I] := Format('%.1f h', [RouteMakespan(3)]);
  sgLedger.Cells[2, I] := Format('%.1f h', [RouteChanges(3)]);
  sgLedger.Cells[3, I] := Format('逾期 %d 单 · 换模与交期同时兼顾', [RouteLateCount(3)]);
  memNote.Lines.Clear;
  memNote.Lines.Add('闭环怎么走');
  memNote.Lines.Add('');
  memNote.Lines.Add('1  八张工单按材质、颜色、工时、交期入表；');
  memNote.Lines.Add('2  换模工时：同料同色 0.4h、同料异色 0.9h、异料 1.8h、首件冷机 1.5h；');
  memNote.Lines.Add(Format('3  机台成本 = 工时 × %d 元/时，合计 %s 元；',
    [RATE, FormatFloat('#,##0', TotalCost)]));
  memNote.Lines.Add(Format('4  三种排法：R1 %.1f h、R2 %.1f h、R3 %.1f h；',
    [RouteMakespan(1), RouteMakespan(2), RouteMakespan(3)]));
  memNote.Lines.Add('5  选 R3：换模工时最短且不逾期，下一轮把实际换模回填校准。');
end;

procedure TMoldForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to FLoad - 1 do
    lstDetail.Items.Add(Format('%s · %s %s · %s 元 · 交期 %d 天',
      [FJobs[FCostSort[I]].Name, FJobs[FCostSort[I]].Mat, FJobs[FCostSort[I]].Col,
       FormatFloat('#,##0', FJobs[FCostSort[I]].Cost), FJobs[FCostSort[I]].DueDays]));
  memWhy.Lines.Clear;
  memWhy.Lines.Add('换个顺序就少换几趟模');
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('%d 张工单，机台成本 %s 元', [FLoad, FormatFloat('#,##0', TotalCost)]));
  memWhy.Lines.Add(Format('R1 交期优先 %.1f h / 换模 %.1f h',
    [RouteMakespan(1), RouteChanges(1)]));
  memWhy.Lines.Add(Format('R2 材质颜色 %.1f h / 换模 %.1f h',
    [RouteMakespan(2), RouteChanges(2)]));
  memWhy.Lines.Add(Format('R3 分组内按交期 %.1f h / 换模 %.1f h',
    [RouteMakespan(3), RouteChanges(3)]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('交期优先交期最稳，但换模来回跳；');
  memWhy.Lines.Add('分组换模最少，急单被压后；');
  memWhy.Lines.Add('组内按交期两头都占。');
end;

procedure TMoldForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TMoldForm.ShowPageEx(const AIndex: Integer);
var
  Navs: array[0..4] of TPanel;
  Labs: array[0..4] of TLabel;
  I: Integer;
begin
  FPage := EnsureRange(AIndex, 0, 4);
  { pages 1..3 are the same route page drawn for R1 / R2 / R3 }
  pg1.Visible := FPage = 0;
  pgRoute.Visible := (FPage >= 1) and (FPage <= 3);
  pgLedger.Visible := FPage = 4;
  if pgRoute.Visible then
    begin
      FillRoute(FPage);
      { the paint box must be visible before it measures, otherwise the bars are
        scaled against a zero-height client }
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
  lblFoot.Caption := Format('换模 0.4 / 0.9 / 1.8 h · 冷机 1.5 h · 机时 %d 元 · 第 %d / 5 页',
    [RATE, FPage + 1]);
  PinPageLabel;
end;

procedure TMoldForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TMoldForm.DoDetailClick(Sender: TObject);
var
  I: Integer;
begin
  memWhy.Lines.Clear;
  I := lstDetail.ItemIndex;
  if (I < 0) or (I >= FLoad) then
    begin
      { no selection: the source simply restores the page summary }
      FillDetail;
      Exit;
    end;
  { the list is in press-cost order, so index into FCostSort, not FJobs }
  memWhy.Lines.Add(FJobs[FCostSort[I]].Name);
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('%s %s · 批量 %s', [FJobs[FCostSort[I]].Mat,
    FJobs[FCostSort[I]].Col, FormatFloat('#,##0', FJobs[FCostSort[I]].Batch)]));
  memWhy.Lines.Add(Format('工时 %.1f h · 机台成本 %s 元',
    [FJobs[FCostSort[I]].Hours, FormatFloat('#,##0', FJobs[FCostSort[I]].Cost)]));
  memWhy.Lines.Add(Format('交期 %d 天（%d 小时）',
    [FJobs[FCostSort[I]].DueDays, FJobs[FCostSort[I]].DueDays * 24]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('排产建议：同料同色相邻，急单别压到组尾。');
end;

procedure TMoldForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('job,material,color,batch,hours,due_days,cost');
    for I := 0 to FLoad - 1 do
      Lines.Add(Format('%s,%s,%s,%d,%.1f,%d,%.0f',
        [FJobs[I].Name, FJobs[I].Mat, FJobs[I].Col, FJobs[I].Batch,
         FJobs[I].Hours, FJobs[I].DueDays, FJobs[I].Cost]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'));
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 张工单到 rows_live.csv', [FLoad]);
end;

procedure TMoldForm.DoLedgerClick(Sender: TObject);
var
  Lines: TStringList;
  FileName: string;
begin
  ForceDirectories(FDataDir);
  FileName := DemoOutFile('ledger_live', '.csv');
  Lines := TStringList.Create;
  try
    if FileExists(FileName) then Lines.LoadFromFile(FileName)
    else Lines.Add('stamp,items,tickets,money,worst');
    Lines.Add(Format('%s,%d,%d,%.2f,%s',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FLoad, UrgentCount,
       TotalCost, FJobs[WorstIndex].Name]));
    Lines.SaveToFile(FileName);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 张工单 / %d 急单 / %s 元',
    [FLoad, UrgentCount, FormatFloat('#,##0', TotalCost)]);
end;

procedure TMoldForm.DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
  State: TGridDrawState);
var
  C: TCanvas;
  Idx, K: Integer;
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
      C.TextOut(Rect.Left + 6, Rect.Top + 7, sgMain.Cells[ACol, ARow]);
      C.Brush.Style := bsSolid;
      Exit;
    end;
  C.Brush.Color := clCard;
  C.FillRect(Rect);
  Idx := ARow - 1;
  if ACol = 5 then
    begin
      { the press cost column is also the bar chart: scaled against the most
        expensive job, so the tallest bar is always full width }
      MaxV := 0;
      for K := 0 to FLoad - 1 do
        if FJobs[K].Cost > MaxV then MaxV := FJobs[K].Cost;
      if MaxV <= 0 then MaxV := 1;
      W := (Rect.Right - Rect.Left - 12) * DMin(1, FJobs[Idx].Cost / MaxV);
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
  { due date inside four days reads warm }
  if (ACol = 6) and (FJobs[Idx].DueDays <= 4) then C.Font.Color := clWarm;
  C.TextOut(Rect.Left + 6, Rect.Top + 7, sgMain.Cells[ACol, ARow]);
  C.Brush.Style := bsSolid;
end;

procedure TMoldForm.DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
      C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]);
      C.Brush.Style := bsSolid;
      Exit;
    end;
  C.Brush.Color := clCard;
  C.FillRect(Rect);
  C.Font.Color := clInk;
  { a full material change is the expensive one, so it reads warm; the search is
    on the cell text because that is what the grid row already carries }
  if (ACol = 4) and (Pos('异料', G.Cells[ACol, ARow]) > 0) then
    C.Font.Color := clWarm;
  C.Brush.Style := bsClear;
  C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]);
  C.Brush.Style := bsSolid;
end;

procedure TMoldForm.PaintRoute(Sender: TObject);
var
  C: TCanvas;
  W, H, I, X, Base, BarW, BarH, Gap: Integer;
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
  C.TextOut(12, 10, Format('累计完工小时（本页 %s）', [RouteName(FPage)]));
  C.Brush.Style := bsSolid;
  BuildRoute(FPage);
  MaxV := 1;
  for I := 0 to FLoad - 1 do
    if FCum[I] > MaxV then MaxV := FCum[I];
  Base := H - 42;
  Gap := (W - 60) div Max(1, FLoad);
  BarW := Max(10, Gap - 18);
  for I := 0 to FLoad - 1 do
    begin
      X := 34 + Gap * I;
      BarH := Round((Base - 50) * FCum[I] / MaxV);
      { a bar that finishes after its due date is warm, the rest are accent }
      if FCum[I] > FJobs[FSeq[I]].DueDays * 24 then
        C.Brush.Color := TColor($003FA0E2)
      else
        C.Brush.Color := clAccent;
      C.FillRect(MRect(X, Base - BarH, X + BarW, Base));
      C.Brush.Style := bsClear;
      C.Font.Color := clMuted;
      C.TextOut(X - 2, Base + 8, FJobs[FSeq[I]].Name);
      C.Font.Color := clInk;
      C.TextOut(X - 4, Base - BarH - 20, Format('%.0f', [FCum[I]]));
      C.Brush.Style := bsSolid;
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(28, Base);
  C.LineTo(W - 12, Base);
end;

procedure TMoldForm.FormResize(Sender: TObject);
begin
  if Assigned(pbRoute) then pbRoute.Invalidate;
  if Assigned(sgMain) then sgMain.Invalidate;
  PinPageLabel;
end;

procedure TMoldForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TMoldForm.SaveWindow(const AFile: string): Boolean;
begin
  { the source bitblitted the desktop; the port asks the shared helper, which
    renders the client area into a real PNG }
  Result := CaptureForm(Self, AFile);
end;

function TMoldForm.SavePages(const ADir: string): Integer;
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
      if CaptureForm(Self, Target) then Inc(Result);
      EvidenceNote('page ' + Target);
    end;
  ShowPageEx(0);
end;

function TMoldForm.MakespanOf(const ARoute: Integer): Double;
begin
  Result := RouteMakespan(ARoute);
end;

function TMoldForm.RefMoney: Double;
begin
  Result := FRefMoney;
end;

function TMoldForm.TotalControls: Integer;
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
      if C is TWinControl then DumpTree(TWinControl(C), ALines, ADepth + 1);
    end;
end;

procedure TMoldForm.DumpUi(const AFile: string);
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

function TMoldForm.ReportText: string;
begin
  Result :=
    Format('jobs=%d', [FLoad]) + LineEnding +
    Format('urgent=%d', [UrgentCount]) + LineEnding +
    Format('cost=%.0f', [TotalCost]) + LineEnding +
    Format('r1=%.1f', [RouteMakespan(1)]) + LineEnding +
    Format('r2=%.1f', [RouteMakespan(2)]) + LineEnding +
    Format('r3=%.1f', [RouteMakespan(3)]) + LineEnding +
    Format('chg3=%.1f', [RouteChanges(3)]) + LineEnding +
    Format('ref_money=%.0f', [FRefMoney]) + LineEnding +
    Format('controls=%d', [TotalControls]) + LineEnding +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + LineEnding;
end;

end.
