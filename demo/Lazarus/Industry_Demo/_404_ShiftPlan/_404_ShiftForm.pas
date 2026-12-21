unit _404_ShiftForm;

{

  404 ShiftPlan - how many people each shift needs.

  Rebuilt from the surviving exe, its five page shots and 404_rows.csv. The CSV
  carries 7 days x 3 shifts of traffic, the three routes' head counts, the roster
  that was actually on the floor, the resulting gaps and the overtime booked.

  Route R1  traffic / 100 rounded up: the plain staffing rule
  Route R2  same, plus one more head on weekend peak shifts
  Route R3  the roster that was really scheduled, so the gap is the truth

  Ported from S:\Industry_Demo\_404_ShiftPlan\_404_ShiftForm.pas (VCL). What the
  move forced, each one diagnosed rather than guessed:

  * **LCL has no TGridPanel.** The KPI strip is a TGridPanel with four 25 %
    columns and one row in the .dfm; LCL does not ship it. The port keeps the
    container name and role but makes it a plain TPanel, and the four cells
    pnlK1..pnlK4 keep the geometry the grid computes at the design width
    (Left 3 / 228 / 453 / 678, Width 219, Height 86 - a 225 px cell minus the
    3 px margins). The form pins MinWidth 1360, and the source never reflowed the
    strip either.
  * `System.*` dotted unit names became plain FPC names (fpc 3.2.2 has no
    namespace resolution). `System.IOUtils` is replaced by the IndustryDemo.Files
    helpers plus FileExists / ForceDirectories.
  * `TEncoding.UTF8` on LoadFromFile / SaveToFile is gone: LCL writes the bytes
    it holds and every string here is already UTF-8.
  * `TThread.ForceQueue(nil, procedure ... end, 300)` used an anonymous method and
    a delayed queue, neither of which exists in mode objfpc. The same work is a
    named method, called once directly from Boot and once through
    `TThread.Queue(nil, @DropMemoTheme)` so it also runs after the message loop
    has a window handle to talk about.
  * `TStringList.Split([','])` is a Delphi 10.4 helper; `SplitCsv` below does the
    same thing, including the empty field at the end of a line.
  * The source drew the whole window into a bitmap with GetDC / BitBlt; the port
    uses IndustryDemo.Host.CaptureForm, which renders the window into a real PNG
    (BitBlt of an LCL window returns black).

  Every file this unit touches sits in the folder the exe was started from, with
  the exe's own prefix: `_404_ShiftPlan_404_rows.csv` in, `_404_ShiftPlan_ledger.csv`
  in, `_404_ShiftPlan_rows_live.csv` and `_404_ShiftPlan_ledger_live.csv` out. }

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
  DemoFolder = '_404_ShiftPlan';
  SlotCount = 21;
  HourRate = 42;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

type
  TSlot = record
    Day: string;
    Shift: string;
    Traffic: Integer;
    Need: array[0..2] of Integer;
    Roster: Integer;
    Gap: array[0..2] of Integer;
    Swap: Integer;
    OtHours: Integer;
    OtCost: Double;
  end;

  TShiftForm = class(TForm)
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
    lblGridCap: TLabel;
    sgSlots: TStringGrid;
    pnlWin: TPanel;
    lblWin1: TLabel;
    lblWin2: TLabel;
    lblWin3: TLabel;
    lblNote: TLabel;
    pgRoute: TPanel;
    lblRouteCap: TLabel;
    lblRouteSub: TLabel;
    sgRoute: TStringGrid;
    pbTraffic: TPaintBox;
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
    procedure DrawSlots(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
      State: TGridDrawState);
    procedure DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
      State: TGridDrawState);
    procedure PaintTraffic(Sender: TObject);
  private
    FSlots: array[0..SlotCount - 1] of TSlot;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FLoaded: Integer;
    FRefMoney: Double;
    function ShiftNameOf(const AKey: string): string;
    procedure LoadRows;
    procedure LoadLedger;
    function GapSum(const ARoute: Integer): Integer;
    function NeedSum(const ARoute: Integer): Integer;
    function RosterSum: Integer;
    function HoursTotal: Integer;
    function MoneyTotal: Double;
    function OtHoursTotal: Integer;
    function OtCostTotal: Double;
    function WorstDay: string;
    function TicketsCount: Integer;
    procedure FillSlots;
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
    function GapOf(const AIndex, ARoute: Integer): Integer;
    function NeedOf(const AIndex, ARoute: Integer): Integer;
    function SlotLabel(const AIndex: Integer): string;
    function RefMoney: Double;
    function RosterTotal: Integer;
    function Money: Double;
    function Hours: Integer;
    property FaultCount: Integer read FFaults;
    property Loaded: Integer read FLoaded;
  end;

var
  { the instance the .lfm creates; the name must match the root object of the form
    file, and it carries a 404 suffix so several consoles can live in one program }
  ShiftForm404: TShiftForm;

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

procedure TShiftForm.FormCreate(Sender: TObject);
begin
  FPage := 0;
  FFaults := 0;
  FLoaded := 0;
  FRefMoney := 0;
  FDataDir := DemoExeDir;
  sgSlots.ColWidths[0] := 90;
  sgSlots.ColWidths[1] := 90;
  sgSlots.ColWidths[2] := 100;
  sgSlots.ColWidths[3] := 100;
  sgSlots.ColWidths[4] := 100;
  sgSlots.ColWidths[5] := 100;
  sgSlots.ColWidths[6] := 100;
  sgSlots.ColWidths[7] := 120;
  sgRoute.ColWidths[0] := 180;
  sgRoute.ColWidths[1] := 110;
  sgRoute.ColWidths[2] := 110;
  sgRoute.ColWidths[3] := 110;
    { same rule as the detail panel below the wall: the note column absorbs the
    slack, so a scrollbar can never eat into it }
  sgRoute.ColWidths[5] := 170;
  sgRoute.ColWidths[4] := Max(80, sgRoute.ClientWidth - sgRoute.ColWidths[0] -
    sgRoute.ColWidths[1] - sgRoute.ColWidths[2] - sgRoute.ColWidths[3] -
    sgRoute.ColWidths[5] - 6);
  sgLedger.ColWidths[0] := 170;
  sgLedger.ColWidths[1] := 80;
  sgLedger.ColWidths[2] := 80;
  sgLedger.ColWidths[3] := 120;
  sgLedger.ColWidths[4] := 120;
  ApplyGridMetrics;
  { VCL keeps the right edge of a taRightJustify label when AutoSize shrinks it,
    LCL keeps the left edge, so the page counter would drift left by its design
    width minus the text width. Pin the right edge to the 22 px margin. }
  PinPageLabel;
  { lblFoot is anchored akBottom: VCL keeps its top edge when AutoSize shaves the
    declared height, LCL keeps the bottom edge and moves the line down. Keep the
    declared geometry so the text sits on the row the form file asks for. }
  lblFoot.AutoSize := False;
end;

{ Delphi's TCustomGrid paints the separator of a cell on the pixel *after* the
  cell rectangle, so a 90 px column advances the next column by 91 px.  LCL
  paints the separator inside the cell, so the same 90 px column advances by
  90 px only and every row/column slowly drifts to the left/up.  Widening each
  column and the default row height by one pixel restores the reference pitch
  (columns -> 92/183/284... and rows 261/282/303...) without touching any of the
  cell text or the geometry stored in the .lfm. }
procedure TShiftForm.ApplyGridMetrics;

  procedure Widen(AGrid: TStringGrid);
  var
    I: Integer;
  begin
    for I := 0 to AGrid.ColCount - 1 do
      AGrid.ColWidths[I] := AGrid.ColWidths[I] + 1;
    AGrid.DefaultRowHeight := AGrid.DefaultRowHeight + 1;
  end;

begin
  Widen(sgSlots);
  Widen(sgRoute);
  Widen(sgLedger);
end;
procedure TShiftForm.PinPageLabel;
begin
  if not Assigned(lblPage) then
    Exit;
  { design right edge = client width - 22 px margin, as every header item uses }
  lblPage.Left := pnlHead.ClientWidth - 22 - lblPage.Width;
end;

function TShiftForm.ShiftNameOf(const AKey: string): string;
begin
  if SameText(AKey, 'early') then Exit('早班');
  if SameText(AKey, 'mid') then Exit('中班');
  if SameText(AKey, 'late') then Exit('晚班');
  Result := AKey;
end;

procedure TShiftForm.LoadRows;
var
  Lines: TStringList;
  F: TStringArray;
  I, R: Integer;
begin
  FLoaded := 0;
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(DemoOutFile('404_rows', '.csv'));
    for I := 1 to Min(Lines.Count - 1, SlotCount) do
      begin
        F := SplitCsv(Lines[I]);
        if Length(F) < 13 then Continue;
        R := I - 1;
        FSlots[R].Day := Trim(F[0]);
        FSlots[R].Shift := Trim(F[1]);
        FSlots[R].Traffic := StrToIntDef(Trim(F[2]), 0);
        FSlots[R].Need[0] := StrToIntDef(Trim(F[3]), 0);
        FSlots[R].Need[1] := StrToIntDef(Trim(F[4]), 0);
        FSlots[R].Need[2] := StrToIntDef(Trim(F[5]), 0);
        FSlots[R].Roster := StrToIntDef(Trim(F[6]), 0);
        FSlots[R].Gap[0] := StrToIntDef(Trim(F[7]), 0);
        FSlots[R].Gap[1] := StrToIntDef(Trim(F[8]), 0);
        FSlots[R].Gap[2] := StrToIntDef(Trim(F[9]), 0);
        FSlots[R].Swap := StrToIntDef(Trim(F[10]), 0);
        FSlots[R].OtHours := StrToIntDef(Trim(F[11]), 0);
        FSlots[R].OtCost := StrToFloatDef(Trim(F[12]), 0);
        Inc(FLoaded);
      end;
  finally
    Lines.Free;
  end;
  if FLoaded = 0 then
    raise Exception.Create('404_rows.csv missing or empty: ' + FDataDir);
end;

procedure TShiftForm.LoadLedger;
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
            FRefMoney := StrToFloatDef(Trim(F[3]), 0);
            Break;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

function TShiftForm.NeedSum(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to SlotCount - 1 do Inc(Result, FSlots[I].Need[ARoute - 1]);
end;

function TShiftForm.GapSum(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to SlotCount - 1 do Inc(Result, FSlots[I].Gap[ARoute - 1]);
end;

function TShiftForm.RosterSum: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to SlotCount - 1 do Inc(Result, FSlots[I].Roster);
end;

function TShiftForm.HoursTotal: Integer;
begin
  Result := RosterSum * 8;
end;

function TShiftForm.MoneyTotal: Double;
begin
  Result := HoursTotal * HourRate;
end;

function TShiftForm.OtHoursTotal: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to SlotCount - 1 do Inc(Result, FSlots[I].OtHours);
end;

function TShiftForm.OtCostTotal: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to SlotCount - 1 do Result := Result + FSlots[I].OtCost;
end;

function TShiftForm.WorstDay: string;
var
  I, Best, Sum: Integer;
  D: string;
begin
  { the day whose R1 gap adds up to the most; ties keep the earlier day, exactly
    like the source loop }
  Result := '';
  Best := -1;
  D := '';
  Sum := 0;
  for I := 0 to SlotCount - 1 do
    begin
      if (I > 0) and (FSlots[I].Day <> D) then
        begin
          if Sum > Best then
            begin
              Best := Sum;
              Result := D;
            end;
          Sum := 0;
        end;
      D := FSlots[I].Day;
      Inc(Sum, FSlots[I].Gap[0]);
    end;
  if Sum > Best then Result := D;
end;

function TShiftForm.TicketsCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to SlotCount - 1 do
    if FSlots[I].OtHours > 0 then Inc(Result);
  if Result = 0 then Result := 1;
end;

procedure TShiftForm.DropMemoTheme;
begin
  { An empty sub-application name means "no theme at all" for this control, so
    the EDIT paints the colour from the form file. VCL's themed EDIT ignores
    TColor and the source's own call to this loses there; LCL honours it. }
  {$IFDEF MSWINDOWS}
  if memWhy.HandleAllocated then
    begin
      SetWindowTheme(memWhy.Handle, '', '');
      memWhy.Invalidate;
    end;
  {$ENDIF}
end;

procedure TShiftForm.Boot;
begin
  LoadRows;
  LoadLedger;
  lblK1V.Caption := IntToStr(FLoaded);
  lblK2V.Caption := IntToStr(TicketsCount);
  lblK3V.Caption := FormatFloat('#,##0', MoneyTotal);
  lblK4V.Caption := WorstDay;
  FillSlots;
  FillRoute(1);
  FillLedger;
  FillDetail;
  DropMemoTheme;
  TThread.Queue(nil, @DropMemoTheme);
  { fill the conclusion panel before the first click, as the source does }
  DoDetailClick(nil);
end;

procedure TShiftForm.FillSlots;
var
  I, Row: Integer;
begin
  sgSlots.RowCount := SlotCount + 1;
  sgSlots.Cells[0, 0] := '日期';
  sgSlots.Cells[1, 0] := '班次';
  sgSlots.Cells[2, 0] := '客流';
  sgSlots.Cells[3, 0] := 'R1 需求';
  sgSlots.Cells[4, 0] := 'R2 需求';
  sgSlots.Cells[5, 0] := 'R3 需求';
  sgSlots.Cells[6, 0] := '在岗';
  sgSlots.Cells[7, 0] := 'R1 缺口';
  for I := 0 to SlotCount - 1 do
    begin
      Row := I + 1;
      sgSlots.Cells[0, Row] := FSlots[I].Day;
      sgSlots.Cells[1, Row] := ShiftNameOf(FSlots[I].Shift);
      sgSlots.Cells[2, Row] := IntToStr(FSlots[I].Traffic);
      sgSlots.Cells[3, Row] := IntToStr(FSlots[I].Need[0]);
      sgSlots.Cells[4, Row] := IntToStr(FSlots[I].Need[1]);
      sgSlots.Cells[5, Row] := IntToStr(FSlots[I].Need[2]);
      sgSlots.Cells[6, Row] := IntToStr(FSlots[I].Roster);
      sgSlots.Cells[7, Row] := IntToStr(FSlots[I].Gap[0]);
    end;
  lblWin2.Caption := Format('R1 缺口 %d 人 · R2 缺口 %d 人 · R3 缺口 %d 人',
    [GapSum(1), GapSum(2), GapSum(3)]);
  if FRefMoney > 0 then
    lblWin3.Caption := Format('在岗 %d 人次 · 工时 %d 小时 · 本机复算 %s 元 · 台账基线 %s 元',
      [RosterSum, HoursTotal, FormatFloat('#,##0', MoneyTotal),
       FormatFloat('#,##0', FRefMoney)])
  else
    lblWin3.Caption := Format('在岗合计 %d 人次 · 工时 %d 小时 · 时价 %d 元 → %s 元',
      [RosterSum, HoursTotal, HourRate, FormatFloat('#,##0', MoneyTotal)]);
end;

procedure TShiftForm.FillRoute(const ARoute: Integer);
var
  I, Row: Integer;
begin
  sgRoute.RowCount := SlotCount + 1;
  sgRoute.Cells[0, 0] := '班次';
  sgRoute.Cells[1, 0] := '客流';
  sgRoute.Cells[2, 0] := '需求';
  sgRoute.Cells[3, 0] := '在岗';
  sgRoute.Cells[4, 0] := '缺口';
  sgRoute.Cells[5, 0] := '动作';
  for I := 0 to SlotCount - 1 do
    begin
      Row := I + 1;
      sgRoute.Cells[0, Row] := Format('%s %s', [FSlots[I].Day, ShiftNameOf(FSlots[I].Shift)]);
      sgRoute.Cells[1, Row] := IntToStr(FSlots[I].Traffic);
      sgRoute.Cells[2, Row] := IntToStr(FSlots[I].Need[ARoute - 1]);
      sgRoute.Cells[3, Row] := IntToStr(FSlots[I].Roster);
      sgRoute.Cells[4, Row] := IntToStr(FSlots[I].Gap[ARoute - 1]);
      if FSlots[I].Gap[ARoute - 1] > 0 then
        sgRoute.Cells[5, Row] := Format('调 %d 人', [FSlots[I].Gap[ARoute - 1]])
      else
        sgRoute.Cells[5, Row] := '够';
    end;
  case ARoute of
    1: lblRouteCap.Caption := 'R1 · 客流除以 100 向上取整：最省心的排班口径';
    2: lblRouteCap.Caption := 'R2 · 周末高峰加一人：宁可多排，不可断岗';
  else
    lblRouteCap.Caption := 'R3 · 按实排在岗对齐：缺口就是当天真缺的人';
  end;
  lblRouteSub.Caption := Format('本路需求合计 %d 人 · 缺口合计 %d 人 · 需调班 %d 个班次',
    [NeedSum(ARoute), GapSum(ARoute), TicketsCount]);
end;

procedure TShiftForm.FillLedger;
var
  I, Row: Integer;
begin
  sgLedger.RowCount := 3;
  sgLedger.Cells[0, 0] := '项目';
  sgLedger.Cells[1, 0] := '数量';
  sgLedger.Cells[2, 0] := '单价';
  sgLedger.Cells[3, 0] := '金额';
  sgLedger.Cells[4, 0] := '说明';
  sgLedger.Cells[0, 1] := '正常工时';
  sgLedger.Cells[1, 1] := IntToStr(HoursTotal) + ' 小时';
  sgLedger.Cells[2, 1] := IntToStr(HourRate);
  sgLedger.Cells[3, 1] := FormatFloat('#,##0', MoneyTotal);
  sgLedger.Cells[4, 1] := '在岗 ' + IntToStr(RosterSum) + ' 人次 × 8 小时';
  sgLedger.Cells[0, 2] := '加班工时';
  sgLedger.Cells[1, 2] := IntToStr(OtHoursTotal) + ' 小时';
  sgLedger.Cells[2, 2] := IntToStr(HourRate);
  sgLedger.Cells[3, 2] := FormatFloat('#,##0', OtCostTotal);
  sgLedger.Cells[4, 2] := '需求超过在岗且调不开的班次';
  memNote.Lines.Clear;
  memNote.Lines.Add('闭环怎么走');
  memNote.Lines.Add('');
  memNote.Lines.Add('1  每天的客流按班次摊开，三条口径各算一份需求人数；');
  memNote.Lines.Add('2  在岗人数减需求人数就是缺口，缺口为正才需要调人或加班；');
  memNote.Lines.Add('3  调班优先，调不开才记加班工时，加班费按时价单独计入；');
  memNote.Lines.Add(Format('4  本周在岗 %d 人次、正常工时 %d 小时、加班 %d 小时；',
    [RosterSum, HoursTotal, OtHoursTotal]));
  memNote.Lines.Add(Format('5  台账记：时间、项数、单数、人工成本 %s 元、缺口最集中的一天 %s。',
    [FormatFloat('#,##0', MoneyTotal), WorstDay]));
end;

procedure TShiftForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to SlotCount - 1 do
    lstDetail.Items.Add(Format('%s · 客流 %d · 需 %d / 在岗 %d · 缺 %d',
      [SlotLabel(I), FSlots[I].Traffic, FSlots[I].Need[0], FSlots[I].Roster,
       FSlots[I].Gap[0]]));
end;

function TShiftForm.SlotLabel(const AIndex: Integer): string;
begin
  Result := Format('%s %s', [FSlots[AIndex].Day, ShiftNameOf(FSlots[AIndex].Shift)]);
end;

procedure TShiftForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TShiftForm.ShowPageEx(const AIndex: Integer);
var
  Navs: array[0..4] of TPanel;
  Labs: array[0..4] of TLabel;
  I: Integer;
begin
  FPage := EnsureRange(AIndex, 0, 4);
  pg1.Visible := FPage = 0;
  pgRoute.Visible := (FPage >= 1) and (FPage <= 3);
  pgLedger.Visible := FPage = 4;
  if pgRoute.Visible then FillRoute(FPage);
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
  lblFoot.Caption := Format('第 %d / 5 页 · 工时 = 在岗人数 × 8 小时，时价 %d 元',
    [FPage + 1, HourRate]);
end;

procedure TShiftForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TShiftForm.DoDetailClick(Sender: TObject);
var
  I: Integer;
begin
  memWhy.Lines.Clear;
  I := lstDetail.ItemIndex;
  if (I < 0) or (I >= SlotCount) then
    begin
        { the card already prints this caption above the memo, so the memo must not
    repeat it }
            memWhy.Lines.Add('R1 客流除 100，简单但周末会紧；');
      memWhy.Lines.Add('R2 周末高峰加一人，防断岗，人力成本更高；');
      memWhy.Lines.Add('R3 按实排对齐，缺口最真但事后才知道。');
      Exit;
    end;
  memWhy.Lines.Add(SlotLabel(I));
    memWhy.Lines.Add(Format('客流 %d · R1 需 %d · R2 需 %d · R3 需 %d',
    [FSlots[I].Traffic, FSlots[I].Need[0], FSlots[I].Need[1], FSlots[I].Need[2]]));
  memWhy.Lines.Add(Format('在岗 %d · 缺口 %d / %d / %d',
    [FSlots[I].Roster, FSlots[I].Gap[0], FSlots[I].Gap[1], FSlots[I].Gap[2]]));
  memWhy.Lines.Add(Format('调班 %d 人 · 加班 %d 小时 · 加班费 %s 元',
    [FSlots[I].Swap, FSlots[I].OtHours, FormatFloat('#,##0', FSlots[I].OtCost)]));
    memWhy.Lines.Add('结论：缺口先调班，调不开才加班；连续两周缺同一班次就要改基线人数。');
end;

procedure TShiftForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('slot,traffic,need_r1,need_r2,need_r3,roster,gap_r1,gap_r2,gap_r3,ot_hours,ot_cost');
    for I := 0 to SlotCount - 1 do
      Lines.Add(Format('%s,%d,%d,%d,%d,%d,%d,%d,%d,%d,%.2f',
        [SlotLabel(I), FSlots[I].Traffic, FSlots[I].Need[0], FSlots[I].Need[1],
         FSlots[I].Need[2], FSlots[I].Roster, FSlots[I].Gap[0],
         FSlots[I].Gap[1], FSlots[I].Gap[2], FSlots[I].OtHours, FSlots[I].OtCost]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'));
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 个班次到 rows_live.csv', [SlotCount]);
end;

procedure TShiftForm.DoLedgerClick(Sender: TObject);
var
  Lines: TStringList;
  FileName: string;
begin
  { the source appends to ledger_live, never to the ledger it reads: the baseline
    the checks quote therefore survives any number of sweeps }
  ForceDirectories(FDataDir);
  FileName := DemoOutFile('ledger_live', '.csv');
  Lines := TStringList.Create;
  try
    if FileExists(FileName) then Lines.LoadFromFile(FileName)
    else Lines.Add('stamp,items,tickets,money,worst');
    Lines.Add(Format('%s,%d,%d,%d,%s',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FLoaded, TicketsCount,
       Round(MoneyTotal), WorstDay]));
    Lines.SaveToFile(FileName);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 个班次 / %d 张单 / %s 元',
    [FLoaded, TicketsCount, FormatFloat('#,##0', MoneyTotal)]);
end;

procedure TShiftForm.DrawSlots(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
  State: TGridDrawState);
var
  C: TCanvas;
  V: Integer;
begin
  C := sgSlots.Canvas;
  if ARow = 0 then
    begin
      C.Brush.Color := TColor($00221F26);
      C.FillRect(Rect);
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear;
      C.TextOut(Rect.Left + 6, Rect.Top + 4, sgSlots.Cells[ACol, ARow]);
      C.Brush.Style := bsSolid;
      Exit;
    end;
  C.Brush.Color := clCard;
  C.FillRect(Rect);
  C.Font.Color := clInk;
  if ACol = 7 then
    begin
      V := StrToIntDef(sgSlots.Cells[ACol, ARow], 0);
      if V > 0 then C.Font.Color := clWarm;
    end;
  if ACol = 2 then
    begin
      V := StrToIntDef(sgSlots.Cells[2, ARow], 0);
      if V > 450 then C.Font.Color := clAccent;
    end;
  C.Brush.Style := bsClear;
  C.TextOut(Rect.Left + 6, Rect.Top + 4, sgSlots.Cells[ACol, ARow]);
  C.Brush.Style := bsSolid;
end;

procedure TShiftForm.DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
      C.TextOut(Rect.Left + 6, Rect.Top + 5, G.Cells[ACol, ARow]);
      C.Brush.Style := bsSolid;
      Exit;
    end;
  C.Brush.Color := clCard;
  C.FillRect(Rect);
  C.Font.Color := clInk;
  if (ACol = G.ColCount - 1) and (G.Cells[ACol, ARow] <> '够') then
    C.Font.Color := clWarm;
  C.Brush.Style := bsClear;
  C.TextOut(Rect.Left + 6, Rect.Top + 5, G.Cells[ACol, ARow]);
  C.Brush.Style := bsSolid;
end;

procedure TShiftForm.PaintTraffic(Sender: TObject);
var
  C: TCanvas;
  W, H, I, X, Base, BarH, MaxV: Integer;
  R: TRect;
begin
  C := pbTraffic.Canvas;
  C.Brush.Color := clCard;
  C.FillRect(pbTraffic.ClientRect);
  W := pbTraffic.Width;
  H := pbTraffic.Height;
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := 9;
  C.Font.Color := clMuted;
  C.Brush.Style := bsClear;
  C.TextOut(12, 10, Format('各班的客流与需求（%d 个班次）', [FLoaded]));
  C.Brush.Style := bsSolid;
  MaxV := 1;
  for I := 0 to SlotCount - 1 do
    if FSlots[I].Traffic > MaxV then MaxV := FSlots[I].Traffic;
  Base := H - 30;
  for I := 0 to FLoaded - 1 do
    begin
      X := 40 + Round((W - 70) / FLoaded * I);
      BarH := Round((Base - 40) * FSlots[I].Traffic / MaxV);
      R := MRect(X, Base - BarH, X + 14, Base);
      if (I mod 3) = 2 then C.Brush.Color := clWarm else C.Brush.Color := clAccent;
      C.FillRect(R);
      C.Brush.Color := clGood;
      BarH := Round((Base - 40) * FSlots[I].Need[FPage - 1] * 100 / MaxV);
      C.FillRect(MRect(X, Base - BarH, X + 14, Base - BarH + 4));
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(30, Base);
  C.LineTo(W - 12, Base);
  C.Brush.Style := bsClear;
  C.TextOut(12, Base + 6, '柱=客流，绿线=本路需求');
  C.Brush.Style := bsSolid;
end;

procedure TShiftForm.FormResize(Sender: TObject);
begin
  if Assigned(pbTraffic) then pbTraffic.Invalidate;
  if Assigned(sgSlots) then sgSlots.Invalidate;
  PinPageLabel;
end;

procedure TShiftForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TShiftForm.SaveWindow(const AFile: string): Boolean;
begin
  { the source bitblitted the desktop; the port asks the shared helper, which
    renders the client area into a real PNG }
  Result := CaptureForm(Self, AFile);
end;

function TShiftForm.SavePages(const ADir: string): Integer;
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

function TShiftForm.GapOf(const AIndex, ARoute: Integer): Integer;
begin
  Result := FSlots[AIndex].Gap[ARoute - 1];
end;

function TShiftForm.NeedOf(const AIndex, ARoute: Integer): Integer;
begin
  Result := FSlots[AIndex].Need[ARoute - 1];
end;

function TShiftForm.RefMoney: Double;
begin
  Result := FRefMoney;
end;

function TShiftForm.RosterTotal: Integer;
begin
  Result := RosterSum;
end;

function TShiftForm.Money: Double;
begin
  Result := MoneyTotal;
end;

function TShiftForm.Hours: Integer;
begin
  Result := HoursTotal;
end;

function TShiftForm.TotalControls: Integer;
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

procedure TShiftForm.DumpUi(const AFile: string);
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

function TShiftForm.ReportText: string;
begin
  Result :=
    Format('slots=%d', [FLoaded]) + LineEnding +
    Format('roster=%d', [RosterSum]) + LineEnding +
    Format('hours=%d', [HoursTotal]) + LineEnding +
    Format('money=%d', [Round(MoneyTotal)]) + LineEnding +
    Format('ot_hours=%d', [OtHoursTotal]) + LineEnding +
    Format('gap_r1=%d', [GapSum(1)]) + LineEnding +
    Format('worst=%s', [WorstDay]) + LineEnding +
    Format('ref_money=%.0f', [FRefMoney]) + LineEnding +
    Format('controls=%d', [TotalControls]) + LineEnding +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + LineEnding;
end;

end.
