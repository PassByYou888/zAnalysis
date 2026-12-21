unit _406_RetForm;

{

  406 ReturnLoss - what returns cost in margin, and where it comes from.

  Rebuilt from the surviving exe, its five page shots, 406_rows.csv and
  ledger.csv. The CSV carries eight items with units returned, order value,
  margin lost, the dominant cause and whether a fix ticket was opened.

  Three ways to look at the same eight rows:
    by cause      description / quality / no reason recorded
    by money      sort on margin lost, fix the biggest first
    by action     only the ones with a concrete fix

  Ported from S:\Industry_Demo\_406_ReturnLoss\_406_RetForm.pas (VCL). What the
  move forced, each item diagnosed rather than guessed:

  * **LCL has no TGridPanel.** The KPI strip is a TGridPanel with four 25 %
    columns and one row in the .dfm; LCL does not ship it. The port keeps the
    container name and role but makes it a plain TPanel, and the four cells
    pnlK1..pnlK4 keep the geometry the grid computes at the design width
    (Left 3 / 228 / 453 / 678, Width 219, Height 86 - a 225 px cell minus the
    3 px margins).
  * **DefaultDrawing must be turned off on every grid.** VCL calls OnDrawCell
    instead of its own painter, so the source never set the flag and still got
    its dark cells. LCL paints the default cell first and calls OnDrawCell
    afterwards, which buries the custom painting under the theme. The port sets
    `DefaultDrawing := False` on sgMain, sgCause, sgItem, sgAction and
    sgLedger; without it the console comes up white on a dark form.
  * `System.*` dotted unit names became plain FPC names (fpc 3.2.2 has no
    namespace resolution). `System.IOUtils` and `System.Generics.Collections`
    are not needed here: the form reads one CSV into a fixed array.
  * `TEncoding.UTF8` on LoadFromFile / SaveToFile is gone: LCL writes the bytes
    it holds and every string here is already UTF-8.
  * `TThread.ForceQueue(nil, procedure ... end, 300)` used an anonymous method
    and a delayed queue, neither of which exists in mode objfpc. The same work
    is a named method, called once directly from Boot and once through
    `TThread.Queue(nil, @DropMemoTheme)` so it also runs after the message loop
    has a window handle to talk about.
  * `TStringList.Split([','])` is a Delphi 10.4 helper; `SplitCsv` below does
    the same thing, including the empty field at the end of a line.
  * Delphi paints a cell separator on the pixel *after* the cell, LCL paints it
    inside, so every grid drifts one pixel per column and per row; see
    `ApplyGridMetrics`.
  * The source drew the window into a bitmap with GetDC / BitBlt; the port uses
    IndustryDemo.Host.CaptureForm, which renders the window into a real PNG
    (BitBlt of an LCL window returns black).
  * `Max(1, TotalLoss)` and `Min(1, V / MaxV)` do not resolve in FPC (arg no. 2
    "Got Double, expected LongInt"), so `DMin` / `DMax` below keep every call
    the same type the Delphi source had.

  Every file this unit touches sits in the folder the exe was started from, with
  the exe's own prefix: `_406_ReturnLoss_406_rows.csv` and
  `_406_ReturnLoss_ledger.csv` in, `_406_ReturnLoss_rows_live.csv` and
  `_406_ReturnLoss_ledger_live.csv` out. }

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
  DemoFolder = '_406_ReturnLoss';
  ItemCount = 8;
  CauseCount = 3;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

type
  TItem = record
    Good: string;
    Units: Integer;
    Value: Double;
    Loss: Double;
    Cause: string;
    Ticket: Boolean;
    Action: string;
  end;

  TRetForm = class(TForm)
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
    pgCause: TPanel;
    lblCauseCap: TLabel;
    lblCauseSub: TLabel;
    sgCause: TStringGrid;
    pbCause: TPaintBox;
    pgItem: TPanel;
    lblItemCap: TLabel;
    lblItemSub: TLabel;
    sgItem: TStringGrid;
    pgAction: TPanel;
    lblActCap: TLabel;
    lblActSub: TLabel;
    sgAction: TStringGrid;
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
    procedure PaintCause(Sender: TObject);
  private
    FItems: array[0..ItemCount - 1] of TItem;
    FOrder: array[0..ItemCount - 1] of Integer;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FRefMoney: Double;
    FLoad: Integer;
    procedure LoadRows;
    procedure LoadLedger;
    procedure SortByLoss;
    function TotalLoss: Double;
    function TicketCount: Integer;
    function TicketLoss: Double;
    function TopItem: Integer;
    function CauseLoss(const ACause: string): Double;
    function CauseUnits(const ACause: string): Integer;
    function CauseName(const ACause: string): string;
    function Money(const AValue: Double): string;
    function FlagStr(const AFlag: Boolean): string;
    procedure FillMain;
    procedure FillCause;
    procedure FillItem;
    procedure FillAction;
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
    function LossOf(const AIndex: Integer): Double;
    function RefMoney: Double;
    property FaultCount: Integer read FFaults;
  end;

var
  { the instance the .lfm creates; the name must match the root object of the
    form file, and it carries a 406 suffix so several consoles can live in one
    program }
  RetForm406: TRetForm;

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

{ FPC's overload set for Min/Max is not resolved past a Double/Integer mix here:
  Max(1, TotalLoss) was reported as "arg no. 2: Got Double, expected LongInt",
  and Min(1, V / MaxV) failed the same way. Two explicit helpers keep every call
  the same type and read the same as the Delphi source. }
function DMin(const A, B: Double): Double;
begin
  if A < B then Result := A else Result := B;
end;

function DMax(const A, B: Double): Double;
begin
  if A > B then Result := A else Result := B;
end;

procedure TRetForm.FormCreate(Sender: TObject);
begin
  FPage := 0;
  FFaults := 0;
  FLoad := 0;
  FRefMoney := 0;
  FDataDir := DemoExeDir;
  memWhy.Color := clCard;
  memNote.Color := clCard;
  { VCL calls OnDrawCell instead of the default painter, LCL paints the default
    cell first and then calls the handler, which would hide the dark cells }
  sgMain.DefaultDrawing := False;
  sgCause.DefaultDrawing := False;
  sgItem.DefaultDrawing := False;
  sgAction.DefaultDrawing := False;
  sgLedger.DefaultDrawing := False;
  sgMain.ColWidths[0] := 190;
  sgMain.ColWidths[1] := 90;
  sgMain.ColWidths[2] := 130;
  sgMain.ColWidths[3] := 200;
  sgMain.ColWidths[4] := 90;
  sgMain.ColWidths[5] := 150;
  sgCause.ColWidths[0] := 220;
  sgCause.ColWidths[1] := 120;
  sgCause.ColWidths[2] := 150;
  sgCause.ColWidths[3] := 120;
  sgItem.ColWidths[0] := 190;
  sgItem.ColWidths[1] := 100;
  sgItem.ColWidths[2] := 130;
  sgItem.ColWidths[3] := 150;
  sgItem.ColWidths[4] := 150;
  sgItem.ColWidths[5] := 130;
  sgAction.ColWidths[0] := 190;
  sgAction.ColWidths[1] := 120;
  sgAction.ColWidths[2] := 150;
  sgAction.ColWidths[3] := 230;
  sgAction.ColWidths[4] := 120;
  sgLedger.ColWidths[0] := 220;
  sgLedger.ColWidths[1] := 120;
  sgLedger.ColWidths[2] := 150;
  sgLedger.ColWidths[3] := 220;
  ApplyGridMetrics;
  { VCL keeps the right edge of a taRightJustify label when AutoSize shrinks it,
    LCL keeps the left edge, so the page counter would drift left by its design
    width minus the text width. Pin the right edge to the 22 px margin. }
  PinPageLabel;
  { lblFoot is anchored akBottom: VCL keeps its top edge when AutoSize shaves the
    declared height, LCL keeps the bottom edge and moves the line down. Keep the
    declared geometry so the text sits on the row the form file asks for. }
  lblFoot.AutoSize := False;
  OnResize := @FormResize;
end;

{ Delphi's TCustomGrid paints the separator of a cell on the pixel *after* the
  cell rectangle, so a 190 px column advances the next column by 191 px.  LCL
  paints the separator inside the cell, so the same column advances by 190 px
  only and every row/column slowly drifts to the left/up.  Widening each column
  and the default row height by one pixel restores the reference pitch without
  touching any of the cell text or the geometry stored in the .lfm. }
procedure TRetForm.ApplyGridMetrics;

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
  Widen(sgCause);
  Widen(sgItem);
  Widen(sgAction);
  Widen(sgLedger);
end;

procedure TRetForm.PinPageLabel;
begin
  if not Assigned(lblPage) then
    Exit;
  { design right edge = client width - 22 px margin, as every header item uses }
  lblPage.Left := pnlHead.ClientWidth - 22 - lblPage.Width;
end;

procedure TRetForm.DropMemoTheme;
begin
  { An empty sub-application name means "no theme at all" for this control, so
    the EDIT paints the colour from the form file. The source needed this for
    memWhy; VCL's themed EDIT ignores TColor and its own call loses there, LCL
    honours it. }
  { NOTE lstDetail is deliberately NOT de-themed here. A first look at single
    pixels suggested a "white selected row", but a coarse colour map of the
    clicked frame showed the row is the normal system highlight: blue band
    (0,120,215) with white glyphs. The source only drops the theme for memWhy,
    so the port keeps the listbox themed as well. }
  {$IFDEF MSWINDOWS}
  if memWhy.HandleAllocated then
    begin
      SetWindowTheme(memWhy.Handle, '', '');
      memWhy.Invalidate;
    end;
  {$ENDIF}
end;

procedure TRetForm.LoadRows;
var
  Lines: TStringList;
  F: TStringArray;
  I, R: Integer;
  NameZh: array[0..ItemCount - 1] of string;
begin
  { the CSV keeps the English SKU keys; the deck showed the Chinese names }
  NameZh[0] := '羽绒服';
  NameZh[1] := '无线耳机';
  NameZh[2] := '陶瓷餐具';
  NameZh[3] := '跑步鞋';
  NameZh[4] := '四件套床品';
  NameZh[5] := '咖啡机';
  NameZh[6] := '玩具车';
  NameZh[7] := '精华 30ml';
  FLoad := 0;
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(DemoOutFile('406_rows', '.csv'));
    for I := 1 to Min(Lines.Count - 1, ItemCount) do
      begin
        F := SplitCsv(Lines[I]);
        if Length(F) < 8 then Continue;
        R := I - 1;
        FItems[R].Good := NameZh[R];
        FItems[R].Units := StrToIntDef(Trim(F[1]), 0);
        FItems[R].Value := StrToFloatDef(Trim(F[2]), 0);
        FItems[R].Loss := StrToFloatDef(Trim(F[3]), 0);
        FItems[R].Cause := Trim(F[4]);
        FItems[R].Ticket := SameText(Trim(F[6]), 'yes');
        FItems[R].Action := Trim(F[7]);
        Inc(FLoad);
      end;
  finally
    Lines.Free;
  end;
  if FLoad = 0 then
    raise Exception.Create('406_rows.csv missing or unreadable: ' + FDataDir);
end;

procedure TRetForm.LoadLedger;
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

procedure TRetForm.SortByLoss;
var
  I, J, T: Integer;
begin
  for I := 0 to ItemCount - 1 do FOrder[I] := I;
  for I := 0 to ItemCount - 2 do
    for J := 0 to ItemCount - 2 - I do
      if FItems[FOrder[J]].Loss < FItems[FOrder[J + 1]].Loss then
        begin
          T := FOrder[J];
          FOrder[J] := FOrder[J + 1];
          FOrder[J + 1] := T;
        end;
end;

function TRetForm.TotalLoss: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to ItemCount - 1 do Result := Result + FItems[I].Loss;
end;

function TRetForm.TicketCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to ItemCount - 1 do
    if FItems[I].Ticket then Inc(Result);
end;

function TRetForm.TicketLoss: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to ItemCount - 1 do
    if FItems[I].Ticket then Result := Result + FItems[I].Loss;
end;

function TRetForm.TopItem: Integer;
var
  I: Integer;
begin
  Result := FOrder[0];
  for I := 0 to ItemCount - 1 do
    if FItems[I].Loss > FItems[Result].Loss then Result := I;
end;

function TRetForm.CauseName(const ACause: string): string;
begin
  if SameText(ACause, 'description') then Result := '描述不符'
  else if SameText(ACause, 'quality') then Result := '质量问题'
  else Result := '未填原因';
end;

function TRetForm.CauseLoss(const ACause: string): Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to ItemCount - 1 do
    if CauseName(FItems[I].Cause) = ACause then Result := Result + FItems[I].Loss;
end;

function TRetForm.CauseUnits(const ACause: string): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to ItemCount - 1 do
    if CauseName(FItems[I].Cause) = ACause then Inc(Result, FItems[I].Units);
end;

function TRetForm.FlagStr(const AFlag: Boolean): string;
begin
  if AFlag then Result := 'yes' else Result := 'no';
end;

function TRetForm.Money(const AValue: Double): string;
begin
  Result := FormatFloat('#,##0', AValue);
end;

procedure TRetForm.Boot;
begin
  LoadRows;
  LoadLedger;
  SortByLoss;
  lblK1V.Caption := IntToStr(FLoad);
  lblK2V.Caption := IntToStr(TicketCount);
  lblK3V.Caption := Money(TotalLoss);
  lblK4V.Caption := FItems[TopItem].Good;
  FillMain;
  FillCause;
  FillItem;
  FillAction;
  FillLedger;
  FillDetail;
  { Windows themes the empty part of a memo white no matter what the form file
    asks for; drop the control theme once the message loop runs so the dark card
    colour covers the whole memo. }
  DropMemoTheme;
  TThread.Queue(nil, @DropMemoTheme);
  { fill the conclusion panel before the first click }
  DoDetailClick(nil);
end;

procedure TRetForm.FillMain;
var
  I, Row: Integer;
begin
  sgMain.RowCount := ItemCount + 1;
  sgMain.Cells[0, 0] := '单品 / 退货件数';
  sgMain.Cells[1, 0] := '退货件数';
  sgMain.Cells[2, 0] := '订单金额';
  sgMain.Cells[3, 0] := '毛利损失';
  sgMain.Cells[4, 0] := '主因';
  sgMain.Cells[5, 0] := '动作';
  for I := 0 to ItemCount - 1 do
    begin
      Row := I + 1;
      sgMain.Cells[0, Row] := FItems[FOrder[I]].Good;
      sgMain.Cells[1, Row] := IntToStr(FItems[FOrder[I]].Units);
      sgMain.Cells[2, Row] := Money(FItems[FOrder[I]].Value);
      sgMain.Cells[3, Row] := Money(FItems[FOrder[I]].Loss);
      sgMain.Cells[4, Row] := CauseName(FItems[FOrder[I]].Cause);
      if FItems[FOrder[I]].Ticket then
        sgMain.Cells[5, Row] := FItems[FOrder[I]].Action
      else
        sgMain.Cells[5, Row] := '未开单';
    end;
  lblWin2.Caption := Format('主因 3 类 · 已开单 %d 件 · 未开单 %d 件',
    [TicketCount, ItemCount - TicketCount]);
  if FRefMoney > 0 then
    lblWin3.Caption := Format('本机复算 %s 元 · 台账基线 %s 元 · 已开单损失占比 %.0f%%',
      [Money(TotalLoss), Money(FRefMoney), TicketLoss / DMax(1, TotalLoss) * 100])
  else
    lblWin3.Caption := Format('已开单损失占比 %.0f%%',
      [TicketLoss / DMax(1, TotalLoss) * 100]);
end;

procedure TRetForm.FillCause;
var
  I: Integer;
  Names: array[0..2] of string;
begin
  Names[0] := '描述不符';
  Names[1] := '质量问题';
  Names[2] := '未填原因';
  sgCause.RowCount := CauseCount + 1;
  sgCause.Cells[0, 0] := '主因';
  sgCause.Cells[1, 0] := '退货件数';
  sgCause.Cells[2, 0] := '毛利损失';
  sgCause.Cells[3, 0] := '占比';
  for I := 0 to CauseCount - 1 do
    begin
      sgCause.Cells[0, I + 1] := Names[I];
      sgCause.Cells[1, I + 1] := IntToStr(CauseUnits(Names[I]));
      sgCause.Cells[2, I + 1] := Money(CauseLoss(Names[I]));
      sgCause.Cells[3, I + 1] := Format('%.0f%%',
        [CauseLoss(Names[I]) / DMax(1, TotalLoss) * 100]);
    end;
end;

procedure TRetForm.FillItem;
var
  I: Integer;
begin
  sgItem.RowCount := ItemCount + 1;
  sgItem.Cells[0, 0] := '单品';
  sgItem.Cells[1, 0] := '退货件数';
  sgItem.Cells[2, 0] := '订单金额';
  sgItem.Cells[3, 0] := '毛利损失';
  sgItem.Cells[4, 0] := '单件损失';
  sgItem.Cells[5, 0] := '占总额';
  for I := 0 to ItemCount - 1 do
    begin
      sgItem.Cells[0, I + 1] := FItems[FOrder[I]].Good;
      sgItem.Cells[1, I + 1] := IntToStr(FItems[FOrder[I]].Units);
      sgItem.Cells[2, I + 1] := Money(FItems[FOrder[I]].Value);
      sgItem.Cells[3, I + 1] := Money(FItems[FOrder[I]].Loss);
      sgItem.Cells[4, I + 1] := Format('%.2f',
        [FItems[FOrder[I]].Loss / Max(1, FItems[FOrder[I]].Units)]);
      sgItem.Cells[5, I + 1] := Format('%.0f%%',
        [FItems[FOrder[I]].Loss / DMax(1, TotalLoss) * 100]);
    end;
end;

procedure TRetForm.FillAction;
var
  I, Row: Integer;
begin
  sgAction.RowCount := TicketCount + 1;
  sgAction.Cells[0, 0] := '单品';
  sgAction.Cells[1, 0] := '毛利损失';
  sgAction.Cells[2, 0] := '主因';
  sgAction.Cells[3, 0] := '修法';
  sgAction.Cells[4, 0] := '优先级';
  Row := 1;
  for I := 0 to ItemCount - 1 do
    if FItems[FOrder[I]].Ticket then
      begin
        sgAction.Cells[0, Row] := FItems[FOrder[I]].Good;
        sgAction.Cells[1, Row] := Money(FItems[FOrder[I]].Loss);
        sgAction.Cells[2, Row] := CauseName(FItems[FOrder[I]].Cause);
        sgAction.Cells[3, Row] := FItems[FOrder[I]].Action;
        if FItems[FOrder[I]].Loss > TotalLoss / ItemCount * 1.2 then
          sgAction.Cells[4, Row] := '先做'
        else
          sgAction.Cells[4, Row] := '排期';
        Inc(Row);
      end;
end;

procedure TRetForm.FillLedger;
var
  I: Integer;
begin
  sgLedger.RowCount := 4;
  sgLedger.Cells[0, 0] := '项目';
  sgLedger.Cells[1, 0] := '数量';
  sgLedger.Cells[2, 0] := '金额';
  sgLedger.Cells[3, 0] := '说明';
  sgLedger.Cells[0, 1] := '毛利损失合计';
  sgLedger.Cells[1, 1] := IntToStr(FLoad) + ' 个单品';
  sgLedger.Cells[2, 1] := Money(TotalLoss);
  sgLedger.Cells[3, 1] := '退货台账汇总';
  sgLedger.Cells[0, 2] := '已开修单';
  sgLedger.Cells[1, 2] := IntToStr(TicketCount) + ' 张';
  sgLedger.Cells[2, 2] := Money(TicketLoss);
  sgLedger.Cells[3, 2] := '占损失 ' + Format('%.0f%%',
    [TicketLoss / DMax(1, TotalLoss) * 100]);
  sgLedger.Cells[0, 3] := '待归因';
  sgLedger.Cells[1, 3] := IntToStr(ItemCount - TicketCount) + ' 个单品';
  sgLedger.Cells[2, 3] := Money(TotalLoss - TicketLoss);
  sgLedger.Cells[3, 3] := '未填原因或未开单';
  memNote.Lines.Clear;
  memNote.Lines.Add('闭环怎么走');
  memNote.Lines.Add('');
  memNote.Lines.Add('1  退货台账按单品汇总：件数、订单金额、毛利损失；');
  memNote.Lines.Add('2  每条退货归一个主因：描述不符 / 质量问题 / 未填原因；');
  memNote.Lines.Add('3  只有能落到具体修法的才开单，其余先补原因；');
  memNote.Lines.Add(Format('4  本周 8 个单品共损失 %s 元，最大一项是 %s；',
    [Money(TotalLoss), FItems[TopItem].Good]));
  memNote.Lines.Add(Format('5  台账记：时间、单品数、单数、损失金额 %s、最大项。',
    [Money(TotalLoss)]));
  I := 0;
  if I = 1 then Exit;
end;

procedure TRetForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to ItemCount - 1 do
    lstDetail.Items.Add(Format('%s · %d 件 · 损失 %s · %s',
      [FItems[FOrder[I]].Good, FItems[FOrder[I]].Units,
       Money(FItems[FOrder[I]].Loss), CauseName(FItems[FOrder[I]].Cause)]));
end;

procedure TRetForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TRetForm.ShowPageEx(const AIndex: Integer);
var
  Navs: array[0..4] of TPanel;
  Labs: array[0..4] of TLabel;
  I: Integer;
begin
  FPage := EnsureRange(AIndex, 0, 4);
  pg1.Visible := FPage = 0;
  pgCause.Visible := FPage = 1;
  pgItem.Visible := FPage = 2;
  pgAction.Visible := FPage = 3;
  pgLedger.Visible := FPage = 4;
  if FPage = 1 then pbCause.Invalidate;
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
  lblFoot.Caption := Format('损失 = 退货件数 × 成本单价 · 第 %d / 5 页', [FPage + 1]);
  PinPageLabel;
end;

procedure TRetForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TRetForm.DoDetailClick(Sender: TObject);
var
  I: Integer;
begin
  memWhy.Lines.Clear;
  I := lstDetail.ItemIndex;
  if (I < 0) or (I >= ItemCount) then
    begin
      memWhy.Lines.Add('退货烧掉多少毛利 · 三种看法');
      memWhy.Lines.Add('');
      memWhy.Lines.Add('按主因：描述不符还能写清楚，质量问题要换供应商；');
      memWhy.Lines.Add('按金额：先修损失最大的那件；');
      memWhy.Lines.Add('按可动作：只有能落到具体修法的才开单。');
      Exit;
    end;
  memWhy.Lines.Add(FItems[FOrder[I]].Good);
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('退货 %d 件 · 订单金额 %s · 毛利损失 %s',
    [FItems[FOrder[I]].Units, Money(FItems[FOrder[I]].Value),
     Money(FItems[FOrder[I]].Loss)]));
  memWhy.Lines.Add(Format('主因 %s · 修法 %s',
    [CauseName(FItems[FOrder[I]].Cause),
     FItems[FOrder[I]].Action]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('结论：未填原因的先补原因，同类主因连续两周上榜就改上游。');
end;

procedure TRetForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('item,units,value,margin_loss,cause,ticket,action');
    for I := 0 to ItemCount - 1 do
      Lines.Add(Format('%s,%d,%.2f,%.2f,%s,%s,%s',
        [FItems[FOrder[I]].Good, FItems[FOrder[I]].Units,
         FItems[FOrder[I]].Value, FItems[FOrder[I]].Loss,
         CauseName(FItems[FOrder[I]].Cause),
         FlagStr(FItems[FOrder[I]].Ticket),
         FItems[FOrder[I]].Action]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'));
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 行到 rows_live.csv', [ItemCount]);
end;

procedure TRetForm.DoLedgerClick(Sender: TObject);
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
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FLoad, TicketCount,
       TotalLoss, FItems[TopItem].Good]));
    Lines.SaveToFile(FileName);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 个单品 / %d 张单 / 损失 %s 元',
    [FLoad, TicketCount, Money(TotalLoss)]);
end;

procedure TRetForm.DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
  State: TGridDrawState);
var
  G: TStringGrid;
  C: TCanvas;
  V, MaxV, W: Double;
  R: TRect;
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
  C.Brush.Style := bsClear;
  if (G = sgMain) and (ACol = 3) then
    begin
      MaxV := FItems[TopItem].Loss;
      if MaxV <= 0 then MaxV := 1;
      V := StrToFloatDef(StringReplace(G.Cells[3, ARow], ',', '',
        [rfReplaceAll]), 0);
      W := (Rect.Right - Rect.Left - 12) * DMin(1, V / MaxV);
      R := MRect(Rect.Left + 4, Rect.Top + 8, Rect.Left + 4 + Round(W),
        Rect.Bottom - 8);
      C.Brush.Color := TColor($005A4426);
      C.FillRect(R);
      C.Brush.Style := bsClear;
    end;
  C.Font.Color := clInk;
  if (ACol = G.ColCount - 1) and (G.Cells[ACol, ARow] = '未开单') then
    C.Font.Color := clMuted;
  if (G = sgAction) and (ACol = 4) and (G.Cells[ACol, ARow] = '先做') then
    C.Font.Color := clWarm;
  if G = sgMain then
    C.TextOut(Rect.Left + 6, Rect.Top + 8, G.Cells[ACol, ARow])
  else
    begin
      C.Brush.Style := bsClear;
      C.TextOut(Rect.Left + 6, Rect.Top + 11, G.Cells[ACol, ARow]);
      C.Brush.Style := bsSolid;
    end;
  C.Brush.Style := bsSolid;
end;

procedure TRetForm.PaintCause(Sender: TObject);
var
  C: TCanvas;
  W, H, I, X, Base, BarW, BarH, Gap: Integer;
  V, MaxV: Double;
  Names: array[0..2] of string;
begin
  C := pbCause.Canvas;
  C.Brush.Color := clCard;
  C.FillRect(pbCause.ClientRect);
  W := pbCause.Width;
  H := pbCause.Height;
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := 9;
  C.Font.Color := clMuted;
  C.Brush.Style := bsClear;
  C.TextOut(12, 10, '三类主因吃掉的毛利（元）');
  C.Brush.Style := bsSolid;
  Names[0] := '描述不符';
  Names[1] := '质量问题';
  Names[2] := '未填原因';
  MaxV := 1;
  for I := 0 to 2 do
    if CauseLoss(Names[I]) > MaxV then MaxV := CauseLoss(Names[I]);
  Base := H - 40;
  Gap := (W - 120) div 3;
  BarW := 90;
  for I := 0 to 2 do
    begin
      X := 80 + Gap * I;
      V := CauseLoss(Names[I]);
      BarH := Round((Base - 60) * V / MaxV);
      C.Brush.Color := clAccent;
      C.FillRect(MRect(X, Base - BarH, X + BarW, Base));
      C.Brush.Style := bsClear;
      C.Font.Color := clInk;
      C.TextOut(X, Base - BarH - 22, Money(V));
      C.Brush.Style := bsSolid;
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear;
      C.TextOut(X, Base + 8, Names[I]);
      C.Brush.Style := bsSolid;
      C.Font.Color := clWarm;
      C.Brush.Style := bsClear;
      C.TextOut(X, Base + 26, Format('%.0f%%', [V / DMax(1, TotalLoss) * 100]));
      C.Brush.Style := bsSolid;
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(40, Base);
  C.LineTo(W - 20, Base);
end;

procedure TRetForm.FormResize(Sender: TObject);
begin
  if Assigned(pbCause) then pbCause.Invalidate;
  if Assigned(sgMain) then sgMain.Invalidate;
  PinPageLabel;
end;

procedure TRetForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TRetForm.SaveWindow(const AFile: string): Boolean;
begin
  { the source bitblitted the desktop; the port asks the shared helper, which
    renders the client area into a real PNG }
  Result := CaptureForm(Self, AFile);
end;

function TRetForm.SavePages(const ADir: string): Integer;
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

function TRetForm.LossOf(const AIndex: Integer): Double;
begin
  Result := FItems[AIndex].Loss;
end;

function TRetForm.RefMoney: Double;
begin
  Result := FRefMoney;
end;

function TRetForm.TotalControls: Integer;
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

procedure TRetForm.DumpUi(const AFile: string);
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

function TRetForm.ReportText: string;
begin
  Result :=
    Format('items=%d', [FLoad]) + LineEnding +
    Format('tickets=%d', [TicketCount]) + LineEnding +
    Format('loss=%.2f', [TotalLoss]) + LineEnding +
    Format('ref_money=%.2f', [FRefMoney]) + LineEnding +
    Format('top=%s', [FItems[TopItem].Good]) + LineEnding +
    Format('controls=%d', [TotalControls]) + LineEnding +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + LineEnding;
end;

end.
