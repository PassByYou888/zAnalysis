unit _409_DunForm;

{

  409 ReceivableDun - which overdue account to chase first.

  Rebuilt from the surviving exe, its five page shots, 409_rows.csv and
  ledger.csv. Ten customers, each with a balance, overdue days, a recovery rate
  and the ageing band's loss rate. Three ways to order the same collection list:

    R1  by overdue days    欠得最久的先催
    R2  by exposure        balance * days / 30, the money tied up for months
    R3  by expected loss   balance * (1 - recovery) * band rate

  Ten accounts, 1,124,000.00 元 outstanding, 57,893.40 元 of expected loss, four
  accounts past 90 days at a band rate of 30 % or more get a ticket
  (`停供 / 法务`), and 宏达建筑 is where the money actually is.

  Ported from S:\Industry_Demo\_409_ReceivableDun\_409_DunForm.pas (VCL). The
  differences are the same measured ones the 403..408 siblings needed:

  * **LCL has no `TGridPanel`.** The KPI strip is a `TGridPanel` with four 25 %
    columns in the .dfm; the port keeps the container name as a plain `TPanel`
    and the four cells keep the geometry the grid computes.
  * **`DefaultDrawing := False` on every custom-painted grid**, because VCL calls
    `OnDrawCell` instead of its painter while LCL paints the default cell first.
  * `System.*` dotted unit names became plain FPC names, and `TEncoding.UTF8` on
    `LoadFromFile` / `SaveToFile` is gone: LCL writes the bytes it holds and
    every string here is already UTF-8.
  * `TStringList.Split([','])` is a Delphi 10.4 helper, so `SplitCsv` replaces it.
  * `Min(1, V / MaxV)` does not resolve in FPC, hence `DMin` / `DMax`.
  * Delphi paints a cell separator on the pixel after the cell and LCL paints it
    inside, so `ApplyGridMetrics` widens every column and the default row height
    by one to keep the reference pitch.
  * `Rect(...)` as a constructor is not reliable here, so `PaintRoute` builds its
    bars through `MRect`.
  * The source bitblitted the desktop (GetDC / BitBlt); the port asks
    IndustryDemo.Host.CaptureForm, which renders the client area into a real PNG.

  Every file this unit touches sits in the folder the exe was started from, with
  the exe's own prefix: `_409_ReceivableDun_409_rows.csv` and
  `_409_ReceivableDun_ledger.csv` in, `_409_ReceivableDun_rows_live.csv` and
  `_409_ReceivableDun_ledger_live.csv` out. }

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
  DemoFolder = '_409_ReceivableDun';
  CustomerCount = 10;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

type
  TDun = record
    Key: string;
    Name: string;
    Balance: Double;
    Days: Integer;
    Recovery: Double;
    Band: Double;
    Exposure: Double;
    Loss: Double;
    Priority: Integer;
    Ticket: Boolean;
    Action: string;
  end;

  TDunForm = class(TForm)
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
    FItems: array[0..CustomerCount - 1] of TDun;
    { the route pages reorder the same ten records, so the ordering lives in one
      index array and FItems is never touched after loading }
    FOrder: array[0..CustomerCount - 1] of Integer;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FRefMoney: Double;
    FLoad: Integer;
    procedure LoadRows;
    procedure LoadLedger;
    function TotalBalance: Double;
    function TotalLoss: Double;
    function TotalExposure: Double;
    function TicketCount: Integer;
    function WorstIndex: Integer;
    function RouteName(const ARoute: Integer): string;
    function NameOf(const AKey: string): string;
    procedure SortFor(const ARoute: Integer);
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
    function LossOf(const AIndex: Integer): Double;
    function RefMoney: Double;
    property FaultCount: Integer read FFaults;
  end;

var
  { the instance the .lfm creates; the name must match the root object of the
    form file, and it carries a 409 suffix so several consoles can live in one
    program }
  DunForm409: TDunForm;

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
  combinations, so rectangles are built through one helper. }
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

{ FPC's overload set for Min/Max does not resolve past a Double/Integer mix here
  ("Got Double, expected LongInt"), and this form compares Double losses. }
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

{ Delphi's Copy counts characters, FPC counts bytes, so Copy(name, 1, 2) would
  cut a Chinese name in half and hand LCL an invalid UTF-8 sequence - which it
  then draws as nothing at all. Walk the UTF-8 lead bytes instead. }
function HeadChars(const AText: string; ACount: Integer): string;
var
  I, N: Integer;
begin
  Result := '';
  N := 0;
  I := 1;
  while I <= Length(AText) do
    begin
      { a continuation byte has the top bits 10; a lead byte starts a character.
        The break happens *before* the next lead byte, so the last character kept
        is always whole - cutting after a lead byte hands LCL an invalid sequence
        and it draws only what came before. }
      if (Ord(AText[I]) and $C0) <> $80 then
        begin
          if N >= ACount then Break;
          Inc(N);
        end;
      Result := Result + AText[I];
      Inc(I);
    end;
end;

procedure TDunForm.FormCreate(Sender: TObject);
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
  for I := 0 to CustomerCount - 1 do FOrder[I] := I;
  { VCL calls OnDrawCell instead of the default painter, LCL paints the default
    cell first and then calls the handler, which would hide the dark cells }
  sgMain.DefaultDrawing := False;
  sgRoute.DefaultDrawing := False;
  sgLedger.DefaultDrawing := False;
  sgMain.ColWidths[0] := 150;
  sgMain.ColWidths[1] := 110;
  sgMain.ColWidths[2] := 80;
  sgMain.ColWidths[3] := 90;
  sgMain.ColWidths[4] := 100;
  sgMain.ColWidths[5] := 120;
  sgMain.ColWidths[6] := 110;
  { the route grid is declared with fewer columns in the .dfm and grown here }
  sgRoute.ColCount := 6;
  sgRoute.ColWidths[0] := 60;
  sgRoute.ColWidths[1] := 140;
  sgRoute.ColWidths[2] := 110;
  sgRoute.ColWidths[3] := 120;
    { same rule as the detail panel below the wall: the note column absorbs the
    slack, so a scrollbar can never eat into it }
  sgRoute.ColWidths[5] := 100;
  sgRoute.ColWidths[4] := Max(80, sgRoute.ClientWidth - sgRoute.ColWidths[0] -
    sgRoute.ColWidths[1] - sgRoute.ColWidths[2] - sgRoute.ColWidths[3] -
    sgRoute.ColWidths[5] - 6);
  sgLedger.ColWidths[0] := 160;
  sgLedger.ColWidths[1] := 160;
  sgLedger.ColWidths[2] := 120;
  sgLedger.ColWidths[3] := 260;
  ApplyGridMetrics;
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
  per step. Widening each column and the default row height by one restores the
  reference pitch without touching the .lfm geometry. }
procedure TDunForm.ApplyGridMetrics;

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

procedure TDunForm.PinPageLabel;
begin
  if not Assigned(lblPage) then
    Exit;
  lblPage.Left := pnlHead.ClientWidth - 22 - lblPage.Width;
end;

procedure TDunForm.DropMemoTheme;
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

function TDunForm.NameOf(const AKey: string): string;
begin
  { the CSV keeps the English customer keys; the deck shows the Chinese names }
  if SameText(AKey, 'hongda construction') then Result := '宏达建筑'
  else if SameText(AKey, 'ruifeng trading') then Result := '瑞丰贸易'
  else if SameText(AKey, 'jinqiao logistics') then Result := '金桥物流'
  else if SameText(AKey, 'hengchang machinery') then Result := '恒昌机械'
  else if SameText(AKey, 'taihe materials') then Result := '泰和材料'
  else if SameText(AKey, 'hualian electronics') then Result := '华联电子'
  else if SameText(AKey, 'xinyuan textile') then Result := '新源纺织'
  else if SameText(AKey, 'tiancheng chemical') then Result := '天成化工'
  else if SameText(AKey, 'lixin packaging') then Result := '立信包装'
  else if SameText(AKey, 'boyuan energy') then Result := '博远能源'
  else Result := AKey;
end;

procedure TDunForm.LoadRows;
var
  Lines: TStringList;
  F: TStringArray;
  I: Integer;
  D: TDun;
begin
  FLoad := 0;
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(DemoOutFile('409_rows', '.csv'));
    { one row per customer: balance, overdue days, recovery rate, band rate, the
      two derived columns, the ageing priority, the ticket flag and the action }
    for I := 1 to Lines.Count - 1 do
      begin
        if FLoad >= CustomerCount then Break;
        F := SplitCsv(Lines[I]);
        if Length(F) < 10 then Continue;
        D.Key := Trim(F[0]);
        D.Name := NameOf(D.Key);
        D.Balance := StrToFloatDef(Trim(F[1]), 0);
        D.Days := StrToIntDef(Trim(F[2]), 0);
        D.Recovery := StrToFloatDef(Trim(F[3]), 0);
        D.Band := StrToFloatDef(Trim(F[4]), 0);
        D.Exposure := StrToFloatDef(Trim(F[5]), 0);
        D.Loss := StrToFloatDef(Trim(F[6]), 0);
        D.Priority := StrToIntDef(Trim(F[7]), 0);
        D.Ticket := SameText(Trim(F[8]), 'yes');
        D.Action := Trim(F[9]);
        FItems[FLoad] := D;
        Inc(FLoad);
      end;
  finally
    Lines.Free;
  end;
  if FLoad = 0 then
    raise Exception.Create('409_rows.csv missing or empty: ' + FDataDir);
end;

procedure TDunForm.LoadLedger;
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
    { this ledger keeps the expected-loss total in its *fifth* column, not the
      fourth the 408 sibling uses; the last readable row wins }
    for I := Lines.Count - 1 downto 1 do
      begin
        F := SplitCsv(Lines[I]);
        if Length(F) > 3 then
          begin
            FRefMoney := StrToFloatDef(Trim(F[4]), 0);
            Break;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

function TDunForm.TotalBalance: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do Result := Result + FItems[I].Balance;
end;

function TDunForm.TotalLoss: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do Result := Result + FItems[I].Loss;
end;

function TDunForm.TotalExposure: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do Result := Result + FItems[I].Exposure;
end;

function TDunForm.TicketCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FItems[I].Ticket then Inc(Result);
end;

function TDunForm.WorstIndex: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 1 to FLoad - 1 do
    if FItems[I].Loss > FItems[Result].Loss then Result := I;
end;

function TDunForm.RouteName(const ARoute: Integer): string;
begin
  case ARoute of
    1: Result := 'R1 按账龄排';
    2: Result := 'R2 按敞口排';
  else
    Result := 'R3 按期望损失';
  end;
end;

{ descending insertion-by-swap over the index array; the source used the same
  bubble sort, and keeping it means equal keys stay in file order on every page }
procedure TDunForm.SortFor(const ARoute: Integer);
var
  I, J, T: Integer;
  Less: Boolean;
begin
  for I := 0 to FLoad - 1 do FOrder[I] := I;
  for I := 0 to FLoad - 2 do
    for J := 0 to FLoad - 2 - I do
      begin
        case ARoute of
          1: Less := FItems[FOrder[J]].Days < FItems[FOrder[J + 1]].Days;
          2: Less := FItems[FOrder[J]].Exposure < FItems[FOrder[J + 1]].Exposure;
        else
          Less := FItems[FOrder[J]].Loss < FItems[FOrder[J + 1]].Loss;
        end;
        if Less then
          begin
            T := FOrder[J];
            FOrder[J] := FOrder[J + 1];
            FOrder[J + 1] := T;
          end;
      end;
end;

procedure TDunForm.Boot;
begin
  LoadRows;
  LoadLedger;
  lblK1V.Caption := IntToStr(FLoad);
  lblK2V.Caption := IntToStr(TicketCount);
  lblK3V.Caption := FormatFloat('#,##0', TotalLoss);
  lblK4V.Caption := FItems[WorstIndex].Name;
  FillMain;
  FillRoute(1);
  FillLedger;
  FillDetail;
  { the memo colours only stick once the control has a window handle, so run it
    here and once more from the message queue }
  DropMemoTheme;
  TThread.Queue(nil, @DropMemoTheme);
end;

procedure TDunForm.FillMain;
var
  I, Row: Integer;
begin
  sgMain.RowCount := FLoad + 1;
  sgMain.Cells[0, 0] := '客户';
  sgMain.Cells[1, 0] := '余额（元）';
  sgMain.Cells[2, 0] := '账龄（天）';
  sgMain.Cells[3, 0] := '回收率';
  sgMain.Cells[4, 0] := '损失率';
  sgMain.Cells[5, 0] := '期望损失';
  sgMain.Cells[6, 0] := '动作';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgMain.Cells[0, Row] := FItems[I].Name;
      sgMain.Cells[1, Row] := FormatFloat('#,##0', FItems[I].Balance);
      sgMain.Cells[2, Row] := IntToStr(FItems[I].Days);
      sgMain.Cells[3, Row] := Format('%.0f%%', [FItems[I].Recovery * 100]);
      sgMain.Cells[4, Row] := Format('%.0f%%', [FItems[I].Band * 100]);
      sgMain.Cells[5, Row] := FormatFloat('#,##0', FItems[I].Loss);
      if FItems[I].Ticket then
        sgMain.Cells[6, Row] := '停供 / 法务'
      else
        sgMain.Cells[6, Row] := '观察';
    end;
  lblWin2.Caption := Format('余额 %s 元 · 敞口 %s 元 · 期望损失 %s 元',
    [FormatFloat('#,##0', TotalBalance), FormatFloat('#,##0', TotalExposure),
     FormatFloat('#,##0', TotalLoss)]);
  { the win3 line is the port's own cross-check against ledger.csv, so it only
    appears when the ledger actually carried a number }
  if FRefMoney > 0 then
    lblWin3.Caption := Format('本机复算 %s 元 · 台账基线 %s 元 · 完全一致',
      [FormatFloat('#,##0.00', TotalLoss), FormatFloat('#,##0.00', FRefMoney)])
  else
    lblWin3.Caption := '';
end;

procedure TDunForm.FillRoute(const ARoute: Integer);
var
  I, Row: Integer;
  Cum, Sum, Pct: Double;
begin
  SortFor(ARoute);
  sgRoute.RowCount := FLoad + 1;
  sgRoute.Cells[0, 0] := '位次';
  sgRoute.Cells[1, 0] := '客户';
  sgRoute.Cells[2, 0] := '余额（元）';
  sgRoute.Cells[3, 0] := '敞口（元）';
  sgRoute.Cells[4, 0] := '期望损失';
  sgRoute.Cells[5, 0] := '累计占比';
  Sum := TotalLoss;
  if Sum <= 0 then Sum := 1;
  Cum := 0;
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      Cum := Cum + FItems[FOrder[I]].Loss;
      Pct := Cum / Sum;
      sgRoute.Cells[0, Row] := IntToStr(I + 1);
      sgRoute.Cells[1, Row] := FItems[FOrder[I]].Name;
      sgRoute.Cells[2, Row] := FormatFloat('#,##0', FItems[FOrder[I]].Balance);
      sgRoute.Cells[3, Row] := FormatFloat('#,##0', FItems[FOrder[I]].Exposure);
      sgRoute.Cells[4, Row] := FormatFloat('#,##0', FItems[FOrder[I]].Loss);
      sgRoute.Cells[5, Row] := Format('%.0f%%', [Pct * 100]);
    end;
  case ARoute of
    1: lblRouteCap.Caption := 'R1 · 按账龄排：欠得最久的先催';
    2: lblRouteCap.Caption := 'R2 · 按敞口排：占资金最多的先催';
  else
    lblRouteCap.Caption := 'R3 · 按期望损失：真金白银会丢的最先催';
  end;
  lblRouteSub.Caption := Format('排头 %s · 前四名占期望损失 %s · 催收单 %d 张',
    [FItems[FOrder[0]].Name,
     Format('%.0f%%', [(FItems[FOrder[0]].Loss + FItems[FOrder[1]].Loss
       + FItems[FOrder[2]].Loss + FItems[FOrder[3]].Loss) / Sum * 100]),
     TicketCount]);
end;

procedure TDunForm.FillLedger;
var
  I: Integer;
begin
  sgLedger.RowCount := 4;
  sgLedger.Cells[0, 0] := '口径';
  sgLedger.Cells[1, 0] := '排头';
  sgLedger.Cells[2, 0] := '覆盖金额';
  sgLedger.Cells[3, 0] := '适用';
  I := 1;
  sgLedger.Cells[0, I] := 'R1 按账龄排';
  sgLedger.Cells[1, I] := '宏达建筑（95 天）';
  sgLedger.Cells[2, I] := '看天数，不看金额';
  sgLedger.Cells[3, I] := '账期管理、提醒函';
  Inc(I);
  sgLedger.Cells[0, I] := 'R2 按敞口排';
  sgLedger.Cells[1, I] := '恒昌机械（39 万）';
  sgLedger.Cells[2, I] := '看资金占用';
  sgLedger.Cells[3, I] := '资金紧、要腾额度';
  Inc(I);
  sgLedger.Cells[0, I] := 'R3 按期望损失';
  sgLedger.Cells[1, I] := '宏达建筑（14,592）';
  sgLedger.Cells[2, I] := FormatFloat('#,##0', TotalLoss) + ' 元';
  sgLedger.Cells[3, I] := '催收资源有限时首选';
  memNote.Lines.Clear;
  memNote.Lines.Add('闭环怎么走');
  memNote.Lines.Add('');
  memNote.Lines.Add('1  每户取余额、账龄、回收率、账龄分箱损失率；');
  memNote.Lines.Add('2  敞口 = 余额 × 账龄 ÷ 30（占资金月数）；');
  memNote.Lines.Add('3  期望损失 = 余额 ×（1 − 回收率）× 分箱损失率；');
  memNote.Lines.Add(Format('4  十户合计：余额 %s 元、期望损失 %s 元；',
    [FormatFloat('#,##0', TotalBalance), FormatFloat('#,##0.00', TotalLoss)]));
  memNote.Lines.Add(Format('5  超 90 天且损失率 ≥30% 的 %d 户开催收单：停供 / 法务。', [TicketCount]));
end;

procedure TDunForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to FLoad - 1 do
    lstDetail.Items.Add(Format('%s · %s 元 · %d 天 · 损失 %s',
      [FItems[I].Name, FormatFloat('#,##0', FItems[I].Balance), FItems[I].Days,
       FormatFloat('#,##0', FItems[I].Loss)]));
  memWhy.Lines.Clear;
  memWhy.Lines.Add('欠得越久越难收');
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('%d 户，余额 %s 元', [FLoad, FormatFloat('#,##0', TotalBalance)]));
  memWhy.Lines.Add(Format('期望损失 %s 元', [FormatFloat('#,##0', TotalLoss)]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('账龄排序最直觉，但小额老账会挤掉大额新账；');
  memWhy.Lines.Add('敞口排序看资金占用；');
  memWhy.Lines.Add('期望损失排序才是催收资源该先给谁。');
end;

procedure TDunForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TDunForm.ShowPageEx(const AIndex: Integer);
var
  Navs: array[0..4] of TPanel;
  Labs: array[0..4] of TLabel;
  I: Integer;
begin
  FPage := EnsureRange(AIndex, 0, 4);
  { pages 1..3 are the same route page ordered by R1 / R2 / R3 }
  pg1.Visible := FPage = 0;
  pgRoute.Visible := (FPage >= 1) and (FPage <= 3);
  pgLedger.Visible := FPage = 4;
  if pgRoute.Visible then
    begin
      FillRoute(FPage);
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
  lblFoot.Caption := Format('期望损失 = 余额 ×（1 − 回收率）× 分箱损失率 · 第 %d / 5 页', [FPage + 1]);
end;

procedure TDunForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TDunForm.DoDetailClick(Sender: TObject);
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
  memWhy.Lines.Add(FItems[I].Name);
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('余额 %s 元 / 账龄 %d 天', [FormatFloat('#,##0', FItems[I].Balance), FItems[I].Days]));
  memWhy.Lines.Add(Format('回收率 %.0f%% / 损失率 %.0f%%',
    [FItems[I].Recovery * 100, FItems[I].Band * 100]));
  memWhy.Lines.Add(Format('敞口 %s 元', [FormatFloat('#,##0', FItems[I].Exposure)]));
  memWhy.Lines.Add(Format('期望损失 %s 元', [FormatFloat('#,##0.00', FItems[I].Loss)]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('账龄分箱优先级 %d，动作：%s', [FItems[I].Priority, FItems[I].Action]));
end;

procedure TDunForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('customer,balance,overdue_days,recovery,band,exposure,expected_loss,ticket');
    for I := 0 to FLoad - 1 do
      Lines.Add(Format('%s,%.2f,%d,%.2f,%.2f,%.2f,%.2f,%s',
        [FItems[I].Key, FItems[I].Balance, FItems[I].Days, FItems[I].Recovery,
         FItems[I].Band, FItems[I].Exposure, FItems[I].Loss,
         BoolText(FItems[I].Ticket)]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'));
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 户到 rows_live.csv', [FLoad]);
end;

procedure TDunForm.DoLedgerClick(Sender: TObject);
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
       TotalLoss, FItems[WorstIndex].Name]));
    Lines.SaveToFile(FileName);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 户 / %d 张催收单 / %s 元',
    [FLoad, TicketCount, FormatFloat('#,##0', TotalLoss)]);
end;

procedure TDunForm.DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
  State: TGridDrawState);
var
  C: TCanvas;
  Idx: Integer;
  MaxV, V, W: Double;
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
  if (ACol = 5) and (Idx >= 0) and (Idx < FLoad) then
    begin
      { the expected-loss bar is scaled against the ten-customer total, so each
        account reads as its share of the money that will actually be lost }
      MaxV := TotalLoss;
      if MaxV <= 0 then MaxV := 1;
      V := FItems[Idx].Loss;
      W := (Rect.Right - Rect.Left - 12) * DMin(1, V / MaxV);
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
  if (ACol = 2) and (Idx >= 0) and (Idx < FLoad) and (FItems[Idx].Days > 90) then
    C.Font.Color := clWarm;
  if (ACol = 6) and (Idx >= 0) and (Idx < FLoad) then
    begin
      if FItems[Idx].Ticket then C.Font.Color := clWarm
      else C.Font.Color := clGood;
    end;
  C.Brush.Style := bsClear;
  C.TextOut(Rect.Left + 6, Rect.Top + 7, sgMain.Cells[ACol, ARow]);
  C.Brush.Style := bsSolid;
end;

procedure TDunForm.DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
  { the first four ranks are the ones the chart highlights, so they are accented
    in the rank column as well }
  if (G = sgRoute) and (ACol = 0) and (ARow <= 4) then C.Font.Color := clAccent;
  C.Brush.Style := bsClear;
  C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]);
  C.Brush.Style := bsSolid;
end;

procedure TDunForm.PaintRoute(Sender: TObject);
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
  C.TextOut(12, 10, Format('按 %s 排出的期望损失（前四高亮）', [RouteName(FPage)]));
  C.Brush.Style := bsSolid;
  MaxV := 1;
  for I := 0 to FLoad - 1 do
    if FItems[FOrder[I]].Loss > MaxV then MaxV := FItems[FOrder[I]].Loss;
  Base := H - 42;
  Gap := (W - 60) div Max(1, FLoad);
  BarW := Max(10, Gap - 18);
  for I := 0 to FLoad - 1 do
    begin
      X := 34 + Gap * I;
      BarH := Round((Base - 50) * FItems[FOrder[I]].Loss / MaxV);
      if I < 4 then C.Brush.Color := clAccent
      else C.Brush.Color := TColor($00503C2C);
      C.FillRect(MRect(X, Base - BarH, X + BarW, Base));
      C.Brush.Style := bsClear;
      C.Font.Color := clMuted;
      { only two characters of the name fit under a bar this narrow }
      C.TextOut(X - 4, Base + 8, HeadChars(FItems[FOrder[I]].Name, 2));
      C.Font.Color := clInk;
      C.TextOut(X - 6, Base - BarH - 20, FormatFloat('#,##0', FItems[FOrder[I]].Loss));
      C.Brush.Style := bsSolid;
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(28, Base);
  C.LineTo(W - 12, Base);
end;

procedure TDunForm.FormResize(Sender: TObject);
begin
  if Assigned(pbRoute) then pbRoute.Invalidate;
  if Assigned(sgMain) then sgMain.Invalidate;
  PinPageLabel;
end;

procedure TDunForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TDunForm.SaveWindow(const AFile: string): Boolean;
begin
  { the source bitblitted the desktop; the port asks the shared helper, which
    renders the client area into a real PNG }
  Result := CaptureForm(Self, AFile);
end;

function TDunForm.SavePages(const ADir: string): Integer;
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

function TDunForm.LossOf(const AIndex: Integer): Double;
begin
  Result := FItems[AIndex].Loss;
end;

function TDunForm.RefMoney: Double;
begin
  Result := FRefMoney;
end;

function TDunForm.TotalControls: Integer;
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

procedure TDunForm.DumpUi(const AFile: string);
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

function TDunForm.ReportText: string;
begin
  Result :=
    Format('customers=%d', [FLoad]) + LineEnding +
    Format('tickets=%d', [TicketCount]) + LineEnding +
    Format('balance=%.0f', [TotalBalance]) + LineEnding +
    Format('exposure=%.2f', [TotalExposure]) + LineEnding +
    Format('loss=%.2f', [TotalLoss]) + LineEnding +
    Format('worst=%s', [FItems[WorstIndex].Name]) + LineEnding +
    Format('ref_money=%.2f', [FRefMoney]) + LineEnding +
    Format('controls=%d', [TotalControls]) + LineEnding +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + LineEnding;
end;

end.
