unit _408_EnergyForm;

{

  408 EnergySplit - who really pays for the electricity in a shared building.

  Rebuilt from the surviving exe, its five page shots, 408_rows.csv and
  ledger.csv. Six tenants, each with metered kWh, a baseline, the area they
  occupy and the bill the same month produces under three rules:

    R1  by area        谁面积大谁多摊
    R2  by meter       谁用得多谁付
    R3  by baseline    先定基数再按比例

  The three rules add up to 86,400.00 / 95,760.00 / 91,022.40 元 for the same
  month, and two tenants deviate more than 10 % from their meter, so they carry
  a 6,480.00 元 back charge.

  Ported from S:\Industry_Demo\_408_EnergySplit\_408_EnergyForm.pas (VCL). The
  differences are the same ones the 403..407 siblings needed, each one measured
  rather than assumed:

  * **LCL has no TGridPanel.** The KPI strip is a TGridPanel with four 25 %
    columns in the .dfm; the port keeps the container name as a plain TPanel and
    the four cells keep the geometry the grid computes (Left 3 / 228 / 453 / 678,
    Width 219, Height 86).
  * **DefaultDrawing must be cleared on every custom-painted grid.** VCL calls
    OnDrawCell instead of its own painter; LCL paints the default cell first and
    calls the handler afterwards, which would put the theme cell on top of the
    dark brush. sgMain / sgRoute / sgLedger all set it to False.
  * `System.*` dotted unit names became plain FPC names (fpc 3.2.2 has no
    namespace resolution) and `TEncoding.UTF8` on LoadFromFile / SaveToFile is
    gone: LCL writes the bytes it holds and every string here is already UTF-8.
  * `TStringList.Split([','])` is a Delphi 10.4 helper; `SplitCsv` below does the
    same thing, including the trailing empty field.
  * `Min(1, V / MaxV)` does not resolve in FPC ("Got Double, expected LongInt"),
    so `DMin` / `DMax` keep the same types the Delphi source had. Integer `Max`
    calls are left alone.
  * Delphi paints a cell separator on the pixel *after* the cell and LCL paints
    it inside, so each grid drifts one pixel per column and per row; see
    `ApplyGridMetrics`.
  * `Rect(...)` as a constructor is not reliable here, so the bar rectangles in
    `PaintRoute` go through `MRect`.
  * The source bitblitted the desktop (GetDC / BitBlt); the port asks
    IndustryDemo.Host.CaptureForm, which renders the client area into a real PNG.

  Every file this unit touches sits in the folder the exe was started from, with
  the exe's own prefix: `_408_EnergySplit_408_rows.csv` and
  `_408_EnergySplit_ledger.csv` in, `_408_EnergySplit_rows_live.csv` and
  `_408_EnergySplit_ledger_live.csv` out. }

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
  DemoFolder = '_408_EnergySplit';
  TenantCount = 6;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

type
  TTenant = record
    Key: string;
    Name: string;
    Area: Double;
    MeterKwh: Double;
    BaseKwh: Double;
    Bill: array[0..2] of Double;
    Deviation: Double;
    Anomaly: Boolean;
    Action: string;
    BackCharge: Double;
  end;

  TEnergyForm = class(TForm)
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
    FTenants: array[0..TenantCount - 1] of TTenant;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FRefMoney: Double;
    FLoad: Integer;
    procedure LoadRows;
    procedure LoadLedger;
    function TotalBill(const ARoute: Integer): Double;
    function AnomalyCount: Integer;
    function BackChargeTotal: Double;
    function WorstTenant: Integer;
    function UsageOf(const AIndex, ARoute: Integer): Double;
    function RouteName(const ARoute: Integer): string;
    function UsageLabel(const ARoute: Integer): string;
    function NameOf(const AKey: string): string;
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
    function BillOf(const AIndex, ARoute: Integer): Double;
    function RefMoney: Double;
    property FaultCount: Integer read FFaults;
  end;

var
  { the instance the .lfm creates; the name must match the root object of the
    form file, and it carries a 408 suffix so several consoles can live in one
    program }
  EnergyForm408: TEnergyForm;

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
  ("Got Double, expected LongInt"), and this form compares Double bills. }
function DMin(const A, B: Double): Double;
begin
  if A < B then Result := A else Result := B;
end;

function DMax(const A, B: Double): Double;
begin
  if A > B then Result := A else Result := B;
end;

function Pct(const AValue: Double): string;
begin
  Result := Format('%.1f%%', [AValue * 100]);
end;

procedure TEnergyForm.FormCreate(Sender: TObject);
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
  sgRoute.DefaultDrawing := False;
  sgLedger.DefaultDrawing := False;
  sgMain.ColWidths[0] := 150;
  sgMain.ColWidths[1] := 80;
  sgMain.ColWidths[2] := 100;
  sgMain.ColWidths[3] := 90;
  sgMain.ColWidths[4] := 110;
  sgMain.ColWidths[5] := 120;
  sgMain.ColWidths[6] := 120;
  sgRoute.ColWidths[0] := 180;
  sgRoute.ColWidths[1] := 110;
  sgRoute.ColWidths[2] := 120;
  sgRoute.ColWidths[3] := 130;
    { same rule as the detail panel below the wall: the note column absorbs the
    slack, so a scrollbar can never eat into it }
  sgRoute.ColWidths[4] := Max(80, sgRoute.ClientWidth - sgRoute.ColWidths[0] -
    sgRoute.ColWidths[1] - sgRoute.ColWidths[2] - sgRoute.ColWidths[3] - 6);
  sgLedger.ColWidths[0] := 180;
  sgLedger.ColWidths[1] := 130;
  sgLedger.ColWidths[2] := 130;
  sgLedger.ColWidths[3] := 140;
  sgLedger.ColWidths[4] := 240;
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
procedure TEnergyForm.ApplyGridMetrics;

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

procedure TEnergyForm.PinPageLabel;
begin
  if not Assigned(lblPage) then
    Exit;
  { design right edge = client width - 22 px margin, as every header item uses }
  lblPage.Left := pnlHead.ClientWidth - 22 - lblPage.Width;
end;

procedure TEnergyForm.DropMemoTheme;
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

function TEnergyForm.NameOf(const AKey: string): string;
begin
  { the CSV keeps the English tenant keys; the deck shows the Chinese names }
  if SameText(AKey, 'huaxing catering') then Result := '华兴餐饮'
  else if SameText(AKey, 'mingde school') then Result := '明德学校'
  else if SameText(AKey, 'xinghui gym') then Result := '星辉健身'
  else if SameText(AKey, 'hengxin office') then Result := '恒信办公'
  else if SameText(AKey, 'youpin mart') then Result := '优品超市'
  else if SameText(AKey, 'common area') then Result := '公共区域'
  else Result := AKey;
end;

procedure TEnergyForm.LoadRows;
var
  Lines: TStringList;
  F: TStringArray;
  I: Integer;
  T: TTenant;
begin
  FLoad := 0;
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(DemoOutFile('408_rows', '.csv'));
    { one row per tenant: area, meter, baseline, the three bills, the deviation,
      the anomaly flag, the action and the back charge }
    for I := 1 to Lines.Count - 1 do
      begin
        if FLoad >= TenantCount then Break;
        F := SplitCsv(Lines[I]);
        if Length(F) < 11 then Continue;
        T.Key := Trim(F[0]);
        T.Name := NameOf(T.Key);
        T.Area := StrToFloatDef(Trim(F[1]), 0);
        T.MeterKwh := StrToFloatDef(Trim(F[2]), 0);
        T.BaseKwh := StrToFloatDef(Trim(F[3]), 0);
        T.Bill[0] := StrToFloatDef(Trim(F[4]), 0);
        T.Bill[1] := StrToFloatDef(Trim(F[5]), 0);
        T.Bill[2] := StrToFloatDef(Trim(F[6]), 0);
        T.Deviation := StrToFloatDef(Trim(F[7]), 0);
        T.Anomaly := SameText(Trim(F[8]), 'yes');
        T.Action := Trim(F[9]);
        T.BackCharge := StrToFloatDef(Trim(F[10]), 0);
        FTenants[FLoad] := T;
        Inc(FLoad);
      end;
  finally
    Lines.Free;
  end;
  if FLoad = 0 then
    raise Exception.Create('408_rows.csv missing or empty: ' + FDataDir);
end;

procedure TEnergyForm.LoadLedger;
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
    { the ledger keeps the metered total in column 3; the last readable row wins }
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

function TEnergyForm.TotalBill(const ARoute: Integer): Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do Result := Result + FTenants[I].Bill[ARoute - 1];
end;

function TEnergyForm.AnomalyCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FTenants[I].Anomaly then Inc(Result);
end;

function TEnergyForm.BackChargeTotal: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do Result := Result + FTenants[I].BackCharge;
end;

{ the tenant with the largest back charge, i.e. the one whose meter and area
  disagree most in money terms; the first one wins on a tie }
function TEnergyForm.WorstTenant: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 1 to FLoad - 1 do
    if FTenants[I].BackCharge > FTenants[Result].BackCharge then Result := I;
end;

function TEnergyForm.UsageOf(const AIndex, ARoute: Integer): Double;
begin
  case ARoute of
    1: Result := FTenants[AIndex].Area;
    2: Result := FTenants[AIndex].MeterKwh;
  else
    Result := FTenants[AIndex].BaseKwh;
  end;
end;

function TEnergyForm.RouteName(const ARoute: Integer): string;
begin
  case ARoute of
    1: Result := 'R1 按面积摊';
    2: Result := 'R2 按分表实收';
  else
    Result := 'R3 按基线摊';
  end;
end;

function TEnergyForm.UsageLabel(const ARoute: Integer): string;
begin
  if ARoute = 1 then Result := '面积（平米）' else Result := '用电（度）';
end;

procedure TEnergyForm.Boot;
begin
  LoadRows;
  LoadLedger;
  lblK1V.Caption := IntToStr(FLoad);
  lblK2V.Caption := IntToStr(AnomalyCount);
  lblK3V.Caption := FormatFloat('#,##0', TotalBill(2));
  lblK4V.Caption := FTenants[WorstTenant].Name;
  FillMain;
  FillRoute(1);
  FillLedger;
  FillDetail;
  { the memo colours only stick once the control has a window handle, so run it
    here and once more from the message queue }
  DropMemoTheme;
  TThread.Queue(nil, @DropMemoTheme);
end;

procedure TEnergyForm.FillMain;
var
  I, Row: Integer;
begin
  sgMain.RowCount := FLoad + 1;
  sgMain.Cells[0, 0] := '租户';
  sgMain.Cells[1, 0] := '面积';
  sgMain.Cells[2, 0] := '分表kWh';
  sgMain.Cells[3, 0] := '偏差';
  sgMain.Cells[4, 0] := '分表账单';
  sgMain.Cells[5, 0] := '按面积摊';
  sgMain.Cells[6, 0] := '判定';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgMain.Cells[0, Row] := FTenants[I].Name;
      sgMain.Cells[1, Row] := FormatFloat('#,##0', FTenants[I].Area);
      sgMain.Cells[2, Row] := FormatFloat('#,##0', FTenants[I].MeterKwh);
      sgMain.Cells[3, Row] := Pct(FTenants[I].Deviation);
      sgMain.Cells[4, Row] := FormatFloat('#,##0.00', FTenants[I].Bill[1]);
      sgMain.Cells[5, Row] := FormatFloat('#,##0.00', FTenants[I].Bill[0]);
      if FTenants[I].Anomaly then
        sgMain.Cells[6, Row] := '查表 / 追补'
      else
        sgMain.Cells[6, Row] := '正常';
    end;
  lblWin2.Caption := Format('按面积 %s 元 · 分表 %s 元 · 基线 %s 元',
    [FormatFloat('#,##0', TotalBill(1)), FormatFloat('#,##0', TotalBill(2)),
     FormatFloat('#,##0', TotalBill(3))]);
  lblWin3.Caption := Format('分表比分摊多 %s 元，两家用量异常，追补 %s 元',
    [FormatFloat('#,##0', TotalBill(2) - TotalBill(1)), FormatFloat('#,##0', BackChargeTotal)]);
  if FRefMoney > 0 then
    lblWin3.Caption := lblWin3.Caption + Format('（台账 %s 元）', [FormatFloat('#,##0', FRefMoney)]);
end;

procedure TEnergyForm.FillRoute(const ARoute: Integer);
var
  I, Row: Integer;
begin
  sgRoute.RowCount := FLoad + 1;
  sgRoute.Cells[0, 0] := '租户';
  sgRoute.Cells[1, 0] := UsageLabel(ARoute);
  sgRoute.Cells[2, 0] := '账单（元）';
  sgRoute.Cells[3, 0] := '与分表差';
  sgRoute.Cells[4, 0] := '判定';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgRoute.Cells[0, Row] := FTenants[I].Name;
      sgRoute.Cells[1, Row] := FormatFloat('#,##0', UsageOf(I, ARoute));
      sgRoute.Cells[2, Row] := FormatFloat('#,##0.00', FTenants[I].Bill[ARoute - 1]);
      sgRoute.Cells[3, Row] := FormatFloat('+#,##0.00;-#,##0.00;0',
        FTenants[I].Bill[ARoute - 1] - FTenants[I].Bill[1]);
      if FTenants[I].Anomaly then
        sgRoute.Cells[4, Row] := '查表'
      else
        sgRoute.Cells[4, Row] := '正常';
    end;
  case ARoute of
    1: lblRouteCap.Caption := 'R1 · 按面积摊：谁面积大谁多摊';
    2: lblRouteCap.Caption := 'R2 · 按分表实收：谁用得多谁付';
  else
    lblRouteCap.Caption := 'R3 · 按基线摊：先定基数再按比例';
  end;
  lblRouteSub.Caption := Format('本路合计 %s 元 · 与分表合计 %s 元 · 差 %s 元',
    [FormatFloat('#,##0', TotalBill(ARoute)), FormatFloat('#,##0', TotalBill(2)),
     FormatFloat('#,##0', TotalBill(ARoute) - TotalBill(2))]);
end;

procedure TEnergyForm.FillLedger;
var
  I: Integer;
begin
  sgLedger.RowCount := 4;
  sgLedger.Cells[0, 0] := '摊法';
  sgLedger.Cells[1, 0] := '合计（元）';
  sgLedger.Cells[2, 0] := '与分表差';
  sgLedger.Cells[3, 0] := '异常户';
  sgLedger.Cells[4, 0] := '适用';
  I := 1;
  sgLedger.Cells[0, I] := 'R1 按面积摊';
  sgLedger.Cells[1, I] := FormatFloat('#,##0', TotalBill(1));
  sgLedger.Cells[2, I] := FormatFloat('+#,##0;-#,##0;0', TotalBill(1) - TotalBill(2));
  sgLedger.Cells[3, I] := IntToStr(AnomalyCount);
  sgLedger.Cells[4, I] := '公摊电、无分表';
  Inc(I);
  sgLedger.Cells[0, I] := 'R2 按分表实收';
  sgLedger.Cells[1, I] := FormatFloat('#,##0', TotalBill(2));
  sgLedger.Cells[2, I] := '基准';
  sgLedger.Cells[3, I] := IntToStr(AnomalyCount);
  sgLedger.Cells[4, I] := '有独立分表';
  Inc(I);
  sgLedger.Cells[0, I] := 'R3 按基线摊';
  sgLedger.Cells[1, I] := FormatFloat('#,##0', TotalBill(3));
  sgLedger.Cells[2, I] := FormatFloat('+#,##0;-#,##0;0', TotalBill(3) - TotalBill(2));
  sgLedger.Cells[3, I] := IntToStr(AnomalyCount);
  sgLedger.Cells[4, I] := '历史基数可查';
  memNote.Lines.Clear;
  memNote.Lines.Add('闭环怎么走');
  memNote.Lines.Add('');
  memNote.Lines.Add('1  每户取三项：面积、分表电量、基线电量；');
  memNote.Lines.Add('2  同一个月账单按三种口径各摊一遍；');
  memNote.Lines.Add('3  分表与基线偏差超 ±10% 的，列查表；');
  memNote.Lines.Add(Format('4  今日 6 户：分表 %s 元、分摊 %s 元，差 %s 元；',
    [FormatFloat('#,##0', TotalBill(2)), FormatFloat('#,##0', TotalBill(1)),
     FormatFloat('#,##0', TotalBill(2) - TotalBill(1))]));
  memNote.Lines.Add(Format('5  追补 %s 元，进台账与下月账单。',
    [FormatFloat('#,##0', BackChargeTotal)]));
end;

procedure TEnergyForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to FLoad - 1 do
    lstDetail.Items.Add(Format('%s · %s 元 · 偏差 %s',
      [FTenants[I].Name, FormatFloat('#,##0', FTenants[I].Bill[1]),
       Pct(FTenants[I].Deviation)]));
  memWhy.Lines.Clear;
  memWhy.Lines.Add('电费怎么摊');
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('%d 户，分表合计 %s 元', [FLoad, FormatFloat('#,##0', TotalBill(2))]));
  memWhy.Lines.Add(Format('按面积摊 %s 元', [FormatFloat('#,##0', TotalBill(1))]));
  memWhy.Lines.Add(Format('按基线摊 %s 元', [FormatFloat('#,##0', TotalBill(3))]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('面积摊省事但替别人买单；');
  memWhy.Lines.Add('分表最公平，前提是表准；');
  memWhy.Lines.Add('基线摊看历史，适合没法装表的户。');
end;

procedure TEnergyForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TEnergyForm.ShowPageEx(const AIndex: Integer);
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
  lblFoot.Caption := Format('分表 0.72 元每度 · 公摊 22.75 元每平米 · 第 %d / 5 页', [FPage + 1]);
end;

procedure TEnergyForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TEnergyForm.DoDetailClick(Sender: TObject);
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
  memWhy.Lines.Add(FTenants[I].Name);
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('面积 %.0f 平米', [FTenants[I].Area]));
  memWhy.Lines.Add(Format('分表 %.0f 度 / 基线 %.0f 度', [FTenants[I].MeterKwh, FTenants[I].BaseKwh]));
  memWhy.Lines.Add(Format('按面积 %s 元', [FormatFloat('#,##0.00', FTenants[I].Bill[0])]));
  memWhy.Lines.Add(Format('按分表 %s 元', [FormatFloat('#,##0.00', FTenants[I].Bill[1])]));
  memWhy.Lines.Add(Format('按基线 %s 元', [FormatFloat('#,##0.00', FTenants[I].Bill[2])]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('偏差 %s，%s', [Pct(FTenants[I].Deviation),
    FTenants[I].Action]));
  if FTenants[I].Anomaly then
    memWhy.Lines.Add(Format('追补 %s 元', [FormatFloat('#,##0.00', FTenants[I].BackCharge)]));
end;

procedure TEnergyForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('tenant,area,meter_kwh,baseline_kwh,area_bill,meter_bill,baseline_bill,deviation,back_charge');
    for I := 0 to FLoad - 1 do
      Lines.Add(Format('%s,%.0f,%.0f,%.0f,%.2f,%.2f,%.2f,%.4f,%.2f',
        [FTenants[I].Key, FTenants[I].Area, FTenants[I].MeterKwh, FTenants[I].BaseKwh,
         FTenants[I].Bill[0], FTenants[I].Bill[1], FTenants[I].Bill[2],
         FTenants[I].Deviation, FTenants[I].BackCharge]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'));
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 户到 rows_live.csv', [FLoad]);
end;

procedure TEnergyForm.DoLedgerClick(Sender: TObject);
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
    Lines.Add(Format('%s,%d,%d,%.0f,%s',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FLoad, AnomalyCount,
       TotalBill(2), FTenants[WorstTenant].Name]));
    Lines.SaveToFile(FileName);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 户 / %d 户异常 / %s 元',
    [FLoad, AnomalyCount, FormatFloat('#,##0', TotalBill(2))]);
end;

procedure TEnergyForm.DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
  if (ACol = 4) and (Idx >= 0) and (Idx < FLoad) then
    begin
      { the meter bill bar is scaled against the month total, so each tenant is
        read as a share of what was actually metered }
      MaxV := TotalBill(2);
      if MaxV <= 0 then MaxV := 1;
      V := FTenants[Idx].Bill[1];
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
  if (ACol = 3) and (Idx >= 0) and (Idx < FLoad) then
    begin
      if Abs(FTenants[Idx].Deviation) > 0.1 then C.Font.Color := clWarm
      else C.Font.Color := clGood;
    end;
  if (ACol = 6) and (Idx >= 0) and (Idx < FLoad) then
    begin
      if FTenants[Idx].Anomaly then C.Font.Color := clWarm
      else C.Font.Color := clGood;
    end;
  C.Brush.Style := bsClear;
  C.TextOut(Rect.Left + 6, Rect.Top + 7, sgMain.Cells[ACol, ARow]);
  C.Brush.Style := bsSolid;
end;

procedure TEnergyForm.DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
  State: TGridDrawState);
var
  G: TStringGrid;
  C: TCanvas;
  S: string;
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
  S := G.Cells[ACol, ARow];
  { a loss against the meter is warm, a saving is good, and a tenant that needs
    its meter checked is flagged in the decision column }
  if (G = sgRoute) and (ACol = 3) then
    begin
      if Pos('-', S) > 0 then C.Font.Color := clWarm
      else if S <> '0' then C.Font.Color := clGood;
    end;
  if (G = sgRoute) and (ACol = 4) and (S = '查表') then C.Font.Color := clWarm;
  if (G = sgLedger) and (ACol = 2) and (Pos('+', S) > 0) then C.Font.Color := clWarm;
  C.Brush.Style := bsClear;
  C.TextOut(Rect.Left + 6, Rect.Top + 7, S);
  C.Brush.Style := bsSolid;
end;

procedure TEnergyForm.PaintRoute(Sender: TObject);
var
  C: TCanvas;
  W, H, I, K, X, Base, BarW, BarH, Gap: Integer;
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
  C.TextOut(12, 10, Format('每户三种摊法的账单（本页高亮 %s）', [RouteName(FPage)]));
  C.Brush.Style := bsSolid;
  MaxV := 1;
  for I := 0 to FLoad - 1 do
    for K := 0 to 2 do
      if FTenants[I].Bill[K] > MaxV then MaxV := FTenants[I].Bill[K];
  Base := H - 42;
  Gap := (W - 70) div Max(1, FLoad);
  BarW := Max(8, (Gap - 26) div 3);
  for I := 0 to FLoad - 1 do
    begin
      X := 40 + Gap * I;
      for K := 0 to 2 do
        begin
          BarH := Round((Base - 50) * FTenants[I].Bill[K] / MaxV);
          if K = FPage - 1 then C.Brush.Color := clAccent
          else C.Brush.Color := TColor($00503C2C);
          C.FillRect(MRect(X + K * (BarW + 3), Base - BarH,
            X + K * (BarW + 3) + BarW, Base));
        end;
      C.Brush.Style := bsClear;
      C.Font.Color := clMuted;
      C.TextOut(X, Base + 8, FTenants[I].Name);
      { the value above the bar is always the highlighted rule, even when it is
        not the tallest of the three }
      BarH := Round((Base - 50) * FTenants[I].Bill[FPage - 1] / MaxV);
      C.Font.Color := clInk;
      C.TextOut(X, Base - BarH - 20, FormatFloat('#,##0', FTenants[I].Bill[FPage - 1]));
      C.Brush.Style := bsSolid;
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(30, Base);
  C.LineTo(W - 12, Base);
end;

procedure TEnergyForm.FormResize(Sender: TObject);
begin
  if Assigned(pbRoute) then pbRoute.Invalidate;
  if Assigned(sgMain) then sgMain.Invalidate;
  PinPageLabel;
end;

procedure TEnergyForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TEnergyForm.SaveWindow(const AFile: string): Boolean;
begin
  { the source bitblitted the desktop; the port asks the shared helper, which
    renders the client area into a real PNG }
  Result := CaptureForm(Self, AFile);
end;

function TEnergyForm.SavePages(const ADir: string): Integer;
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

function TEnergyForm.BillOf(const AIndex, ARoute: Integer): Double;
begin
  Result := FTenants[AIndex].Bill[ARoute - 1];
end;

function TEnergyForm.RefMoney: Double;
begin
  Result := FRefMoney;
end;

function TEnergyForm.TotalControls: Integer;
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

procedure TEnergyForm.DumpUi(const AFile: string);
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

function TEnergyForm.ReportText: string;
begin
  Result :=
    Format('tenants=%d', [FLoad]) + LineEnding +
    Format('anomaly=%d', [AnomalyCount]) + LineEnding +
    Format('area_bill=%.2f', [TotalBill(1)]) + LineEnding +
    Format('meter_bill=%.2f', [TotalBill(2)]) + LineEnding +
    Format('base_bill=%.2f', [TotalBill(3)]) + LineEnding +
    Format('back_charge=%.2f', [BackChargeTotal]) + LineEnding +
    Format('ref_money=%.0f', [FRefMoney]) + LineEnding +
    Format('controls=%d', [TotalControls]) + LineEnding +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + LineEnding;
end;

end.
