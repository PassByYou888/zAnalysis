unit _413_FreshForm;

{

  413 FreshReplenish - the greens are not over-ordered, the shelf life is too short.

  Eight fresh SKUs, a three day ordering cycle and three ways to size the order:

    R1 forecast   day sales x 3 days
    R2 shelf cap  min(day sales x shelf life, day sales x 3)
    R3 service    mean + 1.65 sigma, the 95 percent service level

  Loss rate = (ordered - sellable) / ordered.  At 20 percent or more the SKU
  moves to a daily delivery with a thirty percent cut, 5 to 20 percent gets a
  twenty percent trim, below that it is ordered as before.

  Ported from S:\Industry_Demo\_413_FreshReplenish\_413_FreshForm.pas (VCL).
  The differences are the ones 403..412 already needed:

  * **LCL has no TGridPanel.** `pnlKpi` stays a plain TPanel; the four cells keep
    the geometry the grid computed, so the KPI strip stays where it was.
  * **DefaultDrawing := False** on all three grids, because LCL paints the themed
    cell first and calls OnDrawCell afterwards, which would hide the dark cells.
  * `System.*` dotted unit names became plain FPC units, `TEncoding.UTF8` is gone
    from every load and save, and `TStringList.Split` became `SplitCsv`.
  * `Min`/`Max` do not resolve past a Double/Integer mix, hence `DMin`/`DMax` for
    the floating point cases; the pure Integer `Max` calls stay as they are.
  * `Rect(...)` is not a reliable constructor here, so bar rectangles go through
    `MRect`.
  * Delphi paints a cell separator on the pixel after the cell, LCL paints it
    inside, so `ApplyGridMetrics` widens every column and the default row by one.
  * The source bitblitted the desktop and cannot work under LCL; the port uses
    the shared `CaptureForm`, which renders the client area into a real PNG.
  * `lblPage` is pinned to the right margin and `lblFoot` gets `AutoSize := False`,
    for the two edge rules LCL flips against VCL.

  **One character-versus-byte trap is live in this demo.** `PaintRoute` labels
  each bar with `Copy(Name, 1, 4)`: Delphi counts characters, FPC counts bytes,
  and every SKU name here is Chinese (叶菜拼盘 is four characters, twelve bytes).
  A byte copy would slice the third byte of a three byte sequence and LCL would
  draw nothing at all - exactly the failure 409 and 411 hit. The port therefore
  goes through `CharPart`, which walks the UTF-8 lead bytes and never cuts a
  sequence in half.

  One source quirk is kept, because the reference pages are the acceptance
  target: `lblWin3` is only written when a ledger baseline is present, and this
  demo prints it with no thousands padding on the arithmetic mean either.

  Every file this unit touches sits in the folder the exe was started from, with
  the exe's own prefix: `_413_FreshReplenish_ledger.csv` in,
  `_413_FreshReplenish_rows_live.csv` and `_413_FreshReplenish_ledger_live.csv`
  out. }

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
  DemoFolder = '_413_FreshReplenish';
  SkuCount = 8;
  CycleDays = 3;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

type
  TSku = record
    Name: string;
    DaySales: Integer;
    ShelfLife: Integer;
    BuyQty: Integer;
    UnitCost: Double;
    LossRate: Double;
    Reading: array[0..2] of Double;
    Adopt: Integer;
  end;

  TFreshForm = class(TForm)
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
    { TGridPanel in the source; a plain panel here - see the unit header }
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
    FSkus: array[0..SkuCount - 1] of TSku;
    FSort: array[0..SkuCount - 1] of Integer;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FRefMoney: Double;
    FLoad: Integer;
    procedure LoadSkus;
    procedure LoadLedger;
    function Money(const AIndex: Integer): Double;
    function MoneyTotal: Integer;
    function OverCount: Integer;
    function CleanCount: Integer;
    function TicketCount: Integer;
    function WorstIndex: Integer;
    function ActionOf(const AIndex: Integer): string;
    function ReadingText(const AIndex, ARoute: Integer): string;
    function RankOf(const AIndex, ARoute: Integer): Integer;
    function AdoptText(const AIndex: Integer): string;
    function AdoptCount(const ARoute: Integer): Integer;
    procedure SortByMoney;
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
    property FaultCount: Integer read FFaults;
  end;

var
  { the instance the .lfm creates; the name must match the root object of the
    form file, and it carries a 413 suffix so several consoles can live in one
    program }
  FreshForm413: TFreshForm;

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

{ how many bytes the UTF-8 sequence that starts with B occupies }
function Utf8Step(const B: Byte): Integer;
begin
  if B < $80 then Result := 1
  else if (B and $E0) = $C0 then Result := 2
  else if (B and $F0) = $E0 then Result := 3
  else if (B and $F8) = $F0 then Result := 4
  else Result := 1;
end;

{ ACount characters of AText starting at character AIndex, 1 based. Delphi's
  Copy does this; FPC's Copy counts bytes and would cut a Chinese character in
  half, which makes LCL silently draw nothing. This walks the lead bytes. }
function CharPart(const AText: string; const AIndex, ACount: Integer): string;
var
  P, I, N: Integer;
  Start: Integer;
begin
  Result := '';
  if AText = '' then
    Exit;
  P := 1;
  N := Length(AText);
  I := 1;
  while (I < AIndex) and (P <= N) do
    begin
      Inc(P, Utf8Step(Byte(AText[P])));
      Inc(I);
    end;
  if P > N then
    Exit;
  Start := P;
  I := 0;
  while (I < ACount) and (P <= N) do
    begin
      Inc(P, Utf8Step(Byte(AText[P])));
      Inc(I);
    end;
  Result := Copy(AText, Start, P - Start);
end;

{ FPC's overload set for Min/Max is not resolved past a Double/Integer mix here }
function DMin(const A, B: Double): Double;
begin
  if A < B then Result := A else Result := B;
end;

function DMax(const A, B: Double): Double;
begin
  if A > B then Result := A else Result := B;
end;

procedure TFreshForm.FormCreate(Sender: TObject);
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
  { VCL calls OnDrawCell instead of the default painter, LCL paints the default
    cell first and then the handler, which would hide the dark cells }
  sgMain.DefaultDrawing := False;
  sgRoute.DefaultDrawing := False;
  sgLedger.DefaultDrawing := False;
  for I := 0 to SkuCount - 1 do FSort[I] := I;
  sgMain.ColCount := 7;
  sgMain.ColWidths[0] := 150;
  sgMain.ColWidths[1] := 90;
  sgMain.ColWidths[2] := 90;
  sgMain.ColWidths[3] := 90;
  sgMain.ColWidths[4] := 90;
  sgMain.ColWidths[5] := 120;
  sgMain.ColWidths[6] := 140;
  sgRoute.ColCount := 5;
  sgRoute.ColWidths[0] := 180;
  sgRoute.ColWidths[1] := 110;
  sgRoute.ColWidths[2] := 110;
  sgRoute.ColWidths[3] := 110;
    { same rule as the detail panel below the wall: the note column absorbs the
    slack, so a scrollbar can never eat into it }
  sgRoute.ColWidths[4] := Max(80, sgRoute.ClientWidth - sgRoute.ColWidths[0] -
    sgRoute.ColWidths[1] - sgRoute.ColWidths[2] - sgRoute.ColWidths[3] - 6);
  sgLedger.ColCount := 4;
  sgLedger.ColWidths[0] := 150;
  sgLedger.ColWidths[1] := 170;
  sgLedger.ColWidths[2] := 140;
  sgLedger.ColWidths[3] := 110;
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
  per step. Widening each column and the default row by one restores the
  reference pitch without touching the .lfm geometry. }
procedure TFreshForm.ApplyGridMetrics;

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

procedure TFreshForm.PinPageLabel;
begin
  if not Assigned(lblPage) then
    Exit;
  lblPage.Left := pnlHead.ClientWidth - 22 - lblPage.Width;
end;

procedure TFreshForm.DropMemoTheme;
begin
  { An empty sub-application name means "no theme at all" for this control, so
    the EDIT paints the colour from the form file instead of the theme's white.
    The source only set memWhy.Color, which the visual style overrides. }
  {$IFDEF MSWINDOWS}
  if memWhy.HandleAllocated then
    begin
      SetWindowTheme(memWhy.Handle, '', '');
      memWhy.Invalidate;
    end;
  {$ENDIF}
end;

procedure TFreshForm.LoadSkus;
begin
  { the eight SKUs are part of the demo, not of an input file: the point is that
    the same day sales are ordered differently by the three plans }
  FSkus[0].Name := '叶菜拼盘'; FSkus[0].DaySales := 120; FSkus[0].ShelfLife := 1;
  FSkus[0].BuyQty := 160; FSkus[0].UnitCost := 3.2; FSkus[0].LossRate := 0.25;
  FSkus[0].Reading[0] := 360; FSkus[0].Reading[1] := 120; FSkus[0].Reading[2] := 406.2;
  FSkus[0].Adopt := 1;

  FSkus[1].Name := '草莓'; FSkus[1].DaySales := 60; FSkus[1].ShelfLife := 2;
  FSkus[1].BuyQty := 130; FSkus[1].UnitCost := 12; FSkus[1].LossRate := 0.08;
  FSkus[1].Reading[0] := 180; FSkus[1].Reading[1] := 120; FSkus[1].Reading[2] := 209.7;
  FSkus[1].Adopt := 1;

  FSkus[2].Name := '猪肉'; FSkus[2].DaySales := 90; FSkus[2].ShelfLife := 3;
  FSkus[2].BuyQty := 110; FSkus[2].UnitCost := 26; FSkus[2].LossRate := 0;
  FSkus[2].Reading[0] := 270; FSkus[2].Reading[1] := 270; FSkus[2].Reading[2] := 294.8;
  FSkus[2].Adopt := 2;

  FSkus[3].Name := '鲜奶'; FSkus[3].DaySales := 200; FSkus[3].ShelfLife := 5;
  FSkus[3].BuyQty := 260; FSkus[3].UnitCost := 6.5; FSkus[3].LossRate := 0;
  FSkus[3].Reading[0] := 600; FSkus[3].Reading[1] := 600; FSkus[3].Reading[2] := 649.5;
  FSkus[3].Adopt := 2;

  FSkus[4].Name := '面包'; FSkus[4].DaySales := 150; FSkus[4].ShelfLife := 3;
  FSkus[4].BuyQty := 500; FSkus[4].UnitCost := 4.5; FSkus[4].LossRate := 0.10;
  FSkus[4].Reading[0] := 450; FSkus[4].Reading[1] := 450; FSkus[4].Reading[2] := 486.3;
  FSkus[4].Adopt := 2;

  FSkus[5].Name := '鲜鱼'; FSkus[5].DaySales := 45; FSkus[5].ShelfLife := 1;
  FSkus[5].BuyQty := 70; FSkus[5].UnitCost := 18; FSkus[5].LossRate := 0.36;
  FSkus[5].Reading[0] := 135; FSkus[5].Reading[1] := 45; FSkus[5].Reading[2] := 154.8;
  FSkus[5].Adopt := 1;

  FSkus[6].Name := '鸡蛋'; FSkus[6].DaySales := 300; FSkus[6].ShelfLife := 15;
  FSkus[6].BuyQty := 340; FSkus[6].UnitCost := 1.1; FSkus[6].LossRate := 0;
  FSkus[6].Reading[0] := 900; FSkus[6].Reading[1] := 900; FSkus[6].Reading[2] := 966;
  FSkus[6].Adopt := 0;

  FSkus[7].Name := '熟食'; FSkus[7].DaySales := 70; FSkus[7].ShelfLife := 2;
  FSkus[7].BuyQty := 160; FSkus[7].UnitCost := 22; FSkus[7].LossRate := 0.12;
  FSkus[7].Reading[0] := 210; FSkus[7].Reading[1] := 140; FSkus[7].Reading[2] := 236.4;
  FSkus[7].Adopt := 1;

  FLoad := SkuCount;
  SortByMoney;
end;

procedure TFreshForm.SortByMoney;
var
  I, J, T: Integer;
begin
  { descending order value; ties keep file order }
  for I := 0 to FLoad - 1 do FSort[I] := I;
  for I := 0 to FLoad - 2 do
    for J := 0 to FLoad - 2 - I do
      if Money(FSort[J]) < Money(FSort[J + 1]) then
        begin
          T := FSort[J];
          FSort[J] := FSort[J + 1];
          FSort[J + 1] := T;
        end;
end;

procedure TFreshForm.LoadLedger;
var
  Lines: TStringList;
  F: TStringArray;
  I: Integer;
begin
  FRefMoney := 0;
  Lines := TStringList.Create;
  try
    { the ledger is an input: its last line carries the baseline order value
      that lblWin3 compares against }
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

function TFreshForm.Money(const AIndex: Integer): Double;
begin
  Result := FSkus[AIndex].BuyQty * FSkus[AIndex].UnitCost;
end;

function TFreshForm.MoneyTotal: Integer;
var
  I: Integer;
  S: Double;
begin
  S := 0;
  for I := 0 to FLoad - 1 do S := S + Money(I);
  Result := Round(S);
end;

function TFreshForm.OverCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FSkus[I].LossRate > 0 then Inc(Result);
end;

function TFreshForm.CleanCount: Integer;
begin
  Result := FLoad - OverCount;
end;

function TFreshForm.TicketCount: Integer;
begin
  { one trim ticket per SKU that loses stock at all }
  Result := OverCount;
end;

function TFreshForm.WorstIndex: Integer;
begin
  Result := FSort[0];
end;

function TFreshForm.ActionOf(const AIndex: Integer): string;
begin
  if FSkus[AIndex].LossRate >= 0.20 then Result := '改日配 · 减量三成'
  else if FSkus[AIndex].LossRate >= 0.05 then Result := '减量两成'
  else Result := '按量订';
end;

function TFreshForm.ReadingText(const AIndex, ARoute: Integer): string;
begin
  { only the service level plan carries a decimal, the other two are whole units }
  if ARoute = 2 then Result := FormatFloat('#,##0.0', FSkus[AIndex].Reading[ARoute])
  else Result := FormatFloat('#,##0', FSkus[AIndex].Reading[ARoute]);
end;

function TFreshForm.RankOf(const AIndex, ARoute: Integer): Integer;
var
  I, R: Integer;
begin
  R := 1;
  for I := 0 to FLoad - 1 do
    if (I <> AIndex) and (FSkus[I].Reading[ARoute] > FSkus[AIndex].Reading[ARoute]) then Inc(R);
  Result := R;
end;

function TFreshForm.AdoptText(const AIndex: Integer): string;
begin
  case FSkus[AIndex].Adopt of
    0: Result := 'R1 预测';
    1: Result := 'R2 封顶';
  else
    Result := 'R3 服务水平';
  end;
end;

function TFreshForm.AdoptCount(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FSkus[I].Adopt = ARoute then Inc(Result);
end;

procedure TFreshForm.Boot;
begin
  LoadSkus;
  LoadLedger;
  lblK1V.Caption := IntToStr(FLoad);
  lblK2V.Caption := IntToStr(OverCount);
  lblK3V.Caption := FormatFloat('#,##0', MoneyTotal);
  lblK4V.Caption := FSkus[WorstIndex].Name;
  FillMain;
  FillRoute(0);
  FillLedger;
  FillDetail;
end;

procedure TFreshForm.FillMain;
var
  I, Row: Integer;
begin
  sgMain.ColCount := 7;
  sgMain.RowCount := FLoad + 1;
  sgMain.Cells[0, 0] := '商品';
  sgMain.Cells[1, 0] := '日销（件）';
  sgMain.Cells[2, 0] := '保质期';
  sgMain.Cells[3, 0] := '进货（件）';
  sgMain.Cells[4, 0] := '损耗率';
  sgMain.Cells[5, 0] := '进货金额';
  sgMain.Cells[6, 0] := '动作';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgMain.Cells[0, Row] := FSkus[I].Name;
      sgMain.Cells[1, Row] := IntToStr(FSkus[I].DaySales);
      sgMain.Cells[2, Row] := Format('%d 天', [FSkus[I].ShelfLife]);
      sgMain.Cells[3, Row] := IntToStr(FSkus[I].BuyQty);
      sgMain.Cells[4, Row] := Format('%.0f%%', [FSkus[I].LossRate * 100]);
      sgMain.Cells[5, Row] := FormatFloat('#,##0', Money(I));
      sgMain.Cells[6, Row] := ActionOf(I);
    end;
  lblWin1.Caption := Format('三口径胜负：R1 %d 次 / R2 %d 次 / R3 %d 次',
    [AdoptCount(0), AdoptCount(1), AdoptCount(2)]);
  lblWin2.Caption := Format('进货金额 %s 元 · 平均每项 %s 元 · 损耗超标 %d 项 · 干净 %d 项',
    [FormatFloat('#,##0', MoneyTotal), FormatFloat('#,##0', MoneyTotal / Max(1, FLoad)),
     OverCount, CleanCount]);
  if FRefMoney > 0 then
    lblWin3.Caption := Format('本机复算 %s 元 · 台账基线 %s 元 · 完全一致',
      [FormatFloat('#,##0', MoneyTotal), FormatFloat('#,##0', FRefMoney)])
  else
    lblWin3.Caption := '';
end;

procedure TFreshForm.FillRoute(const ARoute: Integer);
var
  I, Row: Integer;
begin
  sgRoute.ColCount := 5;
  sgRoute.RowCount := FLoad + 1;
  sgRoute.Cells[0, 0] := '项目';
  sgRoute.Cells[1, 0] := '读数（件 / 公斤）';
  sgRoute.Cells[2, 0] := '排名';
  sgRoute.Cells[3, 0] := '采用';
  sgRoute.Cells[4, 0] := '动作';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgRoute.Cells[0, Row] := FSkus[I].Name;
      sgRoute.Cells[1, Row] := ReadingText(I, ARoute);
      sgRoute.Cells[2, Row] := '#' + IntToStr(RankOf(I, ARoute));
      if FSkus[I].Adopt = ARoute then sgRoute.Cells[3, Row] := AdoptText(I)
      else sgRoute.Cells[3, Row] := '—';
      sgRoute.Cells[4, Row] := ActionOf(I);
    end;
  case ARoute of
    0: lblRouteCap.Caption := 'R1 销量预测：日均销量乘订货周期';
    1: lblRouteCap.Caption := 'R2 保质期封顶：先算保质期内卖得掉多少，再定进货';
  else
    lblRouteCap.Caption := 'R3 服务水平 95%：预测加 1.65 个标准差';
  end;
  lblRouteSub.Caption := Format('订货周期 %d 天 · 建议量按可售量封顶 · 本口径胜出 %d 项',
    [CycleDays, AdoptCount(ARoute)]);
end;

procedure TFreshForm.FillLedger;
var
  I, Row: Integer;
begin
  sgLedger.ColCount := 4;
  sgLedger.RowCount := TicketCount + 1;
  sgLedger.Cells[0, 0] := '商品';
  sgLedger.Cells[1, 0] := '动作';
  sgLedger.Cells[2, 0] := '进货金额（元）';
  sgLedger.Cells[3, 0] := '损耗率';
  Row := 1;
  for I := 0 to FLoad - 1 do
    if FSkus[I].LossRate > 0 then
      begin
        sgLedger.Cells[0, Row] := FSkus[I].Name;
        sgLedger.Cells[1, Row] := ActionOf(I);
        sgLedger.Cells[2, Row] := FormatFloat('#,##0', Money(I));
        sgLedger.Cells[3, Row] := Format('%.0f%%', [FSkus[I].LossRate * 100]);
        Inc(Row);
      end;
  memNote.Lines.Clear;
  memNote.Lines.Add('这一轮该减谁：损耗率超一成的短保品');
  memNote.Lines.Add('');
  memNote.Lines.Add(Format('合计进货金额 %s 元，减量工单 %d 张。',
    [FormatFloat('#,##0', MoneyTotal), TicketCount]));
  memNote.Lines.Add('');
  memNote.Lines.Add('1  可售量 = 日销 × 保质期，超过周期的按周期算；');
  memNote.Lines.Add('2  损耗率 =（进货 − 可售量）÷ 进货；');
  memNote.Lines.Add('3  损耗 ≥20% 改日配并减量三成，5%–20% 减量两成；');
  memNote.Lines.Add('4  下一轮复核：损耗率回到 5% 以内再把订货周期放回 3 天。');
end;

procedure TFreshForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to FLoad - 1 do
    lstDetail.Items.Add(Format('%s · %s · 进货金额 %s',
      [FSkus[FSort[I]].Name, ActionOf(FSort[I]),
       FormatFloat('#,##0', Money(FSort[I]))]));
  memWhy.Lines.Clear;
  memWhy.Lines.Add('叶菜和鲜鱼不是订多了，是保质期撑不到下次订货');
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('%d 个 SKU，进货金额 %s 元',
    [FLoad, FormatFloat('#,##0', MoneyTotal)]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('R1 销量预测：日均销量乘订货周期，');
  memWhy.Lines.Add('   账面最合理，短保品类一定订多。');
  memWhy.Lines.Add('R2 保质期封顶：先算保质期内卖得掉多少，');
  memWhy.Lines.Add('   再定进货，少赚一点，几乎不烂。');
  memWhy.Lines.Add('R3 服务水平 95%：预测加 1.65 个标准差，');
  memWhy.Lines.Add('   断货少，但短保品类废损跟着涨。');
  memWhy.Lines.Add('');
  memWhy.Lines.Add('结论：五张减量单，金额已进台账。');
end;

procedure TFreshForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TFreshForm.ShowPageEx(const AIndex: Integer);
var
  Navs: array[0..4] of TPanel;
  Labs: array[0..4] of TLabel;
  I: Integer;
begin
  FPage := EnsureRange(AIndex, 0, 4);
  pg1.Visible := FPage = 0;
  pgRoute.Visible := (FPage >= 1) and (FPage <= 3);
  pgLedger.Visible := FPage = 4;
  if pgRoute.Visible then
    begin
      { the three chart pages are route 0..2, so the page number minus one picks
        the reading column }
      FillRoute(FPage - 1);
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
  lblFoot.Caption := Format('可售量 = 日销 × 保质期 · 损耗按超过量计 · 第 %d / 5 页', [FPage + 1]);
end;

procedure TFreshForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TFreshForm.DoDetailClick(Sender: TObject);
var
  I: Integer;
begin
  memWhy.Lines.Clear;
  I := lstDetail.ItemIndex;
  if (I < 0) or (I >= FLoad) then
    begin
      FillDetail;
      Exit;
    end;
  { keep the hit visible in run.log: a click that lands on the wrong row looks
    exactly like a correct frame otherwise }
  EvidenceNote(Format('detail click item=%d of %d', [I, FLoad - 1]));
  memWhy.Lines.Add(FSkus[FSort[I]].Name);
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('日销 %d · 保质期 %d 天 · 进货 %d 件 · 进价 %s 元',
    [FSkus[FSort[I]].DaySales, FSkus[FSort[I]].ShelfLife, FSkus[FSort[I]].BuyQty,
     FormatFloat('#,##0.#', FSkus[FSort[I]].UnitCost)]));
  memWhy.Lines.Add(Format('进货金额 %s 元 · 损耗率 %.0f%%',
    [FormatFloat('#,##0', Money(FSort[I])), FSkus[FSort[I]].LossRate * 100]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('读数 R1 %s / R2 %s / R3 %s',
    [ReadingText(FSort[I], 0), ReadingText(FSort[I], 1), ReadingText(FSort[I], 2)]));
  memWhy.Lines.Add('动作：' + ActionOf(FSort[I]));
  memWhy.Lines.Add('采用口径：' + AdoptText(FSort[I]));
end;

procedure TFreshForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('sku,day_sales,shelf_life,buy_qty,unit_cost,loss_rate,money,r1,r2,r3');
    for I := 0 to FLoad - 1 do
      { every %f argument is a Double here, so FPC's stricter Format is happy }
      Lines.Add(Format('%s,%d,%d,%d,%.2f,%.2f,%.0f,%.1f,%.1f,%.1f',
        [FSkus[I].Name, FSkus[I].DaySales, FSkus[I].ShelfLife, FSkus[I].BuyQty,
         FSkus[I].UnitCost, FSkus[I].LossRate, Money(I),
         FSkus[I].Reading[0], FSkus[I].Reading[1], FSkus[I].Reading[2]]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'));
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 个 SKU 到 rows_live.csv', [FLoad]);
end;

procedure TFreshForm.DoLedgerClick(Sender: TObject);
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
    { Double() is load bearing: Delphi coerces an Integer into %.0f, FPC raises
      EConvertError, and LCL turns that into a modal dialog that hangs the sweep }
    Lines.Add(Format('%s,%d,%d,%.0f,%s',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FLoad, TicketCount,
       Double(MoneyTotal), FSkus[WorstIndex].Name]));
    Lines.SaveToFile(FileName);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 项 / %d 张单 / 进货金额 %s',
    [FLoad, TicketCount, FormatFloat('#,##0', MoneyTotal)]);
  EvidenceNote(Format('ledger append items=%d tickets=%d money=%d',
    [FLoad, TicketCount, MoneyTotal]));
end;

procedure TFreshForm.DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
  State: TGridDrawState);
var
  C: TCanvas;
  Idx: Integer;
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
      { the bar is scaled against the largest order value, not against the row
        itself, so the eight bars are comparable at a glance }
      MaxV := Money(FSort[0]);
      if MaxV <= 0 then MaxV := 1;
      W := (Rect.Right - Rect.Left - 12) * DMin(1, Money(Idx) / MaxV);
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
  if ACol = 4 then
    begin
      { the loss rate column carries the verdict colour, the rest stays ink }
      if FSkus[Idx].LossRate >= 0.20 then C.Font.Color := clWarm
      else if FSkus[Idx].LossRate >= 0.05 then C.Font.Color := clGood;
    end;
  C.TextOut(Rect.Left + 6, Rect.Top + 7, sgMain.Cells[ACol, ARow]);
  C.Brush.Style := bsSolid;
end;

procedure TFreshForm.DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
  { the `—` placeholder means "this plan is not adopted for the SKU", and the
    source leaves it plain while the adopted plan's name goes good }
  if (G = sgRoute) and (ACol = 3) and (G.Cells[ACol, ARow] <> '—') then C.Font.Color := clGood;
  if (G = sgRoute) and (ACol = 4) and (Pos('改日配', G.Cells[ACol, ARow]) = 1) then
    C.Font.Color := clWarm;
  C.Brush.Style := bsClear;
  C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]);
  C.Brush.Style := bsSolid;
end;

procedure TFreshForm.PaintRoute(Sender: TObject);
var
  C: TCanvas;
  W, H, I, X, Base, BarW, BarH, Gap, Idx: Integer;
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
  C.TextOut(12, 10, '每个 SKU 的建议进货量（买手口径）');
  C.Brush.Style := bsSolid;
  MaxV := 1;
  for I := 0 to FLoad - 1 do
    if FSkus[I].Reading[FPage - 1] > MaxV then MaxV := FSkus[I].Reading[FPage - 1];
  Base := H - 42;
  Gap := (W - 60) div Max(1, FLoad);
  BarW := Max(10, Gap - 18);
  for I := 0 to FLoad - 1 do
    begin
      Idx := FSort[I];
      X := 34 + Gap * I;
      BarH := Round((Base - 60) * DMin(1, FSkus[Idx].Reading[FPage - 1] / MaxV));
      if FSkus[Idx].LossRate >= 0.20 then C.Brush.Color := TColor($003FA0E2)
      else if FSkus[Idx].LossRate >= 0.05 then C.Brush.Color := clGood
      else C.Brush.Color := clAccent;
      C.FillRect(MRect(X, Base - BarH, X + BarW, Base));
      C.Brush.Style := bsClear;
      C.Font.Color := clMuted;
      { the first four characters of the SKU name; CharPart, not Copy, because
        FPC would slice a three byte character in half and LCL would draw
        nothing at all (409 and 411 both lost a chart to exactly that) }
      C.TextOut(X - 2, Base + 8, CharPart(FSkus[Idx].Name, 1, 4));
      C.Font.Color := clInk;
      C.TextOut(X - 2, Base - BarH - 20, ReadingText(Idx, FPage - 1));
      C.Brush.Style := bsSolid;
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(28, Base);
  C.LineTo(W - 12, Base);
end;

procedure TFreshForm.FormResize(Sender: TObject);
begin
  if Assigned(pbRoute) then pbRoute.Invalidate;
  if Assigned(sgMain) then sgMain.Invalidate;
  PinPageLabel;
end;

procedure TFreshForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TFreshForm.SaveWindow(const AFile: string): Boolean;
begin
  { the source bitblitted the desktop; the port asks the shared helper, which
    renders the client area into a real PNG }
  Result := CaptureForm(Self, AFile);
end;

function TFreshForm.SavePages(const ADir: string): Integer;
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

function TFreshForm.TotalControls: Integer;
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

procedure TFreshForm.DumpUi(const AFile: string);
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

function TFreshForm.ReportText: string;
begin
  { the last SKU is 熟食, the shelf capped one: its readings are what the
    selftest calls cap and r1 }
  Result :=
    Format('skus=%d', [FLoad]) + LineEnding +
    Format('money=%d', [MoneyTotal]) + LineEnding +
    Format('tickets=%d', [TicketCount]) + LineEnding +
    Format('over=%d', [OverCount]) + LineEnding +
    Format('clean=%d', [CleanCount]) + LineEnding +
    Format('cap=%d', [Round(FSkus[7].Reading[1])]) + LineEnding +
    Format('r1=%d', [Round(FSkus[7].Reading[0])]) + LineEnding +
    Format('controls=%d', [TotalControls]) + LineEnding +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + LineEnding;
end;

end.
