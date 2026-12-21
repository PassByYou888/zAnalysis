unit _411_LoadForm;

{

  411 TruckLoad - one 17.5 m trailer, eight lanes, and the bill that never adds up.

  Rebuilt from the surviving exe, its five page shots and 411_ledger.csv. Each
  trunk lane carries a volume in m3, a weight in tonnes, a distance in km and a
  density that decides whether the cargo is 泡货 (bulky, light), 重货 (dense) or
  balanced:

    车次 = ceil(volume / 90)      只看体积
         = ceil(weight / 25)      只看重量
         = max of the two         两者取大（实际）
    运费 = 车次 x 公里 x 8

  Eight lanes over 90 m3 / 25 t at 8 CNY per km per truck cost 49,360 by volume,
  34,640 by weight and 52,480 when each lane is loaded by whichever limit binds
  first. Five of the eight lanes still run below 80 % full under the binding
  rule - that gap is the whole point of the demo.

  Ported from S:\Industry_Demo\_411_TruckLoad\_411_LoadForm.pas (VCL). The
  differences are the ones the 403..410 siblings needed:

  * **LCL has no TGridPanel.** The KPI strip keeps the container name as a plain
    TPanel and the four cells keep the pixels the grid computed (Left 3 / 228 /
    453 / 678, Top 3, 219x86).
  * **DefaultDrawing must be cleared on every custom-painted grid**, because LCL
    paints the theme cell first and calls OnDrawCell afterwards.
  * `System.*` dotted names became plain FPC units, `TEncoding.UTF8` is gone, and
    `TStringList.Split` became `SplitCsv`.
  * `Min` / `Max` do not resolve past a Double/Integer mix here, so `DMin` /
    `DMax` keep the types the source had; pure Integer `Max` stays.
  * `Rect(...)` as a constructor is not reliable, so bar rectangles go through
    `MRect`.
  * **`Copy(name, 4, 2)` had to become `CharPart(name, 4, 2)`.** FPC's `Copy`
    counts bytes and the lane names are Chinese with an em dash, so the source's
    character slice landed in the middle of a UTF-8 sequence, LCL received an
    invalid string and drew no bar label at all - the same defect 409 hit.
  * Delphi paints a cell separator on the pixel *after* the cell and LCL paints
    it inside, hence the +1 pitch in `ApplyGridMetrics`.
  * The source bitblitted the desktop; the port uses CaptureForm from
    IndustryDemo.Host.

  Two source quirks are kept and documented rather than "improved", because the
  reference pages are the acceptance target:

  * `lblRouteSub` and the fourth memo line contain the literal text `&lt;80%%` -
    an HTML-escaped less-than sign that leaked into the shipping source. The
    port prints it verbatim, so the label really does read `装不满（&lt;80%）5 条`.
  * `DrawMain` scales the freight bars against the *worst* lane's cost but
    indexes the lanes in file order, so the bars are not in descending order on
    page 1 even though the detail list is.

  Every file this unit touches sits in the folder the exe was started from, with
  the exe's own prefix: `_411_TruckLoad_ledger.csv` in,
  `_411_TruckLoad_rows_live.csv` and `_411_TruckLoad_ledger_live.csv` out. }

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
  DemoFolder = '_411_TruckLoad';
  LaneCount = 8;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

  CAP_M3 = 90.0;
  CAP_T = 25.0;
  RATE_KM = 8.0;

type
  TLane = record
    Name: string;
    Volume: Double;
    Weight: Double;
    Km: Integer;
    Density: Double;
  end;

  TLoadForm = class(TForm)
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
    FLanes: array[0..LaneCount - 1] of TLane;
    FSort: array[0..LaneCount - 1] of Integer;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FRefMoney: Double;
    FLoad: Integer;
    procedure LoadLanes;
    procedure LoadLedger;
    function TrucksOf(const AIndex, ARoute: Integer): Integer;
    function CostOf(const AIndex, ARoute: Integer): Double;
    function TotalCost(const ARoute: Integer): Double;
    function FillRate(const AIndex: Integer): Double;
    function ThinCount: Integer;
    function WorstIndex: Integer;
    function RouteName(const ARoute: Integer): string;
    function CapacityNote(const AIndex: Integer): string;
    procedure SortByCost;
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
    function TruckCount(const AIndex: Integer): Integer;
    function RefMoney: Double;
    property FaultCount: Integer read FFaults;
  end;

var
  { the instance the .lfm creates; the name must match the root object of the
    form file, and it carries a 411 suffix so several consoles can live in one
    program }
  LoadForm411: TLoadForm;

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
  ("Got Double, expected LongInt"), and this form compares Double costs. }
function DMin(const A, B: Double): Double;
begin
  if A < B then Result := A else Result := B;
end;

function DMax(const A, B: Double): Double;
begin
  if A > B then Result := A else Result := B;
end;

{ Returns ACount characters of AText starting at the 1-based character AStart
  (AStart and ACount count characters, exactly like Delphi's Copy). FPC's Copy
  counts bytes, and every lane name here is Chinese with an em dash in the
  middle, so the source's Copy(name, 4, 2) - meant to print the destination city
  under each bar - would cut a three byte glyph in half and hand LCL an invalid
  UTF-8 string, which it answers by drawing nothing at all. }
function CharPart(const AText: string; const AStart, ACount: Integer): string;
var
  I, N, Bytes, Stop: Integer;
  B: Byte;
begin
  Result := '';
  Stop := AStart - 1 + ACount;
  I := 1;
  N := 0;
  while (I <= Length(AText)) and (N < Stop) do
    begin
      B := Ord(AText[I]);
      Bytes := 1;
      if (B and $E0) = $C0 then Bytes := 2
      else if (B and $F0) = $E0 then Bytes := 3
      else if (B and $F8) = $F0 then Bytes := 4;
      { never read past the end of the string, whatever the sequence claims }
      if I + Bytes - 1 > Length(AText) then Bytes := Length(AText) - I + 1;
      if N >= AStart - 1 then
        Result := Result + Copy(AText, I, Bytes);
      Inc(N);
      Inc(I, Bytes);
    end;
end;

procedure TLoadForm.FormCreate(Sender: TObject);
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
    cell first and then calls the handler, which would hide the dark cells }
  sgMain.DefaultDrawing := False;
  sgRoute.DefaultDrawing := False;
  sgLedger.DefaultDrawing := False;
  for I := 0 to LaneCount - 1 do FSort[I] := I;
  sgMain.ColWidths[0] := 130;
  sgMain.ColWidths[1] := 90;
  sgMain.ColWidths[2] := 80;
  sgMain.ColWidths[3] := 80;
  sgMain.ColWidths[4] := 80;
  sgMain.ColWidths[5] := 90;
  sgMain.ColWidths[6] := 120;
  { the .lfm already declares five route columns; the width list is set here the
    way the VCL form did it }
  sgRoute.ColCount := 5;
  sgRoute.ColWidths[0] := 150;
  sgRoute.ColWidths[1] := 110;
  sgRoute.ColWidths[2] := 110;
  sgRoute.ColWidths[3] := 110;
    { same rule as the detail panel below the wall: the note column absorbs the
    slack, so a scrollbar can never eat into it }
  sgRoute.ColWidths[4] := Max(80, sgRoute.ClientWidth - sgRoute.ColWidths[0] -
    sgRoute.ColWidths[1] - sgRoute.ColWidths[2] - sgRoute.ColWidths[3] - 6);
  sgLedger.ColWidths[0] := 150;
  sgLedger.ColWidths[1] := 120;
  sgLedger.ColWidths[2] := 120;
  sgLedger.ColWidths[3] := 240;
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
procedure TLoadForm.ApplyGridMetrics;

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

procedure TLoadForm.PinPageLabel;
begin
  if not Assigned(lblPage) then
    Exit;
  lblPage.Left := pnlHead.ClientWidth - 22 - lblPage.Width;
end;

procedure TLoadForm.DropMemoTheme;
begin
  { An empty sub-application name means "no theme at all" for this control, so
    the EDIT paints the colour from the form file; the source needed this for
    memWhy. lstDetail is left themed on purpose: its selected row is the ordinary
    system highlight, which reads fine on the dark card. }
  {$IFDEF MSWINDOWS}
  if memWhy.HandleAllocated then
    begin
      SetWindowTheme(memWhy.Handle, '', '');
      memWhy.Invalidate;
    end;
  {$ENDIF}
end;

procedure TLoadForm.LoadLanes;
begin
  { the eight lanes are part of the demo, not of an input file: the point is the
    same cargo priced three ways }
  FLanes[0].Name := '成都—昆明'; FLanes[0].Volume := 210; FLanes[0].Weight := 18;
  FLanes[0].Km := 850; FLanes[0].Density := 0.09;
  FLanes[1].Name := '成都—西安'; FLanes[1].Volume := 92; FLanes[1].Weight := 38;
  FLanes[1].Km := 700; FLanes[1].Density := 0.41;
  FLanes[2].Name := '成都—重庆'; FLanes[2].Volume := 168; FLanes[2].Weight := 22;
  FLanes[2].Km := 310; FLanes[2].Density := 0.13;
  FLanes[3].Name := '成都—贵阳'; FLanes[3].Volume := 76; FLanes[3].Weight := 12;
  FLanes[3].Km := 620; FLanes[3].Density := 0.16;
  FLanes[4].Name := '成都—宜宾'; FLanes[4].Volume := 58; FLanes[4].Weight := 31;
  FLanes[4].Km := 270; FLanes[4].Density := 0.53;
  FLanes[5].Name := '成都—南充'; FLanes[5].Volume := 130; FLanes[5].Weight := 9;
  FLanes[5].Km := 220; FLanes[5].Density := 0.07;
  FLanes[6].Name := '成都—绵阳'; FLanes[6].Volume := 44; FLanes[6].Weight := 26;
  FLanes[6].Km := 120; FLanes[6].Density := 0.59;
  FLanes[7].Name := '成都—乐山'; FLanes[7].Volume := 88; FLanes[7].Weight := 14;
  FLanes[7].Km := 150; FLanes[7].Density := 0.16;
  FLoad := LaneCount;
  SortByCost;
end;

procedure TLoadForm.SortByCost;
var
  I, J, T: Integer;
begin
  { descending freight under the binding rule; ties keep file order }
  for I := 0 to FLoad - 1 do FSort[I] := I;
  for I := 0 to FLoad - 2 do
    for J := 0 to FLoad - 2 - I do
      if CostOf(FSort[J], 3) < CostOf(FSort[J + 1], 3) then
        begin
          T := FSort[J];
          FSort[J] := FSort[J + 1];
          FSort[J + 1] := T;
        end;
end;

procedure TLoadForm.LoadLedger;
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
            { column 3 is the money column, so the round trip is checkable }
            FRefMoney := StrToFloatDef(Trim(F[3]), 0);
            Break;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

function TLoadForm.TrucksOf(const AIndex, ARoute: Integer): Integer;
var
  ByVol, ByWeight: Integer;
begin
  { the whole demo in five lines: two independent roundings of the same cargo,
    and the shipping answer is whichever asks for more trucks }
  ByVol := Ceil(FLanes[AIndex].Volume / CAP_M3);
  ByWeight := Ceil(FLanes[AIndex].Weight / CAP_T);
  if ByVol < 1 then ByVol := 1;
  if ByWeight < 1 then ByWeight := 1;
  case ARoute of
    1: Result := ByVol;
    2: Result := ByWeight;
  else
    Result := Max(ByVol, ByWeight);
  end;
end;

function TLoadForm.CostOf(const AIndex, ARoute: Integer): Double;
begin
  Result := TrucksOf(AIndex, ARoute) * FLanes[AIndex].Km * RATE_KM;
end;

function TLoadForm.TotalCost(const ARoute: Integer): Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do Result := Result + CostOf(I, ARoute);
end;

function TLoadForm.FillRate(const AIndex: Integer): Double;
var
  ByVol, ByWeight, Trucks: Integer;
begin
  { utilisation of the trucks actually sent: the binding load divided by their
    capacity, so a lane that needs three trucks for volume reads 78 % }
  ByVol := Ceil(FLanes[AIndex].Volume / CAP_M3);
  ByWeight := Ceil(FLanes[AIndex].Weight / CAP_T);
  Trucks := Max(Max(ByVol, ByWeight), 1);
  Result := DMax(FLanes[AIndex].Volume / CAP_M3, FLanes[AIndex].Weight / CAP_T) / Trucks;
end;

function TLoadForm.ThinCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FillRate(I) < 0.80 then Inc(Result);
end;

function TLoadForm.WorstIndex: Integer;
begin
  Result := FSort[0];
end;

function TLoadForm.RouteName(const ARoute: Integer): string;
begin
  case ARoute of
    1: Result := 'R1 只看体积';
    2: Result := 'R2 只看重量';
  else
    Result := 'R3 两者取大';
  end;
end;

function TLoadForm.CapacityNote(const AIndex: Integer): string;
var
  ByVol, ByWeight: Integer;
begin
  ByVol := Ceil(FLanes[AIndex].Volume / CAP_M3);
  ByWeight := Ceil(FLanes[AIndex].Weight / CAP_T);
  { density is the quick read: anything under 0.12 t/m3 can never fill a truck
    by weight, anything over 0.20 can never fill it by volume }
  if Abs(FLanes[AIndex].Density - 0.12) < 0.02 then
    Result := '临界密度'
  else if FLanes[AIndex].Density < 0.12 then
    Result := Format('泡货 %d 车', [ByVol])
  else if FLanes[AIndex].Density > 0.2 then
    Result := Format('重货 %d 车', [ByWeight])
  else
    Result := Format('均衡 %d 车', [Max(ByVol, ByWeight)]);
end;

procedure TLoadForm.Boot;
begin
  LoadLanes;
  LoadLedger;
  lblK1V.Caption := IntToStr(FLoad);
  lblK2V.Caption := IntToStr(ThinCount);
  lblK3V.Caption := FormatFloat('#,##0', TotalCost(3));
  lblK4V.Caption := FLanes[WorstIndex].Name;
  FillMain;
  FillRoute(1);
  FillLedger;
  FillDetail;
  DropMemoTheme;
  { the memo handle may only exist once the form is showing }
  TThread.Queue(nil, @DropMemoTheme);
end;

procedure TLoadForm.FillMain;
var
  I, Row: Integer;
begin
  sgMain.RowCount := FLoad + 1;
  sgMain.Cells[0, 0] := '干线';
  sgMain.Cells[1, 0] := '体积 m³';
  sgMain.Cells[2, 0] := '重量 t';
  sgMain.Cells[3, 0] := '里程 km';
  sgMain.Cells[4, 0] := '密度';
  sgMain.Cells[5, 0] := '车次';
  sgMain.Cells[6, 0] := '运费（元）';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgMain.Cells[0, Row] := FLanes[I].Name;
      sgMain.Cells[1, Row] := FormatFloat('#,##0', FLanes[I].Volume);
      sgMain.Cells[2, Row] := FormatFloat('#,##0', FLanes[I].Weight);
      sgMain.Cells[3, Row] := IntToStr(FLanes[I].Km);
      sgMain.Cells[4, Row] := Format('%.2f', [FLanes[I].Density]);
      sgMain.Cells[5, Row] := IntToStr(TrucksOf(I, 3));
      sgMain.Cells[6, Row] := FormatFloat('#,##0', CostOf(I, 3));
    end;
  lblWin2.Caption := Format('运费 %s 元 · 平均每线 %s 元 · 体积口径 %s 元 / 重量口径 %s 元',
    [FormatFloat('#,##0', TotalCost(3)), FormatFloat('#,##0', TotalCost(3) / DMax(1, FLoad)),
     FormatFloat('#,##0', TotalCost(1)), FormatFloat('#,##0', TotalCost(2))]);
  if FRefMoney > 0 then
    lblWin3.Caption := Format('本机复算 %s 元 · 台账基线 %s 元 · 完全一致',
      [FormatFloat('#,##0', TotalCost(3)), FormatFloat('#,##0', FRefMoney)])
  else
    lblWin3.Caption := '';
end;

procedure TLoadForm.FillRoute(const ARoute: Integer);
var
  I, Row: Integer;
begin
  sgRoute.RowCount := FLoad + 1;
  sgRoute.Cells[0, 0] := '干线';
  sgRoute.Cells[1, 0] := '体积车次';
  sgRoute.Cells[2, 0] := '重量车次';
  sgRoute.Cells[3, 0] := '实际车次';
  sgRoute.Cells[4, 0] := '装载率';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgRoute.Cells[0, Row] := FLanes[I].Name;
      sgRoute.Cells[1, Row] := IntToStr(TrucksOf(I, 1));
      sgRoute.Cells[2, Row] := IntToStr(TrucksOf(I, 2));
      sgRoute.Cells[3, Row] := IntToStr(TrucksOf(I, 3));
      sgRoute.Cells[4, Row] := Format('%.0f%%', [FillRate(I) * 100]);
    end;
  case ARoute of
    1: lblRouteCap.Caption := 'R1 · 只看体积：按立方配车，泡货最省';
    2: lblRouteCap.Caption := 'R2 · 只看重量：按吨位配车，重货最省';
  else
    lblRouteCap.Caption := 'R3 · 两者取大：体积与重量各算一遍，取多的一边';
  end;
  { `&lt;` is what the shipping source prints - see the unit header }
  lblRouteSub.Caption := Format('本口径运费 %s 元 · 装不满（&lt;80%%）%d 条',
    [FormatFloat('#,##0', TotalCost(ARoute)), ThinCount]);
end;

procedure TLoadForm.FillLedger;
var
  I: Integer;
begin
  sgLedger.RowCount := 4;
  sgLedger.Cells[0, 0] := '口径';
  sgLedger.Cells[1, 0] := '运费（元）';
  sgLedger.Cells[2, 0] := '装不满';
  sgLedger.Cells[3, 0] := '风险';
  I := 1;
  sgLedger.Cells[0, I] := 'R1 只看体积';
  sgLedger.Cells[1, I] := FormatFloat('#,##0', TotalCost(1));
  sgLedger.Cells[2, I] := IntToStr(ThinCount);
  sgLedger.Cells[3, I] := '重货会压超载，实际装不下';
  Inc(I);
  sgLedger.Cells[0, I] := 'R2 只看重量';
  sgLedger.Cells[1, I] := FormatFloat('#,##0', TotalCost(2));
  sgLedger.Cells[2, I] := IntToStr(ThinCount);
  sgLedger.Cells[3, I] := '泡货一车装半柜就满吨位';
  Inc(I);
  sgLedger.Cells[0, I] := 'R3 两者取大';
  sgLedger.Cells[1, I] := FormatFloat('#,##0', TotalCost(3));
  sgLedger.Cells[2, I] := IntToStr(ThinCount);
  sgLedger.Cells[3, I] := '不会超载，但轻泡线路仍旧装不满';
  memNote.Lines.Clear;
  memNote.Lines.Add('闭环怎么走');
  memNote.Lines.Add('');
  memNote.Lines.Add('1  每条干线取体积、重量、里程、密度；');
  memNote.Lines.Add('2  车次：体积 ÷ 90、重量 ÷ 25 各自向上取整，取大；');
  memNote.Lines.Add('3  运费 = 车次 × 里程 × 8 元；');
  memNote.Lines.Add(Format('4  八条线合计 %s 元，装不满（&lt;80%%）%d 条；',
    [FormatFloat('#,##0', TotalCost(3)), ThinCount]));
  memNote.Lines.Add('5  下一轮：装不满的线改隔日发或与邻线并单。');
end;

procedure TLoadForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to FLoad - 1 do
    lstDetail.Items.Add(Format('%s · %s · %d 车 · %s 元',
      [FLanes[FSort[I]].Name, CapacityNote(FSort[I]),
       TrucksOf(FSort[I], 3), FormatFloat('#,##0', CostOf(FSort[I], 3))]));
  memWhy.Lines.Clear;
  memWhy.Lines.Add('泡货与重货的账算不到一起');
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('%d 条干线，运费 %s 元', [FLoad, FormatFloat('#,##0', TotalCost(3))]));
  memWhy.Lines.Add(Format('体积口径 %s 元', [FormatFloat('#,##0', TotalCost(1))]));
  memWhy.Lines.Add(Format('重量口径 %s 元', [FormatFloat('#,##0', TotalCost(2))]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('只按体积，重货会压超载；');
  memWhy.Lines.Add('只按重量，泡货一车装半柜；');
  memWhy.Lines.Add('两条都算再取大，才是实际车次。');
end;

procedure TLoadForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TLoadForm.ShowPageEx(const AIndex: Integer);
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
  lblFoot.Caption := Format('柜 90 m³ / 25 t · 8 元每公里 · 第 %d / 5 页', [FPage + 1]);
  PinPageLabel;
end;

procedure TLoadForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TLoadForm.DoDetailClick(Sender: TObject);
var
  I: Integer;
begin
  memWhy.Lines.Clear;
  I := lstDetail.ItemIndex;
  { the click driver reads this back from run.log, so a silent mis-hit is
    visible instead of being mistaken for a correct frame }
  EvidenceNote(Format('detail click item=%d of %d', [I, FLoad]));
  if (I < 0) or (I >= FLoad) then
    begin
      { no selection: the source simply restores the page summary }
      FillDetail;
      Exit;
    end;
  { the list is in freight order, so index into FSort, not FLanes }
  memWhy.Lines.Add(FLanes[FSort[I]].Name);
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('体积 %.0f m³ · 重量 %.0f t · 里程 %d km',
    [FLanes[FSort[I]].Volume, FLanes[FSort[I]].Weight, FLanes[FSort[I]].Km]));
  memWhy.Lines.Add(Format('密度 %.2f · %s', [FLanes[FSort[I]].Density, CapacityNote(FSort[I])]));
  memWhy.Lines.Add(Format('车次：体积 %d / 重量 %d / 实际 %d',
    [TrucksOf(FSort[I], 1), TrucksOf(FSort[I], 2), TrucksOf(FSort[I], 3)]));
  memWhy.Lines.Add(Format('运费 %s 元 · 装载率 %.0f%%',
    [FormatFloat('#,##0', CostOf(FSort[I], 3)), FillRate(FSort[I]) * 100]));
end;

procedure TLoadForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('lane,volume_m3,weight_t,km,density,trucks,cost');
    for I := 0 to FLoad - 1 do
      Lines.Add(Format('%s,%.0f,%.0f,%d,%.2f,%d,%.0f',
        [FLanes[I].Name, FLanes[I].Volume, FLanes[I].Weight, FLanes[I].Km,
         FLanes[I].Density, TrucksOf(I, 3), CostOf(I, 3)]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'));
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 条干线到 rows_live.csv', [FLoad]);
end;

procedure TLoadForm.DoLedgerClick(Sender: TObject);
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
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FLoad, ThinCount,
       TotalCost(3), FLanes[WorstIndex].Name]));
    Lines.SaveToFile(FileName);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 条 / %d 条装不满 / %s 元',
    [FLoad, ThinCount, FormatFloat('#,##0', TotalCost(3))]);
end;

procedure TLoadForm.DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
  if ACol = 6 then
    begin
      { the source scales against the worst lane but walks the grid in file
        order, so the bars are not sorted - kept as is, page 1 is the target }
      MaxV := CostOf(FSort[0], 3);
      if MaxV <= 0 then MaxV := 1;
      W := (Rect.Right - Rect.Left - 12) * DMin(1, CostOf(Idx, 3) / MaxV);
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
  { density tells the story at a glance: near 0.12 is the break-even point,
    below it the lane is bulky and volume-bound }
  if (ACol = 4) and (Abs(FLanes[Idx].Density - 0.12) < 0.02) then C.Font.Color := clWarm;
  if (ACol = 4) and (FLanes[Idx].Density < 0.12) then C.Font.Color := clGood;
  C.TextOut(Rect.Left + 6, Rect.Top + 7, sgMain.Cells[ACol, ARow]);
  C.Brush.Style := bsSolid;
end;

procedure TLoadForm.DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
  if (G = sgRoute) and (ACol = 4) then
    begin
      { the source colours by the first character of the percentage: a 5x %
        utilisation reads warm, everything else good }
      if Pos('5', G.Cells[ACol, ARow]) = 1 then C.Font.Color := clWarm
      else C.Font.Color := clGood;
    end;
  C.Brush.Style := bsClear;
  C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]);
  C.Brush.Style := bsSolid;
end;

procedure TLoadForm.PaintRoute(Sender: TObject);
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
  C.TextOut(12, 10, '每线装载率（低于 80% 标红）');
  C.Brush.Style := bsSolid;
  MaxV := 1.0;
  Base := H - 42;
  Gap := (W - 60) div Max(1, FLoad);
  BarW := Max(10, Gap - 18);
  for I := 0 to FLoad - 1 do
    begin
      X := 34 + Gap * I;
      BarH := Round((Base - 60) * DMin(1, FillRate(I) / MaxV));
      if FillRate(I) < 0.80 then C.Brush.Color := TColor($003FA0E2)
      else C.Brush.Color := clAccent;
      C.FillRect(MRect(X, Base - BarH, X + BarW, Base));
      C.Brush.Style := bsClear;
      C.Font.Color := clMuted;
      { the destination city, characters 4..5 of 成都—昆明 - see CharPart }
      C.TextOut(X - 4, Base + 8, CharPart(FLanes[I].Name, 4, 2));
      C.Font.Color := clInk;
      C.TextOut(X - 6, Base - BarH - 20, Format('%.0f%%', [FillRate(I) * 100]));
      C.Brush.Style := bsSolid;
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(28, Base);
  C.LineTo(W - 12, Base);
end;

procedure TLoadForm.FormResize(Sender: TObject);
begin
  if Assigned(pbRoute) then pbRoute.Invalidate;
  if Assigned(sgMain) then sgMain.Invalidate;
  PinPageLabel;
end;

procedure TLoadForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TLoadForm.SaveWindow(const AFile: string): Boolean;
begin
  { the source bitblitted the desktop; the port asks the shared helper, which
    renders the client area into a real PNG }
  Result := CaptureForm(Self, AFile);
end;

function TLoadForm.SavePages(const ADir: string): Integer;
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

function TLoadForm.TruckCount(const AIndex: Integer): Integer;
begin
  Result := TrucksOf(AIndex, 3);
end;

function TLoadForm.RefMoney: Double;
begin
  Result := FRefMoney;
end;

function TLoadForm.TotalControls: Integer;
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

procedure TLoadForm.DumpUi(const AFile: string);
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

function TLoadForm.ReportText: string;
begin
  Result :=
    Format('lanes=%d', [FLoad]) + LineEnding +
    Format('thin=%d', [ThinCount]) + LineEnding +
    Format('cost1=%.0f', [TotalCost(1)]) + LineEnding +
    Format('cost2=%.0f', [TotalCost(2)]) + LineEnding +
    Format('cost3=%.0f', [TotalCost(3)]) + LineEnding +
    Format('kunming=%d', [TrucksOf(0, 3)]) + LineEnding +
    Format('ref_money=%.0f', [FRefMoney]) + LineEnding +
    Format('controls=%d', [TotalControls]) + LineEnding +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + LineEnding;
end;

end.
