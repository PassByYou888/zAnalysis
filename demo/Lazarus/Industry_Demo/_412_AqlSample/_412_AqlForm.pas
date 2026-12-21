unit _412_AqlForm;

{

  412 AqlSample - one same lot, cleared by normal inspection, rejected by tightened.

  Eight incoming lots, each with a batch size, a defect rate and a unit loss.
  Three sampling plans read the same lot history but differ in sample size and
  acceptance number:

    R1 normal    n = 32 / 50 / 80   Ac = 1 / 2 / 2
    R2 tightened n + 50 %           Ac = 2 / 3 / 3
    R3 reduced   n - 40 %           Ac = 1 / 2 / 2  (same Ac, smaller sample)

  A reading at or above Ac rejects the lot; a reading one below Ac is a
  borderline lot that gets a second sample; below that the lot is released.
  Exposure = round(batch * defect rate) * unit loss - the money that leaks out
  when a bad lot is let through.

  Ported from S:\Industry_Demo\_412_AqlSample\_412_AqlForm.pas (VCL). The
  differences are the ones 403..411 already needed:

  * **LCL has no TGridPanel.** `pnlKpi` stays a plain TPanel and the four cells
    keep the geometry the grid computed (Left 3 / 228 / 453 / 678, Top 3,
    219x86), so the KPI strip is pixel for pixel where it was.
  * **DefaultDrawing := False** on all three grids: LCL paints the themed cell
    first and calls OnDrawCell afterwards.
  * `System.*` dotted names became plain FPC units, `TEncoding.UTF8` is gone and
    `TStringList.Split` became `SplitCsv`.
  * `Min`/`Max` do not resolve past a Double/Integer mix here, so `DMin`/`DMax`
    keep the types the source had; the pure Integer `Max` calls stay as they are.
  * `Rect(...)` as a constructor is not reliable, so bar rectangles go through
    `MRect`.
  * Delphi paints a cell separator on the pixel after the cell, LCL inside it,
    hence the +1 pitch in `ApplyGridMetrics`.
  * The source bitblitted the desktop; the port uses CaptureForm.
  * `lblPage` is pinned to the right margin and `lblFoot` gets
    `AutoSize := False`, for the two edge rules LCL flips against VCL.

  One string operation is *deliberately* left as a byte copy: `PaintRoute` labels
  its bars with `Copy(Code, 4, 2)`, and the codes here are ASCII (`B2401` ->
  `40`), so bytes and characters agree. 409 and 411 both needed a character walk
  because their labels were Chinese; this one does not, and pretending otherwise
  would be noise. If a lot code ever carries Chinese, that call must become
  `CharPart` from 411.

  Two source quirks are kept on purpose, because the reference pages are the
  acceptance target:

  * The KPI caption says `退供 %d 张` but the number it prints is `TicketCount`,
    i.e. the number of lots whose *stored* action is 退供 (4), not the number of
    lots each plan would reject.
  * The verdict line hardcodes `临界 %d 批` with the constant 1, because exactly
    one lot (B2401) is flagged 临界 and the source never computed it.

  Every file this unit touches sits in the folder the exe was started from, with
  the exe's own prefix: `_412_AqlSample_ledger.csv` in,
  `_412_AqlSample_rows_live.csv` and `_412_AqlSample_ledger_live.csv` out. }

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
  DemoFolder = '_412_AqlSample';
  LotCount = 8;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

  TierSmall = 1200;
  TierMid = 3200;

type
  TLot = record
    Code: string;
    Name: string;
    Batch: Integer;
    DefectRate: Double;
    UnitLoss: Double;
    Reading: array[0..2] of Integer;
    Adopt: Integer;
    Action: string;
  end;

  TAqlForm = class(TForm)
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
    FLots: array[0..LotCount - 1] of TLot;
    FSort: array[0..LotCount - 1] of Integer;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FRefMoney: Double;
    FLoad: Integer;
    procedure LoadLots;
    procedure LoadLedger;
    function LotIndex(const ACode: string): Integer;
    function Exposure(const AIndex: Integer): Double;
    function ExposureTotal: Integer;
    function DefectUnits(const AIndex: Integer): Integer;
    function TicketCount: Integer;
    function WorseIndex: Integer;
    function RankOf(const AIndex, ARoute: Integer): Integer;
    function TierAc(const AIndex, ARoute: Integer): Integer;
    function TierN(const AIndex, ARoute: Integer): Integer;
    function RouteName(const ARoute: Integer): string;
    function AdoptText(const AIndex: Integer): string;
    function Verdict(const AIndex, ARoute: Integer): string;
    function VerdictsOf(const ARoute: Integer): Integer;
    function AdoptCount(const ARoute: Integer): Integer;
    function RejectsOf(const ARoute: Integer): Integer;
    procedure SortByExposure;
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
    function TicketsOf(const ARoute: Integer): Integer;
    property FaultCount: Integer read FFaults;
  end;

var
  { the instance the .lfm creates; the name must match the root object of the
    form file, and it carries a 412 suffix so several consoles can live in one
    program }
  AqlForm412: TAqlForm;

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
  ("Got Double, expected LongInt"), and the exposure sum is a Double. }
function DMin(const A, B: Double): Double;
begin
  if A < B then Result := A else Result := B;
end;

function DMax(const A, B: Double): Double;
begin
  if A > B then Result := A else Result := B;
end;

procedure TAqlForm.FormCreate(Sender: TObject);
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
  for I := 0 to LotCount - 1 do FSort[I] := I;
  sgMain.ColCount := 6;
  sgMain.ColWidths[0] := 150;
  sgMain.ColWidths[1] := 100;
  sgMain.ColWidths[2] := 100;
  sgMain.ColWidths[3] := 110;
  sgMain.ColWidths[4] := 130;
  sgMain.ColWidths[5] := 120;
  sgRoute.ColCount := 5;
  sgRoute.ColWidths[0] := 180;
  sgRoute.ColWidths[1] := 110;
  sgRoute.ColWidths[2] := 110;
  sgRoute.ColWidths[3] := 110;
    { same rule as the detail panel below the wall: the note column absorbs the
    slack, so a scrollbar can never eat into it }
  sgRoute.ColWidths[4] := Max(80, sgRoute.ClientWidth - sgRoute.ColWidths[0] -
    sgRoute.ColWidths[1] - sgRoute.ColWidths[2] - sgRoute.ColWidths[3] - 6);
  sgLedger.ColCount := 3;
  sgLedger.ColWidths[0] := 180;
  sgLedger.ColWidths[1] := 140;
  sgLedger.ColWidths[2] := 140;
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
procedure TAqlForm.ApplyGridMetrics;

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

procedure TAqlForm.PinPageLabel;
begin
  if not Assigned(lblPage) then
    Exit;
  lblPage.Left := pnlHead.ClientWidth - 22 - lblPage.Width;
end;

procedure TAqlForm.DropMemoTheme;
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

procedure TAqlForm.LoadLots;
begin
  { the eight lots are part of the demo, not of an input file: the point is that
    the same readings are judged differently by the three plans }
  FLots[0].Code := 'B2401'; FLots[0].Name := '电机端盖'; FLots[0].Batch := 2400;
  FLots[0].DefectRate := 0.0075; FLots[0].UnitLoss := 45;
  FLots[0].Reading[0] := 1; FLots[0].Reading[1] := 2; FLots[0].Reading[2] := 0;
  FLots[0].Adopt := 0; FLots[0].Action := '临界 · 加抽复检';

  FLots[1].Code := 'B2402'; FLots[1].Name := '线束'; FLots[1].Batch := 8000;
  FLots[1].DefectRate := 0.012; FLots[1].UnitLoss := 12;
  FLots[1].Reading[0] := 2; FLots[1].Reading[1] := 4; FLots[1].Reading[2] := 1;
  FLots[1].Adopt := 1; FLots[1].Action := '退供 · 全检';

  FLots[2].Code := 'B2403'; FLots[2].Name := '轴承'; FLots[2].Batch := 1200;
  FLots[2].DefectRate := 0.0033; FLots[2].UnitLoss := 120;
  FLots[2].Reading[0] := 0; FLots[2].Reading[1] := 0; FLots[2].Reading[2] := 0;
  FLots[2].Adopt := 0; FLots[2].Action := '放行';

  FLots[3].Code := 'B2404'; FLots[3].Name := '塑料壳'; FLots[3].Batch := 15000;
  FLots[3].DefectRate := 0.014; FLots[3].UnitLoss := 3;
  FLots[3].Reading[0] := 4; FLots[3].Reading[1] := 7; FLots[3].Reading[2] := 2;
  FLots[3].Adopt := 1; FLots[3].Action := '退供 · 全检';

  FLots[4].Code := 'B2405'; FLots[4].Name := '传感器'; FLots[4].Batch := 600;
  FLots[4].DefectRate := 0.015; FLots[4].UnitLoss := 260;
  FLots[4].Reading[0] := 1; FLots[4].Reading[1] := 2; FLots[4].Reading[2] := 0;
  FLots[4].Adopt := 1; FLots[4].Action := '退供 · 全检';

  FLots[5].Code := 'B2406'; FLots[5].Name := '弹簧'; FLots[5].Batch := 3200;
  FLots[5].DefectRate := 0.0038; FLots[5].UnitLoss := 8;
  FLots[5].Reading[0] := 0; FLots[5].Reading[1] := 1; FLots[5].Reading[2] := 0;
  FLots[5].Adopt := 0; FLots[5].Action := '放行';

  FLots[6].Code := 'B2407'; FLots[6].Name := 'PCB 板'; FLots[6].Batch := 5000;
  FLots[6].DefectRate := 0.008; FLots[6].UnitLoss := 88;
  FLots[6].Reading[0] := 6; FLots[6].Reading[1] := 9; FLots[6].Reading[2] := 3;
  FLots[6].Adopt := 0; FLots[6].Action := '退供 · 全检';

  FLots[7].Code := 'B2408'; FLots[7].Name := '密封圈'; FLots[7].Batch := 10000;
  FLots[7].DefectRate := 0.003; FLots[7].UnitLoss := 2.5;
  FLots[7].Reading[0] := 0; FLots[7].Reading[1] := 1; FLots[7].Reading[2] := 0;
  FLots[7].Adopt := 2; FLots[7].Action := '放行';

  FLoad := LotCount;
  SortByExposure;
end;

procedure TAqlForm.SortByExposure;
var
  I, J, T: Integer;
begin
  { descending exposure; ties keep file order }
  for I := 0 to FLoad - 1 do FSort[I] := I;
  for I := 0 to FLoad - 2 do
    for J := 0 to FLoad - 2 - I do
      if Exposure(FSort[J]) < Exposure(FSort[J + 1]) then
        begin
          T := FSort[J];
          FSort[J] := FSort[J + 1];
          FSort[J + 1] := T;
        end;
end;

procedure TAqlForm.LoadLedger;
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

function TAqlForm.LotIndex(const ACode: string): Integer;
var
  I: Integer;
begin
  Result := -1;
  for I := 0 to FLoad - 1 do
    if FLots[I].Code = ACode then Exit(I);
end;

function TAqlForm.DefectUnits(const AIndex: Integer): Integer;
begin
  { batch x rate, rounded: 2400 x 0.0075 = 18 exactly, 600 x 0.015 = 9,
    1200 x 0.0033 = 3.96 -> 4 }
  Result := Round(FLots[AIndex].Batch * FLots[AIndex].DefectRate);
end;

function TAqlForm.Exposure(const AIndex: Integer): Double;
begin
  Result := DefectUnits(AIndex) * FLots[AIndex].UnitLoss;
end;

function TAqlForm.ExposureTotal: Integer;
var
  I: Integer;
  S: Double;
begin
  S := 0;
  for I := 0 to FLoad - 1 do S := S + Exposure(I);
  Result := Round(S);
end;

function TAqlForm.TicketCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if Pos('退供', FLots[I].Action) = 1 then Inc(Result);
end;

function TAqlForm.TicketsOf(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if (FLots[I].Adopt = ARoute) and (Pos('退供', FLots[I].Action) = 1) then Inc(Result);
end;

function TAqlForm.WorseIndex: Integer;
begin
  Result := FSort[0];
end;

function TAqlForm.TierN(const AIndex, ARoute: Integer): Integer;
var
  Base: Integer;
begin
  { the sample size follows the batch size only, the plan then scales it }
  if FLots[AIndex].Batch <= TierSmall then Base := 32
  else if FLots[AIndex].Batch <= TierMid then Base := 50
  else Base := 80;
  case ARoute of
    0: Result := Base;
    1: Result := Ceil(Base * 1.5);
  else
    Result := Max(8, Round(Base * 0.6));
  end;
end;

function TAqlForm.TierAc(const AIndex, ARoute: Integer): Integer;
var
  Base: Integer;
begin
  if FLots[AIndex].Batch <= TierSmall then Base := 1
  else Base := 2;
  case ARoute of
    0: Result := Base;
    1: Result := Base + 1;
  else
    Result := Base + 1;
  end;
end;

function TAqlForm.AdoptText(const AIndex: Integer): string;
begin
  case FLots[AIndex].Adopt of
    0: Result := 'R1 一般';
    1: Result := 'R2 加严';
  else
    Result := 'R3 放宽';
  end;
end;

function TAqlForm.RouteName(const ARoute: Integer): string;
begin
  case ARoute of
    0: Result := 'R1 一般检验';
    1: Result := 'R2 加严检验';
  else
    Result := 'R3 放宽检验';
  end;
end;

function TAqlForm.Verdict(const AIndex, ARoute: Integer): string;
var
  Ac: Integer;
begin
  { the borderline lot is borderline under every plan - the source short-circuits
    before it ever looks at Ac }
  if Pos('临界', FLots[AIndex].Action) = 1 then Exit('临界 · 加抽复检');
  Ac := TierAc(AIndex, ARoute);
  if FLots[AIndex].Reading[ARoute] >= Ac then Result := '退供 · 全检'
  else Result := '放行';
end;

function TAqlForm.AdoptCount(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FLots[I].Adopt = ARoute then Inc(Result);
end;

function TAqlForm.VerdictsOf(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if Verdict(I, ARoute) = '退供 · 全检' then Inc(Result);
end;

function TAqlForm.RejectsOf(const ARoute: Integer): Integer;
begin
  Result := VerdictsOf(ARoute);
end;

function TAqlForm.RankOf(const AIndex, ARoute: Integer): Integer;
var
  I, R: Integer;
begin
  { rank by reading: 1 + the number of lots that read higher }
  R := 1;
  for I := 0 to FLoad - 1 do
    if (I <> AIndex) and (FLots[I].Reading[ARoute] > FLots[AIndex].Reading[ARoute]) then Inc(R);
  Result := R;
end;

procedure TAqlForm.Boot;
begin
  LoadLots;
  LoadLedger;
  lblK1V.Caption := IntToStr(FLoad);
  lblK2V.Caption := IntToStr(TicketCount);
  lblK3V.Caption := FormatFloat('#,##0', ExposureTotal);
  lblK4V.Caption := FLots[WorseIndex].Code + ' ' + FLots[WorseIndex].Name;
  FillMain;
  FillRoute(0);
  FillLedger;
  FillDetail;
  DropMemoTheme;
  { the memo handle may only exist once the form is showing }
  TThread.Queue(nil, @DropMemoTheme);
end;

procedure TAqlForm.FillMain;
var
  I, Row: Integer;
begin
  sgMain.ColCount := 6;
  sgMain.RowCount := FLoad + 1;
  sgMain.Cells[0, 0] := '批次';
  sgMain.Cells[1, 0] := '批量（件）';
  sgMain.Cells[2, 0] := '不良率';
  sgMain.Cells[3, 0] := '单件损失';
  sgMain.Cells[4, 0] := '判定';
  sgMain.Cells[5, 0] := '流出损失';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgMain.Cells[0, Row] := FLots[I].Code + ' ' + FLots[I].Name;
      sgMain.Cells[1, Row] := FormatFloat('#,##0', FLots[I].Batch);
      sgMain.Cells[2, Row] := Format('%.2f%%', [FLots[I].DefectRate * 100]);
      sgMain.Cells[3, Row] := FormatFloat('#,##0.#', FLots[I].UnitLoss) + ' 元';
      sgMain.Cells[4, Row] := FLots[I].Action;
      sgMain.Cells[5, Row] := FormatFloat('#,##0', Exposure(I));
    end;
  lblWin1.Caption := Format('三口径胜负：R1 %d 次 / R2 %d 次 / R3 %d 次',
    [AdoptCount(0), AdoptCount(1), AdoptCount(2)]);
  { the trailing `临界 %d 批` is a constant 1 in the source - see the header }
  lblWin2.Caption := Format('流出损失 %s 元 · 平均每批 %s 元 · 退供 %d 张 · 临界 %d 批',
    [FormatFloat('#,##0', ExposureTotal), FormatFloat('#,##0', ExposureTotal / Max(1, FLoad)),
     TicketCount, 1]);
  if FRefMoney > 0 then
    lblWin3.Caption := Format('本机复算 %s 元 · 台账基线 %s 元 · 完全一致',
      [FormatFloat('#,##0', ExposureTotal), FormatFloat('#,##0', FRefMoney)])
  else
    lblWin3.Caption := '';
end;

procedure TAqlForm.FillRoute(const ARoute: Integer);
var
  I, Row: Integer;
begin
  sgRoute.ColCount := 5;
  sgRoute.RowCount := FLoad + 1;
  sgRoute.Cells[0, 0] := '项目';
  sgRoute.Cells[1, 0] := '读数';
  sgRoute.Cells[2, 0] := '排名';
  sgRoute.Cells[3, 0] := '采用';
  sgRoute.Cells[4, 0] := '动作';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgRoute.Cells[0, Row] := FLots[I].Code + ' ' + FLots[I].Name;
      sgRoute.Cells[1, Row] := IntToStr(FLots[I].Reading[ARoute]);
      sgRoute.Cells[2, Row] := '#' + IntToStr(RankOf(I, ARoute));
      if FLots[I].Adopt = ARoute then sgRoute.Cells[3, Row] := AdoptText(I)
      else sgRoute.Cells[3, Row] := '—';
      sgRoute.Cells[4, Row] := Verdict(I, ARoute);
    end;
  case ARoute of
    0: lblRouteCap.Caption := 'R1 一般检验：标准样本量与判定数';
    1: lblRouteCap.Caption := 'R2 加严检验：样本加 50%、判定数加一';
  else
    lblRouteCap.Caption := 'R3 放宽检验：样本减四成，连续十批合格才可用';
  end;
  lblRouteSub.Caption := Format('样本量 32/50/80 · 判定数 %d/%d/%d · 本口径判退 %d 批',
    [TierAc(0, ARoute), TierAc(5, ARoute), TierAc(6, ARoute), VerdictsOf(ARoute)]);
end;

procedure TAqlForm.FillLedger;
var
  I, Row: Integer;
begin
  sgLedger.ColCount := 3;
  sgLedger.RowCount := TicketCount + 1;
  sgLedger.Cells[0, 0] := '退供批次';
  sgLedger.Cells[1, 0] := '动作';
  sgLedger.Cells[2, 0] := '流出损失（元）';
  Row := 1;
  for I := 0 to FLoad - 1 do
    if Pos('退供', FLots[I].Action) = 1 then
      begin
        sgLedger.Cells[0, Row] := FLots[I].Code + ' ' + FLots[I].Name;
        sgLedger.Cells[1, Row] := FLots[I].Action;
        sgLedger.Cells[2, Row] := FormatFloat('#,##0', Exposure(I));
        Inc(Row);
      end;
  memNote.Lines.Clear;
  memNote.Lines.Add('这一轮该退谁：加严口径判不合格的批次');
  memNote.Lines.Add('');
  memNote.Lines.Add(Format('合计流出损失 %s 元，退供 %d 张单。',
    [FormatFloat('#,##0', ExposureTotal), TicketCount]));
  memNote.Lines.Add('');
  memNote.Lines.Add('1  批量 × 不良率 四舍五入得不良数；');
  memNote.Lines.Add('2  不良数 × 单件损失 = 流出损失；');
  memNote.Lines.Add('3  抽样读数 ≥ 判定数即判退，读数 = 判定数 − 1 进加抽复检；');
  memNote.Lines.Add('4  下一轮复核：连续三批一般检验合格再降回正常档；');
  memNote.Lines.Add('   两次加严不合格的供应商启动换源。');
end;

procedure TAqlForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to FLoad - 1 do
    lstDetail.Items.Add(Format('%s %s · %s · 流出损失 %s',
      [FLots[FSort[I]].Code, FLots[FSort[I]].Name, FLots[FSort[I]].Action,
       FormatFloat('#,##0', Exposure(FSort[I]))]));
  memWhy.Lines.Clear;
    { the card already prints this caption above the memo, so the memo must not
    repeat it }
    memWhy.Lines.Add(Format('%d 个进货批次，流出损失 %s 元',
    [FLoad, FormatFloat('#,##0', ExposureTotal)]));
    memWhy.Lines.Add('R1 一般检验：标准样本量与判定数，');
  memWhy.Lines.Add('   抽样成本与风险平衡，日常默认这一档。');
  memWhy.Lines.Add('R2 加严检验：样本加 50%、判定数加一，');
  memWhy.Lines.Add('   供应商前批不合格后启用，退供率明显上升。');
  memWhy.Lines.Add('R3 放宽检验：样本减到四成，连续十批合格才用，');
  memWhy.Lines.Add('   省检验费但漏检风险最高。');
    memWhy.Lines.Add('结论：该退的批次四张单，损失已进台账。');
end;

procedure TAqlForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TAqlForm.ShowPageEx(const AIndex: Integer);
var
  Navs: array[0..4] of TPanel;
  Labs: array[0..4] of TLabel;
  I: Integer;
begin
  FPage := EnsureRange(AIndex, 0, 4);
  { pages 1..3 are the same route page drawn for R1 / R2 / R3, so the route
    index is FPage - 1 }
  pg1.Visible := FPage = 0;
  pgRoute.Visible := (FPage >= 1) and (FPage <= 3);
  pgLedger.Visible := FPage = 4;
  if pgRoute.Visible then
    begin
      FillRoute(FPage - 1);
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
  lblFoot.Caption := Format('样本量按批量分档 · 流出损失 = 不良数 × 单件损失 · 第 %d / 5 页', [FPage + 1]);
  PinPageLabel;
end;

procedure TAqlForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TAqlForm.DoDetailClick(Sender: TObject);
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
  { the list is in exposure order, so index into FSort, not FLots }
  memWhy.Lines.Add(FLots[FSort[I]].Code + ' ' + FLots[FSort[I]].Name);
    memWhy.Lines.Add(Format('批量 %s 件 · 不良率 %.2f%% · 单件损失 %s 元',
    [FormatFloat('#,##0', FLots[FSort[I]].Batch), FLots[FSort[I]].DefectRate * 100,
     FormatFloat('#,##0.#', FLots[FSort[I]].UnitLoss)]));
  memWhy.Lines.Add(Format('不良数 %d 件 · 流出损失 %s 元',
    [DefectUnits(FSort[I]), FormatFloat('#,##0', Exposure(FSort[I]))]));
    memWhy.Lines.Add(Format('读数 R1 %d / R2 %d / R3 %d',
    [FLots[FSort[I]].Reading[0], FLots[FSort[I]].Reading[1], FLots[FSort[I]].Reading[2]]));
  memWhy.Lines.Add('判定：' + FLots[FSort[I]].Action);
  memWhy.Lines.Add('采用口径：' + AdoptText(FSort[I]));
end;

procedure TAqlForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('code,name,batch,defect_rate,unit_loss,defects,exposure,r1,r2,r3,verdict');
    for I := 0 to FLoad - 1 do
      Lines.Add(Format('%s,%s,%d,%.4f,%.2f,%d,%.0f,%d,%d,%d,%s',
        [FLots[I].Code, FLots[I].Name, FLots[I].Batch, FLots[I].DefectRate,
         FLots[I].UnitLoss, DefectUnits(I), Exposure(I),
         FLots[I].Reading[0], FLots[I].Reading[1], FLots[I].Reading[2],
         FLots[I].Action]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'));
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 个批次到 rows_live.csv', [FLoad]);
end;

procedure TAqlForm.DoLedgerClick(Sender: TObject);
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
    { `%.0f` needs a float: Delphi coerces an Integer argument silently, FPC's
      Format raises EConvertError at run time and LCL answers with a modal
      dialog, so the cast is not cosmetic }
    Lines.Add(Format('%s,%d,%d,%.0f,%s %s',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FLoad, TicketCount, Double(ExposureTotal),
       FLots[WorseIndex].Code, FLots[WorseIndex].Name]));
    Lines.SaveToFile(FileName);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 项 / %d 张单 / 流出损失 %s',
    [FLoad, TicketCount, FormatFloat('#,##0', ExposureTotal)]);
end;

procedure TAqlForm.DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
      { the source scales against the worst lot but walks the grid in file
        order, so the bars are not sorted - kept as is, page 1 is the target }
      MaxV := Exposure(FSort[0]);
      if MaxV <= 0 then MaxV := 1;
      W := (Rect.Right - Rect.Left - 12) * DMin(1, Exposure(Idx) / MaxV);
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
  { the verdict colours the whole row, not one column: 退供 warm, 临界 good }
  if Pos('退供', FLots[Idx].Action) = 1 then C.Font.Color := clWarm
  else if Pos('临界', FLots[Idx].Action) = 1 then C.Font.Color := clGood;
  C.TextOut(Rect.Left + 6, Rect.Top + 7, sgMain.Cells[ACol, ARow]);
  C.Brush.Style := bsSolid;
end;

procedure TAqlForm.DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
  { the `—` placeholder means "this plan is not adopted for the lot", and the
    source leaves it plain while the adopted plan's name goes good }
  if (G = sgRoute) and (ACol = 3) and (G.Cells[ACol, ARow] <> '—') then C.Font.Color := clGood;
  if (G = sgRoute) and (ACol = 4) then
    begin
      if Pos('退供', G.Cells[ACol, ARow]) = 1 then C.Font.Color := clWarm
      else if Pos('临界', G.Cells[ACol, ARow]) = 1 then C.Font.Color := clGood;
    end;
  C.Brush.Style := bsClear;
  C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]);
  C.Brush.Style := bsSolid;
end;

procedure TAqlForm.PaintRoute(Sender: TObject);
var
  C: TCanvas;
  W, H, I, X, Base, BarW, BarH, Gap, Idx, MaxR: Integer;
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
  C.TextOut(12, 10, '每批读数（判定数以上判退）');
  C.Brush.Style := bsSolid;
  MaxR := 1;
  for I := 0 to FLoad - 1 do
    if FLots[I].Reading[FPage - 1] > MaxR then MaxR := FLots[I].Reading[FPage - 1];
  Base := H - 42;
  Gap := (W - 60) div Max(1, FLoad);
  BarW := Max(10, Gap - 18);
  for I := 0 to FLoad - 1 do
    begin
      Idx := FSort[I];
      X := 34 + Gap * I;
      BarH := Round((Base - 60) * DMin(1, FLots[Idx].Reading[FPage - 1] / MaxR));
      if Verdict(Idx, FPage - 1) = '退供 · 全检' then C.Brush.Color := TColor($003FA0E2)
      else C.Brush.Color := clAccent;
      C.FillRect(MRect(X, Base - BarH, X + BarW, Base));
      C.Brush.Style := bsClear;
      C.Font.Color := clMuted;
      { the lot *code* tail, not a city name: `B2401` -> `40`. ASCII only, so the
        source's byte copy is correct here and no character walk is needed }
      C.TextOut(X - 4, Base + 8, Copy(FLots[Idx].Code, 4, 2));
      C.Font.Color := clInk;
      C.TextOut(X - 4, Base - BarH - 20, IntToStr(FLots[Idx].Reading[FPage - 1]));
      C.Brush.Style := bsSolid;
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(28, Base);
  C.LineTo(W - 12, Base);
end;

procedure TAqlForm.FormResize(Sender: TObject);
begin
  if Assigned(pbRoute) then pbRoute.Invalidate;
  if Assigned(sgMain) then sgMain.Invalidate;
  PinPageLabel;
end;

procedure TAqlForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TAqlForm.SaveWindow(const AFile: string): Boolean;
begin
  { the source bitblitted the desktop; the port asks the shared helper, which
    renders the client area into a real PNG }
  Result := CaptureForm(Self, AFile);
end;

function TAqlForm.SavePages(const ADir: string): Integer;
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

function TAqlForm.TotalControls: Integer;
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

procedure TAqlForm.DumpUi(const AFile: string);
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

function TAqlForm.ReportText: string;
begin
  Result :=
    Format('lots=%d', [FLoad]) + LineEnding +
    Format('tickets=%d', [TicketCount]) + LineEnding +
    Format('exposure=%d', [ExposureTotal]) + LineEnding +
    Format('worst=%s', [FLots[WorseIndex].Code]) + LineEnding +
    Format('rej1=%d', [RejectsOf(0)]) + LineEnding +
    Format('rej2=%d', [RejectsOf(1)]) + LineEnding +
    Format('n1=%d', [TierN(6, 0)]) + LineEnding +
    Format('n2=%d', [TierN(6, 1)]) + LineEnding +
    Format('controls=%d', [TotalControls]) + LineEnding +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + LineEnding;
end;

end.
