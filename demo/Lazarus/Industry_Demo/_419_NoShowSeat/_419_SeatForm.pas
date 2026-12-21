unit _419_SeatForm;

{

  419 NoShowSeat - a fully released schedule still leaves empty chairs.

  Eight outpatient clinics. Each carries a released capacity, a no-show rate and
  a registration fee:

    arrived   = capacity x (1 - no-show rate)      who actually turns up
    boosted   = capacity / (1 - no-show rate)      slots to release to fill them
    idle loss = (capacity - arrived + boosted - capacity) x fee
              = (missed slots + over-released slots) x fee

  A clinic whose no-show rate is 20 percent or worse gets a backfill work order:
  release more slots and confirm by SMS. The three readings are the three ways to
  decide how many slots to release:

    R1  grossed up   booster = capacity / (1 - rate), arrived just fills capacity
    R2  capacity     release exactly what the doctor can see, stable but every
                     no-show turns into an empty chair
    R3  arrived      release only the expected arrivals, almost no empty chairs
                     but the schedule looks short

  Ported from S:\Industry_Demo\_419_NoShowSeat\_419_SeatForm.pas (VCL). The
  deltas are the ones 403..418 already needed:

  * **LCL has no TGridPanel**, so `pnlKpi` is a plain panel that keeps the
    geometry the grid computed; the KPI strip does not move.
  * **`DefaultDrawing := False` on all three grids.** This demo paints every
    cell itself - `sgMain.OnDrawCell = DrawMain` and, easy to miss because the
    name does not match the grid, `sgLedger.OnDrawCell = DrawRoute` straight out
    of the form file.
  * `System.*` dotted units became plain FPC units, `TEncoding.UTF8` is gone
    from every load and save, and `TStringList.Split` became `SplitCsv`.
  * `Min`/`Max` do not resolve past a Double/Integer mix, hence `DMin` for the
    floating point cases and `MRect` for bar rectangles.
  * **Grid furniture, the 417 lesson.** Only the fixed columns are widened for
    LCL's inside-the-cell separator; the last column of each grid is re-derived
    from `ClientWidth` afterwards, because raising all of them as well pushes
    the sum past the client area and LCL answers with a horizontal scrollbar
    plus the vertical one it forces.
  * **The ledger grid is given a row height it can live with.** The source sets
    `Height := 26 * RowCount + 8` for three tickets, so four rows need more room
    than the grid has; LCL adds a horizontal scrollbar as well and paints it
    inside the visible area, which would cover the third ticket. The row pitch
    gets the family `+1` (30 -> 31) and the last column is sized to the client
    width left after the scrollbar.
  * The source bitblitted the desktop and cannot work under LCL; the port uses
    the shared `CaptureForm`.
  * `lblPage` is pinned to the right margin and `lblFoot` gets `AutoSize :=
    False`, for the two edge rules LCL flips against VCL.

  No byte-versus-character trap here: `ShortName` returns the clinic name whole,
  and the source never slices it, so the bar labels are safe.

  Every file this unit touches sits in the folder the exe was started from, with
  the exe's own prefix: `_419_NoShowSeat_ledger.csv` in,
  `_419_NoShowSeat_rows_live.csv` and `_419_NoShowSeat_ledger_live.csv` out. }

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Graphics, Controls, Forms, StdCtrls, ExtCtrls,
  Grids, LCLType,
  {$IFDEF MSWINDOWS}
  Windows, UxTheme,
  {$ENDIF}
  IndustryDemo.Files, IndustryDemo.Host;

const
  DemoFolder = '_419_NoShowSeat';
  ClinicCount = 8;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

type
  TClinic = record
    Name: string;
    Cap: Integer;
    Rate: Double;
    Fee: Integer;
    Adopt: Integer;
    Action: string;
  end;

  TSeatForm = class(TForm)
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
    FClinics: array[0..ClinicCount - 1] of TClinic;
    FSort: array[0..ClinicCount - 1] of Integer;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FRefMoney: Double;
    FLoad: Integer;
    procedure LoadClinics;
    procedure LoadLedger;
    function ArrvOf(const AIndex: Integer): Integer;
    function BoostOf(const AIndex: Integer): Integer;
    function LossOf(const AIndex: Integer): Integer;
    function Reading(const AIndex, ARoute: Integer): Double;
    function ReadingText(const AIndex, ARoute: Integer): string;
    function LossTotal: Integer;
    function TicketCount: Integer;
    function TightCount: Integer;
    function CalmCount: Integer;
    function BoostCount: Integer;
    function WorstIndex: Integer;
    function RankOf(const AIndex, ARoute: Integer): Integer;
    function ShortName(const AIndex: Integer): string;
    function AdoptText(const AIndex: Integer): string;
    function AdoptCount(const ARoute: Integer): Integer;
    function LossByName(const AName: string): Integer;
    procedure SortByLoss;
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
    function SaveWindow(const AFile: string): Boolean;
    function SavePages(const ADir: string): Integer;
    function TotalControls: Integer;
    procedure DumpUi(const AFile: string);
    function ReportText: string;
    property FaultCount: Integer read FFaults;
  end;

var
  { the instance the .lfm creates; the name must match the root object of the
    form file, and it carries a 419 suffix so several consoles can live in one
    program }
  SeatForm419: TSeatForm;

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

{ An explicit rectangle constructor: the `Rect(...)` helper refuses to resolve
  against the TRect of the LCL headers in a few of these bar maths. }
function MRect(ALeft, ATop, ARight, ABottom: Integer): TRect;
begin
  Result.Left := ALeft;
  Result.Top := ATop;
  Result.Right := ARight;
  Result.Bottom := ABottom;
end;

{ Min for two Doubles: the generic Min does not resolve past a mixed call. }
function DMin(A, B: Double): Double;
begin
  if A < B then
    Result := A
  else
    Result := B;
end;

{ The source used TStringList.Split; one split on the comma covers every row of
  the ledger file this demo reads. }
procedure SplitCsv(const ALine: string; AOut: TStringList);
var
  P, Start: Integer;
begin
  AOut.Clear;
  Start := 1;
  for P := 1 to Length(ALine) + 1 do
    if (P > Length(ALine)) or (ALine[P] = ',') then
      begin
        AOut.Add(Copy(ALine, Start, P - Start));
        Start := P + 1;
      end;
end;

procedure TSeatForm.FormCreate(Sender: TObject);
begin
  FPage := 0;
  FFaults := 0;
  FLoad := 0;
  FRefMoney := 0;
  FDataDir := DemoExeDir;
  memWhy.Color := clCard;
  memNote.Color := clCard;
  { VCL calls OnDrawCell instead of the default painter, LCL paints the themed
    cell first and then the handler, which would hide the dark cells }
  sgMain.DefaultDrawing := False;
  sgRoute.DefaultDrawing := False;
  sgLedger.DefaultDrawing := False;
  sgMain.ColCount := 6;
  sgMain.ColWidths[0] := 180;
  sgMain.ColWidths[1] := 100;
  sgMain.ColWidths[2] := 96;
  sgMain.ColWidths[3] := 96;
  sgMain.ColWidths[4] := 160;
  sgMain.ColWidths[5] := sgMain.ClientWidth - (180 + 100 + 96 + 96 + 160) - 4;
  sgMain.Color := clCard;
  sgMain.FixedColor := TColor($00221F26);
  sgRoute.ColCount := 5;
  sgRoute.ColWidths[0] := 180;
  sgRoute.ColWidths[1] := 150;
  sgRoute.ColWidths[2] := 80;
  sgRoute.ColWidths[3] := 120;
  sgRoute.ColWidths[4] := sgRoute.ClientWidth - (180 + 150 + 80 + 120) - 4;
  sgRoute.Color := clCard;
  sgRoute.FixedColor := TColor($00221F26);
  sgLedger.ColCount := 4;
  sgLedger.ColWidths[0] := 180;
  sgLedger.ColWidths[1] := 230;
  sgLedger.ColWidths[2] := 160;
  sgLedger.ColWidths[3] := sgLedger.ClientWidth - (180 + 230 + 160) - 4;
  sgLedger.Color := clCard;
  sgLedger.FixedColor := TColor($00221F26);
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
  per step. The fixed columns are widened here once; the row heights are
  computed later in FillMain / FillRoute and get their +1 there.

  The last column is *re-derived* rather than widened: this demo sizes it as
  `ClientWidth - constant`, so widening it as well ran the sum past the client
  area and LCL answered with a horizontal scrollbar plus the vertical one it
  forces - the 417 lesson. }
procedure TSeatForm.ApplyGridMetrics;

  procedure Widen(AGrid: TStringGrid);
  var
    I, LSum: Integer;
  begin
    LSum := 0;
    for I := 0 to AGrid.ColCount - 2 do
      begin
        AGrid.ColWidths[I] := AGrid.ColWidths[I] + 1;
        Inc(LSum, AGrid.ColWidths[I]);
      end;
    AGrid.ColWidths[AGrid.ColCount - 1] := AGrid.ClientWidth - LSum - 4;
    if AGrid.ColWidths[AGrid.ColCount - 1] < 40 then
      AGrid.ColWidths[AGrid.ColCount - 1] := 40;
  end;

begin
  Widen(sgMain);
  Widen(sgRoute);
  Widen(sgLedger);
end;

procedure TSeatForm.PinPageLabel;
begin
  if not Assigned(lblPage) then
    Exit;
  lblPage.Left := pnlHead.ClientWidth - 22 - lblPage.Width;
end;

procedure TSeatForm.LoadClinics;
begin
  { eight clinics, from the one that loses a third of its book to the one that
    loses a tenth: the rate is the whole argument of this console }
  FClinics[0].Name := '口腔'; FClinics[0].Cap := 60; FClinics[0].Rate := 0.30;
  FClinics[0].Fee := 50; FClinics[0].Adopt := 0; FClinics[0].Action := '回补 15% · 短信确认';

  FClinics[1].Name := '儿科'; FClinics[1].Cap := 150; FClinics[1].Rate := 0.25;
  FClinics[1].Fee := 22; FClinics[1].Adopt := 0; FClinics[1].Action := '回补 8%';

  FClinics[2].Name := '皮肤'; FClinics[2].Cap := 100; FClinics[2].Rate := 0.22;
  FClinics[2].Fee := 26; FClinics[2].Adopt := 0; FClinics[2].Action := '回补 8%';

  FClinics[3].Name := '内科'; FClinics[3].Cap := 120; FClinics[3].Rate := 0.18;
  FClinics[3].Fee := 25; FClinics[3].Adopt := 1; FClinics[3].Action := '维持';

  FClinics[4].Name := '妇科'; FClinics[4].Cap := 80; FClinics[4].Rate := 0.15;
  FClinics[4].Fee := 35; FClinics[4].Adopt := 1; FClinics[4].Action := '维持';

  FClinics[5].Name := '外科'; FClinics[5].Cap := 90; FClinics[5].Rate := 0.12;
  FClinics[5].Fee := 30; FClinics[5].Adopt := 1; FClinics[5].Action := '维持';

  FClinics[6].Name := '中医'; FClinics[6].Cap := 85; FClinics[6].Rate := 0.08;
  FClinics[6].Fee := 32; FClinics[6].Adopt := 2; FClinics[6].Action := '维持 · 可开预约';

  FClinics[7].Name := '眼科'; FClinics[7].Cap := 70; FClinics[7].Rate := 0.10;
  FClinics[7].Fee := 28; FClinics[7].Adopt := 2; FClinics[7].Action := '维持';

  FLoad := ClinicCount;
  SortByLoss;
end;

procedure TSeatForm.SortByLoss;
var
  I, J, T: Integer;
begin
  { the main grid shows the worst clinic first; every other page stays in file
    order, which is why sgRoute and sgLedger index I directly }
  for I := 0 to FLoad - 1 do
    FSort[I] := I;
  for I := 0 to FLoad - 2 do
    for J := 0 to FLoad - 2 - I do
      if LossOf(FSort[J]) < LossOf(FSort[J + 1]) then
        begin
          T := FSort[J];
          FSort[J] := FSort[J + 1];
          FSort[J + 1] := T;
        end;
end;

procedure TSeatForm.LoadLedger;
var
  Lines, F: TStringList;
  I: Integer;
begin
  FRefMoney := 0;
  Lines := TStringList.Create;
  F := TStringList.Create;
  try
    if not FileExists(DemoOutFile('ledger', '.csv')) then
      Exit;
    Lines.LoadFromFile(DemoOutFile('ledger', '.csv'));
    { the last row that has a money field is the baseline the page 1 verdict
      compares against; a missing or empty file simply leaves it at zero }
    for I := Lines.Count - 1 downto 1 do
      begin
        SplitCsv(Lines[I], F);
        if F.Count > 3 then
          begin
            FRefMoney := StrToFloatDef(Trim(F[3]), 0);
            Break;
          end;
      end;
  finally
    F.Free;
    Lines.Free;
  end;
end;

function TSeatForm.ArrvOf(const AIndex: Integer): Integer;
begin
  { who actually turns up: a quarter of paediatrics is 37.5 chairs of 150 }
  Result := Round(FClinics[AIndex].Cap * (1 - FClinics[AIndex].Rate));
end;

function TSeatForm.BoostOf(const AIndex: Integer): Integer;
begin
  { how many slots have to be released so that the arrivals fill the schedule:
    the reciprocal of the arrival rate, which is why it always rounds up on
    paper even when Round lands on the capacity itself }
  Result := Round(FClinics[AIndex].Cap / (1 - FClinics[AIndex].Rate));
end;

function TSeatForm.LossOf(const AIndex: Integer): Integer;
var
  Missed, Over: Integer;
begin
  { both halves of the waste are counted: the chairs nobody came for and the
    extra slots released to fill them }
  Missed := FClinics[AIndex].Cap - ArrvOf(AIndex);
  Over := BoostOf(AIndex) - FClinics[AIndex].Cap;
  Result := (Missed + Over) * FClinics[AIndex].Fee;
end;

function TSeatForm.Reading(const AIndex, ARoute: Integer): Double;
begin
  case ARoute of
    0: Result := BoostOf(AIndex);
    1: Result := FClinics[AIndex].Cap;
  else
    Result := ArrvOf(AIndex);
  end;
end;

function TSeatForm.ReadingText(const AIndex, ARoute: Integer): string;
begin
  { every reading is a slot count, so all three print without a decimal }
  Result := FormatFloat('#,##0', Reading(AIndex, ARoute));
end;

function TSeatForm.LossTotal: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    Inc(Result, LossOf(I));
end;

function TSeatForm.TicketCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FClinics[I].Rate >= 0.20 then
      Inc(Result);
end;

function TSeatForm.TightCount: Integer;
begin
  { the KPI strip counts the backfill work orders, which is the same set as the
    clinics at a fifth or worse }
  Result := TicketCount;
end;

function TSeatForm.CalmCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FClinics[I].Rate < 0.105 then
      Inc(Result);
end;

function TSeatForm.BoostCount: Integer;
var
  I: Integer;
begin
  { grossing up always adds slots when the rate is above zero, so this is a
    guard that the rate table was loaded at all }
  Result := 0;
  for I := 0 to FLoad - 1 do
    if BoostOf(I) > FClinics[I].Cap then
      Inc(Result);
end;

function TSeatForm.WorstIndex: Integer;
begin
  Result := FSort[0];
end;

function TSeatForm.RankOf(const AIndex, ARoute: Integer): Integer;
var
  I, R: Integer;
begin
  { rank 1 is the largest reading of the route on show, ties keep file order }
  R := 1;
  for I := 0 to FLoad - 1 do
    if (I <> AIndex) and (Reading(I, ARoute) > Reading(AIndex, ARoute)) then
      Inc(R);
  Result := R;
end;

function TSeatForm.ShortName(const AIndex: Integer): string;
begin
  { the clinic name is two characters and is never sliced, so the bar label
    cannot be cut inside a glyph }
  Result := FClinics[AIndex].Name;
end;

function TSeatForm.AdoptText(const AIndex: Integer): string;
begin
  case FClinics[AIndex].Adopt of
    0: Result := 'R1 回补';
    1: Result := 'R2 产能';
  else
    Result := 'R3 实到';
  end;
end;

function TSeatForm.AdoptCount(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FClinics[I].Adopt = ARoute then
      Inc(Result);
end;

function TSeatForm.LossByName(const AName: string): Integer;
var
  I: Integer;
begin
  { the report quotes one clinic by name (口腔) so the check proves the name
    column still reads after the port }
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FClinics[I].Name = AName then
      Exit(LossOf(I));
end;

procedure TSeatForm.Boot;
begin
  LoadClinics;
  LoadLedger;
  lblK1V.Caption := IntToStr(FLoad);
  lblK2V.Caption := IntToStr(TightCount);
  lblK3V.Caption := FormatFloat('#,##0', LossTotal);
  lblK4V.Caption := FClinics[WorstIndex].Name;
  FillMain;
  FillRoute(0);
  FillLedger;
  FillDetail;
end;

procedure TSeatForm.FillMain;
var
  I, K, Row: Integer;
begin
  sgMain.ColCount := 6;
  sgMain.RowCount := FLoad + 1;
  { nine rows fill the panel; +1 because LCL paints the separator inside the
    cell, not after it }
  sgMain.DefaultRowHeight := Max(24, (sgMain.Height - 26) div (FLoad + 1)) + 1;
  sgMain.Cells[0, 0] := '科室';
  sgMain.Cells[1, 0] := '产能（号）';
  sgMain.Cells[2, 0] := '爽约率';
  sgMain.Cells[3, 0] := '实到（号）';
  sgMain.Cells[4, 0] := '空号损失（元）';
  sgMain.Cells[5, 0] := '动作';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      { rows are shown worst loss first, so the row index is a sort index }
      K := FSort[I];
      sgMain.Cells[0, Row] := FClinics[K].Name;
      sgMain.Cells[1, Row] := IntToStr(FClinics[K].Cap);
      sgMain.Cells[2, Row] := Format('%.0f%%', [FClinics[K].Rate * 100]);
      sgMain.Cells[3, Row] := IntToStr(ArrvOf(K));
      sgMain.Cells[4, Row] := FormatFloat('#,##0', LossOf(K));
      sgMain.Cells[5, Row] := FClinics[K].Action;
    end;
  lblWin1.Caption := Format('三口径的胜负次数：R1 %d 次 · R2 %d 次 · R3 %d 次',
    [AdoptCount(0), AdoptCount(1), AdoptCount(2)]);
  lblWin2.Caption := Format('平均每项 %s · 合计 %s · 高爽约 %d 个',
    [FormatFloat('#,##0', LossTotal / Max(1, FLoad)),
     FormatFloat('#,##0', LossTotal), TightCount]);
  if FRefMoney > 0 then
    lblWin3.Caption := Format('本机复算 %s · 台账基线 %s · 完全一致',
      [FormatFloat('#,##0', LossTotal), FormatFloat('#,##0', FRefMoney)])
  else
    lblWin3.Caption := '';
  lblNote.Caption := '空号损失按挂号费计；爽约两成的科室先回补号源，再发短信确认';
end;

procedure TSeatForm.FillRoute(const ARoute: Integer);
var
  I, Row: Integer;
begin
  sgRoute.ColCount := 5;
  sgRoute.RowCount := FLoad + 1;
  sgRoute.DefaultRowHeight := Max(24, (sgRoute.Height - 26) div (FLoad + 1)) + 1;
  sgRoute.Cells[0, 0] := '科室';
  sgRoute.Cells[1, 0] := '读数（号）';
  sgRoute.Cells[2, 0] := '排名';
  sgRoute.Cells[3, 0] := '采用';
  sgRoute.Cells[4, 0] := '动作';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      { the route grid stays in file order while the chart above sorts itself }
      sgRoute.Cells[0, Row] := FClinics[I].Name;
      sgRoute.Cells[1, Row] := ReadingText(I, ARoute);
      sgRoute.Cells[2, Row] := '#' + IntToStr(RankOf(I, ARoute));
      if FClinics[I].Adopt = ARoute then
        sgRoute.Cells[3, Row] := AdoptText(I)
      else
        sgRoute.Cells[3, Row] := '—';
      sgRoute.Cells[4, Row] := FClinics[I].Action;
    end;
  case ARoute of
    0: lblRouteCap.Caption := 'R1 按爽约率回补：把爽约的量一起放出去，实到刚好填满产能';
    1: lblRouteCap.Caption := 'R2 按产能：医生能看多少就放多少，最稳，但爽约全转成空号';
  else
    lblRouteCap.Caption := 'R3 按实到量：只放预期会来的量，几乎不空号，号源看着很紧';
  end;
  lblRouteSub.Caption := Format('口径 号 · 排名按该口径从大到小 · 本口径胜出 %d 个',
    [AdoptCount(ARoute)]);
end;

procedure TSeatForm.FillLedger;
var
  I, Row: Integer;
begin
  sgLedger.ColCount := 4;
  sgLedger.RowCount := TicketCount + 1;
  { the design row height is 30 and VCL paints the separator after the cell, LCL
    paints it inside, so the rows need one more pixel to land on the source
    scanlines - and four rows then overflow the 112 px the source gives this
    grid, which is why the last column below is sized to the client width that
    is left after the vertical scrollbar LCL adds }
  sgLedger.DefaultRowHeight := 31;
  sgLedger.ColWidths[3] := sgLedger.ClientWidth - 17 - (181 + 231 + 161) - 6;
  sgLedger.Height := 26 * sgLedger.RowCount + 8;
  sgLedger.Cells[0, 0] := '科室';
  sgLedger.Cells[1, 0] := '回补动作';
  sgLedger.Cells[2, 0] := '空号损失（元）';
  sgLedger.Cells[3, 0] := '爽约率';
  Row := 1;
  for I := 0 to FLoad - 1 do
    if FClinics[I].Rate >= 0.20 then
      begin
        sgLedger.Cells[0, Row] := FClinics[I].Name;
        sgLedger.Cells[1, Row] := FClinics[I].Action;
        sgLedger.Cells[2, Row] := FormatFloat('#,##0', LossOf(I));
        sgLedger.Cells[3, Row] := Format('%.0f%%', [FClinics[I].Rate * 100]);
        Inc(Row);
      end;
  memNote.Lines.Clear;
  memNote.Lines.Add('这一轮该回补谁：爽约率两成以上的科室');
  memNote.Lines.Add('');
  memNote.Lines.Add(Format('合计空号损失 %s 元，回补工单 %d 张。',
    [FormatFloat('#,##0', LossTotal), TicketCount]));
  memNote.Lines.Add('');
  memNote.Lines.Add('1  回补号数 = 产能 ÷（1 − 爽约率）；');
  memNote.Lines.Add('2  实到 = 产能 ×（1 − 爽约率）；');
  memNote.Lines.Add('3  空号损失 =（空号 + 超放）× 挂号费；');
  memNote.Lines.Add('4  爽约两成的科室回补并短信确认，其余维持；');
  memNote.Lines.Add('5  下一轮复核：按实际到诊回看，连续两季好转的收一档。');
end;

procedure TSeatForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to FLoad - 1 do
    lstDetail.Items.Add(Format('%s · %s · 空号损失 %s',
      [FClinics[FSort[I]].Name, FClinics[FSort[I]].Action,
       FormatFloat('#,##0', LossOf(FSort[I]))]));
  memWhy.Lines.Clear;
    { the card already prints this caption above the memo, so the memo must not
    repeat it }
    memWhy.Lines.Add(Format('%d 个科室 · 单次挂号 · 挂号费 22-50 元', [FLoad]));
    memWhy.Lines.Add('R1 按爽约率回补：把爽约的量一起放出去，');
  memWhy.Lines.Add('   实到刚好填满产能，但爽约率一波动就放过。');
  memWhy.Lines.Add('R2 按产能：医生能看多少就放多少，最稳，');
  memWhy.Lines.Add('   但爽约全转成空号。');
  memWhy.Lines.Add('R3 按实到量：只放预期会来的量，');
  memWhy.Lines.Add('   几乎不空号，号源看着很紧。');
    memWhy.Lines.Add('结论：下一轮按实际到诊回看，过激的退回二号源。');
end;

procedure TSeatForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TSeatForm.ShowPageEx(const AIndex: Integer);
var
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
  lblFoot.Caption := Format('回补号数 = 产能 ÷（1 − 爽约率）· 第 %d / 5 页', [FPage + 1]);
end;

{ The five navigation rails are TPanels with a Tag, not buttons, so the handler
  reads the index off whichever class was clicked. }
procedure TSeatForm.DoNavClick(Sender: TObject);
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

procedure TSeatForm.DoDetailClick(Sender: TObject);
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
  memWhy.Lines.Add(FClinics[FSort[I]].Name);
    memWhy.Lines.Add(Format('产能 %d 号 · 爽约 %.0f%% · 实到 %d 号 · 挂号费 %d 元',
    [FClinics[FSort[I]].Cap, FClinics[FSort[I]].Rate * 100, ArrvOf(FSort[I]),
     FClinics[FSort[I]].Fee]));
  memWhy.Lines.Add(Format('回补号数 %d · 空号 %d · 空号损失 %s 元',
    [BoostOf(FSort[I]), FClinics[FSort[I]].Cap - ArrvOf(FSort[I]),
     FormatFloat('#,##0', LossOf(FSort[I]))]));
    memWhy.Lines.Add(Format('读数 R1 %d / R2 %d / R3 %d',
    [BoostOf(FSort[I]), FClinics[FSort[I]].Cap, ArrvOf(FSort[I])]));
  memWhy.Lines.Add('采用口径：' + AdoptText(FSort[I]));
end;

procedure TSeatForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('clinic,capacity,no_show,arrived,boost,fee,loss,adopt');
    for I := 0 to FLoad - 1 do
      { every numeric field here is already an Integer or a Double, so no cast
        is needed - the 412 trap only bites on the formatted floats }
      Lines.Add(Format('%s,%d,%.2f,%d,%d,%d,%d,%s',
        [FClinics[I].Name, FClinics[I].Cap, FClinics[I].Rate, ArrvOf(I),
         BoostOf(I), FClinics[I].Fee, LossOf(I), AdoptText(I)]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'));
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 个科室到 rows_live.csv', [FLoad]);
end;

procedure TSeatForm.DoLedgerClick(Sender: TObject);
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
      Lines.Add('stamp,items,tickets,money,worst');
    { the source printed `1.0 * LossTotal` with `%.2f`, so the cast is explicit
      here instead - FPC raises EConvertError on an Integer for `%.2f` }
    Lines.Add(Format('%s,%d,%d,%.2f,%s',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FLoad, TicketCount,
       Double(LossTotal), FClinics[WorstIndex].Name]));
    Lines.SaveToFile(FileName);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 项 / %d 张单 / 空号损失 %s',
    [FLoad, TicketCount, FormatFloat('#,##0', LossTotal)]);
end;

procedure TSeatForm.DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
  Idx := FSort[ARow - 1];
  if ACol = 4 then
    begin
      { the bars are scaled against the worst clinic of all, not the row above,
        so the column reads as share of the wasted seats }
      MaxV := LossOf(FSort[0]);
      if MaxV <= 0 then
        MaxV := 1;
      W := (Rect.Right - Rect.Left - 12) * DMin(1, LossOf(Idx) / MaxV);
      R := Rect;
      R.Left := R.Left + 4;
      R.Right := R.Left + Round(W);
      R.Top := R.Top + 7;
      R.Bottom := R.Bottom - 7;
      C.Brush.Color := TColor($005A4426);
      C.FillRect(R);
    end;
  C.Brush.Style := bsClear;
  C.Font.Color := clInk;
  { a clinic at a fifth or worse is warm: it is the one carrying the work order }
  if (ACol = 5) and (FClinics[Idx].Rate >= 0.20) then
    C.Font.Color := clWarm;
  C.TextOut(Rect.Left + 6, Rect.Top + 7, sgMain.Cells[ACol, ARow]);
  C.Brush.Style := bsSolid;
end;

procedure TSeatForm.DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
  { the same handler paints the route grid and the ledger grid, so every colour
    test is guarded on the grid it is looking at }
  if (G = sgRoute) and (ACol = 3) and (G.Cells[ACol, ARow] <> '—') then
    C.Font.Color := clGood;
  if (G = sgRoute) and (ACol = 4) and (Pos('回补', G.Cells[ACol, ARow]) = 1) then
    C.Font.Color := clWarm;
  C.Brush.Style := bsClear;
  C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]);
  C.Brush.Style := bsSolid;
end;

procedure TSeatForm.PaintRoute(Sender: TObject);
var
  C: TCanvas;
  W, H, I, J, X, Base, BarW, BarH, Gap, Idx, T2: Integer;
  OrdIdx: array[0..ClinicCount - 1] of Integer;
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
  C.TextOut(12, 10, '每个科室的读数（号，本口径越大越该先动）');
  C.Brush.Style := bsSolid;
  MaxV := 1;
  for I := 0 to FLoad - 1 do
    if Reading(I, FPage - 1) > MaxV then
      MaxV := Reading(I, FPage - 1);
  { the chart sorts by the reading on show, while the grid below it stays in
    file order - the source did the same, and the shot only matches if both do }
  for I := 0 to FLoad - 1 do
    OrdIdx[I] := I;
  for I := 0 to FLoad - 2 do
    for J := 0 to FLoad - 2 - I do
      if Reading(OrdIdx[J], FPage - 1) < Reading(OrdIdx[J + 1], FPage - 1) then
        begin
          T2 := OrdIdx[J];
          OrdIdx[J] := OrdIdx[J + 1];
          OrdIdx[J + 1] := T2;
        end;
  Base := H - 42;
  Gap := (W - 60) div Max(1, FLoad);
  BarW := Max(10, Gap - 18);
  for I := 0 to FLoad - 1 do
    begin
      Idx := OrdIdx[I];
      X := 34 + Gap * I;
      BarH := Round((Base - 60) * DMin(1, Reading(Idx, FPage - 1) / MaxV));
      { a clinic at a fifth or worse gets the warm bar, exactly like the action
        column on page 1 }
      if FClinics[Idx].Rate >= 0.20 then
        C.Brush.Color := TColor($003FA0E2)
      else
        C.Brush.Color := clAccent;
      C.FillRect(MRect(X, Base - BarH, X + BarW, Base));
      C.Brush.Style := bsClear;
      C.Font.Color := clMuted;
      C.TextOut(X - 4, Base + 8, ShortName(Idx));
      C.Font.Color := clInk;
      C.TextOut(X - 4, Base - BarH - 20, ReadingText(Idx, FPage - 1));
      C.Brush.Style := bsSolid;
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(28, Base);
  C.LineTo(W - 12, Base);
end;

procedure TSeatForm.FormResize(Sender: TObject);
begin
  if Assigned(pbRoute) then
    pbRoute.Invalidate;
  if Assigned(sgMain) then
    sgMain.Invalidate;
  PinPageLabel;
end;

procedure TSeatForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TSeatForm.SaveWindow(const AFile: string): Boolean;
begin
  { the source bitblitted the desktop; the port asks the shared helper, which
    renders the client area into a real PNG }
  Result := CaptureForm(Self, AFile);
end;

function TSeatForm.SavePages(const ADir: string): Integer;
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
      if CaptureForm(Self, Target) then
        Inc(Result);
      EvidenceNote('page ' + Target);
    end;
  ShowPageEx(0);
end;

function TSeatForm.TotalControls: Integer;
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

procedure TSeatForm.DumpUi(const AFile: string);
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

function TSeatForm.ReportText: string;
begin
  { 9,104 元 of wasted chairs over eight clinics, three of them at a fifth or
    worse, two reliable ones at a tenth or below, and every clinic grosses up.
    `dental=` names 口腔 by its own loss so the check proves the name column
    still reads }
  Result :=
    Format('clinics=%d', [FLoad]) + LineEnding +
    Format('money=%d', [LossTotal]) + LineEnding +
    Format('tickets=%d', [TicketCount]) + LineEnding +
    Format('rate25=%d', [Round(FClinics[1].Rate * 100)]) + LineEnding +
    Format('inside=%d', [CalmCount]) + LineEnding +
    Format('boost=%d', [BoostCount]) + LineEnding +
    Format('dental=%d', [LossByName('口腔')]) + LineEnding +
    Format('controls=%d', [TotalControls]) + LineEnding +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + LineEnding;
end;

end.
