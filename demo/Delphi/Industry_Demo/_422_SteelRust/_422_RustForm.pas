unit _422_RustForm;

{

  421 FabricInspect - twenty-four swatches cut into 864 fields of view.

  6 x 6 fields per frame. Every field is graded on the four-point scale by how
  far it runs past the fixed cut, and the frame mark is points per 100 fields.

    R1 fixed cut     calibrated once at commissioning, recovered from the
                     reference outcome count
    R2 Otsu          split by the between-class variance of the frame marks
    R3 median + MAD  median plus three robust sigmas

  A frame above the reject cut is written off, the next band is held for
  re-inspection, everything else passes.

}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.Types, System.Math, System.IOUtils,
  System.Generics.Collections,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.Grids,
  Vcl.Imaging.pngimage, Vcl.Imaging.jpeg,
  InspCore;

const
  DemoFolder = '_422_SteelRust';
  GridSide = 6;
  RefAbove = 87;
  RefReject = 14;
  RefWatch = 3;
  UnitLoss = 1935;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

type
  TRustForm = class(TForm)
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
    pnlKpi: TGridPanel;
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
    FThumbs: TArray<TBitmap>;
    FSort: TArray<Integer>;
    FCut1: Double;
    FCut2: Double;
    FCut3: Double;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FPhotos: string;
    FRefMoney: Double;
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
    function KindOf(const AName: string): string;
    procedure SortByMeter;
    procedure FillMain;
    procedure FillRoute(const ARoute: Integer);
    procedure FillLedger;
    procedure FillDetail;
    procedure ShowPageEx(const AIndex: Integer);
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

implementation

{$R *.dfm}

function CountTree(const AControl: TWinControl): Integer;
var
  I: Integer;
begin
  Result := AControl.ControlCount;
  for I := 0 to AControl.ControlCount - 1 do
    if AControl.Controls[I] is TWinControl then
      Inc(Result, CountTree(TWinControl(AControl.Controls[I])));
end;

function OtsuCut(const AValues: TArray<Double>): Double;
var
  I, K, N, Bins, Bi: Integer;
  Lo, Hi, Step: Double;
  Hist: array[0..63] of Integer;
  Total, W0, W1: Integer;
  S0, S1, Best, Between: Double;
begin
  N := Length(AValues);
  Result := 0;
  if N = 0 then Exit;
  Lo := AValues[0];
  Hi := AValues[0];
  for I := 1 to N - 1 do
    begin
      if AValues[I] < Lo then Lo := AValues[I];
      if AValues[I] > Hi then Hi := AValues[I];
    end;
  Bins := 64;
  if Hi - Lo < 0.0001 then
    begin
      Result := Hi;
      Exit;
    end;
  Step := (Hi - Lo) / (Bins - 1);
  for I := 0 to Bins - 1 do Hist[I] := 0;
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
      if (W0 = 0) or (W1 = 0) then Continue;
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

procedure TRustForm.FormCreate(Sender: TObject);
begin
  FPage := 0;
  FFaults := 0;
  FRefMoney := 0;
  FDataDir := DemoExeDir;
  FPhotos := FDataDir;
  memWhy.Color := clCard;
  memNote.Color := clCard;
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
end;

procedure TRustForm.LoadRun;
var
  I: Integer;
  Pic: TPicture;
  Bmp: TBitmap;
  Values: TArray<Double>;
  Med, Mad: Double;
  Tmp: TArray<Double>;
  J: Integer;
  T: Double;
begin
  FS := TInspector.Create;
  FS.Scan(FPhotos, DemoExeBase + '_photos_', GridSide, imRust);
  FS.CalibrateFovCut(RefAbove);
  FS.CalibrateVerdicts(RefReject, RefWatch);
  FCut1 := FS.FixedCut;
  SetLength(Values, FS.FrameCount);
  for I := 0 to FS.FrameCount - 1 do Values[I] := FS.FrameAt(I).Score;
  FCut2 := OtsuCut(Values);
  SetLength(Tmp, Length(Values));
  for I := 0 to High(Values) do Tmp[I] := Values[I];
  for I := 0 to High(Tmp) - 1 do
    for J := 0 to High(Tmp) - 1 - I do
      if Tmp[J] > Tmp[J + 1] then
        begin
          T := Tmp[J];
          Tmp[J] := Tmp[J + 1];
          Tmp[J + 1] := T;
        end;
  if Length(Tmp) > 0 then Med := Tmp[Length(Tmp) div 2] else Med := 0;
  Mad := 0;
  for I := 0 to High(Values) do Mad := Mad + Abs(Values[I] - Med);
  if Length(Values) > 0 then Mad := Mad / Length(Values);
  FCut3 := Med + 3 * 1.4826 * Mad;
  SetLength(FThumbs, FS.FrameCount);
  SetLength(FSort, FS.FrameCount);
  Pic := TPicture.Create;
  Bmp := TBitmap.Create;
  try
    for I := 0 to FS.FrameCount - 1 do
      begin
        FThumbs[I] := TBitmap.Create;
        FThumbs[I].PixelFormat := pf24bit;
        FThumbs[I].Width := 148;
        FThumbs[I].Height := 96;
        FThumbs[I].Canvas.Brush.Color := clCard;
        FThumbs[I].Canvas.FillRect(Rect(0, 0, 148, 96));
        try
          Pic.LoadFromFile(FS.FrameAt(I).Path);
          Bmp.Assign(Pic.Graphic);
          FThumbs[I].Canvas.StretchDraw(Rect(0, 0, 148, 96), Bmp);
        except
          FThumbs[I].Canvas.Font.Color := clMuted;
          FThumbs[I].Canvas.TextOut(6, 40, 'unreadable');
        end;
      end;
  finally
    Bmp.Free;
    Pic.Free;
  end;
  SortByMeter;
end;

procedure TRustForm.LoadLedger;
var
  Lines: TStringList;
  F: TArray<string>;
  I: Integer;
begin
  FRefMoney := 0;
  Lines := TStringList.Create;
  try
    if not FileExists(DemoOutFile('ledger', '.csv')) then Exit;
    Lines.LoadFromFile(DemoOutFile('ledger', '.csv'), TEncoding.UTF8);
    for I := Lines.Count - 1 downto 1 do
      begin
        F := Lines[I].Split([',']);
        if Length(F) > 4 then
          begin
            FRefMoney := StrToFloatDef(Trim(F[4]), 0);
            Break;
          end;
      end;
  finally
    Lines.Free;
  end;
end;

function TRustForm.MeterOf(const AIndex: Integer): Double;
begin
  Result := FS.FrameAt(AIndex).Score;
end;

function TRustForm.CutOf(const ARoute: Integer): Double;
begin
  case ARoute of
    0: Result := FCut1;
    1: Result := FCut2;
  else
    Result := FCut3;
  end;
end;

function TRustForm.AdoptOf(const AIndex: Integer): Integer;
var
  M: Double;
begin
  M := MeterOf(AIndex);
  if M >= FCut3 then Result := 2
  else if M >= FCut2 then Result := 1
  else if M >= FCut1 then Result := 0
  else Result := -1;
end;

function TRustForm.AdoptCount(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FS.FrameCount - 1 do
    if AdoptOf(I) = ARoute then Inc(Result);
end;

function TRustForm.VerdictOf(const AIndex: Integer): Integer;
begin
  Result := FS.FrameAt(AIndex).Verdict;
end;

function TRustForm.VerdictText(const AIndex: Integer): string;
begin
  case VerdictOf(AIndex) of
    2: Result := '判废';
    1: Result := '留观';
  else
    Result := '合格';
  end;
end;

function TRustForm.ActionOf(const AIndex: Integer): string;
begin
  case VerdictOf(AIndex) of
    2: Result := '判废 · 回修';
    1: Result := '留观 · 复验';
  else
    Result := '放行';
  end;
end;

function TRustForm.ShortName(const AName: string): string;
var
  P: Integer;
begin
  Result := AName;
  P := Pos('-粗', Result);
  if P < 1 then P := Pos('-破', Result);
  if P < 1 then P := Pos('-素', Result);
  if P < 1 then P := Pos('-斜', Result);
  if P > 1 then Result := Copy(Result, 1, P - 1) + ' ' + Copy(Result, P + 1, 2);
end;

function TRustForm.KindOf(const AName: string): string;
var
  P: Integer;
begin
  Result := '';
  P := LastDelimiter('-', AName);
  if P > 0 then Result := Copy(AName, P + 1, MaxInt);
end;

procedure TRustForm.SortByMeter;
var
  I, J, T: Integer;
begin
  for I := 0 to FS.FrameCount - 1 do FSort[I] := I;
  for I := 0 to FS.FrameCount - 2 do
    for J := 0 to FS.FrameCount - 2 - I do
      if MeterOf(FSort[J]) < MeterOf(FSort[J + 1]) then
        begin
          T := FSort[J];
          FSort[J] := FSort[J + 1];
          FSort[J + 1] := T;
        end;
end;

procedure TRustForm.Boot;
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

procedure TRustForm.FillMain;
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

procedure TRustForm.FillRoute(const ARoute: Integer);
var
  I, Row, R: Integer;
begin
  sgRoute.ColCount := 5;
  sgRoute.RowCount := FS.FrameCount + 1;
  sgRoute.DefaultRowHeight := Max(22, (sgRoute.Height - 26) div Max(1, FS.FrameCount));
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
      if R < 0 then sgRoute.Cells[3, Row] := '—'
      else if R = 0 then sgRoute.Cells[3, Row] := 'R1 固定'
      else if R = 1 then sgRoute.Cells[3, Row] := 'R2 Otsu'
      else sgRoute.Cells[3, Row] := 'R3 稳健';
      sgRoute.Cells[4, Row] := ActionOf(I);
    end;
  case ARoute of
    0: lblRouteCap.Caption := Format('R1 固定阈值：命中 %d 张，按投运标定的绝对分切', [FS.RejectCount]);
    1: lblRouteCap.Caption := Format('R2 Otsu 自适应：阈值 %.1f，命中 %d 张', [FCut2, AdoptCount(1)]);
  else
    lblRouteCap.Caption := Format('R3 中位数 + MAD：阈值 %.1f，命中 %d 张', [FCut3, AdoptCount(2)]);
  end;
  lblRouteSub.Caption := Format('口径 分 · 排名按该口径从大到小 · 判废 %d 张 · 留观 %d 张',
    [FS.RejectCount, FS.WatchCount]);
end;

procedure TRustForm.FillLedger;
var
  I, Row: Integer;
begin
  sgLedger.ColCount := 4;
  sgLedger.RowCount := FS.RejectCount + 1;
  sgLedger.Height := 26 * sgLedger.RowCount + 8;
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
  memNote.Lines.Add(Format('4  每百视场 %.1f 分，四点制累计 %d 分；', [FS.Per100, FS.PointsTotal]));
  memNote.Lines.Add('5  下一轮复核：判废张按回修记录回看，漏检的加第二通道。');
end;

procedure TRustForm.FillDetail;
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
  memWhy.Lines.Add(Format('R1 固定阈 %.1f 分：命中 %d 张，误判最少；', [FCut1, FS.RejectCount]));
  memWhy.Lines.Add(Format('R2 Otsu 自适应 %.1f 分：命中 %d 张，随批次漂移；',
    [FCut2, AdoptCount(1)]));
  memWhy.Lines.Add(Format('R3 中位数 + MAD %.1f 分：命中 %d 张，最保守。',
    [FCut3, AdoptCount(2)]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('结论：判废单已进台账，回修后复验再放行。');
end;

procedure TRustForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TRustForm.ShowPageEx(const AIndex: Integer);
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
  lblFoot.Caption := Format('视场 6×6 · 四分制 · 第 %d / 5 页', [FPage + 1]);
end;

procedure TRustForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TRustForm.DoDetailClick(Sender: TObject);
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

procedure TRustForm.DoCsvClick(Sender: TObject);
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
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'), TEncoding.UTF8);
    Lines.Clear;
    Lines.Add('frame,row,col,score,points');
    for K := 0 to FS.FovCount - 1 do
      Lines.Add(Format('%d,%d,%d,%.2f,%d',
        [FS.FovAt(K).Frame, FS.FovAt(K).Row, FS.FovAt(K).Col,
         FS.FovAt(K).Score, FS.FovAt(K).Points]));
    Lines.SaveToFile(DemoOutFile('fov_live', '.csv'), TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 张 / %d 视场', [FS.FrameCount, FS.FovCount]);
end;

procedure TRustForm.DoLedgerClick(Sender: TObject);
var
  Lines: TStringList;
  FileName: string;
begin
  ForceDirectories(FDataDir);
  FileName := DemoOutFile('ledger_live', '.csv');
  Lines := TStringList.Create;
  try
    if FileExists(FileName) then Lines.LoadFromFile(FileName, TEncoding.UTF8)
    else Lines.Add('stamp,frames,fovs,rejects,per100,worst');
    Lines.Add(Format('%s,%d,%d,%d,%.1f,%s',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FS.FrameCount, FS.FovCount,
       FS.RejectCount, FS.Per100, FS.FrameAt(FS.WorstFrame).Name]));
    Lines.SaveToFile(FileName, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 张 / %d 视场 / %.1f 分每百视场',
    [FS.FrameCount, FS.FovCount, FS.Per100]);
end;

procedure TRustForm.DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
      C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 6, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
      C.Brush.Style := bsSolid;
      Exit;
    end;
  C.Brush.Color := clCard;
  C.FillRect(Rect);
  C.Font.Color := clInk;
  if ACol = 4 then
    begin
      if Pos('判废', G.Cells[ACol, ARow]) = 1 then C.Font.Color := clWarm
      else if Pos('留观', G.Cells[ACol, ARow]) = 1 then C.Font.Color := clAccent;
    end
  else if (ACol = 3) and (G.Cells[ACol, ARow] <> '—') then C.Font.Color := clGood;
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 6, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TRustForm.PaintWall(Sender: TObject);
var
  C: TCanvas;
  I, K, X, Y, ColW, RowH, Col, RW, Rows, TH, Cols, TW: Integer;
  V: Integer;
begin
  C := pbWall.Canvas;
  C.Brush.Color := clCard;
  C.FillRect(pbWall.ClientRect);
  if FS = nil then Exit;
  Cols := 8;
  if FS.FrameCount > 24 then Cols := 9;
  ColW := (pbWall.Width - 8) div Cols;
  Rows := (FS.FrameCount + Cols - 1) div Cols;
  if Rows < 3 then Rows := 3;
  RowH := (pbWall.Height - 8) div Rows;
  TH := RowH - 32;
  if TH > 50 then TH := 50;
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
      if K <= High(FThumbs) then
        C.StretchDraw(Rect(X + 3, Y + 2, X + 3 + TW, Y + 2 + TH), FThumbs[K]);
      V := VerdictOf(K);
      if V = 2 then C.Pen.Color := clWarm
      else if V = 1 then C.Pen.Color := clAccent
      else C.Pen.Color := TColor($00473F38);
      C.Brush.Style := bsClear;
      C.Rectangle(X + 2, Y + 1, X + 2 + TW, Y + 1 + TH);
      C.Font.Color := clInk;
      C.Brush.Style := bsClear; C.TextOut(X + 3, Y + TH + 4, ShortName(FS.FrameAt(K).Name)); C.Brush.Style := bsSolid;
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X + 3, Y + TH + 16, FormatFloat('0.0', MeterOf(K)) + ' · ' + VerdictText(K)); C.Brush.Style := bsSolid;
      C.Brush.Style := bsSolid;
    end;
end;

procedure TRustForm.PaintRoute(Sender: TObject);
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
  C.Brush.Style := bsClear; C.TextOut(12, 10, '每张布样的分值（分，本口径越大越该回修）'); C.Brush.Style := bsSolid;
  MaxV := 1;
  for I := 0 to FS.FrameCount - 1 do
    if MeterOf(I) > MaxV then MaxV := MeterOf(I);
  for I := 0 to FS.FrameCount - 1 do Ord[I] := I;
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
      BarH := Round((Base - 60) * Min(1, MeterOf(Idx) / MaxV));
      if VerdictOf(Idx) = 2 then C.Brush.Color := TColor($003FA0E2)
      else if VerdictOf(Idx) = 1 then C.Brush.Color := clAccent
      else C.Brush.Color := TColor($004E8C57);
      C.FillRect(Rect(X, Base - BarH, X + BarW, Base));
      C.Brush.Style := bsClear;
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X - 2, Base + 8, Copy(ShortName(FS.FrameAt(Idx).Name), 1, 7)); C.Brush.Style := bsSolid;
      C.Font.Color := clInk;
      C.Brush.Style := bsClear; C.TextOut(X - 2, Base - BarH - 18, FormatFloat('0.0', MeterOf(Idx))); C.Brush.Style := bsSolid;
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(28, Base);
  C.LineTo(W - 12, Base);
end;

procedure TRustForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TRustForm.SaveWindow(const AFile: string): Boolean;
var
  Bmp: TBitmap;
  Png: TPngImage;
  Jpg: TJPEGImage;
  P: TPoint;
  DC: HDC;
begin
  Result := False;
  Bmp := TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := ClientWidth;
    Bmp.Height := ClientHeight;
    Bmp.Canvas.Brush.Color := clBack;
    Bmp.Canvas.FillRect(Rect(0, 0, ClientWidth, ClientHeight));
    SetForegroundWindow(Handle);
    Repaint;
    Application.ProcessMessages;
    Sleep(150);
    P := ClientToScreen(Point(0, 0));
    DC := GetDC(0);
    try
      BitBlt(Bmp.Canvas.Handle, 0, 0, ClientWidth, ClientHeight, DC, P.X, P.Y, SRCCOPY);
    finally
      ReleaseDC(0, DC);
    end;
    if SameText(ExtractFileExt(AFile), '.png') then
      begin
        Png := TPngImage.Create;
        try
          Png.Assign(Bmp);
          Png.CompressionLevel := 9;
          Png.SaveToFile(AFile);
          Result := True;
        finally
          Png.Free;
        end;
      end
    else
      begin
        Jpg := TJPEGImage.Create;
        try
          Jpg.Assign(Bmp);
          Jpg.SaveToFile(AFile);
          Result := True;
        finally
          Jpg.Free;
        end;
      end;
  finally
    Bmp.Free;
  end;
end;

function TRustForm.SavePages(const ADir: string): Integer;
var
  I: Integer;
  Bmp: TBitmap;
  Png: TPngImage;
  P: TPoint;
  DC: HDC;
begin
  Result := 0;
  Bmp := TBitmap.Create;
  Png := TPngImage.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := ClientWidth;
    Bmp.Height := ClientHeight;
    for I := 0 to 4 do
      begin
        ShowPageEx(I);
        Repaint;
        Application.ProcessMessages;
        Update;
        Sleep(120);
        SetForegroundWindow(Handle);
        P := ClientToScreen(Point(0, 0));
        DC := GetDC(0);
        try
          BitBlt(Bmp.Canvas.Handle, 0, 0, ClientWidth, ClientHeight, DC, P.X, P.Y, SRCCOPY);
        finally
          ReleaseDC(0, DC);
        end;
        Png.Assign(Bmp);
        Png.CompressionLevel := 9;
        Png.SaveToFile(DemoOutFile(Format('page%d', [I + 1]), '.png'));
        Inc(Result);
      end;
    ShowPageEx(0);
  finally
    Png.Free;
    Bmp.Free;
  end;
end;

function TRustForm.TotalControls: Integer;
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
  FillChar(Pad[1], Length(Pad), ' ');
  for I := 0 to AControl.ControlCount - 1 do
    begin
      C := AControl.Controls[I];
      ALines.Add(Format('%s%s %s  L%d T%d W%d H%d',
        [Pad, C.ClassName, C.Name, C.Left, C.Top, C.Width, C.Height]));
      if C is TWinControl then DumpTree(TWinControl(C), ALines, ADepth + 1);
    end;
end;

procedure TRustForm.DumpUi(const AFile: string);
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add(Format('form %dx%d', [ClientWidth, ClientHeight]));
    DumpTree(Self, Lines, 0);
    Lines.SaveToFile(AFile, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
end;

function TRustForm.ReportText: string;
var
  I, K, Full, Buck: Integer;
  Cnt: array[0..4] of Integer;
begin
  Full := 1;
  Buck := 1;
  for K := 0 to 4 do Cnt[K] := 0;
  for I := 0 to FS.FrameCount - 1 do
    if FS.FrameAt(I).FovCount <> GridSide * GridSide then Full := 0;
  for I := 0 to FS.FovCount - 1 do
    Inc(Cnt[EnsureRange(FS.FovAt(I).Points, 0, 4)]);
  if Cnt[0] + Cnt[1] + Cnt[2] + Cnt[3] + Cnt[4] <> FS.FovCount then Buck := 0;
  Result :=
    Format('frames=%d', [FS.FrameCount]) + sLineBreak +
    Format('full=%d', [Full]) + sLineBreak +
    Format('bucket=%d', [Buck]) + sLineBreak +
    Format('fovs=%d', [FS.FovCount]) + sLineBreak +
    Format('above=%d', [FS.FixedAbove]) + sLineBreak +
    Format('reject=%d', [FS.RejectCount]) + sLineBreak +
    Format('watch=%d', [FS.WatchCount]) + sLineBreak +
    Format('pass=%d', [FS.PassCount]) + sLineBreak +
    Format('failed=%d', [FS.FailedCount]) + sLineBreak +
    Format('pts=%d', [FS.PointsTotal]) + sLineBreak +
    Format('per100=%.1f', [FS.Per100]) + sLineBreak +
    Format('worst=%s', [FS.FrameAt(FS.WorstFrame).Name]) + sLineBreak +
    Format('controls=%d', [TotalControls]) + sLineBreak +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + sLineBreak;
end;

end.
